# ===================================================================== #
#  This open-source project is publicly available at:                   #
#  https://github.com/msberends/EpiSODIC                                #
#                                                                       #
#  Licensed as GPL-v2.0.                                                #
#                                                                       #
#  Developed at the University Medical Center Groningen, and non-profit #
#  organisation Certe Medical Diagnostics & Advice, in the Netherlands. #
#                                                                       #
#  This R package is free software; you can freely use and distribute   #
#  it for both personal and commercial purposes under the terms of the  #
#  GNU General Public License version 2.0 (GNU GPL-2), as published by  #
#  the Free Software Foundation.                                        #
#                                                                       #
#  We created this package for both routine data analysis and academic  #
#  research and it was publicly released in the hope that it will be    #
#  useful, but it comes WITHOUT ANY WARRANTY OR LIABILITY.              #
# ===================================================================== #

# Combined pathogens: a species with the marker it came with.
#
# A case of K. pneumoniae with NDM is stored under a pathogen of its own,
# "NDM-Klebsiella pneumoniae", that belongs to more than one other: to
# K. pneumoniae and, by the marker table, to CPE. What makes it count
# towards both is `episodic_pathogen_ancestry()`; what keeps it from being
# watched as a pathogen in its own right, unless the instance asks for
# that, is `episodic_cases_attribute()`.
#
# Its id is `M_<markers>_<taxon id>`, with the markers' codes in the marker
# table's order, separated by dots: `M_NDM_B_KLBSL_PNMN`,
# `M_NDM.ESBL_B_KLBSL_PNMN`. Nothing is stored about it beyond that id: its
# name, what it belongs to and whether an instance follows it are read from
# the id, the marker table and the configuration.

#' The taxon and the markers in a combined pathogen's id
#'
#' @param pathogen_id A single pathogen id.
#' @return A list with `taxon` (a pathogen id) and `markers` (codes), or
#'   `NULL` for any other id.
#' @keywords internal
#' @noRd
episodic_combined_parse <- function(pathogen_id) {
  parts <- regmatches(
    pathogen_id,
    regexec("^M_([A-Z0-9.]+)_(.+)$", pathogen_id)
  )[[1]]
  if (length(parts) == 0) {
    return(NULL)
  }
  list(taxon = parts[3], markers = strsplit(parts[2], ".", fixed = TRUE)[[1]])
}

#' Which pathogen ids are combined pathogens
#' @keywords internal
#' @noRd
episodic_is_combined <- function(pathogen_id) {
  !is.na(pathogen_id) & startsWith(as.character(pathogen_id), "M_")
}

#' The species a case is of, whatever marker it is counted under
#'
#' @param pathogen_id A single pathogen id.
#' @return The taxon of a combined pathogen or of a group in the marker
#'   table; `pathogen_id` itself for any other.
#' @keywords internal
#' @noRd
episodic_marker_species <- function(pathogen_id) {
  combined <- episodic_combined_parse(pathogen_id)
  if (!is.null(combined)) {
    return(combined$taxon)
  }
  rules <- episodic_marker_catalogue()$rules
  if (pathogen_id %in% rules$group) {
    return(rules$scope[match(pathogen_id, rules$group)])
  }
  pathogen_id
}

#' What a species and its markers are counted under
#'
#' Markers with a meaning for the species make a combined pathogen, except
#' where they say no more than a group of the catalogue does: MRSA with
#' *Staphylococcus aureus* is the catalogue's MRSA. A group already named
#' by a finding beside it is dropped (NDM and CPE is NDM), so that one
#' case has one id however much of it a laboratory spells out. A group as
#' the species (`"CPE"` with NDM) is taken apart into the taxon it belongs
#' to and its marker first.
#'
#' @param pathogen_id A single pathogen id: the species, a group, or a
#'   combined pathogen.
#' @param codes Marker codes to add.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @return A list with `pathogen_id` and `no_meaning`, the codes that have
#'   no meaning for this species. With no code that has one, `pathogen_id`
#'   is the one given.
#' @keywords internal
#' @noRd
episodic_combined_compose <- function(pathogen_id, codes, con = NULL) {
  table <- episodic_marker_catalogue()
  rules <- table$rules
  taxon <- pathogen_id
  own <- character(0)
  combined <- episodic_combined_parse(pathogen_id)
  whole <- rules[rules$whole_group, , drop = FALSE]
  if (!is.null(combined)) {
    taxon <- combined$taxon
    own <- combined$markers
  } else if (pathogen_id %in% whole$group) {
    at <- match(pathogen_id, whole$group)
    taxon <- whole$scope[at]
    own <- whole$marker[at]
  }
  all <- table$markers$marker[table$markers$marker %in% c(own, codes)]
  groups <- episodic_marker_group(all, taxon, con = con)
  no_meaning <- setdiff(all[is.na(groups)], own)
  all <- all[!is.na(groups)]
  groups <- groups[!is.na(groups)]
  if (length(all) == 0) {
    return(list(pathogen_id = pathogen_id, no_meaning = no_meaning))
  }
  is_whole <- table$markers$whole_group[match(all, table$markers$marker)]
  # "carbapenemase" says CPE of a K. pneumoniae and CPAB of an
  # A. baumannii: a group is named by its own marker, once.
  all[is_whole] <- whole$marker[match(groups[is_whole], whole$group)]
  twice <- duplicated(all)
  all <- all[!twice]
  groups <- groups[!twice]
  is_whole <- is_whole[!twice]
  implied <- is_whole & groups %in% groups[!is_whole]
  all <- all[!implied]
  groups <- groups[!implied]
  id <- if (
    length(all) == 1 && all %in% whole$marker &&
      rules$scope[match(groups, rules$group)] == taxon
  ) {
    groups
  } else {
    paste0("M_", paste(all, collapse = "."), "_", taxon)
  }
  list(pathogen_id = id, no_meaning = no_meaning)
}

#' The id a combined pathogen is counted under now, and its formal name
#'
#' The species is followed to its accepted name as any other pathogen is
#' (`episodic_pathogen_canonical()`), and carries its markers with it.
#'
#' @param ids Ids of combined pathogens.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @return A data frame with `pathogen_id` and `pathogen`, `NA` in both for
#'   an id whose species or markers are not known.
#' @keywords internal
#' @noRd
episodic_combined_canonical <- function(ids, con = NULL) {
  out <- data.frame(
    pathogen_id = rep(NA_character_, length(ids)),
    pathogen = rep(NA_character_, length(ids)),
    stringsAsFactors = FALSE
  )
  markers <- episodic_marker_catalogue()$markers
  for (id in unique(ids)) {
    parsed <- episodic_combined_parse(id)
    if (is.null(parsed) || !all(parsed$markers %in% markers$marker)) {
      next
    }
    taxon <- episodic_pathogen_canonical(parsed$taxon, con = con)
    if (is.na(taxon$pathogen_id)) {
      next
    }
    now <- episodic_combined_compose(taxon$pathogen_id, parsed$markers, con = con)
    if (length(now$no_meaning) > 0) {
      next
    }
    at <- which(ids == id)
    out$pathogen_id[at] <- now$pathogen_id
    combined <- episodic_combined_parse(now$pathogen_id)
    out$pathogen[at] <- if (is.null(combined)) {
      episodic_pathogen_canonical(now$pathogen_id, con = con)$pathogen
    } else {
      labels <- markers$label[match(combined$markers, markers$marker)]
      paste0(paste(labels, collapse = "+"), "-", taxon$pathogen)
    }
  }
  out
}

#' Read pathogen names that open with a marker
#'
#' `"NDM-K. pneumoniae"`, `"ESBL K. pneumoniae"`, `"VRE Enterococcus
#' faecium"`: one or more markers of the marker table, then a species, and
#' nothing else. Every word has to be read, and every marker has to have a
#' meaning for the species; a name that fails either is not read at all,
#' and is held like any other name nobody has decided on. The species is
#' matched literally, with one addition the markers make safe: a genus
#' shortened to its first letters (`"K. pneumoniae"`) is read where exactly
#' one species of that name lies where the markers have a meaning.
#'
#' @param names A character vector of reported names.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @param decisions From `episodic_pathogen_decisions()`: a species an
#'   admin has decided on is read as decided.
#' @return A character vector of pathogen ids, `NA` where a name does not
#'   read this way.
#' @keywords internal
#' @noRd
episodic_combined_read_names <- function(names,
                                         con = NULL,
                                         decisions = episodic_pathogen_decisions(con)) {
  keys <- episodic_pathogen_key(names)
  # A marker is followed by a joiner or by the species; joiners stand
  # apart so that "NDM+ESBL K. pneumoniae" splits into its markers.
  tokens <- strsplit(trimws(gsub("([+;/&,])", " \\1 ", keys)), " +")
  vapply(tokens, function(words) {
    if (anyNA(words)) {
      return(NA_character_)
    }
    episodic_combined_read_words(words, character(0), con = con, decisions = decisions)
  }, character(1), USE.NAMES = FALSE)
}

#' Read the words of a name as markers and then a species
#'
#' The longest run of words that reads as a marker is tried first, and a
#' shorter one where what is left behind it does not read: `"ESBL E. coli"`
#' opens with `"ESBL-E"`, itself a name of the group, and is ESBL and
#' *E. coli*.
#'
#' @param words The words not read yet.
#' @param codes The marker codes read so far.
#' @param con,decisions As for `episodic_combined_read_names()`.
#' @return A single pathogen id, or `NA`.
#' @keywords internal
#' @noRd
episodic_combined_read_words <- function(words, codes, con, decisions) {
  if (length(words) == 0) {
    return(NA_character_)
  }
  for (n in rev(seq_len(min(length(words) - 1L, 6L)))) {
    code <- episodic_marker_code(paste(words[seq_len(n)], collapse = " "))
    if (is.na(code)) {
      next
    }
    rest <- words[-seq_len(n)]
    if (length(rest) > 1 && rest[1] %in% c("+", ";", "/", "&", ",")) {
      rest <- rest[-1]
    }
    id <- episodic_combined_read_words(rest, c(codes, code), con, decisions)
    if (!is.na(id)) {
      return(id)
    }
  }
  if (length(codes) == 0) {
    return(NA_character_)
  }
  species <- episodic_combined_species(paste(words, collapse = " "), codes, con, decisions)
  if (is.na(species)) {
    return(NA_character_)
  }
  read <- episodic_combined_compose(species, codes, con = con)
  if (length(read$no_meaning) > 0) NA_character_ else read$pathogen_id
}

#' What a name that ends in a marker would be read as, marker first
#'
#' `"K. pneumoniae NDM"` for `"NDM-K. pneumoniae"`: a suggestion for the
#' admin who decides on the name, never applied.
#'
#' @param names,con As for `episodic_combined_read_names()`.
#' @return A character vector of pathogen ids, `NA` where nothing reads.
#' @keywords internal
#' @noRd
episodic_combined_suggest <- function(names, con = NULL) {
  words <- strsplit(episodic_pathogen_key(names), " ", fixed = TRUE)
  decisions <- episodic_pathogen_decisions(con)
  vapply(words, function(w) {
    n <- length(w)
    if (n < 2 || anyNA(w)) {
      return(NA_character_)
    }
    turned <- vapply(seq_len(n - 1L), function(k) {
      if (is.na(episodic_marker_code(w[k + 1L])) &&
        is.na(episodic_marker_code(paste(w[(k + 1L):n], collapse = " ")))) {
        return(NA_character_)
      }
      paste(c(w[(k + 1L):n], w[seq_len(k)]), collapse = " ")
    }, character(1))
    turned <- turned[!is.na(turned)]
    if (length(turned) == 0) {
      return(NA_character_)
    }
    read <- episodic_combined_read_names(turned, con = con, decisions = decisions)
    read <- unique(read[!is.na(read)])
    if (length(read) == 1) read else NA_character_
  }, character(1), USE.NAMES = FALSE)
}

#' The species in a name that opens with a marker
#'
#' @param key The words left after the markers, normalised
#'   (`episodic_pathogen_key()`).
#' @param codes The marker codes in front of it.
#' @param con,decisions As for `episodic_combined_read_names()`.
#' @return A single pathogen id, or `NA`.
#' @keywords internal
#' @noRd
episodic_combined_species <- function(key, codes, con, decisions) {
  decided <- decisions[decisions$decision == "pathogen" & decisions$name_key == key, , drop = FALSE]
  if (nrow(decided) > 0) {
    return(episodic_pathogen_canonical(decided$pathogen_id[1], con = con)$pathogen_id)
  }
  literal <- episodic_pathogen_literal(con)
  at <- match(key, literal$key)
  if (!is.na(at)) {
    return(episodic_pathogen_canonical(literal$pathogen_id[at], con = con)$pathogen_id)
  }
  parts <- regmatches(key, regexec("^([a-z]|[a-z]{1,5}[.]) ?([a-z].*)$", key))[[1]]
  if (length(parts) == 0) {
    return(NA_character_)
  }
  genus <- sub(".", "", parts[2], fixed = TRUE)
  amr <- episodic_pathogen_amr_keys()
  hit <- startsWith(amr$key, genus) &
    endsWith(amr$key, paste0(" ", parts[3])) &
    nchar(gsub("[^ ]", "", amr$key)) == nchar(gsub("[^ ]", "", parts[3])) + 1L
  ids <- unique(episodic_pathogen_canonical(amr$pathogen_id[hit])$pathogen_id)
  ids <- ids[!is.na(ids)]
  meant <- vapply(
    ids,
    function(id) !anyNA(episodic_marker_group(codes, id)),
    logical(1)
  )
  ids <- ids[meant]
  if (length(ids) == 1) ids else NA_character_
}

#' The combined pathogens an instance follows
#'
#' None unless the instance names them: in its pathogen configuration, on
#' the rare-trigger list or in the `same_place` overrides
#' (`episodic_pathogen_config_apply()`, which brings the three together in
#' the pathogen configuration).
#'
#' @param pathogen_config The resolved pathogen configuration, or the
#'   stored one.
#' @return A character vector of pathogen ids.
#' @keywords internal
#' @noRd
episodic_combined_followed <- function(pathogen_config) {
  ids <- pathogen_config$combined_id
  unique(as.character(ids[!is.na(ids)]))
}

#' What a combined pathogen belongs to directly
#'
#' Every combined pathogen the instance follows that says less about the
#' same cases (CPE-*Klebsiella pneumoniae* for NDM-*Klebsiella
#' pneumoniae*), its species, and the group each of its markers puts it in.
#'
#' @param pathogen_id The id of a combined pathogen.
#' @param followed From `episodic_combined_followed()`.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @return A character vector of pathogen ids.
#' @keywords internal
#' @noRd
episodic_combined_parents <- function(pathogen_id, followed = character(0), con = NULL) {
  own <- episodic_combined_parse(pathogen_id)
  lineage <- episodic_taxon_lineage(own$taxon, con = con)
  groups <- episodic_marker_group(own$markers, own$taxon, con = con)
  covers <- vapply(setdiff(followed, pathogen_id), function(id) {
    other <- episodic_combined_parse(id)
    if (!other$taxon %in% lineage) {
      return(FALSE)
    }
    whole <- episodic_marker_catalogue()$rules
    whole <- whole[whole$whole_group & whole$group %in% groups, , drop = FALSE]
    all(other$markers %in% c(own$markers, whole$marker))
  }, logical(1))
  broader <- as.character(names(covers)[covers])
  n_markers <- vapply(
    broader, function(id) length(episodic_combined_parse(id)$markers), integer(1)
  )
  broader <- broader[order(-n_markers, broader)]
  unique(c(broader, own$taxon, groups[!is.na(groups)]))
}
