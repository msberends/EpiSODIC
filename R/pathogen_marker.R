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

#' The markers EpiSODIC reads, and the group each puts a case in
#'
#' `inst/pathogens/episodic_markers.csv` and its aliases, built by
#' `data-raw/pathogen_markers.R`, read once per session.
#'
#' @return A list with `rules` (one row per marker and group: `marker`,
#'   `label`, `group` (`NA` for a marker that adds a case to none),
#'   `taxon` (what a species has to lie within), `numbered`,
#'   `whole_group`, `source`, and `scope`, the taxon the group's cases
#'   count towards), `markers` (one row per marker, in
#'   the table's order), `numbered` (the spellings a variant number may
#'   follow), `spelled` (every spelling read as a marker, as
#'   written) and `spellings` (marker codes named by the matching form of
#'   those, `episodic_marker_key()`).
#' @keywords internal
#' @noRd
episodic_marker_catalogue <- function() {
  if (!is.null(episodic_pathogen_cache$markers)) {
    return(episodic_pathogen_cache$markers)
  }
  read <- function(file) {
    path <- system.file("pathogens", file, package = "EpiSODIC")
    if (identical(path, "")) {
      path <- file.path("inst", "pathogens", file)
    }
    if (!file.exists(path)) {
      stop(
        "The marker table ", file, " is missing from this installation of ",
        "EpiSODIC; reinstall the package.",
        call. = FALSE
      )
    }
    utils::read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")
  }
  rules <- read("episodic_markers.csv")
  aliases <- read("episodic_marker_aliases.csv")
  catalogue <- episodic_pathogen_catalogue()
  rules$group[!nzchar(rules$group)] <- NA_character_
  rules$taxon[!nzchar(rules$taxon)] <- NA_character_
  rules$scope <- catalogue$pathogens$parent[match(rules$group, catalogue$pathogens$id)]
  markers <- rules[!duplicated(rules$marker), c("marker", "label", "numbered", "whole_group")]
  rownames(markers) <- NULL
  # A group's names in the catalogue ("ESBL producing Enterobacterales",
  # "SARM") are spellings of the marker that is the group itself.
  whole <- rules[rules$whole_group, , drop = FALSE]
  group_names <- rbind(
    data.frame(id = catalogue$pathogens$id, name = catalogue$pathogens$name),
    data.frame(id = catalogue$aliases$id, name = catalogue$aliases$alias)
  )
  group_names <- group_names[group_names$id %in% whole$group, , drop = FALSE]
  spelled <- rbind(
    data.frame(marker = markers$marker, spelling = markers$label),
    data.frame(marker = aliases$marker, spelling = aliases$alias),
    data.frame(
      marker = whole$marker[match(group_names$id, whole$group)],
      spelling = group_names$name
    )
  )
  spelled <- spelled[order(match(spelled$marker, markers$marker)), , drop = FALSE]
  spelled <- spelled[!duplicated(spelled), , drop = FALSE]
  rownames(spelled) <- NULL
  keys <- episodic_marker_key(spelled$spelling)
  spellings <- stats::setNames(spelled$marker, keys)[!duplicated(keys)]
  numbered <- unique(markers$marker[markers$numbered])
  out <- list(
    numbered = spellings[spellings %in% numbered],
    rules = rules, markers = markers, spelled = spelled, spellings = spellings
  )
  episodic_pathogen_cache$markers <- out
  out
}

#' The normalised form a marker is matched on
#'
#' Letter case, spaces, hyphens, underscores and any other punctuation do
#' not matter (`"OXA-48"`, `"oxa48"`, `"van A"`), nor does the gene prefix
#' `bla` in front, nor a word behind that only says the marker was found
#' (`"NDM positive"`, `"ESBL-producing"`, `"NDM+"`). Anything else stays,
#' so that `"NDM negative"` never reads as NDM.
#'
#' @param x A character vector.
#' @return A character vector of the same length; `NA` stays `NA`.
#' @keywords internal
#' @noRd
episodic_marker_key <- function(x) {
  out <- episodic_pathogen_key(x)
  out <- gsub("\u03b2", "beta", out, fixed = TRUE)
  out <- sub("^bla ?", "", out)
  found <- paste(
    c(
      "positive", "pos", "producing", "producer", # English
      "positief", "producerend", "producerende", # Dutch
      "positiv", "bildend", "bildende", "bildender", "produzierend", "produzierende", # German
      "positif", "positivo" # French, Spanish
    ),
    collapse = "|"
  )
  out <- sub(paste0("( (", found, ")| ?[+])$"), "", out)
  out <- gsub("[^[:alnum:]+]+", "", out)
  out[is.na(x)] <- NA_character_
  out
}

#' Which marker each spelling names
#'
#' @param x A character vector of single markers.
#' @return A character vector of marker codes (`"OXA48"`), `NA` where the
#'   spelling names no marker in the table.
#' @keywords internal
#' @noRd
episodic_marker_code <- function(x) {
  table <- episodic_marker_catalogue()
  keys <- episodic_marker_key(x)
  out <- unname(table$spellings[keys])
  # OXA-48-like and OXA-23-type are the family of the enzyme named.
  stem <- sub("(like|type|group)$", "", keys)
  open <- which(is.na(out) & !is.na(keys))
  out[open] <- unname(table$spellings[stem[open]])
  open <- which(is.na(out) & !is.na(keys))
  if (length(open) > 0) {
    # A variant number behind a family of enzymes: NDM-1, OXA-143.
    bare <- sub("[0-9]+$", "", stem[open])
    bare[bare == stem[open]] <- NA_character_
    out[open] <- unname(table$numbered[bare])
  }
  out
}

#' The separate markers in one value of the `marker` column
#'
#' @param x A character vector: one or more markers, separated by
#'   semicolons.
#' @return A list of character vectors, one per element of `x`; empty for
#'   `NA` and for a value holding no marker.
#' @keywords internal
#' @noRd
episodic_marker_split <- function(x) {
  lapply(strsplit(as.character(x), ";", fixed = TRUE), function(parts) {
    parts <- trimws(parts)
    parts[!is.na(parts) & nzchar(parts)]
  })
}

#' The taxa a pathogen lies within
#'
#' Its own id and, from AMR's taxonomy, those of its species, the complex
#' named after that species, its genus, family and order; for a pathogen of the catalogue or an admin's own,
#' those of what it belongs to. Asked only to decide whether a marker has
#' a meaning for a species (is this an Enterobacterales?) and whether two
#' names can be one organism, never to count a species under its genus.
#'
#' @param pathogen_id A single pathogen id.
#' @param con A [DBI::DBIConnection-class], or `NULL`; needed for `L_`
#'   ids.
#' @return A character vector of ids, `pathogen_id` first.
#' @keywords internal
#' @noRd
episodic_taxon_lineage <- function(pathogen_id, con = NULL) {
  out <- character(0)
  at <- pathogen_id
  while (length(at) == 1 && !is.na(at) && !at %in% out) {
    out <- c(out, at)
    combined <- episodic_combined_parse(at)
    at <- if (!is.null(combined)) {
      combined$taxon
    } else if (startsWith(at, "L_")) {
      custom <- episodic_pathogen_custom(con)
      custom$parent_id[match(at, custom$pathogen_id)]
    } else {
      catalogue <- episodic_pathogen_catalogue()$pathogens
      if (at %in% catalogue$id) {
        catalogue$parent[match(at, catalogue$id)]
      } else {
        out <- c(out, episodic_taxon_lineage_amr(at))
        NA_character_
      }
    }
  }
  unique(out)
}

#' The species, complex, genus, family and order an AMR code lies within
#' @keywords internal
#' @noRd
episodic_taxon_lineage_amr <- function(mo_code) {
  version <- as.character(utils::packageVersion("AMR"))
  if (!identical(episodic_pathogen_cache$lineage_version, version)) {
    episodic_pathogen_cache$lineage <- new.env(parent = emptyenv())
    episodic_pathogen_cache$lineage_version <- version
  }
  cache <- episodic_pathogen_cache$lineage
  if (!is.null(cache[[mo_code]])) {
    return(cache[[mo_code]])
  }
  mo <- AMR::microorganisms
  row <- match(mo_code, as.character(mo$mo))
  out <- character(0)
  if (!is.na(row)) {
    text <- function(x) if (is.na(x)) "" else as.character(x)
    genus <- text(mo$genus[row])
    species <- text(mo$species[row])
    binomial <- nzchar(genus) && nzchar(species)
    names <- c(
      if (binomial) paste(genus, species),
      if (binomial) paste(genus, species, "complex"),
      genus, text(mo$family[row]), text(mo$order[row])
    )
    ranks <- c(if (binomial) c("species", "species group"), "genus", "family", "order")
    for (i in which(nzchar(names))) {
      at <- which(mo$fullname == names[i] & mo$status == "accepted" & mo$rank == ranks[i])
      out <- c(out, as.character(mo$mo[at]))
    }
  }
  cache[[mo_code]] <- out
  out
}

#' The group a marker puts a species in
#'
#' @param codes Marker codes.
#' @param taxon A single pathogen id: the species.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @return A character vector of group ids, one per element of `codes`,
#'   `NA` where the marker has no meaning for that species.
#' @keywords internal
#' @noRd
episodic_marker_group <- function(codes, taxon, con = NULL) {
  rules <- episodic_marker_catalogue()$rules
  rules <- rules[rules$taxon %in% episodic_taxon_lineage(taxon, con = con), , drop = FALSE]
  rules$group[match(codes, rules$marker)]
}

#' What a case is counted under, given its species and its markers
#'
#' The one place the `marker` column is read. A marker that names no
#' marker in the table, or that has no meaning for the species of its row,
#' changes nothing about the case, which stays counted under its species;
#' it is returned in `unread`, for the caller to report.
#'
#' @param pathogen_id,pathogen What each row's name resolved to.
#' @param marker The rows' `marker` values, `NULL` for none.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @return A list: `resolved` (a data frame with `pathogen_id` and
#'   `pathogen`, one row per case) and `unread` (a data frame with
#'   `marker` as delivered, `pathogen` it came with, `reason`
#'   (`"unknown"` or `"no_meaning"`) and `n`, the number of rows).
#' @keywords internal
#' @noRd
episodic_marker_apply <- function(pathogen_id, pathogen, marker, con = NULL) {
  resolved <- data.frame(
    pathogen_id = as.character(pathogen_id),
    pathogen = as.character(pathogen),
    stringsAsFactors = FALSE
  )
  unread <- data.frame(
    marker = character(0), pathogen = character(0),
    reason = character(0), n = integer(0), stringsAsFactors = FALSE
  )
  given <- if (is.null(marker)) logical(nrow(resolved)) else episodic_marker_given(marker)
  if (!any(given)) {
    return(list(resolved = resolved, unread = unread))
  }
  rows <- which(given & !is.na(resolved$pathogen_id))
  value <- as.character(marker)[rows]
  pairs <- data.frame(id = resolved$pathogen_id[rows], marker = value, stringsAsFactors = FALSE)
  distinct <- unique(pairs)
  at <- match(
    paste(pairs$id, pairs$marker, sep = "\r"),
    paste(distinct$id, distinct$marker, sep = "\r")
  )
  n_rows <- tabulate(at, nbins = nrow(distinct))
  ids <- distinct$id
  for (i in seq_len(nrow(distinct))) {
    parts <- unique(episodic_marker_split(distinct$marker[i])[[1]])
    codes <- episodic_marker_code(parts)
    read <- episodic_combined_compose(distinct$id[i], codes[!is.na(codes)], con = con)
    ids[i] <- read$pathogen_id
    lost <- c(which(is.na(codes)), which(codes %in% read$no_meaning))
    if (length(lost) > 0) {
      unread <- rbind(unread, data.frame(
        marker = parts[lost],
        pathogen = resolved$pathogen[rows[match(i, at)]],
        reason = ifelse(is.na(codes[lost]), "unknown", "no_meaning"),
        n = n_rows[i],
        stringsAsFactors = FALSE
      ))
    }
  }
  names <- episodic_pathogen_canonical(ids, con = con)
  resolved$pathogen_id[rows] <- names$pathogen_id[at]
  resolved$pathogen[rows] <- names$pathogen[at]
  if (nrow(unread) > 0) {
    unread <- stats::aggregate(n ~ marker + pathogen + reason, data = unread, FUN = sum)
    unread <- unread[order(-unread$n, unread$marker, unread$pathogen), , drop = FALSE]
    rownames(unread) <- NULL
  }
  list(resolved = resolved, unread = unread)
}

#' Which rows carry a marker at all
#'
#' @param marker The `marker` column.
#' @return A logical vector: `FALSE` for `NA` and for a value that is
#'   empty or holds only separators.
#' @keywords internal
#' @noRd
episodic_marker_given <- function(marker) {
  text <- gsub("[;[:space:]]+", "", as.character(marker))
  !is.na(text) & nzchar(text)
}

#' Say in the run's log which markers could not be read
#'
#' `warn` lines: the cases count towards their species, and towards no
#' group the marker may have stood for.
#'
#' @param unread From `episodic_marker_apply()`.
#' @return Invisible `NULL`.
#' @keywords internal
#' @noRd
episodic_marker_trace <- function(unread) {
  describe <- function(rows) {
    paste0(
      "\"", rows$marker, "\" with ", rows$pathogen, " (", rows$n, " case row(s))",
      collapse = ", "
    )
  }
  unknown <- unread[unread$reason == "unknown", , drop = FALSE]
  if (nrow(unknown) > 0) {
    episodic_trace(
      "Marker(s) not recognised, their cases counted towards the species only: ",
      describe(unknown),
      ". episodic_pathogen_marker_table() lists the markers that are read.",
      severity = "warn"
    )
  }
  no_meaning <- unread[unread$reason == "no_meaning", , drop = FALSE]
  if (nrow(no_meaning) > 0) {
    episodic_trace(
      "Marker(s) that put no case of their species in a group, so counted ",
      "towards the species only: ",
      describe(no_meaning),
      severity = "warn"
    )
  }
  invisible(NULL)
}

#' The markers EpiSODIC reads, and the group each puts a case in
#'
#' The case data's optional `marker` column (see [episodic_case_data])
#' carries what a laboratory knows about an isolate beyond its species: a
#' resistance gene, an enzyme, or the group itself. This is the table it
#' is read with, and the one a pathogen name that opens with a marker
#' (`"NDM-K. pneumoniae"`) is read with as well.
#'
#' A marker puts a case in a group only where the species lies within the
#' taxon the group belongs to: NDM in *Klebsiella pneumoniae* makes it a
#' carbapenemase-producing Enterobacterales, in *Pseudomonas aeruginosa* a
#' carbapenemase-producing *P. aeruginosa*, and in *Staphylococcus aureus*
#' nothing. A marker that is not in the table, or has no meaning for the
#' species of its row, is reported by the run and by
#' [episodic_check_cases()], and the case still counts towards its species.
#'
#' Letter case, spaces, hyphens and other punctuation do not matter; `bla`
#' in front (`blaNDM`) and a word behind that says the marker was found
#' (`NDM positive`, `ESBL-producing`) are allowed; and a variant number
#' behind NDM, KPC, VIM, IMP, OXA or CTX-M is read as the enzyme itself, as
#' is `like` (`OXA-23-like`).
#'
#' Any OXA is read as a carbapenemase, except two that say nothing about
#' one and add the case to no group: OXA-1, a penicillinase found in 149 of
#' 293 ESBL-producing *Escherichia coli* (Livermore et al. 2019), and
#' OXA-51-like, which every *Acinetobacter baumannii* has by nature
#' (Turton et al. 2006). Of the many numbers in the OXA-51-like family the
#' table knows those that `spellings = TRUE` lists; another one is read as
#' a carbapenemase, so leave it out of the column. TEM and SHV are not
#' read: not every one of them is an ESBL.
#'
#' @param spellings Whether to return every spelling read as a marker (one
#'   row each) rather than the markers.
#' @return A data frame. By default one row per marker and group: `marker`,
#'   `label`, `group` and `group_name` (the pathogen of
#'   [episodic_pathogen_catalogue_table()] the case is counted under, `NA`
#'   for a marker that is known and adds a case to none), `taxon` (what the
#'   species must lie within) and `source`. With
#'   `spellings = TRUE`: `marker` and `spelling`.
#' @references
#' EUCAST guidelines for detection of resistance mechanisms and specific
#' resistances of clinical and/or epidemiological importance, version 2.01.
#' European Committee on Antimicrobial Susceptibility Testing, July 2017.
#'
#' Pitout JDD, Peirano G, Kock MM, Strydom KA, Matsumura Y. The global
#' ascendency of OXA-48-type carbapenemases. Clin Microbiol Rev
#' 2019;33(1):e00102-19. \doi{10.1128/CMR.00102-19} (abstract: the enzymes
#' read as OXA-48-like)
#'
#' Evans BA, Amyes SGB. OXA \eqn{\beta}-lactamases. Clin Microbiol Rev
#' 2014;27(2):241-63. \doi{10.1128/CMR.00117-13} (abstract)
#'
#' Antunes NT, Lamoureaux TL, Toth M, Stewart NK, Frase H, Vakulenko SB.
#' Class D \eqn{\beta}-lactamases: are they all carbapenemases? Antimicrob
#' Agents Chemother 2014;58(4):2119-25. \doi{10.1128/AAC.02522-13}
#' (abstract)
#'
#' Livermore DM, Day M, Cleary P, et al. OXA-1 \eqn{\beta}-lactamase and
#' non-susceptibility to penicillin/\eqn{\beta}-lactamase inhibitor
#' combinations among ESBL-producing *Escherichia coli*. J Antimicrob
#' Chemother 2019;74(2):326-33. \doi{10.1093/jac/dky453} (abstract)
#'
#' Turton JF, Woodford N, Glover J, Yarde S, Kaufmann ME, Pitt TL.
#' Identification of *Acinetobacter baumannii* by detection of the
#' blaOXA-51-like carbapenemase gene intrinsic to this species. J Clin
#' Microbiol 2006;44(8):2974-6. \doi{10.1128/JCM.01021-06} (abstract)
#'
#' Kaper JB, Nataro JP, Mobley HL. Pathogenic *Escherichia coli*. Nat Rev
#' Microbiol 2004;2:123-40. \doi{10.1038/nrmicro818} (the catalogue's
#' source for STEC; its full text was not verified for this table)
#' @seealso [episodic_pathogen_catalogue_table()], `vignette("data-format")`
#' @examples
#' unique(episodic_pathogen_marker_table()[, c("label", "group_name", "taxon")])
#' @export
episodic_pathogen_marker_table <- function(spellings = FALSE) {
  table <- episodic_marker_catalogue()
  if (isTRUE(spellings)) {
    return(table$spelled)
  }
  rules <- table$rules
  data.frame(
    marker = rules$marker,
    label = rules$label,
    group = rules$group,
    group_name = episodic_pathogen_canonical(rules$group)$pathogen,
    taxon = episodic_pathogen_canonical(rules$taxon)$pathogen,
    source = rules$source,
    stringsAsFactors = FALSE
  )
}
