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

#' The normalised form a pathogen name is matched on
#'
#' Matching is literal, and this is all that "literal" forgives: letter
#' case, surrounding and repeated spaces, and the difference between a
#' hyphen, an underscore and a space (`"Influenza A-virus"`,
#' `"influenza a virus"`). Nothing else - no abbreviation is expanded, no
#' word dropped, no typo tolerated - because each of those is a guess,
#' and a guessed pathogen is a plausible-looking wrong result.
#'
#' @param x A character vector.
#' @return A character vector of the same length; `NA` stays `NA`.
#' @keywords internal
#' @noRd
episodic_pathogen_key <- function(x) {
  out <- tolower(enc2utf8(as.character(x)))
  out <- gsub("[-_]+", " ", out)
  out <- trimws(gsub("\\s+", " ", out))
  out[is.na(x)] <- NA_character_
  out
}

#' The pathogens EpiSODIC ships beside AMR
#'
#' Viruses, and groups defined by a resistance mechanism or a pathotype
#' (`inst/pathogens/`, built by `data-raw/pathogen_catalogue.R` from the
#' ICTV Virus Metadata Resource and NCBI Taxonomy). Read once per session.
#'
#' @return A list with `pathogens` (one row per entry) and `aliases` (`id`,
#'   `alias`, `language`).
#' @keywords internal
#' @noRd
episodic_pathogen_catalogue <- function() {
  if (!is.null(episodic_pathogen_cache$catalogue)) {
    return(episodic_pathogen_cache$catalogue)
  }
  read <- function(file) {
    path <- system.file("pathogens", file, package = "EpiSODIC")
    if (identical(path, "")) {
      path <- file.path("inst", "pathogens", file)
    }
    if (!file.exists(path)) {
      stop(
        "The pathogen catalogue file ", file, " is missing from this ",
        "installation of EpiSODIC; reinstall the package.",
        call. = FALSE
      )
    }
    utils::read.csv(
      path,
      stringsAsFactors = FALSE,
      na.strings = "",
      encoding = "UTF-8",
      colClasses = "character"
    )
  }
  catalogue <- list(
    pathogens = read("episodic_pathogens.csv"),
    aliases = read("episodic_pathogen_aliases.csv")
  )
  episodic_pathogen_cache$catalogue <- catalogue
  catalogue
}

episodic_pathogen_cache <- new.env(parent = emptyenv())

#' Every name in AMR, normalised, with the code it names
#'
#' Built once per session and AMR version: normalising every name in
#' `AMR::microorganisms` is the slow part of a lookup, and the table only
#' changes with AMR itself.
#'
#' @return A data frame with `key`, `pathogen_id` (the code as matched,
#'   which may be a synonym's) and `status`.
#' @keywords internal
#' @noRd
episodic_pathogen_amr_keys <- function() {
  version <- as.character(utils::packageVersion("AMR"))
  cached <- episodic_pathogen_cache$amr
  if (!is.null(cached) && identical(cached$version, version)) {
    return(cached$keys)
  }
  mo <- AMR::microorganisms
  keys <- data.frame(
    key = episodic_pathogen_key(mo$fullname),
    pathogen_id = as.character(mo$mo),
    status = mo$status,
    stringsAsFactors = FALSE
  )
  # Kingdom-level placeholders ("(unknown name)" and the like) are AMR's
  # way of saying it does not know, never a pathogen to count.
  keys <- keys[!grepl("^\\(", keys$key) & !startsWith(keys$pathogen_id, "UNKNOWN"), ]
  # Where two AMR records share a name, the accepted one is the name.
  keys <- keys[order(keys$status != "accepted"), ]
  keys <- keys[!duplicated(keys$key), ]
  episodic_pathogen_cache$amr <- list(version = version, keys = keys)
  keys
}

#' The name a pathogen had before its most recent rename
#'
#' For a pathogen counted under a name in `AMR::microorganisms`, the
#' synonym `AMR::mo_synonyms()` lists whose reference year is the latest
#' that is still earlier than the accepted name's own: *Mycoplasma
#' pneumoniae* (1963) for *Mycoplasmoides pneumoniae* (2018). A synonym
#' described after the accepted name (*Staphylococcus roterodami*, 2021,
#' for *Staphylococcus aureus*, 1884) is a later name folded into it, not
#' a name the pathogen once had, and is never shown. A pathogen from the
#' catalogue or one an admin added has no former name here, nor does one
#' whose synonyms or references carry no year.
#'
#' @param pathogen Formal pathogen names, as stored in `episodic_case`.
#' @return A character vector as long as `pathogen`: the former name, or
#'   `NA`.
#' @keywords internal
#' @noRd
episodic_pathogen_former_name <- function(pathogen) {
  version <- as.character(utils::packageVersion("AMR"))
  if (!identical(episodic_pathogen_cache$former_version, version)) {
    episodic_pathogen_cache$former <- new.env(parent = emptyenv())
    episodic_pathogen_cache$former_version <- version
  }
  cache <- episodic_pathogen_cache$former
  year <- function(ref) {
    y <- regmatches(ref, regexpr("[0-9]{4}", ref))
    if (length(y) == 0) NA_integer_ else as.integer(y)
  }
  vapply(pathogen, function(name) {
    if (is.na(name)) {
      return(NA_character_)
    }
    if (!is.null(cache[[name]])) {
      return(cache[[name]])
    }
    mo <- AMR::microorganisms
    at <- which(mo$fullname == name & mo$status == "accepted")
    former <- NA_character_
    if (length(at) == 1) {
      accepted_year <- year(mo$ref[at])
      synonyms <- AMR::mo_synonyms(as.character(mo$mo[at]), keep_synonyms = TRUE)
      if (!is.na(accepted_year) && length(synonyms) > 0) {
        years <- vapply(names(synonyms), year, integer(1))
        earlier <- which(!is.na(years) & years < accepted_year & synonyms != name)
        if (length(earlier) > 0) {
          former <- unname(synonyms[earlier[which.max(years[earlier])]])
        }
      }
    }
    cache[[name]] <- former
    former
  }, character(1), USE.NAMES = FALSE)
}

#' What the AMR package records about a pathogen
#'
#' Read from `AMR::microorganisms` on every call and never stored, so that
#' it always reflects the installed AMR. Only an id that is exactly an AMR
#' code is described: the catalogue's own entries and an admin's (`L_`)
#' have no AMR record, and an id is never passed through `AMR::as.mo()`,
#' which would guess at one.
#'
#' @param pathogen_id Pathogen ids, as stored in `episodic_case`.
#' @param lang Session language.
#' @return A data frame with one row per id: `pathogen_id`, `genus`,
#'   `family`, `gramstain` (AMR's phrase of Gram stain and morphology,
#'   translated), `morphology` (translated; only where AMR records a
#'   morphology but no Gram stain) and `snomed` (a list of SNOMED CT concept
#'   ids, empty when AMR lists none). Anything AMR does not record is `NA`.
#' @keywords internal
#' @noRd
episodic_pathogen_properties <- function(pathogen_id,
                                         lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  pathogen_id <- as.character(pathogen_id)
  n <- length(pathogen_id)
  out <- data.frame(
    pathogen_id = pathogen_id,
    genus = rep(NA_character_, n),
    family = rep(NA_character_, n),
    gramstain = rep(NA_character_, n),
    morphology = rep(NA_character_, n),
    stringsAsFactors = FALSE
  )
  out$snomed <- rep(list(character(0)), n)
  if (n == 0) {
    return(out)
  }
  # A species with a marker in front is described by the species.
  species <- vapply(pathogen_id, function(id) {
    if (episodic_is_combined(id)) episodic_combined_parse(id)$taxon else id
  }, character(1), USE.NAMES = FALSE)
  mo <- AMR::microorganisms
  at <- match(species, as.character(mo$mo))
  found <- which(!is.na(at))
  if (length(found) == 0) {
    return(out)
  }
  rows <- at[found]
  text <- function(x) {
    x <- as.character(x)
    x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_
    x
  }
  out$genus[found] <- text(mo$genus[rows])
  out$family[found] <- text(mo$family[rows])
  # AMR's own codes, so as.mo() inside these matches exactly; synonyms are
  # kept so that the record described is the one stored. AMR translates by
  # language alone, without a region.
  codes <- as.character(mo$mo[rows])
  language <- sub("[-_].*$", "", episodic_lang(lang))
  out$gramstain[found] <- AMR::mo_gramstain(
    codes,
    add_morphology = TRUE,
    language = language,
    keep_synonyms = TRUE
  )
  without <- is.na(out$gramstain[found])
  if (any(without)) {
    out$morphology[found[without]] <- AMR::mo_morphology(
      codes[without],
      language = language,
      keep_synonyms = TRUE
    )
  }
  out$snomed[found] <- lapply(mo$snomed[rows], function(codes) {
    codes <- as.character(codes)
    unique(codes[!is.na(codes) & nzchar(codes)])
  })
  out
}

#' The pathogens an admin added to this instance
#'
#' @param con A [DBI::DBIConnection-class], or `NULL` for none.
#' @return A data frame with `pathogen_id` (`L_<custom_id>`), `name`,
#'   `parent_id`, `definition`, `created_at` and `username`.
#' @keywords internal
#' @noRd
episodic_pathogen_custom <- function(con) {
  empty <- data.frame(
    pathogen_id = character(0),
    name = character(0),
    parent_id = character(0),
    definition = character(0),
    created_at = character(0),
    username = character(0),
    stringsAsFactors = FALSE
  )
  if (is.null(con)) {
    return(empty)
  }
  rows <- episodic_db_get_query(
    con,
    "SELECT c.custom_id, c.name, c.parent_id, c.definition, c.created_at,
            u.username
       FROM episodic_pathogen_custom c
       JOIN episodic_app_user u ON u.user_id = c.user_id
      ORDER BY c.custom_id"
  )
  if (nrow(rows) == 0) {
    return(empty)
  }
  data.frame(
    pathogen_id = paste0("L_", rows$custom_id),
    name = as.character(rows$name),
    parent_id = as.character(rows$parent_id),
    definition = as.character(rows$definition),
    created_at = as.character(rows$created_at),
    username = as.character(rows$username),
    stringsAsFactors = FALSE
  )
}

#' Every name that resolves on a literal match, and what it resolves to
#'
#' The catalogue's names and aliases, this instance's own pathogens, and
#' every name in AMR. Earlier sources win where a name occurs in more
#' than one: an admin's own pathogen is never shadowed by an AMR name
#' spelled the same, and the catalogue is built so that none of its names
#' is an AMR name (`data-raw/pathogen_catalogue.R` refuses one).
#'
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @return A data frame with `key`, `pathogen_id` (as matched) and
#'   `method` (`"custom"`, `"catalogue"` or `"amr"`).
#' @keywords internal
#' @noRd
episodic_pathogen_literal <- function(con = NULL) {
  catalogue <- episodic_pathogen_catalogue()
  custom <- episodic_pathogen_custom(con)
  amr <- episodic_pathogen_amr_keys()
  # Every run asks several times, and only an admin's own pathogens can
  # differ between two calls of one session.
  made_from <- list(
    amr = as.character(utils::packageVersion("AMR")),
    name = custom$name,
    pathogen_id = custom$pathogen_id
  )
  cached <- episodic_pathogen_cache$literal
  if (!is.null(cached) && identical(cached$made_from, made_from)) {
    return(cached$literal)
  }
  out <- rbind(
    data.frame(
      key = episodic_pathogen_key(custom$name),
      pathogen_id = custom$pathogen_id,
      method = rep("custom", nrow(custom)),
      stringsAsFactors = FALSE
    ),
    data.frame(
      key = episodic_pathogen_key(c(catalogue$pathogens$name, catalogue$aliases$alias)),
      pathogen_id = c(catalogue$pathogens$id, catalogue$aliases$id),
      method = "catalogue",
      stringsAsFactors = FALSE
    ),
    data.frame(
      key = amr$key,
      pathogen_id = amr$pathogen_id,
      method = "amr",
      stringsAsFactors = FALSE
    )
  )
  out <- out[!duplicated(out$key), , drop = FALSE]
  episodic_pathogen_cache$literal <- list(made_from = made_from, literal = out)
  out
}

#' The pathogen an id is counted under, and its formal name
#'
#' An AMR code is followed to the currently accepted name, so that every
#' former name of a species is counted under the one it has now (an AMR
#' record and its code never change; a renamed species has a new record,
#' and the old one is marked a synonym). A catalogue id and an admin's own
#' pathogen are their own; a combined pathogen follows its species
#' (`episodic_combined_canonical()`).
#'
#' @param ids A character vector of pathogen ids.
#' @param con A [DBI::DBIConnection-class], or `NULL`; needed for `L_` ids.
#' @return A data frame with `id`, `pathogen_id` (the id counted under)
#'   and `pathogen` (its formal name), one row per element of `ids`. An id
#'   nothing knows gets `NA` in both.
#' @keywords internal
#' @noRd
episodic_pathogen_canonical <- function(ids, con = NULL) {
  ids <- as.character(ids)
  out <- data.frame(
    id = ids,
    pathogen_id = rep(NA_character_, length(ids)),
    pathogen = rep(NA_character_, length(ids)),
    stringsAsFactors = FALSE
  )
  if (length(ids) == 0) {
    return(out)
  }
  catalogue <- episodic_pathogen_catalogue()$pathogens
  at <- match(ids, catalogue$id)
  hit <- !is.na(at)
  out$pathogen_id[hit] <- catalogue$id[at[hit]]
  out$pathogen[hit] <- catalogue$name[at[hit]]

  local <- !is.na(ids) & startsWith(ids, "L_") & !hit
  if (any(local)) {
    custom <- episodic_pathogen_custom(con)
    at <- match(ids[local], custom$pathogen_id)
    out$pathogen_id[local] <- custom$pathogen_id[at]
    out$pathogen[local] <- custom$name[at]
  }

  combined <- episodic_is_combined(ids) & !hit
  if (any(combined)) {
    out[combined, c("pathogen_id", "pathogen")] <-
      episodic_combined_canonical(ids[combined], con = con)
  }

  amr <- !hit & !local & !combined & !is.na(ids)
  if (any(amr)) {
    mo <- AMR::microorganisms
    known <- ids[amr] %in% as.character(mo$mo)
    wanted <- unique(ids[amr][known])
    if (length(wanted) > 0) {
      accepted <- suppressWarnings(suppressMessages(
        as.character(AMR::as.mo(wanted, keep_synonyms = FALSE, info = FALSE))
      ))
      names(accepted) <- wanted
      rows <- which(amr)[known]
      out$pathogen_id[rows] <- unname(accepted[ids[rows]])
      out$pathogen[rows] <- mo$fullname[match(out$pathogen_id[rows], as.character(mo$mo))]
    }
  }
  out
}

#' What the matcher would suggest for a name it will not resolve
#'
#' Never applied: a suggestion is shown to an admin, who decides. A name
#' that ends in a marker (`"K. pneumoniae NDM"`) suggests what it would be
#' read as with the marker in front. Then the
#' catalogue is asked, by its names and aliases occurring as whole
#' words inside the name (a laboratory writes `"Mazelenvirus IgM (CLIA)"`,
#' not `"Mazelenvirus"`), or else opening a word; the longest such name
#' wins. AMR is asked
#' otherwise, through `AMR::as.mo()`, with its matching score.
#'
#' @param names A character vector of reported names.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @return A data frame with `suggestion_id` and `suggestion_score`
#'   (`NA` where the catalogue made the suggestion, or nothing did), one
#'   row per element of `names`.
#' @keywords internal
#' @noRd
episodic_pathogen_suggest <- function(names, con = NULL) {
  out <- data.frame(
    suggestion_id = rep(NA_character_, length(names)),
    suggestion_score = rep(NA_real_, length(names)),
    stringsAsFactors = FALSE
  )
  if (length(names) == 0) {
    return(out)
  }
  keys <- episodic_pathogen_key(names)
  catalogue <- episodic_pathogen_catalogue()
  custom <- episodic_pathogen_custom(con)
  candidates <- data.frame(
    key = episodic_pathogen_key(c(
      custom$name,
      catalogue$pathogens$name,
      catalogue$aliases$alias
    )),
    pathogen_id = c(custom$pathogen_id, catalogue$pathogens$id, catalogue$aliases$id),
    stringsAsFactors = FALSE
  )
  # Both sides without punctuation, so "Rhinovirus/enterovirus" finds
  # the name written with a slash.
  strip <- function(x) trimws(gsub("\\s+", " ", gsub("[^[:alnum:] ]+", " ", x)))
  candidates$key <- strip(candidates$key)
  candidates <- candidates[nzchar(candidates$key) & !duplicated(candidates$key), ]
  candidates <- candidates[order(-nchar(candidates$key)), ]
  padded <- paste0(" ", strip(keys), " ")
  out$suggestion_id <- episodic_combined_suggest(names, con = con)
  for (i in seq_along(keys)) {
    if (is.na(keys[i]) || !is.na(out$suggestion_id[i])) {
      next
    }
    found <- which(vapply(
      candidates$key,
      function(k) grepl(paste0(" ", k, " "), padded[i], fixed = TRUE),
      logical(1)
    ))
    # Dutch and German write a test as one word ("Mazelenvirusserologie"),
    # so a name may also open a word; only names of five characters or
    # more, so that an abbreviation does not open every word it starts.
    if (length(found) == 0) {
      found <- which(vapply(
        candidates$key,
        function(k) nchar(k) >= 5 && grepl(paste0(" ", k), padded[i], fixed = TRUE),
        logical(1)
      ))
    }
    if (length(found) > 0) {
      out$suggestion_id[i] <- candidates$pathogen_id[found[1]]
    }
  }

  ask_amr <- which(is.na(out$suggestion_id) & !is.na(keys))
  if (length(ask_amr) > 0) {
    mo <- suppressWarnings(suppressMessages(
      as.character(AMR::as.mo(names[ask_amr], keep_synonyms = TRUE, info = FALSE))
    ))
    usable <- !is.na(mo) & !startsWith(mo, "UNKNOWN")
    if (any(usable)) {
      rows <- ask_amr[usable]
      out$suggestion_id[rows] <- mo[usable]
      fullnames <- AMR::microorganisms$fullname[
        match(mo[usable], as.character(AMR::microorganisms$mo))
      ]
      score <- suppressWarnings(suppressMessages(
        AMR::mo_matching_score(names[rows], fullnames)
      ))
      score <- as.numeric(score)
      score[!is.finite(score) | score < 0 | score > 1] <- NA_real_
      out$suggestion_score[rows] <- score
    }
  }
  out
}

#' A pathogen's taxonomy, from domain to subspecies
#'
#' A bacterium or fungus is described by `AMR::microorganisms`, a virus by
#' EpiSODIC's catalogue (from the ICTV Virus Metadata Resource). A group
#' defined by a resistance mechanism or pathotype, and a species with a
#' marker, take the taxonomy of the taxon they belong to. A rank the source
#' leaves empty is left out, and so is a domain that only repeats the
#' kingdom (AMR gives fungi the domain "Fungi").
#'
#' @param pathogen_id One pathogen id.
#' @param lang Session language.
#' @return A data frame, with attribute `source` (`"AMR"` or the ICTV
#'   release), with `rank` (`domain`, `realm`, `kingdom`, `phylum`,
#'   `class`, `order`, `family`, `genus`, `species`, `subspecies` or
#'   a virus's `subphylum`, `suborder`, `subfamily` or `subgenus`, or
#'   `serovar` (a Salmonella serovar, its genus alone in italics), then
#'   `gramstain`, `oxygen`, `yeast` or `genome`), `value` and `italic`
#'   (set in italics: a virus's every rank, otherwise family and lower). No rows when
#'   neither source knows the pathogen.
#' @keywords internal
#' @noRd
episodic_pathogen_taxonomy <- function(pathogen_id,
                                       lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  out <- data.frame(rank = character(0), value = character(0), italic = logical(0), stringsAsFactors = FALSE)
  if (length(pathogen_id) != 1 || is.na(pathogen_id) || !nzchar(pathogen_id)) {
    return(out)
  }
  id <- as.character(pathogen_id)
  if (episodic_is_combined(id)) {
    id <- episodic_combined_parse(id)$taxon
  }
  catalogue <- episodic_pathogen_catalogue()$pathogens
  entry <- catalogue[catalogue$id == id, , drop = FALSE]
  if (nrow(entry) == 1 && identical(entry$kind, "group") && !is.na(entry$parent)) {
    id <- entry$parent
    entry <- catalogue[catalogue$id == id, , drop = FALSE]
  }
  add <- function(out, rank, value, italic = FALSE) {
    value <- as.character(value)
    if (length(value) != 1 || is.na(value) || !nzchar(trimws(value))) {
      return(out)
    }
    rbind(out, data.frame(rank = rank, value = value, italic = italic, stringsAsFactors = FALSE))
  }

  if (nrow(entry) == 1 && identical(entry$kind, "virus")) {
    for (rank in c("realm", "kingdom", "phylum", "subphylum", "class", "order", "suborder", "family", "subfamily")) {
      # ICTV sets every taxon name in italics (Code, rules 3.25 and 3.26) and
      # never abbreviates one.
      out <- add(out, rank, entry[[paste0("ictv_", rank)]], italic = TRUE)
    }
    single <- function(x) if (is.na(x) || grepl("|", x, fixed = TRUE)) NA_character_ else x
    species <- single(entry$ictv_species)
    # An ICTV species name begins with its genus.
    genus <- if (!is.na(single(entry$ictv_genus))) single(entry$ictv_genus) else sub(" .*$", "", species)
    out <- add(out, "genus", genus, italic = TRUE)
    out <- add(out, "subgenus", entry$ictv_subgenus, italic = TRUE)
    out <- add(out, "species", species, italic = TRUE)
    out <- add(out, "genome", entry$ictv_genome)
    attr(out, "source") <- entry$taxonomy_source
    return(out)
  }

  mo <- AMR::microorganisms
  at <- match(id, as.character(mo$mo))
  if (is.na(at)) {
    return(out)
  }
  row <- mo[at, , drop = FALSE]
  text <- function(x) as.character(x)[1]
  if (!identical(text(row$domain), text(row$kingdom))) {
    out <- add(out, "domain", text(row$domain))
  }
  for (rank in c("kingdom", "phylum", "class", "order", "family")) {
    out <- add(out, rank, text(row[[rank]]), italic = rank == "family")
  }
  out <- add(out, "genus", text(row$genus), italic = TRUE)
  # Below the genus row the genus is abbreviated, as a lineage writes it:
  # E. coli, S. enterica subsp. enterica.
  initial <- paste0(substr(text(row$genus), 1, 1), ".")
  if (nzchar(text(row$species))) {
    out <- add(out, "species", paste(initial, text(row$species)), italic = TRUE)
  }
  if (nzchar(text(row$subspecies))) {
    # A Salmonella serovar is capitalised and, by convention, named without
    # its species: Salmonella Kentucky, set with only the genus in italics.
    serovar <- identical(text(row$genus), "Salmonella") && grepl("^[[:upper:]]", text(row$subspecies))
    out <- if (serovar) {
      add(out, "serovar", paste(text(row$genus), text(row$subspecies)))
    } else {
      add(out, "subspecies", paste(initial, text(row$species), "subsp.", text(row$subspecies)), italic = TRUE)
    }
  }
  code <- text(row$mo)
  language <- sub("[-_].*$", "", episodic_lang(lang))
  if (identical(text(row$kingdom), "Fungi")) {
    yeast <- AMR::mo_is_yeast(code, keep_synonyms = TRUE)
    if (!is.na(yeast)) {
      out <- add(out, "yeast", episodic_tr(if (yeast) "misc.yes" else "misc.no", lang = lang))
    }
  } else {
    out <- add(out, "gramstain", AMR::mo_gramstain(code, add_morphology = TRUE, language = language, keep_synonyms = TRUE))
  }
  oxygen <- text(row$oxygen_tolerance)
  if (!is.na(oxygen) && nzchar(oxygen)) {
    out <- add(out, "oxygen", episodic_tr(paste0("pv.tax.oxygen.", gsub("[^a-z]+", "_", oxygen)), lang = lang))
  }
  attr(out, "source") <- "AMR"
  out
}
