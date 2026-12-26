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

#' Every pathogen that belongs to another, and what it belongs to
#'
#' The links that make a case count towards more than its own pathogen:
#' the catalogue's `parent` column (Norovirus genogroup II to Norovirus,
#' MRSA to *Staphylococcus aureus*, CPE to Enterobacterales), the parent an
#' admin gave a pathogen of this instance's own, and, for a species with a
#' marker, both the species and the group the marker table puts it in
#' (`episodic_combined_parents()`). Only these: a species in AMR does not
#' belong to its genus here, because counting every *Klebsiella pneumoniae*
#' under *Klebsiella* is a decision about surveillance, not a fact of
#' taxonomy, and nobody made it.
#'
#' A pathogen can therefore belong to several others at once, of which
#' neither belongs to the other: NDM-*Klebsiella pneumoniae* to *Klebsiella
#' pneumoniae* and to CPE.
#'
#' A parent named by an AMR code is followed to the name currently
#' accepted, as a case's own pathogen is (`episodic_pathogen_canonical()`).
#'
#' @param con A [DBI::DBIConnection-class], or `NULL` for the catalogue
#'   alone.
#' @param combined Ids of combined pathogens to include, beside those that
#'   cases on file are counted under and those the instance follows.
#' @return A data frame with `pathogen_id`, `ancestor_id` and `ancestor`
#'   (its formal name): one row for every pathogen and every pathogen it
#'   belongs to, directly or along a chain, nearest first.
#' @keywords internal
#' @noRd
episodic_pathogen_ancestry <- function(con = NULL, combined = character(0)) {
  catalogue <- episodic_pathogen_catalogue()$pathogens
  custom <- episodic_pathogen_custom(con)
  followed <- if (is.null(con)) {
    character(0)
  } else {
    episodic_combined_followed(episodic_db_combined_followed(con))
  }
  combined <- unique(c(
    if (!is.null(con)) episodic_db_combined_on_file(con),
    followed,
    combined[episodic_is_combined(combined)],
    custom$parent_id[episodic_is_combined(custom$parent_id)]
  ))
  # Every read of a pathogen's cases asks, and nothing it is made of
  # changes between most of them.
  made_from <- list(
    catalogue = catalogue, custom = custom, combined = sort(combined),
    followed = sort(followed), amr = as.character(utils::packageVersion("AMR"))
  )
  cached <- episodic_pathogen_cache$ancestry
  if (!is.null(cached) && identical(cached$made_from, made_from)) {
    return(cached$ancestry)
  }

  links <- data.frame(
    pathogen_id = c(catalogue$id, custom$pathogen_id),
    parent_id = c(catalogue$parent, custom$parent_id),
    stringsAsFactors = FALSE
  )
  for (id in combined) {
    parents <- episodic_combined_parents(id, followed = followed, con = con)
    links <- rbind(links, data.frame(
      pathogen_id = rep(id, length(parents)), parent_id = parents,
      stringsAsFactors = FALSE
    ))
  }
  links <- links[!is.na(links$parent_id) & nzchar(links$parent_id), , drop = FALSE]
  empty <- data.frame(
    pathogen_id = character(0),
    ancestor_id = character(0),
    ancestor = character(0),
    stringsAsFactors = FALSE
  )
  if (nrow(links) == 0) {
    return(empty)
  }
  parents <- episodic_pathogen_canonical(unique(links$parent_id), con = con)
  unknown <- parents$id[is.na(parents$pathogen_id)]
  if (length(unknown) > 0) {
    stop(
      "A pathogen belongs to one that is not known: ",
      paste(unknown, collapse = ", "),
      ". Cases cannot be counted towards a pathogen that does not exist.",
      call. = FALSE
    )
  }
  links$parent_id <- parents$pathogen_id[match(links$parent_id, parents$id)]
  parents_of <- split(links$parent_id, factor(links$pathogen_id, unique(links$pathogen_id)))
  names_of <- stats::setNames(parents$pathogen, parents$pathogen_id)

  rows <- lapply(names(parents_of), function(id) {
    above <- character(0)
    level <- parents_of[[id]]
    while (length(level) > 0) {
      above <- c(above, level)
      if (id %in% above) {
        stop(
          "The pathogens ", paste(c(id, above), collapse = " -> "),
          " belong to each other in a circle, so no case of them can be ",
          "counted.",
          call. = FALSE
        )
      }
      level <- setdiff(unique(unlist(parents_of[level], use.names = FALSE)), above)
    }
    data.frame(pathogen_id = rep(id, length(above)), ancestor_id = above, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out$ancestor <- unname(names_of[out$ancestor_id])
  rownames(out) <- NULL
  episodic_pathogen_cache$ancestry <- list(made_from = made_from, ancestry = out)
  out
}

#' Which pathogens a case of each pathogen is counted as
#'
#' The pathogen itself and everything it belongs to, except that a
#' combined pathogen the instance does not follow is counted only as what
#' it belongs to.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param pathogen_ids Pathogen ids, as cases are on file under.
#' @return A list of character vectors of formal names, one per element of
#'   `pathogen_ids`.
#' @keywords internal
#' @noRd
episodic_pathogen_counted_as <- function(con, pathogen_ids) {
  ancestry <- episodic_pathogen_ancestry(con, combined = pathogen_ids)
  followed <- episodic_combined_followed(episodic_db_combined_followed(con))
  own <- episodic_pathogen_canonical(pathogen_ids, con = con)$pathogen
  itself <- !episodic_is_combined(pathogen_ids) | pathogen_ids %in% followed
  lapply(seq_along(pathogen_ids), function(i) {
    c(if (itself[i]) own[i], ancestry$ancestor[ancestry$pathogen_id == pathogen_ids[i]])
  })
}

#' A pathogen and every pathogen that belongs to it
#'
#' @param pathogen_id A single pathogen id.
#' @param ancestry From `episodic_pathogen_ancestry()`.
#' @return A character vector, `pathogen_id` first.
#' @keywords internal
#' @noRd
episodic_pathogen_family <- function(pathogen_id, ancestry) {
  c(pathogen_id, unique(ancestry$pathogen_id[ancestry$ancestor_id == pathogen_id]))
}

#' Count each case towards its own pathogen and every one it belongs to
#'
#' A case of Norovirus genogroup II is a case of Norovirus too, and is
#' counted in Norovirus's streams as well as in its own. This is the one
#' place that rule is applied: the run applies it to the cases it detects
#' on, and every read of a pathogen's cases applies it again, so that
#' what a dashboard shows of a stream is what the run counted in it.
#'
#' At the pathogen a case is counted towards, the patient's episodes are
#' taken again, under that pathogen's own `episode_days`: a patient with a
#' genogroup I and a genogroup II positive in one week is one Norovirus
#' case, not two. A case of the pathogen itself is always kept, since it
#' is that pathogen's own case and was already deduplicated as one when
#' it arrived; a case counted towards it from below is kept when no case
#' already kept for that patient there lies within `episode_days` of it
#' (fewer days apart than that is one episode, as `AMR::get_episode()`
#' takes it), earliest first.
#'
#' A case is on file when it opens an episode of any pathogen it counts
#' towards (`episodic_pathogen_episodes()`), so a pathogen with a longer
#' episode than one it belongs to (MRSA 180 days, *Staphylococcus aureus*
#' 30) has rows on file that open none of its own. Its own cases are
#' therefore taken into episodes here as well (`recount`), like cases from
#' below.
#'
#' A combined pathogen (NDM-*Klebsiella pneumoniae*) is a pathogen of its
#' own only on an instance that follows it (`episodic_combined_followed()`).
#' Its cases always count towards what it belongs to, and towards itself
#' when it is followed.
#'
#' @param cases Cases, with at least `case_id`, `patient_key`,
#'   `pathogen`, `pathogen_id` and `sample_date`.
#' @param ancestry From `episodic_pathogen_ancestry()`.
#' @param pathogen_config The per-pathogen configuration, with `pathogen`
#'   and `episode_days`; a pathogen not in it takes 30 days, as
#'   `episodic_cases_deduplicate()` does.
#' @param followed The combined pathogens counted as pathogens of their
#'   own.
#' @param recount Ids of the pathogens whose own cases are taken into
#'   episodes again.
#' @return `cases`, without those of a combined pathogen that is not
#'   followed and those that open no episode of their own pathogen,
#'   followed by one row for each case counted towards a
#'   pathogen it belongs to, with `pathogen` and `pathogen_id` that
#'   pathogen's, and a column `counted_from`: the case's own
#'   `pathogen_id` on those rows, `NA` on the case's own.
#' @keywords internal
#' @noRd
episodic_cases_attribute <- function(cases,
                                     ancestry,
                                     pathogen_config,
                                     followed = episodic_combined_followed(pathogen_config),
                                     recount = episodic_pathogen_recounted(
                                       cases, ancestry, pathogen_config, followed
                                     )) {
  cases$counted_from <- rep(NA_character_, nrow(cases))
  if (nrow(cases) == 0) {
    return(cases)
  }
  needed <- c("case_id", "patient_key", "pathogen", "pathogen_id", "sample_date")
  absent <- setdiff(needed, names(cases))
  if (length(absent) > 0) {
    stop(
      "episodic_cases_attribute(): cases carry no ",
      paste(absent, collapse = ", "),
      ", so they cannot be counted towards the pathogens they belong to.",
      call. = FALSE
    )
  }
  # Settled on the cases as they came, before any is moved.
  force(recount)
  if (nrow(ancestry) == 0 && length(recount) == 0) {
    return(cases)
  }
  set_aside <- episodic_is_combined(cases$pathogen_id) | cases$pathogen_id %in% recount
  if (any(set_aside)) {
    # Counted towards itself as towards any other: the row it would keep
    # as its own is one of the rows its episodes are taken from.
    itself <- cases[cases$pathogen_id %in% recount, c("pathogen_id", "pathogen")]
    itself <- itself[!duplicated(itself$pathogen_id), , drop = FALSE]
    ancestry <- rbind(
      data.frame(
        pathogen_id = itself$pathogen_id, ancestor_id = itself$pathogen_id,
        ancestor = itself$pathogen, stringsAsFactors = FALSE
      ),
      ancestry
    )
  }
  idx <- which(cases$pathogen_id %in% ancestry$pathogen_id)
  if (length(idx) == 0) {
    return(cases[!set_aside, , drop = FALSE])
  }
  pairs <- merge(
    data.frame(row = idx, pathogen_id = cases$pathogen_id[idx], stringsAsFactors = FALSE),
    ancestry,
    by = "pathogen_id",
    sort = FALSE
  )
  up <- cases[pairs$row, , drop = FALSE]
  up$counted_from <- up$pathogen_id
  up$pathogen_id <- pairs$ancestor_id
  up$pathogen <- pairs$ancestor

  # The patient's own cases of each pathogen counted towards, beside the
  # ones counted towards it from below.
  cases <- cases[!set_aside, , drop = FALSE]
  own <- cases[cases$pathogen_id %in% unique(up$pathogen_id), , drop = FALSE]
  pool <- rbind(own, up)
  days <- pathogen_config$episode_days[match(pool$pathogen, pathogen_config$pathogen)]
  days[is.na(days)] <- 30
  date <- as.Date(pool$sample_date)
  is_own <- is.na(pool$counted_from)
  group <- episodic_case_group_key(pool$patient_key, pool$pathogen_id)
  keep <- is_own
  shared <- group %in% group[duplicated(group)]
  keep[!is_own & !shared] <- TRUE
  for (g in split(which(shared), group[shared])) {
    g <- g[order(date[g], !is_own[g], pool$case_id[g])]
    kept <- date[g][is_own[g]]
    for (i in g[!is_own[g]]) {
      if (all(abs(as.numeric(date[i] - kept)) >= days[i])) {
        keep[i] <- TRUE
        kept <- c(kept, date[i])
      }
    }
  }
  counted <- pool[!is_own & keep, , drop = FALSE]
  counted$counted_from[counted$counted_from == counted$pathogen_id] <- NA_character_
  out <- rbind(cases, counted)
  rownames(out) <- NULL
  out
}

#' A pathogen's cases, counted as the run counts them
#'
#' Its own cases and those counted towards it from the pathogens that
#' belong to it (`episodic_cases_attribute()`). Every read of "the cases
#' of a pathogen" goes through here, so that no screen counts a stream
#' differently from the run that detected on it.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param pathogen_id A single pathogen id.
#' @param where,params Further SQL conditions on `episodic_case`, and
#'   their parameters, narrowing the candidates (an institution, a
#'   postcode prefix, a date range).
#' @param columns Columns wanted; those the counting needs are added.
#' @return A data frame of cases, with `pathogen` and `pathogen_id` the
#'   pathogen's and `counted_from` as `episodic_cases_attribute()` sets it.
#' @keywords internal
#' @noRd
episodic_db_cases_of_pathogen <- function(con,
                                          pathogen_id,
                                          where = character(0),
                                          params = list(),
                                          columns = "*") {
  if (length(pathogen_id) != 1 || is.na(pathogen_id) || !nzchar(pathogen_id)) {
    stop("episodic_db_cases_of_pathogen(): no pathogen id given.", call. = FALSE)
  }
  select <- if (identical(columns, "*")) {
    "*"
  } else {
    paste(unique(c(columns, "case_id", "patient_key", "pathogen", "pathogen_id", "sample_date")), collapse = ", ")
  }
  condition <- function(first) paste(c(first, where), collapse = " AND ")
  own <- episodic_db_get_query(
    con,
    sprintf("SELECT %s FROM episodic_case WHERE %s", select, condition("pathogen_id = ?")),
    params = c(list(pathogen_id), params)
  )
  own$counted_from <- rep(NA_character_, nrow(own))
  ordered <- function(x) {
    x <- x[order(x$sample_date, x$case_id), , drop = FALSE]
    rownames(x) <- NULL
    x
  }
  ancestry <- episodic_pathogen_ancestry(con, combined = pathogen_id)
  family <- episodic_pathogen_family(pathogen_id, ancestry)
  # Where the episodes of a pathogen are taken from its own cases too
  # (`episodic_cases_attribute()`), none of them stands by itself.
  pathogen_config <- episodic_db_pathogen_config(con)
  itself <- episodic_is_combined(pathogen_id) || length(episodic_pathogen_recounted(
    episodic_pathogen_canonical(pathogen_id, con = con), ancestry, pathogen_config
  )) > 0
  below <- if (itself) family else setdiff(family, pathogen_id)
  if (length(below) == 0) {
    return(ordered(own))
  }
  candidates <- episodic_db_get_query(
    con,
    sprintf(
      "SELECT case_id, patient_key FROM episodic_case WHERE %s",
      condition(sprintf("pathogen_id IN (%s)", paste(rep("?", length(below)), collapse = ", ")))
    ),
    params = c(as.list(below), params)
  )
  if (nrow(candidates) == 0) {
    return(ordered(own))
  }
  if (itself) {
    own <- own[0, , drop = FALSE]
  }
  # Whether a case counted from below is kept depends on every case of
  # that patient in the family, whenever and wherever it was taken.
  history <- episodic_db_get_query_in(
    con,
    sprintf("SELECT %s FROM episodic_case WHERE patient_key IN (%%s)", select),
    unique(candidates$patient_key)
  )
  history <- history[history$pathogen_id %in% family, , drop = FALSE]
  counted <- episodic_cases_attribute(
    history,
    ancestry[ancestry$pathogen_id %in% below & ancestry$ancestor_id == pathogen_id, , drop = FALSE],
    pathogen_config,
    recount = if (itself) pathogen_id else character(0)
  )
  counted <- counted[
    counted$pathogen_id == pathogen_id &
      (itself | !is.na(counted$counted_from)) &
      counted$case_id %in% candidates$case_id, ,
    drop = FALSE
  ]
  ordered(rbind(own, counted[, names(own), drop = FALSE]))
}

#' The combined pathogens cases on file are counted under
#'
#' @param con A [DBI::DBIConnection-class].
#' @return A character vector of pathogen ids.
#' @keywords internal
#' @noRd
episodic_db_combined_on_file <- function(con) {
  # A range on the indexed column, which both dialects can seek: only a
  # combined pathogen's id opens with "M_".
  ids <- episodic_db_get_query(
    con,
    "SELECT DISTINCT pathogen_id FROM episodic_case
      WHERE pathogen_id >= 'M_' AND pathogen_id < 'N'"
  )$pathogen_id
  ids[episodic_is_combined(ids)]
}

#' The combined pathogens in the stored pathogen configuration
#' @return A data frame with `combined_id`.
#' @keywords internal
#' @noRd
episodic_db_combined_followed <- function(con) {
  episodic_db_get_query(
    con,
    "SELECT combined_id FROM episodic_pathogen_config WHERE combined_id IS NOT NULL"
  )
}

#' The episode lengths the cases of each pathogen are needed at
#'
#' A pathogen's own, unless it is a combined pathogen nobody follows, and
#' that of every pathogen it belongs to.
#'
#' @param cases Rows with `pathogen_id` and `pathogen`.
#' @param ancestry,pathogen_config,followed As for
#'   `episodic_cases_attribute()`.
#' @return A list of day counts named by pathogen id, for the pathogens
#'   among `cases` that belong to another or are combined.
#' @keywords internal
#' @noRd
episodic_pathogen_episodes <- function(cases,
                                       ancestry,
                                       pathogen_config,
                                       followed = episodic_combined_followed(pathogen_config)) {
  own <- cases[!duplicated(cases$pathogen_id), c("pathogen_id", "pathogen")]
  combined <- episodic_is_combined(own$pathogen_id)
  own <- own[combined | own$pathogen_id %in% ancestry$pathogen_id, , drop = FALSE]
  days_of <- function(pathogens) {
    days <- pathogen_config$episode_days[match(pathogens, pathogen_config$pathogen)]
    ifelse(is.na(days), 30, days)
  }
  out <- lapply(seq_len(nrow(own)), function(i) {
    id <- own$pathogen_id[i]
    unique(c(
      if (!episodic_is_combined(id) || id %in% followed) days_of(own$pathogen[i]),
      days_of(ancestry$ancestor[ancestry$pathogen_id == id])
    ))
  })
  stats::setNames(out, own$pathogen_id)
}

#' Which pathogens have cases on file that open no episode of their own
#'
#' @param cases,ancestry,pathogen_config,followed As for
#'   `episodic_pathogen_episodes()`.
#' @return A character vector of pathogen ids.
#' @keywords internal
#' @noRd
episodic_pathogen_recounted <- function(cases,
                                        ancestry,
                                        pathogen_config,
                                        followed = episodic_combined_followed(pathogen_config)) {
  episodes <- episodic_pathogen_episodes(cases, ancestry, pathogen_config, followed)
  ids <- as.character(names(episodes))
  combined <- episodic_is_combined(ids)
  ids[ifelse(combined, ids %in% followed, lengths(episodes) > 1)]
}

#' The pathogen id of a stream row
#'
#' @param con A [DBI::DBIConnection-class].
#' @param stream A stream row; read from the database by its `stream_id`
#'   when it does not carry `pathogen_id`.
#' @return A single pathogen id.
#' @keywords internal
#' @noRd
episodic_db_stream_pathogen_id <- function(con, stream) {
  if (!is.null(stream$pathogen_id) && !is.na(stream$pathogen_id[1])) {
    return(stream$pathogen_id[1])
  }
  id <- episodic_db_get_query(
    con,
    "SELECT pathogen_id FROM episodic_stream WHERE stream_id = ?",
    params = list(stream$stream_id[1])
  )$pathogen_id
  if (length(id) != 1 || is.na(id)) {
    stop("The stream ", stream$stream_id[1], " has no pathogen id.", call. = FALSE)
  }
  id
}
