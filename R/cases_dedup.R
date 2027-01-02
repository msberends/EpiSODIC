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

#' Deduplicate positives into one case per patient per episode
#'
#' One positive per patient per episode, using episode lengths from
#' `episodic_pathogen_config`, via `AMR::get_episode()` (a hard dependency).
#' `pathogen` holds the formal name the delivered name and marker resolved
#' to (`R/pathogen_cases.R`), so one pathogen delivered under two names is
#' one pathogen here.
#' Positives for the same patient and pathogen are sorted by sample date
#' internally by `get_episode()`, one call per patient/pathogen group so
#' each group's own `episode_days` window applies independently.
#'
#' @param cases A data frame satisfying the case data requirements
#'   (`R/cases.R`), already validated.
#' @param pathogen_config A data frame from `inst/config/episodic_default_pathogen_config.csv`
#'   (or `episodic_db_pathogen_config()`), providing `episode_days` per
#'   `pathogen`. A pathogen not present in this table uses the schema
#'   default of 30 days.
#' @param existing A named character vector of already-stored episode
#'   anchor dates (`YYYY-MM-DD`), one per patient/pathogen combination
#'   already present in the database, from
#'   `episodic_db_last_case_dates()`. Names are the patient key and the
#'   pathogen joined by a control character, matching this function's own
#'   internal grouping key (see `episodic_case_group_key()`). Lets
#'   an operator send only a recent window of positives on each run - an
#'   incoming positive that falls within `episode_days` of that
#'   patient/pathogen's last stored episode is recognised as a
#'   continuation of it (and dropped, since the stored case already
#'   represents that episode) rather than being inserted as a spurious
#'   second case. Defaults to `NULL` (nothing known yet), under which
#'   this behaves exactly as before - every incoming positive is compared
#'   only against the rest of the current batch.
#' @param episodes Episode lengths of the pathogens that need more than
#'   the one in `pathogen_config`: a list of day counts named by pathogen,
#'   from `episodic_pathogen_episodes()`. A positive of such a pathogen is
#'   kept when it opens an episode of any of these lengths, so that each
#'   pathogen it counts towards can take its own episodes from what is on
#'   file (`episodic_cases_attribute()`): a patient with MRSA in January
#'   and again in March is one MRSA case and two of *S. aureus*.
#' @param stored The dates already on file for those pathogens, from
#'   `episodic_db_case_dates()`: all of them, since the last one need not
#'   have opened an episode of every length.
#' @return `cases`, with one row per patient per new episode (the
#'   earliest `sample_date` in each episode is kept, since sample date is
#'   the architecture's anchor), excluding any episode `existing` already
#'   covers.
#' @references
#' Berends MS, Luz CF, Friedrich AW, Sinha BNM, Albers CJ, Glasner C
#' (2022). "AMR: An R Package for Working with Antimicrobial Resistance
#' Data." *Journal of Statistical Software*, 104(3), 1-31.
#' \doi{10.18637/jss.v104.i03} (the source of `get_episode()`, called
#' directly here).
#' @importFrom AMR get_episode
#' @keywords internal
#' @noRd
episodic_cases_deduplicate <- function(cases,
                                       pathogen_config,
                                       existing = NULL,
                                       episodes = list(),
                                       stored = NULL) {
  if (nrow(cases) == 0) {
    return(cases)
  }
  several <- cases$pathogen %in% names(episodes)
  if (any(several)) {
    keep <- logical(nrow(cases))
    keep[several] <- episodic_cases_open_episode(
      cases[several, , drop = FALSE], episodes, stored
    )
    # Its own rows, marked so they can be put back in place.
    rest <- cases[!several, , drop = FALSE]
    rest$.row <- which(!several)
    keep[episodic_cases_deduplicate(rest, pathogen_config, existing = existing)$.row] <- TRUE
    result <- cases[keep, , drop = FALSE]
    rownames(result) <- NULL
    return(result)
  }

  cases$.episode_days <- pathogen_config$episode_days[
    match(cases$pathogen, pathogen_config$pathogen)
  ]
  cases$.episode_days[is.na(cases$.episode_days)] <- 30

  cases$.sample_date <- episodic_as_date(cases$sample_date)
  group_key <- episodic_case_group_key(cases$patient_key, cases$pathogen)
  keep <- logical(nrow(cases))

  # Nearly every patient has one positive of a pathogen, and an operator
  # who sends the whole history sends it again on every run. Two outcomes
  # need no episode to be worked out: an only positive with nothing on
  # file opens an episode, and one of the day already on file is that
  # episode. Everything else goes through `get_episode()`.
  member_of <- match(group_key, unique(group_key))
  n_in_group <- tabulate(member_of)[member_of]
  on_file <- if (is.null(existing)) {
    rep(NA_character_, nrow(cases))
  } else {
    unname(existing[group_key])
  }
  only <- n_in_group == 1 & !is.na(cases$.sample_date) & cases$.episode_days > 0
  opens <- only & is.na(on_file)
  known <- only & !is.na(on_file)
  known[known] <- episodic_as_date(on_file[known]) == cases$.sample_date[known]
  keep[opens] <- TRUE

  rest <- which(!opens & !known)
  groups <- split(rest, group_key[rest])
  for (idx in groups) {
    ord <- idx[order(cases$.sample_date[idx])]
    dates <- cases$.sample_date[ord]
    episode_days <- cases$.episode_days[ord][1]

    anchor <- if (is.null(existing)) {
      NA_character_
    } else {
      unname(existing[group_key[ord[1]]])
    }
    if (!is.na(anchor)) {
      # Prepend the already-stored episode's anchor date, so an incoming
      # positive close enough to it is recognised as the same episode
      # (already represented in the database) instead of a new one.
      episode_id_all <- get_episode(
        c(as.Date(anchor), dates),
        episode_days = episode_days
      )
      anchor_episode <- episode_id_all[1]
      episode_id <- episode_id_all[-1]
      first_in_episode <- !duplicated(episode_id) & episode_id != anchor_episode
    } else {
      episode_id <- get_episode(dates, episode_days = episode_days)
      first_in_episode <- !duplicated(episode_id)
    }
    keep[ord[first_in_episode]] <- TRUE
  }

  result <- cases[
    keep,
    setdiff(names(cases), c(".episode_days", ".sample_date")),
    drop = FALSE
  ]
  rownames(result) <- NULL
  result
}

#' Which positives open an episode of any of several lengths
#'
#' For each length the patient's dates, on file and incoming, are taken
#' into episodes together; the first incoming positive of an episode that
#' holds none on file opens it.
#'
#' @param cases,episodes,stored As for `episodic_cases_deduplicate()`, with
#'   only the pathogens in `episodes`.
#' @return A logical vector, one element per row of `cases`.
#' @keywords internal
#' @noRd
episodic_cases_open_episode <- function(cases, episodes, stored = NULL) {
  keep <- logical(nrow(cases))
  date <- episodic_as_date(cases$sample_date)
  group <- episodic_case_group_key(cases$patient_key, cases$pathogen)
  on_file <- if (is.null(stored) || nrow(stored) == 0) {
    list()
  } else {
    split(
      episodic_as_date(stored$sample_date),
      episodic_case_group_key(stored$patient_key, stored$pathogen)
    )
  }
  for (idx in split(seq_along(group), group)) {
    idx <- idx[order(date[idx])]
    known <- on_file[[group[idx[1]]]]
    dates <- if (is.null(known)) date[idx] else c(known, date[idx])
    if (length(known) > 0 && all(date[idx] %in% known)) {
      next
    }
    at_file <- seq_along(known)
    for (days in episodes[[cases$pathogen[idx[1]]]]) {
      episode <- get_episode(dates, episode_days = days)
      incoming <- episode[length(known) + seq_along(idx)]
      keep[idx[!duplicated(incoming) & !incoming %in% episode[at_file]]] <- TRUE
    }
  }
  keep
}

#' The patient-and-pathogen key deduplication groups on
#'
#' Separated, not concatenated, for the same reason
#' `episodic_lattice_upsert_group()` separates its own group columns:
#' glued straight together, patient `"AB"` with pathogen `"CD"` and
#' patient `"A"` with pathogen `"BCD"` are one key. Here that is worse
#' than a mis-grouped stream - two patients would be treated as one
#' patient's episode history, and one of them silently dropped as a
#' duplicate positive. `patient_key` is whatever pseudonym an operator
#' chose and `pathogen` is deliberately unconstrained free text, so
#' neither side's shape can be relied on to prevent it.
#'
#' A control character cannot occur in either, so it separates without
#' being mistakable for content.
#'
#' Used by `episodic_cases_deduplicate()` and by
#' `episodic_db_last_case_dates()`, which names the anchor dates it
#' returns with it - the two must agree exactly or an incoming positive
#' is never matched against the episode already stored for it.
#'
#' @param patient_key,pathogen Character vectors of the same length.
#' @return A character vector of group keys.
#' @keywords internal
#' @noRd
episodic_case_group_key <- function(patient_key, pathogen) {
  paste(patient_key, pathogen, sep = "\r")
}
