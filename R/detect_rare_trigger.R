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

#' `rare_trigger` detector
#'
#' A single case of a curated pathogen is notable on its own, not on
#' aberration statistics: running it through Farrington produces only
#' silence, since a baseline model has nothing to compare one rare case
#' against. This detector needs no baseline and no eligibility gate: any
#' occurrence at or above `min_cases` fires.
#'
#' Matching is on the formal pathogen name the cases carry: the run
#' resolves the configured list to formal names first
#' (`episodic_pathogen_config_apply()`), so `"Candida auris"` in the
#' configuration matches the cases of *Candidozyma auris*.
#'
#' Only cases sampled within `config$rare_trigger$lookback_days` of
#' `run_date` are considered. A single case is notable when it is
#' *news*; the same case is not news again every night for the rest of
#' the instance's life, which is what an unbounded rescan of the whole
#' case history made it - one detection row per historical rare case per
#' run, and a `runs_since_detected` reset that kept every cluster this
#' detector had ever opened permanently ineligible for
#' `reconciliation.close_after_runs`. See
#' `episodic_detector_lookback_cutoff()`.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param cases A data frame of cases to scan, with `pathogen`,
#'   `institution_id`, `sample_date`.
#' @param config The resolved configuration; uses `config$rare_trigger`.
#' @param run_date The date to treat as "today", for the lookback window.
#' @param backfill When `TRUE`, the lookback window does not apply: this
#'   run reports every matching case in the history it was given. See
#'   `episodic_detector_lookback_cutoff()`.
#' @param decided The `source_key`s of cases an admin's decision brought
#'   into this run: one is reported whatever its age, since no earlier run
#'   saw it.
#' @return A data frame of detection records plus a `stream_id` column, one
#'   row per matching case (or per institution-day group when several
#'   matching cases share an institution and date), carrying what the
#'   lookback kept out of it (`episodic_detector_lookback_note()`).
#' @keywords internal
#' @noRd
episodic_detect_rare_trigger <- function(con,
                                         cases,
                                         config,
                                         run_date = Sys.Date(),
                                         backfill = FALSE,
                                         decided = character(0)) {
  empty <- episodic_detection_none()

  if (!episodic_detector_enabled(config, "rare_trigger")) {
    return(empty)
  }
  rt <- config$rare_trigger
  if (is.null(rt) || length(rt$pathogens) == 0) {
    return(empty)
  }

  cases <- episodic_detector_cases_asof(cases, run_date)
  if (nrow(cases) == 0) {
    return(empty)
  }
  matches <- cases$pathogen %in% unlist(rt$pathogens)
  cutoff <- episodic_detector_lookback_cutoff(
    run_date,
    rt$lookback_days,
    backfill = backfill
  )
  current <- matches
  if (!is.null(cutoff)) {
    current <- matches & (as.Date(cases$sample_date) >= cutoff |
      episodic_detector_cases_decided(cases, decided))
  }
  # Counted before the cases are cut down, so a run that reports nothing
  # can still say whether there was nothing to report or an archive of
  # it - see `episodic_detector_lookback_note()`.
  dropped <- sum(matches, na.rm = TRUE) - sum(current, na.rm = TRUE)
  note <- function(x) {
    episodic_detector_lookback_note(x, dropped, cutoff, rt$lookback_days)
  }
  hits <- cases[which(current), ]
  if (nrow(hits) == 0) {
    return(note(empty))
  }
  episodic_cases_require_pathogen_id(hits, "episodic_detect_rare_trigger()")

  min_cases <- if (is.null(rt$min_cases)) 1L else rt$min_cases

  key_str <- paste(
    hits$pathogen,
    hits$institution_id,
    hits$sample_date,
    sep = "\r"
  )
  groups <- split(seq_len(nrow(hits)), key_str)

  records <- list()
  for (g in groups) {
    grp <- hits[g, ]
    if (nrow(grp) < min_cases) {
      next
    }

    pathogen <- grp$pathogen[1]
    institution_id <- grp$institution_id[1]

    # rare_trigger streams are institution-level (or regional, when the case
    # has no institution), and are the very streams every other detector
    # watches at that institution: a rare case and a same-place or CUSUM
    # alarm on it reconcile into one cluster, and count as two detectors
    # agreeing.
    care_line <- if ("care_line" %in% names(grp)) {
      episodic_stream_care_line(grp$care_line)
    } else {
      NA
    }
    stream_key <- episodic_stream_key(
      level = "pathogen_institution",
      pathogen_id = grp$pathogen_id[1],
      region_code = NA,
      institution_id = institution_id
    )
    stream_id <- episodic_db_stream_upsert(
      con,
      stream_key = stream_key,
      level = "pathogen_institution",
      pathogen = pathogen,
      care_line = care_line,
      region_code = NA,
      institution_id = institution_id,
      denominator = "none",
      observed_date = grp$sample_date[1],
      pathogen_id = grp$pathogen_id[1]
    )

    records[[length(records) + 1]] <- episodic_detection_record(
      stream_id = stream_id,
      detector = "rare_trigger",
      first_day = grp$sample_date[1],
      last_day = grp$sample_date[1],
      n_cases = nrow(grp),
      params = list(pathogen = pathogen, min_cases = min_cases)
    )
  }
  if (length(records) == 0) {
    return(note(empty))
  }
  note(do.call(rbind, records))
}
