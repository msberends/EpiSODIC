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

#' `same_place` detector
#'
#' Needs no baseline: *n* or more cases of the same pathogen at the same
#' place within *k* days. Inside hospitals the
#' rule runs on ward, the real transmission unit; everywhere else (long-term
#' care, out-of-hours services, general practice) it runs on institution,
#' since those places do not receive their own statistically-modelled
#' streams. The stream a hit belongs to is created here if it does not
#' already exist, via the same `episodic_db_stream_upsert()` used by lattice
#' enumeration, so `same_place` detections reconcile into the same
#' `episodic_stream`/`episodic_cluster` tables as every other detector.
#'
#' # The lookback window
#'
#' Only hits whose most recent case falls within
#' `config$same_place$lookback_days` of `run_date` are reported. Without
#' that bound this detector rescanned the entire case history on every
#' run and re-emitted every hit window it had ever found, which is wrong
#' in three separate ways and not merely wasteful: `episodic_detection`
#' grew by the whole historical hit count on every single run; each
#' re-emitted historical window matched its own long-settled cluster in
#' reconciliation, resetting `runs_since_detected` to zero, so
#' `reconciliation.close_after_runs` could never fire for any cluster
#' this detector had ever touched; and the run's own detection count -
#' the number the dashboard's activity screen reports - counted the
#' archive rather than the day. It is the same bound
#' `farrington.max_weeks_tested` places on the statistical detector, for
#' the same reason.
#'
#' # What the place itself would expect
#'
#' A fixed count means something different at a ten-bed ward and at a
#' general practice serving half a city: at the second, three cases of
#' RSV in two weeks are the ordinary winter. With
#' `config$same_place$expected$method` set to `catchment_share`, a
#' window must also hold more cases than the place would expect from its
#' own history, so the rule scales with the size of the place. The
#' expectation is the place's share of the pathogen's cases elsewhere
#' (every other place in the data) over `baseline_days` ending
#' `guard_days` before the window opens, applied to the cases elsewhere
#' in the window itself. Taking it from the cases elsewhere in the same
#' window carries the season into the expectation without a seasonal
#' model, and keeps an outbreak at the place out of its own expectation.
#' The window needs more cases than the upper `1 - alpha` Poisson
#' quantile of that expectation, and never fewer than the fixed *n*.
#' Where the share cannot be measured (the baseline period reaches back
#' before the first case in the data, or holds no case elsewhere), the
#' fixed rule applies alone and the detection's `expected` is `NA`: an
#' unmeasured expectation is not an expectation of zero. `none`, the
#' alternative, applies the fixed rule everywhere.
#'
#' The scan itself still runs over the full history up to `run_date`, so
#' a window is always assembled from every case that belongs to it; only
#' which windows are *reported* is bounded. Cases sampled after
#' `run_date` are not part of this run's history at all - see
#' `episodic_detector_cases_asof()`.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param cases A data frame of cases to scan, with `pathogen`,
#'   `institution_id`, `ward`, `sample_date`.
#' @param institutions A data frame from `episodic_db_institutions()`.
#' @param config The resolved configuration; uses `config$same_place`.
#' @param run_date The date to treat as "today", for the lookback window.
#' @param backfill When `TRUE`, the lookback window does not apply: this
#'   run reports every hit in the history it was given. See
#'   `episodic_detector_lookback_cutoff()`.
#' @param decided The `source_key`s of cases an admin's decision brought
#'   into this run: a window holding one is reported whatever its age
#'   (`episodic_detector_windows_within()`).
#' @return A data frame of detection records (`episodic_detection_record()`
#'   shape) plus a `stream_id` column, one row per hit, carrying what the
#'   lookback kept out of it (`episodic_detector_lookback_note()`).
#' @keywords internal
#' @noRd
episodic_detect_same_place <- function(con,
                                       cases,
                                       institutions,
                                       config,
                                       run_date = Sys.Date(),
                                       backfill = FALSE,
                                       decided = character(0)) {
  if (!episodic_detector_enabled(config, "same_place")) {
    return(episodic_detection_none())
  }
  cases <- episodic_detector_cases_asof(cases, run_date)
  cases <- cases[!is.na(cases$institution_id), ]
  if (nrow(cases) == 0) {
    return(episodic_detection_none())
  }

  inst_type <- institutions$institution_type[match(
    cases$institution_id,
    institutions$institution_id
  )]
  is_hospital <- inst_type == "hospital" & !is.na(cases$ward)

  scans <- list()

  if (any(is_hospital, na.rm = TRUE)) {
    ward_cases <- cases[which(is_hospital), ]
    scans$ward <- episodic_same_place_scan(
      ward_cases,
      group_cols = c("pathogen", "institution_id", "ward"),
      config = config,
      stream_level = "pathogen_ward",
      con = con,
      catchment = cases,
      run_date = run_date,
      backfill = backfill,
      decided = decided
    )
  }

  non_hospital <- cases[which(!is_hospital), ]
  if (nrow(non_hospital) > 0) {
    scans$institution <- episodic_same_place_scan(
      non_hospital,
      group_cols = c("pathogen", "institution_id"),
      config = config,
      stream_level = "pathogen_institution",
      con = con,
      catchment = cases,
      run_date = run_date,
      backfill = backfill,
      decided = decided
    )
  }

  hits <- lapply(scans, function(s) s$records)
  hits <- hits[!vapply(hits, is.null, logical(1))]
  records <- if (length(hits) == 0) {
    episodic_detection_record(
      integer(0),
      character(0),
      character(0),
      character(0),
      integer(0)
    )
  } else {
    do.call(rbind, hits)
  }

  episodic_detector_lookback_note(
    records,
    dropped = sum(vapply(scans, function(s) s$dropped, integer(1))),
    cutoff = episodic_detector_lookback_cutoff(
      run_date,
      config$same_place$lookback_days,
      backfill = backfill
    ),
    lookback_days = config$same_place$lookback_days
  )
}

#' @keywords internal
#' @noRd
episodic_same_place_scan <- function(cases,
                                     group_cols,
                                     config,
                                     stream_level,
                                     con,
                                     catchment = cases,
                                     run_date = Sys.Date(),
                                     backfill = FALSE,
                                     decided = character(0)) {
  cases$.decided <- episodic_detector_cases_decided(cases, decided)
  cutoff <- episodic_detector_lookback_cutoff(
    run_date,
    config$same_place$lookback_days,
    backfill = backfill
  )
  key_df <- cases[, group_cols, drop = FALSE]
  key_str <- do.call(paste, c(key_df, sep = "\r"))
  groups <- split(seq_len(nrow(cases)), key_str)
  expectation <- episodic_same_place_expectation_settings(config)
  if (!is.null(expectation)) {
    # Every case of the run, at any place, for the cases elsewhere.
    all_days <- as.numeric(as.Date(catchment$sample_date))
    expectation$data_start <- min(all_days)
    expectation$pathogen_days <- lapply(
      split(all_days, catchment$pathogen),
      sort
    )
  }

  records <- list()
  n_dropped <- 0L
  for (g in groups) {
    grp <- cases[g, ]
    pathogen <- grp$pathogen[1]
    episodic_cases_require_pathogen_id(grp, "episodic_detect_same_place()")
    pathogen_id <- grp$pathogen_id[1]
    rule <- episodic_same_place_rule(config, pathogen)
    dates <- sort(as.Date(grp$sample_date))

    expected <- NULL
    required <- rule$n
    if (!is.null(expectation)) {
      expected <- episodic_same_place_expected(
        as.numeric(dates),
        expectation$pathogen_days[[pathogen]],
        k_days = rule$k_days,
        baseline_days = expectation$baseline_days,
        guard_days = expectation$guard_days,
        data_start = expectation$data_start
      )
      required <- episodic_same_place_required(expected, rule$n, expectation$alpha)
    }
    windows <- episodic_same_place_hit_windows(
      dates,
      n = required,
      k_days = rule$k_days
    )
    current <- episodic_detector_windows_within(
      windows,
      cutoff,
      late = as.Date(grp$sample_date[grp$.decided])
    )
    n_dropped <- n_dropped + (length(windows) - length(current))
    windows <- current
    if (length(windows) == 0) {
      next
    }

    institution_id <- grp$institution_id[1]
    ward <- if ("ward" %in% group_cols) grp$ward[1] else NA
    # `same_place` is the detector responsible for exactly the streams
    # (LTC, out-of-hours, general practice) that never get one from
    # lattice enumeration - hardcoding NA here defeated the point of
    # `care_line` existing at the stream level at all, for both those and
    # its hospital ward streams. Taken from the group's own cases, same
    # as `episodic_lattice_upsert_group()` does.
    care_line <- if ("care_line" %in% names(grp)) grp$care_line[1] else NA

    stream_key <- episodic_stream_key(
      level = stream_level,
      pathogen_id = pathogen_id,
      care_line = care_line,
      region_code = NA,
      institution_id = institution_id,
      ward = if (stream_level == "pathogen_ward") ward else NA
    )
    stream_id <- episodic_db_stream_upsert(
      con,
      stream_key = stream_key,
      level = stream_level,
      pathogen = pathogen,
      care_line = care_line,
      region_code = NA,
      institution_id = institution_id,
      ward = if (stream_level == "pathogen_ward") ward else NA,
      denominator = "none",
      observed_date = as.character(max(dates)),
      pathogen_id = pathogen_id
    )

    for (w in windows) {
      params <- list(rule_n = rule$n, rule_k_days = rule$k_days, ward = ward)
      window_expected <- NA_real_
      if (!is.null(expectation)) {
        window_expected <- expected[w$opening]
        params$expected_method <- "catchment_share"
        params$n_required <- w$n_required
      }
      records[[length(records) + 1]] <- episodic_detection_record(
        stream_id = stream_id,
        detector = "same_place",
        first_day = w$first_day,
        last_day = w$last_day,
        n_cases = w$n_cases,
        expected = window_expected,
        alpha = if (is.null(expectation)) NA_real_ else expectation$alpha,
        params = params
      )
    }
  }
  list(
    records = if (length(records) == 0) NULL else do.call(rbind, records),
    dropped = n_dropped
  )
}

#' @keywords internal
#' @noRd
episodic_same_place_rule <- function(config, pathogen) {
  sp <- config$same_place
  override <- sp$overrides[[pathogen]]
  if (!is.null(override)) {
    list(n = override$n_cases, k_days = override$k_days)
  } else {
    list(n = sp$default_n_cases, k_days = sp$default_k_days)
  }
}

#' Read `same_place.expected`, or `NULL` for the fixed rule alone
#'
#' @param config The resolved configuration.
#' @return `NULL` when the method is `none`; otherwise a list of
#'   `baseline_days`, `guard_days` and `alpha`. Throws on an unknown
#'   method or an invalid value.
#' @keywords internal
#' @noRd
episodic_same_place_expectation_settings <- function(config) {
  ex <- config$same_place$expected
  method <- ex$method
  if (!is.character(method) || length(method) != 1 ||
    !method %in% c("none", "catchment_share")) {
    stop(
      "same_place.expected.method must be \"none\" or \"catchment_share\", not ",
      deparse(method),
      call. = FALSE
    )
  }
  if (method == "none") {
    return(NULL)
  }
  positive <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0
  if (!positive(ex$baseline_days) || !is.numeric(ex$guard_days) ||
    length(ex$guard_days) != 1 || is.na(ex$guard_days) || ex$guard_days < 0 ||
    !positive(ex$alpha) || ex$alpha >= 1) {
    stop(
      "same_place.expected needs a positive baseline_days, a guard_days of ",
      "at least 0 and an alpha between 0 and 1",
      call. = FALSE
    )
  }
  list(
    baseline_days = ex$baseline_days,
    guard_days = ex$guard_days,
    alpha = ex$alpha
  )
}

#' The cases a place would expect in the window opening at each of its cases
#'
#' The place's share of the cases elsewhere over the baseline period,
#' times the cases elsewhere in the window. See
#' `episodic_detect_same_place()`.
#'
#' @param place_days Sorted day numbers of the place's cases.
#' @param pathogen_days Sorted day numbers of every case of the pathogen,
#'   the place's own included.
#' @param k_days The window length of the rule.
#' @param baseline_days,guard_days The baseline period.
#' @param data_start The day number of the first case in the data, of any
#'   pathogen: a baseline reaching before it is not measured.
#' @return One expectation per case in `place_days`, for the window
#'   opening on that case's day; `NA` where the share cannot be measured.
#' @keywords internal
#' @noRd
episodic_same_place_expected <- function(place_days,
                                         pathogen_days,
                                         k_days,
                                         baseline_days,
                                         guard_days,
                                         data_start) {
  # The number of days in `x` within [from, to], for sorted `x`.
  count_in <- function(x, from, to) {
    findInterval(to, x) - findInterval(from, x, left.open = TRUE)
  }
  window_end <- place_days + k_days
  base_to <- place_days - guard_days - 1
  base_from <- base_to - baseline_days + 1
  place_window <- count_in(place_days, place_days, window_end)
  rest_window <- count_in(pathogen_days, place_days, window_end) - place_window
  place_base <- count_in(place_days, base_from, base_to)
  rest_base <- count_in(pathogen_days, base_from, base_to) - place_base
  expected <- place_base / rest_base * rest_window
  expected[base_from < data_start | rest_base == 0] <- NA_real_
  expected
}

#' The count a window must reach, given the place's expectation
#'
#' More than the upper `1 - alpha` Poisson quantile of the expectation,
#' and never fewer than the fixed rule's `n`; the fixed `n` alone where
#' the expectation is `NA`.
#'
#' @param expected From `episodic_same_place_expected()`.
#' @param n The fixed rule's count.
#' @param alpha The tail probability.
#' @return An integer vector the length of `expected`.
#' @keywords internal
#' @noRd
episodic_same_place_required <- function(expected, n, alpha) {
  required <- rep(as.integer(n), length(expected))
  measured <- !is.na(expected)
  required[measured] <- pmax(
    required[measured],
    as.integer(stats::qpois(1 - alpha, expected[measured]) + 1)
  )
  required
}

#' Find maximal windows where >= n cases fall within k_days of each other
#'
#' Two passes: which cases are part of *any* qualifying k-day window, and
#' then how those cases divide into episodes. The second is on the gaps
#' in time between flagged cases, so two separate outbreaks at the same
#' place are two windows however far apart they are.
#'
#' The first pass is linear after sorting. For the window opening at each
#' case, the cases inside it are a contiguous run of the sorted dates:
#' from the first case on that date to the last case on or before the
#' date plus `k_days`, both found with `findInterval()`. Every window
#' holding at least `n` cases flags its whole run, which a difference
#' array records in one step per window rather than one comparison per
#' case per window, so a place with years of history costs its case count
#' rather than its square.
#'
#' @param dates_sorted A sorted `Date` vector (may contain duplicates).
#' @param n The count a window must reach: one number, or one per case,
#'   for the window opening on that case's day.
#' @param k_days The window length.
#' @return A list of `list(first_day, last_day, n_cases, n_required,
#'   opening)`, one per merged hit window, in date order: `n_required` is
#'   the lowest count required of the qualifying windows inside it, and
#'   `opening` the index into `dates_sorted` of the case that window opens
#'   on.
#' @keywords internal
#' @noRd
episodic_same_place_hit_windows <- function(dates_sorted, n, k_days) {
  if (length(n) != 1 && length(n) != length(dates_sorted)) {
    stop("n must be one count or one per date", call. = FALSE)
  }
  if (length(dates_sorted) < min(n)) {
    return(list())
  }
  n <- rep_len(n, length(dates_sorted))

  day <- as.numeric(dates_sorted)
  n_dates <- length(day)
  # `findInterval(x, day)` is the number of dates <= x. The window opening
  # at case i starts at the first case sharing its date (one past the
  # number of dates strictly before it) and ends at the last case on or
  # before its date plus k_days.
  opens <- findInterval(day, day, left.open = TRUE) + 1L
  closes <- findInterval(day + k_days, day)
  qualifying <- (closes - opens + 1L) >= n
  if (!any(qualifying)) {
    return(list())
  }
  marks <- integer(n_dates + 1L)
  marks <- marks + tabulate(opens[qualifying], nbins = n_dates + 1L)
  marks <- marks - tabulate(closes[qualifying] + 1L, nbins = n_dates + 1L)
  hit <- cumsum(marks)[seq_len(n_dates)] > 0L

  # Split the flagged cases into episodes on the gaps *in time* between
  # them, not on gaps in their index: sorted says nothing about
  # proximity, and a ward with a cluster in 2021 and another in 2025 has
  # every one of those cases index-adjacent to the next. Merged on index,
  # the two would reach reconciliation as one candidate running from 2021
  # to 2025, overlapping and absorbing everything else on the stream.
  #
  # Two flagged cases belong to the same episode when they are within
  # `k_days` of each other, transitively - the detector's own definition
  # of "at the same place within k days", applied to deciding where one
  # episode ends and the next begins as well as to deciding what counts
  # as a hit at all.
  hit_idx <- which(hit)
  gaps <- as.numeric(diff(dates_sorted[hit_idx]), units = "days")
  episode <- cumsum(c(TRUE, gaps > k_days))

  starts <- hit_idx[!duplicated(episode)]
  ends <- hit_idx[!duplicated(episode, fromLast = TRUE)]
  first_day <- as.character(dates_sorted[starts])
  last_day <- as.character(dates_sorted[ends])
  n_cases <- tabulate(episode)
  # Each qualifying window lies inside one episode, the one its opening
  # case belongs to.
  episode_of <- integer(n_dates)
  episode_of[hit_idx] <- episode
  open_idx <- which(qualifying)
  open_episode <- episode_of[opens[open_idx]]
  lapply(seq_along(starts), function(e) {
    mine <- open_idx[open_episode == e]
    lowest <- mine[which.min(n[mine])]
    list(
      first_day = first_day[e],
      last_day = last_day[e],
      n_cases = n_cases[e],
      n_required = n[lowest],
      opening = lowest
    )
  })
}
