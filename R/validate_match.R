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

# Matching detected clusters against seeded outbreaks.
#
# Every function here is a pure function over data frames: it never
# touches a database, never runs a detector, and never reads the clock.
# That is deliberate. The rules by which a cluster counts as a hit are
# the part of a validation result a reviewer will argue with, so they are
# the part that has to be readable and testable on its own, without a
# detection run anywhere near it.

#' Case-set overlap between clusters and seeded outbreaks
#'
#' The heart of the matching rule. Interval overlap alone is not enough:
#' an endemic winter cluster spanning the same fortnight as a seeded
#' outbreak overlaps it perfectly in time and shares not one case with
#' it. So clusters and outbreaks are compared on the cases themselves.
#'
#' Three denominators come out of it, because three different questions
#' are being asked:
#'
#' - `precision` is the share of the *cluster's own* cases that belong to
#'   this outbreak. It says whether the dossier an epidemiologist opens
#'   is about the outbreak or about something else that happens to
#'   contain a few of its cases.
#' - `recall_full` is the share of the *whole* outbreak the cluster
#'   holds, counting cases that had not been sampled yet at this run. It
#'   is the end-state question: was the outbreak captured.
#' - `recall_asof` is the share of the outbreak *that existed by this
#'   run* the cluster holds. It is the prospective question: on the day,
#'   did the cluster hold most of what there was to hold. A cluster
#'   cannot contain a case nobody has taken yet, so measuring a
#'   prospective run against the full outbreak measures how fast the
#'   outbreak accrued rather than how fast it was found.
#'
#' @param cluster_cases One row per (run, cluster, case): columns
#'   `run_date`, `cluster_id`, `source_key`.
#' @param truth_cases One row per injected case: columns `outbreak_id`,
#'   `source_key`, `sample_date`.
#' @return One row per (`run_date`, `cluster_id`, `outbreak_id`) that
#'   share at least one case, with `n_overlap`, `n_cluster`,
#'   `n_outbreak_full`, `n_outbreak_asof`, `precision`, `recall_full` and
#'   `recall_asof`. Zero rows (with those columns) when nothing overlaps,
#'   which is the correct answer for a negative control and is not the
#'   same as no answer.
#' @keywords internal
#' @noRd
episodic_validation_overlap <- function(cluster_cases, truth_cases) {
  episodic_validation_require_columns(
    cluster_cases,
    c("run_date", "cluster_id", "source_key"),
    "cluster_cases"
  )
  episodic_validation_require_columns(
    truth_cases,
    c("outbreak_id", "source_key", "sample_date"),
    "truth_cases"
  )
  empty <- data.frame(
    run_date = as.Date(character(0)),
    cluster_id = integer(0),
    outbreak_id = character(0),
    n_overlap = integer(0),
    n_cluster = integer(0),
    n_outbreak_full = integer(0),
    n_outbreak_asof = integer(0),
    precision = numeric(0),
    recall_full = numeric(0),
    recall_asof = numeric(0),
    stringsAsFactors = FALSE
  )
  if (nrow(cluster_cases) == 0 || nrow(truth_cases) == 0) {
    return(empty)
  }

  run_dates <- as.Date(cluster_cases$run_date)
  truth_dates <- as.Date(truth_cases$sample_date)
  outbreak_size <- table(truth_cases$outbreak_id)

  # Cluster size is per (run, cluster): membership grows as runs absorb
  # new cases, and a precision computed against the final size would
  # judge an early run by cases it could not have had.
  cluster_key <- paste(run_dates, cluster_cases$cluster_id, sep = "\r")
  cluster_size <- table(cluster_key)

  labelled <- merge(
    data.frame(
      run_date = run_dates,
      cluster_id = cluster_cases$cluster_id,
      source_key = cluster_cases$source_key,
      cluster_key = cluster_key,
      stringsAsFactors = FALSE
    ),
    data.frame(
      source_key = truth_cases$source_key,
      outbreak_id = truth_cases$outbreak_id,
      stringsAsFactors = FALSE
    ),
    by = "source_key"
  )
  if (nrow(labelled) == 0) {
    return(empty)
  }

  pairs <- stats::aggregate(
    list(n_overlap = labelled$source_key),
    by = list(
      run_date = labelled$run_date,
      cluster_id = labelled$cluster_id,
      outbreak_id = labelled$outbreak_id,
      cluster_key = labelled$cluster_key
    ),
    FUN = length
  )

  # How much of each outbreak had been sampled by each run. Counted per
  # (run, outbreak) rather than assumed: an outbreak with nothing sampled
  # yet has a denominator of zero, and a share of zero cases is not zero,
  # it is undefined - so it comes out NA rather than a number that would
  # read as "the cluster held none of it".
  asof <- vapply(
    seq_len(nrow(pairs)),
    function(i) {
      sum(
        truth_cases$outbreak_id == pairs$outbreak_id[i] &
          truth_dates <= pairs$run_date[i]
      )
    },
    integer(1)
  )

  n_cluster <- as.integer(cluster_size[pairs$cluster_key])
  n_full <- as.integer(outbreak_size[pairs$outbreak_id])
  out <- data.frame(
    run_date = as.Date(pairs$run_date, origin = "1970-01-01"),
    cluster_id = pairs$cluster_id,
    outbreak_id = pairs$outbreak_id,
    n_overlap = as.integer(pairs$n_overlap),
    n_cluster = n_cluster,
    n_outbreak_full = n_full,
    n_outbreak_asof = asof,
    precision = ifelse(n_cluster > 0, pairs$n_overlap / n_cluster, NA_real_),
    recall_full = ifelse(n_full > 0, pairs$n_overlap / n_full, NA_real_),
    recall_asof = ifelse(asof > 0, pairs$n_overlap / asof, NA_real_),
    stringsAsFactors = FALSE
  )
  out <- out[order(out$run_date, out$cluster_id, out$outbreak_id), ]
  rownames(out) <- NULL
  out
}

#' One row per seeded outbreak: was it found, by what, and how late
#'
#' `detected` is decided on the final state, against the whole outbreak:
#' some cluster's final membership holds at least `min_recall` of the
#' outbreak's cases, and at least `min_precision` of that cluster's own
#' cases are the outbreak's. Both directions, because a cluster that holds
#' an outbreak among five times as many background cases is a false alarm
#' on the cluster side, and the same cluster cannot also be the detection
#' of it. `detected_recall_only` is the one-directional answer, recall
#' alone, reported beside the headline and never instead of it. Each
#' delay is asked of the matched cluster on the runs at which it met
#' both thresholds. Detection *time* is then asked of that same cluster
#' and of the runs it existed in, in two ways, because they answer
#' different questions and reporting only the flattering one would be a
#' choice rather than a measurement:
#'
#' - `opened_run` is the run that first raised the matched cluster at all,
#'   whatever it held then. This is the earliest date anything appeared
#'   on the board that turned out to be this outbreak, and it is the most
#'   generous of the three.
#' - `detected_run` is the first run at which a dossier on the board was
#'   mostly this outbreak and held `min_recall` of it *as it stood that
#'   day*: any cluster visible that day (neither suppressed nor merged
#'   into another), with the same two thresholds. This is the operational
#'   answer: the day an epidemiologist had this outbreak in front of
#'   them. It need not be the cluster matched at the end: an outbreak
#'   seen first on a ward and later at its hospital was seen on the day
#'   of the ward's dossier, and timing it by the hospital's would measure
#'   how reconciliation rearranged the board afterwards. Asked only of an
#'   outbreak that is detected; `first_dossier_id` names that cluster.
#' - `detected_run_matched` is the same question asked of the matched
#'   cluster alone, reported beside it (`delay_from_first_matched`) so
#'   that what the choice of rule changes can be read.
#' - `captured_run` is the first run at which it held `min_recall` of the
#'   whole outbreak, cases still to come included. Necessarily on or
#'   after `detected_run`, and for a slowly accruing outbreak it can be
#'   much later, because it is partly a measure of how fast the outbreak
#'   grew.
#'
#' All three are reported. Picking one and calling it the delay would be
#' choosing a number rather than measuring one, and they can be days
#' apart.
#'
#' An outbreak nothing matched is not dropped, and its delay is not zero,
#' absent or imputed: `detected` is `FALSE`, every delay is `NA`, and
#' `censor_days` carries the time it was watched for, so time-to-
#' detection can be estimated with the misses in it as censored
#' observations rather than quietly left out of the median.
#'
#' @param overlap From `episodic_validation_overlap()`, with `visible`
#'   from `episodic_validation_mark_visible()`.
#' @param truth The `outbreaks` table from
#'   `episodic_synthetic_ground_truth()`.
#' @param truth_cases One row per injected case: `outbreak_id`,
#'   `source_key`, `sample_date`.
#' @param run_dates Every run date in the replay, in order.
#' @param min_recall,min_precision The matching thresholds.
#' @param clusters The per-cluster table, for the two things about the
#'   matched cluster that belong on the outbreak's own row: when it was
#'   first raised (`opened_run`) and what raised it (`first_detector`).
#'   `NULL` leaves both `NA`, which is what a caller with no cluster
#'   table in hand gets - not a zero, and not the first run date.
#' @return A data frame with one row per outbreak in `truth`.
#' @keywords internal
#' @noRd
episodic_validation_outbreak_rows <- function(overlap,
                                              truth,
                                              truth_cases,
                                              run_dates,
                                              min_recall = 0.5,
                                              min_precision = 0.5,
                                              clusters = NULL) {
  run_dates <- sort(as.Date(run_dates))
  if (length(run_dates) == 0) {
    stop(
      "A validation replay with no run dates cannot say anything about ",
      "detection. Widen the evaluation window.",
      call. = FALSE
    )
  }
  if (!"visible" %in% names(overlap)) {
    stop(
      "The overlap carries no `visible` column, so when a dossier was on ",
      "the board cannot be told; re-run the replay.",
      call. = FALSE
    )
  }
  last_run <- max(run_dates)
  first_run <- min(run_dates)
  # A season signal is no detection of an outbreak, as it is no false
  # alarm about one (`episodic_validation_cluster_rows()`).
  if (!is.null(clusters) && "season_signal" %in% names(clusters)) {
    overlap <- overlap[
      !overlap$cluster_id %in% clusters$cluster_id[clusters$season_signal], ,
      drop = FALSE
    ]
  }
  final <- overlap[overlap$run_date == last_run, , drop = FALSE]

  rows <- lapply(seq_len(nrow(truth)), function(i) {
    ob <- truth[i, ]
    id <- ob$outbreak_id
    own <- truth_cases[truth_cases$outbreak_id == id, , drop = FALSE]
    own_dates <- sort(as.Date(own$sample_date))
    mine_final <- final[final$outbreak_id == id, , drop = FALSE]

    # Two clusters can answer for an outbreak: the one holding most of it
    # whatever else it holds, and the one holding most of it while being
    # mostly it. Only the second detects it; the first is kept for the
    # recall-only figure reported beside the headline, and for saying how
    # close a miss came.
    nearest <- if (nrow(mine_final) == 0) {
      NULL
    } else {
      mine_final[which.max(mine_final$recall_full), ]
    }
    matching <- mine_final[
      !is.na(mine_final$recall_full) & mine_final$recall_full >= min_recall &
        !is.na(mine_final$precision) & mine_final$precision >= min_precision, ,
      drop = FALSE
    ]
    detected <- nrow(matching) > 0
    best <- if (detected) matching[which.max(matching$recall_full), ] else nearest
    detected_recall_only <- !is.null(nearest) && nearest$recall_full >= min_recall
    cluster_id <- if (detected) best$cluster_id else NA_integer_

    mine_all <- overlap[overlap$outbreak_id == id, , drop = FALSE]
    detected_run_matched <- episodic_validation_first_run(
      mine_all,
      cluster_id,
      "recall_asof",
      min_recall,
      min_precision = min_precision
    )
    first_dossier <- if (detected) {
      episodic_validation_first_dossier(mine_all, min_recall, min_precision)
    } else {
      NULL
    }
    detected_run <- if (is.null(first_dossier)) as.Date(NA) else first_dossier$run_date
    first_dossier_id <- if (is.null(first_dossier)) NA_integer_ else first_dossier$cluster_id
    captured_run <- episodic_validation_first_run(
      mine_all,
      cluster_id,
      "recall_full",
      min_recall,
      min_precision = min_precision
    )

    # Fragmentation. Two counts, because "how many dossiers was this
    # outbreak split across" and "how many dossiers did it touch at all"
    # are different operational costs, and the second is always at least
    # the first.
    touching <- unique(mine_final$cluster_id)
    attributable <- unique(
      mine_final$cluster_id[
        !is.na(mine_final$precision) & mine_final$precision >= min_precision
      ]
    )

    remaining <- if (is.na(detected_run)) {
      NA_integer_
    } else {
      sum(own_dates > detected_run)
    }
    matched <- if (is.na(cluster_id) || is.null(clusters)) {
      NULL
    } else {
      clusters[clusters$cluster_id == cluster_id, , drop = FALSE]
    }
    opened_run <- if (is.null(matched) || nrow(matched) != 1) {
      as.Date(NA)
    } else {
      as.Date(matched$opened_run[1])
    }
    first_detector <- if (is.null(matched) || nrow(matched) != 1) {
      NA_character_
    } else {
      matched$first_detector[1]
    }
    data.frame(
      outbreak_id = id,
      label = ob$label,
      pathogen = ob$pathogen,
      expected_channel = ob$expected_channel,
      expected_level = ob$expected_level,
      n_cases = nrow(own),
      first_day = ob$first_day,
      third_case_day = if (length(own_dates) >= 3) own_dates[3] else as.Date(NA),
      peak_day = ob$peak_day,
      last_day = ob$last_day,
      # An outbreak already over when the replay began was handed to the
      # first run whole, so its delay measures the replay's start date
      # and nothing else. Flagged rather than dropped: it still counts
      # towards sensitivity, and the flag is what keeps it out of the
      # timeliness figures.
      fully_prospective = ob$first_day >= first_run,
      detected = detected,
      detected_recall_only = detected_recall_only,
      cluster_id = cluster_id,
      recall_full = if (is.null(best)) NA_real_ else best$recall_full,
      precision = if (is.null(best)) NA_real_ else best$precision,
      opened_run = opened_run,
      first_detector = first_detector,
      detected_run = detected_run,
      first_dossier_id = first_dossier_id,
      detected_run_matched = detected_run_matched,
      captured_run = captured_run,
      delay_from_open = as.numeric(opened_run - ob$first_day),
      delay_from_first = as.numeric(detected_run - ob$first_day),
      delay_from_first_matched = as.numeric(detected_run_matched - ob$first_day),
      delay_from_third = if (length(own_dates) >= 3) {
        as.numeric(detected_run - own_dates[3])
      } else {
        NA_real_
      },
      # Watched until its own last case, or until the replay stopped,
      # whichever came first: nothing can be said about days nobody ran.
      censor_days = as.numeric(min(ob$last_day, last_run) - ob$first_day),
      detected_before_peak = if (is.na(detected_run)) {
        NA
      } else {
        detected_run < ob$peak_day
      },
      n_cases_remaining = remaining,
      share_remaining = if (is.na(remaining)) {
        NA_real_
      } else {
        remaining / nrow(own)
      },
      n_clusters_attributable = length(attributable),
      n_clusters_touching = length(touching),
      design = episodic_validation_truth_value(ob, "design", NA_character_),
      functional_check = episodic_validation_truth_value(ob, "functional_check", FALSE),
      setting = episodic_validation_truth_value(ob, "setting", NA_character_),
      n_places = episodic_validation_truth_value(ob, "n_places", NA_integer_),
      n_institutions = episodic_validation_truth_value(ob, "n_institutions", NA_integer_),
      duration_days = episodic_validation_truth_value(ob, "duration_days", NA_real_),
      excess_catchment = episodic_validation_truth_value(ob, "excess_catchment", NA_real_),
      excess_local = episodic_validation_truth_value(ob, "excess_local", NA_real_),
      stringsAsFactors = FALSE
    )
  })
  out <- if (length(rows) == 0) {
    episodic_validation_outbreak_rows_empty()
  } else {
    do.call(rbind, rows)
  }
  rownames(out) <- NULL
  out
}

#' The first run at which one cluster crossed a recall threshold
#'
#' @return A `Date`, or `NA` when the cluster is `NA` (nothing matched)
#'   or never crossed.
#' @keywords internal
#' @noRd
episodic_validation_first_run <- function(overlap_for_outbreak,
                                          cluster_id,
                                          column,
                                          threshold,
                                          min_precision = 0) {
  if (is.na(cluster_id) || nrow(overlap_for_outbreak) == 0) {
    return(as.Date(NA))
  }
  mine <- overlap_for_outbreak[
    overlap_for_outbreak$cluster_id == cluster_id, ,
    drop = FALSE
  ]
  value <- mine[[column]]
  # On the day, the dossier has to have been mostly this outbreak as
  # well as holding enough of it: a cluster that held the outbreak's
  # first cases among a crowd of others was not yet a detection of it.
  crossed <- mine$run_date[
    !is.na(value) & value >= threshold &
      !is.na(mine$precision) & mine$precision >= min_precision
  ]
  if (length(crossed) == 0) as.Date(NA) else min(crossed)
}

#' @keywords internal
#' @noRd
episodic_validation_outbreak_rows_empty <- function() {
  data.frame(
    outbreak_id = character(0),
    label = character(0),
    pathogen = character(0),
    expected_channel = character(0),
    expected_level = character(0),
    n_cases = integer(0),
    first_day = as.Date(character(0)),
    third_case_day = as.Date(character(0)),
    peak_day = as.Date(character(0)),
    last_day = as.Date(character(0)),
    fully_prospective = logical(0),
    detected = logical(0),
    detected_recall_only = logical(0),
    cluster_id = integer(0),
    recall_full = numeric(0),
    precision = numeric(0),
    opened_run = as.Date(character(0)),
    first_detector = character(0),
    detected_run = as.Date(character(0)),
    first_dossier_id = integer(0),
    detected_run_matched = as.Date(character(0)),
    captured_run = as.Date(character(0)),
    delay_from_open = numeric(0),
    delay_from_first = numeric(0),
    delay_from_first_matched = numeric(0),
    delay_from_third = numeric(0),
    censor_days = numeric(0),
    detected_before_peak = logical(0),
    n_cases_remaining = integer(0),
    share_remaining = numeric(0),
    n_clusters_attributable = integer(0),
    n_clusters_touching = integer(0),
    design = character(0),
    functional_check = logical(0),
    setting = character(0),
    n_places = integer(0),
    n_institutions = integer(0),
    duration_days = numeric(0),
    excess_catchment = numeric(0),
    excess_local = numeric(0),
    stringsAsFactors = FALSE
  )
}

#' One descriptive column of a truth row, or what stands for it
#'
#' A truth table written by hand, as the matching tests write them, need
#' not carry the generator's descriptive columns. `functional_check`
#' falls back to `FALSE`, since an outbreak nobody marked as a functional
#' check is an ordinary one; every other column to `NA`, since its value
#' is unknown, not zero.
#' @keywords internal
#' @noRd
episodic_validation_truth_value <- function(ob, column, missing) {
  if (column %in% names(ob)) ob[[column]][1] else missing
}

#' One row per cluster raised: true positive or false alarm
#'
#' A cluster is a true positive when at least `min_precision` of *its
#' own* cases are excess: cases of seeded outbreaks, whichever (its
#' `excess_share`). An outbreak is more than expected for its place and
#' time, and so is a rise made of several: an area or a region whose
#' cases are mostly two or three care homes' outbreaks is a correct
#' signal at its own level, beside the homes' own. Anything else is a
#' false alarm - including a cluster that holds every case of a seeded
#' outbreak and forty endemic ones besides, which is a real result and
#' not a technicality: a dossier that is one part outbreak to five parts
#' background is not a dossier about the outbreak.
#'
#' Finding an outbreak asks more, and is decided elsewhere
#' (`episodic_validation_outbreak_rows()`): a cluster that is mostly that
#' one outbreak. `outbreak_id`, `n_overlap`, `precision` and
#' `recall_full` describe the outbreak a cluster holds most of.
#'
#' A cluster merged into another is not counted at all. It is not an
#' alarm an epidemiologist was ever shown; the survivor it merged into is
#' the one on the board.
#'
#' Nor is a season signal (`season_signal`): a cluster raised by a season
#' detector alone (`episodic_validation_season_detectors()`). MEM says
#' when a season has started, which is expected, and an outbreak is
#' whatever is more than expected; it is not an outbreak detector, so
#' its signals are neither false alarms nor detections of an outbreak,
#' and are reported apart. A cluster an outbreak detector also raised is
#' judged as an outbreak alarm like any other.
#'
#' Nor is a cluster opened before `evaluation_start`, during the warm-up
#' runs (`opened_in_warmup`). Surveillance runs continuously; a replay
#' starts cold, and its first run evaluates every detector's whole
#' lookback at once, raising in one run what continuous surveillance
#' raised over the preceding weeks. No seeded outbreak begins before the
#' evaluation window, so those clusters can only ever score as false
#' alarms, and would charge every strategy for the replay's start rather
#' than for anything it does. Such a cluster still answers for an
#' outbreak whose cases it later takes in: it is on the board, and the
#' outbreak is matched on whatever the board holds.
#'
#' @param overlap From `episodic_validation_overlap()`, at any run.
#' @param clusters One row per cluster, with `cluster_id`, `n_cases`,
#'   `opened_run`, `suppressed`, `merged`, `priority_score`, `detectors`,
#'   `level` and `pathogen`.
#' @param min_precision The share of a cluster's own cases that must
#'   belong to one outbreak.
#' @param evaluation_start The first run that is scored, a `Date`; `NULL`
#'   for a replay without warm-up runs, in which every cluster is scored.
#' @return `clusters` with `outbreak_id`, `n_overlap`, `precision`,
#'   `recall_full`, `excess_share`, `true_positive`, `season_signal`,
#'   `opened_in_warmup` and `counted` added.
#' @keywords internal
#' @noRd
episodic_validation_cluster_rows <- function(overlap,
                                             clusters,
                                             min_precision = 0.5,
                                             evaluation_start = NULL) {
  episodic_validation_require_columns(
    clusters,
    c("cluster_id", "n_cases", "merged"),
    "clusters"
  )
  n <- nrow(clusters)
  clusters$outbreak_id <- rep(NA_character_, n)
  clusters$n_overlap <- rep(0L, n)
  clusters$precision <- rep(0, n)
  clusters$recall_full <- rep(NA_real_, n)
  clusters$excess_share <- rep(0, n)
  if (nrow(clusters) > 0 && nrow(overlap) > 0) {
    for (i in seq_len(nrow(clusters))) {
      mine <- overlap[overlap$cluster_id == clusters$cluster_id[i], ]
      if (nrow(mine) == 0) {
        next
      }
      best <- mine[which.max(mine$precision), ]
      clusters$outbreak_id[i] <- best$outbreak_id
      clusters$n_overlap[i] <- best$n_overlap
      clusters$precision[i] <- best$precision
      clusters$recall_full[i] <- best$recall_full
      clusters$excess_share[i] <- sum(mine$precision)
    }
  }
  # A cluster holding no seeded case at all has precision 0, and that is
  # a measurement: every one of its cases is background. Distinct from a
  # cluster with no cases at all, which cannot be scored and is NA.
  empty <- clusters$n_cases == 0
  clusters$precision[empty] <- NA_real_
  clusters$excess_share[empty] <- NA_real_
  clusters$true_positive <- !is.na(clusters$excess_share) &
    clusters$excess_share >= min_precision
  clusters$season_signal <- if ("detectors" %in% names(clusters)) {
    episodic_validation_season_signal(clusters$detectors)
  } else {
    rep(FALSE, n)
  }
  clusters$opened_in_warmup <- if (is.null(evaluation_start)) {
    rep(FALSE, n)
  } else {
    if (!inherits(evaluation_start, "Date") || length(evaluation_start) != 1 ||
      is.na(evaluation_start)) {
      stop("`evaluation_start` must be NULL or a single Date.", call. = FALSE)
    }
    !is.na(clusters$opened_run) & as.Date(clusters$opened_run) < evaluation_start
  }
  clusters$counted <- !clusters$merged & !clusters$season_signal &
    !clusters$opened_in_warmup
  clusters
}

#' The detectors that signal a season rather than an outbreak
#' @keywords internal
#' @noRd
episodic_validation_season_detectors <- function() {
  episodic_season_detectors
}

#' Was a cluster raised by season detectors alone?
#'
#' @param detectors The clusters' `detectors`, `+`-separated.
#' @return A logical vector; `FALSE` where `detectors` is `NA`, since a
#'   cluster nobody can say raised it is not shown to be a season signal.
#' @keywords internal
#' @noRd
episodic_validation_season_signal <- function(detectors) {
  vapply(
    strsplit(as.character(detectors), "+", fixed = TRUE),
    function(d) length(d) > 0 && !anyNA(d) && all(d %in% episodic_validation_season_detectors()),
    logical(1)
  )
}

#' Refuse a data frame that is missing a column this needs
#' @keywords internal
#' @noRd
episodic_validation_require_columns <- function(x, columns, what) {
  if (!is.data.frame(x)) {
    stop("`", what, "` must be a data frame.", call. = FALSE)
  }
  missing <- setdiff(columns, names(x))
  if (length(missing) > 0) {
    stop(
      "`",
      what,
      "` is missing the column(s) ",
      paste0("`", missing, "`", collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' One row per raw detection: whose cases it raised an alarm on
#'
#' The unreconciled view of a replay. Every detection a run reports is
#' counted as an alarm of its own, as it would be with no reconciliation,
#' no lattice suppression and nothing carried from one run to the next:
#' the same outbreak detected on four streams over five runs is twenty
#' alarms. Detections do not depend on cluster state, so this is read
#' from the same replay as the reconciled result and costs no second
#' run.
#'
#' A raw detection is attributed to the seeded outbreak holding the
#' largest share of its own cases, and is a true alarm when at least
#' `min_precision` of its cases are excess, from whichever outbreaks,
#' which is the rule a cluster is held to. There
#' is no recall rule for it: a weekly detection of a three-month outbreak
#' holds a week of it, and that is a correct alarm, not a partial one.
#'
#' @param detections One row per raw detection: `detection_id`,
#'   `run_date`, `detector`, `level`, `pathogen`, `n_cases`.
#' @param overlap `episodic_validation_overlap()` over the detections'
#'   case sets, with the detection id in `cluster_id`.
#' @param min_precision The share of a detection's own cases that must
#'   belong to one outbreak.
#' @return `detections` with `outbreak_id`, `n_overlap`, `precision`,
#'   `recall_full`, `excess_share` and `true_positive` added. A detection
#'   holding no seeded case has precision and excess share 0, a
#'   measurement; one holding no case at all has `NA` for both and is not
#'   a true alarm.
#' @keywords internal
#' @noRd
episodic_validation_detection_rows <- function(detections,
                                               overlap,
                                               min_precision = 0.5) {
  episodic_validation_require_columns(
    detections,
    c("detection_id", "run_date", "detector", "level", "pathogen", "n_cases"),
    "detections"
  )
  n <- nrow(detections)
  detections$outbreak_id <- rep(NA_character_, n)
  detections$n_overlap <- rep(0L, n)
  detections$precision <- rep(0, n)
  detections$recall_full <- rep(NA_real_, n)
  detections$excess_share <- rep(0, n)
  if (n > 0 && nrow(overlap) > 0) {
    excess <- tapply(overlap$precision, overlap$cluster_id, sum)
    at_excess <- match(as.character(detections$detection_id), names(excess))
    detections$excess_share[!is.na(at_excess)] <- as.numeric(excess[at_excess[!is.na(at_excess)]])
    overlap <- overlap[order(overlap$cluster_id, -overlap$precision, overlap$outbreak_id), ]
    best <- overlap[!duplicated(overlap$cluster_id), , drop = FALSE]
    at <- match(detections$detection_id, best$cluster_id)
    hit <- !is.na(at)
    detections$outbreak_id[hit] <- best$outbreak_id[at[hit]]
    detections$n_overlap[hit] <- best$n_overlap[at[hit]]
    detections$precision[hit] <- best$precision[at[hit]]
    detections$recall_full[hit] <- best$recall_full[at[hit]]
  }
  detections$precision[detections$n_cases == 0] <- NA_real_
  detections$excess_share[detections$n_cases == 0] <- NA_real_
  episodic_validation_detection_classify(detections, min_precision)
}

#' Mark which raw detections are true alarms, at a threshold
#' @param detections Rows from `episodic_validation_detection_rows()`.
#' @param min_precision The threshold.
#' @return `detections` with `true_positive` set.
#' @keywords internal
#' @noRd
episodic_validation_detection_classify <- function(detections, min_precision) {
  if (!"excess_share" %in% names(detections)) {
    stop(
      "These detections carry no excess share to classify on. They come ",
      "from an older version of the harness; re-run the replay.",
      call. = FALSE
    )
  }
  detections$true_positive <- !is.na(detections$excess_share) &
    detections$excess_share >= min_precision
  detections
}

#' How many raw alarms each seeded outbreak raised
#'
#' @param outbreaks Per-outbreak rows of one seed.
#' @param detections Classified raw detections of the same seed.
#' @return `outbreaks` with `n_alarms_unreconciled`: the raw detections
#'   attributed to the outbreak as true alarms, over every run. Zero is a
#'   measurement here (the outbreak raised no alarm), not a missing value.
#' @keywords internal
#' @noRd
episodic_validation_outbreak_raw_alarms <- function(outbreaks, detections) {
  season <- detections$detector %in% episodic_validation_season_detectors()
  attributed <- detections$outbreak_id[detections$true_positive & !season]
  outbreaks$n_alarms_unreconciled <- vapply(
    outbreaks$outbreak_id,
    function(id) sum(attributed == id, na.rm = TRUE),
    integer(1)
  )
  outbreaks
}

#' A zero-row raw detection table with every column a full one has
#' @keywords internal
#' @noRd
episodic_validation_detections_empty <- function() {
  data.frame(
    detection_id = integer(0),
    run_date = as.Date(character(0)),
    detector = character(0),
    level = character(0),
    pathogen = character(0),
    n_cases = integer(0),
    expected = numeric(0),
    params = character(0),
    filed_in = integer(0),
    outbreak_id = character(0),
    n_overlap = integer(0),
    precision = numeric(0),
    recall_full = numeric(0),
    excess_share = numeric(0),
    true_positive = logical(0),
    stringsAsFactors = FALSE
  )
}

#' The first dossier on the board that was mostly one outbreak
#'
#' @param overlap_for_outbreak One outbreak's rows of the overlap, every
#'   run, with `visible`.
#' @param min_recall,min_precision The matching thresholds, asked of the
#'   outbreak as it stood that day.
#' @return `NULL` when no visible cluster ever met both, otherwise one row:
#'   `run_date` and `cluster_id`, the lowest cluster id on the earliest
#'   such run.
#' @keywords internal
#' @noRd
episodic_validation_first_dossier <- function(overlap_for_outbreak,
                                              min_recall,
                                              min_precision) {
  ok <- overlap_for_outbreak[
    overlap_for_outbreak$visible &
      !is.na(overlap_for_outbreak$recall_asof) &
      overlap_for_outbreak$recall_asof >= min_recall &
      !is.na(overlap_for_outbreak$precision) &
      overlap_for_outbreak$precision >= min_precision, ,
    drop = FALSE
  ]
  if (nrow(ok) == 0) {
    return(NULL)
  }
  ok <- ok[order(ok$run_date, ok$cluster_id), , drop = FALSE]
  data.frame(run_date = as.Date(ok$run_date[1]), cluster_id = as.integer(ok$cluster_id[1]))
}

#' Mark each row of the overlap with whether its cluster was on the board
#'
#' A cluster suppressed behind another, or merged into another, on a run
#' was not a dossier anyone saw that day, whatever it held. Read from the
#' per-run cluster snapshots; a method that neither suppresses nor merges
#' passes `NULL`, and every one of its alarms was on the board.
#'
#' @param overlap From `episodic_validation_overlap()`.
#' @param snapshots `NULL`, or one row per run and cluster: `run_date`,
#'   `cluster_id`, `suppressed`, `merged`.
#' @return `overlap` with a logical `visible`.
#' @keywords internal
#' @noRd
episodic_validation_mark_visible <- function(overlap, snapshots = NULL) {
  if (is.null(snapshots)) {
    overlap$visible <- rep(TRUE, nrow(overlap))
    return(overlap)
  }
  episodic_validation_require_columns(
    snapshots,
    c("run_date", "cluster_id", "suppressed", "merged"),
    "snapshots"
  )
  key <- function(d) paste(as.Date(d$run_date), d$cluster_id, sep = "\r")
  at <- match(key(overlap), key(snapshots))
  if (anyNA(at)) {
    stop(
      "A cluster in the overlap has no snapshot on that run, so whether ",
      "it was on the board cannot be told.",
      call. = FALSE
    )
  }
  overlap$visible <- !snapshots$suppressed[at] & !snapshots$merged[at]
  overlap
}
