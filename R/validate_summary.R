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

# Assembling the per-outbreak, per-cluster and per-run tables into the
# headline numbers. Pure, like the rest of the harness's arithmetic.

#' Every headline number, in one long table
#'
#' Long rather than wide on purpose: the metrics have different shapes -
#' proportions with binomial intervals, rates with Poisson ones, medians
#' with interquartile ranges - and forcing them into one wide row per
#' group would mean a column that means something different depending on
#' which row you are reading. One row per (metric, group) keeps each
#' number next to the denominator and the interval that belong to it,
#' which is also the shape a results table in a paper wants.
#'
#' @param outbreaks Per-(seed, outbreak) rows, from
#'   `episodic_validation_outbreak_rows()` with a `seed` column added.
#' @param clusters Per-(seed, cluster) rows, from
#'   `episodic_validation_cluster_rows()` with a `seed` column added.
#' @param runs Per-(seed, run) rows: `seed`, `run_date`, `n_streams`,
#'   `stream_weeks`, `weeks`, `n_farrington_tests`,
#'   `n_farrington_detections`, `farrington_expected_false_alarms`,
#'   `n_clusters_new`, `n_clusters_new_visible`.
#' @param detections The raw detections of every run, classified by
#'   `episodic_validation_detection_rows()`, with a `seed` column; `NULL`
#'   for none, in which case the unreconciled rows are left out rather
#'   than reported as zero alarms.
#' @param stream_levels Streams watched per (seed, run, level):
#'   `seed`, `run_date`, `level`, `stream_weeks`. `NULL` leaves out the
#'   rows that need a per-level denominator.
#' @return A data frame in `episodic_validation_summary_empty()`'s shape.
#' @keywords internal
#' @noRd
episodic_validation_summarise <- function(outbreaks,
                                          clusters,
                                          runs,
                                          detections = NULL,
                                          stream_levels = NULL) {
  seeds <- sort(unique(runs$seed))
  rows <- list()
  add <- function(row) {
    rows[[length(rows) + 1]] <<- row
    invisible(NULL)
  }

  per_seed <- function(df, fun) {
    vapply(
      seeds,
      function(s) as.numeric(fun(df[df$seed == s, , drop = FALSE])),
      numeric(1)
    )
  }
  counted <- clusters[clusters$counted, , drop = FALSE]
  visible <- counted[!counted$suppressed, , drop = FALSE]
  timeliness <- outbreaks[
    outbreaks$detected & outbreaks$fully_prospective, ,
    drop = FALSE
  ]

  # ------------------------------------------------------------------
  # 1. Detection performance
  add(episodic_validation_proportion_row(
    "sensitivity",
    "overall",
    "all outbreaks",
    per_seed(outbreaks, function(d) sum(d$detected)),
    per_seed(outbreaks, nrow)
  ))
  # Recall alone, beside the headline: what the figure would be if a
  # cluster holding an outbreak among mostly background cases counted as
  # finding it.
  if ("detected_recall_only" %in% names(outbreaks)) {
    add(episodic_validation_proportion_row(
      "sensitivity",
      "overall",
      "all outbreaks, recall only",
      per_seed(outbreaks, function(d) sum(d$detected_recall_only)),
      per_seed(outbreaks, nrow)
    ))
  }
  # An outbreak a rule finds by definition (one case of an organism it
  # alarms on at one case) is a check that the rule works, not a trial
  # of whether detection does: the pooled proportion is given without
  # it too, so it can be quoted without it.
  checks <- outbreaks$functional_check %in% TRUE
  if (any(checks)) {
    trials <- outbreaks[!checks, , drop = FALSE]
    add(episodic_validation_proportion_row(
      "sensitivity",
      "overall",
      "all outbreaks except functional checks",
      per_seed(trials, function(d) sum(d$detected)),
      per_seed(trials, nrow)
    ))
  }
  for (id in sort(unique(outbreaks$outbreak_id))) {
    mine <- outbreaks[outbreaks$outbreak_id == id, , drop = FALSE]
    add(episodic_validation_proportion_row(
      "sensitivity",
      "outbreak_shape",
      id,
      per_seed(mine, function(d) sum(d$detected)),
      per_seed(mine, nrow)
    ))
  }
  for (channel in sort(unique(outbreaks$expected_channel))) {
    mine <- outbreaks[outbreaks$expected_channel == channel, , drop = FALSE]
    add(episodic_validation_proportion_row(
      "sensitivity",
      "design_channel",
      channel,
      per_seed(mine, function(d) sum(d$detected)),
      per_seed(mine, nrow)
    ))
  }

  add(episodic_validation_proportion_row(
    "ppv",
    "overall",
    "all clusters raised",
    per_seed(counted, function(d) sum(d$true_positive)),
    per_seed(counted, nrow)
  ))
  add(episodic_validation_proportion_row(
    "ppv",
    "overall",
    "clusters left after lattice suppression",
    per_seed(visible, function(d) sum(d$true_positive)),
    per_seed(visible, nrow)
  ))
  # The same board with each outbreak counted once: a strategy that
  # raises one outbreak as several clusters (one per institution it
  # touches, or at two levels) shows the epidemiologist one real event,
  # not several, and counting each of its clusters as another true
  # positive rewards fragmentation. Over the outbreaks reached and the
  # false alarms beside them.
  add(episodic_validation_proportion_row(
    "ppv",
    "overall",
    "each outbreak counted once",
    per_seed(counted, episodic_validation_outbreaks_reached),
    per_seed(counted, function(d) {
      episodic_validation_outbreaks_reached(d) + sum(!d$true_positive)
    })
  ))
  add(episodic_validation_proportion_row(
    "ppv",
    "overall",
    "each outbreak counted once, after lattice suppression",
    per_seed(visible, episodic_validation_outbreaks_reached),
    per_seed(visible, function(d) {
      episodic_validation_outbreaks_reached(d) + sum(!d$true_positive)
    })
  ))
  for (detector in episodic_validation_detector_groups(counted$first_detector)) {
    mine <- counted[which(counted$first_detector == detector), , drop = FALSE]
    add(episodic_validation_proportion_row(
      "ppv",
      "first_detector",
      detector,
      per_seed(mine, function(d) sum(d$true_positive)),
      per_seed(mine, nrow)
    ))
  }
  for (detector in episodic_validation_detector_groups(counted$detectors, split = TRUE)) {
    mine <- counted[
      which(vapply(
        strsplit(counted$detectors, "+", fixed = TRUE),
        function(x) detector %in% x,
        logical(1)
      )), ,
      drop = FALSE
    ]
    add(episodic_validation_proportion_row(
      "ppv",
      "any_detector",
      detector,
      per_seed(mine, function(d) sum(d$true_positive)),
      per_seed(mine, nrow)
    ))
  }

  stream_weeks <- per_seed(runs, function(d) sum(d$stream_weeks))
  weeks <- per_seed(runs, function(d) sum(d$weeks))
  add(episodic_validation_rate_row(
    "false_alarms",
    "overall",
    "all clusters raised, per week watched",
    per_seed(counted, function(d) sum(!d$true_positive)),
    weeks,
    unit = "per week"
  ))
  for (detector in episodic_validation_detector_groups(counted$first_detector)) {
    add(episodic_validation_rate_row(
      "false_alarms",
      "first_detector",
      detector,
      per_seed(counted, function(d) {
        sum(!d$true_positive & d$first_detector %in% detector)
      }),
      stream_weeks,
      unit = "per 1,000 stream-weeks",
      scale = 1000
    ))
  }
  # What Farrington's own significance level promises, beside what it
  # delivered: the sum of the levels it tested at is the number of false
  # alarms it would raise on average with nothing happening anywhere.
  if (any(!is.na(runs$n_farrington_tests))) {
    add(episodic_validation_value_row(
      "farrington_tests",
      "overall",
      "stream-weeks tested per run",
      runs$seed,
      runs$n_farrington_tests,
      unit = "per run"
    ))
    add(episodic_validation_value_row(
      "farrington_nominal_false_alarms",
      "overall",
      "sum of the significance levels tested at",
      runs$seed,
      runs$farrington_expected_false_alarms,
      unit = "per run"
    ))
    add(episodic_validation_value_row(
      "farrington_detections",
      "overall",
      "detections reported",
      runs$seed,
      runs$n_farrington_detections,
      unit = "per run"
    ))
  }
  add(episodic_validation_rate_row(
    "false_alarms",
    "overall",
    "all clusters raised",
    per_seed(counted, function(d) sum(!d$true_positive)),
    stream_weeks,
    unit = "per 1,000 stream-weeks",
    scale = 1000
  ))
  add(episodic_validation_rate_row(
    "false_alarms",
    "overall",
    "clusters left after lattice suppression",
    per_seed(visible, function(d) sum(!d$true_positive)),
    stream_weeks,
    unit = "per 1,000 stream-weeks",
    scale = 1000
  ))
  add(episodic_validation_rate_row(
    "alarms",
    "overall",
    "all clusters raised",
    per_seed(counted, nrow),
    stream_weeks,
    unit = "per 1,000 stream-weeks",
    scale = 1000
  ))

  add(episodic_validation_value_row(
    "case_recall",
    "overall",
    "best-matching cluster per outbreak",
    outbreaks$seed,
    outbreaks$recall_full,
    unit = "share of the outbreak"
  ))
  for (id in sort(unique(outbreaks$outbreak_id))) {
    mine <- outbreaks[outbreaks$outbreak_id == id, , drop = FALSE]
    add(episodic_validation_value_row(
      "case_recall",
      "outbreak_shape",
      id,
      mine$seed,
      mine$recall_full,
      unit = "share of the outbreak"
    ))
  }
  add(episodic_validation_value_row(
    "case_precision",
    "overall",
    "all clusters raised",
    counted$seed,
    counted$precision,
    unit = "share of the cluster"
  ))
  add(episodic_validation_value_row(
    "fragmentation",
    "overall",
    "clusters one detected outbreak was split across",
    outbreaks$seed[outbreaks$detected],
    outbreaks$n_clusters_attributable[outbreaks$detected],
    unit = "clusters"
  ))

  # Which channel found each shape. Not the same question as PPV per
  # detector, and not answerable by it: this is what actually got there
  # first for an outbreak that is known to be real, per seed, so a
  # detector that wins in half the realisations is visible as half.
  detected_outbreaks <- outbreaks[outbreaks$detected, , drop = FALSE]
  for (id in sort(unique(detected_outbreaks$outbreak_id))) {
    mine <- detected_outbreaks[
      detected_outbreaks$outbreak_id == id, ,
      drop = FALSE
    ]
    for (detector in episodic_validation_detector_groups(mine$first_detector)) {
      add(episodic_validation_proportion_row(
        "found_first_by",
        "outbreak_shape",
        paste(id, detector, sep = ": "),
        per_seed(mine, function(d) {
          sum(!is.na(d$first_detector) & d$first_detector == detector)
        }),
        per_seed(mine, function(d) sum(!is.na(d$first_detector)))
      ))
    }
  }

  # ------------------------------------------------------------------
  # 2. Timeliness
  # Three delays, because the day something first appeared on the board,
  # the day what appeared was mostly this outbreak, and the day it held
  # most of the whole outbreak are three different claims, and they can
  # be days apart. Reporting one of them as "the delay" would be a
  # choice rather than a measurement.
  add(episodic_validation_value_row(
    "delay_from_cluster_opening",
    "overall",
    "detected outbreaks that began inside the window",
    timeliness$seed,
    timeliness$delay_from_open,
    unit = "days"
  ))
  add(episodic_validation_value_row(
    "delay_from_first_case",
    "overall",
    "detected outbreaks that began inside the window",
    timeliness$seed,
    timeliness$delay_from_first,
    unit = "days"
  ))
  # The same delay asked of the matched cluster alone, beside it: what
  # timing by the first dossier on the board rather than the last one
  # standing changes is then read, not assumed.
  add(episodic_validation_value_row(
    "delay_from_first_case_matched_cluster",
    "overall",
    "detected outbreaks that began inside the window",
    timeliness$seed,
    timeliness$delay_from_first_matched,
    unit = "days"
  ))
  add(episodic_validation_value_row(
    "delay_from_third_case",
    "overall",
    "detected outbreaks that began inside the window",
    timeliness$seed,
    timeliness$delay_from_third,
    unit = "days"
  ))
  for (id in sort(unique(timeliness$outbreak_id))) {
    mine <- timeliness[timeliness$outbreak_id == id, , drop = FALSE]
    add(episodic_validation_value_row(
      "delay_from_first_case",
      "outbreak_shape",
      id,
      mine$seed,
      mine$delay_from_first,
      unit = "days"
    ))
  }
  add(episodic_validation_proportion_row(
    "never_detected",
    "overall",
    "all outbreaks",
    per_seed(outbreaks, function(d) sum(!d$detected)),
    per_seed(outbreaks, nrow)
  ))

  # The censored estimate, over every outbreak that began inside the
  # window - the misses included, as censored observations. Quoted
  # alongside `never_detected`, never on its own: a median delay without
  # the share never detected beside it is the number this whole section
  # exists to avoid.
  prospective <- outbreaks[outbreaks$fully_prospective, , drop = FALSE]
  km <- episodic_validation_km(
    ifelse(
      prospective$detected,
      prospective$delay_from_first,
      prospective$censor_days
    ),
    prospective$detected
  )
  add(episodic_validation_summary_single(
    "time_to_detection_km_median",
    "overall",
    "outbreaks that began inside the window, misses censored",
    estimate = episodic_validation_km_median(km),
    numerator = sum(prospective$detected),
    denominator = nrow(prospective),
    n_seeds = length(seeds),
    unit = "days"
  ))

  add(episodic_validation_proportion_row(
    "detected_before_peak",
    "overall",
    "detected outbreaks that began inside the window",
    per_seed(timeliness, function(d) sum(d$detected_before_peak, na.rm = TRUE)),
    per_seed(timeliness, function(d) sum(!is.na(d$detected_before_peak)))
  ))
  add(episodic_validation_value_row(
    "cases_still_to_come_at_detection",
    "overall",
    "detected outbreaks that began inside the window",
    timeliness$seed,
    timeliness$share_remaining,
    unit = "share of the outbreak"
  ))

  # ------------------------------------------------------------------
  # 3. Alarm burden
  add(episodic_validation_value_row(
    "clusters_raised_per_run",
    "overall",
    "before lattice suppression",
    runs$seed,
    runs$n_clusters_new,
    unit = "clusters per run"
  ))
  add(episodic_validation_value_row(
    "clusters_raised_per_run",
    "overall",
    "after lattice suppression",
    runs$seed,
    runs$n_clusters_new_visible,
    unit = "clusters per run"
  ))
  add(episodic_validation_value_row(
    "streams_watched_per_run",
    "overall",
    "all streams",
    runs$seed,
    runs$n_streams,
    unit = "streams"
  ))

  # ------------------------------------------------------------------
  # 5. Triage quality
  auc <- vapply(
    seeds,
    function(s) {
      mine <- counted[counted$seed == s, , drop = FALSE]
      episodic_validation_auc(mine$priority_score, mine$true_positive)
    },
    numeric(1)
  )
  add(episodic_validation_value_row(
    "priority_score_auc",
    "overall",
    "true positives against false alarms",
    seeds,
    auc,
    unit = "AUC"
  ))
  add(episodic_validation_value_row(
    "priority_score",
    "cluster_class",
    "true positive",
    counted$seed[counted$true_positive],
    counted$priority_score[counted$true_positive],
    unit = "score"
  ))
  add(episodic_validation_value_row(
    "priority_score",
    "cluster_class",
    "false alarm",
    counted$seed[!counted$true_positive],
    counted$priority_score[!counted$true_positive],
    unit = "score"
  ))

  # ------------------------------------------------------------------
  # 6. Reconciliation, ablated
  # The same replay, read twice: as the clusters reconciliation made of
  # it, and as every raw detection of every run counted as an alarm of
  # its own. "One outbreak, one cluster" is the claim, and alarms per
  # seeded outbreak and false alarms per run, with and without, are its
  # measurement.
  n_runs <- per_seed(runs, nrow)
  add(episodic_validation_rate_row(
    "alarms_per_outbreak",
    "reconciliation",
    "with reconciliation (clusters)",
    per_seed(outbreaks, function(d) sum(d$n_clusters_attributable)),
    per_seed(outbreaks, nrow),
    unit = "per outbreak"
  ))
  add(episodic_validation_rate_row(
    "false_alarms",
    "reconciliation",
    "with reconciliation (clusters), per run",
    per_seed(counted, function(d) sum(!d$true_positive)),
    n_runs,
    unit = "per run"
  ))
  add(episodic_validation_rate_row(
    "season_signals",
    "overall",
    "clusters raised by a season detector alone, per run",
    per_seed(clusters, function(d) {
      if ("season_signal" %in% names(d)) sum(d$season_signal & !d$merged) else 0
    }),
    n_runs,
    unit = "per run"
  ))
  if (!is.null(detections)) {
    # The ablation is of outbreak alarms; a season detector's raw signals
    # are no more false alarms unreconciled than reconciled. Each detector
    # alone, below, still includes it.
    raw <- detections
    detections <- detections[
      !detections$detector %in% episodic_validation_season_detectors(), ,
      drop = FALSE
    ]
    add(episodic_validation_rate_row(
      "alarms_per_outbreak",
      "reconciliation",
      "without reconciliation (raw detections)",
      per_seed(outbreaks, function(d) sum(d$n_alarms_unreconciled)),
      per_seed(outbreaks, nrow),
      unit = "per outbreak"
    ))
    add(episodic_validation_rate_row(
      "false_alarms",
      "reconciliation",
      "without reconciliation (raw detections), per run",
      per_seed(detections, function(d) sum(!d$true_positive)),
      n_runs,
      unit = "per run"
    ))
    add(episodic_validation_rate_row(
      "false_alarms",
      "reconciliation",
      "without reconciliation (raw detections)",
      per_seed(detections, function(d) sum(!d$true_positive)),
      stream_weeks,
      unit = "per 1,000 stream-weeks",
      scale = 1000
    ))
    add(episodic_validation_proportion_row(
      "sensitivity",
      "reconciliation",
      "without reconciliation: at least one true raw alarm",
      per_seed(outbreaks, function(d) sum(d$n_alarms_unreconciled > 0)),
      per_seed(outbreaks, nrow)
    ))
    # Each detector alone, at each level, unreconciled: what the method
    # finds before the lattice and reconciliation have done anything with
    # it. Detectors do not see each other's output, so one replay with
    # all of them on gives each one's raw detections as it would alone.
    detections <- raw
    combos <- unique(detections[, c("detector", "level"), drop = FALSE])
    combos <- combos[order(combos$detector, combos$level), , drop = FALSE]
    for (i in seq_len(nrow(combos))) {
      detector <- combos$detector[i]
      level <- combos$level[i]
      label <- paste(detector, level, sep = ": ")
      mine <- detections[
        detections$detector == detector & detections$level %in% level, ,
        drop = FALSE
      ]
      add(episodic_validation_proportion_row(
        "sensitivity",
        "detector_level_unreconciled",
        label,
        per_seed(outbreaks, function(d) {
          found <- mine$outbreak_id[mine$true_positive & mine$seed == d$seed[1]]
          sum(d$outbreak_id %in% found)
        }),
        per_seed(outbreaks, nrow)
      ))
      if (!is.null(stream_levels)) {
        exposure <- per_seed(
          stream_levels[stream_levels$level %in% level, , drop = FALSE],
          function(d) sum(d$stream_weeks)
        )
        add(episodic_validation_rate_row(
          "false_alarms",
          "detector_level_unreconciled",
          label,
          per_seed(mine, function(d) sum(!d$true_positive)),
          exposure,
          unit = "per 1,000 stream-weeks",
          scale = 1000
        ))
      }
    }
  }

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' A summary row for a single already-computed number
#'
#' For a metric that is estimated once over everything rather than per
#' seed and then summarised - the Kaplan-Meier median, whose whole point
#' is that it pools the censored observations with the uncensored ones.
#' @keywords internal
#' @noRd
episodic_validation_summary_single <- function(metric,
                                               group_type,
                                               group,
                                               estimate,
                                               numerator,
                                               denominator,
                                               n_seeds,
                                               unit) {
  data.frame(
    metric = metric,
    group_type = group_type,
    group = group,
    n_seeds = n_seeds,
    median = NA_real_,
    q25 = NA_real_,
    q75 = NA_real_,
    numerator = numerator,
    denominator = denominator,
    estimate = estimate,
    ci_low = NA_real_,
    ci_high = NA_real_,
    interval = NA_character_,
    unit = unit,
    stringsAsFactors = FALSE
  )
}

#' The detector labels present in a column, in a stable order
#'
#' `split = TRUE` breaks the "+"-joined combinations apart, so a cluster
#' two detectors both fired on counts towards each of them.
#' @keywords internal
#' @noRd
episodic_validation_detector_groups <- function(x, split = FALSE) {
  x <- x[!is.na(x) & nzchar(x)]
  if (split) {
    x <- unlist(strsplit(x, "+", fixed = TRUE))
  }
  sort(unique(x))
}

#' How many distinct outbreaks a set of clusters reaches
#'
#' An outbreak is reached when at least one cluster is a true positive
#' for it, that is, mostly its cases. Distinct per seed, because outbreak
#' identifiers restart in every seed's history.
#' @param clusters Per-cluster rows with `outbreak_id` and
#'   `true_positive`, and `seed` when they come from more than one seed.
#' @return One integer.
#' @keywords internal
#' @noRd
episodic_validation_outbreaks_reached <- function(clusters) {
  real <- clusters[clusters$true_positive, , drop = FALSE]
  if (nrow(real) == 0) {
    return(0L)
  }
  if (anyNA(real$outbreak_id)) {
    stop("a true-positive cluster carries no outbreak", call. = FALSE)
  }
  seed <- if ("seed" %in% names(real)) real$seed else rep(NA, nrow(real))
  nrow(unique(data.frame(seed = seed, outbreak_id = real$outbreak_id)))
}
