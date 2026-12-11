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

#' Measure Other Detection Methods Against the Same Known Truth
#'
#' A sensitivity of 0.8 and one false alarm per two thousand
#' stream-weeks mean very little on their own. They mean a great deal
#' next to what established methods get on the same data. This runs such
#' a method over exactly the same generated history, week by week, and
#' reports it through the same matching and the same metrics as
#' [episodic_validate_detection()], so the two sit in one table.
#'
#' @section Methods:
#'
#' \describe{
#'   \item{`"same_place"`}{Any `n_cases` cases of one pathogen at one
#'     place within `k_days`. A place is a ward inside a hospital and the
#'     institution itself everywhere else, which is what
#'     `episodic_detect_same_place()` watches. Cases at one place more
#'     than `case_free_days` apart belong to separate alarms.}
#'   \item{`"shewhart"`}{A control limit on weekly counts: the count in
#'     the week just completed against the mean plus `sd_multiplier`
#'     standard deviations of the `baseline_weeks` weeks before it.}
#'   \item{`"ears_c1"`, `"ears_c2"`, `"ears_c3"`}{The CDC's Early
#'     Aberration Reporting System on weekly counts, as
#'     `surveillance::earsC()` computes it: a baseline of the seven weeks
#'     before the week tested (C1), or the seven before a two-week guard
#'     band (C2), and C3 summing the C2 statistics of the week tested and
#'     the two before it. `alpha` is the one-sided level, by default
#'     `surveillance`'s own: 0.001 for C1 and C2, 0.025 for C3.}
#'   \item{`"cusum"`}{A cumulative sum of standardised weekly counts, as
#'     `surveillance::cusum()` computes it with its default `"standard"`
#'     transformation: the reference mean is the mean of the
#'     `baseline_weeks` weeks before the replay's first run (the first
#'     warm-up run, if there is a warm-up), the sum runs from that week
#'     with reference value `cusum_k`,
#'     and the method alarms while it is at or above `cusum_h`. A series
#'     with no case in its reference weeks has no Poisson mean to
#'     standardise against and is not tested.}
#'   \item{`"farrington"`}{The improved Farrington method (Noufaily and
#'     colleagues, 2013) as `surveillance::farringtonFlexible()` computes
#'     it, with the settings that paper recommends and the package's own
#'     example of it uses: ten seasonal periods per year, a window of
#'     `w = 3` weeks either side of the week in each of the `farrington_b`
#'     years before, the 26 most recent weeks left out of the fit,
#'     reweighting of past outbreaks above 2.58, the trend always kept,
#'     and a negative binomial threshold (`"nbPlugin"`) at level `alpha`
#'     (by default 0.05). No alarm with fewer than five cases in the last
#'     four weeks, the method's own rule. EpiSODIC's Farrington detector
#'     adds an eligibility gate and an effect-size floor to the original
#'     method; this is the method without either, as it is published and
#'     commonly run. A week with fewer than `farrington_b` years and
#'     `w` weeks of history before it, or a series the model cannot be
#'     fitted to, is not tested.}
#'   \item{`"scan"`}{The prospective space-time permutation scan
#'     statistic (Kulldorff and colleagues, 2005), the established method
#'     for a geographic lattice, as `scanstatistics::scan_permutation()`
#'     computes it. Each run scans each pathogen's last `scan_weeks` weeks
#'     for the most likely cluster ending in the week just completed, over
#'     zones of the lattice's own nesting: every place on its own, and
#'     every hospital's wards together, since the synthetic region has no
#'     coordinates. It alarms when the cluster's Monte Carlo p-value,
#'     its rank among `scan_mcsim` permuted replicates, is at most
#'     `alpha` (by default 1/52: a recurrence interval of one year per
#'     pathogen tested weekly). The Monte Carlo p-value is exact for any
#'     data; the Gumbel approximation, which resolves smaller p-values
#'     from fewer replicates, cannot be fitted when the replicates' scores
#'     are degenerate, as they are for a pathogen with few cases. At the
#'     default 999 replicates (as in SaTScan) the p-value moves in steps
#'     of 0.001, fine enough for an `alpha` of 1/52. Needs the
#'     `scanstatistics` package.}
#' }
#'
#' The weekly-count methods watch one series per pathogen at the lattice
#' level `level` names: the whole catchment (`"region"`, the default),
#' each postcode area (`"area"`), each institution (`"institution"`) or
#' each hospital ward (`"ward"`). A method run only catchment-wide would
#' lose to the lattice merely by watching one series per pathogen, so
#' each can be run at every level. Consecutive alarming weeks of one
#' series are one alarm, not one each.
#'
#' None of them reconciles, scores, suppresses or ages anything: an alarm,
#' once raised, stays on the board holding the cases it held, which is
#' what a cluster does. Each run's own alarms are also kept as raw
#' detections, so they can be read the way EpiSODIC's unreconciled
#' detections are. Their false-alarm denominator is their own - places,
#' series or pathogens watched - and not EpiSODIC's stream count, so read
#' `denominator` before comparing two rates.
#'
#' @inheritParams episodic_validate_detection
#' @param method Which method to run.
#' @param level The lattice level a weekly-count method watches:
#'   `"region"`, `"area"`, `"institution"` or `"ward"`. `NULL` (the
#'   default) is `"region"` for those; `"same_place"` and `"scan"` have a
#'   spatial unit of their own and take no level.
#' @param n_cases,k_days,case_free_days The `"same_place"` rule's
#'   parameters: how many cases, within how many days, and how long a
#'   quiet gap ends one alarm and starts the next.
#' @param baseline_weeks,sd_multiplier The `"shewhart"` rule's
#'   parameters; `baseline_weeks` is also the `"cusum"` reference period.
#' @param alpha The significance level of `"ears_*"`, `"farrington"` and
#'   `"scan"`, `NULL` for each method's default.
#' @param farrington_b Years of history the `"farrington"` method's
#'   baseline reaches back. Noufaily and colleagues used five; the default
#'   of three fits inside a four-year generated history with the warm-up
#'   before the evaluation window.
#' @param cusum_k,cusum_h The `"cusum"` reference value and decision
#'   boundary, `surveillance`'s defaults.
#' @param scan_weeks,scan_mcsim The `"scan"` window and number of Monte
#'   Carlo replicates. The smallest p-value `scan_mcsim` replicates can
#'   give is 1 / (`scan_mcsim` + 1), so it must leave room below `alpha`.
#' @return An `episodic_validation` object, in the same shape
#'   [episodic_validate_detection()] returns, with `meta$method` and
#'   `meta$level` naming the method and `meta$config_hash` absent - a
#'   method outside EpiSODIC has no configuration to hash.
#' @seealso [episodic_validate_detection()]
#' @examples
#' \donttest{
#' naive <- episodic_validate_comparator()
#' naive$summary[naive$summary$metric == "sensitivity", ]
#' }
#' @export
episodic_validate_comparator <- function(method = c(
                                           "same_place", "shewhart", "ears_c1",
                                           "ears_c2", "ears_c3", "cusum",
                                           "farrington", "scan"
                                         ),
                                         level = NULL,
                                         seeds = 1,
                                         end_date = Sys.Date(),
                                         history_years = 1,
                                         evaluation_weeks = 4,
                                         warmup_weeks = 13,
                                         min_recall = 0.5,
                                         min_precision = 0.5,
                                         outbreaks = TRUE,
                                         outbreak_offsets = NULL,
                                         generated_outbreaks = 0L,
                                         baseline = list(),
                                         geography = "northern",
                                         n_cases = 3,
                                         k_days = 7,
                                         case_free_days = 14,
                                         baseline_weeks = 52,
                                         sd_multiplier = 2,
                                         alpha = NULL,
                                         cusum_k = 1.04,
                                         cusum_h = 2.26,
                                         farrington_b = 3,
                                         scan_weeks = 52,
                                         scan_mcsim = 999,
                                         quiet = TRUE) {
  method <- match.arg(method)
  level <- episodic_validation_comparator_level(method, level)
  seeds <- episodic_validation_check_seeds(seeds)
  episodic_validation_check_threshold(min_recall, "min_recall")
  episodic_validation_check_threshold(min_precision, "min_precision")
  baseline <- episodic_synthetic_baseline_options(baseline)
  geography <- episodic_synthetic_geography_name(geography)
  episodic_validation_check_warmup(warmup_weeks)
  if (identical(method, "scan") && !requireNamespace("scanstatistics", quietly = TRUE)) {
    stop(
      "The space-time scan comparator needs the 'scanstatistics' package, ",
      "which is not installed.",
      call. = FALSE
    )
  }
  if (!is.null(alpha) && (!is.numeric(alpha) || length(alpha) != 1 ||
    is.na(alpha) || alpha <= 0 || alpha >= 1)) {
    stop("`alpha` must be NULL or a single level between 0 and 1.", call. = FALSE)
  }

  last_run <- episodic_validation_last_run_date(end_date)
  run_dates <- seq(
    last_run - 7 * (as.integer(evaluation_weeks) - 1L),
    last_run,
    by = 7
  )
  generate_from <- min(run_dates) - round(history_years * 365)
  generated_window <- episodic_validation_generated_window(run_dates)
  warmup_dates <- episodic_validation_warmup_dates(run_dates, warmup_weeks)
  if (length(warmup_dates) > 0 && min(warmup_dates) <= generate_from) {
    stop(
      "The warm-up runs start before the generated history does: lengthen ",
      "`history_years` or shorten `warmup_weeks`.",
      call. = FALSE
    )
  }
  params <- list(
    level = level,
    n_cases = n_cases,
    k_days = k_days,
    case_free_days = case_free_days,
    baseline_weeks = baseline_weeks,
    sd_multiplier = sd_multiplier,
    alpha = alpha %||% episodic_validation_comparator_alpha(method),
    cusum_k = cusum_k,
    cusum_h = cusum_h,
    farrington_b = farrington_b,
    scan_weeks = scan_weeks,
    scan_mcsim = scan_mcsim
  )
  # A method's design is the parameters it reads, and no other: a
  # default of one method changing must not change the recorded design of
  # another, or replicates measured identically would refuse to combine.
  params <- params[c("level", episodic_validation_comparator_parameters(method))]
  if (identical(method, "scan") && 1 / (scan_mcsim + 1) > params$alpha) {
    stop(
      "`scan_mcsim` = ", scan_mcsim, " replicates cannot give a p-value below ",
      format(1 / (scan_mcsim + 1)), ", so the scan could never alarm at `alpha` = ",
      format(params$alpha), ".",
      call. = FALSE
    )
  }
  region <- episodic_geography_config(episodic_config_resolve(NA))

  replicates <- episodic_validation_lapply(seeds, function(seed) {
    episodic_validation_comparator_replicate(
      method = method,
      params = params,
      seed = seed,
      generate_from = generate_from,
      generate_to = last_run,
      run_dates = run_dates,
      warmup_dates = warmup_dates,
      outbreaks = outbreaks,
      outbreak_offsets = outbreak_offsets,
      min_recall = min_recall,
      min_precision = min_precision,
      generated_outbreaks = generated_outbreaks,
      generated_window = generated_window,
      baseline = baseline,
      geography = geography,
      region = region
    )
  })

  bind <- function(name) {
    out <- do.call(rbind, lapply(replicates, function(r) r[[name]]))
    rownames(out) <- NULL
    out
  }
  outbreak_rows <- bind("outbreaks")
  cluster_rows <- bind("clusters")
  run_rows <- bind("runs")
  detection_rows <- bind("detections")
  stream_levels <- bind("stream_levels")

  structure(
    list(
      outbreaks = outbreak_rows,
      clusters = cluster_rows,
      runs = run_rows,
      detections = detection_rows,
      stream_levels = stream_levels,
      overlap = bind("overlap"),
      truth = list(
        outbreaks = bind("truth_outbreaks"),
        cases = bind("truth_cases")
      ),
      time_to_detection = episodic_validation_km_from(outbreak_rows),
      summary = episodic_validation_summarise(
        outbreak_rows,
        cluster_rows,
        run_rows,
        detections = detection_rows,
        stream_levels = stream_levels
      ),
      meta = list(
        package_version = as.character(utils::packageVersion("EpiSODIC")),
        method = method,
        level = level,
        parameters = params,
        detectors = method,
        seeds = seeds,
        n_seeds = length(seeds),
        run_dates = run_dates,
        n_runs = length(run_dates),
        warmup_weeks = as.integer(warmup_weeks),
        generated_from = generate_from,
        generated_to = last_run,
        history_years = history_years,
        min_recall = min_recall,
        min_precision = min_precision,
        outbreaks_injected = outbreaks,
        outbreak_offsets = outbreak_offsets,
        generated_outbreaks = generated_outbreaks,
        generated_window = generated_window,
        baseline = baseline,
        geography = geography,
        outbreaks_per_history = episodic_validation_outbreaks_per_history(
          outbreaks,
          generated_outbreaks
        ),
        n_stream_weeks = sum(run_rows$stream_weeks),
        generated_at = Sys.time()
      )
    ),
    class = "episodic_validation"
  )
}

#' The parameters each comparator method reads
#' @keywords internal
#' @noRd
episodic_validation_comparator_parameters <- function(method) {
  switch(method,
    same_place = c("n_cases", "k_days", "case_free_days"),
    shewhart = c("baseline_weeks", "sd_multiplier"),
    ears_c1 = "alpha",
    ears_c2 = "alpha",
    ears_c3 = "alpha",
    cusum = c("baseline_weeks", "cusum_k", "cusum_h"),
    farrington = c("farrington_b", "alpha"),
    scan = c("scan_weeks", "scan_mcsim", "alpha"),
    stop("Unknown comparator method: ", method, call. = FALSE)
  )
}

#' The weekly-count comparator methods
#' @keywords internal
#' @noRd
episodic_validation_series_methods <- function() {
  c("shewhart", "ears_c1", "ears_c2", "ears_c3", "cusum", "farrington")
}

#' The level a comparator watches, checked
#' @return `"region"`, `"area"`, `"institution"` or `"ward"` for a
#'   weekly-count method; `"place"` for `"same_place"` and `"scan"`,
#'   whose unit is the place.
#' @keywords internal
#' @noRd
episodic_validation_comparator_level <- function(method, level) {
  if (!method %in% episodic_validation_series_methods()) {
    if (!is.null(level)) {
      stop(
        "`level` applies to the weekly-count methods (",
        paste(episodic_validation_series_methods(), collapse = ", "),
        "). '", method, "' watches places of its own.",
        call. = FALSE
      )
    }
    return("place")
  }
  if (is.null(level)) {
    return("region")
  }
  known <- c("region", "area", "institution", "ward")
  if (!is.character(level) || length(level) != 1 || !level %in% known) {
    stop("`level` must be one of ", paste(known, collapse = ", "), ".", call. = FALSE)
  }
  level
}

#' Each method's own default significance level
#' @return A number, or `NA` for a method that tests none.
#' @keywords internal
#' @noRd
episodic_validation_comparator_alpha <- function(method) {
  switch(method,
    ears_c1 = 0.001,
    ears_c2 = 0.001,
    ears_c3 = 0.025,
    farrington = 0.05,
    scan = 1 / 52,
    NA_real_
  )
}

#' One comparator replicate, replayed the same way a real one is
#'
#' No database and no detection run: the method is arithmetic over the
#' extract, so each week's extract is filtered out of the same generated
#' case set and handed straight to it. The weekly-count methods are
#' computed for every week at once, since a week's alarm depends only on
#' complete weeks up to it, and each run reads its own week off that.
#' @keywords internal
#' @noRd
episodic_validation_comparator_replicate <- function(method,
                                                     params,
                                                     seed,
                                                     generate_from,
                                                     generate_to,
                                                     run_dates,
                                                     warmup_dates = as.Date(character(0)),
                                                     outbreaks,
                                                     outbreak_offsets,
                                                     min_recall,
                                                     min_precision,
                                                     generated_outbreaks = 0L,
                                                     generated_window = NULL,
                                                     baseline = list(),
                                                     geography = "northern",
                                                     region = episodic_geography_config(
                                                       episodic_config_resolve(NA)
                                                     )) {
  cases <- episodic_synthetic_cases(
    start_date = generate_from,
    end_date = generate_to,
    seed = seed,
    outbreaks = outbreaks,
    outbreak_offsets = outbreak_offsets,
    generated_outbreaks = generated_outbreaks,
    generated_window = generated_window,
    baseline = baseline,
    geography = geography
  )
  truth <- episodic_synthetic_ground_truth(cases)
  truth_cases <- merge(
    truth$cases,
    cases[, c("source_key", "sample_date")],
    by = "source_key"
  )
  cases$sample_date <- as.Date(cases$sample_date)
  cases$place_key <- episodic_validation_place_key(cases)

  series <- if (method %in% episodic_validation_series_methods()) {
    episodic_validation_series_engine(cases, method, params, c(warmup_dates, run_dates), region)
  } else {
    NULL
  }
  if (identical(method, "scan")) {
    # The scan's Monte Carlo replicates draw from R's random stream, so
    # it is seeded from the replicate's seed and handed back afterwards.
    previous_seed <- episodic_seed_snapshot()
    on.exit(episodic_seed_restore(previous_seed), add = TRUE)
    set.seed(seed + 15485863L)
  }

  membership <- list()
  run_rows <- list()
  raw <- list()
  raw_membership <- list()
  levels <- list()
  registry <- character(0)
  raised <- list()
  next_detection <- 0L
  level_label <- episodic_validation_comparator_level_label(params$level)

  for (run_date in as.list(c(warmup_dates, run_dates))) {
    extract <- cases[cases$sample_date <= run_date, , drop = FALSE]
    alarms <- switch(method,
      same_place = episodic_validation_rule_same_place(extract, run_date, params),
      scan = episodic_validation_rule_scan(extract, run_date, params),
      series$alarms_at(run_date)
    )
    # Alarm keys are text, and everything downstream expects the integer
    # cluster ids a database hands out. The registry is that: first come,
    # first numbered, and stable across runs so an alarm keeps its
    # identity as it grows.
    keys <- unique(alarms$alarm_key)
    registry <- c(registry, setdiff(keys, registry))

    # An alarm, once raised, stays on the board with the cases it holds,
    # and is still there at the end of the replay. That is what a cluster
    # does, and a comparator judged on a different rule is not a
    # comparator: a rule that only speaks while the week it tests exceeds
    # its limit would otherwise vanish from the final state as soon as
    # the rise passed, and be scored as having missed an outbreak it had
    # held whole.
    for (key in keys) {
      raised[[key]] <- union(
        raised[[key]],
        alarms$source_key[alarms$alarm_key == key]
      )
    }
    standing <- if (length(raised) == 0) {
      data.frame(
        cluster_id = integer(0),
        source_key = character(0),
        stringsAsFactors = FALSE
      )
    } else {
      data.frame(
        cluster_id = rep(
          match(names(raised), registry),
          lengths(raised)
        ),
        source_key = unlist(raised, use.names = FALSE),
        stringsAsFactors = FALSE
      )
    }
    membership[[length(membership) + 1]] <- episodic_validation_stamp(
      run_date,
      standing
    )

    # This run's own alarms, as raw detections: what the method said on
    # the day, before anything carries it to the next run.
    ids <- next_detection + seq_along(keys)
    next_detection <- next_detection + length(keys)
    first_case <- match(keys, alarms$alarm_key)
    raw[[length(raw) + 1]] <- data.frame(
      detection_id = ids,
      run_date = rep(as.Date(run_date), length(keys)),
      detector = rep(method, length(keys)),
      level = rep(level_label, length(keys)),
      pathogen = cases$pathogen[match(alarms$source_key[first_case], cases$source_key)],
      n_cases = as.integer(vapply(keys, function(k) sum(alarms$alarm_key == k), integer(1))),
      # A comparator's rule states no expectation and files its alarms in
      # no cluster: each alarm is its own.
      expected = rep(NA_real_, length(keys)),
      params = rep(NA_character_, length(keys)),
      filed_in = rep(NA_integer_, length(keys)),
      stringsAsFactors = FALSE
    )
    raw_membership[[length(raw_membership) + 1]] <- episodic_validation_stamp(
      run_date,
      data.frame(
        cluster_id = ids[match(alarms$alarm_key, keys)],
        source_key = alarms$source_key,
        stringsAsFactors = FALSE
      )
    )

    n_groups <- episodic_validation_comparator_groups(extract, method, params$level, region)
    levels[[length(levels) + 1]] <- data.frame(
      run_date = as.Date(run_date),
      level = level_label,
      n_streams = n_groups,
      stream_weeks = n_groups,
      stringsAsFactors = FALSE
    )
    run_rows[[length(run_rows) + 1]] <- data.frame(
      run_date = run_date,
      run_id = NA_integer_,
      n_streams = n_groups,
      stream_weeks = n_groups,
      weeks = 1,
      n_detections = length(keys),
      n_farrington_tests = NA_integer_,
      n_farrington_detections = NA_integer_,
      farrington_expected_false_alarms = NA_real_,
      stringsAsFactors = FALSE
    )
  }

  membership <- episodic_validation_rbind(
    membership,
    c("run_date", "cluster_id", "source_key")
  )
  # When each alarm was first raised is read off every run, the warm-up
  # included; everything else measures the evaluation window only, as in
  # `episodic_validation_replicate()`.
  opened <- vapply(
    seq_along(registry),
    function(id) {
      seen <- membership$run_date[membership$cluster_id == id]
      if (length(seen) == 0) NA_real_ else as.numeric(min(seen))
    },
    numeric(1)
  )
  scored <- function(x) x[as.Date(x$run_date) %in% run_dates, , drop = FALSE]
  membership <- scored(membership)
  runs <- scored(do.call(rbind, run_rows))
  stream_levels <- scored(do.call(rbind, levels))
  overlap <- episodic_validation_mark_visible(
    episodic_validation_overlap(membership, truth_cases)
  )

  detections <- scored(episodic_validation_rbind(
    raw,
    names(episodic_validation_detections_empty())[1:6]
  ))
  raw_membership <- scored(episodic_validation_rbind(
    raw_membership,
    c("run_date", "cluster_id", "source_key")
  ))
  detections <- if (nrow(detections) == 0) {
    episodic_validation_detections_empty()
  } else {
    episodic_validation_detection_rows(
      detections,
      episodic_validation_overlap(raw_membership, truth_cases),
      min_precision = min_precision
    )
  }

  final <- membership[membership$run_date == max(run_dates), , drop = FALSE]
  table_rows <- data.frame(
    cluster_id = seq_along(registry),
    level = rep(level_label, length(registry)),
    pathogen = rep(NA_character_, length(registry)),
    n_cases = vapply(
      seq_along(registry),
      function(id) sum(final$cluster_id == id),
      integer(1)
    ),
    # A method outside EpiSODIC ranks nothing, so there is no score to
    # judge its triage by. NA, not zero: it did not score these badly, it
    # did not score them at all.
    priority_score = rep(NA_real_, length(registry)),
    detector_agreement = rep(NA_integer_, length(registry)),
    suppressed = rep(FALSE, length(registry)),
    merged = rep(FALSE, length(registry)),
    opened_run = as.Date(opened, origin = "1970-01-01"),
    first_detector = rep(method, length(registry)),
    detectors = rep(method, length(registry)),
    stringsAsFactors = FALSE
  )
  clusters <- episodic_validation_cluster_rows(
    overlap[overlap$run_date == max(run_dates), , drop = FALSE],
    table_rows,
    min_precision = min_precision,
    evaluation_start = min(run_dates)
  )
  outbreak_rows <- episodic_validation_outbreak_rows(
    overlap,
    truth$outbreaks,
    truth_cases,
    run_dates,
    min_recall = min_recall,
    min_precision = min_precision,
    clusters = clusters
  )
  outbreak_rows <- episodic_validation_outbreak_raw_alarms(outbreak_rows, detections)

  new_at <- function(d) {
    !is.na(clusters$opened_run) & clusters$opened_run == d & clusters$counted
  }
  runs$n_clusters_new <- vapply(
    runs$run_date,
    function(d) sum(new_at(d)),
    integer(1)
  )
  runs$n_clusters_new_visible <- runs$n_clusters_new

  # rep() rather than plain assignment: a replicate that raised no
  # clusters at all - which is what a negative control usually is - has
  # zero-row frames here, and `frame$seed <- seed` refuses those.
  outbreak_rows$seed <- rep(seed, nrow(outbreak_rows))
  clusters$seed <- rep(seed, nrow(clusters))
  runs$seed <- rep(seed, nrow(runs))
  overlap$seed <- rep(seed, nrow(overlap))
  detections$seed <- rep(seed, nrow(detections))
  stream_levels$seed <- rep(seed, nrow(stream_levels))
  truth$outbreaks$seed <- rep(seed, nrow(truth$outbreaks))
  truth_cases$seed <- rep(seed, nrow(truth_cases))
  list(
    outbreaks = outbreak_rows,
    clusters = clusters,
    runs = runs,
    detections = detections,
    stream_levels = stream_levels,
    overlap = overlap,
    truth_outbreaks = truth$outbreaks,
    truth_cases = truth_cases
  )
}

#' The lattice level name a comparator's alarms are reported under
#' @keywords internal
#' @noRd
episodic_validation_comparator_level_label <- function(level) {
  switch(level,
    region = "pathogen_region",
    area = "pathogen_area",
    institution = "pathogen_institution",
    ward = "pathogen_ward",
    place = "place"
  )
}

#' The place a case counts as being at
#'
#' A ward inside a hospital, the institution itself everywhere else -
#' long-term care, general practice and out-of-hours services have no
#' wards, and the institution is the transmission unit there anyway.
#' @keywords internal
#' @noRd
episodic_validation_place_key <- function(cases) {
  ward <- ifelse(
    cases$institution_type == "hospital" & !is.na(cases$ward),
    cases$ward,
    ""
  )
  paste(cases$institution_key, ward, sep = "\r")
}

#' How many places, series or pathogens a method was watching at a run
#'
#' The false-alarm denominator of a comparator: places for
#' `"same_place"`, the weekly series of its level for a weekly-count
#' method, and pathogens for `"scan"`, which tests each pathogen once a
#' run over all its places together.
#' @keywords internal
#' @noRd
episodic_validation_comparator_groups <- function(extract, method, level, region) {
  if (nrow(extract) == 0) {
    return(0L)
  }
  if (identical(method, "same_place")) {
    return(length(unique(paste(extract$pathogen, extract$place_key, sep = "\r"))))
  }
  if (identical(method, "scan")) {
    return(length(unique(extract$pathogen)))
  }
  keys <- episodic_validation_series_key(extract, level, region)
  length(unique(keys[!is.na(keys)]))
}

#' "Any N cases of one pathogen at one place within K days"
#'
#' @param extract The cases sampled on or before `run_date`.
#' @param run_date The date the run treats as today.
#' @param params `n_cases`, `k_days`, `case_free_days`.
#' @return One row per (alarm, case): `alarm_key`, `source_key`.
#' @keywords internal
#' @noRd
episodic_validation_rule_same_place <- function(extract, run_date, params) {
  empty <- data.frame(
    alarm_key = character(0),
    source_key = character(0),
    stringsAsFactors = FALSE
  )
  if (nrow(extract) == 0) {
    return(empty)
  }
  groups <- split(
    seq_len(nrow(extract)),
    paste(extract$pathogen, extract$place_key, sep = "\r")
  )
  rows <- lapply(names(groups), function(key) {
    idx <- groups[[key]]
    idx <- idx[order(extract$sample_date[idx])]
    days <- extract$sample_date[idx]
    # A quiet gap ends one alarm and starts the next, the same way
    # reconciliation's case-free rule does. Without it every case a place
    # has ever had is one endless alarm.
    episode <- cumsum(c(TRUE, diff(days) > params$case_free_days))
    parts <- lapply(unique(episode), function(e) {
      members <- idx[episode == e]
      dates <- extract$sample_date[members]
      fires <- any(vapply(
        seq_along(dates),
        function(i) sum(dates >= dates[i] & dates <= dates[i] + params$k_days),
        integer(1)
      ) >= params$n_cases)
      if (!fires) {
        return(NULL)
      }
      data.frame(
        alarm_key = paste(key, min(dates), sep = "\r"),
        source_key = extract$source_key[members],
        stringsAsFactors = FALSE
      )
    })
    parts <- parts[!vapply(parts, is.null, logical(1))]
    if (length(parts) == 0) NULL else do.call(rbind, parts)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) empty else do.call(rbind, rows)
}


#' The weekly series a case belongs to, at a lattice level
#'
#' @param cases Cases with `pathogen`, `institution_key`,
#'   `institution_type`, `ward` and `pc`.
#' @param level `"region"`, `"area"`, `"institution"` or `"ward"`.
#' @param region The resolved geography, for the postcode area rule.
#' @return One key per case, `NA` for a case the level has no series for:
#'   no postcode at area level, no hospital ward at ward level. Such a
#'   case is not in any series of that level, as it is in no stream of
#'   that level in EpiSODIC.
#' @keywords internal
#' @noRd
episodic_validation_series_key <- function(cases, level, region) {
  sep <- "\r"
  switch(level,
    region = cases$pathogen,
    area = ifelse(
      is.na(cases$pc),
      NA_character_,
      paste(
        cases$pathogen,
        paste0(region$area_code_prefix, substr(cases$pc, 1, region$area_pc_characters)),
        sep = sep
      )
    ),
    institution = paste(cases$pathogen, cases$institution_key, sep = sep),
    ward = ifelse(
      cases$institution_type == "hospital" & !is.na(cases$ward),
      paste(cases$pathogen, cases$institution_key, cases$ward, sep = sep),
      NA_character_
    ),
    stop("Unknown comparator level: ", level, call. = FALSE)
  )
}

#' A weekly-count method over every series of one level, for a replay
#'
#' A week's alarm depends only on complete weeks up to and including it,
#' and a replay's extract holds every case sampled by its run date, so
#' every week's alarm is computed once from the full history and each run
#' reads its own week off the result. That is what each run would have
#' computed from its own extract, without recomputing it twenty-six
#' times over thousands of ward series.
#'
#' @param cases The replicate's cases, with `sample_date` a `Date`.
#' @param method A weekly-count method.
#' @param params The comparator's parameters.
#' @param run_dates The replay's run dates.
#' @param region The resolved geography.
#' @return A list with `alarms_at(run_date)`, returning one row per
#'   (alarm, case): `alarm_key`, `source_key`. An alarm is one series'
#'   unbroken run of alarming weeks up to the week tested, and is keyed on
#'   the series and the week that run began, so it keeps its identity as
#'   it continues.
#' @keywords internal
#' @noRd
episodic_validation_series_engine <- function(cases, method, params, run_dates, region) {
  empty <- data.frame(alarm_key = character(0), source_key = character(0), stringsAsFactors = FALSE)
  key <- episodic_validation_series_key(cases, params$level, region)
  tested <- as.Date(vapply(
    run_dates,
    function(d) as.numeric(episodic_last_complete_week_start(d)),
    numeric(1)
  ), origin = "1970-01-01")
  keep <- !is.na(key)
  if (!any(keep)) {
    return(list(alarms_at = function(run_date) empty))
  }
  week <- episodic_week_start(cases$sample_date)
  origin <- min(week[keep])
  n_weeks <- as.integer((max(tested) - origin) / 7) + 1L
  column <- as.integer((week - origin) / 7) + 1L
  keep <- keep & column >= 1L & column <= n_weeks
  series <- sort(unique(key[keep]))
  index <- match(key, series)
  n_series <- length(series)
  counts <- matrix(
    tabulate(index[keep] + n_series * (column[keep] - 1L), n_series * n_weeks),
    nrow = n_series,
    ncol = n_weeks
  )
  first_column <- as.integer((min(tested) - origin) / 7) + 1L
  alarm <- episodic_validation_series_alarms(counts, method, params, first_column)
  members <- split(which(keep), index[keep])

  alarms_at <- function(run_date) {
    t <- as.integer((episodic_last_complete_week_start(run_date) - origin) / 7) + 1L
    if (t < 1L || t > n_weeks) {
      return(empty)
    }
    on <- which(alarm[, t])
    if (length(on) == 0) {
      return(empty)
    }
    rows <- lapply(on, function(s) {
      start <- t
      while (start > 1L && alarm[s, start - 1L]) {
        start <- start - 1L
      }
      mine <- members[[as.character(s)]]
      mine <- mine[column[mine] >= start & column[mine] <= t]
      if (length(mine) == 0) {
        return(NULL)
      }
      data.frame(
        alarm_key = paste(series[s], format(origin + 7L * (start - 1L)), sep = "\r"),
        source_key = cases$source_key[mine],
        stringsAsFactors = FALSE
      )
    })
    rows <- rows[!vapply(rows, is.null, logical(1))]
    if (length(rows) == 0) empty else do.call(rbind, rows)
  }
  list(alarms_at = alarms_at)
}

#' Which weeks of which series a weekly-count method alarms on
#'
#' Pure arithmetic over a count matrix, testable against `surveillance`.
#' Weeks without the baseline a method needs are not tested and do not
#' alarm; nor does a week whose statistic is undefined, which for EARS
#' with no variation in its baseline is what `surveillance::earsC()`
#' reports as a missing alarm.
#'
#' @param counts A series x week matrix of counts, oldest week first.
#' @param method `"shewhart"`, `"ears_c1"`, `"ears_c2"`, `"ears_c3"`,
#'   `"cusum"` or `"farrington"`.
#' @param params `baseline_weeks`, `sd_multiplier`, `alpha`, `cusum_k`,
#'   `cusum_h`, `farrington_b`.
#' @param first_column The week of the replay's first run, warm-up
#'   included, which is where a CUSUM starts summing and what its
#'   reference period precedes.
#' @return A logical matrix the shape of `counts`.
#' @keywords internal
#' @noRd
episodic_validation_series_alarms <- function(counts, method, params, first_column) {
  n_series <- nrow(counts)
  n_weeks <- ncol(counts)
  alarm <- matrix(FALSE, n_series, n_weeks)
  if (n_series == 0 || n_weeks == 0) {
    return(alarm)
  }
  # Cumulative sums along each row, with a leading zero column, so the sum
  # of weeks a to b is one subtraction. A loop over weeks rather than
  # apply(), which returns a matrix of the other orientation, or a
  # vector, when there is one series or one week.
  running <- function(m) {
    out <- matrix(0, nrow(m), ncol(m) + 1L)
    for (j in seq_len(ncol(m))) {
      out[, j + 1L] <- out[, j] + m[, j]
    }
    out
  }
  sums <- running(counts)
  squares <- running(counts^2)
  # Mean and standard deviation of the weeks `from_lag` to `to_lag`
  # before week `w`, for every series at once; NULL when the series does
  # not reach back that far.
  window <- function(w, from_lag, to_lag) {
    a <- w - to_lag
    b <- w - from_lag
    if (a < 1L) {
      return(NULL)
    }
    n <- to_lag - from_lag + 1
    s1 <- sums[, b + 1L] - sums[, a]
    s2 <- squares[, b + 1L] - squares[, a]
    list(mean = s1 / n, sd = sqrt(pmax((s2 - s1^2 / n) / (n - 1), 0)))
  }
  decide <- function(x) !is.na(x) & x

  if (identical(method, "shewhart")) {
    for (w in seq_len(n_weeks)) {
      ref <- window(w, 1L, params$baseline_weeks)
      if (is.null(ref)) next
      alarm[, w] <- decide(counts[, w] > ref$mean + params$sd_multiplier * ref$sd)
    }
    return(alarm)
  }
  if (method %in% c("ears_c1", "ears_c2")) {
    z <- stats::qnorm(1 - params$alpha)
    lags <- if (identical(method, "ears_c1")) c(1L, 7L) else c(3L, 9L)
    for (w in seq_len(n_weeks)) {
      ref <- window(w, lags[1], lags[2])
      if (is.null(ref)) next
      alarm[, w] <- decide(counts[, w] > ref$mean + z * ref$sd)
    }
    return(alarm)
  }
  if (identical(method, "ears_c3")) {
    z <- stats::qnorm(1 - params$alpha)
    c2 <- function(w) {
      ref <- window(w, 3L, 9L)
      (counts[, w] - ref$mean) / ref$sd
    }
    for (w in seq_len(n_weeks)) {
      ref <- window(w - 2L, 3L, 9L)
      if (w - 2L < 1L || is.null(ref)) next
      own <- window(w, 3L, 9L)
      part <- pmax(0, c2(w - 2L) - 1) + pmax(0, c2(w - 1L) - 1)
      upper <- pmax(0, counts[, w] + own$sd * (z - part))
      alarm[, w] <- decide(counts[, w] > upper)
    }
    return(alarm)
  }
  if (identical(method, "farrington")) {
    return(episodic_validation_farrington_alarms(counts, params, first_column, alarm))
  }
  if (identical(method, "cusum")) {
    start <- first_column
    reference <- window(start, 1L, params$baseline_weeks)
    if (is.null(reference) || start > n_weeks) {
      return(alarm)
    }
    m <- reference$mean
    tested <- m > 0
    statistic <- numeric(n_series)
    for (w in seq(start, n_weeks)) {
      standardised <- ifelse(tested, (counts[, w] - m) / sqrt(ifelse(tested, m, 1)), 0)
      statistic <- pmax(0, statistic + standardised - params$cusum_k)
      alarm[, w] <- tested & statistic >= params$cusum_h
    }
    return(alarm)
  }
  stop("Unknown weekly-count method: ", method, call. = FALSE)
}

#' The prospective space-time permutation scan, one run
#'
#' For each pathogen, the counts of the last `scan_weeks` weeks at every
#' place that had a case in them, scanned for the most likely cluster
#' ending in the week just completed.
#' @param extract The cases sampled on or before `run_date`, with
#'   `place_key`.
#' @param run_date The date the run treats as today.
#' @param params `scan_weeks`, `scan_mcsim`, `alpha`.
#' @return One row per (alarm, case): `alarm_key`, `source_key`.
#' @keywords internal
#' @noRd
episodic_validation_rule_scan <- function(extract, run_date, params) {
  empty <- data.frame(alarm_key = character(0), source_key = character(0), stringsAsFactors = FALSE)
  if (nrow(extract) == 0) {
    return(empty)
  }
  tested <- episodic_last_complete_week_start(run_date)
  first <- tested - 7L * (params$scan_weeks - 1L)
  week <- episodic_week_start(extract$sample_date)
  inside <- week >= first & week <= tested
  rows <- lapply(sort(unique(extract$pathogen[inside])), function(pathogen) {
    mine <- which(inside & extract$pathogen == pathogen)
    locations <- sort(unique(extract$place_key[mine]))
    if (length(locations) < 2) {
      return(NULL)
    }
    row <- as.integer((week[mine] - first) / 7) + 1L
    column <- match(extract$place_key[mine], locations)
    counts <- matrix(
      tabulate(row + params$scan_weeks * (column - 1L), params$scan_weeks * length(locations)),
      nrow = params$scan_weeks
    )
    institution <- sub("\r.*$", "", locations)
    has_ward <- nzchar(sub("^[^\r]*\r", "", locations))
    groups <- split(seq_along(locations)[has_ward], institution[has_ward])
    groups <- groups[lengths(groups) >= 2]
    zones <- c(as.list(seq_along(locations)), unname(groups))
    result <- scanstatistics::scan_permutation(
      counts,
      zones,
      n_mcsim = params$scan_mcsim,
      gumbel = FALSE
    )
    p <- result$MC_pvalue
    if (length(p) != 1 || is.na(p)) {
      stop(
        "The space-time scan returned no Monte Carlo p-value for ", pathogen,
        " on ", format(run_date), ", so whether it alarmed cannot be said.",
        call. = FALSE
      )
    }
    if (p > params$alpha) {
      return(NULL)
    }
    # The last row is the week just tested, and a cluster's duration
    # counts back from it.
    zone <- locations[result$MLC$locations]
    start <- tested - 7L * (result$MLC$duration - 1L)
    members <- mine[extract$place_key[mine] %in% zone & week[mine] >= start]
    if (length(members) == 0) {
      return(NULL)
    }
    data.frame(
      alarm_key = paste(pathogen, paste(zone, collapse = "|"), format(start), sep = "\r"),
      source_key = extract$source_key[members],
      stringsAsFactors = FALSE
    )
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) empty else do.call(rbind, rows)
}

#' Which weeks of which series the improved Farrington method alarms on
#'
#' One `surveillance::farringtonFlexible()` fit per series over every week
#' from the first one tested, each week judged on the weeks before it
#' only, so the result is what a weekly prospective run would have said.
#' A series with no case at all, or one the model cannot be fitted to,
#' is not tested and raises nothing.
#'
#' @inheritParams episodic_validation_series_alarms
#' @param alarm The all-`FALSE` matrix to fill.
#' @return `alarm`, filled.
#' @keywords internal
#' @noRd
episodic_validation_farrington_alarms <- function(counts, params, first_column, alarm) {
  n_weeks <- ncol(counts)
  w <- 3L
  start <- max(first_column, 52L * as.integer(params$farrington_b) + w + 1L)
  if (start > n_weeks) {
    return(alarm)
  }
  control <- list(
    range = seq(start, n_weeks),
    b = as.integer(params$farrington_b),
    w = w,
    noPeriods = 10L,
    reweight = TRUE,
    weightsThreshold = 2.58,
    pastWeeksNotIncluded = 26L,
    trend = TRUE,
    pThresholdTrend = 1,
    limit54 = c(5L, 4L),
    powertrans = "2/3",
    thresholdMethod = "nbPlugin",
    alpha = params$alpha,
    glmWarnings = FALSE
  )
  for (s in seq_len(nrow(counts))) {
    if (sum(counts[s, ]) == 0) {
      next
    }
    fit <- tryCatch(
      suppressWarnings(surveillance::farringtonFlexible(
        surveillance::sts(observed = matrix(counts[s, ], ncol = 1), frequency = 52),
        control = control
      )),
      error = function(e) NULL
    )
    if (is.null(fit)) {
      next
    }
    flagged <- as.logical(surveillance::alarms(fit)[, 1])
    alarm[s, control$range] <- !is.na(flagged) & flagged
  }
  alarm
}
