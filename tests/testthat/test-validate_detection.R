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

# The harness end to end, kept deliberately tiny: a fixed end date, two
# thirds of a year of history and two weekly runs. Enough to prove the
# replay, the capture and the matching hold together; far too little to
# say anything about detection performance, which is what
# data-raw/validation/ is for.

tiny <- function(..., warmup_weeks = 0) {
  episodic_validate_detection(
    end_date = as.Date("2026-06-28"),
    history_years = 0.6,
    evaluation_weeks = 2,
    warmup_weeks = warmup_weeks,
    ...
  )
}

test_that("the replay returns the documented structure", {
  skip_on_cran()
  result <- tiny()

  expect_s3_class(result, "episodic_validation")
  expect_named(
    result,
    c(
      "outbreaks",
      "clusters",
      "runs",
      "detections",
      "stream_levels",
      "overlap",
      "truth",
      "time_to_detection",
      "summary",
      "meta"
    )
  )
  expect_equal(nrow(result$outbreaks), 6)
  expect_equal(nrow(result$truth$outbreaks), 6)
  expect_equal(nrow(result$runs), 2)
  expect_equal(
    result$runs$run_date,
    as.Date(c("2026-06-21", "2026-06-28"))
  )
  expect_true(all(c("detected", "delay_from_first", "censor_days") %in%
    names(result$outbreaks)))
  expect_true(all(c("true_positive", "precision", "priority_score") %in%
    names(result$clusters)))
})

test_that("the replay records what produced it", {
  skip_on_cran()
  result <- tiny()

  expect_equal(
    result$meta$package_version,
    as.character(utils::packageVersion("EpiSODIC"))
  )
  expect_match(result$meta$config_hash, "^[0-9a-f]{40}$")
  expect_equal(result$meta$min_recall, 0.5)
  expect_equal(result$meta$n_runs, 2)
  # Every rate in the summary is per stream-week, so the denominator has
  # to be reported with it and not left to be inferred.
  expect_equal(result$meta$n_stream_weeks, sum(result$runs$n_streams))
  expect_gt(result$meta$n_stream_weeks, 0)
})

test_that("the last run is the end of a complete week", {
  # A run stepped to an arbitrary weekday hands the statistical
  # detectors a partial week to test against full-week baselines.
  for (day in as.list(seq(as.Date("2026-06-22"), as.Date("2026-06-28"), 1))) {
    last <- episodic_validation_last_run_date(day)
    expect_equal(format(last, "%u"), "7", info = format(day))
    expect_lte(last, day)
  }
})

test_that("a run reaches only the cases sampled by its own date", {
  skip_on_cran()
  result <- tiny()

  # Nothing a run's cluster holds may be dated after the run itself:
  # that is the whole basis on which detection delay is measured.
  expect_true(all(result$overlap$n_outbreak_asof <= result$overlap$n_outbreak_full))
  first_run <- min(result$runs$run_date)
  early <- result$overlap[result$overlap$run_date == first_run, ]
  expect_true(all(early$n_overlap <= early$n_outbreak_asof))
})

test_that("what the replay found is matched to what was injected", {
  skip_on_cran()
  result <- tiny()

  matched <- result$outbreaks[result$outbreaks$detected, ]
  expect_gt(nrow(matched), 0)
  expect_true(all(matched$recall_full >= result$meta$min_recall))
  expect_true(all(!is.na(matched$cluster_id)))
  # Each outbreak counted once on the board: its numerator is the
  # outbreaks reached, never more than the real clusters, and its false
  # alarms are the same ones the cluster count holds.
  row <- function(group) result$summary[result$summary$metric == "ppv" & result$summary$group == group, ]
  for (board in c("", ", after lattice suppression")) {
    clusters <- row(if (board == "") "all clusters raised" else "clusters left after lattice suppression")
    once <- row(paste0("each outbreak counted once", board))
    expect_equal(nrow(once), 1)
    expect_lte(once$numerator, clusters$numerator)
    expect_equal(once$denominator - once$numerator, clusters$denominator - clusters$numerator)
  }
  counted <- result$clusters[result$clusters$counted, ]
  expect_equal(
    row("each outbreak counted once")$numerator,
    length(unique(counted$outbreak_id[counted$true_positive]))
  )
})

test_that("a negative control has no outbreaks and still has an alarm rate", {
  skip_on_cran()
  result <- tiny(n_outbreaks = 0)

  expect_equal(nrow(result$outbreaks), 0)
  sensitivity <- result$summary[result$summary$metric == "sensitivity", ]
  # No outbreaks to find is not a sensitivity of zero.
  expect_true(is.na(sensitivity$estimate[1]))
  alarms <- result$summary[
    result$summary$metric == "alarms" & result$summary$group_type == "overall",
  ]
  expect_gt(alarms$denominator[1], 0)
  expect_false(is.na(alarms$estimate[1]))
})

test_that("a dropped detector raises nothing in the replay", {
  skip_on_cran()
  result <- tiny(detectors = "same_place")

  expect_equal(result$meta$detectors, "same_place")
  raised <- unique(unlist(strsplit(
    stats::na.omit(result$clusters$detectors),
    "+",
    fixed = TRUE
  )))
  expect_equal(raised, "same_place")
})

test_that("every method is measured on the same history, which gives nothing away", {
  history <- function(...) {
    episodic_validation_history(
      seed = 1, start_date = as.Date("2025-09-01"), end_date = as.Date("2026-06-28"),
      onset_window = as.Date(c("2026-01-04", "2026-05-31")), ...
    )
  }
  cases <- history(n_outbreaks = 6)
  expect_silent(episodic_check_cases(cases, stop_on_problem = TRUE))
  expect_equal(nrow(episodic_synthetic_ground_truth(cases)$outbreaks), 6)

  skip_on_cran()
  comparator <- episodic_validate_comparator(
    "same_place",
    end_date = as.Date("2026-06-28"), history_years = 0.6, evaluation_weeks = 2, warmup_weeks = 0
  )
  expect_identical(comparator$truth, tiny()$truth)
})

test_that("the harness leaves nothing behind", {
  skip_on_cran()
  before <- list.files(tempdir())
  tiny()
  after <- list.files(tempdir())
  left <- setdiff(after, before)
  expect_equal(
    grep("^episodic-validation", left, value = TRUE),
    character(0)
  )
})

test_that("arguments that cannot mean anything are refused", {
  expect_error(episodic_validate_detection(seeds = character(0)), "RNG seeds")
  expect_error(episodic_validate_detection(seeds = c(1, 1)), "repeats")
  expect_error(episodic_validate_detection(min_recall = 0), "min_recall")
  expect_error(episodic_validate_detection(min_precision = 1.5), "min_precision")
  expect_error(episodic_validate_detection(evaluation_weeks = 0), "evaluation_weeks")
  expect_error(episodic_validate_detection(history_years = -1), "history_years")
  expect_error(episodic_validate_detection(warmup_weeks = -1), "warmup_weeks")
  expect_error(episodic_validate_detection(warmup_weeks = 1.5), "warmup_weeks")
  expect_error(
    episodic_validate_detection(history_years = 0.2, warmup_weeks = 13),
    "warm-up runs start before the generated history"
  )
  expect_error(
    episodic_validate_detection(detectors = "clairvoyance"),
    "no such detector"
  )
  expect_error(
    episodic_validate_detection(config = list(mem = list(enabled = FALSE))),
    "`detectors`"
  )
})

test_that("the instance configuration written is one a run would accept", {
  path <- episodic_validation_config_file(
    detectors = c("same_place", "rare_trigger"),
    config = list(farrington = list(alpha = 0.01))
  )
  on.exit(unlink(dirname(path), recursive = TRUE))

  resolved <- episodic_config_resolve(path)
  expect_true(episodic_detector_enabled(resolved, "same_place"))
  expect_false(episodic_detector_enabled(resolved, "farrington"))
  expect_equal(resolved$farrington$alpha, 0.01)
  # It goes through the same validation an operator's file does, so a
  # misspelled key stops the study rather than quietly not applying.
  expect_error(
    episodic_config_resolve(
      episodic_validation_config_file(
        detectors = "same_place",
        config = list(farrington = list(alfa = 0.01))
      )
    ),
    "alfa"
  )
})

test_that("printing a result shows what it rests on", {
  skip_on_cran()
  result <- tiny()
  output <- utils::capture.output(print(result))
  expect_true(any(grepl("seeded outbreak", output)))
  expect_true(any(grepl("stream-week", output)))
  expect_true(any(grepl("sensitivity", output)))
})

test_that("thresholds can be varied without replaying the detection", {
  skip_on_cran()
  result <- tiny()
  strict <- episodic_validate_rethreshold(
    result,
    min_recall = 0.95,
    min_precision = 0.95
  )

  # What was raised, and when, and what it held, are measurements: no
  # threshold changes them.
  expect_equal(strict$runs, result$runs)
  expect_equal(strict$clusters$n_cases, result$clusters$n_cases)
  expect_equal(strict$meta$min_recall, 0.95)
  expect_equal(
    unname(strict$meta$rethresholded_from["min_recall"]),
    result$meta$min_recall
  )
  # A stricter rule can never call more outbreaks detected.
  expect_lte(sum(strict$outbreaks$detected), sum(result$outbreaks$detected))
})

test_that("rethresholding refuses anything that is not a validation result", {
  expect_error(
    episodic_validate_rethreshold(data.frame(a = 1)),
    "episodic_validate_detection"
  )
})

test_that("the censored time-to-detection curve travels with the result", {
  skip_on_cran()
  result <- tiny()
  km <- result$time_to_detection

  expect_true(all(c("time", "n_risk", "survival", "detected") %in% names(km)))
  expect_equal(km$time[1], 0)
  expect_equal(km$survival[1], 1)
  expect_true(all(diff(km$survival) <= 0))
  # It is estimated over the outbreaks that began inside the window, and
  # over all of them - the ones nothing found included, as censored
  # observations, which is the whole reason it exists.
  expect_equal(
    km$n_risk[1],
    sum(result$outbreaks$fully_prospective)
  )
})

test_that("a nightly replay counts its streams as days of a week, not as weeks", {
  skip_on_cran()
  weekly <- tiny(n_outbreaks = 0)
  nightly <- tiny(n_outbreaks = 0, run_interval_days = 1L)

  expect_equal(nrow(nightly$runs), 8)
  expect_equal(nightly$runs$weeks, rep(1 / 7, 8))
  expect_equal(nightly$runs$stream_weeks, nightly$runs$n_streams / 7)
  expect_equal(nightly$meta$n_stream_weeks, sum(nightly$runs$n_streams) / 7)
  expect_equal(weekly$runs$stream_weeks, weekly$runs$n_streams)

  per_week <- nightly$summary[
    nightly$summary$metric == "false_alarms" &
      nightly$summary$group == "all clusters raised, per week watched",
  ]
  expect_equal(per_week$denominator, sum(nightly$runs$weeks))
})

test_that("Farrington's tests are carried from each run, and missing ones stay missing", {
  skip_on_cran()
  result <- episodic_validate_detection(
    end_date = as.Date("2026-06-28"),
    history_years = 4,
    evaluation_weeks = 1,
    warmup_weeks = 0,
    n_outbreaks = 0
  )
  expect_true(all(result$runs$n_farrington_tests > 0))
  expect_equal(
    result$runs$farrington_expected_false_alarms,
    result$runs$n_farrington_tests * episodic_config_resolve()$farrington$alpha
  )
  expect_true("farrington_nominal_false_alarms" %in% result$summary$metric)

  off <- tiny(n_outbreaks = 0, detectors = c("same_place", "rare_trigger"))
  expect_true(all(is.na(off$runs$n_farrington_tests)))
  expect_false("farrington_nominal_false_alarms" %in% off$summary$metric)
})

test_that("pathogen copies are watched with their originals' settings", {
  skip_on_cran()
  result <- tiny(n_outbreaks = 0, pathogen_copies = 2L)
  expect_equal(result$meta$pathogen_copies, 2L)
  single <- tiny(n_outbreaks = 0)
  expect_gt(min(result$runs$n_streams - single$runs$n_streams), 0)
})

test_that("the copies' same_place rules and pathogen rows come from their originals", {
  resolved <- episodic_config_resolve()
  settings <- episodic_validation_copy_settings(NULL, resolved, 3L)
  expect_equal(
    settings$same_place$overrides[["Norovirus #3"]],
    resolved$same_place$overrides[["Norovirus"]]
  )
  expect_null(settings$same_place$overrides[["Influenza A #2"]])

  pc <- episodic_validation_copy_pathogen_config(NULL, 2L)
  original <- pc[pc$pathogen == "RSV", setdiff(names(pc), "pathogen")]
  copy <- pc[pc$pathogen == "RSV #2", setdiff(names(pc), "pathogen")]
  rownames(original) <- rownames(copy) <- NULL
  expect_equal(copy, original)
  expect_false(any(grepl("#3", pc$pathogen, fixed = TRUE)))

  # A caller's own row reaches the copies too.
  overlay <- data.frame(pathogen = "RSV", case_free_days = 99)
  pc <- episodic_validation_copy_pathogen_config(overlay, 2L)
  expect_equal(pc$case_free_days[pc$pathogen == "RSV #2"], 99)
})

test_that("reporting delays come from their own stream and leave the caller's alone", {
  expect_equal(episodic_validation_reporting_delays(5, 0, seed = 1), integer(5))
  set.seed(42)
  before <- stats::runif(1)
  set.seed(42)
  delays <- episodic_validation_reporting_delays(1000, 3, seed = 1)
  expect_equal(stats::runif(1), before)
  expect_equal(delays, episodic_validation_reporting_delays(1000, 3, seed = 1))
  expect_equal(mean(delays), 3, tolerance = 0.1)
})

test_that("a replay with a reporting delay hands each run only the results that are in", {
  skip_on_cran()
  prompt <- tiny(n_outbreaks = 0)
  late <- tiny(n_outbreaks = 0, reporting_delay_days = 3)
  expect_equal(late$meta$reporting_delay_days, 3)
  expect_true(all(late$runs$n_streams <= prompt$runs$n_streams))
})

test_that("the replay refuses settings it cannot honour", {
  expect_error(episodic_validate_detection(pathogen_copies = 0), "pathogen_copies")
  expect_error(episodic_validate_detection(pathogen_copies = 1.5), "pathogen_copies")
  expect_error(episodic_validate_detection(run_interval_days = 14), "run_interval_days")
  expect_error(episodic_validate_detection(reporting_delay_days = -1), "reporting_delay_days")
})

test_that("a pathogen configuration passed as a path is left where it was", {
  skip_on_cran()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(data.frame(pathogen = "RSV", case_free_days = 30), path, row.names = FALSE)
  tiny(n_outbreaks = 0, pathogen_config = path)
  expect_true(file.exists(path))
})

test_that("warm-up runs bring the state up to date and are not scored", {
  skip_on_cran()
  result <- tiny(warmup_weeks = 3, n_outbreaks = 0)
  evaluation <- result$meta$run_dates

  # Only the evaluation window is measured: its runs, its streams, its
  # raw alarms.
  expect_equal(result$meta$warmup_weeks, 3L)
  expect_equal(sort(unique(result$runs$run_date)), sort(evaluation))
  expect_true(all(result$stream_levels$run_date %in% evaluation))
  expect_true(all(result$detections$run_date %in% evaluation))
  expect_true(all(result$overlap$run_date %in% evaluation))

  # A cluster first raised before the window is on the board but is not
  # an alarm of the window; every other cluster is judged as before.
  early <- !is.na(result$clusters$opened_run) &
    result$clusters$opened_run < min(evaluation)
  expect_equal(result$clusters$opened_in_warmup, early)
  expect_false(any(result$clusters$counted[early]))
})

test_that("the warm-up runs are weekly and end a week before the window", {
  evaluation <- as.Date(c("2026-06-21", "2026-06-28"))
  expect_equal(
    episodic_validation_warmup_dates(evaluation, 3),
    as.Date(c("2026-05-31", "2026-06-07", "2026-06-14"))
  )
  expect_length(episodic_validation_warmup_dates(evaluation, 0), 0)
})

test_that("registering pathogen copies leaves no database connection open", {
  path <- tempfile(fileext = ".sqlite")
  on.exit(unlink(path))
  create <- episodic_db_create
  created <- NULL
  local_mocked_bindings(episodic_db_create = function(...) {
    created <<- create(...)
    invisible(created)
  })
  ids <- episodic_validation_register_copies(path, 2)
  expect_length(ids, nrow(episodic_synthetic_pathogen_profiles()))
  expect_false(DBI::dbIsValid(created))
})

test_that("a pathogen copy does not count towards its original", {
  path <- tempfile(fileext = ".sqlite")
  on.exit(unlink(path))
  ids <- episodic_validation_register_copies(path, 3)
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  added <- DBI::dbGetQuery(con, "SELECT name, parent_id FROM episodic_pathogen_custom")
  expect_equal(nrow(added), length(ids))
  expect_true(all(is.na(added$parent_id)))
})
