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

# These are effectively golden-file tests against the real
# surveillance::farringtonFlexible() (CRAN, installable anywhere).

farrington_cases_from_weekly_counts <- function(week_starts, counts) {
  dates <- unlist(lapply(seq_along(week_starts), function(i) {
    if (counts[i] == 0) {
      return(character(0))
    }
    as.character(week_starts[i] + sample(0:6, counts[i], replace = TRUE))
  }))
  data.frame(sample_date = dates, stringsAsFactors = FALSE)
}

# `week_starts[n_weeks] + 6` throughout, rather than a weekday: weekly
# bins end at the last COMPLETE week, so a mid-week run_date leaves that
# week out of the series entirely. That is deliberate - a partial week is
# a partial count, and comparing three days against a baseline of full
# weeks is a systematic undercount - but it means a fixture whose signal
# is in its final week has to be run as of that week's Sunday for the
# detector to have seen it at all.

test_that("a sharp current-week spike against a stable baseline fires an alarm", {
  set.seed(1)
  n_weeks <- 4 * 52 + 10 # comfortably above the default b=3 requirement
  week_starts <- seq(as.Date("2020-01-06"), by = "week", length.out = n_weeks) # Mondays
  counts <- stats::rpois(n_weeks, lambda = 2)
  counts[n_weeks] <- 25L # unmistakable spike in the current week

  cases <- farrington_cases_from_weekly_counts(week_starts, counts)
  config <- episodic_test_config()
  run_date <- week_starts[n_weeks] + 6

  result <- episodic_detect_farrington(
    cases,
    stream_id = 1L,
    config = config,
    run_date = run_date
  )
  expect_equal(nrow(result), 1)
  expect_equal(result$detector[1], "farrington")
  expect_equal(result$n_cases[1], 25)
  expect_true(result$upperbound[1] < 25)
})

test_that("a flat, unremarkable series produces no alarm", {
  set.seed(2)
  n_weeks <- 4 * 52 + 10
  week_starts <- seq(as.Date("2020-01-06"), by = "week", length.out = n_weeks)
  counts <- stats::rpois(n_weeks, lambda = 3) # no injected spike anywhere

  cases <- farrington_cases_from_weekly_counts(week_starts, counts)
  config <- episodic_test_config()
  run_date <- week_starts[n_weeks] + 6

  result <- episodic_detect_farrington(
    cases,
    stream_id = 1L,
    config = config,
    run_date = run_date
  )
  expect_equal(nrow(result), 0)
})

test_that("insufficient baseline history returns no detection rather than erroring", {
  cases <- data.frame(
    sample_date = as.character(seq(
      as.Date("2025-01-01"),
      as.Date("2025-03-01"),
      by = "day"
    ))
  )
  config <- episodic_test_config()
  result <- episodic_detect_farrington(
    cases,
    stream_id = 1L,
    config = config,
    run_date = as.Date("2025-03-01")
  )
  expect_equal(nrow(result), 0)
})

test_that("an empty cases data frame returns no detection", {
  cases <- data.frame(sample_date = character(0))
  config <- episodic_test_config()
  result <- episodic_detect_farrington(
    cases,
    stream_id = 1L,
    config = config,
    run_date = as.Date("2025-01-01")
  )
  expect_equal(nrow(result), 0)
})

test_that("episodic_weekly_bins() covers the full range and fills zero-count weeks", {
  dates <- as.Date(c("2025-01-01", "2025-01-01", "2025-01-15"))
  weekly <- EpiSODIC:::episodic_weekly_bins(
    dates,
    run_date = as.Date("2025-01-20")
  )
  expect_equal(sum(weekly$counts), 3)
  expect_true(any(weekly$counts == 0)) # the week between the two case-weeks
  expect_equal(length(weekly$week_start), length(weekly$counts))
})

test_that("a run tests every week it owes, so a missed run leaves no untested week", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  config <- episodic_config_resolve()

  # no completed run behind it: an instance starting against a backfilled
  # history opens on the current picture, bounded by the cap
  expect_equal(
    episodic_farrington_weeks_owed(con, as.Date("2025-06-30"), config),
    8L
  )

  finish_run_on <- function(date) {
    run_id <- episodic_db_run_start(con, "h", "a")
    DBI::dbExecute(
      con,
      "UPDATE episodic_detection_run SET status = 'success', finished_at = ?
       WHERE run_id = ?",
      params = list(paste0(date, "T02:00:00Z"), run_id)
    )
  }

  finish_run_on("2025-06-29")
  expect_equal(
    episodic_farrington_weeks_owed(con, as.Date("2025-06-30"), config),
    1L
  )

  # a fortnight's outage owes both of the weeks nothing has looked at
  finish_run_on("2025-06-16")
  expect_equal(
    episodic_farrington_weeks_owed(con, as.Date("2025-06-30"), config),
    2L
  )

  # and a very long outage is still bounded by the cap
  finish_run_on("2024-01-01")
  expect_equal(
    episodic_farrington_weeks_owed(con, as.Date("2025-06-30"), config),
    8L
  )
})

test_that("episodic_detect_farrington() reports a record per alarming week it tested", {
  # A signal that ended a fortnight ago is invisible to a detector that
  # only ever looks at the current week.
  run_date <- as.Date("2025-06-30")
  weeks <- seq(run_date - 7 * 259, run_date, by = "week")
  set.seed(4)
  counts <- stats::rpois(length(weeks), lambda = 4)
  spike_weeks <- weeks[length(weeks) - c(4, 3)]
  counts[length(weeks) - c(4, 3)] <- 60L

  cases <- data.frame(
    sample_date = as.character(rep(weeks, times = counts)),
    stringsAsFactors = FALSE
  )
  config <- episodic_config_resolve()
  detect <- function(n_weeks) {
    episodic_detect_farrington(
      cases,
      stream_id = 1L,
      config = config,
      run_date = run_date,
      n_weeks = n_weeks
    )
  }

  current_only <- detect(1L)
  expect_false(any(as.character(spike_weeks) %in% current_only$first_day))

  caught_up <- detect(8L)
  expect_true(all(as.character(spike_weeks) %in% caught_up$first_day))
  expect_true(all(
    caught_up$n_cases[
      caught_up$first_day %in% as.character(spike_weeks)
    ] ==
      60
  ))
  expect_true(all(caught_up$detector == "farrington"))
  # every record carries what the effect-size floor is measured against,
  # which is what keeps the merely-significant weeks out of the queue
  expect_false(any(is.na(caught_up$expected)))
  expect_false(any(is.na(caught_up$upperbound)))
})

test_that("a week alarms exactly when its p-value is below alpha, limit54 is met and it has cases", {
  config <- episodic_test_config()
  fc <- config$farrington
  set.seed(11)
  week_start <- seq(as.Date("2020-01-06"), by = "week", length.out = 220)
  n_alarms <- 0L
  for (replicate in 1:15) {
    counts <- stats::rpois(220, exp(1 + 0.6 * sin(2 * pi * seq_len(220) / 52)))
    tail_weeks <- 211:220
    counts[tail_weeks] <- counts[tail_weeks] + stats::rpois(10, sample(0:8, 1))
    rows <- episodic_farrington_fit_weeks(
      list(week_start = week_start, counts = counts),
      range_idx = 170:220,
      fc = fc
    )
    judged <- !is.na(rows$alarm)
    predicted <- !is.na(rows$p_value) & rows$observed > 0 & rows$p_value < fc$alpha
    expect_identical(predicted[judged], rows$alarm[judged])
    # limit54 not met: no expected value, no bound, no p-value, no alarm
    expect_true(all(is.na(rows$p_value[is.na(rows$expected)])))
    n_alarms <- n_alarms + sum(rows$alarm, na.rm = TRUE)
  }
  # the equivalence above was exercised on alarms, not only on quiet weeks
  expect_gt(n_alarms, 0L)
})

test_that("a Farrington result says how many weeks it tested and at which level, alarmed or not", {
  set.seed(2)
  n_weeks <- 4 * 52 + 10
  week_starts <- seq(as.Date("2020-01-06"), by = "week", length.out = n_weeks)
  config <- episodic_test_config()
  run_date <- week_starts[n_weeks] + 6

  quiet <- episodic_detect_farrington(
    farrington_cases_from_weekly_counts(week_starts, stats::rpois(n_weeks, 3)),
    stream_id = 1L,
    config = config,
    run_date = run_date,
    n_weeks = 3L
  )
  expect_equal(nrow(quiet), 0)
  expect_equal(
    episodic_farrington_tested(quiet),
    c(n_tests = 3, alpha = config$farrington$alpha)
  )

  counts <- stats::rpois(n_weeks, 2)
  counts[n_weeks] <- 25L
  loud <- episodic_detect_farrington(
    farrington_cases_from_weekly_counts(week_starts, counts),
    stream_id = 1L,
    config = config,
    run_date = run_date
  )
  expect_equal(nrow(loud), 1)
  expect_equal(episodic_farrington_tested(loud)[["n_tests"]], 1)
  expect_true(loud$p_value < loud$alpha)
  expect_equal(loud$alpha, config$farrington$alpha)

  # Too little history tests nothing, which is not the same as testing
  # and finding nothing.
  short <- episodic_detect_farrington(
    farrington_cases_from_weekly_counts(week_starts[1:60], stats::rpois(60, 3)),
    stream_id = 1L,
    config = config,
    run_date = week_starts[60] + 6
  )
  expect_null(episodic_farrington_tested(short))
})

test_that("the shipped Farrington settings are those of the improved method", {
  fc <- episodic_config_resolve(NA)$farrington
  expect_equal(fc$noPeriods, 10)
  expect_identical(fc$thresholdMethod, "nbPlugin")
  expect_equal(fc$pThresholdTrend, 1)
  expect_equal(fc$weightsThreshold, 2.58)
  expect_equal(fc$pastWeeksNotIncluded, 26)
  expect_equal(fc$w, 3)
  expect_true(fc$reweight)
  expect_true(fc$trend)
})

test_that("the improved Farrington settings reach farringtonFlexible(), and an unknown threshold method is refused", {
  set.seed(3)
  counts <- stats::rpois(52 * 4, 6)
  counts[length(counts)] <- 25
  weekly <- list(
    week_start = as.Date("2022-01-03") + 7 * (seq_along(counts) - 1),
    counts = counts
  )
  fc <- episodic_config_resolve()$farrington
  fc$noPeriods <- 10
  fc$thresholdMethod <- "nbPlugin"
  fc$pThresholdTrend <- 1
  improved <- episodic_farrington_fit(weekly, range_idx = length(counts), fc = fc)
  direct <- surveillance::farringtonFlexible(
    surveillance::sts(observed = counts, start = c(2022, 1), frequency = 52),
    control = list(
      range = length(counts), b = fc$b, w = fc$w, reweight = TRUE,
      weightsThreshold = fc$weightsThreshold, trend = TRUE,
      pastWeeksNotIncluded = fc$pastWeeksNotIncluded, limit54 = unlist(fc$limit54),
      alpha = fc$alpha, noPeriods = 10L, pThresholdTrend = 1,
      thresholdMethod = "nbPlugin"
    )
  )
  expect_equal(improved@upperbound[1, 1], direct@upperbound[1, 1])
  expect_equal(improved@control$pvalue[1, 1], direct@control$pvalue[1, 1])
  expect_true(as.logical(improved@alarm[1, 1]))
  # Under the negative binomial the bound is a count, and the p-value is
  # the probability of at least the observed count.
  expect_equal(improved@upperbound[1, 1], round(improved@upperbound[1, 1]))

  fc$thresholdMethod <- "muan"
  expect_error(episodic_farrington_fit(weekly, range_idx = length(counts), fc = fc), "thresholdMethod")
})

cusum_gate_config <- function(levels = list("pathogen_region")) {
  config <- episodic_config_resolve()
  config$farrington$require_cusum_levels <- levels
  config
}

cusum_gate_detections <- function() {
  rbind(
    # Shared: CUSUM's window covers this week.
    episodic_detection_record(1L, "farrington", "2026-01-12", "2026-01-18", 25),
    # Not shared: CUSUM's window ends before it.
    episodic_detection_record(1L, "farrington", "2026-02-02", "2026-02-08", 20),
    episodic_detection_record(1L, "cusum", "2025-12-22", "2026-01-18", 60),
    episodic_detection_record(1L, "mem", "2026-02-02", "2026-02-08", 40)
  )
}

test_that("at a listed level, a Farrington alarm CUSUM does not share is held back", {
  gated <- episodic_farrington_cusum_gate(cusum_gate_detections(), "pathogen_region", cusum_gate_config())
  expect_equal(gated$n_held, 1L)
  expect_setequal(gated$detections$detector, c("farrington", "cusum", "mem"))
  expect_equal(gated$detections$last_day[gated$detections$detector == "farrington"], "2026-01-18")
})

test_that("Farrington alarms stand at other levels, with the list empty, and without CUSUM nothing is shared", {
  detections <- cusum_gate_detections()
  expect_equal(episodic_farrington_cusum_gate(detections, "pathogen_province", cusum_gate_config())$n_held, 0L)
  expect_equal(episodic_farrington_cusum_gate(detections, "pathogen_region", cusum_gate_config(list()))$n_held, 0L)
  # The shipped default holds nothing back.
  expect_equal(episodic_farrington_cusum_gate(detections, "pathogen_region", episodic_config_resolve())$n_held, 0L)
  alone <- detections[detections$detector != "cusum", ]
  expect_equal(episodic_farrington_cusum_gate(alone, "pathogen_region", cusum_gate_config())$n_held, 2L)
})

test_that("a level CUSUM does not run at, or CUSUM switched off, is refused", {
  detections <- cusum_gate_detections()
  expect_error(
    episodic_farrington_cusum_gate(detections, "pathogen_area", cusum_gate_config(list("pathogen_area"))),
    "does not run at: pathogen_area"
  )
  config <- cusum_gate_config()
  config$cusum$enabled <- FALSE
  expect_error(episodic_farrington_cusum_gate(detections, "pathogen_region", config), "does not run at")
})
