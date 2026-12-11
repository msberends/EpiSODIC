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

cusum_config <- function(...) {
  config <- list(cusum = list(
    enabled = TRUE,
    shift = 2,
    threshold = 4,
    window_weeks = 12,
    min_history_weeks = 26,
    min_model_cases = 10,
    reweight_threshold = 2.58,
    harmonics = 2
  ))
  config$cusum <- utils::modifyList(config$cusum, list(...))
  config
}

# Cases from weekly counts, every case on the Wednesday of its week, the
# last week ending on the Sunday before `run_date`.
cusum_cases <- function(counts, run_date = as.Date("2026-06-29")) {
  last_monday <- episodic_last_complete_week_start(run_date)
  mondays <- last_monday - 7 * rev(seq_along(counts) - 1L)
  data.frame(sample_date = rep(mondays + 2, counts))
}

test_that("a stream at its usual level raises nothing", {
  counts <- rep(c(2, 3, 2, 1, 3), length.out = 150)
  out <- episodic_detect_cusum(cusum_cases(counts), 1L, cusum_config(), as.Date("2026-06-29"), n_weeks = 12)
  expect_equal(nrow(out), 0)
})

test_that("a sustained excess no single week would flag accumulates into an alarm whose window starts at the rise", {
  counts <- c(rep(c(2, 3, 2, 1, 3), length.out = 144), 2, 2, 5, 6, 5, 6)
  run_date <- as.Date("2026-06-29")
  out <- episodic_detect_cusum(cusum_cases(counts), 7L, cusum_config(), run_date, n_weeks = 1)
  expect_equal(nrow(out), 1)
  expect_equal(out$detector, "cusum")
  expect_equal(out$stream_id, 7L)
  last_monday <- episodic_last_complete_week_start(run_date)
  expect_equal(out$last_day, as.character(last_monday + 6))
  # The window opens where the excess began, not at the start of the
  # summed weeks: the two quiet weeks before the rise are not in it.
  expect_equal(out$first_day, as.character(last_monday - 7 * 3))
  expect_equal(out$n_cases, 22L)
  params <- jsonlite::fromJSON(out$params)
  expect_equal(params$baseline, "regression")
  expect_gte(params$statistic, 4)
})

test_that("a sparse stream is judged against its mean, and says so", {
  counts <- c(rep(0, 60), 1, rep(0, 80), 0, 2, 2, 1)
  out <- episodic_detect_cusum(cusum_cases(counts), 1L, cusum_config(threshold = 3), as.Date("2026-06-29"), n_weeks = 1)
  expect_equal(nrow(out), 1)
  expect_equal(jsonlite::fromJSON(out$params)$baseline, "mean")
  expect_equal(out$n_cases, 5L)
})

test_that("only the trailing n_weeks are reported", {
  counts <- c(rep(2, 140), 8, 8, 8, 0, 0, 0, 0, 0, 0, 0)
  run_date <- as.Date("2026-06-29")
  recent <- episodic_detect_cusum(cusum_cases(counts), 1L, cusum_config(), run_date, n_weeks = 1)
  wider <- episodic_detect_cusum(cusum_cases(counts), 1L, cusum_config(), run_date, n_weeks = 12)
  expect_equal(nrow(recent), 0)
  expect_gt(nrow(wider), 0)
})

test_that("too little history, no cases, or the detector switched off raise nothing", {
  run_date <- as.Date("2026-06-29")
  short <- c(rep(1, 20), 9, 9, 9)
  expect_null(episodic_cusum_fit(short, cusum_config()$cusum))
  expect_equal(nrow(episodic_detect_cusum(cusum_cases(short), 1L, cusum_config(), run_date)), 0)
  expect_equal(nrow(episodic_detect_cusum(cusum_cases(integer(0)), 1L, cusum_config(), run_date)), 0)
  loud <- c(rep(1, 140), 9, 9, 9)
  expect_equal(nrow(episodic_detect_cusum(cusum_cases(loud), 1L, cusum_config(enabled = FALSE), run_date)), 0)
})

test_that("the baseline is fitted on the weeks before the window, never on the rise it tests", {
  history <- rep(c(2, 3, 2, 1, 3), length.out = 140)
  with_rise <- c(history, rep(30, 12))
  fit <- episodic_cusum_fit(with_rise, cusum_config()$cusum)
  expect_true(all(fit$expected < 4))
  expect_equal(fit$index, 141:152)
})

test_that("a past outbreak in the baseline is down-weighted rather than raising the expectation", {
  history <- rep(c(2, 3, 2, 1, 3), length.out = 140)
  spiked <- history
  spiked[60:63] <- 25
  plain <- episodic_cusum_baseline(history, 12, cusum_config()$cusum)
  robust <- episodic_cusum_baseline(spiked, 12, cusum_config()$cusum)
  naive_mean <- mean(spiked)
  expect_lt(mean(robust$expected), naive_mean)
  expect_lt(abs(mean(robust$expected) - mean(plain$expected)), 0.6)
})

test_that("a trend is kept only where it does not predict beyond the largest count seen", {
  rising <- round(seq(1, 12, length.out = 160))
  baseline <- episodic_cusum_baseline(rising, 12, cusum_config()$cusum)
  expect_lte(max(baseline$expected), max(rising))
})

test_that("a sharp season is expected at its height, not read as excess every winter", {
  week <- seq_len(208)
  season <- round(1 + 14 * exp(-((((week - 1) %% 52) - 4)^2) / 18))
  counts <- c(season, round(1 + 14 * exp(-((seq(0, 11) - 4)^2) / 18)))
  run_date <- as.Date("2026-06-29")
  two <- episodic_detect_cusum(cusum_cases(counts), 1L, cusum_config(harmonics = 2), run_date, n_weeks = 12)
  one <- episodic_cusum_baseline(season, 12, cusum_config(harmonics = 1)$cusum)
  both <- episodic_cusum_baseline(season, 12, cusum_config(harmonics = 2)$cusum)
  peak <- 5
  expect_gt(both$expected[peak], one$expected[peak])
  expect_equal(nrow(two), 0)
})

test_that("a rise the rest of the catchment shares is expected, one of the institution's own is not", {
  run_date <- as.Date("2026-06-29")
  usual <- rep(c(2, 3, 2, 1, 3), length.out = 144)
  own <- c(usual, 2, 2, 6, 7, 6, 7)
  shared_rest <- c(rep(c(20, 30, 20, 10, 30), length.out = 144), 20, 20, 60, 70, 60, 70)
  quiet_rest <- rep(20, 150)
  bins <- function(counts) episodic_weekly_bins(cusum_cases(counts, run_date)$sample_date, run_date)
  rest_of <- function(rest) {
    episodic_cusum_rest(bins(own + rest), cusum_cases(own, run_date)$sample_date, run_date)
  }
  alone <- episodic_detect_cusum(cusum_cases(own), 1L, cusum_config(), run_date, n_weeks = 1)
  shared <- episodic_detect_cusum(cusum_cases(own), 1L, cusum_config(), run_date, n_weeks = 1, reference = rest_of(shared_rest))
  local <- episodic_detect_cusum(cusum_cases(own), 1L, cusum_config(), run_date, n_weeks = 1, reference = rest_of(quiet_rest))
  expect_equal(nrow(alone), 1)
  expect_equal(nrow(shared), 0)
  expect_equal(nrow(local), 1)
  expect_type(jsonlite::fromJSON(local$params)$space_weeks, "integer")
  expect_null(jsonlite::fromJSON(alone$params)$space_weeks)
})

test_that("the rest of the catchment excludes the stream, and a stream outside its catchment is refused", {
  run_date <- as.Date("2026-06-29")
  all <- episodic_weekly_bins(cusum_cases(c(5, 5, 5), run_date)$sample_date, run_date)
  rest <- episodic_cusum_rest(all, cusum_cases(c(1, 2, 3), run_date)$sample_date, run_date)
  expect_equal(rest$counts, c(4L, 3L, 2L))
  expect_equal(episodic_cusum_rest(all, as.Date(character(0)), run_date), all)
  expect_error(
    episodic_cusum_rest(all, cusum_cases(c(9, 0, 0), run_date)$sample_date, run_date),
    "more cases in a week"
  )
  expect_error(
    episodic_cusum_rest(all, cusum_cases(c(1, 0, 0, 0), run_date)$sample_date, run_date),
    "weeks its catchment"
  )
})

test_that("a stream's expectation from the rest is its usual share of the rest's week, and never lowers its own", {
  run_date <- as.Date("2026-06-29")
  bins <- function(counts) episodic_weekly_bins(cusum_cases(counts, run_date)$sample_date, run_date)
  own <- bins(rep(2, 150))
  rest <- bins(c(rep(20, 138), rep(40, 12)))
  space <- episodic_cusum_space_expected(own, rest, cusum_config()$cusum)
  expect_true(all(is.na(space[1:138])))
  expect_equal(space[139:150], rep((276 + 0.5) / (2760 + 0.5) * 40, 12))
  quiet <- bins(c(rep(20, 138), rep(2, 12)))
  plain <- episodic_cusum_fit(own$counts, cusum_config()$cusum)
  floored <- episodic_cusum_fit(
    own$counts,
    cusum_config()$cusum,
    floor = episodic_cusum_space_expected(own, quiet, cusum_config()$cusum)
  )
  expect_equal(floored$expected, plain$expected)
  expect_equal(floored$space_weeks, 0L)
  expect_error(
    episodic_cusum_space_expected(own, bins(rep(5, 10)), cusum_config()$cusum),
    "does not cover"
  )
})

test_that("with restart_after_alarm, the weeks after an outbreak do not alarm, and a later rise starts afresh", {
  history <- rep(c(4, 5, 4, 3, 5), length.out = 140)
  # Three weeks of outbreak, five at the usual level, then a second rise.
  counts <- c(history, 20, 20, 20, rep(4, 5), 20, 20, 4, 4)
  plain <- episodic_cusum_fit(counts, cusum_config()$cusum)
  restart <- episodic_cusum_fit(counts, cusum_config(restart_after_alarm = TRUE)$cusum)
  first <- 1:3
  quiet <- 4:8
  second <- 9:10
  expect_true(all(plain$alarm[first]))
  expect_true(all(restart$alarm[first]))
  # Without a restart the statistic is still above the threshold in the
  # quiet weeks, and they alarm; the second rise's window reaches back to
  # the first outbreak.
  expect_true(any(plain$alarm[quiet]))
  expect_equal(plain$start[second], rep(plain$index[1], 2))
  # With it, the quiet weeks do not alarm, and the second rise is
  # its own, starting where it starts.
  expect_false(any(restart$alarm[quiet]))
  expect_equal(restart$statistic[4], 0)
  expect_true(all(restart$alarm[second]))
  expect_true(all(restart$start[second] > restart$index[8]))

  # The weeks after the second rise reach back over it only without the
  # option.
  run_date <- as.Date("2026-06-29")
  with_plain <- episodic_detect_cusum(cusum_cases(counts, run_date), 1L, cusum_config(), run_date, n_weeks = 2L)
  with_restart <- episodic_detect_cusum(
    cusum_cases(counts, run_date), 1L, cusum_config(restart_after_alarm = TRUE), run_date,
    n_weeks = 2L
  )
  expect_gt(nrow(with_plain), 0)
  expect_equal(nrow(with_restart), 0)
})
