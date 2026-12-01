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
