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

# Replicates are independent, so how they are spread over processes, or
# over separate calls, must not change a single value of the result.

tiny <- function(..., warmup_weeks = 0) {
  episodic_validate_detection(
    end_date = as.Date("2026-06-28"),
    history_years = 0.6,
    evaluation_weeks = 2,
    warmup_weeks = warmup_weeks,
    ...
  )
}

# Everything but the moment it was generated.
measured <- function(result) {
  result$meta$generated_at <- NULL
  result
}

test_that("seeds measured separately combine into the joint result", {
  skip_on_cran()
  joint <- tiny(seeds = 1:3)
  combined <- episodic_validate_combine(tiny(seeds = 1:2), tiny(seeds = 3))
  expect_identical(measured(combined), measured(joint))
  expect_identical(
    measured(episodic_validate_combine(list(tiny(seeds = 1), tiny(seeds = 2:3)))),
    measured(joint)
  )
})

test_that("comparator replicates combine the same way", {
  skip_on_cran()
  run <- function(seeds) {
    episodic_validate_comparator(
      "shewhart",
      seeds = seeds,
      end_date = as.Date("2026-06-28"),
      history_years = 1.2,
      evaluation_weeks = 2
    )
  }
  expect_identical(
    measured(episodic_validate_combine(run(1), run(2))),
    measured(run(1:2))
  )
})

test_that("only replicates of one design combine, each seed once", {
  skip_on_cran()
  one <- tiny(seeds = 1)
  expect_error(episodic_validate_combine(one, one), "more than one result")
  expect_error(
    episodic_validate_combine(one, tiny(seeds = 2, min_recall = 0.8)),
    "min_recall"
  )
  expect_error(
    episodic_validate_combine(one, tiny(seeds = 2, outbreaks = FALSE)),
    "outbreaks_injected"
  )
  expect_error(episodic_validate_combine(one, list(a = 1)), "episodic_validation")
  expect_error(episodic_validate_combine(), "Nothing to combine")
})

test_that("a parallel plan gives the sequential result", {
  skip_on_cran()
  skip_if_not_installed("future")
  skip_if_not_installed("future.apply")
  skip_if_not(parallelly::supportsMulticore(), "forked workers are unavailable")
  sequential <- tiny(seeds = 1:2)
  old_plan <- future::plan("multicore", workers = 2)
  on.exit(future::plan(old_plan), add = TRUE)
  expect_identical(measured(tiny(seeds = 1:2)), measured(sequential))
})

test_that("the new scenario types give the sequential result in parallel and combine exactly", {
  skip_on_cran()
  skip_if_not_installed("future")
  skip_if_not_installed("future.apply")
  skip_if_not(parallelly::supportsMulticore(), "forked workers are unavailable")
  generated <- function(seeds) {
    tiny(
      seeds = seeds,
      outbreaks = FALSE,
      generated_outbreaks = 3,
      baseline = list(overdispersion = 2, holidays = TRUE),
      geography = "metropolitan"
    )
  }
  comparator <- function(seeds, method = "ears_c1", level = "ward") {
    episodic_validate_comparator(
      method,
      level = level,
      seeds = seeds,
      end_date = as.Date("2026-06-28"),
      history_years = 1.2,
      evaluation_weeks = 2,
      outbreaks = FALSE,
      generated_outbreaks = 3
    )
  }
  sequential <- generated(1:2)
  sequential_comparator <- comparator(1:2)
  old_plan <- future::plan("multicore", workers = 2)
  on.exit(future::plan(old_plan), add = TRUE)
  expect_identical(measured(generated(1:2)), measured(sequential))
  expect_identical(measured(comparator(1:2)), measured(sequential_comparator))
  expect_identical(
    measured(episodic_validate_combine(generated(1), generated(2))),
    measured(sequential)
  )
  expect_identical(
    measured(episodic_validate_combine(comparator(1), comparator(2))),
    measured(sequential_comparator)
  )
  skip_if_not_installed("scanstatistics")
  scan_sequential <- withr::with_seed(99, comparator(1:2, "scan", NULL))
  expect_identical(
    measured(episodic_validate_combine(comparator(1, "scan", NULL), comparator(2, "scan", NULL))),
    measured(scan_sequential)
  )
})

test_that("a worker running other EpiSODIC code is refused", {
  skip_if_not_installed("future.apply")
  calls <- 0
  local_mocked_bindings(
    episodic_validation_namespace_path = function() {
      calls <<- calls + 1
      if (calls == 1) "/caller/EpiSODIC" else "/elsewhere/EpiSODIC"
    }
  )
  expect_error(
    episodic_validation_lapply(1:2, identity),
    "different copy of EpiSODIC"
  )
})

test_that("results come back in the order of the input", {
  expect_identical(
    episodic_validation_lapply(as.list(5:1), function(x) x * 2),
    as.list(c(10, 8, 6, 4, 2))
  )
})
