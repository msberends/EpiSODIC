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

test_that("a count carries its noun in the singular or the plural", {
  expect_identical(episodic_trace_n(1, "stream"), "1 stream")
  expect_identical(episodic_trace_n(0, "stream"), "0 streams")
  expect_identical(episodic_trace_n(c(1, 3), "case"), c("1 case", "3 cases"))
  expect_identical(episodic_trace_n(2, "child", "children"), "2 children")
  expect_identical(episodic_trace_nonzero(c(held = 0, resolved = 4)), "4 resolved")
  expect_identical(episodic_trace_rest(c(failed = 0)), "")
  expect_identical(episodic_trace_rest(c(failed = 2)), "; 2 failed")
})

test_that("the rows under a trace line are indented under its text", {
  lines <- capture_messages(episodic_trace("Head\n- one\n- two"))
  rows <- strsplit(lines, "\n", fixed = TRUE)[[1]]
  expect_match(rows[1], "^[0-9-]+ [0-9:.]+ \\| Head$")
  text_at <- regexpr("Head", rows[1], fixed = TRUE)
  expect_identical(regexpr("-", rows[2:3], fixed = TRUE)[1:2], rep(text_at[[1]], 2))
})

test_that("MEM's declines are one line for the run, grouped by reason", {
  tally <- new.env(parent = emptyenv())
  tally$reused <- 1L
  tally$fitted <- 0L
  tally$declined <- data.frame(
    stream = c("B/region/X", "A/region/X", "C/region/X"),
    reason = c("not seasonal", "not seasonal", "switched off by mem_mode")
  )
  lines <- capture_messages(episodic_trace_mem(tally))
  expect_length(lines, 1)
  expect_match(lines, "MEM: 1 stream fitted (1 reused from the cache, the input unchanged), 3 declined:", fixed = TRUE)
  expect_match(lines, "- not seasonal: A/region/X, B/region/X", fixed = TRUE)
  expect_match(lines, "- switched off by mem_mode: C/region/X", fixed = TRUE)

  # Declined with a tally, MEM says nothing itself and detects nothing.
  quiet <- new.env(parent = emptyenv())
  quiet$declined <- NULL
  cases <- data.frame(sample_date = as.Date("2024-01-01") + 0:9, patient_key = as.character(1:10))
  expect_silent(found <- episodic_detect_mem(
    cases, "s1",
    config = episodic_test_config(), mem_mode = "no", stream_label = "S", tally = quiet
  ))
  expect_identical(nrow(found), 0L)
  expect_identical(quiet$declined$reason, "switched off by mem_mode")
})

test_that("a run's last line gives its status, its reasons and what it found", {
  success <- capture_messages(episodic_trace_run_summary(
    4L, as.Date("2026-02-01"),
    list(
      status = "success", n_detections = 8L, n_signals_new = 1L, n_signals_updated = 7L,
      trace = list(partial = character(0), n_suppressed = 2L, n_open_outbreaks = 6L, n_open_epidemics = 1L)
    ),
    5.2
  ))
  expect_match(success, "Run 4 for 2026-02-01 finished in 5.2s: success", fixed = TRUE)
  expect_match(success, "- 8 detections, 1 new cluster, 7 updated, 2 filed as the same event as another", fixed = TRUE)
  expect_match(success, "- open: 6 outbreaks, 1 epidemic", fixed = TRUE)

  partial <- capture_messages(episodic_trace_run_summary(
    5L, as.Date("2026-02-02"),
    list(
      status = "partial", n_detections = 0L, n_signals_new = 0L, n_signals_updated = 0L,
      trace = list(partial = "1 pathogen name held until an admin decides (3 cases not counted)")
    ),
    1
  ))
  expect_match(partial, ": partial\n", fixed = TRUE)
  expect_match(partial, "- partial: 1 pathogen name held until an admin decides (3 cases not counted)", fixed = TRUE)

  failed <- capture_messages(episodic_trace_run_summary(
    6L, as.Date("2026-02-03"), episodic_run_cron_failure("the database is locked"), 0.4
  ))
  expect_match(failed, "Run 6 for 2026-02-03 finished in 0.4s: failed, nothing written: the database is locked", fixed = TRUE)
})
