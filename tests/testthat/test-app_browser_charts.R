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

axes_series <- function(positivity = c(0.02, 0.03, 0.06, 0.04)) {
  data.frame(
    week_start = as.Date("2025-01-06") + (seq_along(positivity) - 1) * 7,
    n_tests = c(200, 190, 210, 205)[seq_along(positivity)],
    n_cases = round(positivity * 200),
    positivity = positivity
  )
}

test_that("positivity has its own axis, and is left out above 100% or when unmeasured", {
  values <- episodic_ui_tests_values(axes_series(c(0.02, 1.4, 0.06, 0.04)), lang = "en")
  expect_equal(values$points$line, c(2, NA, 6, 4))
  expect_gte(max(values$right$at), 6)
  expect_lt(max(values$right$at), 10)
  expect_equal(max(values$y$at) >= 210, TRUE)

  # Measured at 0% is a value; no test volume is none.
  zero <- axes_series(c(0, 0, 0, 0))
  zero$n_tests[2] <- NA
  zero$positivity[2] <- NA
  points <- episodic_ui_tests_values(zero, lang = "en")$points
  expect_equal(points$line, c(0, NA, 0, 0))
  expect_true(is.na(points$bar[2]))
  expect_no_match(points$tip[2], "Tests")

  zero$positivity <- NA_real_
  expect_null(episodic_ui_tests_values(zero, lang = "en")$right)
  expect_no_match(as.character(episodic_ui_tests_plot(zero, lang = "en")), "Positivity")
})

test_that("Rt sits on a log2 axis, with zero at the bottom and a missing window left out", {
  rt <- data.frame(
    window_end = as.Date("2025-01-08") + 0:3,
    mean = c(2, 1, NA, 0.5),
    lower = c(1, 0.5, NA, 0),
    upper = c(4, 2, NA, 1)
  )
  values <- episodic_ui_rt_values(rt, lang = "nl")
  expect_equal(values$points$mid, c(1, 0, NA, -1))
  expect_equal(values$points$low[4], min(values$y$at))
  expect_true("0,5" %in% values$y$label)
  expect_no_match(values$points$tip[3], "Rt")
})

test_that("an Rt axis over years names the year under each month", {
  rt <- data.frame(window_end = as.Date("2022-02-01") + 0:1800, mean = 1, lower = 0.5, upper = 2)
  labels <- episodic_ui_rt_values(rt, lang = "en")$ticks$label
  expect_match(labels[1], "^Feb\\n2022$")
  short <- episodic_ui_rt_values(rt[1:300, ], lang = "en")$ticks$label
  expect_equal(short[1], "1 Feb")
})

test_that("a browser chart carries its values as JSON, a gap as null", {
  trend <- data.frame(
    week_start = as.Date("2025-01-06") + (0:3) * 7,
    n_cases = 1:4,
    expected = 1,
    upperbound = c(NA, 2, 2, 2)
  )
  html <- as.character(episodic_ui_browser_chart("trend", episodic_ui_trend_values(trend, lang = "en"), "</script>"))
  json <- sub(".*<script[^>]*>(.*)</script>.*", "\\1", html)
  points <- jsonlite::fromJSON(json, simplifyVector = FALSE)$points
  expect_null(points[[1]]$upper)
  expect_equal(points[[4]]$n, 4)
  expect_match(html, 'data-label="&lt;/script&gt;"', fixed = TRUE)
})
