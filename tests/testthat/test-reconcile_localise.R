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

test_that("a place far above its usual share carries the excess", {
  history <- rep(c("a", "b", "c", "d"), each = 25)
  window <- c(rep("a", 2), rep("b", 2), rep("c", 9), rep("d", 2))
  expect_identical(episodic_localise_places(window, history, alpha = 0.01, min_place_cases = 2), "c")
})

test_that("a rise every place shares localises nowhere", {
  history <- rep(c("a", "b", "c", "d"), each = 25)
  window <- rep(c("a", "b", "c", "d"), each = 6)
  expect_length(episodic_localise_places(window, history, alpha = 0.01, min_place_cases = 2), 0)
})

test_that("one case at each of many new places localises nowhere", {
  history <- rep(c("a", "b"), each = 30)
  window <- c(letters[3:12], "a", "b")
  expect_length(episodic_localise_places(window, history, alpha = 0.01, min_place_cases = 2), 0)
})

test_that("a place with no history can carry excess, and below min_place_cases none can", {
  history <- rep(c("a", "b", "c"), each = 30)
  window <- c("a", "b", "c", "z", "z", "z", "z")
  expect_identical(episodic_localise_places(window, history, alpha = 0.01, min_place_cases = 2), "z")
  expect_length(episodic_localise_places(window, history, alpha = 0.01, min_place_cases = 5), 0)
  expect_length(episodic_localise_places(character(0), history, alpha = 0.01, min_place_cases = 2), 0)
})

test_that("cases with no institution are one place of their own", {
  expect_identical(episodic_localise_place(c(1, NA, 12345678901)), c("1", "\r", "12345678901"))
})

test_that("a stream with one place localises nowhere", {
  expect_length(episodic_localise_places(rep("a", 9), rep("a", 20), alpha = 0.01, min_place_cases = 2), 0)
})
