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

check_denominators_data <- function() {
  episodic_synthetic_denominators(
    start_date = as.Date("2025-01-01"),
    end_date = as.Date("2025-03-31")
  )
}

check_activity_data <- function() {
  episodic_synthetic_institution_activity(
    data.frame(
      institution_key = c("HOSP-1", "HOSP-2"),
      institution_type = "hospital",
      n_beds = c(320, 540)
    ),
    start_date = as.Date("2025-01-01"),
    end_date = as.Date("2025-03-31")
  )
}

test_that("a clean denominator feed reads back what it holds and what comes next", {
  withr::local_options(cli.num_colors = 1L)
  denominators <- check_denominators_data()
  report <- episodic_check_denominators(denominators)
  expect_equal(nrow(report), 0L)
  expect_identical(attr(report, "feed"), "denominators")
  lines <- episodic_check_format(report, width = 90)
  text <- paste(lines, collapse = "\n")
  expect_match(text, "No problems and no advice: ready for episodic_cron()", fixed = TRUE)
  expect_match(text, "Sample dates:  2025-01-01 to ", fixed = TRUE)
  expect_match(text, "most tests: \"Norovirus\"", fixed = TRUE)
  expect_match(
    text,
    paste0("Tests:         ", format(sum(denominators$n_tests), big.mark = ","), " in total"),
    fixed = TRUE
  )
  expect_match(text, "Care lines:", fixed = TRUE)
  expect_match(text, "?episodic_synthetic_denominators", fixed = TRUE)
  expect_match(paste(lines, collapse = " "), "denominators = ...", fixed = TRUE)
  expect_false(grepl("episodic_case_data", text, fixed = TRUE))
})

test_that("zero and negative test counts are separate pieces of advice", {
  denominators <- check_denominators_data()
  denominators$n_tests[2] <- -4
  denominators$n_tests[c(3, 5)] <- 0
  report <- episodic_check_denominators(denominators)
  negative <- report[report$issue == "n_tests_negative", ]
  zero <- report[report$issue == "n_tests_zero", ]
  expect_identical(negative$severity, "advice")
  expect_identical(negative$rows, "2")
  expect_match(negative$fix, "lowers that week's tests", fixed = TRUE)
  expect_identical(zero$rows, "3, 5")
  expect_false(grepl("skipped", paste(report$fix, collapse = " "), fixed = TRUE))
})

test_that("a missing denominator column is named in backticks, without (s)", {
  report <- episodic_check_denominators(check_denominators_data()[, c("pathogen", "sample_date", "n_tests")])
  missing <- report[report$issue == "missing_column", ]
  expect_identical(missing$message, "Denominator data is missing the required columns `care_line` and `area_code`.")
  expect_false(grepl("(s)", missing$fix, fixed = TRUE))
  withr::local_options(cli.num_colors = 1L)
  lines <- episodic_check_format(report, width = 90)
  # The sentence names both columns, so no Values line repeats them.
  expect_false(any(grepl("Values:", lines, fixed = TRUE)))
})

test_that("an activity feed reads back its periods, institutions and patient-days", {
  withr::local_options(cli.num_colors = 1L)
  activity <- check_activity_data()
  report <- episodic_check_institution_activity(activity)
  expect_equal(nrow(report), 0L)
  text <- paste(episodic_check_format(report, width = 90), collapse = "\n")
  expect_match(text, "Periods:       2025-01-01 to ", fixed = TRUE)
  expect_match(text, "Institutions:  2", fixed = TRUE)
  expect_match(
    text,
    paste0("Patient-days:  ", format(sum(activity$patient_days), big.mark = ","), " in total"),
    fixed = TRUE
  )
  expect_match(text, "?episodic_synthetic_institution_activity", fixed = TRUE)
})

test_that("zero and negative patient-days say what Farrington does with them", {
  activity <- check_activity_data()
  activity$patient_days[2] <- -140
  activity$patient_days[4] <- 0
  report <- episodic_check_institution_activity(activity)
  negative <- report[report$issue == "patient_days_negative", ]
  zero <- report[report$issue == "patient_days_zero", ]
  expect_identical(negative$rows, "2")
  expect_identical(zero$rows, "4")
  expect_match(negative$fix, "untested by Farrington", fixed = TRUE)
  expect_match(zero$fix, "untested by Farrington", fixed = TRUE)
  withr::local_options(cli.num_colors = 1L)
  text <- paste(episodic_check_format(report, width = 90), collapse = " ")
  expect_match(text, "without a word", fixed = TRUE)
})

test_that("a period that ends before it starts is advice, with its rows", {
  activity <- check_activity_data()
  swapped <- activity$period_start[3]
  activity$period_start[3] <- activity$period_end[3]
  activity$period_end[3] <- swapped
  report <- episodic_check_institution_activity(activity)
  expect_identical(report$issue, "period_end_before_start")
  expect_identical(report$rows, "3")
})
