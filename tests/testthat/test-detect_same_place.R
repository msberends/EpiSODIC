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

same_place_case <- function(source_key,
                            sample_date,
                            institution_id,
                            pathogen = "Human bocavirus",
                            ward = "ICU") {
  data.frame(
    source_key = source_key,
    pathogen = pathogen,
    pathogen_id = test_pathogen_id(pathogen),
    institution_id = institution_id,
    ward = ward,
    sample_date = sample_date,
    stringsAsFactors = FALSE
  )
}

same_place_add_institution <- function(con, type = "hospital", monitored = 1L) {
  # is_monitored is passed rather than left to follow the type, because the
  # same value goes into the institutions data frame handed to the detector
  # below: the row in the database and the row it reads have to agree, for
  # whatever combination a test here asks for.
  id <- episodic_test_institution(
    con,
    key = paste(type, monitored, stats::runif(1)),
    display_name = "Test Institution",
    institution_type = type,
    is_monitored = monitored
  )
  data.frame(
    institution_id = id,
    institution_type = type,
    is_monitored = monitored,
    stringsAsFactors = FALSE
  )
}

test_that("n or more cases within k days at the same ward fires a hit", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  institutions <- same_place_add_institution(con)
  id <- institutions$institution_id[1]
  cases <- rbind(
    same_place_case("K1", "2025-01-01", id),
    same_place_case("K2", "2025-01-03", id),
    same_place_case("K3", "2025-01-05", id)
  )
  config <- episodic_test_config()
  result <- episodic_detect_same_place(
    con,
    cases,
    institutions,
    config,
    run_date = as.Date(max(cases$sample_date))
  )
  expect_equal(nrow(result), 1)
  expect_equal(result$n_cases[1], 3)
  expect_equal(result$detector[1], "same_place")
})

test_that("fewer than n cases produces no hit", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  institutions <- same_place_add_institution(con)
  id <- institutions$institution_id[1]
  cases <- rbind(
    same_place_case("K1", "2025-01-01", id),
    same_place_case("K2", "2025-01-03", id)
  )
  config <- episodic_test_config()
  result <- episodic_detect_same_place(
    con,
    cases,
    institutions,
    config,
    run_date = as.Date(max(cases$sample_date))
  )
  expect_equal(nrow(result), 0)
})

test_that("cases spread beyond k days do not combine into one hit", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  institutions <- same_place_add_institution(con)
  id <- institutions$institution_id[1]
  cases <- rbind(
    same_place_case("K1", "2025-01-01", id),
    same_place_case("K2", "2025-01-02", id),
    same_place_case("K3", "2025-03-01", id),
    same_place_case("K4", "2025-03-02", id),
    same_place_case("K5", "2025-03-03", id)
  )
  config <- episodic_test_config()
  result <- episodic_detect_same_place(
    con,
    cases,
    institutions,
    config,
    run_date = as.Date(max(cases$sample_date))
  )
  expect_equal(nrow(result), 1) # only the March run of 3 clears the default n=3
  expect_equal(result$n_cases[1], 3)
})

test_that("a per-pathogen override tightens the threshold (norovirus: n=3 within 7 days)", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  institutions <- same_place_add_institution(con)
  id <- institutions$institution_id[1]
  cases <- rbind(
    same_place_case("K1", "2025-01-01", id, pathogen = "Norovirus"),
    same_place_case("K2", "2025-01-09", id, pathogen = "Norovirus"), # 8 days later: outside 7-day window
    same_place_case("K3", "2025-01-10", id, pathogen = "Norovirus")
  )
  config <- episodic_test_config()
  result <- episodic_detect_same_place(
    con,
    cases,
    institutions,
    config,
    run_date = as.Date(max(cases$sample_date))
  )
  expect_equal(nrow(result), 0) # never 3 cases within any 7-day window
})

test_that("non-hospital institutions are scanned at institution level, not ward level", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  institutions <- same_place_add_institution(
    con,
    type = "ltc_institution",
    monitored = 0L
  )
  id <- institutions$institution_id[1]
  cases <- rbind(
    same_place_case("K1", "2025-01-01", id, ward = NA_character_),
    same_place_case("K2", "2025-01-03", id, ward = NA_character_),
    same_place_case("K3", "2025-01-05", id, ward = NA_character_)
  )
  config <- episodic_test_config()
  result <- episodic_detect_same_place(
    con,
    cases,
    institutions,
    config,
    run_date = as.Date(max(cases$sample_date))
  )
  expect_equal(nrow(result), 1)

  stream <- DBI::dbGetQuery(
    con,
    "SELECT level, ward FROM episodic_stream WHERE stream_id = ?",
    params = list(result$stream_id[1])
  )
  expect_equal(stream$level[1], "pathogen_institution")
  expect_true(is.na(stream$ward[1]))
})

test_that("the expectation is the place's share of the cases elsewhere, applied to the window", {
  # Baseline for a window opening on day 500 with guard 28 and baseline
  # 100: days 372 to 471. The place has 10 cases there, elsewhere 100;
  # elsewhere has 30 in the window (days 500 to 514).
  place <- sort(c(seq(380, 470, by = 10), 500))
  elsewhere <- sort(c(seq(372, 471, length.out = 100), seq(500, 514, length.out = 30)))
  expected <- episodic_same_place_expected(
    place,
    sort(c(place, elsewhere)),
    k_days = 14,
    baseline_days = 100,
    guard_days = 28,
    data_start = 1
  )
  expect_equal(expected[length(place)], 10 / 100 * 30)
})

test_that("an expectation that cannot be measured is NA, never zero", {
  place <- c(100, 105)
  everything <- sort(c(place, 50, 60, 101))
  # The baseline reaches back before the first case in the data.
  expect_true(all(is.na(episodic_same_place_expected(
    place, everything,
    k_days = 14, baseline_days = 365, guard_days = 28, data_start = 50
  ))))
  # The baseline is covered but holds no case elsewhere.
  expect_true(all(is.na(episodic_same_place_expected(
    place, sort(c(place, 112)),
    k_days = 14, baseline_days = 20, guard_days = 0, data_start = 1
  ))))
})

test_that("the required count exceeds the Poisson quantile and never falls below n", {
  required <- episodic_same_place_required(c(NA, 0, 3), n = 3, alpha = 0.01)
  expect_identical(required, c(3L, 3L, as.integer(stats::qpois(0.99, 3) + 1)))
})

test_that("hit windows take one required count per opening case", {
  dates <- as.Date("2025-01-01") + c(0, 2, 4, 40, 42, 44)
  # The first three need 4 and do not qualify; the last three need 3.
  windows <- episodic_same_place_hit_windows(dates, n = c(4, 4, 4, 3, 3, 3), k_days = 14)
  expect_length(windows, 1)
  expect_identical(windows[[1]]$first_day, "2025-02-10")
  expect_identical(windows[[1]]$n_required, 3)
  expect_identical(windows[[1]]$opening, 4L)
  # One count for all is the fixed rule.
  fixed <- episodic_same_place_hit_windows(dates, n = 3, k_days = 14)
  expect_length(fixed, 2)
  expect_error(episodic_same_place_hit_windows(dates, n = c(3, 3), k_days = 14), "one per date")
})

same_place_catchment_cases <- function(large, elsewhere, small) {
  days <- seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day")
  rbind(
    same_place_case(paste0("L", seq_along(days[c(TRUE, FALSE, FALSE)])),
      as.character(days[c(TRUE, FALSE, FALSE)]), large,
      ward = NA_character_
    ),
    same_place_case(paste0("E", seq_along(days)), as.character(days), elsewhere,
      ward = NA_character_
    ),
    same_place_case(paste0("S", 1:3), c("2024-12-20", "2024-12-22", "2024-12-24"), small,
      ward = NA_character_
    )
  )
}

test_that("catchment_share keeps background at a large place from firing, and a small place still fires", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  institutions <- rbind(
    same_place_add_institution(con, type = "ltc_institution", monitored = 0L),
    same_place_add_institution(con, type = "ltc_institution", monitored = 0L),
    same_place_add_institution(con, type = "ltc_institution", monitored = 0L)
  )
  ids <- institutions$institution_id
  cases <- same_place_catchment_cases(ids[1], ids[2], ids[3])
  config <- episodic_test_config()
  config$same_place$expected$method <- "none"
  fixed <- episodic_detect_same_place(con, cases, institutions, config,
    run_date = as.Date("2024-12-31")
  )
  expect_equal(length(unique(fixed$stream_id)), 3)
  expect_true(all(is.na(fixed$expected)))

  config$same_place$expected$method <- "catchment_share"
  scaled <- episodic_detect_same_place(con, cases, institutions, config,
    run_date = as.Date("2024-12-31")
  )
  expect_equal(nrow(scaled), 1)
  expect_equal(scaled$n_cases, 3)
  # The small place had no case in its baseline, which the data covers:
  # a measured expectation of zero.
  expect_equal(scaled$expected, 0)
  expect_equal(scaled$alpha, 0.001)
  params <- jsonlite::fromJSON(scaled$params)
  expect_identical(params$expected_method, "catchment_share")
  expect_identical(params$n_required, 3L)
})

test_that("catchment_share falls back to the fixed rule where the history is too short", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  institutions <- same_place_add_institution(con, type = "ltc_institution", monitored = 0L)
  id <- institutions$institution_id[1]
  cases <- rbind(
    same_place_case("K1", "2025-01-01", id, ward = NA_character_),
    same_place_case("K2", "2025-01-03", id, ward = NA_character_),
    same_place_case("K3", "2025-01-05", id, ward = NA_character_)
  )
  config <- episodic_test_config()
  config$same_place$expected$method <- "catchment_share"
  result <- episodic_detect_same_place(con, cases, institutions, config,
    run_date = as.Date("2025-01-05")
  )
  expect_equal(nrow(result), 1)
  expect_true(is.na(result$expected))
})

test_that("same_place.expected refuses an unknown method or an invalid value", {
  config <- episodic_test_config()
  expect_identical(episodic_same_place_expectation_settings(config)$alpha, 0.001)
  config$same_place$expected$method <- "none"
  expect_null(episodic_same_place_expectation_settings(config))
  config$same_place$expected$method <- "share"
  expect_error(episodic_same_place_expectation_settings(config), "must be")
  config$same_place$expected$method <- "catchment_share"
  config$same_place$expected$alpha <- 1
  expect_error(episodic_same_place_expectation_settings(config), "alpha between")
})
