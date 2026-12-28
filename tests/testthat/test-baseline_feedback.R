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

test_that("episodic_baseline_excluded_windows() returns the window of a confirmed_epidemic cluster and nothing else", {
  env <- app_read_setup()
  on.exit(DBI::dbDisconnect(env$con))

  windows <- episodic_baseline_excluded_windows(env$con, env$stream_id)
  expect_equal(nrow(windows), 0) # fixture cluster has no confirmed_epidemic verdict yet

  user_id <- episodic_db_app_user_insert(
    env$con,
    "jdoe",
    "Jane Doe",
    "j@x.nl",
    "hash"
  )
  episodic_db_assessment_event_insert(
    env$con,
    env$cluster_id,
    user_id,
    verdict = "confirmed_epidemic",
    rationale = "test"
  )

  windows <- episodic_baseline_excluded_windows(env$con, env$stream_id)
  expect_equal(nrow(windows), 1)
  cluster <- DBI::dbGetQuery(
    env$con,
    "SELECT first_day, last_day FROM episodic_cluster WHERE cluster_id = ?",
    params = list(env$cluster_id)
  )
  expect_equal(windows$first_day, cluster$first_day)
  expect_equal(windows$last_day, cluster$last_day)

  # A season declared afterwards is not another verdict on the epidemic.
  episodic_db_assessment_event_insert(
    env$con, env$cluster_id, user_id,
    verdict = "season_ended", rationale = "test"
  )
  expect_equal(episodic_baseline_excluded_windows(env$con, env$stream_id), windows)
})

test_that("a later verdict supersedes an earlier confirmed_epidemic one - only the latest counts", {
  env <- app_read_setup()
  on.exit(DBI::dbDisconnect(env$con))
  user_id <- episodic_db_app_user_insert(
    env$con,
    "jdoe",
    "Jane Doe",
    "j@x.nl",
    "hash"
  )

  episodic_db_assessment_event_insert(
    env$con,
    env$cluster_id,
    user_id,
    verdict = "confirmed_epidemic",
    rationale = "t1"
  )
  episodic_db_assessment_event_insert(
    env$con,
    env$cluster_id,
    user_id,
    verdict = "expected_variation",
    rationale = "t2"
  )

  windows <- episodic_baseline_excluded_windows(env$con, env$stream_id)
  expect_equal(nrow(windows), 0) # latest verdict is no longer confirmed_epidemic
})

excluded_window <- function(first_day, last_day) {
  data.frame(
    first_day = as.character(first_day),
    last_day = as.character(last_day),
    stringsAsFactors = FALSE
  )
}

test_that("a week with any day inside an excluded window is excluded whole", {
  mondays <- as.Date("2025-01-06") + 7 * 0:4
  # Sunday 12 January to Monday 20 January: the first and last day of
  # their weeks, and the whole week between.
  expect_identical(
    episodic_baseline_excluded_weeks(mondays, excluded_window("2025-01-12", "2025-01-20")),
    c(TRUE, TRUE, TRUE, FALSE, FALSE)
  )
  two <- rbind(
    excluded_window("2025-01-07", "2025-01-07"),
    excluded_window("2025-02-05", "2025-03-01")
  )
  expect_identical(
    episodic_baseline_excluded_weeks(mondays, two),
    c(TRUE, FALSE, FALSE, FALSE, TRUE)
  )
})

test_that("no excluded windows exclude no weeks", {
  mondays <- as.Date("2025-01-06") + 7 * 0:4
  none <- excluded_window(character(0), character(0))
  expect_identical(episodic_baseline_excluded_weeks(mondays, none), rep(FALSE, 5))
  expect_identical(episodic_baseline_excluded_weeks(mondays, NULL), rep(FALSE, 5))
})

# Four winters of a seasonal pathogen, with an epidemic on top of the
# third, as of the height of the fourth.
excluded_season <- function(epidemic = 40L) {
  set.seed(1)
  run_date <- as.Date("2026-01-04")
  week <- seq_len(208)
  counts <- stats::rpois(208, 8 * exp(0.7 * cos(2 * pi * week / 52)))
  hit <- 152:160
  counts[hit] <- counts[hit] + epidemic
  mondays <- episodic_last_complete_week_start(run_date) - 7 * rev(week - 1L)
  list(
    run_date = run_date,
    counts = counts,
    mondays = mondays,
    hit = hit,
    cases = data.frame(sample_date = as.character(rep(mondays + 2, counts))),
    window = excluded_window(mondays[min(hit)], mondays[max(hit)] + 6)
  )
}

test_that("a confirmed epidemic is missing from the Farrington baseline, not a season without cases", {
  config <- episodic_test_config()
  epidemic <- excluded_season()
  usual <- excluded_season(epidemic = 0L)
  expected <- function(season, window = NULL) {
    trend <- episodic_farrington_trend(
      season$cases,
      config,
      season$run_date,
      n_weeks_existing = 1L,
      excluded_windows = window
    )
    expect_identical(nrow(trend), 1L)
    trend$expected
  }
  without <- expected(usual)
  left_in <- expected(epidemic)
  left_out <- expected(epidemic, epidemic$window)
  # What the same weeks would give as weeks of zero cases.
  zero <- epidemic
  zero$cases <- data.frame(sample_date = as.character(rep(
    zero$mondays + 2,
    replace(zero$counts, zero$hit, 0L)
  )))
  as_zero <- expected(zero)

  expect_gt(left_in, 1.5 * without)
  expect_lt(as_zero, 0.75 * without)
  expect_equal(left_out, without, tolerance = 0.25)
})

test_that("a week under test keeps its count when it lies in a confirmed epidemic", {
  config <- episodic_test_config()
  season <- excluded_season(epidemic = 0L)
  last <- length(season$counts)
  season$counts[(last - 2):last] <- 90L
  season$cases <- data.frame(sample_date = as.character(rep(season$mondays + 2, season$counts)))
  window <- excluded_window(season$mondays[last - 2], season$run_date)

  farrington <- episodic_detect_farrington(
    season$cases, 1L, config, season$run_date,
    n_weeks = 3L, excluded_windows = window
  )
  expect_identical(as.integer(farrington$n_cases), rep(90L, 3))
  # Nothing in its baseline is excluded, so it is judged as without one.
  plain <- episodic_detect_farrington(
    season$cases, 1L, config, season$run_date,
    n_weeks = 3L
  )
  expect_equal(farrington$expected, plain$expected)
  expect_equal(farrington$upperbound, plain$upperbound)

  cusum <- episodic_detect_cusum(
    season$cases, 1L, config, season$run_date,
    n_weeks = 1L, excluded_windows = window
  )
  expect_identical(nrow(cusum), 1L)
})

test_that("a week whose whole season is excluded is not judged, and the run is told", {
  config <- episodic_test_config()
  season <- excluded_season()
  # Every week but the last half year: nothing left to fit.
  window <- excluded_window(season$mondays[1], season$mondays[170])
  result <- episodic_detect_farrington(
    season$cases, 1L, config, season$run_date,
    n_weeks = 2L, excluded_windows = window
  )
  expect_identical(nrow(result), 0L)
  expect_identical(episodic_farrington_unjudged(result), 2L)
  expect_identical(episodic_farrington_tested(result)[["n_tests"]], 0)
  expect_null(episodic_farrington_shortfall(result))

  # The count is measured, so it is recorded; the expectation is not.
  trend <- episodic_farrington_trend(
    season$cases, config, season$run_date,
    n_weeks_existing = 1L, excluded_windows = window
  )
  expect_identical(as.integer(trend$n_cases), as.integer(season$counts[208]))
  expect_true(is.na(trend$expected))
  expect_true(is.na(trend$upperbound))

  judged <- episodic_detect_farrington(
    season$cases, 1L, config, season$run_date,
    n_weeks = 2L
  )
  expect_identical(episodic_farrington_unjudged(judged), 0L)
})

test_that("the shared fit gives what a fit of its own gives, with weeks excluded", {
  config <- episodic_test_config()
  season <- excluded_season()
  memo <- episodic_farrington_fit_memo()
  for (n_weeks in c(3L, 1L, 6L)) {
    expect_identical(
      episodic_detect_farrington(
        season$cases, 1L, config, season$run_date,
        n_weeks = n_weeks, fit = memo, excluded_windows = season$window
      ),
      episodic_detect_farrington(
        season$cases, 1L, config, season$run_date,
        n_weeks = n_weeks, excluded_windows = season$window
      )
    )
  }
})

test_that("a confirmed epidemic is missing from the CUSUM baseline, not weeks without cases", {
  cc <- episodic_config_resolve(NA)$cusum
  cc$window_weeks <- 12
  # A level stream with ten weeks of epidemic in its history.
  counts <- rep(c(5L, 6L, 7L, 6L), 26)
  hit <- 60:69
  excluded <- seq_along(counts) %in% hit
  usual <- episodic_cusum_fit(counts, cc)$expected
  epidemic <- replace(counts, hit, 60L)
  left_out <- episodic_cusum_fit(epidemic, cc, excluded = excluded)$expected
  as_zero <- episodic_cusum_fit(replace(counts, hit, 0L), cc)$expected

  expect_equal(mean(left_out), mean(usual), tolerance = 0.02)
  expect_lt(mean(as_zero), mean(usual) * 0.98)
  # No excluded week: the fit it always was.
  expect_identical(
    episodic_cusum_fit(counts, cc, excluded = rep(FALSE, length(counts))),
    episodic_cusum_fit(counts, cc)
  )
  # What is left has to be enough history.
  expect_null(episodic_cusum_fit(
    counts,
    cc,
    excluded = seq_along(counts) <= length(counts) - 12 - cc$min_history_weeks + 1
  ))
})

test_that("a week left out of a stream's baseline is left out of its share of the rest", {
  run_date <- as.Date("2026-06-29")
  last_monday <- episodic_last_complete_week_start(run_date)
  mondays <- last_monday - 7 * rev(0:103)
  weekly <- list(week_start = mondays, counts = rep(2L, 104))
  rest <- list(week_start = mondays, counts = rep(10L, 104))
  usual <- episodic_cusum_space_expected(weekly, rest, list(window_weeks = 12L))
  hit <- 40:49
  weekly$counts[hit] <- 30L
  weekly$excluded <- seq_along(mondays) %in% hit
  # The share differs by its half-a-case smoothing only.
  expect_equal(
    episodic_cusum_space_expected(weekly, rest, list(window_weeks = 12L)),
    usual,
    tolerance = 0.001
  )
})

test_that("a run after an epidemic is confirmed expects a usual season, and records real counts", {
  season <- excluded_season()
  one <- episodic_test_cases(
    start_date = as.Date("2024-06-01"),
    end_date = as.Date("2024-06-30"),
    seed = 3
  )
  one <- one[one$pathogen == "Norovirus" & !is.na(one$institution_key), ][1, ]
  cases <- one[rep(1L, nrow(season$cases)), ]
  cases$sample_date <- season$cases$sample_date
  id <- sprintf("S%05d", seq_len(nrow(cases)))
  for (col in intersect(c("source_key", "lab_number", "patient_key"), names(cases))) {
    cases[[col]] <- id
  }
  path <- tempfile(fileext = ".sqlite")
  other <- tempfile(fileext = ".sqlite")
  on.exit(unlink(c(path, other)))
  run <- function(db_path, run_date) {
    suppressMessages(episodic_run_cron(
      db_path = db_path,
      cases = cases[as.Date(cases$sample_date) <= run_date, ],
      run_date = run_date
    ))
  }
  run(path, season$run_date - 7)

  # The region's epidemic, confirmed in one copy of the database only. The
  # first run opened it late in its rise, so it is given its real first day.
  con <- episodic_db_connect(path)
  stream_id <- DBI::dbGetQuery(
    con,
    "SELECT stream_id FROM episodic_stream WHERE level = 'pathogen_region'"
  )$stream_id
  expect_length(stream_id, 1L)
  cluster <- DBI::dbGetQuery(
    con,
    "SELECT cluster_id, first_day, last_day FROM episodic_cluster
      WHERE stream_id = ? AND first_day <= ? AND last_day >= ?
      ORDER BY n_cases DESC",
    params = list(stream_id, season$window$last_day, season$window$first_day)
  )
  expect_identical(nrow(cluster), 1L)
  DBI::dbExecute(
    con,
    "UPDATE episodic_cluster SET first_day = ?, last_day = ? WHERE cluster_id = ?",
    params = list(season$window$first_day, season$window$last_day, cluster$cluster_id)
  )
  DBI::dbDisconnect(con)
  file.copy(path, other)
  con <- episodic_db_connect(path)
  user_id <- episodic_db_app_user_insert(con, "jdoe", "Jane Doe", "j@x.nl", "hash")
  episodic_db_assessment_event_insert(
    con, cluster$cluster_id, user_id,
    verdict = "confirmed_epidemic", rationale = "test"
  )
  DBI::dbDisconnect(con)

  trend_after <- function(db_path) {
    run(db_path, season$run_date)
    con <- episodic_db_connect(db_path)
    on.exit(DBI::dbDisconnect(con))
    expect_identical(episodic_db_latest_run(con)$status, "success")
    episodic_db_stream_trend(con, stream_id)
  }
  confirmed <- trend_after(path)
  unconfirmed <- trend_after(other)
  expect_equal(confirmed$n_cases, unconfirmed$n_cases)
  expect_equal(
    tail(confirmed$n_cases, 1),
    tail(season$counts, 1)
  )
  # The epidemic no longer raises the expectation, and does not lower it
  # to that of a winter without cases either.
  usual <- 8 * exp(0.7)
  expect_gt(tail(unconfirmed$expected, 1), 1.5 * usual)
  expect_equal(tail(confirmed$expected, 1), usual, tolerance = 0.35)
})
