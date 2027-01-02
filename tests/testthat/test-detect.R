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

# Detection from a data frame: what goes in may be incomplete, what comes
# out is what the scheduled run finds, and nothing else is touched.

cases <- episodic_generator(
  n_rows = 300, n_outbreaks = 8, seed = 1001,
  start_date = as.Date("2025-11-03"), end_date = as.Date("2025-12-31")
)
cluster <- function(place, days, pathogen = "Norovirus") {
  data.frame(sample_date = as.Date(days), pathogen = pathogen, ward = place)
}

test_that("detection week by week is the scheduled run, week by week", {
  db <- withr::local_tempfile(fileext = ".sqlite")
  # The last day is a Wednesday, so it gets a run of its own.
  found <- episodic_detector(cases, from = "2025-12-15", db_path = db, quiet = TRUE)
  runs <- attr(found, "episodic_detected")$run_dates
  expect_equal(runs, as.Date(c("2025-12-21", "2025-12-28", "2025-12-31")))

  replay <- withr::local_tempfile(fileext = ".sqlite")
  # Six Sundays with cases come before the first run of the period.
  for (day in as.list(c(runs[1] - 7 * (6:1), runs))) {
    suppressMessages(episodic_cron(
      cases[cases$sample_date <= day, setdiff(names(cases), "outbreak_id")],
      db_path = replay, episodic_config_path = NA, pathogen_config_path = NA,
      run_date = day, backfill = FALSE
    ))
  }
  board <- function(path) {
    con <- episodic_db_connect(path)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbGetQuery(con, "SELECT cluster_id, stream_id, first_day, last_day, n_cases, priority_score,
      suppressed_by, merged_into FROM episodic_cluster ORDER BY cluster_id")
  }
  expect_gt(nrow(found), 0)
  expect_equal(board(db), board(replay))

  expect_equal(lengths(found$case_rows), found$n_cases)
  for (i in seq_len(nrow(found))) {
    own <- cases[found$case_rows[[i]], ]
    expect_equal(range(as.Date(own$sample_date)), c(found$first_day[i], found$last_day[i]))
  }
  expect_true(all(is.na(found$detected_on) | found$detected_on %in% runs))
  expect_true(all(!is.na(found$detected_on) | found$last_day >= as.Date("2025-12-15")))
  expect_error(episodic_detector(cases, db_path = db), "already in use")
})

test_that("a date, a pathogen and a ward are enough", {
  days <- as.Date("2025-06-02") + c(0, 2, 3, 5)
  few <- rbind(
    cluster("A1", days), cluster("B2", "2025-05-01"), cluster("B2", "2025-05-20", "Not a pathogen")
  )
  few$remark <- "kept"
  expect_warning(
    said <- capture_messages(found <- episodic_detector(few, weekly = FALSE)),
    "\"Not a pathogen\" (1)",
    fixed = TRUE
  )
  expect_match(said, "patient_key", all = FALSE)
  expect_match(said, "one hospital", all = FALSE)
  expect_match(said, "`remark`", all = FALSE)
  expect_match(said, "Improved Farrington (156 weeks)", all = FALSE, fixed = TRUE)
  expect_equal(nrow(found), 1)
  expect_equal(found[c("type", "level", "place", "n_cases")], data.frame(
    type = "outbreak", level = "ward", place = "A1", n_cases = 4L
  ))
  expect_equal(c(found$first_day, found$last_day), range(days))
  expect_true(is.na(found$detected_on) && is.na(found$institution))
  expect_equal(found$case_rows[[1]], 1:4)
})

test_that("a line list has the cases of an outbreak and room for what is not known", {
  days <- as.Date("2025-06-02") + c(5, 0, 3, 2)
  few <- rbind(cluster("B2", "2025-05-01"), cluster("A1", days))
  few$serovar <- letters[1:5]
  few$notes <- "own"
  found <- episodic_detector(few, weekly = FALSE, quiet = TRUE)
  lines <- episodic_line_list(found, few)
  expect_equal(lines$case_number, 1:4)
  expect_equal(lines$serovar, c("c", "e", "d", "b"))
  expect_true(all(is.na(lines$onset_date)) && all(lines$notes == "own"))
  expect_equal(nrow(episodic_line_list(found[0, ], few)), 0)
  expect_error(episodic_line_list(found, few[order(few$sample_date), ][-1, ]), "sorted or filtered")
})

test_that("cases without a ward or an institution are not one place", {
  area <- cluster("1", as.Date("2025-06-02") + 0:5)
  names(area)[3] <- "pc"
  area$pc <- 100000
  expect_equal(episodic_detect_prepare(area)$cases$pc, rep("100000", 6))
  found <- episodic_detector(area, weekly = FALSE, quiet = TRUE)
  expect_equal(nrow(found), 0)
  expect_s3_class(found$first_day, "Date")
  expect_length(found$case_rows, 0)
})

test_that("an instance's configuration, notifications and plugins stay out of it", {
  withr::local_envvar(EPISODIC_CONFIG = "/does/not/exist.yaml", EPISODIC_PATHOGEN_CONFIG = "/does/not/exist.csv")
  few <- cluster("A1", as.Date("2025-06-02") + 0:3)
  expect_equal(nrow(episodic_detector(few, weekly = FALSE, quiet = TRUE)), 1)
  strict <- list(same_place = list(default_n_cases = 9, overrides = list(Norovirus = list(n_cases = 9, k_days = 7))))
  expect_equal(nrow(episodic_detector(few, weekly = FALSE, config = strict, quiet = TRUE)), 0)

  path <- episodic_detect_config_file(list(
    farrington = list(alpha = 0.02), notifications = list(enabled = TRUE), plugins = list(enabled = list(x = 1))
  ))
  withr::defer(unlink(path))
  expect_named(yaml::read_yaml(path), "farrington")
})

test_that("input that cannot be used is refused by name", {
  few <- cluster("A1", "2025-06-02")
  expect_error(episodic_detector(few[, -1]), "sample_date")
  expect_error(episodic_detector(few[, -3]), "no place")
  expect_error(episodic_detector(few, from = "2025-07-01"), "must not be after")
  expect_error(episodic_detector(few, from = "2025-06-01", weekly = FALSE), "`from`")
  expect_error(episodic_detector(few, to = "2025-01-01"), "no cases up to")
})
