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

test_that("dates parsed once each are the dates as.Date() gives", {
  set.seed(1)
  text <- format(as.Date("2024-02-20") + sample(0:30, 200, replace = TRUE))
  text[c(1, 50)] <- NA
  expect_identical(episodic_as_date(text), as.Date(text))
  for (x in list(
    character(0), NA_character_, c(NA_character_, "2026-01-02"), "2026-01-02",
    c("2026/01/02", "2026/01/02", "2026-01-03"), as.Date("2026-01-02") + 0:2,
    c(a = "2026-01-02", b = "2026-01-02"), as.POSIXct("2026-01-02 13:00", tz = "UTC")
  )) {
    expect_identical(episodic_as_date(x), as.Date(x))
  }
  expect_error(episodic_as_date(c("not a date", "2026-01-02")))
})

test_that("the eligibility gate counts the weeks cut() makes", {
  by_cut <- function(dates, as_of, gate) {
    from <- as_of - gate$min_baseline_weeks * 7
    if (length(dates) == 0 || min(dates) > from) {
      return(FALSE)
    }
    weeks <- seq(from, as_of, by = "week")
    counts <- as.numeric(table(cut(dates[dates >= from & dates <= as_of], breaks = weeks, right = FALSE)))
    stats::median(counts) >= gate$min_median_weekly_count && mean(counts > 0) >= gate$min_nonzero_week_share
  }
  as_of <- as.Date("2026-06-28")
  set.seed(1)
  results <- vapply(1:60, function(i) {
    gate <- list(
      min_baseline_weeks = sample(c(8, 20, 52), 1),
      min_median_weekly_count = sample(1:3, 1),
      min_nonzero_week_share = sample(c(0.5, 0.8), 1)
    )
    dates <- as_of - sample(0:500, sample(c(1, 60, 200, 400), 1), replace = TRUE)
    expected <- by_cut(dates, as_of, gate)
    expect_identical(
      episodic_eligibility_gate(data.frame(sample_date = format(dates)), as_of, list(eligibility = gate)),
      expected
    )
    expected
  }, logical(1))
  # Both answers have to occur, or the comparison shows nothing.
  expect_true(any(results) && !all(results))
})

test_that("the table of known names follows a pathogen added in between", {
  path <- tempfile(fileext = ".sqlite")
  con <- episodic_db_create(path)
  on.exit({
    DBI::dbDisconnect(con)
    unlink(path)
  })
  before <- episodic_pathogen_literal(con)
  expect_identical(episodic_pathogen_literal(con), before)
  user <- episodic_db_app_user_insert(con,
    username = "a", full_name = "A", email = "a@localhost", password_hash = "!", is_admin = TRUE
  )
  id <- episodic_pathogen_custom_record(con, name = "Zzz ownpathogen", user_id = user)
  after <- episodic_pathogen_literal(con)
  expect_equal(nrow(after), nrow(before) + 1)
  expect_true(id %in% after$pathogen_id)
  expect_identical(episodic_pathogen_literal(NULL), before)
})
