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

test_that("a tooltip leaves out a line whose value is not there", {
  expect_identical(episodic_ui_chart_tip("Head", NULL, NA, "", "one", c("two", NA)), "Head\none\ntwo")
  expect_identical(episodic_ui_chart_tip("Head"), "Head")
})

test_that("a week's tooltip is headed by its ISO week and its Monday", {
  expect_identical(
    episodic_ui_chart_tip_week(as.Date(c("2026-01-26", "2025-12-29")), lang = "en"),
    c("Week 5 (26 January 2026)", "Week 1 (29 December 2025)")
  )
})

test_that("the tests tooltip gives the positives the positivity comes from, and nothing for an unmeasured week", {
  series <- data.frame(
    week_start = as.Date("2025-01-06") + 0:2 * 7,
    n_tests = c(200, NA, 1500),
    n_cases = c(1, 0, 30),
    positivity = c(0.005, NA, 0.02)
  )
  tip <- episodic_ui_tests_values(series, lang = "en")$points$tip
  expect_identical(strsplit(tip[1], "\n")[[1]], c("Week 2 (6 January 2025)", "Tests: 200", "1 positive among them", "Positivity %: 0.5"))
  expect_identical(tip[2], "Week 3 (13 January 2025)")
  expect_match(tip[3], "Tests: 1,500", fixed = TRUE)
  # A series without positives still has its tests and positivity.
  series$n_cases <- NULL
  expect_no_match(episodic_ui_tests_values(series, lang = "en")$points$tip[1], "among them")
})

test_that("the trend tooltip says when a week is above the signal threshold, and only then", {
  trend <- data.frame(
    week_start = as.Date("2025-01-06") + 0:2 * 7,
    n_cases = c(3, 9, 9),
    expected = c(2, 2, 2),
    upperbound = c(5, 5, NA)
  )
  tip <- episodic_ui_trend_values(trend, lang = "en")$points$tip
  expect_no_match(tip[1], "Above")
  expect_match(tip[2], "\nAbove the signal threshold$")
  # No threshold is not a threshold of zero.
  expect_no_match(tip[3], "Above|Signal threshold")
})

test_that("the Rt tooltip names the seven days an estimate is over", {
  rt <- data.frame(window_end = as.Date("2026-01-31"), mean = 1.09, lower = 0.58, upper = 1.75)
  tip <- strsplit(episodic_ui_rt_values(rt, lang = "nl")$points$tip, "\n")[[1]]
  expect_identical(tip[1], episodic_format_date_range(as.Date("2026-01-25"), as.Date("2026-01-31"), lang = "nl"))
  expect_identical(tip[2:3], c("Rt 1,09", "95%-CrI 0,58 tot 1,75"))
})

test_that("a week's tooltip counts the epidemic's cases only where it counted some, and says when results are still coming", {
  w <- data.frame(
    week_start = as.Date("2026-01-12") + 0:2 * 7,
    n_cases = c(13, 17, 1),
    counted = c(0, 8, 1),
    level = c("low", "medium", NA),
    incomplete = c(FALSE, FALSE, TRUE),
    nowcast_low = NA_real_, nowcast_mid = NA_real_, nowcast_high = NA_real_
  )
  names <- list(low = "low", medium = "medium")
  tip <- episodic_ev_weekly_tips(w, "E-30", names, lang = "en")
  expect_identical(strsplit(tip[1], "\n")[[1]], c("Week 3 (12 January 2026)", "13 cases", "low intensity"))
  expect_match(tip[2], "\n8 counted in E-30\n", fixed = TRUE)
  expect_match(tip[3], "\n1 case\n1 counted in E-30\nResults still coming in", fixed = TRUE)
  # A pathogen's chart counts nothing for an epidemic.
  expect_no_match(episodic_ev_weekly_tips(w, NULL, names, lang = "en")[2], "counted")
  # An estimate of what is still to come replaces the plain warning.
  w$nowcast_low[3] <- 2
  w$nowcast_mid[3] <- 4
  w$nowcast_high[3] <- 7
  tip <- episodic_ev_weekly_tips(w, "E-30", names, lang = "en")[3]
  expect_match(tip, "about 4 expected once all results are in (90% interval 2 to 7)", fixed = TRUE)
  expect_no_match(tip, "still coming in")
})

test_that("a season's week lists every season drawn at that week, and leaves out one without a count", {
  s <- list(
    labels = c("40", "41"),
    season_start = as.Date("2025-09-29"),
    rows = list(
      list(season = "2025/2026", current = TRUE, used = FALSE, n = c(3, NA)),
      list(season = "2024/2025", current = FALSE, used = TRUE, n = c(9, 12)),
      list(season = "2023/2024", current = FALSE, used = FALSE, n = c(5, 5))
    ),
    typical = list(middle = c(4, 6.25), lower = c(1, 2), upper = c(9, 12))
  )
  tip <- episodic_ev_overlay_tips(s, lang = "en")
  expect_identical(strsplit(tip[1], "\n")[[1]], c(
    "Week 40 (29 September 2025)",
    "This season (2025/2026): 3 cases",
    "Typical season: median 4, range 1 to 9",
    "2024/2025: 9"
  ))
  # Not yet reached this season; a season MEM was not fitted on is not drawn.
  expect_no_match(tip[2], "This season|2023/2024")
  expect_match(tip[2], "median 6.2", fixed = TRUE)
  s$season_start <- NA
  expect_match(episodic_ev_overlay_tips(s, lang = "en")[1], "^Week 40\n")
})

test_that("a season tooltip lists the earlier seasons newest first", {
  s <- list(
    labels = c("w40"), season_start = as.Date("2025-09-29"),
    rows = list(
      list(season = "2022/2023", current = FALSE, used = TRUE, n = 2),
      list(season = "2024/2025", current = FALSE, used = TRUE, n = 9),
      list(season = "2023/2024", current = FALSE, used = TRUE, n = 5)
    ),
    typical = NULL
  )
  lines <- strsplit(episodic_ev_overlay_tips(s, lang = "en"), "\n")[[1]]
  expect_identical(lines[-1], c("2024/2025: 9", "2023/2024: 5", "2022/2023: 2"))
})

test_that("a rail's small bars say what they count, in the reader's numbers", {
  html <- as.character(episodic_ui_in_spark(c(1, 0, 4), tip = "Positives\n1, 0, 4"))
  expect_match(html, 'data-episodic-tip="Positives&#10;1, 0, 4"', fixed = TRUE)
  expect_no_match(as.character(episodic_ui_in_spark(c(1, 0, 4))), "data-episodic-tip")
  expect_identical(
    episodic_ui_spark_tip(c(1200, 0), "chart.tip.spark_weeks", lang = "nl"),
    "Casussen per week, laatste 8 weken, oudste eerst\n1.200, 0"
  )
})

test_that("no chart falls back on the browser's own title for its tooltip", {
  www <- system.file("app", "www", package = "EpiSODIC")
  scripts <- list.files(www, pattern = "\\.js$", full.names = TRUE)
  for (f in scripts) {
    text <- paste(readLines(f, warn = FALSE), collapse = "\n")
    expect_no_match(text, 'svg\\("title"', info = basename(f))
    expect_no_match(text, "title: caseTitle", info = basename(f))
  }
  # The SVG the server draws, read from the source where it is at hand.
  src <- test_path("..", "..", "R")
  skip_if_not(dir.exists(src), "package source not available")
  # Only the files that draw SVG: an email's document has a <title> in its head.
  files <- list.files(src, full.names = TRUE)
  code <- vapply(files, function(f) paste(readLines(f, warn = FALSE), collapse = "\n"), character(1))
  code <- code[grepl("svg", code, ignore.case = TRUE)]
  expect_no_match(paste(code, collapse = "\n"), "<title>")
})

test_that("the month the data run up to is marked as not complete, and a complete one is not", {
  m <- list(
    pathogen = "Norovirus",
    asof = as.Date("2026-02-01"),
    history = data.frame(month_start = c("2026-01-01", "2026-02-01"), n_pathogen = c(23L, 0L), n_other = c(25L, 2L))
  )
  h <- episodic_ov_history_tips(m, lang = "en")
  expect_identical(h$partial, c(FALSE, TRUE))
  expect_match(h$tip[2], "\nUp to 1 Feb: the month is not complete$")
  expect_no_match(h$tip[1], "not complete")
  m$asof <- as.Date("2026-02-28")
  expect_false(any(episodic_ov_history_tips(m, lang = "en")$partial))
})

test_that("beside the earlier seasons, an epidemic's typical season starts at the typical onset, not at its own", {
  labels <- as.character(c(40:52, 1:3))
  weeks <- as.Date("2025-09-29") + 7L * (seq_along(labels) - 1L)
  rows <- rbind(
    data.frame(group = "2025/2026", week_label = labels, week_index = seq_along(labels), n_cases = c(rep(1, 15), 9)),
    data.frame(group = "2024/2025", week_label = labels, week_index = seq_along(labels), n_cases = 2)
  )
  # Its own onset, week 50, came two weeks after the typical one, week 48;
  # the stored curve starts at its own onset.
  obj <- list(
    overlay = list(kind = "season", rows = rows, groups = c("2024/2025", "2025/2026"), current = "2025/2026"),
    thresholds = list(seasons_used = "2024/2025"),
    typical = list(
      onset_week = 48L,
      onset_shift_weeks = 2L,
      curve = data.frame(week_start = weeks[11] + 7L * 0:2, lower = 1, middle = c(5, 8, 6), upper = 10)
    )
  )
  s <- episodic_ev_seasons(obj, data.frame(week_start = weeks))
  expect_identical(which(!is.na(s$typical$middle)), 9:11)
  expect_identical(labels[s$typical$onset_index], "48")
  # A pathogen's curve carries no shift and stays where it is.
  obj$typical$onset_shift_weeks <- NULL
  expect_identical(which(!is.na(episodic_ev_seasons(obj, data.frame(week_start = weeks))$typical$middle)), 11:13)
})
