# ==================================================================== #
# TITLE:                                                               #
# EpiSODIC: Epidemiological Signal Observation, Detection,             #
# Identification, and Classification                                   #
#                                                                      #
# SOURCE CODE:                                                         #
# https://github.com/msberends/EpiSODIC                                #
#                                                                      #
# LICENCE:                                                             #
# (c) 2026 Berends MS, Homburg TM                                      #
# Licensed under the GNU General Public License v3.0                   #
#                                                                      #
# This R package is free software; you can freely use and distribute   #
# it for both personal and commercial purposes under the terms of the  #
# GNU General Public License version 3.0 (GNU GPL-3), as published by  #
# the Free Software Foundation.                                        #
# ==================================================================== #

# The Epidemics screen in the redesign: the model a pane is built from
# (R/app_epidemic_view.R) and the HTML it gives (R/app_epidemic_main.R,
# with the shared rail and assessment pane).

ev_weekly <- function(n_cases) {
  w <- data.frame(
    week_start = as.Date("2025-11-03") + (seq_along(n_cases) - 1) * 7,
    n_cases = n_cases,
    incomplete = FALSE
  )
  w$counted <- pmin(w$n_cases, round(w$n_cases * 0.6))
  w$week <- as.integer(format(w$week_start, "%V"))
  w$level <- "low"
  w
}

ev_model <- function(...) {
  weekly <- ev_weekly(c(4, 6, 10, 18, 30, 41))
  m <- list(
    kind = "epidemic",
    id = 42L,
    ref = "E-42",
    short = "Influenza A",
    stream_id = 1L,
    pathogen = "Influenza A virus",
    level = "pathogen_region",
    region_code = "NORTH",
    care_line = NA_character_,
    place = "Region",
    detectors = "mem",
    first_day = "2025-11-10",
    last_day = "2025-12-12",
    n_cases = 60,
    n_linked = 66L,
    stream_total = 105,
    asof = as.Date("2025-12-14"),
    season = data.frame(
      season_label = "2025/2026",
      onset_week_start = "2025-11-10",
      typical_onset_week = 45L,
      typical_onset_shift_weeks = 1L,
      typical_length_weeks = 14,
      typical_length_lower = 13,
      typical_length_upper = 15,
      ended_week_start = NA_character_,
      stringsAsFactors = FALSE
    ),
    weekly = weekly,
    thresholds = list(
      pre_epidemic = 20,
      post_epidemic = 18,
      intensity = c(medium = 50, high = 80, very_high = 100),
      seasons_used = c("2022/2023", "2023/2024", "2024/2025")
    ),
    course = episodic_epidemic_course(weekly, "2025-11-10", thresholds = list(pre_epidemic = 20, intensity = c(medium = 50, high = 80, very_high = 100))),
    overlay = NULL,
    seasons = NULL,
    rt = data.frame(
      window_end = as.Date("2025-12-12"),
      mean = 1.3, lower = 1.1, upper = 1.5
    ),
    rt_applicable = TRUE,
    rt_unavailable_reason = NA_character_,
    denominator = NULL,
    denominator_catchment_only = FALSE,
    concentration_geo = NULL,
    demography = NULL,
    care_lines = NULL,
    institutions = data.frame(
      institution_id = 1:2,
      display_name = c("Hospital A", "GP B"),
      n_cases = c(40L, 26L)
    ),
    concentration = list(top_institution = "Hospital A", top_share = 40 / 66, n_institutions = 2L),
    during_outbreaks = NULL,
    detections = data.frame(detector = "mem", n_cases = 60L, run_id = 1L, run_date = "2025-12-14"),
    runs_since_detected = 0L,
    state = "new",
    changed = FALSE,
    rank = 1L,
    n_open = 1L
  )
  # Replaced whole, not merged: modifyList() would merge a data frame column by column.
  dots <- list(...)
  m[names(dots)] <- dots
  m$suggestions <- episodic_ev_suggestions(m, "en")
  m
}

test_that("the main pane carries the tabs, the weekly chart and its values", {
  html <- as.character(episodic_ui_ev_main(ev_model(), lang = "en"))
  expect_match(html, 'data-ov-cluster="42"', fixed = TRUE)
  expect_match(html, 'data-ov-tab-input="ev_tab"', fixed = TRUE)
  expect_match(html, "Confirmed cases per week", fixed = TRUE)
  expect_match(html, "episodic-ev-data", fixed = TRUE)
  # No earlier seasons: no tab for them, and the pane says why.
  expect_false(grepl('data-ov-tab="seasons"', html, fixed = TRUE))
})

test_that("the counted figure is the epidemic's linked cases out of the stream's", {
  html <- as.character(episodic_ui_ev_main(ev_model(), lang = "en"))
  expect_match(html, "66", fixed = TRUE)
  expect_match(html, "of 105", fixed = TRUE)
})

test_that("the headline names the latest week, its band and Rt", {
  text <- episodic_ev_headline_text(ev_model(), lang = "en")
  expect_match(text, "41 cases", fixed = TRUE)
  expect_match(text, "in the low intensity band", fixed = TRUE)
})

test_that("the season declaration offers three buttons and records apart", {
  html <- as.character(episodic_ui_ev_declaration(ev_model(), lang = "en"))
  for (v in episodic_ev_declarations) {
    expect_match(html, sprintf('data-ov-declare="%s"', v), fixed = TRUE)
  }
  expect_match(html, "Recorded apart from the classification", fixed = TRUE)
})

test_that("the epidemic assessment pane sends to its own input, with no bulk or detections", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  m <- ev_model(id = s$cluster_id)
  rec <- episodic_ov_record(s$con, m, plugins = list(), lang = "en")
  html <- as.character(episodic_ui_ov_assessment(m, rec, can_assess = TRUE, lang = "en"))
  expect_match(html, 'data-ov-input="epidemic_assess_submit"', fixed = TRUE)
  expect_match(html, 'id="episodic-ev-rationale"', fixed = TRUE)
  expect_match(html, "Confirmed epidemic", fixed = TRUE)
  expect_false(grepl("episodic-ov-bulk", html, fixed = TRUE))
})

test_that("the epidemic rail has no checkboxes, a declared filter and intensity chips", {
  rail <- data.frame(
    cluster_id = 42L, short = "Influenza A", pathogen = "Influenza A virus",
    place = "Region", level = "pathogen_region", n_cases = 66L,
    priority_score = 57, state = "new", first_day = "2025-11-10",
    last_day = "2025-12-12", intensity = "low", declared = FALSE,
    scale = "epidemic", care_line = NA_character_, state_label = "New",
    level_label = "L5 \u00b7 region", snoozed = FALSE, runs_since_detected = 0L,
    changed_since_assessment = 0L, opened_at = "2025-12-14T08:00:00Z",
    stringsAsFactors = FALSE
  )
  rail$spark <- list(c(0, 1, 2, 4, 6, 8, 9, 10))
  html <- as.character(episodic_ui_ov_rail(rail, lang = "en", current_user = NULL, kind = "epidemic"))
  expect_false(grepl('type="checkbox"', html, fixed = TRUE))
  expect_match(html, 'data-episodic-epidemic="42"', fixed = TRUE)
  expect_match(html, "Season declared", fixed = TRUE)
})

test_that("an epidemic's history names its first detection once, not every weekly run", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  det <- data.frame(
    detector = c("mem", "mem", "mem", "cusum"),
    n_cases = c(10L, 20L, 30L, 30L),
    run_id = c(1L, 2L, 3L, 3L),
    run_date = c("2025-11-16", "2025-11-23", "2025-11-30", "2025-11-30")
  )
  m <- ev_model(id = s$cluster_id, detections = det)
  rec <- episodic_ov_record(s$con, m, plugins = list(), lang = "en")
  rows <- episodic_ov_history_rows(m, rec, "en")
  # The first week, and the week CUSUM joined; not the second MEM week.
  expect_identical(sum(rows$kind == "detection"), 2L)
  html <- as.character(episodic_ui_ov_assessment(m, rec, can_assess = TRUE, lang = "en"))
  expect_match(html, "2 detections", fixed = TRUE)
})

test_that("the shortcut is given in both spellings, for the page to pick", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  m <- ev_model(id = s$cluster_id)
  rec <- episodic_ov_record(s$con, m, plugins = list(), lang = "en")
  html <- as.character(episodic_ui_ov_assessment(m, rec, can_assess = TRUE, lang = "en"))
  expect_match(html, "Optional rationale. Ctrl Enter records and opens the next epidemic.", fixed = TRUE)
  expect_match(html, "Optional rationale. \u2318 Enter records and opens the next epidemic.", fixed = TRUE)
})

test_that("a pathogen's outlook scores are computed once per run, for every user", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  rm(list = ls(episodic_app_outlook_memo), envir = episodic_app_outlook_memo)
  n <- 0L
  local_mocked_bindings(episodic_epidemic_outlook_scores = function(...) {
    n <<- n + 1L
    data.frame(final = logical(0))
  })
  episodic_app_outlook_scores(s$con, "Influenza A")
  episodic_app_outlook_scores(s$con, "Influenza A")
  expect_identical(n, 1L)
  # A completed run can change both the outlooks and the cases they are
  # scored against: computed again.
  run_id <- episodic_db_run_start(s$con, "host", "account")
  episodic_db_run_finish(s$con, run_id, "success")
  episodic_app_outlook_scores(s$con, "Influenza A")
  expect_identical(n, 2L)
  rm(list = ls(episodic_app_outlook_memo), envir = episodic_app_outlook_memo)
})

test_that("the doubling time under an Rt follows from that Rt, and is left out when its direction is unknown", {
  rt <- function(mean, lower, upper) data.frame(mean = mean, lower = lower, upper = upper)
  si <- list(mean = 7.5, sd = 2.1)
  # Growth at the returned rate gives back the Rt it came from.
  days <- episodic_rt_doubling_days(rt(1.5, 1.2, 1.8), si)
  shape <- (si$mean / si$sd)^2
  expect_equal((1 + log(2) / days * si$sd^2 / si$mean)^shape, 1.5)
  expect_lt(episodic_rt_doubling_days(rt(0.8, 0.7, 0.9), si), 0)
  expect_identical(episodic_rt_doubling_days(rt(1.1, 0.9, 1.3), si), NA_real_)
})

test_that("the charts get the season's start threshold, with or without intensity, and an axis that reaches it", {
  m <- ev_model()
  j <- jsonlite::fromJSON(episodic_ev_chart_json(m, "en"))
  expect_equal(j$thresholds$pre, 20)
  expect_identical(j$t$start_threshold, "start threshold from {x}")

  # MEM can give a start and an end without its intensity levels.
  m$thresholds <- list(pre_epidemic = 900, post_epidemic = 950, intensity = NULL)
  j <- jsonlite::fromJSON(episodic_ev_chart_json(m, "en"))
  expect_equal(j$thresholds$pre, 900)
  expect_null(j$thresholds$medium)
  expect_gte(max(j$axis$weekly), 900)

  m["thresholds"] <- list(NULL)
  j <- jsonlite::fromJSON(episodic_ev_chart_json(m, "en"))
  expect_null(j$thresholds)
  expect_lt(max(j$axis$weekly), 900)
})

test_that("the start and end thresholds are given under the weekly chart, and nothing where one is unknown", {
  m <- ev_model()
  html <- gsub("<[^>]+>", "", as.character(episodic_ui_ev_weekly_card(m, lang = "en")))
  expect_match(html, "start threshold 20, end threshold 18 cases per week", fixed = TRUE)
  expect_null(episodic_ev_limits_note(NULL, lang = "en"))
  expect_null(episodic_ev_limits_note(list(pre_epidemic = 20, post_epidemic = NA), lang = "en"))
})
