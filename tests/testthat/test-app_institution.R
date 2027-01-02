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

# The Institutions screen: what it counts must be what happened at each
# institution, each event once, and its headline may say only what its
# rules allow.

institution_outbreak <- function(con, institution_id, pathogen, level, first, last, n, run_id, ward = NA, region_code = NA) {
  pid <- test_pathogen_id(pathogen)
  stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key(level, pid, region_code = region_code, institution_id = institution_id, ward = ward),
    level = level,
    pathogen = pathogen,
    care_line = "first",
    region_code = region_code,
    institution_id = institution_id,
    ward = ward,
    observed_date = first,
    pathogen_id = pid
  )
  episodic_db_cluster_insert(
    con,
    stream_id = stream_id,
    first_day = first,
    last_day = last,
    n_cases = n,
    expected = 1,
    excess = n - 1,
    ratio = n,
    priority_score = 50,
    detector_agreement = 1,
    run_id = run_id
  )
}

institution_setup <- function() {
  s <- app_read_setup()
  con <- s$con
  homes <- vapply(1:3, function(i) {
    episodic_test_institution(con, sprintf("home-%d", i), display_name = sprintf("Care home %d", i), institution_type = "ltc_institution", care_line = "first")
  }, numeric(1))
  run_id <- s$run_id
  user_id <- episodic_db_app_user_insert(con, "tester", "Test Epidemiologist", "t@example.com", "hash")
  # Home 1: two outbreaks in the year before 2025-06-30, one assessed and
  # closed, one closed by the system without a verdict, and one long
  # before.
  a <- institution_outbreak(con, homes[1], "Norovirus", "pathogen_institution", "2025-03-01", "2025-03-08", 5, run_id)
  episodic_db_assessment_event_insert(con, a, user_id, verdict = "confirmed_epidemic", rationale = "Two wings, same week.")
  episodic_db_cluster_state_insert(con, a, "closed", "closure", user_id = user_id)
  b <- institution_outbreak(con, homes[1], "Clostridioides difficile", "pathogen_institution", "2025-05-01", "2025-05-04", 3, run_id)
  episodic_db_cluster_state_insert(con, b, "closed", "system")
  old <- institution_outbreak(con, homes[1], "Norovirus", "pathogen_institution", "2022-01-01", "2022-01-09", 4, run_id)
  episodic_db_cluster_state_insert(con, old, "closed", "system")
  # The same event on a ward of home 1, suppressed by its institution
  # outbreak: counted once.
  w <- institution_outbreak(con, homes[1], "Norovirus", "pathogen_ward", "2025-03-01", "2025-03-07", 4, run_id, ward = "East")
  DBI::dbExecute(con, "UPDATE episodic_cluster SET suppressed_by = ? WHERE cluster_id = ?", params = list(a, w))
  # Home 2: one outbreak, suppressed by an area outbreak: still its own.
  area <- institution_outbreak(con, NA, "Norovirus", "pathogen_area", "2025-04-01", "2025-04-20", 12, run_id, region_code = "97")
  c2 <- institution_outbreak(con, homes[2], "Norovirus", "pathogen_institution", "2025-04-02", "2025-04-06", 3, run_id)
  DBI::dbExecute(con, "UPDATE episodic_cluster SET suppressed_by = ? WHERE cluster_id = ?", params = list(area, c2))
  episodic_db_cluster_state_insert(con, c2, "closed", "system")
  c(s, list(homes = homes, a = a, b = b, old = old, w = w, c2 = c2, area = area, user_id = user_id))
}

test_that("each outbreak is counted once, at the institution it belongs to", {
  s <- institution_setup()
  on.exit(DBI::dbDisconnect(s$con))
  ob <- episodic_db_institution_outbreaks(s$con)
  # The ward outbreak suppressed by its own institution's outbreak is
  # the same event; the one suppressed by an area outbreak is not.
  expect_false(s$w %in% ob$cluster_id)
  expect_true(s$c2 %in% ob$cluster_id)
  # An area outbreak belongs to no institution.
  expect_false(s$area %in% ob$cluster_id)
  expect_true(ob$is_open[ob$cluster_id == s$cluster_id])
  expect_false(any(ob$is_open[ob$cluster_id %in% c(s$a, s$b, s$old, s$c2)]))

  d <- episodic_app_institutions(s$con, asof = as.Date("2025-06-30"))
  home1 <- d$institutions[d$institutions$institution_id == s$homes[1], ]
  expect_equal(home1$n_12m, 2L)
  expect_equal(home1$n_total, 3L)
  expect_equal(home1$n_open, 0L)
  expect_equal(home1$n_type, 3L)
  hospital <- d$institutions[d$institutions$institution_id == s$institution_id, ]
  expect_equal(hospital$n_open, 1L)
  # Opens on the institution with an open outbreak.
  expect_equal(episodic_in_default(d), s$institution_id)
})

test_that("an outbreak reopened by new cases after its closure counts as open", {
  s <- institution_setup()
  on.exit(DBI::dbDisconnect(s$con))
  DBI::dbExecute(s$con, "UPDATE episodic_cluster SET changed_since_assessment = 1 WHERE cluster_id = ?", params = list(s$b))
  ob <- episodic_db_institution_outbreaks(s$con)
  expect_true(ob$is_open[ob$cluster_id == s$b])
})

test_that("the headline states the open outbreaks and the comparison, and nothing else", {
  s <- institution_setup()
  on.exit(DBI::dbDisconnect(s$con))
  d <- episodic_app_institutions(s$con, asof = as.Date("2025-06-30"))
  period <- episodic_in_period("all", NULL, d)
  m1 <- episodic_in_model(s$con, s$homes[1], d, period, lang = "en")
  h <- episodic_in_headline(m1, "en")
  expect_equal(as.character(h$open), "No outbreak open.")
  expect_equal(h$peers, "2 outbreaks in the past 12 months, the most of the 3 long-term care institutions.")
  m3 <- episodic_in_model(s$con, s$homes[3], d, period, lang = "en")
  expect_equal(
    episodic_in_headline(m3, "en")$peers,
    "0 outbreaks in the past 12 months; the 3 long-term care institutions had a median of 1."
  )
  # Tied with the highest.
  institution_outbreak(s$con, s$homes[2], "Norovirus", "pathogen_institution", "2025-06-01", "2025-06-03", 3, s$run_id)
  d <- episodic_app_institutions(s$con, asof = as.Date("2025-06-30"))
  m2 <- episodic_in_model(s$con, s$homes[2], d, period, lang = "en")
  expect_match(episodic_in_headline(m2, "en")$peers, "as many as the most of the 3")
  expect_match(as.character(episodic_in_headline(m2, "en")$open), "^One outbreak open: <span[^>]+data-episodic-outbreak")
  # Fewer than three of a kind: no comparison at all.
  mh <- episodic_in_model(s$con, s$institution_id, d, period, lang = "en")
  expect_null(episodic_in_headline(mh, "en")$peers)
})

test_that("verdicts and rationales are the ones recorded in each dossier", {
  s <- institution_setup()
  on.exit(DBI::dbDisconnect(s$con))
  d <- episodic_app_institutions(s$con, asof = as.Date("2025-06-30"))
  m <- episodic_in_model(s$con, s$homes[1], d, episodic_in_period("all", NULL, d), lang = "en")
  a <- m$outbreaks[m$outbreaks$cluster_id == s$a, ]
  expect_equal(a$verdict, "confirmed_epidemic")
  expect_equal(a$rationale, "Two wings, same week.")
  expect_equal(a$assessor, "Test Epidemiologist")
  expect_true(is.na(m$outbreaks$verdict[m$outbreaks$cluster_id == s$b]))
  side <- as.character(htmltools::renderTags(episodic_ui_in_side(m, "en"))$html)
  expect_match(side, "Confirmed outbreak")
  expect_match(side, "Two wings, same week.", fixed = TRUE)
  expect_match(side, "2, closed without a verdict")
})

test_that("the period limits the outbreaks shown, not the institution's own totals", {
  s <- institution_setup()
  on.exit(DBI::dbDisconnect(s$con))
  d <- episodic_app_institutions(s$con, asof = as.Date("2025-06-30"))
  all <- episodic_in_model(s$con, s$homes[1], d, episodic_in_period("all", NULL, d), lang = "en")
  year <- episodic_in_model(s$con, s$homes[1], d, episodic_in_period("12m", NULL, d), lang = "en")
  custom <- episodic_in_model(
    s$con, s$homes[1], d,
    episodic_in_period("custom", list(from = "2025-04-15", to = "2025-06-30"), d),
    lang = "en"
  )
  expect_equal(nrow(all$outbreaks), 3L)
  expect_equal(nrow(year$outbreaks), 2L)
  expect_equal(custom$outbreaks$cluster_id, s$b)
  expect_equal(nrow(custom$all_outbreaks), 3L)
  # A range that makes no sense falls back to the whole history.
  expect_equal(episodic_in_period("custom", list(from = "2025-06-30", to = "2025-01-01"), d)$kind, "all")
})

test_that("positives come from the run's summary, per pathogen, over complete months", {
  s <- institution_setup()
  on.exit(DBI::dbDisconnect(s$con))
  episodic_view_cache_run(s$con, s$run_id, "2025-02-20", episodic_geography_config(episodic_test_config()))
  d <- episodic_app_institutions(s$con, asof = as.Date("2025-02-20"))
  m <- episodic_in_model(s$con, s$institution_id, d, episodic_in_period("all", NULL, d), lang = "en")
  expect_equal(m$positives$pathogen, "Norovirus")
  expect_equal(m$positives$n, 6)
  # The six cases are from January 2025: inside the twelve complete
  # months before February 2025.
  expect_equal(m$positives_years[1], 6)
  windows <- episodic_in_year_windows(as.Date("2025-02-20"))
  expect_equal(windows[[1]], as.Date(c("2024-02-01", "2025-01-01")))
  expect_equal(windows[[2]], as.Date(c("2023-02-01", "2024-01-01")))
  hospital <- d$institutions[d$institutions$institution_id == s$institution_id, ]
  expect_equal(sum(hospital$spark[[1]]), 6)
})

test_that("every pane renders in every language, with links, italics and no placeholder left", {
  s <- institution_setup()
  on.exit(DBI::dbDisconnect(s$con))
  episodic_view_cache_run(s$con, s$run_id, "2025-06-30", episodic_geography_config(episodic_test_config()))
  d <- episodic_app_institutions(s$con, asof = as.Date("2025-06-30"))
  for (lang in c("en", "nl", "de", "fr", "es", "zh", "hi", "ar")) {
    m <- episodic_in_model(s$con, s$homes[1], d, episodic_in_period("all", NULL, d), lang = lang)
    html <- as.character(htmltools::renderTags(shiny::tagList(
      episodic_ui_in_rail(d, lang),
      episodic_ui_in_main(m, lang),
      episodic_ui_in_side(m, lang)
    ))$html)
    expect_no_match(html, "\\{[a-z_]+\\}")
    expect_no_match(html, "\u0001", fixed = TRUE)
    # Every dot on the timeline opens its outbreak.
    dots <- regmatches(html, gregexpr('<circle class="episodic-in-dot[^>]*>', html))[[1]]
    expect_length(dots, 3)
    expect_true(all(grepl("data-episodic-outbreak=\"[0-9]+\"", dots)))
    expect_match(html, "<i>C. difficile</i>", fixed = TRUE)
    expect_no_match(html, "<i>Norovirus</i>", fixed = TRUE)
  }
})

test_that("one sentence filled for many rows agrees with filling it row by row", {
  rows <- episodic_in_tr_vec(
    "in.rail.since",
    count = c("3 outbreaks", "1 outbreak"),
    year = c("2022", "2023"),
    lang = "en"
  )
  expect_equal(rows, c(
    episodic_tr("in.rail.since", count = "3 outbreaks", year = "2022", lang = "en"),
    episodic_tr("in.rail.since", count = "1 outbreak", year = "2023", lang = "en")
  ))
  # A language that puts the placeholders the other way round.
  expect_equal(
    episodic_in_tr_vec("in.rail.since", count = "3", year = "2022", lang = "zh"),
    episodic_tr("in.rail.since", count = "3", year = "2022", lang = "zh")
  )
  expect_equal(
    episodic_ui_in_spans(as.Date("2025-12-22"), as.Date("2026-01-05"), "en"),
    "22 Dec 2025 to 5 Jan 2026"
  )
})

test_that("the peers chart keeps a crowded bin as distinct dots", {
  peers <- data.frame(institution_id = 1:42, n_12m = c(rep(0L, 40), 1L, 1L), display_name = paste("Home", 1:42))
  m <- list(peers = peers, institution = list(institution_id = 42L, institution_type = "ltc_institution", n_beds = NA))
  html <- as.character(episodic_ui_in_peers_card(m, "en"))
  circles <- regmatches(html, gregexpr('cx="[0-9.]+" cy="[0-9.]+" r="[0-9.]+"', html))[[1]]
  expect_length(circles, 42)
  num <- function(attr) as.numeric(sub(paste0('.*', attr, '="([0-9.]+)".*'), "\\1", circles))
  x <- num("cx")
  y <- num("cy")
  r <- num("r")
  d <- as.matrix(stats::dist(cbind(x, y)))
  diag(d) <- Inf
  expect_gte(min(d), 2 * max(r))
  expect_true(all(x - r >= 0 & x + r <= 220 & y - r >= 0))
})
