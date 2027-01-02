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

# The Outbreaks screen: what it reads in one pass (R/app_outbreak_view.R)
# and the HTML and chart values it builds from that (R/app_outbreak_ui.R,
# R/app_outbreak_assess.R).

test_that("short names come from the AMR package for bacteria and from the catalogue otherwise", {
  expect_identical(
    episodic_ov_short_name(c(
      "Clostridioides difficile",
      "Human respiratory syncytial virus",
      "Human metapneumovirus",
      "Human parainfluenza virus 3",
      "Methicillin-resistant Staphylococcus aureus",
      "Norovirus"
    )),
    c("C. difficile", "RSV", "hMPV", "PIV-3", "MRSA", "Norovirus")
  )
  # Asked twice, answered the same: the second answer is the cached one.
  expect_identical(episodic_ov_short_name("Human respiratory syncytial virus"), "RSV")
})

test_that("an abbreviated species is italicised, a short name of a virus is not", {
  expect_identical(as.character(episodic_ov_taxon("C. difficile")), "<em>C. difficile</em>")
  expect_false(grepl("<em>", as.character(episodic_ov_taxon("RSV")), fixed = TRUE))
})

test_that("the model of an outbreak holds its cases, detection, ages and rank", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  open <- episodic_app_open_clusters(s$con, lang = "en")
  m <- episodic_ov_model(s$con, s$cluster_id, open = open, lang = "en")

  expect_identical(m$n_cases, 6L)
  expect_identical(m$n_patients, 6L)
  expect_identical(m$level, "pathogen_ward")
  expect_identical(m$ward, "B4")
  expect_identical(m$detectors, "same_place")
  expect_identical(nrow(m$detections), 1L)
  expect_setequal(m$ages, c(82, 79, 88, 45, 30, 76))
  expect_identical(m$rank, 1L)
  expect_identical(m$n_open, 1L)
  expect_identical(m$running_days, 4L)
  # No run has summarised it yet, so nothing around it is claimed.
  expect_null(m$scope)
})

test_that("the headline states the cases, the place, the span and the expected count", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  m <- episodic_ov_model(s$con, s$cluster_id, open = episodic_app_open_clusters(s$con, lang = "en"), lang = "en")
  text <- episodic_ov_headline_text(m, lang = "en")
  expect_match(text, "6 cases in one ward (B4) over 4 days, against 0.8 expected.", fixed = TRUE)
})

test_that("the rail lists each open outbreak with an eight-week spark and its short name", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  rail <- episodic_ov_rail_data(s$con, episodic_app_open_clusters(s$con, lang = "en"))
  expect_identical(rail$cluster_id, s$cluster_id)
  expect_length(rail$spark[[1]], 8L)
  expect_identical(rail$short, "Norovirus")

  html <- as.character(episodic_ui_ov_rail(rail, lang = "en", current_user = NULL))
  expect_match(html, sprintf('data-cluster-id="%s"', s$cluster_id), fixed = TRUE)
  # Bulk selection is for an assessor: no checkbox for a reader
  # who is not signed in.
  expect_false(grepl("episodic-rail-select", html, fixed = TRUE))
  expect_false(grepl("data-ov-bulk-switch", html, fixed = TRUE))
})

test_that("the main pane carries the chart values the browser draws from", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  m <- episodic_ov_model(s$con, s$cluster_id, open = episodic_app_open_clusters(s$con, lang = "en"), lang = "en")
  html <- as.character(episodic_ui_ov_main(m, lang = "en"))
  expect_match(html, 'data-ov-chart="curve"', fixed = TRUE)
  json <- regmatches(html, regexpr("(?s)<script type=\"application/json\" class=\"episodic-ov-data\">.*?</script>", html, perl = TRUE))
  expect_length(json, 1L)
  data <- jsonlite::fromJSON(sub("(?s)^<script[^>]*>(.*)</script>$", "\\1", json, perl = TRUE))
  expect_identical(nrow(data$cases), 6L)
  expect_true(all(data$cases$self == 1L))
  expect_identical(data$detections$k, "same_place")
})

test_that("a run's summaries put the outbreak's cases in its scope", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  episodic_view_cache_run(s$con, s$run_id, "2025-01-20", episodic_geography_config(episodic_test_config()))
  m <- episodic_ov_model(s$con, s$cluster_id, open = episodic_app_open_clusters(s$con, lang = "en"), lang = "en")
  expect_false(is.null(m$scope))
  expect_identical(sum(m$scope$cases$self), 6L)
})

test_that("the assessment pane offers the five classifications to an assessor only", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  m <- episodic_ov_model(s$con, s$cluster_id, open = episodic_app_open_clusters(s$con, lang = "en"), lang = "en")
  rec <- episodic_ov_record(s$con, m, plugins = list(), lang = "en")
  can <- as.character(episodic_ui_ov_assessment(m, rec, can_assess = TRUE, lang = "en"))
  cannot <- as.character(episodic_ui_ov_assessment(m, rec, can_assess = FALSE, lang = "en"))
  verdicts <- function(html) lengths(regmatches(html, gregexpr("data-ov-verdict=", html, fixed = TRUE)))
  expect_identical(verdicts(can), 5L)
  expect_identical(verdicts(cannot), 0L)
})

test_that("the suggested phrases describe the outbreak in words", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  m <- episodic_ov_model(s$con, s$cluster_id, open = episodic_app_open_clusters(s$con, lang = "nl"), lang = "nl")
  sug <- episodic_ov_suggestions(m, lang = "nl")
  expect_true(any(grepl("keer het verwachte aantal", sug, fixed = TRUE)))
  expect_true(any(grepl("casussen bij", sug, fixed = TRUE)))
  expect_false(any(grepl("[0-9]x", sug)))
})

test_that("each reason names only classifications that exist and suits the ones it names", {
  for (kind in c("outbreak", "epidemic")) {
    reasons <- episodic_ov_reasons(kind, lang = "en")
    expect_true(all(vapply(reasons, function(r) nzchar(r$text), logical(1))))
    named <- unlist(lapply(reasons, function(r) r$verdicts))
    expect_true(all(named %in% episodic_ov_verdicts))
  }
  no_link <- episodic_ov_reasons("outbreak", lang = "nl")[[1]]
  expect_identical(no_link$text, "geen epidemiologisch verband tussen de patiënten")
  expect_false(any(c("possible_epidemic", "confirmed_epidemic") %in% no_link$verdicts))
})

test_that("a reason for some classifications carries them for the pane to filter on", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  m <- episodic_ov_model(s$con, s$cluster_id, open = episodic_app_open_clusters(s$con, lang = "en"), lang = "en")
  html <- as.character(episodic_ui_ov_classify(m, "en"))
  expect_match(html, 'data-ov-suggest-for="expected_variation cluster_not_yet"', fixed = TRUE)
  expect_match(html, "data-ov-suggest=\"discussed with the ward or institution\"", fixed = TRUE)
  expect_no_match(html, 'data-ov-suggest="discussed with the ward or institution" data-ov-suggest-for', fixed = TRUE)
})

test_that("an outbreak without linked cases still renders every pane", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key("pathogen_region", "Norovirus", region_code = "R"),
    level = "pathogen_region",
    pathogen = "Norovirus",
    region_code = "R",
    observed_date = "2025-01-01",
    pathogen_id = test_pathogen_id("Norovirus")
  )
  run_id <- episodic_db_run_start(con, "host", "account")
  cluster_id <- episodic_db_cluster_insert(
    con,
    stream_id = stream_id,
    first_day = "2025-01-01",
    last_day = "2025-01-02",
    n_cases = 9,
    priority_score = 90,
    detector_agreement = 1,
    run_id = run_id
  )
  open <- episodic_app_open_clusters(con, lang = "en")
  m <- episodic_ov_model(con, cluster_id, open = open, lang = "en")
  expect_no_error(episodic_ui_ov_rail(episodic_ov_rail_data(con, open), lang = "en", current_user = NULL))
  expect_no_error(episodic_ui_ov_main(m, lang = "en"))
  expect_no_error(episodic_ui_ov_assessment(m, episodic_ov_record(con, m, plugins = list(), lang = "en"), can_assess = TRUE, lang = "en"))
})

test_that("closed outbreaks at the same place before this one are named, with their verdict", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  open <- episodic_app_open_clusters(s$con, lang = "en")
  m <- episodic_ov_model(s$con, s$cluster_id, open = open, lang = "en")
  # None yet: said in the strip of what is not available.
  expect_identical(nrow(m$earlier), 0L)
  expect_match(as.character(episodic_ui_ov_unavailable(m, "en")), "similar closed outbreaks (none)", fixed = TRUE)

  earlier <- function(first, last) {
    episodic_db_cluster_insert(
      s$con,
      stream_id = s$stream_id, first_day = first, last_day = last, n_cases = 3,
      expected = 0.5, excess = 2.5, ratio = 6, priority_score = 40,
      detector_agreement = 1, run_id = s$run_id
    )
  }
  older <- earlier("2024-03-01", "2024-03-09")
  newer <- earlier("2024-10-02", "2024-10-12")
  for (id in c(older, newer)) episodic_db_cluster_state_insert(s$con, id, "closed", "closure")
  user_id <- episodic_db_app_user_insert(s$con, "jdoe", "Jane Doe", "j@x.nl", "hash")
  episodic_db_assessment_event_insert(s$con, newer, user_id, verdict = "confirmed_epidemic")
  # Merged into another: never an outbreak of its own.
  merged <- earlier("2024-06-01", "2024-06-03")
  DBI::dbExecute(s$con, "UPDATE episodic_cluster SET merged_into = ? WHERE cluster_id = ?", params = list(newer, merged))

  open <- episodic_app_open_clusters(s$con, lang = "en")
  m <- episodic_ov_model(s$con, s$cluster_id, open = open, lang = "en")
  expect_identical(as.integer(m$earlier$cluster_id), as.integer(c(newer, older)))
  expect_identical(m$earlier$verdict, c("confirmed_epidemic", NA))
  text <- gsub("<[^>]+>", "", as.character(episodic_ui_ov_related(m, "en")))
  expect_match(text, "2 closed Norovirus outbreaks here before this one:", fixed = TRUE)
  expect_match(text, "ended Oct 2024 \u00b7 Confirmed outbreak", fixed = TRUE)
  expect_false(grepl("similar closed outbreaks", as.character(episodic_ui_ov_unavailable(m, "en")), fixed = TRUE))
  # Each is a link that opens it.
  html <- as.character(episodic_ui_ov_related(m, "en"))
  expect_match(html, sprintf('data-episodic-outbreak="%d"', newer), fixed = TRUE)
  expect_match(html, sprintf('data-episodic-outbreak="%d"', older), fixed = TRUE)
})

test_that("a sentence can carry links and an italic taxon, and stays escaped", {
  html <- as.character(episodic_tr_html(
    "ov.header.others_now",
    html = list(
      pathogen = episodic_ui_italicise_taxon("Clostridioides difficile"),
      refs = episodic_ui_cluster_links(c(36L, 14L), "outbreak", lang = "en")
    ),
    lang = "en"
  ))
  expect_match(html, "Other <i>Clostridioides difficile</i> outbreaks now: ", fixed = TRUE)
  expect_match(html, 'data-episodic-outbreak="36"', fixed = TRUE)
  expect_match(html, ">O-14</span>", fixed = TRUE)
  expect_match(html, "</span>, <span", fixed = TRUE)
})

test_that("runs in a row with the same detector and cases are one line of detections", {
  det <- data.frame(
    run_id = 1:5,
    run_date = format(as.Date("2026-12-13") + 0:4),
    detector = c("same_place", "same_place", "same_place", "same_place", "farrington"),
    n_cases = c(4L, 4L, 4L, 6L, 6L),
    stringsAsFactors = FALSE
  )
  m <- list(detections = det)
  rec <- list(events = data.frame(created_at = character(0)))
  html <- as.character(episodic_ui_ov_detections(m, rec, lang = "en"))
  steps <- regmatches(html, gregexpr('class="episodic-ov-step( episodic-ov-step-new)? ?"', html))[[1]]
  expect_length(steps, 3)
  expect_match(html, "13 Dec to 15 Dec", fixed = TRUE)
  expect_match(html, "3 runs", fixed = TRUE)
  expect_match(html, "6 cases, +2", fixed = TRUE)
})

test_that("an outbreak's case-free card gives the chance that it is over", {
  over <- function(p, status = "computed") {
    as.character(episodic_ui_ov_over(
      list(
        outbreak_end = list(status = status, values = data.frame(target_date = as.Date("2026-12-27") + seq_along(p) - 1L, probability = p)),
        outbreak_end_threshold = 0.95
      ),
      lang = "en"
    ))
  }
  expect_match(over(c(0.4, 0.8, 0.96)), "40% chance it is over; 95% on 29 Dec", fixed = TRUE)
  expect_match(over(c(0.4, 0.5)), "not before 28 Dec", fixed = TRUE)
  expect_match(over(0.999), "99% chance it is over<", fixed = TRUE)
  expect_length(over(0.5, "insufficient_data"), 0)
})
