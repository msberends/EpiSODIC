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

# The scripts of the external validation (inst/validation), which the
# guideline vignette("external-validation") describes. The full procedure,
# with more data, is rehearsed by data-raw/external_validation/rehearsal.R.

ev <- new.env(parent = asNamespace("EpiSODIC"))
for (script in c("site.R", "analysis.R")) {
  sys.source(system.file("validation", script, package = "EpiSODIC"), envir = ev)
}

test_that("the listed pathogens are known, and laboratories' names lead to them", {
  listed <- ev$ev_pathogens()
  own <- ev$ev_match_names(listed$pathogen, rep(NA_character_, nrow(listed)))
  expect_identical(own$listed, listed$pathogen)
  expect_identical(own$counted_as, listed$pathogen)

  names <- ev$ev_match_names(
    c(
      "Legionella pneumophila", "Giardia intestinalis", "Mycobacterium tuberculosis", "Norovirus GII",
      "Klebsiella pneumoniae", "Klebsiella pneumoniae", "Staphylococcus aureus", "CPE", "No growth"
    ),
    c(NA, NA, NA, NA, "NDM", NA, "mecA", NA, NA)
  )
  expect_identical(names$listed, c(
    "Legionella", "Giardia lamblia", "Mycobacterium tuberculosis complex", "Norovirus",
    "Carbapenemase-producing Enterobacterales", NA, "MRSA", "Carbapenemase-producing Enterobacterales", NA
  ))
  # A species gets the listed name, and so its settings; a case EpiSODIC
  # already counts towards the listed pathogen stays as delivered.
  expect_identical(names$counted_as[1:5], c(
    "Legionella", "Giardia lamblia", "Mycobacterium tuberculosis complex", "Norovirus GII", "Klebsiella pneumoniae"
  ))
  expect_identical(names$recognised, c(rep(TRUE, 8), FALSE))
})

test_that("entries are one event only when the larger is mostly the other", {
  home <- paste0("a", 1:5)
  expect_identical(ev$ev_events(list(home, c(home, "b1"), c(home, paste0("c", 1:20)), "d1")), c(1L, 1L, 2L, 3L))
  expect_identical(ev$ev_events(list()), integer(0))
})

filed <- function(verdict_a, verdict_b = NA_character_, site = "one") {
  n <- length(verdict_a)
  list(
    outbreaks = data.frame(
      site = site, id = seq_len(n), event = seq_len(n), pathogen_group = "respiratory", pathogen = "RSV",
      kind = "outbreak", level = "ward", farrington = FALSE, same_place = TRUE, cusum = FALSE, mem = FALSE,
      rare_trigger = FALSE, n_cases_first_shown = 3L, n_cases = 4L, duration_days = 9L, days_to_detection = 6L,
      weeks_open = 2L, priority_score = 50, verdict_a = verdict_a, verdict_b = verdict_b, stringsAsFactors = FALSE
    ),
    about = data.frame(site = site, n_runs = "52", stringsAsFactors = FALSE)
  )
}
measure <- function(analysis, name, group = "all") {
  unlist(analysis[analysis$measure == name & analysis$group == group, c("x", "n", "estimate")])
}

test_that("precision counts what was assessed, and a rate needs everything assessed", {
  results <- filed(c("confirmed_epidemic", "possible_epidemic", "cluster_not_yet", "artefact"))
  results$outbreaks$event <- c(1L, 1L, 2L, 3L)
  analysis <- ev$ev_analyse(results)
  expect_equal(measure(analysis, "precision"), c(x = 2, n = 4, estimate = 0.5))
  expect_equal(measure(analysis, "precision", "each event counted once"), c(x = 1, n = 3, estimate = 1 / 3))
  expect_equal(measure(analysis, "precision", "without 'not yet an outbreak'"), c(x = 2, n = 3, estimate = 2 / 3))
  expect_equal(measure(analysis, "false alarms per 100 weekly runs"), c(x = 2, n = 52, estimate = 200 / 52))

  results$outbreaks$verdict_a[4] <- "not_assessed"
  analysis <- ev$ev_analyse(results)
  expect_equal(measure(analysis, "precision"), c(x = 2, n = 3, estimate = 2 / 3))
  expect_true(is.na(measure(analysis, "false alarms per 100 weekly runs")[["estimate"]]))
})

test_that("agreement is corrected for chance", {
  says <- function(yes, no) c(rep("confirmed_epidemic", yes), rep("artefact", no))
  kappa <- ev$ev_kappa(says(50, 50) == "confirmed_epidemic", c(says(40, 10), says(5, 45)) == "confirmed_epidemic")
  expect_equal(kappa[1], 0.7)
  expect_true(kappa[2] < 0.7 && kappa[3] > 0.7)
  # Two assessors who say yes to everything leave nothing to correct for.
  expect_true(all(is.na(ev$ev_kappa(rep(TRUE, 9), rep(TRUE, 9)))))
})

test_that("a site's data go through the whole procedure, and nothing personal is filed", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  period <- ev$ev_period("2025-06-02", "2026-02-15", "2026-02-22", warmup_weeks = 1)
  cases <- episodic_simulate_cases(
    n_rows = 1500, n_outbreaks = 50, start_date = period$data_from, end_date = period$last_run,
    pathogens = "Norovirus", seed = 1904
  )
  cases$outbreak_id <- NULL
  cases$result_date <- cases$sample_date + 1
  cases$pathogen[1:3] <- "No growth"

  expect_error(suppressMessages(ev$ev_prepare(cases, period = period)), class = "ev_names")
  data <- ev$ev_prepare(cases, period = period, names_reviewed = TRUE)
  expect_equal(nrow(data$cases), 1497)
  worklist <- suppressMessages(ev$ev_replay(data, dir))
  expect_gt(nrow(worklist), 0)
  # Finished already: a second call has no run left to do.
  expect_message(ev$ev_replay(data, dir), "0 of 3")

  db_path <- ev$ev_add_assessor(dir, "A", "a", "Assessor A", "a@example.org", "a-temporary-password")
  con <- episodic_db_connect(db_path)
  for (id in worklist$cluster_id) {
    episodic_app_submit_assessment(con, id, 1L, "confirmed_epidemic", "Mrs Example, ward 3")
  }
  DBI::dbDisconnect(con)
  out <- suppressMessages(ev$ev_file_results(dir, "one"))
  text <- unlist(lapply(list.files(out, full.names = TRUE), readLines))
  expect_false(any(grepl("Example|ward 3", text)))
  expect_false(any(grepl("[0-9]{4}-[0-9]{2}-[0-9]{2}", readLines(file.path(out, "outbreaks.csv")))))

  results <- ev$ev_read_results(out)
  expect_equal(measure(ev$ev_analyse(results), "precision")[["n"]], nrow(worklist))
  expect_true(all(is.na(results$outbreaks$verdict_b)))

  # A file that holds anything it may not is refused.
  spoiled <- utils::read.csv(file.path(out, "outbreaks.csv"), stringsAsFactors = FALSE)
  spoiled$pathogen[1] <- "Mrs Example"
  utils::write.csv(spoiled, file.path(out, "outbreaks.csv"), row.names = FALSE, na = "")
  expect_error(ev$ev_read_results(out), "column `pathogen`")
})
