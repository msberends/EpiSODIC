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


# What a run does with pathogen names: holds the cases of a name nobody
# has decided on, refuses a first run while any is held, takes them in once
# an admin decides, and moves cases on file when a name's pathogen changes.

pathogen_run_case <- function(source_key,
                              sample_date,
                              pathogen = "Norovirus",
                              patient_key = paste0("P-", source_key),
                              ward = "B4") {
  data.frame(
    source_key = source_key,
    lab_number = paste0("LAB-", source_key),
    patient_key = patient_key,
    sample_date = as.Date(sample_date),
    receipt_date = as.Date(sample_date),
    pathogen = pathogen,
    care_line = "second",
    institution_key = "HOSP-01",
    institution_display_name = "Hospital",
    institution_type = "hospital",
    municipality = NA_character_,
    ward = ward,
    specialism = "Interne",
    pc = "9711",
    sex = "F",
    age = 70L,
    stringsAsFactors = FALSE
  )
}

pathogen_run <- function(path, cases, run_date, ...) {
  suppressMessages(episodic_run_cron(
    cases = cases,
    db_path = path,
    run_date = as.Date(run_date),
    episodic_config_path = NA,
    pathogen_config_path = NA,
    ...
  ))
}

pathogen_run_admin <- function(path) {
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  episodic_db_app_user_insert(con, "admin1", "Admin One", "a@example.org", "hash", is_admin = TRUE)
}

test_that("a first run with a held name is refused, and still records the name and its cases", {
  path <- episodic_test_db_path()
  cases <- rbind(
    pathogen_run_case("K1", "2025-01-02"),
    pathogen_run_case("K2", "2025-01-03", pathogen = "Mazelenvirus IgM")
  )
  expect_error(pathogen_run(path, cases, "2025-01-10"), "first run on this database")
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM episodic_case")$n, 0)
  held <- DBI::dbGetQuery(con, "SELECT source_key, name_key FROM episodic_case_held")
  expect_equal(held$source_key, "K2")
  names <- episodic_pathogen_names_read(con)
  expect_equal(names$status[names$name_key == "mazelenvirus igm"], "held")
  expect_equal(names$suggestion[names$name_key == "mazelenvirus igm"], "Measles virus")
  expect_equal(names$n_held[names$name_key == "mazelenvirus igm"], 1L)
  run <- DBI::dbGetQuery(con, "SELECT status, error_text FROM episodic_detection_run")
  expect_equal(run$status, "failed")
})

test_that("a decision releases the held cases into the next run, counted under the decided pathogen", {
  path <- episodic_test_db_path()
  admin <- pathogen_run_admin(path)
  cases <- rbind(
    pathogen_run_case("K1", "2025-01-02"),
    pathogen_run_case("K2", "2025-01-03", pathogen = "Mazelenvirus IgM")
  )
  expect_error(pathogen_run(path, cases, "2025-01-10"), "first run")
  episodic_pathogen_decide(path, name = "Mazelenvirus IgM", pathogen = "V_MEV", username = "admin1")
  # The next batch need not carry the held row again: it is taken from
  # the holding table.
  pathogen_run(path, cases[1, ], "2025-01-10")
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  stored <- DBI::dbGetQuery(
    con,
    "SELECT source_key, pathogen, pathogen_id, pathogen_reported FROM episodic_case ORDER BY source_key"
  )
  expect_equal(stored$source_key, c("K1", "K2"))
  expect_equal(stored$pathogen, c("Norovirus", "Measles virus"))
  expect_equal(stored$pathogen_id, c("V_NORO", "V_MEV"))
  expect_equal(stored$pathogen_reported, c("Norovirus", "Mazelenvirus IgM"))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM episodic_case_held")$n, 0)
  run <- episodic_db_latest_run(con)
  expect_equal(run$status, "success")
  expect_equal(as.integer(run$n_cases_released), 1L)
  expect_equal(as.integer(run$n_cases_held), 0L)
})

test_that("a held name on a later run leaves the run partial, with its cases counted as held", {
  path <- episodic_test_db_path()
  pathogen_run(path, pathogen_run_case("K1", "2025-01-02"), "2025-01-10")
  pathogen_run(
    path,
    rbind(
      pathogen_run_case("K2", "2025-01-12"),
      pathogen_run_case("K3", "2025-01-12", pathogen = "Some local bug"),
      pathogen_run_case("K4", "2025-01-13", pathogen = "Some local bug")
    ),
    "2025-01-14"
  )
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  run <- episodic_db_latest_run(con)
  expect_equal(run$status, "partial")
  expect_equal(as.integer(run$n_cases_held), 2L)
  expect_equal(as.integer(run$n_cases_inserted), 1L)
})

test_that("a row delivered again while held is held as delivered last, and not taken in twice", {
  path <- episodic_test_db_path()
  admin <- pathogen_run_admin(path)
  pathogen_run(path, pathogen_run_case("K1", "2025-01-02"), "2025-01-10")
  odd <- pathogen_run_case("K2", "2025-01-11", pathogen = "Some local bug")
  pathogen_run(path, odd, "2025-01-12")
  odd$ward <- "C7"
  pathogen_run(path, odd, "2025-01-13")
  episodic_pathogen_add(path, name = "Local bug", username = "admin1")
  episodic_pathogen_decide(path, name = "Some local bug", pathogen = "Local bug", username = "admin1")
  # The same row once more, in the batch of the run that releases it.
  pathogen_run(path, odd, "2025-01-14")
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  stored <- DBI::dbGetQuery(con, "SELECT ward, pathogen FROM episodic_case WHERE source_key = 'K2'")
  expect_equal(nrow(stored), 1)
  expect_equal(stored$ward, "C7")
  expect_equal(stored$pathogen, "Local bug")
})

test_that("cases of a name decided not to be a pathogen are dropped, held or delivered", {
  path <- episodic_test_db_path()
  admin <- pathogen_run_admin(path)
  pathogen_run(path, pathogen_run_case("K1", "2025-01-02"), "2025-01-10")
  pathogen_run(path, pathogen_run_case("K2", "2025-01-11", pathogen = "Geen groei"), "2025-01-12")
  episodic_pathogen_decide(path, name = "Geen groei", decision = "not_pathogen", username = "admin1")
  pathogen_run(path, pathogen_run_case("K3", "2025-01-13", pathogen = "Geen groei"), "2025-01-14")
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  expect_equal(DBI::dbGetQuery(con, "SELECT source_key FROM episodic_case")$source_key, "K1")
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM episodic_case_held")$n, 0)
  run <- episodic_db_latest_run(con)
  expect_equal(run$status, "success")
  expect_equal(as.integer(run$n_cases_excluded), 2L)
})

test_that("a name whose cases are counted cannot be made not a pathogen, but can be counted as another", {
  path <- episodic_test_db_path()
  admin <- pathogen_run_admin(path)
  pathogen_run(path, pathogen_run_case("K1", "2025-01-02", pathogen = "MRSA"), "2025-01-10")
  expect_error(
    episodic_pathogen_decide(path, name = "MRSA", decision = "not_pathogen", username = "admin1"),
    "already counted"
  )
  episodic_pathogen_decide(path, name = "MRSA", pathogen = "Staphylococcus aureus", username = "admin1")
  pathogen_run(path, pathogen_run_case("K2", "2025-01-11"), "2025-01-12")
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  moved <- DBI::dbGetQuery(con, "SELECT pathogen, pathogen_id FROM episodic_case WHERE source_key = 'K1'")
  expect_equal(moved$pathogen, "Staphylococcus aureus")
  expect_equal(moved$pathogen_id, "B_STPHY_AURS")
})

test_that("cases on file under a former name are carried over, streams and all, to the current one", {
  path <- episodic_test_db_path()
  pathogen_run(path, pathogen_run_case("K1", "2025-01-02"), "2025-01-10")
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  # A case stored as an earlier AMR would have stored it: under the
  # record that is now a synonym.
  DBI::dbExecute(
    con,
    "UPDATE episodic_case SET pathogen = 'Candida auris', pathogen_id = 'F_CANDD_AURS',
            pathogen_reported = 'Candida auris'"
  )
  DBI::dbExecute(con, "UPDATE episodic_stream SET pathogen = 'Candida auris', pathogen_id = 'F_CANDD_AURS'")
  DBI::dbDisconnect(con)
  pathogen_run(path, pathogen_run_case("K2", "2025-01-11", pathogen = "Norovirus"), "2025-01-12")
  con <- episodic_db_connect(path)
  stored <- DBI::dbGetQuery(con, "SELECT pathogen, pathogen_id FROM episodic_case WHERE source_key = 'K1'")
  expect_equal(stored$pathogen, "Candidozyma auris")
  expect_equal(stored$pathogen_id, "F_CNDDZ_AURS")
  streams <- DBI::dbGetQuery(con, "SELECT * FROM episodic_stream WHERE pathogen = 'Candidozyma auris'")
  expect_gt(nrow(streams), 0)
  for (i in seq_len(nrow(streams))) {
    expect_equal(
      streams$stream_key[i],
      episodic_stream_key(
        streams$level[i], "F_CNDDZ_AURS", streams$care_line[i],
        streams$region_code[i], streams$institution_id[i], streams$ward[i]
      )
    )
  }
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM episodic_stream WHERE pathogen = 'Candida auris'")$n, 0)
})

test_that("a former name whose current name has cases of its own is not merged, and the run says so", {
  path <- episodic_test_db_path()
  pathogen_run(
    path,
    rbind(
      pathogen_run_case("K1", "2025-01-02", pathogen = "Candidozyma auris"),
      pathogen_run_case("K2", "2025-01-03", pathogen = "Norovirus")
    ),
    "2025-01-10"
  )
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(
    con,
    "UPDATE episodic_case SET pathogen = 'Candida auris', pathogen_id = 'F_CANDD_AURS',
            pathogen_reported = 'Candida auris'
      WHERE source_key = 'K2'"
  )
  DBI::dbDisconnect(con)
  pathogen_run(path, pathogen_run_case("K3", "2025-01-11"), "2025-01-12")
  con <- episodic_db_connect(path)
  expect_equal(
    DBI::dbGetQuery(con, "SELECT pathogen_id FROM episodic_case WHERE source_key = 'K2'")$pathogen_id,
    "F_CANDD_AURS"
  )
  expect_equal(episodic_db_latest_run(con)$status, "partial")
  flags <- DBI::dbGetQuery(con, "SELECT flag FROM episodic_pathogen_name WHERE pathogen_id = 'F_CNDDZ_AURS'")$flag
  expect_true(all(flags == "taxonomic_merge"))
})

test_that("a denominator row whose pathogen name does not resolve is skipped and counted", {
  path <- episodic_test_db_path()
  denominators <- data.frame(
    pathogen = c("Norovirus", "Some local bug"),
    sample_date = as.Date("2025-01-02"),
    care_line = "second",
    area_code = NA_character_,
    n_tests = c(10L, 4L)
  )
  pathogen_run(path, pathogen_run_case("K1", "2025-01-02"), "2025-01-10", denominators = denominators)
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  expect_equal(DBI::dbGetQuery(con, "SELECT pathogen FROM episodic_denominator")$pathogen, "Norovirus")
  run <- episodic_db_latest_run(con)
  expect_equal(as.integer(run$n_denominators_skipped), 1L)
  expect_equal(run$status, "partial")
})

test_that("a case taken in late keeps its window reportable, however old the window", {
  windows <- list(
    list(first_day = as.Date("2025-01-01"), last_day = as.Date("2025-01-05"), n_cases = 3),
    list(first_day = as.Date("2025-03-01"), last_day = as.Date("2025-03-05"), n_cases = 3)
  )
  cutoff <- as.Date("2025-02-01")
  expect_length(episodic_detector_windows_within(windows, cutoff), 1)
  expect_length(
    episodic_detector_windows_within(windows, cutoff, late = as.Date("2025-01-03")),
    2
  )
  expect_length(
    episodic_detector_windows_within(windows, cutoff, late = as.Date("2024-12-01")),
    1
  )
})

test_that("a stream an admin's decision brought an old case into is tested back to that case's week", {
  cases <- data.frame(
    source_key = c("K1", "K2"),
    sample_date = as.Date(c("2025-01-06", "2025-03-03"))
  )
  run_date <- as.Date("2025-03-12")
  expect_equal(episodic_farrington_weeks_late(cases, character(0), run_date, 1L), 1L)
  weeks <- episodic_farrington_weeks_late(cases, "K1", run_date, 1L)
  last <- episodic_last_complete_week_start(run_date)
  expect_equal(weeks, as.integer((last - episodic_week_start(as.Date("2025-01-06"))) / 7) + 1L)
  expect_error(
    episodic_farrington_weeks_late(cases["sample_date"], "K1", run_date, 1L),
    "source_key"
  )
})

test_that("a rare-trigger case a decision brought in is reported though it is older than the lookback", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  institution_id <- episodic_test_institution(con, "HOSP-01")
  cases <- data.frame(
    case_id = 1:2,
    source_key = c("K1", "K2"),
    pathogen = "Measles virus",
    pathogen_id = "V_MEV",
    institution_id = institution_id,
    sample_date = c("2025-01-02", "2025-01-03"),
    stringsAsFactors = FALSE
  )
  config <- list(rare_trigger = list(
    enabled = TRUE, pathogens = list("Measles virus"), min_cases = 1L, lookback_days = 30L
  ))
  run_date <- as.Date("2025-06-01")
  expect_equal(nrow(episodic_detect_rare_trigger(con, cases, config, run_date = run_date)), 0)
  found <- episodic_detect_rare_trigger(con, cases, config, run_date = run_date, decided = "K2")
  expect_equal(nrow(found), 1)
  expect_equal(as.character(found$first_day), "2025-01-03")
})

test_that("held cases released after the lookback has passed them still open their cluster", {
  path <- episodic_test_db_path()
  admin <- pathogen_run_admin(path)
  pathogen_run(path, pathogen_run_case("K1", "2025-01-02"), "2025-01-03")
  odd <- do.call(rbind, lapply(1:4, function(i) {
    pathogen_run_case(paste0("M", i), as.Date("2025-01-10") + i, pathogen = "Mazelenvirus IgM")
  }))
  pathogen_run(path, odd, "2025-01-20")
  episodic_pathogen_decide(path, name = "Mazelenvirus IgM", pathogen = "V_MEV", username = "admin1")
  # Months later, far behind every lookback window.
  pathogen_run(path, pathogen_run_case("K9", "2025-07-01"), "2025-07-02")
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  measles <- DBI::dbGetQuery(
    con,
    "SELECT c.cluster_id FROM episodic_cluster c
       JOIN episodic_stream s ON s.stream_id = c.stream_id
      WHERE s.pathogen = 'Measles virus'"
  )
  expect_gt(nrow(measles), 0)
})

test_that("a run tells of a held name once, on the run that first holds it, and urgently for a possible rare pathogen", {
  config <- episodic_test_config()
  config$notifications <- list(
    enabled = TRUE,
    triggers = list(pathogen_names = TRUE),
    channels = list(ntfy = list(enabled = TRUE, server = "x", topic = "y"))
  )
  sent <- list()
  local_mocked_bindings(
    episodic_notify_dispatch = function(channels, message) {
      sent[[length(sent) + 1]] <<- message
      invisible(NULL)
    }
  )
  held <- data.frame(
    reported = "Mazelenvirus IgM", n_held = 2L, suggestion_id = "V_MEV", urgent = TRUE
  )
  notify <- function(result) episodic_notify(NULL, config, result, 1L, as.Date("2026-11-10"), "host")
  notify(list(status = "partial", n_signals_new = 0L, new_held_names = held[0, ]))
  expect_length(sent, 0)
  notify(list(status = "failed", n_signals_new = 0L, new_held_names = held))
  expect_length(sent, 0)
  notify(list(status = "partial", n_signals_new = 0L, new_held_names = held))
  expect_length(sent, 1)
  expect_equal(sent[[1]]$title, "EpiSODIC: 1 pathogen name awaiting a decision, possibly a rare pathogen")
  expect_match(sent[[1]]$plain, "Mazelenvirus IgM: 2 cases; perhaps Measles virus", fixed = TRUE)
  config$notifications$triggers$pathogen_names <- FALSE
  notify(list(status = "partial", n_signals_new = 0L, new_held_names = held))
  expect_length(sent, 1)
})

test_that("the run's result carries only the held names it saw first", {
  path <- episodic_test_db_path()
  pathogen_run(path, pathogen_run_case("K1", "2025-01-02"), "2025-01-03")
  captured <- NULL
  local_mocked_bindings(episodic_notify = function(con, config, result, ...) {
    captured <<- result
    invisible(NULL)
  })
  pathogen_run(path, pathogen_run_case("K2", "2025-01-04", pathogen = "Some local bug"), "2025-01-05")
  expect_equal(captured$new_held_names$reported, "Some local bug")
  pathogen_run(path, pathogen_run_case("K3", "2025-01-06", pathogen = "Some local bug"), "2025-01-07")
  expect_equal(nrow(captured$new_held_names), 0)
})

test_that("every stream a run creates is keyed on its pathogen's id, never on its name", {
  path <- episodic_test_db_path()
  pathogen_run(path, rbind(
    pathogen_run_case("K1", "2025-01-02"),
    pathogen_run_case("K2", "2025-01-03", pathogen = "MRSA")
  ), "2025-01-10")
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  streams <- DBI::dbGetQuery(con, "SELECT * FROM episodic_stream")
  # MRSA counts towards Staphylococcus aureus too, which gets streams.
  expect_setequal(unique(streams$pathogen_id), c("V_NORO", "G_MRSA", "B_STPHY_AURS"))
  for (i in seq_len(nrow(streams))) {
    expect_equal(
      streams$stream_key[i],
      episodic_stream_key(
        streams$level[i], streams$pathogen_id[i], streams$care_line[i],
        streams$region_code[i], streams$institution_id[i], streams$ward[i]
      )
    )
  }
})

test_that("a stream key needs a pathogen id", {
  expect_error(episodic_stream_key("pathogen_region", NA), "pathogen id")
  expect_error(episodic_stream_key("pathogen_region", ""), "pathogen id")
})
