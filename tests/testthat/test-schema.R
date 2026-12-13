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

test_that("episodic_db_create() builds every expected table", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  tables <- DBI::dbListTables(con)
  expect_true(all(
    c(
      "episodic_stream",
      "episodic_stream_mute",
      "episodic_detection_run",
      "episodic_institution",
      "episodic_institution_activity",
      "episodic_pathogen_config",
      "episodic_case",
      "episodic_detection",
      "episodic_cluster",
      "episodic_cluster_case",
      "episodic_assessment_event",
      "episodic_denominator",
      "episodic_cluster_state",
      "episodic_app_user",
      "episodic_app_user_event",
      "episodic_report_render",
      "episodic_report_subscription_event",
      "episodic_report_subscription_send",
      "episodic_schema_version",
      "episodic_epidemic_season",
      "episodic_cluster_link"
    ) %in%
      tables
  ))
})

test_that("every table the schema file declares is actually created", {
  # Keyed off the schema file rather than a hand-kept list, so a table
  # added there and forgotten here still cannot go uncreated.
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  expect_setequal(
    intersect(episodic_db_schema_tables(), DBI::dbListTables(con)),
    episodic_db_schema_tables()
  )
})

test_that("episodic_db_create() refuses to overwrite an existing file without overwrite = TRUE", {
  path <- tempfile(fileext = ".sqlite")
  con1 <- episodic_db_create(path)
  DBI::dbDisconnect(con1)
  expect_error(episodic_db_create(path), "already exists")
  con2 <- episodic_db_create(path, overwrite = TRUE)
  expect_true(DBI::dbIsValid(con2))
  DBI::dbDisconnect(con2)
})

test_that("episodic_db_connect() errors on a missing file", {
  expect_error(episodic_db_connect(tempfile()), "No database file")
})

test_that("WAL mode and foreign keys are enabled on connect", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  expect_equal(tolower(DBI::dbGetQuery(con, "PRAGMA journal_mode")[[1]]), "wal")
  expect_equal(DBI::dbGetQuery(con, "PRAGMA foreign_keys")[[1]], 1L)
})

test_that("a new SQLite database accepts the three declaration verdicts", {
  path <- episodic_test_db_path()
  on.exit(unlink(path))

  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)

  episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key(
      level = "pathogen_region",
      pathogen = "Human bocavirus",
      region_code = "TEST"
    ),
    level = "pathogen_region",
    pathogen = "Human bocavirus",
    region_code = "TEST",
    observed_date = "2025-01-14",
    pathogen_id = test_pathogen_id("Human bocavirus")
  )
  cluster_id <- episodic_db_cluster_insert(
    con,
    stream_id = 1L,
    first_day = "2025-01-01",
    last_day = "2025-01-14",
    n_cases = 5L,
    priority_score = 1,
    detector_agreement = 1L,
    scale = "epidemic"
  )
  user_id <- episodic_db_app_user_insert(
    con,
    username = "tester",
    full_name = "Tester",
    email = "t@example.com",
    password_hash = "x",
    role = "epidemiologist"
  )

  for (verdict in c("season_started", "season_not_yet", "season_ended")) {
    expect_no_error(DBI::dbExecute(
      con,
      paste0(
        "INSERT INTO episodic_assessment_event ",
        "(cluster_id, user_id, created_at, verdict, rationale) ",
        "VALUES (?, ?, datetime('now'), ?, 'test')"
      ),
      params = list(cluster_id, user_id, verdict)
    ))
  }
})

test_that("a new database has the forecast, typical-season and epidemic-week tables and their columns", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  for (table in c(
    "episodic_epidemic_week",
    "episodic_epidemic_typical_week",
    "episodic_forecast",
    "episodic_forecast_value",
    "episodic_cluster_forecast",
    "episodic_cluster_forecast_value",
    "episodic_cluster_forecast_estimate",
    "episodic_detection_run_detector",
    "episodic_plugin_run_event"
  )) {
    expect_true(DBI::dbExistsTable(con, table), info = table)
  }
  expect_true("would_be_suppressed_by" %in% DBI::dbListFields(con, "episodic_cluster"))
  expect_true(all(c("end_r", "end_k") %in% DBI::dbListFields(con, "episodic_pathogen_config")))
  expect_true(all(c("p_value", "alpha") %in% DBI::dbListFields(con, "episodic_detection")))
  expect_true("p_value" %in% DBI::dbListFields(con, "episodic_stream_trend"))
  expect_true("origin_instance_id" %in% DBI::dbListFields(con, "episodic_case"))
})

test_that("a new database carries a valid instance identifier", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  expect_true(episodic_instance_id_valid(episodic_db_instance_id(con)))
  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM episodic_instance")$n,
    1L
  )
})

test_that("an assessment is recorded on a new database", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key(
      "pathogen_ward",
      "Norovirus",
      institution_id = "i1",
      ward = "w1"
    ),
    level = "pathogen_ward",
    pathogen = "Norovirus",
    ward = "w1",
    observed_date = "2025-01-01",
    pathogen_id = test_pathogen_id("Norovirus")
  )
  cluster_id <- episodic_db_cluster_insert(
    con,
    stream_id = stream_id,
    first_day = "2025-01-01",
    last_day = "2025-01-10",
    n_cases = 3L,
    priority_score = 0.5,
    detector_agreement = 1L,
    run_id = episodic_db_run_start(con, "host", "account")
  )
  user_id <- episodic_db_app_user_insert(
    con, "jdoe", "Jane Doe", "j@x.nl", "not-a-real-hash"
  )
  event_id <- episodic_db_assessment_event_insert(
    con,
    cluster_id = cluster_id,
    user_id = user_id,
    verdict = "artefact",
    rationale = "none"
  )
  expect_true(is.numeric(event_id) && event_id > 0)
})

test_that("a p-value outside [0, 1] is refused by the schema", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key("pathogen_region", "X", NA, "R1", NA, NA),
    level = "pathogen_region",
    pathogen = "X",
    care_line = NA,
    region_code = "R1",
    institution_id = NA,
    ward = NA,
    observed_date = "2026-01-05",
    pathogen_id = test_pathogen_id("X")
  )
  expect_error(DBI::dbExecute(
    con,
    "INSERT INTO episodic_stream_trend (stream_id, week_start, n_cases, p_value)
     VALUES (?, '2026-01-05', 4, 1.5)",
    params = list(stream_id)
  ))
})

test_that("the detector columns admit every detector and refuse an unknown one", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  run_id <- episodic_db_run_start(con, "host", "account")
  stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key("pathogen_region", "X", NA, "R1", NA, NA),
    level = "pathogen_region",
    pathogen = "X",
    care_line = NA,
    region_code = "R1",
    institution_id = NA,
    ward = NA,
    observed_date = "2026-01-05",
    pathogen_id = test_pathogen_id("X")
  )
  for (detector in c("farrington", "same_place", "rare_trigger", "mem", "cusum")) {
    expect_no_error(DBI::dbExecute(
      con,
      "INSERT INTO episodic_detection
         (run_id, stream_id, detector, first_day, last_day, n_cases, params, created_at)
       VALUES (?, ?, ?, '2026-01-12', '2026-01-18', 4, '{}', '2026-01-19 08:00:00')",
      params = list(run_id, stream_id, detector)
    ))
    expect_no_error(DBI::dbExecute(
      con,
      "INSERT INTO episodic_detection_run_detector (run_id, detector, n_detections)
       VALUES (?, ?, 1)",
      params = list(run_id, detector)
    ))
  }
  expect_error(DBI::dbExecute(
    con,
    "INSERT INTO episodic_detection_run_detector (run_id, detector, n_detections)
     VALUES (?, 'unknown', 1)",
    params = list(run_id)
  ))
})
