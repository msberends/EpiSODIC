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

# Schema version 18 adds 'cusum' to the detector CHECK of
# episodic_detection and episodic_detection_run_detector.

v18_old_check <- function(con, table, columns) {
  DBI::dbExecute(con, paste0("ALTER TABLE ", table, " RENAME TO ", table, "_v17"))
  for (index in DBI::dbGetQuery(
    con,
    "SELECT name FROM sqlite_master WHERE type = 'index' AND tbl_name = ? AND sql IS NOT NULL",
    params = list(paste0(table, "_v17"))
  )$name) {
    DBI::dbExecute(con, paste0("DROP INDEX ", index))
  }
  DBI::dbExecute(con, paste0("CREATE TABLE ", table, " (", columns, ")"))
  DBI::dbExecute(con, paste0("DROP TABLE ", table, "_v17"))
}

v18_fixture <- function() {
  path <- episodic_test_db_path()
  con <- episodic_db_connect(path)
  stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key("pathogen_region", "X", NA, "R1", NA, NA),
    level = "pathogen_region",
    pathogen = "X",
    care_line = NA,
    region_code = "R1",
    institution_id = NA,
    ward = NA,
    observed_date = "2026-01-05"
  )
  for (run_date in c("2026-01-12", "2026-01-19")) {
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_detection_run (host, account, started_at, run_date, status)
       VALUES ('test', 'test', ?, ?, 'success')",
      params = list(paste(run_date, "08:00:00"), run_date)
    )
  }
  DBI::dbExecute(con, "PRAGMA foreign_keys = OFF")
  v18_old_check(con, "episodic_detection", paste(
    "detection_id INTEGER PRIMARY KEY AUTOINCREMENT,",
    "run_id INTEGER NOT NULL, stream_id INTEGER NOT NULL, cluster_id INTEGER,",
    "detector TEXT NOT NULL CHECK (detector IN (",
    "'farrington', 'ears', 'mem', 'rare_trigger', 'same_place')),",
    "first_day TEXT NOT NULL, last_day TEXT NOT NULL, n_cases INTEGER NOT NULL,",
    "expected REAL, upperbound REAL, params TEXT NOT NULL, created_at TEXT NOT NULL,",
    "p_value REAL, alpha REAL"
  ))
  v18_old_check(con, "episodic_detection_run_detector", paste(
    "run_id INTEGER NOT NULL,",
    "detector TEXT NOT NULL CHECK (detector IN (",
    "'farrington', 'mem', 'rare_trigger', 'same_place')),",
    "n_tests INTEGER, n_detections INTEGER NOT NULL, expected_false_alarms REAL,",
    "PRIMARY KEY (run_id, detector)"
  ))
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_detection
       (run_id, stream_id, detector, first_day, last_day, n_cases, expected,
        upperbound, params, created_at, p_value, alpha)
     VALUES (1, ?, 'farrington', '2026-01-05', '2026-01-11', 7, 2.5, 5.9, '{}',
             '2026-01-12 08:00:00', 0.003, 0.05)",
    params = list(stream_id)
  )
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_detection_run_detector
       (run_id, detector, n_tests, n_detections, expected_false_alarms)
     VALUES (1, 'farrington', 40, 1, 2)"
  )
  DBI::dbExecute(
    con,
    "UPDATE episodic_schema_version SET version = 17 WHERE version = ?",
    params = list(episodic_schema_version)
  )
  DBI::dbDisconnect(con)
  path
}

test_that("migration 18 admits 'cusum', keeps every row and index, and a second pass changes nothing", {
  path <- v18_fixture()
  on.exit(unlink(c(path, Sys.glob(paste0(path, ".schema-*.bak")))))
  suppressMessages(episodic_db_migrate(path))
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  expect_equal(episodic_db_schema_version(con), episodic_schema_version)

  kept <- DBI::dbGetQuery(con, "SELECT detector, n_cases, p_value, alpha FROM episodic_detection")
  expect_equal(kept$detector, "farrington")
  expect_equal(kept$n_cases, 7L)
  expect_equal(kept$p_value, 0.003)
  expect_equal(DBI::dbGetQuery(con, "SELECT n_tests FROM episodic_detection_run_detector")$n_tests, 40L)

  indexes <- DBI::dbGetQuery(
    con,
    "SELECT name FROM sqlite_master WHERE type = 'index' AND tbl_name = 'episodic_detection' AND sql IS NOT NULL"
  )$name
  expect_setequal(
    indexes,
    c("idx_episodic_detection_run", "idx_episodic_detection_stream", "idx_episodic_detection_cluster")
  )

  expect_no_error(DBI::dbExecute(
    con,
    "INSERT INTO episodic_detection
       (run_id, stream_id, detector, first_day, last_day, n_cases, params, created_at)
     VALUES (2, (SELECT MIN(stream_id) FROM episodic_stream), 'cusum',
             '2026-01-12', '2026-01-18', 4, '{}', '2026-01-19 08:00:00')"
  ))
  expect_no_error(DBI::dbExecute(
    con,
    "INSERT INTO episodic_detection_run_detector (run_id, detector, n_detections)
     VALUES (2, 'cusum', 1)"
  ))
  # The list is widened, not dropped: a detector nothing defines is
  # still refused.
  expect_error(DBI::dbExecute(
    con,
    "INSERT INTO episodic_detection_run_detector (run_id, detector, n_detections)
     VALUES (1, 'unknown', 1)"
  ))

  fields <- lapply(
    c("episodic_detection", "episodic_detection_run_detector"),
    function(table) DBI::dbListFields(con, table)
  )
  expect_no_error(episodic_db_migrations()[["18"]](con, "sqlite"))
  expect_identical(
    lapply(
      c("episodic_detection", "episodic_detection_run_detector"),
      function(table) DBI::dbListFields(con, table)
    ),
    fields
  )
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM episodic_detection")$n, 2L)
})

test_that("the MariaDB form of migration 18 modifies the detector column as the adapted schema defines it", {
  statements <- character(0)
  testthat::local_mocked_bindings(
    episodic_db_execute = function(con, statement, ...) {
      statements <<- c(statements, statement)
      invisible(0L)
    }
  )
  episodic_db_migrations()[["18"]](NULL, "mariadb")
  expect_length(statements, 2)
  expect_match(statements[1], "^ALTER TABLE episodic_detection MODIFY COLUMN detector TEXT NOT NULL CHECK")
  expect_match(statements[2], "^ALTER TABLE episodic_detection_run_detector MODIFY COLUMN detector VARCHAR\\(20\\) NOT NULL CHECK")
  expect_true(all(grepl("'cusum'", statements)))
})
