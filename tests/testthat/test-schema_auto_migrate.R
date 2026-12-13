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

# A scheduled run brings a database one schema version behind the
# installed package forward before it runs, and refuses - out loud, and
# on a run row - a database it will not open.
#
# At the baseline no migration ships, so the machinery is exercised
# against one this build does not have: the database is created at the
# current version, and the package is then made to expect the next one,
# reached by a step that adds a table.

auto_migrate_from <- episodic_schema_version
auto_migrate_to <- episodic_schema_version + 1L

# A database at the current version, which is one behind once a test has
# called auto_migrate_expect_next().
auto_migrate_previous_version_db <- function() {
  episodic_test_db_path()
}

auto_migrate_step <- function(con, dialect) {
  if (!DBI::dbExistsTable(con, "episodic_auto_migrate_probe")) {
    episodic_db_execute(con, "CREATE TABLE episodic_auto_migrate_probe (x INTEGER)")
  }
  invisible(NULL)
}

# Make the package expect one schema version more than the database was
# created at, for the rest of the calling test.
auto_migrate_expect_next <- function(env = parent.frame()) {
  steps <- stats::setNames(list(auto_migrate_step), as.character(auto_migrate_to))
  local_mocked_bindings(
    episodic_schema_version = auto_migrate_to,
    episodic_db_migrations = function() steps,
    .env = env
  )
}

auto_migrate_config <- function(auto_migrate) {
  path <- tempfile(fileext = ".yaml")
  writeLines(
    c(
      "geography:",
      "  region_code: TEST_REGION",
      "database:",
      paste0("  auto_migrate: ", if (auto_migrate) "true" else "false")
    ),
    path
  )
  path
}

auto_migrate_cases <- function() {
  episodic_synthetic_cases(
    start_date = as.Date("2024-06-01"),
    end_date = as.Date("2024-08-31"),
    seed = 3
  )
}

auto_migrate_version <- function(path) {
  con <- episodic_db_connect(path, check_schema_version = FALSE)
  on.exit(DBI::dbDisconnect(con))
  episodic_db_schema_version(con)
}

auto_migrate_runs <- function(path) {
  con <- episodic_db_connect(path, check_schema_version = FALSE)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(
    con,
    "SELECT status, error_text FROM episodic_detection_run ORDER BY run_id"
  )
}

test_that("a run migrates a database one schema version behind, then runs", {
  path <- auto_migrate_previous_version_db()
  on.exit(unlink(c(path, Sys.glob(paste0(path, ".schema-*.bak")))))
  auto_migrate_expect_next()

  log <- testthat::capture_messages(episodic_run_cron(
    cases = auto_migrate_cases(),
    db_path = path,
    run_date = as.Date("2024-08-31")
  ))

  expect_identical(auto_migrate_version(path), auto_migrate_to)
  expect_match(
    grep("Database migrated from", log, value = TRUE),
    paste0(
      "schema version ", auto_migrate_from,
      " to schema version ", auto_migrate_to
    )
  )
  runs <- auto_migrate_runs(path)
  expect_identical(runs$status, "success")
  con <- episodic_db_connect(path, check_schema_version = FALSE)
  expect_true(DBI::dbExistsTable(con, "episodic_auto_migrate_probe"))
  DBI::dbDisconnect(con)

  # The copy taken before the first step is the database as it was.
  backup <- sprintf("%s.schema-%d-to-%d.bak", path, auto_migrate_from, auto_migrate_to)
  expect_true(file.exists(backup))
  expect_identical(auto_migrate_version(backup), auto_migrate_from)
  con <- episodic_db_connect(backup, check_schema_version = FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_false(DBI::dbExistsTable(con, "episodic_auto_migrate_probe"))
  expect_identical(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM episodic_detection_run")$n,
    0L
  )
})

test_that("with auto_migrate off, a run refuses a database behind it and records why", {
  path <- auto_migrate_previous_version_db()
  config <- auto_migrate_config(FALSE)
  on.exit(unlink(c(path, config)))
  auto_migrate_expect_next()

  expect_error(
    suppressMessages(episodic_run_cron(
      cases = auto_migrate_cases(),
      db_path = path,
      episodic_config_path = config,
      run_date = as.Date("2024-08-31")
    )),
    "episodic_db_migrate\\(\\)"
  )

  expect_identical(auto_migrate_version(path), auto_migrate_from)
  runs <- auto_migrate_runs(path)
  expect_identical(runs$status, "failed")
  expect_match(runs$error_text, "auto_migrate")
  expect_length(Sys.glob(paste0(path, ".schema-*.bak")), 0L)
})

test_that("a run refuses a database newer than the installed package, and records why", {
  path <- episodic_test_db_path()
  on.exit(unlink(path))
  con <- episodic_db_connect(path)
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_schema_version (version, applied_at) VALUES (?, '2099-01-01T00:00:00Z')",
    params = list(episodic_schema_version + 1L)
  )
  DBI::dbDisconnect(con)

  expect_error(
    suppressMessages(episodic_run_cron(
      cases = auto_migrate_cases(),
      db_path = path,
      run_date = as.Date("2024-08-31")
    )),
    "newer than"
  )
  runs <- auto_migrate_runs(path)
  expect_identical(runs$status, "failed")
  expect_match(runs$error_text, "Upgrade the package")
})

test_that("a step another process already applied is skipped, not repeated", {
  path <- auto_migrate_previous_version_db()
  on.exit(unlink(c(path, Sys.glob(paste0(path, ".schema-*.bak")))))
  auto_migrate_expect_next()
  suppressMessages(episodic_db_migrate(path))

  # The step as a process that read the old version before waiting would
  # run it: the version row is already there, so nothing is stamped twice.
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  ran <- FALSE
  step <- function(con, dialect) {
    ran <<- TRUE
  }
  expect_false(episodic_db_migration_step(con, "sqlite", auto_migrate_to, step))
  expect_false(ran)
  expect_identical(
    DBI::dbGetQuery(
      con,
      "SELECT COUNT(*) AS n FROM episodic_schema_version WHERE version = ?",
      params = list(auto_migrate_to)
    )$n,
    1L
  )
})

test_that("a failed step is rolled back under SQLite and says what the database is at", {
  path <- auto_migrate_previous_version_db()
  on.exit(unlink(path))
  auto_migrate_expect_next()
  con <- episodic_db_connect(path, check_schema_version = FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  expect_error(
    episodic_db_migration_step(
      con,
      "sqlite",
      auto_migrate_to,
      function(con, dialect) {
        episodic_db_execute(con, "CREATE TABLE episodic_half_done (x INTEGER)")
        stop("disk on fire")
      }
    ),
    paste0("unchanged at version ", auto_migrate_from, ". disk on fire")
  )
  expect_false(DBI::dbExistsTable(con, "episodic_half_done"))
  expect_identical(episodic_db_schema_version(con), auto_migrate_from)
})

test_that("a backup already taken before an earlier attempt is kept, not replaced", {
  path <- auto_migrate_previous_version_db()
  backup <- sprintf("%s.schema-%d-to-%d.bak", path, auto_migrate_from, auto_migrate_to)
  on.exit(unlink(c(path, backup)))
  auto_migrate_expect_next()
  writeLines("the earlier copy", backup)

  expect_message(episodic_db_migrate(path), "Keeping the backup already at")
  expect_identical(readLines(backup), "the earlier copy")
  expect_identical(auto_migrate_version(path), auto_migrate_to)
})

test_that("a manual migration can be asked not to copy the database", {
  path <- auto_migrate_previous_version_db()
  on.exit(unlink(path))
  auto_migrate_expect_next()
  suppressMessages(episodic_db_migrate(path, backup = FALSE))
  expect_length(Sys.glob(paste0(path, ".schema-*.bak")), 0L)
  expect_identical(auto_migrate_version(path), auto_migrate_to)
})

test_that("a missing privilege to change the schema is named, with what to do about it", {
  mariadb <- episodic_db_migration_failure_message(
    20L,
    "CREATE command denied to user 'episodic'@'localhost' for table 'episodic_detector_cache'",
    "mariadb"
  )
  expect_match(mariadb, "CREATE, ALTER, INDEX and REFERENCES")
  expect_match(mariadb, "database.auto_migrate: false")
  expect_match(mariadb, "may already be in place")
  expect_match(mariadb, "command denied", fixed = TRUE)

  sqlite <- episodic_db_migration_failure_message(
    20L,
    "attempt to write a readonly database",
    "sqlite"
  )
  expect_match(sqlite, "cannot be written")
  expect_match(sqlite, "unchanged at version 19")

  other <- episodic_db_migration_failure_message(20L, "syntax error", "mariadb")
  expect_false(grepl("CREATE, ALTER", other))
})

test_that("auto_migrate is validated, and stays out of the config hash", {
  on <- episodic_config_resolve(NA)
  expect_true(on$database$auto_migrate)
  off <- on
  off$database$auto_migrate <- FALSE
  expect_identical(episodic_config_hash(off)$hash, episodic_config_hash(on)$hash)

  bad <- tempfile(fileext = ".yaml")
  on.exit(unlink(bad))
  writeLines(c("database:", "  auto_migrate: sometimes"), bad)
  expect_error(episodic_config_resolve(bad), "auto_migrate")
})

test_that("the dashboard's refusal of a database behind it says the next run fixes it", {
  path <- auto_migrate_previous_version_db()
  on.exit(unlink(path))
  auto_migrate_expect_next()
  expect_error(
    episodic_db_connect(path),
    "next episodic_run_cron\\(\\) brings it up to date"
  )
})

auto_migrate_notifying_config <- function(auto_migrate) {
  path <- auto_migrate_config(auto_migrate)
  write(
    c(
      "notifications:",
      "  enabled: true",
      "  triggers:",
      "    run_failure: true",
      "  channels:",
      "    ntfy:",
      "      enabled: true",
      "      server: \"https://ntfy.example.org\"",
      "      topic: \"episodic-test\""
    ),
    path,
    append = TRUE
  )
  path
}

test_that("a run refused by its database sends the run_failure notification", {
  path <- auto_migrate_previous_version_db()
  config <- auto_migrate_notifying_config(FALSE)
  on.exit(unlink(c(path, config)))
  auto_migrate_expect_next()
  sent <- list()
  local_mocked_bindings(
    episodic_notify_dispatch = function(channels, message) {
      sent[[length(sent) + 1L]] <<- message
      invisible(NULL)
    }
  )

  expect_error(
    suppressMessages(episodic_run_cron(
      cases = auto_migrate_cases(),
      db_path = path,
      episodic_config_path = config,
      run_date = as.Date("2024-08-31")
    )),
    "auto_migrate"
  )
  expect_length(sent, 1L)
  expect_match(sent[[1]]$plain, "auto_migrate", fixed = TRUE)
})

test_that("a run stopped by its pre-run data checks sends the run_failure notification", {
  path <- episodic_test_db_path()
  config <- auto_migrate_notifying_config(TRUE)
  on.exit(unlink(c(path, config)))
  sent <- list()
  local_mocked_bindings(
    episodic_notify_dispatch = function(channels, message) {
      sent[[length(sent) + 1L]] <<- message
      invisible(NULL)
    }
  )
  cases <- auto_migrate_cases()
  cases$pathogen <- NULL

  expect_error(
    suppressMessages(episodic_run_cron(
      cases = cases,
      db_path = path,
      episodic_config_path = config,
      run_date = as.Date("2024-08-31")
    )),
    "pathogen"
  )
  expect_length(sent, 1L)
  expect_match(sent[[1]]$plain, "pathogen", fixed = TRUE)
})

test_that("the run log names the database server it connected to", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  expect_match(episodic_db_server_label(con), "^SQLite [0-9]+\\.[0-9]+")

  server <- function(version) {
    local_mocked_bindings(
      episodic_db_get_query = function(con, statement, params = NULL) {
        if (is.null(version)) stop("no VERSION() here")
        data.frame(v = version)
      }
    )
    episodic_db_server_label(structure(list(), class = "MySQLConnection"))
  }
  expect_identical(server("11.4.2-MariaDB-ubu2404"), "MariaDB 11.4.2")
  expect_identical(server("10.11.6-MariaDB-0+deb12u1-log"), "MariaDB 10.11.6")
  expect_identical(server("8.0.36"), "MySQL 8.0.36")
  expect_identical(server("8.4.0-commercial"), "MySQL 8.4.0")
  expect_identical(server(NULL), "MariaDB/MySQL")
})

# ---- The helpers a migration step is written with ------------------------

test_that("a column and an index are found where they exist, and only there", {
  path <- episodic_test_db_path()
  on.exit(unlink(path))
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)

  expect_true(episodic_db_column_exists(con, "sqlite", "episodic_cluster", "scale"))
  expect_false(episodic_db_column_exists(con, "sqlite", "episodic_cluster", "no_such_column"))
  expect_true(episodic_db_index_exists(
    con,
    "sqlite",
    "idx_episodic_app_login_failure_at",
    "episodic_app_login_failure"
  ))
  expect_false(episodic_db_index_exists(
    con,
    "sqlite",
    "idx_no_such_index",
    "episodic_app_login_failure"
  ))
})

test_that("a table's statements are taken from the schema file, and no other table's", {
  statements <- episodic_db_schema_statements_for("sqlite", "episodic_app_user")
  expect_length(grep("CREATE TABLE\\s+episodic_app_user\\s*\\(", statements), 1L)
  # A prefix of another table's name does not pull in that table.
  expect_length(grep("episodic_app_user_event", statements), 0L)

  login <- episodic_db_schema_statements_for("sqlite", "episodic_app_login_failure")
  expect_true(any(grepl("CREATE INDEX\\s+idx_episodic_app_login_failure_at", login)))

  expect_error(
    episodic_db_schema_statements_for("sqlite", "episodic_no_such_table"),
    "No statements for table"
  )
})

test_that("an index's statement is taken from the schema file, exactly once", {
  statement <- episodic_db_schema_index_statement(
    "sqlite",
    "idx_episodic_app_login_failure_at"
  )
  expect_length(statement, 1L)
  expect_match(statement, "ON episodic_app_login_failure")
  expect_error(
    episodic_db_schema_index_statement("sqlite", "idx_no_such_index"),
    "Expected exactly one statement"
  )
})

test_that("a step built from the helpers restores a table as the schema defines it, and runs twice", {
  fresh_path <- episodic_test_db_path()
  path <- episodic_test_db_path()
  on.exit(unlink(c(fresh_path, path)))
  fresh <- episodic_db_connect(fresh_path)
  on.exit(DBI::dbDisconnect(fresh), add = TRUE, after = FALSE)
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)

  table <- "episodic_app_login_failure"
  index <- "idx_episodic_app_login_failure_at"
  DBI::dbExecute(con, paste("DROP TABLE", table))
  expect_false(episodic_db_index_exists(con, "sqlite", index, table))

  step <- function(con, dialect) {
    statements <- episodic_db_schema_statements_for(dialect, table)
    if (!DBI::dbExistsTable(con, table)) {
      episodic_db_execute(con, statements[grepl("CREATE TABLE", statements)])
    }
    if (!episodic_db_index_exists(con, dialect, index, table)) {
      episodic_db_execute(con, episodic_db_schema_index_statement(dialect, index))
    }
    invisible(NULL)
  }
  step(con, "sqlite")
  # A second pass finds everything in place and changes nothing.
  expect_no_error(step(con, "sqlite"))

  expect_true(episodic_db_index_exists(con, "sqlite", index, table))
  expect_identical(
    DBI::dbGetQuery(con, paste0("PRAGMA table_info(", table, ")")),
    DBI::dbGetQuery(fresh, paste0("PRAGMA table_info(", table, ")"))
  )
})

test_that("an empty column is dropped, once, and the table's rows are kept", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "ALTER TABLE episodic_app_login_failure ADD COLUMN probe_note TEXT")
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_app_login_failure (attempted_at, username, reason)
     VALUES ('2026-01-01T00:00:00Z', 'someone', 'unknown_username')"
  )

  expect_identical(
    episodic_db_drop_empty_column(con, "sqlite", "episodic_app_login_failure", "probe_note"),
    "Dropped episodic_app_login_failure.probe_note, which held no data and nothing reads."
  )
  expect_false(episodic_db_column_exists(con, "sqlite", "episodic_app_login_failure", "probe_note"))
  expect_identical(
    DBI::dbGetQuery(con, "SELECT username FROM episodic_app_login_failure")$username,
    "someone"
  )
  # Already gone: nothing to do and nothing to say.
  expect_identical(
    episodic_db_drop_empty_column(con, "sqlite", "episodic_app_login_failure", "probe_note"),
    character(0)
  )
})

test_that("a column holding a value on any row is kept, and that is said", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "ALTER TABLE episodic_app_login_failure ADD COLUMN probe_note TEXT")
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_app_login_failure (attempted_at, username, reason, probe_note)
     VALUES ('2026-01-01T00:00:00Z', 'someone', 'unknown_username', 'kept')"
  )

  expect_match(
    episodic_db_drop_empty_column(con, "sqlite", "episodic_app_login_failure", "probe_note"),
    "Kept episodic_app_login_failure.probe_note: it holds a value on 1 row",
    fixed = TRUE
  )
  expect_identical(
    DBI::dbGetQuery(con, "SELECT probe_note FROM episodic_app_login_failure")$probe_note,
    "kept"
  )
})

# Replace a table by one with the given columns, as a database whose
# `detector` CHECK lists fewer detectors than the schema file has.
detector_check_narrow <- function(con, table, columns) {
  DBI::dbExecute(con, paste0("ALTER TABLE ", table, " RENAME TO ", table, "_narrow"))
  for (index in DBI::dbGetQuery(
    con,
    "SELECT name FROM sqlite_master WHERE type = 'index' AND tbl_name = ? AND sql IS NOT NULL",
    params = list(paste0(table, "_narrow"))
  )$name) {
    DBI::dbExecute(con, paste0("DROP INDEX ", index))
  }
  DBI::dbExecute(con, paste0("CREATE TABLE ", table, " (", columns, ")"))
  DBI::dbExecute(con, paste0("DROP TABLE ", table, "_narrow"))
}

test_that("a detector CHECK is widened to the schema file's list, keeping every row and index", {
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
  for (run_date in c("2026-01-12", "2026-01-19")) {
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_detection_run (host, account, started_at, run_date, status)
       VALUES ('test', 'test', ?, ?, 'success')",
      params = list(paste(run_date, "08:00:00"), run_date)
    )
  }
  DBI::dbExecute(con, "PRAGMA foreign_keys = OFF")
  detector_check_narrow(con, "episodic_detection", paste(
    "detection_id INTEGER PRIMARY KEY AUTOINCREMENT,",
    "run_id INTEGER NOT NULL, stream_id INTEGER NOT NULL, cluster_id INTEGER,",
    "detector TEXT NOT NULL CHECK (detector IN (",
    "'farrington', 'ears', 'mem', 'rare_trigger', 'same_place')),",
    "first_day TEXT NOT NULL, last_day TEXT NOT NULL, n_cases INTEGER NOT NULL,",
    "expected REAL, upperbound REAL, params TEXT NOT NULL, created_at TEXT NOT NULL,",
    "p_value REAL, alpha REAL"
  ))
  detector_check_narrow(con, "episodic_detection_run_detector", paste(
    "run_id INTEGER NOT NULL,",
    "detector TEXT NOT NULL CHECK (detector IN (",
    "'farrington', 'mem', 'rare_trigger', 'same_place')),",
    "n_tests INTEGER, n_detections INTEGER NOT NULL, expected_false_alarms REAL,",
    "PRIMARY KEY (run_id, detector)"
  ))
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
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
  tables <- c("episodic_detection", "episodic_detection_run_detector")
  for (table in tables) {
    episodic_db_detector_check_rebuild(con, "sqlite", table)
  }

  kept <- DBI::dbGetQuery(con, "SELECT detector, n_cases, p_value, alpha FROM episodic_detection")
  expect_equal(kept$detector, "farrington")
  expect_equal(kept$n_cases, 7L)
  expect_equal(kept$p_value, 0.003)
  expect_equal(DBI::dbGetQuery(con, "SELECT n_tests FROM episodic_detection_run_detector")$n_tests, 40L)
  expect_setequal(
    DBI::dbGetQuery(
      con,
      "SELECT name FROM sqlite_master WHERE type = 'index' AND tbl_name = 'episodic_detection' AND sql IS NOT NULL"
    )$name,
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

  # A second pass, on a table already as the schema defines it, keeps
  # every column and row.
  fields <- lapply(tables, function(table) DBI::dbListFields(con, table))
  for (table in tables) {
    expect_no_error(episodic_db_detector_check_rebuild(con, "sqlite", table))
  }
  expect_identical(lapply(tables, function(table) DBI::dbListFields(con, table)), fields)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM episodic_detection")$n, 2L)
})

test_that("on MariaDB the detector column is modified as the adapted schema defines it", {
  statements <- character(0)
  local_mocked_bindings(
    episodic_db_execute = function(con, statement, ...) {
      statements <<- c(statements, statement)
      invisible(0L)
    }
  )
  for (table in c("episodic_detection", "episodic_detection_run_detector")) {
    episodic_db_detector_check_rebuild(NULL, "mariadb", table)
  }
  expect_length(statements, 2)
  expect_match(statements[1], "^ALTER TABLE episodic_detection MODIFY COLUMN detector TEXT NOT NULL CHECK")
  expect_match(statements[2], "^ALTER TABLE episodic_detection_run_detector MODIFY COLUMN detector VARCHAR\\(20\\) NOT NULL CHECK")
  expect_true(all(grepl("'cusum'", statements)))
})
