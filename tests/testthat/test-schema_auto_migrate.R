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
