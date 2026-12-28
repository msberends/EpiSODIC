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

# The second dialect, against a server that has an opinion about it.
#
# `episodic_db_schema_statements("mariadb")` rewrites the SQLite schema
# into MySQL-safe DDL with a hand-maintained per-table find-and-replace
# table. test-schema_mariadb.R checks the strings it produces; nothing
# checked that a real server would accept them, and the first time one
# was asked it refused the very first statement.
#
# Everything here skips unless EPISODIC_TEST_MARIADB_DSN names a
# MariaDB/MySQL database this suite may create and drop tables in, so a
# laptop with no MariaDB stays green. CI sets it (see
# .github/workflows/mariadb.yaml). Point it at a scratch database and
# nothing else: every test below starts by dropping every EpiSODIC table
# it finds.

mariadb_dsn <- function() {
  skip_if_not_installed("RMariaDB")
  dsn <- Sys.getenv("EPISODIC_TEST_MARIADB_DSN", unset = "")
  skip_if(
    !nzchar(dsn),
    paste(
      "EPISODIC_TEST_MARIADB_DSN is not set. Set it to a mysql:// DSN for a",
      "scratch database to run the live MariaDB tests."
    )
  )
  dsn
}

mariadb_fresh <- function() {
  dsn <- mariadb_dsn()
  DBI::dbDisconnect(episodic_db_create(dsn, overwrite = TRUE))
  dsn
}

# With outbreaks still going on at the end, so that some are open.
mariadb_cases <- function(end_date = as.Date("2025-06-29")) {
  episodic_test_cases(
    start_date = end_date - 400,
    end_date = end_date,
    seed = 3,
    n_outbreaks = 10,
    onset_window = c(end_date - 35, end_date - 7)
  )
}

test_that("the generated DDL is accepted by a real server", {
  dsn <- mariadb_dsn()
  con <- episodic_db_create(dsn, overwrite = TRUE)
  on.exit(DBI::dbDisconnect(con))

  expect_setequal(
    intersect(DBI::dbListTables(con), episodic_db_schema_tables()),
    episodic_db_schema_tables()
  )
  # The schema file is written in the order the tables read best, which
  # is not a topological order of their foreign keys: episodic_stream
  # references episodic_institution long before that table is declared.
  # SQLite does not mind; MariaDB refuses with errno 150 unless the
  # constraints are declared with checking off. They are still
  # constraints, so they are still enforced afterwards.
  expect_equal(
    DBI::dbGetQuery(con, "SELECT @@FOREIGN_KEY_CHECKS AS on_")$on_,
    1
  )
  expect_error(
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_cluster_case (cluster_id, case_id) VALUES (99, 99)"
    ),
    "foreign key",
    ignore.case = TRUE
  )
})

test_that("every reference in the schema exists as a constraint on the server", {
  dsn <- mariadb_fresh()
  con <- episodic_db_connect(dsn)
  on.exit(DBI::dbDisconnect(con))

  # The count, not merely "some": MySQL discards inline column-level
  # references silently, so a schema that lost half its constraints looks
  # exactly like one that kept them until something writes an orphan.
  declared <- sum(vapply(
    strsplit(episodic_db_schema_statements("mariadb"), "\n", fixed = TRUE),
    function(lines) sum(grepl("^\\s*FOREIGN KEY \\(", lines, perl = TRUE)),
    integer(1)
  ))
  created <- DBI::dbGetQuery(
    con,
    "SELECT COUNT(*) AS n FROM information_schema.REFERENTIAL_CONSTRAINTS
      WHERE CONSTRAINT_SCHEMA = DATABASE()
        AND TABLE_NAME LIKE 'episodic\\_%'"
  )$n
  expect_gt(declared, 0)
  expect_equal(created, declared)
})

test_that("a created database connects and reports its schema version", {
  dsn <- mariadb_fresh()
  con <- episodic_db_connect(dsn)
  on.exit(DBI::dbDisconnect(con))
  expect_equal(episodic_db_schema_version(con), episodic_schema_version)
})

test_that("episodic_db_create() refuses a database that already has tables", {
  dsn <- mariadb_fresh()
  expect_error(episodic_db_create(dsn), "already contains")
})

test_that("a pre-release database is refused, not migrated, against MariaDB", {
  dsn <- mariadb_fresh()
  con <- episodic_db_connect(dsn)
  DBI::dbExecute(con, "DELETE FROM episodic_schema_version")
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_schema_version (version, applied_at) VALUES (?, '2025-01-01T00:00:00Z')",
    params = list(episodic_schema_baseline - 1L)
  )
  DBI::dbDisconnect(con)

  expect_error(episodic_db_connect(dsn), "pre-release EpiSODIC")
  expect_error(episodic_db_migrate(dsn), "cannot be brought forward")

  con <- episodic_db_connect(dsn, check_schema_version = FALSE)
  DBI::dbExecute(con, "DROP TABLE episodic_schema_version")
  DBI::dbDisconnect(con)
  expect_error(episodic_db_migrate(dsn), "carries no schema version")

  con <- episodic_db_connect(dsn, check_schema_version = FALSE)
  on.exit(DBI::dbDisconnect(con))
  expect_false(DBI::dbExistsTable(con, "episodic_schema_version"))
  # The refusal happens under the migration lock, and releases it.
  expect_equal(
    as.integer(DBI::dbGetQuery(
      con,
      "SELECT IS_FREE_LOCK(?) AS free",
      params = list(episodic_db_migration_lock_name)
    )$free),
    1L
  )
})

test_that("a column and an index are found on the server where they exist, and only there", {
  dsn <- mariadb_fresh()
  con <- episodic_db_connect(dsn)
  on.exit(DBI::dbDisconnect(con))

  expect_true(episodic_db_column_exists(con, "mariadb", "episodic_cluster", "scale"))
  expect_false(episodic_db_column_exists(con, "mariadb", "episodic_cluster", "no_such_column"))
  expect_true(episodic_db_index_exists(
    con,
    "mariadb",
    "idx_episodic_app_login_failure_at",
    "episodic_app_login_failure"
  ))
  expect_false(episodic_db_index_exists(
    con,
    "mariadb",
    "idx_no_such_index",
    "episodic_app_login_failure"
  ))
})

test_that("an empty column a CHECK names is dropped on the server, constraint and all", {
  dsn <- mariadb_fresh()
  con <- episodic_db_connect(dsn)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(
    con,
    "ALTER TABLE episodic_app_login_failure
       ADD COLUMN probe_flag INTEGER CHECK (probe_flag IN (0, 1))"
  )
  expect_identical(
    episodic_db_drop_empty_column(con, "mariadb", "episodic_app_login_failure", "probe_flag"),
    "Dropped episodic_app_login_failure.probe_flag, which held no data and nothing reads."
  )
  expect_false(episodic_db_column_exists(con, "mariadb", "episodic_app_login_failure", "probe_flag"))
  expect_identical(
    episodic_db_drop_empty_column(con, "mariadb", "episodic_app_login_failure", "probe_flag"),
    character(0)
  )
})

test_that("a schema shared with another application is not mistaken for ours", {
  dsn <- mariadb_dsn()
  con <- episodic_db_connect(dsn, check_schema_version = FALSE)
  # With checks on, the tables cannot be dropped in an arbitrary order -
  # they really do reference each other now, which is the point of the
  # rest of this file.
  DBI::dbExecute(con, "SET FOREIGN_KEY_CHECKS = 0")
  for (table in DBI::dbListTables(con)) {
    DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS `", table, "`"))
  }
  DBI::dbExecute(con, "SET FOREIGN_KEY_CHECKS = 1")
  # A co-tenant's table, and nothing of ours.
  DBI::dbExecute(con, "CREATE TABLE brmo_orders (id INT PRIMARY KEY)")
  DBI::dbDisconnect(con)

  expect_false(episodic_db_exists(dsn))

  # So a first run creates the schema rather than refusing it for having
  # no schema version.
  end_date <- as.Date("2025-06-29")
  suppressMessages(episodic_run_cron(
    cases = mariadb_cases(end_date),
    db_path = dsn,
    run_date = end_date
  ))

  con <- episodic_db_connect(dsn)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  tables <- DBI::dbListTables(con)
  expect_true(all(episodic_db_schema_tables() %in% tables))
  # And the co-tenant is untouched.
  expect_true("brmo_orders" %in% tables)
  expect_equal(episodic_db_schema_version(con), episodic_schema_version)
})

test_that("a full detection run completes against MariaDB", {
  skip_on_cran()
  dsn <- mariadb_fresh()
  end_date <- as.Date("2025-06-29")
  suppressMessages(episodic_run_cron(
    cases = mariadb_cases(end_date),
    db_path = dsn,
    run_date = end_date
  ))

  con <- episodic_db_connect(dsn)
  on.exit(DBI::dbDisconnect(con))
  run <- DBI::dbGetQuery(
    con,
    "SELECT status, n_streams, n_cases_inserted FROM episodic_detection_run"
  )
  expect_equal(nrow(run), 1)
  expect_equal(run$status, "success")
  expect_gt(run$n_streams, 0)
  expect_gt(run$n_cases_inserted, 0)
  expect_gt(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM episodic_cluster")$n, 0)
  # An id read back through LAST_INSERT_ID(), which MariaDB returns as a
  # BIGINT: an integer64 subassigned into an ordinary vector keeps its
  # bit pattern and loses its class, and a real id became a subnormal
  # double written into an INTEGER column as 0.
  ids <- DBI::dbGetQuery(con, "SELECT cluster_id FROM episodic_cluster")$cluster_id
  expect_false(any(ids == 0))
})

test_that("a run migrates a database one schema version behind, against MariaDB", {
  # No migration ships at the baseline, so the package is made to expect
  # the next version, reached by a step that adds a table.
  skip_on_cran()
  dsn <- mariadb_fresh()
  to <- episodic_schema_version + 1L
  steps <- stats::setNames(
    list(function(con, dialect) {
      if (!DBI::dbExistsTable(con, "episodic_auto_migrate_probe")) {
        episodic_db_execute(con, "CREATE TABLE episodic_auto_migrate_probe (x INTEGER)")
      }
      invisible(NULL)
    }),
    as.character(to)
  )
  local_mocked_bindings(
    episodic_schema_version = to,
    episodic_db_migrations = function() steps
  )

  end_date <- as.Date("2025-06-29")
  log <- testthat::capture_messages(episodic_run_cron(
    cases = mariadb_cases(end_date),
    db_path = dsn,
    run_date = end_date
  ))
  expect_length(grep("Database migrated from", log), 1L)
  expect_length(grep("Database connected \\((MariaDB|MySQL) [0-9]", log), 1L)
  expect_length(grep("No copy of a MariaDB/MySQL database", log), 1L)

  con <- episodic_db_connect(dsn)
  # Added to, not replacing, the exit handlers: the mocked bindings are
  # restored through the same frame's on.exit().
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  expect_equal(episodic_db_schema_version(con), to)
  expect_true(DBI::dbExistsTable(con, "episodic_auto_migrate_probe"))
  expect_equal(
    DBI::dbGetQuery(con, "SELECT status FROM episodic_detection_run")$status,
    "success"
  )
  # The migration lock is released with the migration, not held for the
  # rest of the connection's life.
  expect_equal(
    as.integer(DBI::dbGetQuery(
      con,
      "SELECT IS_FREE_LOCK(?) AS free",
      params = list(episodic_db_migration_lock_name)
    )$free),
    1L
  )
  DBI::dbExecute(con, "DROP TABLE episodic_auto_migrate_probe")
})

test_that("nowcasts and outbreak-end probabilities are written, read and scored against MariaDB", {
  skip_on_cran()
  db <- nowcast_cron_database(
    n_runs = 8L,
    path = mariadb_fresh(),
    pathogen_lines = outbreak_end_pathogen_lines()
  )
  on.exit(unlink(db$config_path))
  con <- episodic_db_connect(db$path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)

  forecasts <- episodic_db_get_query(
    con,
    "SELECT stream_id, status FROM episodic_forecast WHERE run_id = ?",
    params = list(episodic_db_latest_run(con)$run_id)
  )
  expect_gt(nrow(forecasts), 0)
  expect_true(all(forecasts$status == "computed"))
  latest <- episodic_db_forecast_latest(con, forecasts$stream_id[1], "nowcast")
  expect_gt(nrow(latest$values), 0)
  expect_true(is.numeric(latest$values$q50))
  scores <- episodic_nowcast_scores(con)
  expect_gt(sum(scores$final), 0)

  cluster_id <- episodic_db_clusters_not_closed(con, "outbreak")$cluster_id[1]
  end <- episodic_db_cluster_forecast_latest(con, cluster_id, "outbreak_end")
  expect_identical(end$status, "computed")
  expect_true(inherits(end$values$target_date, "Date"))
  expect_true(all(end$values$probability >= 0 & end$values$probability <= 1))
  expect_gt(nrow(episodic_outbreak_end_scores(con)), 0)
})

test_that("epidemic directions and outlooks are written, read and scored against MariaDB", {
  skip_on_cran()
  db <- nowcast_cron_database(
    direction_cron_config(),
    n_runs = 28L,
    path = mariadb_fresh()
  )
  on.exit(unlink(db$config_path))
  con <- episodic_db_connect(db$path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)

  cluster_id <- episodic_db_clusters_not_closed(con, "epidemic")$cluster_id[1]
  direction <- episodic_db_cluster_forecast_latest(con, cluster_id, "epidemic_direction")
  expect_identical(direction$status, "computed")
  expect_setequal(direction$estimates$quantity, c("growth_rate_week", "p_growing"))
  expect_true(is.numeric(direction$estimates$estimate))
  scores <- episodic_epidemic_direction_scores(con)
  expect_gt(sum(!is.na(scores$outcome)), 0)
  expect_gt(nrow(episodic_epidemic_direction_performance(con)), 0)

  # A month of history is too little for an outlook, and says so.
  outlook <- episodic_db_cluster_forecast_latest(con, cluster_id, "epidemic_outlook")
  expect_identical(outlook$status, "insufficient_data")
  expect_identical(outlook$detail, "history")
  # One written as an earlier run would have, for a week now reported.
  run_id <- episodic_db_get_query(con, "SELECT MIN(run_id) AS id FROM episodic_detection_run")$id
  episodic_db_execute(
    con,
    "DELETE FROM episodic_cluster_forecast
      WHERE run_id = ? AND cluster_id = ? AND kind = 'epidemic_outlook'",
    params = list(run_id, cluster_id)
  )
  week <- data.frame(target_date = "2025-01-06", horizon = 1L, mean = 10)
  for (q in names(episodic_forecast_probs)) week[[q]] <- 10
  week[paste0("p_", episodic_outlook_bands)] <- c(0.9, 0.5, 0.2, NA)
  episodic_db_cluster_forecast_insert(
    con,
    run_id = run_id,
    cluster_id = cluster_id,
    kind = "epidemic_outlook",
    method = "hhh4_negbin",
    status = "computed",
    detail = NA,
    params = list(max_delay_days = 3L, baseline_count = 5),
    weeks = week,
    estimates = data.frame(quantity = "p_reach_high", estimate = 0.3, lower = NA, upper = NA, interval_level = NA)
  )
  scores <- episodic_epidemic_outlook_scores(con)
  expect_identical(sum(scores$final), 1L)
  expect_true(is.numeric(scores$wis[scores$final]))
  stored <- episodic_db_get_query(
    con,
    "SELECT p_high, p_very_high FROM episodic_cluster_forecast_week"
  )
  expect_equal(stored$p_high, 0.2)
  expect_true(is.na(stored$p_very_high))
})

test_that("the dashboard reads what the run wrote, against MariaDB", {
  skip_on_cran()
  dsn <- mariadb_fresh()
  end_date <- as.Date("2025-06-29")
  suppressMessages(episodic_run_cron(
    cases = mariadb_cases(end_date),
    db_path = dsn,
    run_date = end_date
  ))

  con <- episodic_db_connect(dsn)
  on.exit(DBI::dbDisconnect(con))
  open <- episodic_app_open_clusters(con)
  expect_gt(nrow(open), 0)

  dossier <- episodic_cluster_object(con, open$cluster_id[1])
  expect_equal(dossier$id, open$cluster_id[1])
  expect_gt(dossier$n_cases, 0)

  activity <- episodic_app_activity_log(con)
  expect_gt(nrow(activity), 0)
})

test_that("a scoring closure that queries mid-reconciliation does not kill the session", {
  skip_on_cran()
  # RMariaDB allows one active result per connection. An R argument is a
  # promise, so an inline `params = list(priority_score_fn(candidate))`
  # is evaluated inside dbExecute(), after the driver has prepared a
  # statement - and if evaluating it queries the same connection, the
  # prepared statement is cancelled and freed and dbBind() writes into
  # freed memory. The session dies natively: no condition, nothing
  # tryCatch can see, nothing in the R log.
  #
  # test-db_reentrancy.R holds the ordering in place on SQLite, where the
  # crash itself cannot happen. Here it is held in place by running: if a
  # query ever evaluates its parameters after the statement is prepared
  # again, this test does not fail, it takes the whole R process with it,
  # which is exactly as loud as this deserves to be.
  dsn <- mariadb_fresh()
  con <- episodic_db_connect(dsn)
  on.exit(DBI::dbDisconnect(con))

  institution_id <- episodic_test_institution(con, "mariadb-reentrancy")
  stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key(
      "pathogen_ward",
      "Norovirus",
      institution_id = institution_id,
      ward = "B4"
    ),
    level = "pathogen_ward",
    pathogen = "Norovirus",
    care_line = "second",
    institution_id = institution_id,
    ward = "B4",
    denominator = "patient_days",
    observed_date = "2025-01-15",
    pathogen_id = test_pathogen_id("Norovirus")
  )
  run_id <- episodic_db_run_start(con, "host", "account")
  cases <- data.frame(
    source_key = sprintf("MDB%d", 1:4),
    lab_number = sprintf("LAB-MDB%d", 1:4),
    patient_key = sprintf("PMDB%d", 1:4),
    sample_date = c("2025-01-10", "2025-01-11", "2025-01-12", "2025-01-13"),
    receipt_date = c("2025-01-10", "2025-01-11", "2025-01-12", "2025-01-13"),
    pathogen = "Norovirus",
    care_line = "second",
    institution_id = institution_id,
    ward = "B4",
    specialism = "Interne",
    pc = "9711",
    sex = "M",
    age = 70L,
    first_seen_run = run_id,
    stringsAsFactors = FALSE
  )
  episodic_db_case_insert_new(con, test_with_pathogen_id(cases), run_id)

  detections <- episodic_detection_record(
    stream_id = stream_id,
    detector = "same_place",
    first_day = "2025-01-10",
    last_day = "2025-01-13",
    n_cases = 4L
  )
  detections$detection_id <- NA_integer_

  queried <- 0L
  result <- episodic_reconcile_stream(
    con,
    stream_id = stream_id,
    detections = detections,
    case_free_days = 14,
    run_id = run_id,
    close_after_runs = 14,
    priority_score_fn = function(candidate) {
      # The dangerous shape: a real query on the same connection, from
      # inside the value reconciliation is about to write.
      queried <<- queried + 1L
      DBI::dbGetQuery(
        con,
        "SELECT count(*) AS n FROM episodic_case WHERE pathogen = ?",
        params = list("Norovirus")
      )$n[1]
    },
    has_assessment_fn = function(cluster_id) FALSE,
    verdict_fn = function(cluster_id) NA_character_,
    today = as.Date("2025-01-14")
  )

  expect_gt(queried, 0L)
  expect_equal(result$n_new, 1L)
  stored <- DBI::dbGetQuery(
    con,
    "SELECT priority_score FROM episodic_cluster"
  )$priority_score
  expect_equal(stored, 4)
})

test_that("a query parameter that queries the same connection does not kill the session", {
  skip_on_cran()
  # The general form of every re-entrancy crash this package has had:
  # a parameter whose evaluation runs its own query on `con`. Passed
  # straight to DBI, it would be evaluated after RMariaDB had prepared the
  # outer statement, closing it under dbBind(). Through
  # episodic_db_get_query() it is evaluated first.
  dsn <- mariadb_fresh()
  con <- episodic_db_connect(dsn)
  on.exit(DBI::dbDisconnect(con))

  delayedAssign(
    "lazy_value",
    episodic_db_get_query(con, "SELECT 7 AS a")$a[1]
  )
  got <- episodic_db_get_query(con, "SELECT ? AS b", params = list(lazy_value))
  expect_equal(as.numeric(got$b), 7)

  delayedAssign(
    "lazy_id",
    episodic_db_get_query(con, "SELECT 1 AS a")$a[1]
  )
  expect_equal(
    episodic_db_execute(
      con,
      "UPDATE episodic_cluster SET n_cases = n_cases WHERE cluster_id = ?",
      params = list(lazy_id)
    ),
    0
  )
})

test_that("a lazily built epidemic object does not kill the session on MariaDB", {
  skip_on_cran()
  # The epidemic dossier's shape: the server hands it an object that is
  # built from the database on first use, and the first use is an id
  # bound into a read.
  dsn <- mariadb_fresh()
  con <- episodic_db_connect(dsn)
  on.exit(DBI::dbDisconnect(con))

  delayedAssign(
    "lazy_id",
    as.integer(episodic_db_get_query(con, "SELECT 999 AS id")$id[1])
  )
  expect_equal(episodic_app_derive_state_for_cluster(con, lazy_id), "new")
})
