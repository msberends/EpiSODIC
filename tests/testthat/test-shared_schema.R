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

# A schema EpiSODIC shares with another application.
#
# An ordinary way to deploy: EpiSODIC's tables beside another system's in
# one MySQL schema. Answering "does the database exist" from the presence
# of any table at all makes the co-tenant's tables look like an existing
# EpiSODIC instance in a schema EpiSODIC has never touched.
#
# The SQLite half is testable anywhere; the routing itself needs a server
# with a schema in it, and lives in test-mariadb_live.R.

test_that("migration refuses a database EpiSODIC never created", {
  path <- tempfile(fileext = ".sqlite")
  on.exit(unlink(path))
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "CREATE TABLE brmo_orders (id INTEGER PRIMARY KEY)")
  DBI::dbDisconnect(con)

  # Never stamped: that would leave a database claiming to be current
  # with none of the tables a run needs.
  expect_error(episodic_db_migrate(path), "never created anything in")
  expect_error(episodic_db_migrate(path), "episodic_db_create")

  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  expect_false(DBI::dbExistsTable(con, "episodic_schema_version"))
})

test_that("a database with no schema version is told apart by its core tables", {
  path <- tempfile(fileext = ".sqlite")
  on.exit(unlink(path))
  con <- episodic_db_create(path)
  # The core tables present and the version table gone: a database a
  # pre-release EpiSODIC wrote, refused and never adopted.
  DBI::dbExecute(con, "DROP TABLE episodic_schema_version")
  DBI::dbDisconnect(con)
  expect_error(episodic_db_migrate(path), "pre-release EpiSODIC")
  expect_error(episodic_db_connect(path), "pre-release EpiSODIC")

  # Take core tables away as well, and it is not an EpiSODIC database at
  # all: the refusal names what is missing.
  con <- episodic_db_connect(path, check_schema_version = FALSE)
  DBI::dbExecute(con, "DROP TABLE episodic_cluster_case")
  DBI::dbExecute(con, "DROP TABLE episodic_cluster")
  DBI::dbDisconnect(con)
  expect_error(episodic_db_migrate(path), "`episodic_cluster`")
  expect_error(episodic_db_migrate(path), "never created anything in")
  expect_error(episodic_db_connect(path), "never created anything in")
})

test_that("the core tables are a subset of the schema's own", {
  # A core table renamed in the schema fails here rather than by making
  # every unversioned database read as one EpiSODIC never created.
  expect_true(all(
    episodic_db_core_tables() %in% episodic_db_schema_tables()
  ))
})

test_that("a cluster inserted without saying it was backfilled reads as not backfilled", {
  # NOT NULL DEFAULT 0: a cluster is "not a backfill" unless its run said
  # otherwise, never NULL, because the Performance screen's
  # time-to-detection depends on it.
  path <- tempfile(fileext = ".sqlite")
  on.exit(unlink(path))
  con <- episodic_db_create(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)

  stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key(
      "pathogen_region",
      "Norovirus",
      region_code = "R"
    ),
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
    last_day = "2025-01-10",
    n_cases = 3L,
    priority_score = 0.5,
    detector_agreement = 1L,
    run_id = run_id
  )
  row <- DBI::dbGetQuery(
    con,
    "SELECT opened_in_backfill FROM episodic_cluster WHERE cluster_id = ?",
    params = list(cluster_id)
  )
  expect_equal(as.integer(row$opened_in_backfill[1]), 0L)
})
