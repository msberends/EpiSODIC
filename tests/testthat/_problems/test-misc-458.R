# Extracted from test-misc.R:458

# test -------------------------------------------------------------------------
con <- episodic_test_db()
on.exit(DBI::dbDisconnect(con))
stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key("pathogen_region", "Human bocavirus"),
    level = "pathogen_region",
    pathogen = "Human bocavirus",
    observed_date = "2025-01-10",
    pathogen_id = test_pathogen_id("Human bocavirus")
  )
runs <- vapply(
    c("2025-01-01", "2025-01-02", "2025-01-03"),
    function(d) {
      id <- episodic_db_run_start(con, "h", "a", run_date = d)
      episodic_db_run_finish(con, id, status = "success")
      id
    },
    integer(1)
  )
insert_case <- function(key, sample_date, run_id) {
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_case (source_key, lab_number, patient_key, sample_date,
         pathogen, pathogen_id, pathogen_reported, care_line, first_seen_run)
       VALUES (?, ?, ?, ?, 'Human bocavirus', 'T_Human_bocavirus', 'Human bocavirus', 'second', ?)",
      params = list(key, key, key, sample_date, run_id)
    )
  }
insert_case("A", "2025-01-01", runs[[3]])
completeness <- episodic_triangle_completeness(con, stream_id)
expect_equal(completeness$completeness[completeness$lag_days == 0], 0)
expect_equal(completeness$completeness[completeness$lag_days == 1], 0)
expect_equal(completeness$completeness[completeness$lag_days == 2], 1)
expect_equal(episodic_app_completeness(con, stream_id)$incomplete_days, 2L)
