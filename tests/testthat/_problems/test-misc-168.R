# Extracted from test-misc.R:168

# test -------------------------------------------------------------------------
con <- episodic_test_db()
on.exit(DBI::dbDisconnect(con))
stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key("pathogen_region", "Human bocavirus"),
    level = "pathogen_region",
    pathogen = "Human bocavirus",
    observed_date = "2025-01-05",
    pathogen_id = test_pathogen_id("Human bocavirus")
  )
failed <- episodic_db_run_start(con, "h", "a", run_date = "2025-01-02")
episodic_db_run_finish(con, failed, status = "failed")
ok <- episodic_db_run_start(con, "h", "a", run_date = "2025-01-03")
episodic_db_run_finish(con, ok, status = "success")
params <- list(ok)
DBI::dbExecute(
    con,
    "INSERT INTO episodic_case (source_key, lab_number, patient_key, sample_date,
       pathogen, pathogen_id, pathogen_reported, care_line, first_seen_run)
     VALUES ('A', 'A', 'A', '2025-01-01', 'Human bocavirus', 'T_Human_bocavirus', 'Human bocavirus', 'second', ?)",
    params = params
  )
completeness <- episodic_triangle_completeness(con, stream_id)
expect_equal(completeness$lag_days, 2L)
expect_equal(completeness$completeness, 1)
