# Extracted from test-misc.R:138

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
run1 <- episodic_db_run_start(con, "h", "a", run_date = "2025-01-02")
episodic_db_run_finish(con, run1, status = "success")
run2 <- episodic_db_run_start(con, "h", "a", run_date = "2025-01-03")
episodic_db_run_finish(con, run2, status = "success")
insert_case <- function(key, sample_date, run_id) {
    params <- list(key, key, key, sample_date, run_id)
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_case (source_key, lab_number, patient_key, sample_date,
         pathogen, pathogen_id, pathogen_reported, care_line, first_seen_run)
       VALUES (?, ?, ?, ?, 'Human bocavirus', 'T_Human_bocavirus', 'Human bocavirus', 'second', ?)",
      params = params
    )
  }
insert_case("A", "2025-01-01", run1)
insert_case("B", "2025-01-01", run1)
insert_case("C", "2025-01-01", run2)
completeness <- episodic_triangle_completeness(con, stream_id)
expect_named(completeness, c("lag_days", "completeness"))
expect_true(all(
    completeness$completeness >= 0 & completeness$completeness <= 1
  ))
expect_equal(
    completeness$completeness[completeness$lag_days == 1],
    2 / 3
  )
expect_equal(completeness$completeness[completeness$lag_days == 2], 1)
