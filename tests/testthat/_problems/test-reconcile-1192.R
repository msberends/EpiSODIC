# Extracted from test-reconcile.R:1192

# prequel ----------------------------------------------------------------------
reconcile_setup <- function() {
  con <- episodic_test_db()
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_institution
      (institution_key, display_name, institution_type, care_line, is_monitored, is_active)
     VALUES ('a11fa90cac541318d868206b1c13b9d196afb124', 'Test Hospital', 'hospital', 'second', 1, 1)"
  )
  institution_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[
    1
  ]

  stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key(
      "pathogen_institution",
      "Human bocavirus",
      institution_id = institution_id
    ),
    level = "pathogen_institution",
    pathogen = "Human bocavirus",
    institution_id = institution_id,
    observed_date = "2025-01-01",
    pathogen_id = test_pathogen_id("Human bocavirus")
  )

  list(con = con, institution_id = institution_id, stream_id = stream_id)
}
reconcile_detect <- function(env,
                             run_id,
                             first_day,
                             last_day,
                             n_cases,
                             detector = "same_place") {
  dates <- seq(as.Date(first_day), as.Date(last_day), length.out = n_cases)
  dates <- as.character(as.Date(dates))
  for (i in seq_len(n_cases)) {
    source_key <- sprintf("CASE-%s-%d-%d", first_day, run_id, i)
    DBI::dbExecute(
      env$con,
      "INSERT INTO episodic_case (source_key, lab_number, patient_key, sample_date, pathogen, pathogen_id, pathogen_reported,
        care_line, institution_id, first_seen_run) VALUES (?, ?, ?, ?, 'Human bocavirus', 'T_Human_bocavirus', 'Human bocavirus', 'second', ?, ?)",
      params = list(
        source_key,
        source_key,
        source_key,
        dates[i],
        env$institution_id,
        run_id
      )
    )
  }
  episodic_detection_record(
    env$stream_id,
    detector,
    first_day,
    last_day,
    n_cases
  )
}
noop_priority_score <- function(candidate) 50
noop_has_assessment <- function(cluster_id) FALSE
noop_verdict <- function(cluster_id) NA_character_
reconcile_run <- function(env,
                          run_id,
                          det,
                          case_free_days = 14,
                          close_after_runs = 14,
                          autoclose_unassessed = TRUE,
                          has_assessment_fn = noop_has_assessment,
                          verdict_fn = noop_verdict) {
  episodic_reconcile_stream(
    env$con,
    env$stream_id,
    det,
    case_free_days = case_free_days,
    run_id = run_id,
    close_after_runs = close_after_runs,
    autoclose_unassessed = autoclose_unassessed,
    priority_score_fn = noop_priority_score,
    has_assessment_fn = has_assessment_fn,
    verdict_fn = verdict_fn
  )
}

# test -------------------------------------------------------------------------
con <- episodic_test_db()
on.exit(DBI::dbDisconnect(con))
institution_id <- episodic_test_institution(con, "h-ward")
stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key(
      "pathogen_ward",
      "Norovirus",
      care_line = "second",
      institution_id = institution_id,
      ward = "B4"
    ),
    level = "pathogen_ward",
    pathogen = "Norovirus",
    care_line = "second",
    institution_id = institution_id,
    ward = "B4",
    observed_date = "2025-01-05",
    pathogen_id = test_pathogen_id("Norovirus")
  )
run_id <- episodic_db_run_start(con, "h", "a", run_date = "2025-01-10")
for (i in 1:10) {
    key <- sprintf("W%d", i)
    params <- list(
      key,
      key,
      key,
      institution_id,
      if (i <= 3) "B4" else "C9",
      run_id
    )
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_case (source_key, lab_number, patient_key, sample_date,
         pathogen, pathogen_id, pathogen_reported, care_line, institution_id, ward, first_seen_run)
       VALUES (?, ?, ?, '2025-01-05', 'Norovirus', 'T_Norovirus', 'Norovirus', 'second', ?, ?, ?)",
      params = params
    )
  }
expect_equal(
    episodic_reconcile_case_count(
      con,
      stream_id,
      "2025-01-01",
      "2025-01-09",
      data.frame(n_cases = 3L),
      data.frame(n_cases = 3L)
    ),
    3L
  )
