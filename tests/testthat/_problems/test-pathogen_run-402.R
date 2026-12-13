# Extracted from test-pathogen_run.R:402

# prequel ----------------------------------------------------------------------
pathogen_run_case <- function(source_key,
                              sample_date,
                              pathogen = "Norovirus",
                              patient_key = paste0("P-", source_key),
                              ward = "B4") {
  data.frame(
    source_key = source_key,
    lab_number = paste0("LAB-", source_key),
    patient_key = patient_key,
    sample_date = as.Date(sample_date),
    receipt_date = as.Date(sample_date),
    pathogen = pathogen,
    care_line = "second",
    institution_key = "HOSP-01",
    institution_display_name = "Hospital",
    institution_type = "hospital",
    municipality = NA_character_,
    ward = ward,
    specialism = "Interne",
    pc = "9711",
    sex = "F",
    age = 70L,
    stringsAsFactors = FALSE
  )
}
pathogen_run <- function(path, cases, run_date, ...) {
  suppressMessages(episodic_run_cron(
    cases = cases,
    db_path = path,
    run_date = as.Date(run_date),
    episodic_config_path = NA,
    pathogen_config_path = NA,
    ...
  ))
}
pathogen_run_admin <- function(path) {
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  episodic_db_app_user_insert(con, "admin1", "Admin One", "a@example.org", "hash", is_admin = TRUE)
}

# test -------------------------------------------------------------------------
path <- episodic_test_db_path()
pathogen_run(path, rbind(
    pathogen_run_case("K1", "2025-01-02"),
    pathogen_run_case("K2", "2025-01-03", pathogen = "MRSA")
  ), "2025-01-10")
con <- episodic_db_connect(path)
on.exit(DBI::dbDisconnect(con))
streams <- DBI::dbGetQuery(con, "SELECT * FROM episodic_stream")
expect_setequal(unique(streams$pathogen_id), c("V_NORO", "G_MRSA"))
