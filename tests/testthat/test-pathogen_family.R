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

# A case counts towards its own pathogen and every pathogen it belongs
# to, through the catalogue's parents and an admin's own; the run and
# every read of a pathogen's cases count it the same way, and a cluster
# of the one and of the other are weighed as one rise.

pathogen_family_case <- function(source_key, sample_date, pathogen,
                                 patient_key = paste0("P-", source_key)) {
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
    ward = "B4",
    specialism = "Interne",
    pc = "9711",
    sex = "F",
    age = 70L,
    stringsAsFactors = FALSE
  )
}

family_case <- function(case_id, patient_key, pathogen_id, sample_date, pathogen = NA_character_) {
  data.frame(
    case_id = case_id,
    patient_key = patient_key,
    pathogen = pathogen,
    pathogen_id = pathogen_id,
    sample_date = sample_date,
    stringsAsFactors = FALSE
  )
}

test_that("a pathogen belongs to its catalogue parent and on up, never an AMR species to its genus", {
  ancestry <- episodic_pathogen_ancestry(NULL)
  expect_equal(ancestry$ancestor_id[ancestry$pathogen_id == "V_NOROGII"], "V_NORO")
  expect_equal(ancestry$ancestor[ancestry$pathogen_id == "V_NOROGII"], "Norovirus")
  expect_equal(ancestry$ancestor_id[ancestry$pathogen_id == "G_MRSA"], "B_STPHY_AURS")
  expect_equal(ancestry$ancestor[ancestry$pathogen_id == "G_CPE"], "Enterobacterales")
  expect_false("B_KLBSL_PNMN" %in% ancestry$pathogen_id)
  expect_false("B_STPHY_AURS" %in% ancestry$pathogen_id)
  expect_setequal(
    episodic_pathogen_family("V_NORO", ancestry),
    c("V_NORO", ancestry$pathogen_id[ancestry$ancestor_id == "V_NORO"])
  )
})

test_that("an admin's own pathogen belongs to its parent, along the whole chain", {
  path <- episodic_test_db_path()
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  user_id <- episodic_db_app_user_insert(con, "admin1", "Admin One", "a@example.org", "hash", is_admin = TRUE)
  id <- episodic_pathogen_custom_record(con, "Norovirus GII.4 Sydney", user_id, parent = "Norovirus genogroup II")
  ancestry <- episodic_pathogen_ancestry(con)
  expect_equal(ancestry$ancestor_id[ancestry$pathogen_id == id], c("V_NOROGII", "V_NORO"))
})

test_that("pathogens that belong to each other in a circle stop, rather than count forever", {
  local_mocked_bindings(episodic_pathogen_custom = function(con) {
    data.frame(
      pathogen_id = c("L_1", "L_2"), name = c("One", "Two"), parent_id = c("L_2", "L_1"),
      definition = NA, created_at = NA, username = NA, stringsAsFactors = FALSE
    )
  })
  expect_error(episodic_pathogen_ancestry(NULL), "in a circle")
})

test_that("a case counts towards each pathogen it belongs to, once per patient episode there", {
  ancestry <- episodic_pathogen_ancestry(NULL)
  config <- data.frame(pathogen = "Norovirus", episode_days = 14)
  cases <- rbind(
    # One patient, genogroup I and II in one week: one Norovirus case.
    family_case(1, "A", "V_NOROGII", "2025-01-01", "Norovirus genogroup II"),
    family_case(2, "A", "V_NOROGI", "2025-01-05", "Norovirus genogroup I"),
    # A Norovirus case of its own, and a genogroup II case in its
    # episode: the own case stands, the other is not counted again.
    family_case(3, "B", "V_NORO", "2025-01-10", "Norovirus"),
    family_case(4, "B", "V_NOROGII", "2025-01-03", "Norovirus genogroup II"),
    # Two genogroup II episodes far apart: two Norovirus cases.
    family_case(5, "C", "V_NOROGII", "2025-01-01", "Norovirus genogroup II"),
    family_case(6, "C", "V_NOROGII", "2025-03-01", "Norovirus genogroup II"),
    # A species of AMR counts only as itself.
    family_case(7, "D", "B_KLBSL_PNMN", "2025-01-01", "Klebsiella pneumoniae")
  )
  out <- episodic_cases_attribute(cases, ancestry, config)
  expect_equal(nrow(out[is.na(out$counted_from), ]), nrow(cases))
  up <- out[!is.na(out$counted_from), ]
  expect_true(all(up$pathogen == "Norovirus" & up$pathogen_id == "V_NORO"))
  expect_setequal(up$case_id, c(1, 5, 6))
  expect_equal(up$counted_from[up$case_id == 1], "V_NOROGII")

  # 14 days apart is a new episode, as AMR::get_episode() takes it.
  apart <- rbind(
    family_case(1, "A", "V_NOROGII", "2025-01-01", "Norovirus genogroup II"),
    family_case(2, "A", "V_NOROGI", "2025-01-15", "Norovirus genogroup I")
  )
  expect_equal(sum(!is.na(episodic_cases_attribute(apart, ancestry, config)$counted_from)), 2)

  expect_error(
    episodic_cases_attribute(cases[, c("case_id", "pathogen_id")], ancestry, config),
    "patient_key"
  )
})

test_that("a run counts genogroup II towards Norovirus, and the dashboard reads the same cases", {
  path <- episodic_test_db_path()
  cases <- rbind(
    pathogen_family_case("K1", "2025-01-02", "Norovirus genogroup II"),
    pathogen_family_case("K2", "2025-01-03", "Norovirus genogroup II"),
    pathogen_family_case("K3", "2025-01-04", "Norovirus"),
    # The same patient as K1, a few days on: one Norovirus episode.
    pathogen_family_case("K4", "2025-01-06", "Norovirus genogroup I", patient_key = "P-K1")
  )
  suppressMessages(episodic_run_cron(
    cases = cases,
    db_path = path,
    run_date = as.Date("2025-01-10"),
    episodic_config_path = NA,
    pathogen_config_path = NA
  ))
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  streams <- DBI::dbGetQuery(con, "SELECT stream_id, pathogen, pathogen_id, level FROM episodic_stream")
  expect_true("V_NORO" %in% streams$pathogen_id)
  expect_true("V_NOROGII" %in% streams$pathogen_id)

  norovirus <- episodic_db_cases_of_pathogen(con, "V_NORO")
  keys <- DBI::dbGetQuery(con, "SELECT case_id, source_key FROM episodic_case")
  expect_setequal(keys$source_key[match(norovirus$case_id, keys$case_id)], c("K1", "K2", "K3"))
  expect_true(all(norovirus$pathogen == "Norovirus"))
  expect_equal(nrow(episodic_db_cases_for_pathogen(con, "Norovirus")), 3)

  ward <- streams$stream_id[streams$pathogen_id == "V_NORO" & streams$level == "pathogen_ward"]
  expect_length(ward, 1)
  in_stream <- episodic_db_cases_for_stream_id(con, ward, columns = c("case_id", "sample_date"))
  expect_setequal(in_stream$case_id, norovirus$case_id)
})

test_that("a Norovirus cluster that is a genogroup II cluster counted again is filed behind it", {
  path <- episodic_test_db_path()
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  run_id <- episodic_db_run_start(con, "h", "a")
  institution_id <- {
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_institution
        (institution_key, display_name, institution_type, care_line, is_monitored, is_active)
       VALUES (?, 'H', 'hospital', 'second', 1, 1)",
      params = list(digest::digest("h", algo = "sha1", serialize = FALSE))
    )
    DBI::dbGetQuery(con, "SELECT MAX(institution_id) AS id FROM episodic_institution")$id
  }
  stream <- function(pathogen, pathogen_id) {
    episodic_db_stream_upsert(
      con,
      stream_key = episodic_stream_key("pathogen_institution", pathogen_id, institution_id = institution_id),
      level = "pathogen_institution",
      pathogen = pathogen,
      institution_id = institution_id,
      ward = NA,
      observed_date = "2025-01-06",
      pathogen_id = pathogen_id
    )
  }
  cluster <- function(stream_id) {
    episodic_db_cluster_insert(
      con,
      stream_id = stream_id, first_day = "2025-01-06", last_day = "2025-01-19",
      n_cases = 10, priority_score = 50, detector_agreement = 1, run_id = run_id
    )
  }
  norovirus <- cluster(stream("Norovirus", "V_NORO"))
  genogroup <- cluster(stream("Norovirus genogroup II", "V_NOROGII"))
  ids <- vapply(seq_len(10), function(i) {
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_case
        (source_key, lab_number, patient_key, sample_date, pathogen, pathogen_id, pathogen_reported, care_line, institution_id, first_seen_run)
       VALUES (?, ?, ?, '2025-01-08', 'Norovirus genogroup II', 'V_NOROGII', 'GII', 'second', ?, ?)",
      params = list(sprintf("G%d", i), sprintf("G%d", i), sprintf("Q%d", i), institution_id, run_id)
    )
    DBI::dbGetQuery(con, "SELECT MAX(case_id) AS id FROM episodic_case")$id
  }, numeric(1))
  episodic_db_cluster_case_link_many(con, norovirus, ids)
  episodic_db_cluster_case_link_many(con, genogroup, ids)

  suppressMessages(episodic_suppress_lattice(con, episodic_config_resolve(episodic_config_path = NA)))

  by <- DBI::dbGetQuery(con, "SELECT cluster_id, suppressed_by FROM episodic_cluster")
  expect_equal(by$suppressed_by[by$cluster_id == norovirus], genogroup)
  expect_true(is.na(by$suppressed_by[by$cluster_id == genogroup]))
})
