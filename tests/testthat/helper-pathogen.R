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


# One laboratory row, and a run over rows, for the tests of pathogen names
# that belong to one another. `marker = NULL` gives a row without the
# column.
marker_case <- function(key,
                        date,
                        pathogen,
                        marker = NULL,
                        patient = paste0("P-", key),
                        ward = "B4",
                        institution = "HOSP-01",
                        pc = "9711") {
  out <- data.frame(
    source_key = key,
    lab_number = paste0("LAB-", key),
    patient_key = patient,
    sample_date = as.Date(date),
    receipt_date = as.Date(date),
    pathogen = pathogen,
    care_line = "second",
    institution_key = institution,
    institution_display_name = paste("Hospital", institution),
    institution_type = "hospital",
    municipality = NA_character_,
    ward = ward,
    specialism = "Interne",
    pc = pc,
    sex = "F",
    age = 70L,
    stringsAsFactors = FALSE
  )
  if (!is.null(marker)) {
    out$marker <- marker
  }
  out
}

marker_run <- function(cases, run_date, path = episodic_test_db_path(), config = NA, pathogens = NA) {
  suppressWarnings(suppressMessages(episodic_run_cron(
    cases = cases,
    db_path = path,
    run_date = as.Date(run_date),
    episodic_config_path = config,
    pathogen_config_path = pathogens
  )))
  path
}

# The clusters on file, with the name each stands under and the name and
# level of the one it is filed behind.
marker_board <- function(path) {
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  out <- DBI::dbGetQuery(
    con,
    "SELECT c.cluster_id, s.pathogen, s.pathogen_id, s.level, c.n_cases, c.suppressed_by
       FROM episodic_cluster c
       INNER JOIN episodic_stream s ON s.stream_id = c.stream_id
      ORDER BY c.cluster_id"
  )
  out$behind <- out$pathogen_id[match(out$suppressed_by, out$cluster_id)]
  out
}

marker_detections <- function(path, detector) {
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(
    con,
    "SELECT s.pathogen_id, s.level, d.n_cases
       FROM episodic_detection d
       INNER JOIN episodic_stream s ON s.stream_id = d.stream_id
      WHERE d.detector = ?",
    params = list(detector)
  )
}

# One hospital's MRSA and S. aureus clusters as reconciliation leaves
# them, without the history a statistical detector needs: a cluster per
# ward (same-place rule) and one for the hospital (CUSUM, with
# `expected`), for each of the two names, over `mrsa` and `other` cases
# per ward. `hospital` and `wards` are the pathogens with a cluster at that
# level. Returns the connection; the caller disconnects it.
marker_mrsa_board <- function(mrsa,
                              other = 0 * mrsa,
                              expected = c(G_MRSA = 0.5, B_STPHY_AURS = 1),
                              hospital = names(expected),
                              wards = names(expected)) {
  con <- episodic_test_db()
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_institution
      (institution_key, display_name, institution_type, care_line, is_monitored, is_active)
     VALUES (?, 'H', 'hospital', 'second', 1, 1)",
    params = list(digest::digest("h", algo = "sha1", serialize = FALSE))
  )
  run_id <- episodic_db_run_start(con, "h", "a")
  first <- as.Date("2025-03-03")
  names <- c(
    G_MRSA = "Methicillin-resistant Staphylococcus aureus",
    B_STPHY_AURS = "Staphylococcus aureus"
  )
  cases <- do.call(rbind, lapply(seq_along(mrsa), function(w) {
    data.frame(
      ward = paste0("W", w),
      pathogen_id = rep(names(names), c(mrsa[w], other[w])),
      stringsAsFactors = FALSE
    )
  }))
  cases$day <- as.character(first + (seq_len(nrow(cases)) - 1) %% 12)
  for (i in seq_len(nrow(cases))) {
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_case
        (source_key, lab_number, patient_key, sample_date, pathogen, pathogen_id,
         pathogen_reported, care_line, institution_id, ward, first_seen_run)
       VALUES (?, ?, ?, ?, ?, ?, ?, 'second', 1, ?, ?)",
      params = list(
        paste0("K", i), paste0("K", i), paste0("P", i), cases$day[i],
        names[[cases$pathogen_id[i]]], cases$pathogen_id[i], names[[cases$pathogen_id[i]]],
        cases$ward[i], run_id
      )
    )
  }
  cluster <- function(pathogen_id, level, ward, members, detector, params, expected) {
    if (length(members) < 3) {
      return(invisible(NULL))
    }
    stream_id <- episodic_db_stream_upsert(
      con,
      stream_key = episodic_stream_key(level, pathogen_id, institution_id = 1L, ward = ward),
      level = level, pathogen = names[[pathogen_id]], institution_id = 1L, ward = ward,
      observed_date = as.character(first), pathogen_id = pathogen_id
    )
    last <- as.character(first + 13)
    cluster_id <- episodic_db_cluster_insert(
      con,
      stream_id = stream_id, first_day = as.character(first), last_day = last,
      n_cases = length(members), priority_score = 50, detector_agreement = 1, run_id = run_id
    )
    episodic_db_cluster_case_link_many(con, cluster_id, members)
    episodic_db_detection_insert(
      con,
      run_id = run_id, stream_id = stream_id, detector = detector,
      first_day = as.character(first), last_day = last, n_cases = length(members),
      expected = expected, params_json = params, cluster_id = cluster_id
    )
  }
  for (id in names(names)) {
    counted <- id == "B_STPHY_AURS" | cases$pathogen_id == id
    for (ward in if (id %in% wards) unique(cases$ward)) {
      cluster(
        id, "pathogen_ward", ward, which(counted & cases$ward == ward),
        "same_place", "{\"rule_n\":3,\"rule_k_days\":14}", NA_real_
      )
    }
    if (id %in% hospital) {
      cluster(id, "pathogen_institution", NA, which(counted), "cusum", "{}", expected[[id]])
    }
  }
  con
}

# What stands on that board, and behind which pathogen the rest is filed.
marker_board_of <- function(con) {
  suppressMessages(episodic_suppress_lattice(con, episodic_config_resolve(episodic_config_path = NA)))
  out <- DBI::dbGetQuery(
    con,
    "SELECT c.cluster_id, s.pathogen_id, s.level, c.n_cases, c.suppressed_by
       FROM episodic_cluster c
       INNER JOIN episodic_stream s ON s.stream_id = c.stream_id
      ORDER BY c.cluster_id"
  )
  out$behind <- out$pathogen_id[match(out$suppressed_by, out$cluster_id)]
  out
}
