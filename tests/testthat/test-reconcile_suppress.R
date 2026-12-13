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

# One outbreak, seen at two levels. suppress_setup() builds the pair and
# returns both cluster ids, so each test only has to say how the cases
# are distributed between them.
suppress_setup <- function(child_share = 1, n_children = 1, n_cases = 10) {
  con <- episodic_test_db()
  key <- digest::digest("h", algo = "sha1", serialize = FALSE)
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_institution
      (institution_key, display_name, institution_type, care_line, is_monitored, is_active)
     VALUES (?, 'H', 'hospital', 'second', 1, 1)",
    params = list(key)
  )
  institution_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[
    1
  ]
  run_id <- episodic_db_run_start(con, "h", "a")

  stream <- function(level, ward = NA) {
    episodic_db_stream_upsert(
      con,
      stream_key = episodic_stream_key(
        level,
        "Human bocavirus",
        institution_id = institution_id,
        ward = ward
      ),
      level = level,
      pathogen = "Human bocavirus",
      institution_id = institution_id,
      ward = ward,
      observed_date = "2026-07-06",
      pathogen_id = test_pathogen_id("Human bocavirus")
    )
  }
  cluster <- function(stream_id, n) {
    episodic_db_cluster_insert(
      con,
      stream_id = stream_id,
      first_day = "2026-07-06",
      last_day = "2026-07-19",
      n_cases = n,
      priority_score = 50,
      detector_agreement = 1,
      run_id = run_id
    )
  }

  parent_id <- cluster(stream("pathogen_institution"), n_cases)
  child_ids <- vapply(
    seq_len(n_children),
    function(k) {
      cluster(stream("pathogen_ward", ward = paste0("W", k)), n_cases)
    },
    integer(1)
  )

  # every case belongs to the parent; the children take their share
  case_ids <- vapply(
    seq_len(n_cases),
    function(i) {
      DBI::dbExecute(
        con,
        "INSERT INTO episodic_case
        (source_key, lab_number, patient_key, sample_date, pathogen, pathogen_id, pathogen_reported, care_line, institution_id, first_seen_run)
       VALUES (?, ?, ?, '2026-07-10', 'Human bocavirus', 'T_Human_bocavirus', 'Human bocavirus', 'second', ?, ?)",
        params = list(
          sprintf("C%d", i),
          sprintf("C%d", i),
          sprintf("P%d", i),
          institution_id,
          run_id
        )
      )
      DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]
    },
    numeric(1)
  )
  episodic_db_cluster_case_link_many(con, parent_id, case_ids)
  per_child <- floor(n_cases * child_share / n_children)
  for (k in seq_len(n_children)) {
    taken <- case_ids[seq_len(per_child) + (k - 1) * per_child]
    episodic_db_cluster_case_link_many(con, child_ids[k], taken[!is.na(taken)])
  }

  list(con = con, parent = parent_id, children = child_ids)
}

suppressed_by <- function(con, cluster_id) {
  episodic_db_clusters(
    con,
    include_suppressed = TRUE
  )$suppressed_by[
    episodic_db_clusters(con, include_suppressed = TRUE)$cluster_id ==
      cluster_id
  ]
}

test_that("a child holding most of the parent's cases suppresses the parent", {
  env <- suppress_setup(child_share = 0.9)
  on.exit(DBI::dbDisconnect(env$con))

  episodic_suppress_lattice(env$con, episodic_config_resolve())

  expect_equal(suppressed_by(env$con, env$parent), env$children[1])
  expect_true(is.na(suppressed_by(env$con, env$children[1])))
  # and the queue shows one cluster, not two
  expect_equal(nrow(episodic_db_clusters(env$con, open_only = TRUE)), 1)
})

test_that("a rise spread over several children with no dominant one suppresses the children", {
  env <- suppress_setup(child_share = 0.8, n_children = 4)
  on.exit(DBI::dbDisconnect(env$con))

  episodic_suppress_lattice(env$con, episodic_config_resolve())

  expect_true(is.na(suppressed_by(env$con, env$parent)))
  for (child in env$children) {
    expect_equal(suppressed_by(env$con, child), env$parent)
  }
  expect_equal(nrow(episodic_db_clusters(env$con, open_only = TRUE)), 1)
})

test_that("a child that is neither dominant nor one of several leaves everything standing", {
  # One child holding 60%: over the diffuse threshold, under a dominance
  # threshold of 0.7, and the only child there is. Nothing is a
  # restatement of anything, so both stay. The band exists only where an
  # instance sets dominance above the diffuse threshold; the shipped
  # defaults set it below.
  env <- suppress_setup(child_share = 0.6)
  on.exit(DBI::dbDisconnect(env$con))
  config <- episodic_config_resolve()
  config$suppression$child_dominance_threshold <- 0.7

  episodic_suppress_lattice(env$con, config)

  expect_true(is.na(suppressed_by(env$con, env$parent)))
  expect_true(is.na(suppressed_by(env$con, env$children[1])))
  expect_equal(nrow(episodic_db_clusters(env$con, open_only = TRUE)), 2)
})

test_that("a cluster somebody has assessed is never suppressed out of the queue", {
  # The board's own record of a decision is not something a later run
  # gets to hide.
  env <- suppress_setup(child_share = 0.9)
  on.exit(DBI::dbDisconnect(env$con))
  user_id <- episodic_db_app_user_insert(
    env$con,
    "jdoe",
    "Jane Doe",
    "j@x.nl",
    "hash"
  )
  episodic_app_submit_assessment(
    env$con,
    env$parent,
    user_id,
    verdict = "possible_epidemic",
    rationale = "looked at this one"
  )

  episodic_suppress_lattice(env$con, episodic_config_resolve())

  expect_true(is.na(suppressed_by(env$con, env$parent)))
  # What it would have been filed under is recorded instead, so its
  # dossier can say that the two are the same rise.
  would_be <- function() {
    DBI::dbGetQuery(
      env$con,
      "SELECT would_be_suppressed_by FROM episodic_cluster WHERE cluster_id = ?",
      params = list(env$parent)
    )$would_be_suppressed_by
  }
  expect_equal(would_be(), env$children[1])

  # Recomputed every run: once the child no longer explains the parent,
  # the relation lifts.
  DBI::dbExecute(
    env$con,
    "DELETE FROM episodic_cluster_case WHERE cluster_id = ?",
    params = list(env$children[1])
  )
  episodic_suppress_lattice(env$con, episodic_config_resolve())
  expect_true(is.na(would_be()))
})

test_that("suppression lifts when the picture that justified it changes", {
  env <- suppress_setup(child_share = 0.9)
  on.exit(DBI::dbDisconnect(env$con))
  config <- episodic_config_resolve()

  episodic_suppress_lattice(env$con, config)
  expect_equal(suppressed_by(env$con, env$parent), env$children[1])

  # the ward cluster loses its cases to the rest of the hospital: the
  # rise is no longer local, and the parent has to come back
  DBI::dbExecute(
    env$con,
    "DELETE FROM episodic_cluster_case WHERE cluster_id = ?",
    params = list(env$children[1])
  )
  episodic_suppress_lattice(env$con, config)
  expect_true(is.na(suppressed_by(env$con, env$parent)))
})

test_that("the dossier shows what a cluster suppressed", {
  env <- suppress_setup(child_share = 0.9)
  on.exit(DBI::dbDisconnect(env$con))
  episodic_suppress_lattice(env$con, episodic_config_resolve())

  attached <- episodic_db_clusters_suppressed_by(env$con, env$children[1])
  expect_equal(attached$cluster_id, env$parent)
  expect_equal(attached$level, "pathogen_institution")

  rendered <- as.character(episodic_ui_related_panel(
    env$con,
    env$children[1],
    lang = "en"
  ))
  expect_true(grepl("institution", rendered, ignore.case = TRUE))
  expect_true(grepl("suppressed", rendered, ignore.case = TRUE))
  expect_false(grepl("[[", rendered, fixed = TRUE))

  # It is not a dossier of its own, so the row does not open one - and
  # rather than a link that goes nowhere, the id is marked and says why.
  expect_false(grepl("open_cluster", rendered, fixed = TRUE))
  expect_true(grepl("episodic-id-unlinked", rendered, fixed = TRUE))
  expect_true(grepl(
    episodic_tr(
      "cluster.unlinked.suppressed",
      ref = episodic_tr("dossier.outbreak_ref", id = env$children[1], lang = "en"),
      lang = "en"
    ),
    rendered,
    fixed = TRUE
  ))

  # and it carries the same spine every other cluster table does
  for (key in c(
    "column.cluster",
    "column.period",
    "column.cases",
    "column.duration",
    "column.priority"
  )) {
    expect_true(grepl(episodic_tr(key, lang = "en"), rendered, fixed = TRUE))
  }
})

test_that("a cluster sharing cases with one that stands separately says so, and links to it", {
  # Suppression only collapses within a containment chain. A ward
  # outbreak and a regional rise built partly out of it are two dossiers
  # by design, and an epidemiologist reading either without the other is
  # reading it wrong.
  env <- suppress_setup(child_share = 0.6)
  on.exit(DBI::dbDisconnect(env$con))
  episodic_suppress_lattice(env$con, episodic_config_resolve())

  linked <- episodic_db_clusters_linked_to(env$con, env$parent)
  expect_equal(linked$cluster_id, env$children[1])
  expect_equal(linked$shared_cases, 6)

  # the header names it and can be operated from the keyboard
  chips <- as.character(episodic_ui_linked_chips(linked, lang = "en"))
  expect_true(grepl("Linked to", chips, fixed = TRUE))
  # The shared opener attribute (see inst/app/www/episodic-nav.js) sets the `open_cluster`
  # Shiny input and moves the rail's own highlight, so a chip calls it
  # instead of Shiny.setInputValue('open_cluster', ...) directly.
  opens <- paste0('data-episodic-outbreak="', env$children[1], '"')
  expect_true(grepl(opens, chips, fixed = TRUE))
  # Keyboard access comes from episodic-nav.js's delegated keydown
  # listener, not an inline handler on every chip.
  expect_false(grepl("onkeydown", chips, fixed = TRUE))

  # and the panel carries it, marked as standing separately
  panel <- as.character(episodic_ui_related_panel(
    env$con,
    env$parent,
    lang = "en"
  ))
  expect_true(grepl("linked", panel, ignore.case = TRUE))
  expect_false(grepl("[[", panel, fixed = TRUE))
})

test_that("a suppressed cluster is not also advertised as a link", {
  # It is not a separate dossier: it is this one, seen at another level.
  env <- suppress_setup(child_share = 0.9)
  on.exit(DBI::dbDisconnect(env$con))
  episodic_suppress_lattice(env$con, episodic_config_resolve())

  linked <- episodic_db_clusters_linked_to(env$con, env$children[1])
  expect_equal(nrow(linked), 0)
  expect_null(episodic_ui_linked_chips(linked, lang = "en"))
})

test_that("the header names at most three links and counts the rest", {
  linked <- data.frame(
    cluster_id = 101:105,
    level = "pathogen_institution",
    n_cases = 5,
    shared_cases = 5,
    stringsAsFactors = FALSE
  )
  chips <- as.character(episodic_ui_linked_chips(linked, lang = "en"))
  expect_true(grepl("O-101", chips, fixed = TRUE))
  expect_true(grepl("O-103", chips, fixed = TRUE))
  expect_false(grepl("O-104", chips, fixed = TRUE))
  expect_true(grepl("+2 more", chips, fixed = TRUE))
  expect_null(episodic_ui_linked_chips(linked[0, ], lang = "en"))
})

# ---------------------------------------------------------------------
# What suppression must never do
# ---------------------------------------------------------------------

test_that("a manual cluster neither suppresses nor is suppressed", {
  # A manual cluster's case detail lives in episodic_cluster_manual_case,
  # never in episodic_case, so it has no episodic_cluster_case rows and
  # every share computed for it is zero. Read as "spread thinly across
  # its children" rather than as "unmeasurable", that would let a
  # hand-added cluster with no case data hide every real cluster that
  # happened to overlap it in time.
  env <- suppress_setup(n_cases = 10, n_children = 3, child_share = 0.9)
  on.exit(DBI::dbDisconnect(env$con))

  clusters <- episodic_db_clusters_for_suppression(env$con)
  expect_true(all(clusters$origin == "detected"))
  expect_equal(nrow(clusters), 1 + length(env$children))

  # Turn the parent into a manual cluster and it leaves the picture
  # entirely - the children stand on their own.
  DBI::dbExecute(
    env$con,
    "UPDATE episodic_cluster SET origin = 'manual' WHERE cluster_id = ?",
    params = list(env$parent)
  )
  remaining <- episodic_db_clusters_for_suppression(env$con)
  expect_false(env$parent %in% remaining$cluster_id)

  episodic_suppress_lattice(env$con, episodic_config_resolve(NA))
  for (child_id in env$children) {
    expect_true(is.na(suppressed_by(env$con, child_id)), info = child_id)
  }
  expect_true(is.na(suppressed_by(env$con, env$parent)))
})

test_that("a parent with no linked cases suppresses nothing", {
  # Zero shares are the absence of a measurement, not evidence of a
  # diffuse rise.
  env <- suppress_setup(n_cases = 10, n_children = 3, child_share = 0.9)
  on.exit(DBI::dbDisconnect(env$con))
  DBI::dbExecute(
    env$con,
    "DELETE FROM episodic_cluster_case WHERE cluster_id = ?",
    params = list(env$parent)
  )

  episodic_suppress_lattice(env$con, episodic_config_resolve(NA))
  for (child_id in env$children) {
    expect_true(is.na(suppressed_by(env$con, child_id)), info = child_id)
  }
})

test_that("suppression never chains: a suppressed cluster suppresses nothing further", {
  # `suppressed_by` is followed exactly one step by everything that reads
  # it, so a two-link chain puts a cluster on the dossier of a cluster
  # that is itself out of the queue - and the one at the far end is shown
  # nowhere at all. The geographic chain (area -> province -> region) is
  # where this arises.
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  run_id <- episodic_db_run_start(con, "h", "a")

  geo_stream <- function(level, region_code) {
    episodic_db_stream_upsert(
      con,
      stream_key = episodic_stream_key(
        level,
        "Human bocavirus",
        region_code = region_code
      ),
      level = level,
      pathogen = "Human bocavirus",
      region_code = region_code,
      observed_date = "2026-07-10",
      pathogen_id = test_pathogen_id("Human bocavirus")
    )
  }
  geo_cluster <- function(stream_id, n) {
    episodic_db_cluster_insert(
      con,
      stream_id = stream_id,
      first_day = "2026-07-01",
      last_day = "2026-07-20",
      n_cases = n,
      priority_score = 50,
      detector_agreement = 1,
      run_id = run_id
    )
  }

  area <- geo_cluster(geo_stream("pathogen_area", "AREA-97"), 10)
  province <- geo_cluster(geo_stream("pathogen_province", "PROV"), 10)
  region <- geo_cluster(geo_stream("pathogen_region", "REGION"), 10)

  case_ids <- vapply(seq_len(10), function(i) {
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_case
        (source_key, lab_number, patient_key, sample_date, pathogen, pathogen_id, pathogen_reported, care_line, pc, first_seen_run)
       VALUES (?, ?, ?, '2026-07-10', 'Human bocavirus', 'T_Human_bocavirus', 'Human bocavirus', 'second', '9711', ?)",
      params = list(sprintf("G%d", i), sprintf("G%d", i), sprintf("PG%d", i), run_id)
    )
    DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]
  }, numeric(1))

  # Every level holds the same cases, so the area dominates the province
  # and the province would dominate the region.
  for (id in c(area, province, region)) {
    episodic_db_cluster_case_link_many(con, id, case_ids)
  }

  episodic_suppress_lattice(con, episodic_config_resolve(NA))

  # The area took the province, as it should, and the region too, one
  # step each: the province, now suppressed itself, took nothing.
  expect_equal(suppressed_by(con, province), area)
  expect_equal(suppressed_by(con, region), area)
  expect_true(is.na(suppressed_by(con, area)))
  # Nothing points at a cluster that is itself out of the queue.
  all <- episodic_db_clusters(con, include_suppressed = TRUE)
  suppressors <- all$suppressed_by[!is.na(all$suppressed_by)]
  expect_true(all(is.na(all$suppressed_by[all$cluster_id %in% suppressors])))
})

# ---------------------------------------------------------------------
# How the pass reads and reports
# ---------------------------------------------------------------------

test_that("the pass reads case sets and assessments in batches, not per cluster", {
  env <- suppress_setup(child_share = 0.8, n_children = 4)
  on.exit(DBI::dbDisconnect(env$con))
  local_mocked_bindings(
    episodic_db_cluster_cases = function(...) stop("per-cluster case read"),
    episodic_db_assessment_events = function(...) stop("per-cluster assessment read")
  )

  expect_no_error(suppressMessages(
    episodic_suppress_lattice(env$con, episodic_config_resolve())
  ))
  for (child in env$children) {
    expect_equal(suppressed_by(env$con, child), env$parent)
  }
})

test_that("the pass says what it weighed and what it suppressed", {
  env <- suppress_setup(child_share = 0.9)
  on.exit(DBI::dbDisconnect(env$con))

  lines <- character(0)
  withCallingHandlers(
    episodic_suppress_lattice(env$con, episodic_config_resolve()),
    message = function(m) {
      lines <<- c(lines, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_true(any(grepl("weighing 2 cluster(s) across 1 pathogen(s)", lines, fixed = TRUE)))
  expect_true(any(grepl("19 case link(s) read for 2 cluster(s)", lines, fixed = TRUE)))
  expect_true(any(grepl("1 cluster(s) suppressed (1 parent(s) behind a dominant child", lines, fixed = TRUE)))
})

test_that("a long pass writes progress lines while it runs", {
  env <- suppress_setup(child_share = 0.9)
  on.exit(DBI::dbDisconnect(env$con))

  lines <- character(0)
  withCallingHandlers(
    episodic_suppress_lattice(
      env$con,
      episodic_config_resolve(),
      progress_every = 0
    ),
    message = function(m) {
      lines <<- c(lines, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_true(any(grepl("pathogen 1 of 1", lines, fixed = TRUE)))
})

test_that("a child's containment is the share of its own cases the parent holds", {
  expect_equal(episodic_suppression_containment(1:4, 3:6), 0.5)
  expect_equal(episodic_suppression_containment(1:10, 3:6), 1)
  expect_equal(episodic_suppression_containment(1:4, integer(0)), 0)
})

test_that("a parent's rise is its excess in its detection's window, or all its cases without one", {
  dates <- stats::setNames(as.Date("2026-07-01") + 0:9, 1:10)
  none <- episodic_suppression_windows(data.frame(
    cluster_id = 1L, run_id = 1L, first_day = "2026-07-01",
    last_day = "2026-07-07", n_cases = 4L, expected = NA_real_
  ))
  expect_equal(nrow(none), 0)
  plain <- episodic_suppression_basis(1:10, none, dates)
  expect_equal(plain$rise, 10)
  expect_equal(plain$cases, 1:10)

  window <- episodic_suppression_windows(data.frame(
    cluster_id = c(1L, 1L, 1L),
    run_id = c(1L, 2L, 2L),
    first_day = c("2026-07-01", "2026-07-04", "2026-07-06"),
    last_day = c("2026-07-10", "2026-07-10", "2026-07-10"),
    n_cases = c(10L, 7L, 5L),
    expected = c(1, 3, 4)
  ))
  # The latest run, and of its detections the widest window.
  expect_equal(window$first_day, "2026-07-04")
  measured <- episodic_suppression_basis(1:10, window, dates)
  expect_equal(measured$rise, 4)
  expect_equal(measured$cases, 4:10)

  # A parent its baseline accounts for has a rise of one case, not none.
  covered <- window
  covered$expected <- 9
  expect_equal(episodic_suppression_basis(1:10, covered, dates)$rise, 1)
})

test_that("the batch readers return correctly shaped results for no clusters", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  empty <- episodic_db_cluster_case_ids_batch(con, integer(0))
  expect_equal(nrow(empty), 0)
  expect_true(all(c("cluster_id", "case_id") %in% names(empty)))
  expect_identical(episodic_db_assessed_cluster_ids(con, integer(0)), integer(0))
  expect_equal(nrow(episodic_db_cluster_case_dates_batch(con, integer(0))), 0)
  expect_equal(nrow(episodic_db_cluster_detection_windows(con, integer(0))), 0)
})

# A second parent at the same level, over the same weeks, holding the
# cases given.
suppress_extra_parent <- function(con, key, case_ids) {
  stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = digest::digest(key, algo = "sha1"),
    level = "pathogen_institution",
    pathogen = "Human bocavirus",
    institution_id = NA,
    ward = NA,
    observed_date = "2026-07-06",
    pathogen_id = test_pathogen_id("Human bocavirus")
  )
  cluster_id <- episodic_db_cluster_insert(
    con,
    stream_id = stream_id,
    first_day = "2026-07-06",
    last_day = "2026-07-19",
    n_cases = length(case_ids),
    priority_score = 50,
    detector_agreement = 1,
    run_id = episodic_db_latest_run(con)$run_id
  )
  if (length(case_ids) > 0) {
    episodic_db_cluster_case_link_many(con, cluster_id, case_ids)
  }
  cluster_id
}

suppress_case_ids <- function(con, cluster_id) {
  episodic_db_cluster_case_ids_batch(con, cluster_id)$case_id
}

test_that("a child sharing no case with a parent is not one of its children", {
  # Two ward clusters of the parent's own, each holding a small share, and
  # the same parent weighed against a second parent whose cases are all
  # elsewhere. To that second parent both children overlap in time and
  # share nothing, which is not a rise spread thinly across it.
  env <- suppress_setup(child_share = 0.4, n_children = 2)
  on.exit(DBI::dbDisconnect(env$con))
  elsewhere <- vapply(1:6, function(i) {
    DBI::dbExecute(
      env$con,
      "INSERT INTO episodic_case
        (source_key, lab_number, patient_key, sample_date, pathogen, pathogen_id, pathogen_reported, care_line, first_seen_run)
       VALUES (?, ?, ?, '2026-07-10', 'Human bocavirus', 'T_Human_bocavirus', 'Human bocavirus', 'second', ?)",
      params = list(sprintf("E%d", i), sprintf("E%d", i), sprintf("Q%d", i), episodic_db_latest_run(env$con)$run_id)
    )
    DBI::dbGetQuery(env$con, "SELECT last_insert_rowid() AS id")$id[1]
  }, numeric(1))
  stranger <- suppress_extra_parent(env$con, "stranger", elsewhere)

  n <- episodic_suppress_lattice(env$con, episodic_config_resolve())

  # The children are suppressed by their own parent, and only by it.
  for (child in env$children) {
    expect_equal(suppressed_by(env$con, child), env$parent)
  }
  expect_true(is.na(suppressed_by(env$con, stranger)))
  expect_identical(n, 2L)
})

test_that("children that share nothing with a parent do not make its rise diffuse", {
  # One child of the parent's own, holding 40%, which the parent absorbs.
  # Two more ward clusters overlap in time and share none of the
  # parent's cases; counted as children, they would be suppressed behind
  # a cluster they have nothing to do with.
  env <- suppress_setup(child_share = 0.3, n_children = 1)
  on.exit(DBI::dbDisconnect(env$con))
  strangers <- vapply(c("W-x", "W-y"), function(ward) {
    stream_id <- episodic_db_stream_upsert(
      env$con,
      stream_key = digest::digest(ward, algo = "sha1"),
      level = "pathogen_ward",
      pathogen = "Human bocavirus",
      institution_id = NA,
      ward = ward,
      observed_date = "2026-07-06",
      pathogen_id = test_pathogen_id("Human bocavirus")
    )
    episodic_db_cluster_insert(
      env$con,
      stream_id = stream_id,
      first_day = "2026-07-06",
      last_day = "2026-07-19",
      n_cases = 3,
      priority_score = 50,
      detector_agreement = 1,
      run_id = episodic_db_latest_run(env$con)$run_id
    )
  }, integer(1))

  n <- episodic_suppress_lattice(env$con, episodic_config_resolve())

  expect_identical(n, 1L)
  expect_equal(suppressed_by(env$con, env$children[1]), env$parent)
  for (id in c(env$parent, strangers)) {
    expect_true(is.na(suppressed_by(env$con, id)))
  }
})

test_that("a single flagged child holding under half its parent is part of the parent's rise", {
  # A region whose rise lies mostly outside the one province that crossed
  # its own threshold: one epidemic, filed once, under the region.
  env <- suppress_setup(child_share = 0.3, n_children = 1)
  on.exit(DBI::dbDisconnect(env$con))

  episodic_suppress_lattice(env$con, episodic_config_resolve())

  expect_true(is.na(suppressed_by(env$con, env$parent)))
  expect_equal(suppressed_by(env$con, env$children[1]), env$parent)

  # An instance can still ask for the rise to be seen in several children.
  config <- episodic_config_resolve()
  config$suppression$parent_min_flagged_children <- 2L
  episodic_suppress_lattice(env$con, config)
  expect_true(is.na(suppressed_by(env$con, env$children[1])))
})

test_that("a cluster already suppressed this pass is not suppressed again by a later parent", {
  # Two parents holding the same cases, each with the same four children
  # spread under it. The first parent weighed takes the children; the
  # second finds them taken, rather than overwriting the first.
  env <- suppress_setup(child_share = 0.8, n_children = 4)
  on.exit(DBI::dbDisconnect(env$con))
  second <- suppress_extra_parent(
    env$con,
    "second parent",
    suppress_case_ids(env$con, env$parent)
  )

  n <- episodic_suppress_lattice(env$con, episodic_config_resolve())

  for (child in env$children) {
    expect_equal(suppressed_by(env$con, child), min(env$parent, second))
  }
  expect_identical(n, length(env$children))
})

test_that("an assessed cluster's pane says what it would have been filed under, with a link to it", {
  env <- suppress_setup(child_share = 0.9)
  on.exit(DBI::dbDisconnect(env$con))
  expect_null(episodic_ui_part_of_note(env$con, env$parent, lang = "en"))

  user_id <- episodic_db_app_user_insert(env$con, "jdoe", "Jane Doe", "j@x.nl", "hash")
  episodic_app_submit_assessment(
    env$con,
    env$parent,
    user_id,
    verdict = "possible_epidemic",
    rationale = "looked at this one"
  )
  episodic_suppress_lattice(env$con, episodic_config_resolve())

  note <- as.character(episodic_ui_part_of_note(env$con, env$parent, lang = "en"))
  expect_match(note, "Part of the same rise as", fixed = TRUE)
  expect_match(note, "episodic-chip-link", fixed = TRUE)
  expect_match(note, sprintf("O-%d", env$children[1]), fixed = TRUE)
  expect_null(episodic_ui_part_of_note(env$con, env$children[1], lang = "en"))
})

# ---------------------------------------------------------------------
# A parent's rise, measured against its expectation
# ---------------------------------------------------------------------

# Links a detection with an expectation to a cluster, over the weeks the
# fixture's cases fall in.
suppress_detection <- function(con, cluster_id, n_cases, expected) {
  stream_id <- DBI::dbGetQuery(
    con,
    "SELECT stream_id FROM episodic_cluster WHERE cluster_id = ?",
    params = list(cluster_id)
  )$stream_id
  run_id <- DBI::dbGetQuery(con, "SELECT MIN(run_id) AS id FROM episodic_detection_run")$id
  episodic_db_detection_insert(
    con,
    run_id = run_id,
    stream_id = stream_id,
    detector = "cusum",
    first_day = "2026-07-06",
    last_day = "2026-07-19",
    n_cases = n_cases,
    expected = expected,
    params_json = "{}",
    cluster_id = cluster_id
  )
}

test_that("a child explaining a parent's excess suppresses it, however much background the parent holds", {
  # The ward holds 6 of the institution's 20 cases: under half of them,
  # which counted in cases would file the ward behind the institution.
  # But the institution's baseline expected 15 of the 20, and the ward
  # holds all of the excess.
  env <- suppress_setup(child_share = 0.3, n_cases = 20)
  on.exit(DBI::dbDisconnect(env$con))
  suppress_detection(env$con, env$parent, n_cases = 20, expected = 15)

  episodic_suppress_lattice(env$con, episodic_config_resolve())

  expect_equal(suppressed_by(env$con, env$parent), env$children[1])
  expect_true(is.na(suppressed_by(env$con, env$children[1])))
})

test_that("without an expectation the same parent is weighed on its cases, and the child is part of its rise", {
  env <- suppress_setup(child_share = 0.3, n_cases = 20)
  on.exit(DBI::dbDisconnect(env$con))

  episodic_suppress_lattice(env$con, episodic_config_resolve())

  expect_true(is.na(suppressed_by(env$con, env$parent)))
  expect_equal(suppressed_by(env$con, env$children[1]), env$parent)
})

test_that("a rise the children explain little of is still diffuse when measured against the excess", {
  env <- suppress_setup(child_share = 0.4, n_children = 4, n_cases = 20)
  on.exit(DBI::dbDisconnect(env$con))
  # 20 observed against 2 expected: each ward's 2 cases are a ninth of
  # an excess of 18.
  suppress_detection(env$con, env$parent, n_cases = 20, expected = 2)

  episodic_suppress_lattice(env$con, episodic_config_resolve())

  expect_true(is.na(suppressed_by(env$con, env$parent)))
  for (child in env$children) {
    expect_equal(suppressed_by(env$con, child), env$parent)
  }
})

test_that("levels no fixed pair connects are weighed by the cases they share", {
  # An institution's outbreak and an area alarm holding its cases: no
  # chain runs from institution to area, and the area is a restatement.
  env <- suppress_setup(child_share = 0, n_cases = 10)
  on.exit(DBI::dbDisconnect(env$con))
  con <- env$con
  area_stream <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key("pathogen_area", "Human bocavirus", NA, "AREA-97", NA, NA),
    level = "pathogen_area",
    pathogen = "Human bocavirus",
    care_line = NA,
    region_code = "AREA-97",
    institution_id = NA,
    ward = NA,
    observed_date = "2026-07-06",
    pathogen_id = test_pathogen_id("Human bocavirus")
  )
  run_id <- DBI::dbGetQuery(con, "SELECT MIN(run_id) AS id FROM episodic_detection_run")$id
  area <- episodic_db_cluster_insert(
    con,
    stream_id = area_stream,
    first_day = "2026-07-06",
    last_day = "2026-07-19",
    n_cases = 30,
    priority_score = 50,
    detector_agreement = 1,
    run_id = run_id
  )
  institution_cases <- DBI::dbGetQuery(
    con,
    "SELECT case_id FROM episodic_cluster_case WHERE cluster_id = ?",
    params = list(env$parent)
  )$case_id
  background <- vapply(seq_len(20), function(i) {
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_case
        (source_key, lab_number, patient_key, sample_date, pathogen, pathogen_id, pathogen_reported, care_line, first_seen_run)
       VALUES (?, ?, ?, '2026-07-10', 'Human bocavirus', 'T_Human_bocavirus', 'Human bocavirus', 'first', ?)",
      params = list(sprintf("B%d", i), sprintf("B%d", i), sprintf("Q%d", i), run_id)
    )
    DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]
  }, numeric(1))
  episodic_db_cluster_case_link_many(con, area, c(institution_cases, background))
  suppress_detection(con, area, n_cases = 30, expected = 21)

  episodic_suppress_lattice(con, episodic_config_resolve())

  expect_equal(suppressed_by(con, area), env$parent)
})

test_that("a parent never files a child behind itself that lies mostly outside it", {
  # Pairs are every finer level against every coarser one, finest
  # parents first and nearest children first.
  pairs <- episodic_suppression_pairs()
  expect_length(pairs, 10)
  expect_equal(pairs[[1]], list(child = "pathogen_ward", parent = "pathogen_institution", absorbs = TRUE))
  expect_equal(pairs[[2]], list(child = "pathogen_institution", parent = "pathogen_area", absorbs = FALSE))
  expect_equal(pairs[[10]], list(child = "pathogen_ward", parent = "pathogen_region", absorbs = FALSE))

  # A child sharing one of its ten cases with a parent: a child of it in
  # the sense that it explains a little of its rise, but not inside it.
  expect_equal(episodic_suppression_containment(c(1, 50:60), 1:10), 0.1)

  # Filing children behind a parent follows the containment chains only:
  # a diffuse regional rise never takes a ward or institution outbreak.
  expect_true(episodic_suppression_absorbs("pathogen_ward", "pathogen_institution"))
  expect_true(episodic_suppression_absorbs("pathogen_area", "pathogen_region"))
  expect_false(episodic_suppression_absorbs("pathogen_institution", "pathogen_area"))
  expect_false(episodic_suppression_absorbs("pathogen_ward", "pathogen_region"))
  expect_false(episodic_suppression_absorbs("pathogen_region", "pathogen_area"))
})

test_that("a diffuse regional rise leaves an institution outbreak it holds standing", {
  env <- suppress_setup(child_share = 0, n_cases = 10)
  on.exit(DBI::dbDisconnect(env$con))
  con <- env$con
  region_stream <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key("pathogen_region", "Human bocavirus", NA, "REGION", NA, NA),
    level = "pathogen_region",
    pathogen = "Human bocavirus",
    care_line = NA,
    region_code = "REGION",
    institution_id = NA,
    ward = NA,
    observed_date = "2026-07-06",
    pathogen_id = test_pathogen_id("Human bocavirus")
  )
  run_id <- DBI::dbGetQuery(con, "SELECT MIN(run_id) AS id FROM episodic_detection_run")$id
  region <- episodic_db_cluster_insert(
    con,
    stream_id = region_stream,
    first_day = "2026-07-06",
    last_day = "2026-07-19",
    n_cases = 10,
    priority_score = 50,
    detector_agreement = 1,
    run_id = run_id
  )
  institution_cases <- DBI::dbGetQuery(
    con,
    "SELECT case_id FROM episodic_cluster_case WHERE cluster_id = ?",
    params = list(env$parent)
  )$case_id
  episodic_db_cluster_case_link_many(con, region, institution_cases)
  # The region's excess is 40 and the institution explains a quarter.
  suppress_detection(con, region, n_cases = 50, expected = 10)

  episodic_suppress_lattice(con, episodic_config_resolve())

  expect_true(is.na(suppressed_by(con, env$parent)))
  expect_true(is.na(suppressed_by(con, region)))
})

# ---------------------------------------------------------------------
# One outbreak at several places
# ---------------------------------------------------------------------

test_that("two wards that together make up their institution are filed behind it", {
  # Each ward holds 40% of the institution's rise, enough for either to
  # take the institution alone; together they are 80% of it, so the
  # institution is the one dossier and neither ward stands beside it.
  env <- suppress_setup(child_share = 0.8, n_children = 2)
  on.exit(DBI::dbDisconnect(env$con))

  episodic_suppress_lattice(env$con, episodic_config_resolve())

  expect_true(is.na(suppressed_by(env$con, env$parent)))
  for (child in env$children) {
    expect_equal(suppressed_by(env$con, child), env$parent)
  }
  expect_equal(nrow(episodic_db_clusters(env$con, open_only = TRUE)), 1)
})

test_that("children holding less than the coverage threshold leave the other rules to decide", {
  env <- suppress_setup(child_share = 0.8, n_children = 2)
  on.exit(DBI::dbDisconnect(env$con))
  config <- episodic_config_resolve()
  config$suppression$children_min_coverage <- 0.9

  episodic_suppress_lattice(env$con, config)

  # Without the rule, the first ward dominates and takes the institution,
  # and the second ward stands beside it.
  expect_equal(suppressed_by(env$con, env$parent), env$children[1])
  expect_true(is.na(suppressed_by(env$con, env$children[2])))
})

test_that("the coverage is the share of the parent's cases its children hold between them", {
  expect_equal(episodic_suppression_coverage(1:10, list(1:3, 3:6)), 0.6)
  expect_equal(episodic_suppression_coverage(1:10, list(11:20)), 0)
  expect_equal(episodic_suppression_coverage(integer(0), list(1:3)), 0)
})

# A region holding cases at two care homes and, optionally, background
# elsewhere; the first home also has two ward clusters of its own.
multi_site_setup <- function(background = 0) {
  con <- episodic_test_db()
  run_id <- episodic_db_run_start(con, "h", "a")
  institution <- function(name) {
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_institution
        (institution_key, display_name, institution_type, care_line, is_monitored, is_active)
       VALUES (?, ?, 'ltc_institution', 'first', 1, 1)",
      params = list(digest::digest(name, algo = "sha1", serialize = FALSE), name)
    )
    DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]
  }
  stream <- function(level, institution_id = NA, ward = NA, region_code = NA) {
    episodic_db_stream_upsert(
      con,
      stream_key = episodic_stream_key(
        level,
        "Human bocavirus",
        region_code = region_code,
        institution_id = institution_id,
        ward = ward
      ),
      level = level,
      pathogen = "Human bocavirus",
      region_code = region_code,
      institution_id = institution_id,
      ward = ward,
      observed_date = "2026-07-06",
      pathogen_id = test_pathogen_id("Human bocavirus")
    )
  }
  cluster <- function(stream_id, case_ids) {
    id <- episodic_db_cluster_insert(
      con,
      stream_id = stream_id,
      first_day = "2026-07-06",
      last_day = "2026-07-19",
      n_cases = length(case_ids),
      priority_score = 50,
      detector_agreement = 1,
      run_id = run_id
    )
    episodic_db_cluster_case_link_many(con, id, case_ids)
    id
  }
  cases <- function(prefix, n, institution_id = NA) {
    vapply(seq_len(n), function(i) {
      DBI::dbExecute(
        con,
        "INSERT INTO episodic_case
          (source_key, lab_number, patient_key, sample_date, pathogen, pathogen_id, pathogen_reported, care_line,
           institution_id, first_seen_run)
         VALUES (?, ?, ?, '2026-07-10', 'Human bocavirus', 'T_Human_bocavirus', 'Human bocavirus', 'first', ?, ?)",
        params = list(
          paste0(prefix, i), paste0(prefix, i), paste0("P", prefix, i),
          institution_id, run_id
        )
      )
      DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]
    }, numeric(1))
  }

  home_a <- institution("A")
  home_b <- institution("B")
  at_a <- cases("A", 10, home_a)
  at_b <- cases("B", 8, home_b)
  elsewhere <- cases("X", background)
  ward_1 <- cluster(stream("pathogen_ward", home_a, "W1"), at_a[1:4])
  ward_2 <- cluster(stream("pathogen_ward", home_a, "W2"), at_a[5:8])
  a <- cluster(stream("pathogen_institution", home_a), at_a)
  b <- cluster(stream("pathogen_institution", home_b), at_b)
  region <- cluster(
    stream("pathogen_region", region_code = "REGION"),
    c(at_a, at_b, elsewhere)
  )
  list(con = con, region = region, a = a, b = b, wards = c(ward_1, ward_2))
}

test_that("two care homes inside a regional cluster stay two outbreaks beside one epidemic", {
  # The region is epidemic scale and the homes outbreak scale: each home
  # keeps its own dossier, and the region its own, tied by the epidemic
  # link rather than filed one behind the other. Within the first home,
  # its two wards are one outbreak and are filed behind it.
  env <- multi_site_setup()
  on.exit(DBI::dbDisconnect(env$con))

  episodic_suppress_lattice(env$con, episodic_config_resolve())

  expect_true(is.na(suppressed_by(env$con, env$region)))
  expect_true(is.na(suppressed_by(env$con, env$a)))
  expect_true(is.na(suppressed_by(env$con, env$b)))
  for (ward in env$wards) {
    expect_equal(suppressed_by(env$con, ward), env$a)
  }
  expect_equal(nrow(episodic_db_clusters(env$con, open_only = TRUE)), 3)
})

test_that("within one scale, a parent takes children that took clusters of their own", {
  # With the area and region both outbreak scale, the region may take the
  # two homes, and the wards the first home took are handed up so every
  # cluster points straight at the dossier it is shown on.
  env <- multi_site_setup()
  on.exit(DBI::dbDisconnect(env$con))
  config <- episodic_config_resolve()
  config$scale$epidemic_levels <- character(0)

  episodic_suppress_lattice(env$con, config)

  expect_true(is.na(suppressed_by(env$con, env$region)))
  expect_equal(suppressed_by(env$con, env$a), env$region)
  expect_equal(suppressed_by(env$con, env$b), env$region)
  for (ward in env$wards) {
    expect_equal(suppressed_by(env$con, ward), env$region)
  }
  all <- episodic_db_clusters(env$con, include_suppressed = TRUE)
  suppressors <- all$suppressed_by[!is.na(all$suppressed_by)]
  expect_true(all(is.na(all$suppressed_by[all$cluster_id %in% suppressors])))
  expect_equal(nrow(episodic_db_clusters(env$con, open_only = TRUE)), 1)
})

test_that("a regional cluster that is mostly background leaves the care homes standing", {
  # Eighteen outbreak cases among forty others: the region holds every
  # case of its weeks, and the homes are the actionable signals.
  env <- multi_site_setup(background = 40)
  on.exit(DBI::dbDisconnect(env$con))

  episodic_suppress_lattice(env$con, episodic_config_resolve())

  expect_true(is.na(suppressed_by(env$con, env$a)))
  expect_true(is.na(suppressed_by(env$con, env$b)))
  expect_true(is.na(suppressed_by(env$con, env$region)))
})

test_that("a dossier of several places names each place and its cases", {
  env <- multi_site_setup()
  on.exit(DBI::dbDisconnect(env$con))

  html <- as.character(episodic_ui_places_panel(
    env$con,
    env$region,
    list(level = "pathogen_region"),
    lang = "en"
  ))
  expect_match(html, "Institutions")
  expect_match(html, ">A<")
  expect_match(html, ">B<")

  # One place: broken down within it, as before.
  one <- as.character(episodic_ui_places_panel(
    env$con,
    env$b,
    list(level = "pathogen_institution"),
    lang = "en"
  ))
  expect_false(grepl("Institutions", one))
})

# ---------------------------------------------------------------------
# Concurrent outbreaks of one pathogen
# ---------------------------------------------------------------------

test_that("two homes with the same pathogen in the same weeks name each other", {
  env <- multi_site_setup()
  on.exit(DBI::dbDisconnect(env$con))
  episodic_suppress_lattice(env$con, episodic_config_resolve())

  # The homes share no case: concurrent. The region shares their cases,
  # so it is linked, not concurrent; the wards are filed behind home A.
  expect_equal(episodic_db_clusters_concurrent_with(env$con, env$b)$cluster_id, env$a)
  expect_equal(episodic_db_clusters_concurrent_with(env$con, env$a)$cluster_id, env$b)

  html <- as.character(episodic_ui_concurrent_chips(
    episodic_db_clusters_concurrent_with(env$con, env$b),
    lang = "en"
  ))
  expect_match(html, paste0("At the same time as O-", env$a))
  expect_null(episodic_ui_concurrent_chips(NULL))

  panel <- as.character(episodic_ui_related_panel(env$con, env$b, lang = "en"))
  expect_match(panel, "concurrent")
})

test_that("concurrency is widened by the incubation period, and stops at the scale boundary", {
  env <- multi_site_setup()
  on.exit(DBI::dbDisconnect(env$con))
  con <- env$con
  episodic_suppress_lattice(con, episodic_config_resolve())
  # Move home B's outbreak to five days after home A's ends.
  DBI::dbExecute(
    con,
    "UPDATE episodic_cluster SET first_day = '2026-07-25', last_day = '2026-08-02' WHERE cluster_id = ?",
    params = list(env$b)
  )
  expect_equal(nrow(episodic_db_clusters_concurrent_with(con, env$a)), 0)

  # With an incubation period of up to a week, a case at A could have
  # seeded B: concurrent.
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_pathogen_config (pathogen, incub_max_days) VALUES ('Human bocavirus', 7)"
  )
  expect_equal(episodic_db_clusters_concurrent_with(con, env$a)$cluster_id, env$b)

  # An epidemic has its outbreaks through the epidemic link, not this.
  DBI::dbExecute(con, "UPDATE episodic_cluster SET scale = 'epidemic' WHERE cluster_id = ?", params = list(env$a))
  expect_equal(nrow(episodic_db_clusters_concurrent_with(con, env$a)), 0)
  expect_equal(nrow(episodic_db_clusters_concurrent_with(con, env$b)), 0)
})

test_that("an outbreak of another pathogen in the same weeks is not concurrent", {
  env <- multi_site_setup()
  on.exit(DBI::dbDisconnect(env$con))
  DBI::dbExecute(
    env$con,
    "UPDATE episodic_stream SET pathogen = 'Other pathogen'
      WHERE stream_id = (SELECT stream_id FROM episodic_cluster WHERE cluster_id = ?)",
    params = list(env$b)
  )
  expect_false(env$b %in% episodic_db_clusters_concurrent_with(env$con, env$a)$cluster_id)
})
