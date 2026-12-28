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


# A species with the marker a laboratory reports beside it: read from the
# `marker` column or from the name, counted towards the species and the
# group the marker puts it in, and followed as a pathogen of its own only
# where an instance asks for it.

kp <- "B_KLBSL_PNMN"
ec <- "B_ESCHR_COLI"

read_marker <- function(pathogen_id, marker) {
  episodic_marker_apply(pathogen_id, episodic_pathogen_canonical(pathogen_id)$pathogen, marker)
}

resolved_id <- function(name) {
  out <- episodic_pathogen_resolve(name, con = NULL)
  ifelse(out$status == "resolved", out$pathogen_id, NA_character_)[
    match(episodic_pathogen_key(name), out$name_key)
  ]
}

# ---------------------------------------------------------------------
# Reading a marker
# ---------------------------------------------------------------------

test_that("a marker is read whatever its letter case and in its common spellings", {
  expect_equal(
    episodic_marker_code(c(
      "NDM", "ndm", "NDM-1", "NDM positive", "NDM-positief", "blaNDM-5",
      "OXA-48-like", "oxa48", "OXA-181", "OXA-244", "KPC-2",
      "mecA", "MECA", "vanA", "stx2", "ESBL", "esbl-producing"
    )),
    c(
      rep("NDM", 6), rep("OXA48", 4), "KPC",
      "MECA", "MECA", "VANA", "STX", "ESBL", "ESBL"
    )
  )
  # What the table does not hold is not guessed at.
  expect_true(all(is.na(episodic_marker_code(c(
    "NDM negative", "OXA-48 negative", "carbapenemase negative", "TEM-1", "SHV-12", "foo", "", NA
  )))))
})

test_that("any OXA is a resistance gene, whatever its number", {
  code <- function(x) episodic_marker_code(x)
  expect_equal(code(c("OXA-23", "blaOXA-23-like", "oxa 23 type")), rep("OXA23", 3))
  expect_equal(code(c("OXA-24", "OXA-40", "OXA-24/40")), rep("OXA24", 3))
  expect_equal(code("OXA-58"), "OXA58")
  expect_equal(code(c("OXA", "OXA-143", "OXA-163", "OXA-427-like")), rep("OXA", 4))
  # These two are known, and say nothing about a carbapenemase.
  expect_equal(code(c("OXA-1", "OXA-30", "OXA-51-like", "OXA-66")), c("OXA1", "OXA1", "OXA51", "OXA51"))
  for (case in list(c(ec, "OXA-1"), c("B_ACNTB_BMNN", "OXA-51"))) {
    read <- read_marker(case[1], case[2])
    expect_equal(read$resolved$pathogen_id, case[1])
    expect_equal(read$unread$reason, "no_meaning")
  }
})

test_that("the bare word carbapenemase is the group of its species", {
  same <- function(species, marker) {
    expect_equal(
      read_marker(species, "carbapenemase positive")$resolved$pathogen_id,
      read_marker(species, marker)$resolved$pathogen_id
    )
  }
  same(kp, "CPE")
  same("B_PSDMN_AERG", "CPPA")
  same("B_ACNTB_BMNN", "CPAB")
  expect_equal(read_marker(kp, "carbapenemase; CPE")$resolved$pathogen_id, "M_CPE_B_KLBSL_PNMN")
  expect_equal(read_marker(kp, "carbapenemase; NDM")$resolved$pathogen_id, "M_NDM_B_KLBSL_PNMN")
  expect_equal(resolved_id("Carbapenemase-producing K. pneumoniae"), "M_CPE_B_KLBSL_PNMN")
})

test_that("a marker and a species give the group the case counts towards", {
  group_of <- function(species, marker) {
    id <- read_marker(species, marker)$resolved$pathogen_id
    ancestry <- episodic_pathogen_ancestry(NULL, combined = id)
    c(id[!episodic_is_combined(id)], ancestry$ancestor_id[ancestry$pathogen_id == id])
  }
  for (marker in c("NDM", "KPC", "VIM", "IMP", "OXA-48", "OXA-23", "OXA-372", "CPE", "carbapenemase")) {
    expect_true(all(c("G_CPE", kp) %in% group_of(kp, marker)), info = marker)
  }
  expect_true("G_CPPA" %in% group_of("B_PSDMN_AERG", "VIM"))
  expect_true("G_CPAB" %in% group_of("B_ACNTB_BMNN", "NDM"))
  # Laboratories often report the complex rather than the species.
  expect_true(all(c("G_CPAB", "B_ACNTB_BMNN-C") %in% group_of("B_ACNTB_BMNN-C", "OXA-23")))
  expect_false("G_CPAB" %in% group_of("B_ACNTB_LWFF", "OXA-23"))
  expect_true(all(c("G_ESBL", ec) %in% group_of(ec, "ESBL")))
  expect_true(all(c("G_ESBL", ec) %in% group_of(ec, "CTX-M-15")))
  expect_true(all(c("G_MRSA", "B_STPHY_AURS") %in% group_of("B_STPHY_AURS", "mecA")))
  expect_true("G_MRSA" %in% group_of("B_STPHY_AURS", "mecC"))
  expect_true("G_VRE" %in% group_of("B_ENTRC_FACM", "vanA"))
  expect_true("G_VRE" %in% group_of("B_ENTRC_FCLS", "vanB"))
  expect_true(all(c("G_STEC", ec) %in% group_of(ec, "stx")))
})

test_that("a marker that is not recognised, or means nothing here, is reported and changes nothing", {
  unknown <- read_marker(kp, "foo")
  expect_equal(unknown$resolved$pathogen_id, kp)
  expect_equal(unknown$unread[, c("marker", "reason")], data.frame(marker = "foo", reason = "unknown"))
  # mecA is a marker of S. aureus.
  no_meaning <- read_marker(kp, "mecA")
  expect_equal(no_meaning$resolved$pathogen_id, kp)
  expect_equal(no_meaning$unread$reason, "no_meaning")
  # What can be read beside it still counts.
  mixed <- read_marker(kp, "foo; NDM")
  expect_equal(mixed$resolved$pathogen_id, "M_NDM_B_KLBSL_PNMN")
  expect_equal(mixed$unread$marker, "foo")
})

test_that("an empty marker is no marker", {
  for (marker in c(NA, "", " ", ";", " ; ")) {
    read <- read_marker(kp, marker)
    expect_equal(read$resolved$pathogen_id, kp)
    expect_equal(nrow(read$unread), 0)
  }
})

test_that("every rule of the marker table names a group in the catalogue and gives its source", {
  table <- episodic_pathogen_marker_table()
  expect_true(all(nzchar(table$source)))
  # OXA-1 and OXA-51 are known, and add a case to none.
  expect_setequal(table$marker[is.na(table$group)], c("OXA1", "OXA51"))
  grouped <- table[!is.na(table$group), ]
  expect_true(all(grouped$group %in% episodic_pathogen_catalogue_table()$id))
  expect_false(anyNA(grouped[, c("group_name", "taxon")]))
  spellings <- episodic_pathogen_marker_table(spellings = TRUE)
  expect_true(all(spellings$marker %in% table$marker))
  # One spelling names one marker.
  named <- unique(data.frame(
    marker = spellings$marker, key = episodic_marker_key(spellings$spelling)
  ))
  expect_false(anyDuplicated(named$key) > 0)
})

# ---------------------------------------------------------------------
# The same in the name
# ---------------------------------------------------------------------

test_that("a copied row under a combined name is the marker column written differently", {
  column <- read_marker(kp, "NDM")$resolved$pathogen_id
  expect_equal(
    unique(resolved_id(c(
      "NDM-Klebsiella pneumoniae", "NDM-K. pneumoniae", "ndm k pneumoniae",
      "NDM-1 positive Klebsiella pneumoniae", "NDM-producing K. pneumoniae"
    ))),
    column
  )
  expect_equal(resolved_id("ESBL E. coli"), read_marker(ec, "ESBL")$resolved$pathogen_id)
  expect_equal(
    resolved_id("NDM+ESBL-K. pneumoniae"),
    read_marker(kp, "ESBL; NDM")$resolved$pathogen_id
  )
})

test_that("a combined name is read literally or held, never guessed", {
  names <- c("NDM-S. aureus", "S. aureus MRSA", "NDM K. pneumoniaee", "foo-Klebsiella pneumoniae")
  expect_true(all(is.na(resolved_id(names))))
})

test_that("a marker already in the name adds nothing in the column", {
  # The gene says more than the group: still MRSA.
  gene <- read_marker("G_MRSA", "mecA")$resolved$pathogen_id
  ancestry <- episodic_pathogen_ancestry(NULL, combined = gene)
  expect_true(all(c("G_MRSA", "B_STPHY_AURS") %in% ancestry$ancestor_id[ancestry$pathogen_id == gene]))
  expect_equal(read_marker("G_MRSA", "MRSA")$resolved$pathogen_id, "G_MRSA")
  expect_equal(nrow(read_marker("G_MRSA", "MRSA")$unread), 0)
  expect_equal(read_marker("M_NDM_B_KLBSL_PNMN", "NDM")$resolved$pathogen_id, "M_NDM_B_KLBSL_PNMN")
})

# ---------------------------------------------------------------------
# Several parents
# ---------------------------------------------------------------------

test_that("a case counts towards every pathogen it belongs to, along each line", {
  ancestry <- episodic_pathogen_ancestry(NULL, combined = "M_NDM_B_KLBSL_PNMN")
  mine <- ancestry$ancestor_id[ancestry$pathogen_id == "M_NDM_B_KLBSL_PNMN"]
  expect_true(all(c(kp, "G_CPE") %in% mine))
  expect_false(anyDuplicated(mine) > 0)

  cases <- data.frame(
    case_id = 1:2, patient_key = c("P1", "P1"),
    pathogen = c("NDM-Klebsiella pneumoniae", "Klebsiella pneumoniae"),
    pathogen_id = c("M_NDM_B_KLBSL_PNMN", kp),
    sample_date = c("2025-03-03", "2025-03-04"), stringsAsFactors = FALSE
  )
  config <- data.frame(pathogen = "Klebsiella pneumoniae", episode_days = 30L)
  counted <- episodic_cases_attribute(cases, ancestry, config, followed = character(0))
  # One patient, one episode at the species, whichever row it came in.
  expect_equal(sum(counted$pathogen_id == kp), 1)
  expect_equal(sum(counted$pathogen_id == "G_CPE"), 1)
  # A combination nobody follows is no pathogen of its own.
  expect_false("M_NDM_B_KLBSL_PNMN" %in% counted$pathogen_id)
  followed <- episodic_cases_attribute(cases, ancestry, config, followed = "M_NDM_B_KLBSL_PNMN")
  expect_equal(sum(followed$pathogen_id == "M_NDM_B_KLBSL_PNMN"), 1)
})

# ---------------------------------------------------------------------
# Episodes
# ---------------------------------------------------------------------

test_that("each pathogen takes its own episodes, whichever way the marker came in", {
  days <- c(0, 40, 100, 170, 190, 200)
  sent <- list(
    marker_case("P1", as.Date("2025-01-06") + days, "MRSA"),
    marker_case("P1", as.Date("2025-01-06") + days, "Staphylococcus aureus", marker = "MRSA"),
    marker_case("P1", as.Date("2025-01-06") + days, "Staphylococcus aureus", marker = "mecA")
  )
  for (cases in sent) {
    cases$source_key <- paste0("K", seq_along(days))
    con <- episodic_db_connect(marker_run(cases, "2025-08-04"))
    on_day <- function(id) {
      as.numeric(as.Date(episodic_db_cases_of_pathogen(con, id)$sample_date) - as.Date("2025-01-06"))
    }
    expect_equal(on_day("G_MRSA"), c(0, 190))
    expect_equal(on_day("B_STPHY_AURS"), c(0, 40, 100, 170, 200))
    options <- episodic_app_pathogen_options(con)
    expect_equal(options$n_cases[options$pathogen == "Methicillin-resistant Staphylococcus aureus"], 2)
    expect_equal(options$n_cases[options$pathogen == "Staphylococcus aureus"], 5)
    DBI::dbDisconnect(con)
  }
})

test_that("a history sent again week after week stores what one extract does", {
  config <- data.frame(
    pathogen = c("Staphylococcus aureus", "Methicillin-resistant Staphylococcus aureus"),
    episode_days = c(30L, 180L)
  )
  ancestry <- episodic_pathogen_ancestry(NULL)
  set.seed(3)
  for (i in 1:20) {
    day <- sort(sample(0:500, 9))
    cases <- data.frame(
      case_id = seq_along(day), patient_key = "P", pathogen = config$pathogen[2],
      pathogen_id = "G_MRSA", sample_date = format(as.Date("2024-01-01") + day)
    )
    episodes <- stats::setNames(episodic_pathogen_episodes(cases, ancestry, config), config$pathogen[2])
    expect_setequal(episodes[[1]], c(30, 180))
    at_once <- episodic_cases_deduplicate(cases, config, episodes = episodes)
    stored <- NULL
    for (until in day) {
      new <- episodic_cases_deduplicate(cases[day <= until, ], config, episodes = episodes, stored = stored)
      stored <- rbind(stored, new)
    }
    expect_equal(stored$case_id, at_once$case_id)
    # MRSA's own cases are those its own episode alone would keep.
    counted <- episodic_cases_attribute(stored, ancestry, config)
    expect_setequal(
      counted$case_id[counted$pathogen_id == "G_MRSA"],
      episodic_cases_deduplicate(cases, config)$case_id
    )
  }
})

# ---------------------------------------------------------------------
# A run
# ---------------------------------------------------------------------

test_that("one CPE case is a rare alarm, however the laboratory delivered it", {
  delivered <- list(
    column = marker_case("A1", "2025-03-03", "Klebsiella pneumoniae", marker = "NDM"),
    name = marker_case("A1", "2025-03-03", "NDM-K. pneumoniae"),
    group = marker_case("A1", "2025-03-03", "CPE"),
    copied = rbind(
      marker_case("A1", "2025-03-03", "Klebsiella pneumoniae", patient = "P1"),
      marker_case("A2", "2025-03-03", "NDM-K. pneumoniae", patient = "P1")
    )
  )
  boards <- lapply(delivered, function(cases) {
    path <- marker_run(cases, "2025-03-07")
    alarms <- marker_detections(path, "rare_trigger")
    expect_true("G_CPE" %in% alarms$pathogen_id)
    expect_true(all(alarms$n_cases == 1))
    marker_board(path)
  })
  for (board in boards) {
    standing <- board[is.na(board$suppressed_by), ]
    expect_equal(standing$pathogen_id, "G_CPE")
  }
  # The copied row and the column leave the same board behind.
  shown <- function(board) board[order(board$pathogen_id, board$level), c("pathogen_id", "level", "n_cases", "behind")]
  expect_equal(shown(boards$name), shown(boards$column), ignore_attr = TRUE)
  expect_equal(shown(boards$copied), shown(boards$column), ignore_attr = TRUE)
})

test_that("an NDM cluster across several species shows up as CPE", {
  # One case of each of three species on one ward: no species reaches the
  # same-place rule, CPE does.
  cases <- rbind(
    marker_case("A1", "2025-03-03", "Klebsiella pneumoniae", marker = "NDM-1"),
    marker_case("A2", "2025-03-05", "Escherichia coli", marker = "ndm"),
    marker_case("A3", "2025-03-07", "Enterobacter cloacae", marker = "NDM positive")
  )
  path <- marker_run(cases, "2025-03-14")
  alarms <- marker_detections(path, "same_place")$pathogen_id
  expect_true("G_CPE" %in% alarms)
  expect_false(any(c(kp, ec) %in% alarms))
  board <- marker_board(path)
  standing <- board[is.na(board$suppressed_by), ]
  expect_equal(standing$pathogen_id, "G_CPE")
  expect_equal(standing$n_cases, 3)
})

test_that("an extract without the column, or with it empty, gives the same run", {
  cases <- do.call(rbind, lapply(1:4, function(i) {
    marker_case(paste0("S", i), as.Date("2025-03-03") + i, "Klebsiella pneumoniae")
  }))
  read <- function(cases) {
    path <- marker_run(cases, "2025-03-14")
    con <- episodic_db_connect(path)
    on.exit(DBI::dbDisconnect(con))
    list(
      cases = DBI::dbGetQuery(
        con,
        "SELECT source_key, pathogen, pathogen_id, pathogen_reported, marker FROM episodic_case ORDER BY source_key"
      ),
      board = marker_board(path)
    )
  }
  without <- read(cases)
  expect_true(all(is.na(without$cases$marker)))
  for (empty in c(NA_character_, "", " ; ")) {
    expect_equal(read(transform(cases, marker = empty)), without)
  }
})

test_that("the marker is on file as delivered, and one that cannot be read is said so", {
  cases <- rbind(
    marker_case("A1", "2025-03-03", "Klebsiella pneumoniae", marker = "NDM-1"),
    marker_case("A2", "2025-03-04", "Escherichia coli", marker = "ESBL; foo"),
    marker_case("A3", "2025-03-05", "Escherichia coli", marker = "mecA")
  )
  path <- episodic_test_db_path()
  said <- testthat::capture_messages(suppressWarnings(episodic_run_cron(
    cases = cases, db_path = path, run_date = as.Date("2025-03-07"),
    episodic_config_path = NA, pathogen_config_path = NA
  )))
  expect_true(any(grepl("\"foo\" with Escherichia coli", said, fixed = TRUE)))
  expect_true(any(grepl("\"mecA\" with Escherichia coli", said, fixed = TRUE)))

  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  on_file <- DBI::dbGetQuery(
    con, "SELECT source_key, marker, pathogen_id, pathogen_reported FROM episodic_case ORDER BY source_key"
  )
  expect_equal(on_file$marker, c("NDM-1", "ESBL; foo", "mecA"))
  expect_equal(on_file$pathogen_id, c("M_NDM_B_KLBSL_PNMN", "M_ESBL_B_ESCHR_COLI", ec))
  expect_equal(on_file$pathogen_reported[1], "Klebsiella pneumoniae")
  # Every case still counts towards its species.
  expect_setequal(episodic_db_cases_of_pathogen(con, ec)$source_key, c("A2", "A3"))

  # The Pathogen names screen keeps saying it after the run.
  markers <- episodic_app_pathogen_markers(con)
  expect_equal(markers$unknown[markers$marker == "ESBL; foo"], "foo")
  expect_equal(markers$no_meaning[markers$marker == "mecA"], "mecA")
  panel <- as.character(episodic_ui_pathogen_markers_panel(markers, lang = "en"))
  expect_match(panel, "Not recognised: foo", fixed = TRUE)
  expect_match(panel, "No meaning for this pathogen: mecA", fixed = TRUE)
})

test_that("a marker counts for an instance's own pathogen through its parent", {
  path <- episodic_test_db_path()
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  episodic_db_app_user_insert(con, "admin1", "Admin One", "a@example.org", "hash", is_admin = TRUE)
  add <- function(name) {
    suppressMessages(episodic_pathogen_add(
      path,
      name = name, username = "admin1", parent = "Klebsiella pneumoniae", definition = "test"
    ))
  }
  add("Klebsiella pneumoniae ST307")
  # A species with a marker in front needs no pathogen of its own.
  expect_error(add("CPE-Klebsiella pneumoniae"))

  marker_run(
    marker_case("A1", "2025-03-03", "Klebsiella pneumoniae ST307", marker = "NDM"),
    "2025-03-07",
    path = path
  )
  expect_true("G_CPE" %in% marker_detections(path, "rare_trigger")$pathogen_id)
  expect_equal(episodic_db_cases_of_pathogen(con, kp)$source_key, "A1")
  expect_equal(episodic_db_cases_of_pathogen(con, "L_1")$source_key, "A1")
})

# ---------------------------------------------------------------------
# Combinations followed on request
# ---------------------------------------------------------------------

test_that("no combination has streams of its own unless the instance asks for it", {
  cases <- marker_case("A1", "2025-03-03", "Klebsiella pneumoniae", marker = "NDM")
  streams <- function(path) {
    con <- episodic_db_connect(path)
    on.exit(DBI::dbDisconnect(con))
    unique(DBI::dbGetQuery(con, "SELECT pathogen_id FROM episodic_stream")$pathogen_id)
  }
  expect_false(any(episodic_is_combined(streams(marker_run(cases, "2025-03-07")))))

  config <- tempfile(fileext = ".yaml")
  writeLines(c("rare_trigger:", "  pathogens:", "    - NDM-K. pneumoniae"), config)
  path <- marker_run(cases, "2025-03-07", config = config)
  expect_equal(streams(path)[episodic_is_combined(streams(path))], "M_NDM_B_KLBSL_PNMN")
  # The list replaces the shipped one, so the alarm is this name's own.
  expect_equal(unique(marker_detections(path, "rare_trigger")$pathogen_id), "M_NDM_B_KLBSL_PNMN")
  board <- marker_board(path)
  expect_equal(board$pathogen_id[is.na(board$suppressed_by)], "M_NDM_B_KLBSL_PNMN")

  # From a copied row it is the same pathogen.
  copied <- rbind(
    marker_case("A1", "2025-03-03", "Klebsiella pneumoniae", patient = "P1"),
    marker_case("A2", "2025-03-03", "NDM-K. pneumoniae", patient = "P1")
  )
  other <- marker_board(marker_run(copied, "2025-03-07", config = config))
  expect_equal(other$pathogen_id[is.na(other$suppressed_by)], "M_NDM_B_KLBSL_PNMN")
})

test_that("a combination in the pathogen configuration is followed, with its own settings", {
  pathogens <- tempfile(fileext = ".csv")
  writeLines(c("pathogen,severity_weight", "ESBL-Klebsiella pneumoniae,0.6"), pathogens)
  cases <- do.call(rbind, lapply(1:3, function(i) {
    marker_case(paste0("E", i), as.Date("2025-03-03") + i, "Klebsiella pneumoniae", marker = "ESBL")
  }))
  path <- marker_run(cases, "2025-03-14", pathogens = pathogens)
  board <- marker_board(path)
  expect_equal(board$pathogen_id[is.na(board$suppressed_by)], "M_ESBL_B_KLBSL_PNMN")

  con <- episodic_db_connect(path)
  row <- DBI::dbGetQuery(
    con,
    "SELECT pathogen, severity_weight, episode_days FROM episodic_pathogen_config
      WHERE combined_id = 'M_ESBL_B_KLBSL_PNMN'"
  )
  DBI::dbDisconnect(con)
  expect_equal(row$pathogen, "ESBL-Klebsiella pneumoniae")
  expect_equal(row$severity_weight, 0.6)
  expect_false(is.na(row$episode_days))

  # Taken off the list, it is no longer followed from the next run on.
  marker_run(cases, "2025-03-15", path = path)
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  expect_length(episodic_combined_followed(episodic_db_combined_followed(con)), 0)
})

# ---------------------------------------------------------------------
# The dossier
# ---------------------------------------------------------------------

test_that("a dossier names what else its cases are counted as, and shows species and marker per case", {
  cases <- rbind(
    marker_case("A1", "2025-03-03", "Klebsiella pneumoniae", marker = "NDM"),
    marker_case("A2", "2025-03-05", "NDM-E. coli", marker = NA),
    marker_case("A3", "2025-03-07", "Klebsiella pneumoniae", marker = "NDM")
  )
  path <- marker_run(cases, "2025-03-14")
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  board <- marker_board(path)
  id <- board$cluster_id[is.na(board$suppressed_by)]
  expect_length(id, 1)

  obj <- episodic_cluster_object(con, id, lang = "en")
  expect_true(all(c("Klebsiella pneumoniae", "Escherichia coli") %in% obj$also_counted))
  expect_false(obj$pathogen %in% obj$also_counted)
  # An unfollowed combination is not a pathogen cases are counted as.
  expect_false(any(grepl("NDM", obj$also_counted)))
  line <- as.character(episodic_ui_also_counted(obj$also_counted, lang = "en"))
  expect_match(line, "Cases also counted as: ", fixed = TRUE)
  expect_match(line, "<i>Klebsiella pneumoniae</i>", fixed = TRUE)
  expect_null(episodic_ui_also_counted(character(0), lang = "en"))

  linelist <- episodic_app_linelist(con, id)
  columns <- episodic_app_linelist_columns(linelist, obj$pathogen)
  expect_true(all(c("pathogen", "marker") %in% columns))
  panel <- as.character(episodic_ui_linelist_panel(con, id, obj, lang = "en"))
  expect_match(panel, "NDM-<i>Escherichia coli</i>", fixed = TRUE)

  related <- as.character(episodic_ui_related_panel(con, id, lang = "en"))
  expect_match(related, "Enterobacterales", fixed = TRUE)
  expect_no_match(related, "<i>Enterobacterales</i>", fixed = TRUE)
})

test_that("an epidemic's dossier names what else its cases are counted as too", {
  con <- marker_mrsa_board(c(3, 3, 3))
  on.exit(DBI::dbDisconnect(con))
  board <- marker_board_of(con)
  id <- board$cluster_id[is.na(board$suppressed_by)]
  obj <- episodic_epidemic_object(con, id, lang = "en")
  expect_equal(obj$also_counted, "Staphylococcus aureus")
  header <- as.character(episodic_ui_epidemic_header(obj, state = "new", lang = "en"))
  expect_match(header, "Cases also counted as: <i>Staphylococcus aureus</i>", fixed = TRUE)
})

test_that("only the species in a combined name is set in italics", {
  expect_equal(
    episodic_ui_italicise_taxon(c(
      "NDM+ESBL-Klebsiella pneumoniae", "OXA-48-Escherichia coli", "ESBL-producing Enterobacterales"
    )),
    c(
      "NDM+ESBL-<i>Klebsiella pneumoniae</i>", "OXA-48-<i>Escherichia coli</i>",
      "ESBL-producing Enterobacterales"
    )
  )
})

# ---------------------------------------------------------------------
# The check, and exchange between instances
# ---------------------------------------------------------------------

test_that("the check accepts the column, and points out what it cannot read", {
  cases <- rbind(
    marker_case("A1", "2025-03-03", "Klebsiella pneumoniae", marker = "NDM"),
    marker_case("A2", "2025-03-04", "Escherichia coli", marker = "foo"),
    marker_case("A3", "2025-03-05", "Escherichia coli", marker = "vanA")
  )
  checked <- suppressMessages(episodic_check_cases(cases))
  text <- paste(utils::capture.output(print(checked)), collapse = " ")
  expect_match(text, "foo", fixed = TRUE)
  expect_match(text, "vanA", fixed = TRUE)
  plain <- suppressMessages(episodic_check_cases(cases[, names(cases) != "marker"]))
  expect_no_match(paste(utils::capture.output(print(plain)), collapse = " "), "`marker`", fixed = TRUE)
})

test_that("an exported case carries its marker, and leaving the field out gives nothing away", {
  path <- marker_run(rbind(
    marker_case("A1", "2025-03-03", "Klebsiella pneumoniae", marker = "NDM"),
    marker_case("A2", "2025-03-04", "NDM-K. pneumoniae", marker = NA)
  ), "2025-03-07")
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  exported <- episodic_db_export_cases(con, as.Date("2025-03-01"), as.Date("2025-03-31"))
  exported <- exported[order(exported$source_key), ]
  expect_equal(exported$pathogen, c("Klebsiella pneumoniae", "NDM-Klebsiella pneumoniae"))
  expect_equal(exported$marker, c("NDM", NA))
})

test_that("every taxon name is set in italics, a serovar not", {
  expect_equal(
    episodic_ui_italicise_taxon(c(
      "Salmonella Typhimurium", "C. difficile", "Methicillin-resistant Staphylococcus aureus",
      "Norovirus", "Influenza A virus", "Streptococcus group A", NA
    )),
    c(
      "<i>Salmonella</i> Typhimurium", "<i>C. difficile</i>",
      "Methicillin-resistant <i>Staphylococcus aureus</i>", "<i>Norovirus</i>",
      "Influenza A virus", "<i>Streptococcus</i> group A", NA
    )
  )
})
