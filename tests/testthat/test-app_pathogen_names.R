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


# The Pathogen names screen (admins only, in the card, the render and
# every handler) and the bar every reader sees while names wait.

app_pathogen_names_setup <- function(env = parent.frame()) {
  setup <- app_read_setup()
  con <- setup$con
  db_path <- con@dbname
  run_id <- episodic_db_latest_run(con)$run_id
  users <- list(
    admin = episodic_db_app_user_insert(con, "admin1", "Admin One", "a@x.nl", sodium::password_store("adminpass1"), is_admin = TRUE),
    epi = episodic_db_app_user_insert(con, "epi1", "Epi One", "e@x.nl", sodium::password_store("epipass111"))
  )
  DBI::dbExecute(con, "UPDATE episodic_app_user SET must_change = 0")
  names <- episodic_pathogen_resolve(c("Norovirus", "Mazelenvirus IgM", "Some local bug"), rare = "Measles virus")
  episodic_pathogen_registry_write(con, names, run_id)
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_case_held (source_key, name_key, sample_date, case_json, held_run_id)
     VALUES ('H1', 'mazelenvirus igm', '2025-01-10', '{}', ?), ('H2', 'some local bug', '2025-01-11', '{}', ?)",
    params = list(run_id, run_id)
  )
  episodic_pathogen_registry_write(con, names, run_id)
  DBI::dbDisconnect(con)
  withr::defer(unlink(db_path), envir = env)
  list(db_path = db_path, users = users)
}

app_pathogen_names_sign_in <- function(session, username, password) {
  session$setInputs(auth_username_val = username, auth_password_val = password)
  session$setInputs(auth_login_submit = 1)
  session$flushReact()
}

test_that("the bar says how many names wait and how many cases are not counted, urgent when a rare pathogen may be among them", {
  pending <- list(n_names = 2L, n_cases = 3L, n_urgent = 1L, n_pending = 0L)
  bar <- as.character(episodic_ui_pathogen_banner(pending, is_admin = FALSE, lang = "en"))
  expect_match(bar, "episodic-action-banner-urgent", fixed = TRUE)
  expect_match(bar, "2 pathogen names", fixed = TRUE)
  expect_match(bar, "3 cases", fixed = TRUE)
  expect_match(bar, episodic_tr("pathogen_names.banner.ask_admin", lang = "en"), fixed = TRUE)
  admin_bar <- as.character(episodic_ui_pathogen_banner(pending, is_admin = TRUE, lang = "en"))
  expect_match(admin_bar, 'data-episodic-nav="pathogen_names"', fixed = TRUE)
  expect_null(episodic_ui_pathogen_banner(
    list(n_names = 0L, n_cases = 0L, n_urgent = 0L, n_pending = 0L),
    is_admin = TRUE, lang = "en"
  ))
})

test_that("a decision waiting for a run is announced without asking to decide again", {
  pending <- list(n_names = 0L, n_cases = 0L, n_urgent = 0L, n_pending = 1L)
  bar <- as.character(episodic_ui_pathogen_banner(pending, is_admin = TRUE, lang = "nl"))
  expect_match(bar, "De volgende run past 1 besluit", fixed = TRUE)
  expect_false(grepl("data-episodic-nav", bar, fixed = TRUE))
})

test_that("a name with a decision no run has applied yet no longer waits", {
  names <- data.frame(
    status = c("held", "held", "resolved", "resolved"),
    method = c("uncertain", "uncertain", "decision", "amr"),
    pathogen_id = c(NA, NA, "V_MEV", "B_ESCHR_COLI"),
    decision = c("pathogen", NA, "pathogen", "review"),
    decided_id = c("V_MEV", NA, "V_MEV", NA)
  )
  expect_equal(episodic_pathogen_decision_pending(names), c(TRUE, FALSE, FALSE, FALSE))
})

test_that("the Pathogen names card is an admin's only", {
  instance <- list(
    counts = list(streams = 1L, runs = 1L, users = 1L, clusters = 0L),
    archive_outbreaks = 0L, archive_epidemics = 0L, overall_ppv = NA_real_, version = "1.0.0",
    pathogen_names_waiting = 2L
  )
  expect_false(grepl('data-episodic-nav="pathogen_names"', as.character(episodic_ui_instance_screen(instance, lang = "en")), fixed = TRUE))
  admin <- data.frame(user_id = 1L, is_admin = 1L)
  card <- as.character(episodic_ui_instance_screen(instance, current_user = admin, lang = "en"))
  expect_true(grepl('data-episodic-nav="pathogen_names"', card, fixed = TRUE))
  expect_true(grepl("2 pathogen names awaiting a decision", card, fixed = TRUE))
  expect_identical(episodic_app_nav_group("pathogen_names"), "instance")
})

test_that("a non-admin sees the bar but not the screen, and cannot decide", {
  skip_if_not_installed("sodium")
  setup <- app_pathogen_names_setup()
  server <- episodic_app_server_factory(setup$db_path, lang = "en")
  shiny::testServer(server, {
    app_pathogen_names_sign_in(session, "epi1", "epipass111")
    session$setInputs(nav_view = "pathogen_names")
    session$flushReact()
    expect_match(paste(output$pathogen_banner, collapse = ""), "2 pathogen names", fixed = TRUE)
    expect_match(paste(output$pathogen_names_screen, collapse = ""), episodic_tr("settings.no_access", lang = "en"), fixed = TRUE)
    session$setInputs(pathogen_names_action = list(action = "exclude", name = "Some local bug", nonce = 1))
    session$flushReact()
    DBI::dbDisconnect(con)
  })
  con <- episodic_db_connect(setup$db_path)
  on.exit(DBI::dbDisconnect(con))
  expect_equal(nrow(episodic_pathogen_decisions(con)), 0)
})

test_that("an admin decides on a name, adds a pathogen and withdraws a decision from the screen", {
  skip_if_not_installed("sodium")
  setup <- app_pathogen_names_setup()
  server <- episodic_app_server_factory(setup$db_path, lang = "en")
  shiny::testServer(server, {
    app_pathogen_names_sign_in(session, "admin1", "adminpass1")
    session$setInputs(nav_view = "pathogen_names")
    session$flushReact()
    screen <- paste(output$pathogen_names_screen, collapse = "")
    expect_match(screen, "Mazelenvirus IgM", fixed = TRUE)
    expect_match(screen, "Measles virus", fixed = TRUE)
    expect_match(screen, episodic_tr("pathogen_names.urgent", lang = "en"), fixed = TRUE)
    # Without run.command the screen says the next scheduled run applies it.
    expect_match(screen, "run.command", fixed = TRUE)
    # The introduction links to the AMR package it names.
    expect_match(screen, 'href="https://amr-for-r.org"', fixed = TRUE)
    # The list shows a pathogen by the name the reader knows, and carries
    # the stored name the decision is matched on.
    expect_match(screen, '<option value="Measles virus" data-pathogen="Measles virus"></option>', fixed = TRUE)

    session$setInputs(pathogen_names_action = list(action = "assign", name = "Mazelenvirus IgM", pathogen = "Measles virus", nonce = 1))
    session$flushReact()
    expect_match(
      paste(output$pathogen_names_screen, collapse = ""),
      episodic_tr("pathogen_names.done.assign", name = "Mazelenvirus IgM", lang = "en"),
      fixed = TRUE
    )
    expect_match(paste(output$pathogen_banner, collapse = ""), "1 pathogen name", fixed = TRUE)

    session$setInputs(pathogen_names_action = list(action = "add", name = "Local bug", parent = "", definition = "Seen only here", nonce = 2))
    session$setInputs(pathogen_names_action = list(action = "assign", name = "Some local bug", pathogen = "Local bug", nonce = 3))
    session$flushReact()
    expect_false(grepl("episodic-action-banner\"", paste(output$pathogen_banner, collapse = ""), fixed = TRUE))

    session$setInputs(pathogen_names_action = list(action = "assign", name = "Some local bug", pathogen = "No such thing", nonce = 4))
    session$flushReact()
    expect_match(paste(output$pathogen_names_screen, collapse = ""), "neither a pathogen id nor a name", fixed = TRUE)
    DBI::dbDisconnect(con)
  })
  con <- episodic_db_connect(setup$db_path)
  on.exit(DBI::dbDisconnect(con))
  decisions <- episodic_pathogen_decisions(con)
  expect_setequal(decisions$pathogen_id, c("V_MEV", "L_1"))
  expect_equal(unique(decisions$username), "admin1")
  expect_equal(episodic_pathogen_custom(con)$definition, "Seen only here")
})

test_that("an admin applies every box at once; a box that names no pathogen keeps its name waiting", {
  skip_if_not_installed("sodium")
  setup <- app_pathogen_names_setup()
  server <- episodic_app_server_factory(setup$db_path, lang = "en")
  shiny::testServer(server, {
    app_pathogen_names_sign_in(session, "admin1", "adminpass1")
    session$setInputs(nav_view = "pathogen_names")
    session$flushReact()
    screen <- paste(output$pathogen_names_screen, collapse = "")
    # The per-row buttons stay; the one for all boxes comes beside them.
    expect_match(screen, "episodic-pathogen-assign-all", fixed = TRUE)
    expect_match(screen, episodic_tr("pathogen_names.action.assign", lang = "en"), fixed = TRUE)
    expect_match(screen, "episodic-pathogen-held", fixed = TRUE)

    session$setInputs(pathogen_names_action = list(
      action = "assign_all",
      names = list("Mazelenvirus IgM", "Some local bug"),
      pathogens = list("Measles virus", "No such thing"),
      nonce = 1
    ))
    session$flushReact()
    screen <- paste(output$pathogen_names_screen, collapse = "")
    expect_match(screen, "Decisions taken: 1.", fixed = TRUE)
    expect_match(screen, "Some local bug (", fixed = TRUE)
    DBI::dbDisconnect(con)
  })
  con <- episodic_db_connect(setup$db_path)
  on.exit(DBI::dbDisconnect(con))
  decisions <- episodic_pathogen_decisions(con)
  expect_equal(decisions$reported, "Mazelenvirus IgM")
  expect_equal(decisions$pathogen_id, "V_MEV")
})

test_that("the run command is a single string or absent", {
  expect_null(episodic_app_run_command(list(run = list(command = NULL))))
  expect_equal(episodic_app_run_command(list(run = list(command = "Rscript run.R"))), "Rscript run.R")
  expect_error(episodic_app_run_command(list(run = list(command = c("a", "b")))), "single command")
})

test_that("the run button starts the configured command in a process of its own, writing its output to a log", {
  log <- tempfile(fileext = ".log")
  process <- episodic_app_run_start("echo started", log)
  process$wait(10000)
  expect_equal(process$get_exit_status(), 0L)
  expect_equal(readLines(log), "started")
})

test_that("All names lists every name alphabetically, one page at a time", {
  n <- episodic_pathogen_names_page_size + 5L
  names <- data.frame(
    name_key = sprintf("k%03d", seq_len(n)),
    reported = c("zeta", "Alpha", "beta", sprintf("name %03d", seq_len(n - 3L))),
    status = "resolved", method = "amr", pathogen_id = "B_ESCHR_COLI",
    pathogen = "Escherichia coli", suggestion_id = NA_character_, suggestion = NA_character_,
    suggestion_score = NA_real_, urgent = FALSE, n_held = 0L, flag = NA_character_,
    decision = NA_character_, decided_id = NA_character_, decided_by = NA_character_,
    decided_at = NA_character_, note = NA_character_, pending = FALSE,
    stringsAsFactors = FALSE
  )
  first <- as.character(episodic_ui_pathogen_names_all(names, page = 1L, lang = "en"))
  expect_match(first, "pathogen_names_page_select", fixed = TRUE)
  expect_lt(regexpr("Alpha", first), regexpr("beta", first))
  expect_false(grepl("zeta", first, fixed = TRUE))
  last <- as.character(episodic_ui_pathogen_names_all(names, page = 99L, lang = "en"))
  expect_match(last, "zeta", fixed = TRUE)
  expect_match(last, "Page 2 of 2", fixed = TRUE)
})

test_that("a suggestion's score names no package and links to the function that computed it", {
  names <- data.frame(
    name_key = "s aureus mrsa", reported = "S. aureus MRSA", status = "held",
    method = "uncertain", pathogen_id = NA_character_, pathogen = NA_character_,
    suggestion_id = "B_STPHY_AURS", suggestion = "Staphylococcus aureus",
    suggestion_score = 0.82, urgent = FALSE, n_held = 3L, flag = NA_character_,
    decision = NA_character_, decided_id = NA_character_, decided_by = NA_character_,
    decided_at = NA_character_, note = NA_character_, pending = FALSE,
    stringsAsFactors = FALSE
  )
  html <- as.character(episodic_ui_pathogen_names_table(names, held = TRUE, lang = "en"))
  expect_match(html, "https://amr-for-r.org/reference/as.mo.html", fixed = TRUE)
  expect_match(html, ">Match score</a>\\s+0.82")
  expect_false(grepl("AMR match score", html, fixed = TRUE))
})

test_that("an AMR code is described from AMR::microorganisms, exactly as AMR records it", {
  ids <- c("B_STPHY_AURS", "B_ESCHR_COLI")
  props <- episodic_pathogen_properties(ids, lang = "en")
  mo <- AMR::microorganisms
  at <- match(ids, as.character(mo$mo))
  expect_equal(props$genus, mo$genus[at])
  expect_equal(props$family, mo$family[at])
  expect_equal(props$gramstain, c("Gram-positive cocci", "Gram-negative rods"))
  expect_true(all(is.na(props$morphology)))
  expect_setequal(props$snomed[[1]], as.character(mo$snomed[[at[1]]]))
})

test_that("the Gram stain phrase is AMR's, in the language of the session without its region", {
  expect_equal(episodic_pathogen_properties("B_ESCHR_COLI", lang = "fr")$gramstain, "Bacilles \u00e0 Gram n\u00e9gatif")
  expect_equal(
    episodic_pathogen_properties("B_ESCHR_COLI", lang = "es-419")$gramstain,
    episodic_pathogen_properties("B_ESCHR_COLI", lang = "es")$gramstain
  )
})

test_that("a morphology without a Gram stain is shown on its own", {
  mo <- AMR::microorganisms
  archaeon <- as.character(mo$mo[which(mo$domain == "Archaea" & !is.na(mo$morphology) & nzchar(mo$morphology))[1]])
  skip_if(is.na(archaeon), "this AMR records no morphology outside the bacteria")
  props <- episodic_pathogen_properties(archaeon, lang = "en")
  expect_true(is.na(props$gramstain))
  expect_false(is.na(props$morphology))
  html <- as.character(shiny::tagList(episodic_ui_pathogen_properties(props, lang = "en")))
  expect_match(html, paste0("Morphology:</span>\\s+", props$morphology))
})

test_that("an id that is not exactly an AMR code is described by nothing, never by a guess", {
  props <- episodic_pathogen_properties(c("V_FLUAV", "L_1", NA, "Staphylococcus aureus", "b_stphy_aurs"), lang = "en")
  expect_true(all(is.na(props$genus)))
  expect_true(all(is.na(props$family)))
  expect_true(all(is.na(props$gramstain)))
  expect_true(all(is.na(props$morphology)))
  expect_true(all(lengths(props$snomed) == 0))
  expect_equal(nrow(episodic_pathogen_properties(character(0), lang = "en")), 0L)
})

test_that("All names shows what AMR records about each pathogen, and nothing for one AMR does not know", {
  names <- data.frame(
    name_key = c("s aureus", "influenza a"), reported = c("S. aureus", "Influenza A"),
    status = "resolved", method = "amr", pathogen_id = c("B_STPHY_AURS", "V_FLUAV"),
    pathogen = c("Staphylococcus aureus", "Influenza A virus"), suggestion_id = NA_character_,
    suggestion = NA_character_, suggestion_score = NA_real_, urgent = FALSE, n_held = 0L,
    flag = NA_character_, decision = NA_character_, decided_id = NA_character_,
    decided_by = NA_character_, decided_at = NA_character_, note = NA_character_,
    pending = FALSE, stringsAsFactors = FALSE
  )
  html <- as.character(episodic_ui_pathogen_names_table(names, held = FALSE, lang = "en"))
  expect_match(html, ">Properties</th>", fixed = TRUE)
  expect_match(html, "Genus:</span>\\s+<i>Staphylococcus</i>")
  expect_match(html, "Family:</span>\\s+<i>Staphylococcaceae</i>")
  expect_match(html, ">Gram-positive cocci</div>", fixed = TRUE)
  n_snomed <- length(AMR::microorganisms$snomed[[match("B_STPHY_AURS", AMR::microorganisms$mo)]])
  expect_match(html, paste0("SNOMED CT:</span>\\s+", n_snomed, "\\s*</summary>"))
  flu_row <- regmatches(html, regexpr('<tr data-name="Influenza A">.*?</tr>', html))
  expect_false(grepl("episodic-pathogen-property", flu_row, fixed = TRUE))

  held <- as.character(episodic_ui_pathogen_names_table(names, held = TRUE, lang = "en"))
  expect_false(grepl("Properties", held, fixed = TRUE))

  nl <- as.character(episodic_ui_pathogen_names_table(names[1, ], held = FALSE, lang = "nl"))
  expect_match(nl, ">Gram-positieve kokken</div>", fixed = TRUE)
})
