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

test_that("the settings panel draws the cluster object it is given", {
  env <- app_read_setup()
  on.exit(DBI::dbDisconnect(env$con))

  # Building that object is the expensive part of drawing a cluster -
  # the density baseline, the denominator series, the demography
  # baseline, the completion curve and the Rt fit are all in it - so the
  # server builds one per selection and hands it to each render. A marked object proves it
  # is used rather than rebuilt.
  obj <- episodic_cluster_object(env$con, env$cluster_id, lang = "en")
  obj$detectors <- "marked_detector"

  settings <- as.character(episodic_ui_settings_panel(
    env$con,
    env$cluster_id,
    lang = "en",
    obj = obj
  ))
  expect_true(grepl(">marked_detector</button>", settings, fixed = TRUE))
})

test_that("the report panel offers to render a report only to someone signed in", {
  env <- app_read_setup()
  on.exit(DBI::dbDisconnect(env$con))
  fake_user <- data.frame(
    user_id = 1L,
    username = "jdoe",
    full_name = "Jane Doe",
    role = "assessor",
    stringsAsFactors = FALSE
  )

  html_anon <- as.character(episodic_ui_report_panel(
    env$con,
    env$cluster_id,
    NULL,
    lang = "nl"
  ))
  expect_true(grepl(
    episodic_tr("panel.report.title", lang = "nl"),
    html_anon,
    fixed = TRUE
  ))
  expect_true(grepl(
    episodic_tr("panel.report.empty", lang = "nl"),
    html_anon,
    fixed = TRUE
  ))
  # anonymous viewer gets no render button
  expect_false(grepl("report_render_submit", html_anon, fixed = TRUE))

  local_mocked_bindings(episodic_quarto_available = function() TRUE)
  html_signed_in <- as.character(episodic_ui_report_panel(
    env$con,
    env$cluster_id,
    fake_user,
    lang = "nl"
  ))
  expect_true(grepl("report_render_submit", html_signed_in, fixed = TRUE))
  expect_true(grepl(
    episodic_tr("panel.report.render_button", lang = "nl"),
    html_signed_in,
    fixed = TRUE
  ))

  # Without Quarto: a note with a link to the guide, not a button that
  # can only fail.
  local_mocked_bindings(episodic_quarto_available = function() FALSE)
  html_no_quarto <- as.character(episodic_ui_report_panel(
    env$con,
    env$cluster_id,
    fake_user,
    lang = "nl"
  ))
  expect_false(grepl("report_render_submit", html_no_quarto, fixed = TRUE))
  expect_true(grepl(
    htmltools::htmlEscape(episodic_tr("panel.report.no_quarto", lang = "nl")),
    html_no_quarto,
    fixed = TRUE
  ))
  expect_true(grepl("articles/deployment.html#outbreak-reports-and-quarto", html_no_quarto, fixed = TRUE))
})

test_that("the concentration read model carries the full per-PC breakdown, not just the dominant PC", {
  # episodic_ui_geo_panel() itself renders either a bar breakdown or a
  # choropleth map, depending on whether sf and geographic reference data
  # happen to be available - a rendering choice, tested on its own terms
  # below. What actually matters here is the data both of those rendering
  # paths draw from.
  env <- app_read_setup()
  on.exit(DBI::dbDisconnect(env$con))
  obj <- episodic_cluster_object(env$con, env$cluster_id)

  expect_true(all(c("9711", "9712", "9713") %in% obj$concentration$rows$label))

  panel <- episodic_ui_geo_panel(obj, lang = "nl")
  expect_s3_class(panel, "shiny.tag")
})

test_that("episodic_ui_bars() renders every row's label as text, not just the dominant one", {
  rows <- data.frame(label = c("9711", "9712", "9713"), n = c(5, 3, 1))
  rendered <- as.character(episodic_ui_bars(rows))
  expect_true(grepl("9711", rendered))
  expect_true(grepl("9712", rendered))
  expect_true(grepl("9713", rendered))
})

test_that("episodic_app_streams_screen() paginates, computing baseline_excluded only for the requested page", {
  env <- app_read_setup()
  on.exit(DBI::dbDisconnect(env$con))

  screen <- episodic_app_streams_screen(env$con, page = 1L, page_size = 1L)
  expect_equal(nrow(screen$streams), 1)
  expect_equal(screen$total, 1) # app_read_setup() creates exactly one stream
  expect_equal(screen$n_pages, 1)
  expect_true("baseline_excluded" %in% names(screen$streams))

  ui <- episodic_ui_streams_screen(screen, lang = "nl")
  expect_s3_class(ui, "shiny.tag")
  # a single page: no pager controls rendered
  expect_false(grepl("streams_page_select", as.character(ui), fixed = TRUE))
})

test_that("episodic_rt_unavailable_reason() distinguishes a missing serial interval from insufficient history", {
  pc_missing_si <- list(
    rt_applicable = TRUE,
    si_mean_days = NA,
    si_sd_days = NA
  )
  expect_equal(
    episodic_rt_unavailable_reason(pc_missing_si),
    "no_serial_interval"
  )

  pc_ok <- list(rt_applicable = TRUE, si_mean_days = 3, si_sd_days = 1.5)
  expect_true(
    episodic_rt_unavailable_reason(pc_ok) %in%
      c("insufficient_history", "epiestim_missing")
  )

  expect_true(is.na(episodic_rt_unavailable_reason(list(
    rt_applicable = FALSE
  ))))
  expect_true(is.na(episodic_rt_unavailable_reason(NULL)))
})

test_that("episodic_ui_streams_screen() and episodic_ui_status_strip() render the fixture run without error", {
  env <- app_read_setup()
  on.exit(DBI::dbDisconnect(env$con))

  screen <- episodic_app_streams_screen(env$con)
  expect_s3_class(episodic_ui_streams_screen(screen, lang = "nl"), "shiny.tag")

  status <- episodic_app_status(env$con)
  expect_s3_class(episodic_ui_status_strip(status, lang = "nl"), "shiny.tag")
})

test_that("the settings panel names the versions the detecting run recorded, and says unknown when it recorded none", {
  env <- app_read_setup()
  on.exit(DBI::dbDisconnect(env$con))

  # The fixture's run finished without pkg_versions, which is what a run
  # from an older build looks like: the panel has to say so, not fail.
  html <- as.character(episodic_ui_settings_panel(
    env$con,
    env$cluster_id,
    lang = "en"
  ))
  expect_true(grepl(
    episodic_tr("panel.settings.pkg_versions", lang = "en"),
    html,
    fixed = TRUE
  ))
  expect_true(grepl(episodic_tr("misc.unknown", lang = "en"), html, fixed = TRUE))

  run_id <- episodic_db_run_start(env$con, "host", "account")
  episodic_db_run_finish(
    env$con,
    run_id,
    status = "success",
    pkg_versions = as.character(jsonlite::toJSON(
      list(EpiSODIC = "0.17.1"),
      auto_unbox = TRUE
    ))
  )
  # A later run that did not detect this cluster says nothing about how
  # it was found.
  html <- as.character(episodic_ui_settings_panel(
    env$con,
    env$cluster_id,
    lang = "en"
  ))
  expect_false(grepl("v0.17.1", html, fixed = TRUE))

  DBI::dbExecute(
    env$con,
    "UPDATE episodic_cluster SET last_detected_run = ? WHERE cluster_id = ?",
    params = list(run_id, env$cluster_id)
  )
  html <- as.character(episodic_ui_settings_panel(
    env$con,
    env$cluster_id,
    lang = "en"
  ))
  expect_true(grepl("<code>EpiSODIC</code> v0.17.1", html, fixed = TRUE))
  expect_true(grepl("Detection settings for this outbreak", html, fixed = TRUE))
  expect_true(grepl(
    episodic_tr("panel.settings.note", lang = "en"),
    html,
    fixed = TRUE
  ))

  epidemic_html <- as.character(episodic_ui_settings_panel(
    env$con,
    env$cluster_id,
    lang = "en",
    scale = "epidemic"
  ))
  expect_true(grepl("Detection settings for this epidemic", epidemic_html, fixed = TRUE))
})

test_that("the notes panel namespaces its elements", {
  env <- app_read_setup()
  on.exit(DBI::dbDisconnect(env$con))
  fake_user <- data.frame(
    user_id = 1L,
    username = "jdoe",
    full_name = "Jane Doe",
    role = "assessor",
    stringsAsFactors = FALSE
  )

  default <- as.character(episodic_ui_notes_panel(
    env$con,
    env$cluster_id,
    fake_user,
    lang = "en"
  ))
  prefixed <- as.character(episodic_ui_notes_panel(
    env$con,
    env$cluster_id,
    fake_user,
    lang = "en",
    prefix = "epidemic-notes"
  ))

  for (suffix in c("view", "edit", "textarea", "edit-button", "save-button")) {
    expect_true(grepl(sprintf('id="notes-%s"', suffix), default, fixed = TRUE))
    expect_true(grepl(
      sprintf('id="epidemic-notes-%s"', suffix),
      prefixed,
      fixed = TRUE
    ))
  }
  # The edit button must reach its own elements, not the other panel's.
  # Read back through the attribute escaping htmltools applies, so the
  # assertion is about the JavaScript a browser runs.
  onclicks <- gsub("&#39;", "'", prefixed, fixed = TRUE)
  expect_true(grepl(
    "getElementById('epidemic-notes-edit')",
    onclicks,
    fixed = TRUE
  ))
  expect_false(grepl("getElementById('notes-edit')", onclicks, fixed = TRUE))
  # One input for both panels: the write is about a cluster.
  expect_true(grepl("note_save_submit", prefixed, fixed = TRUE))
})

