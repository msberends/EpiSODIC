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

test_that("episodic_settings_get_path() reads nested and missing keys", {
  x <- list(auth = list(username = "a"))
  expect_equal(episodic_settings_get_path(x, "auth.username"), "a")
  expect_null(episodic_settings_get_path(x, "auth.password"))
  expect_null(episodic_settings_get_path(x, "nope.at.all"))
  expect_null(episodic_settings_get_path(NULL, "auth.username"))
})

test_that("episodic_settings_set_path() writes nested keys, creating sublists as needed", {
  x <- episodic_settings_set_path(list(), "auth.username", "a")
  expect_equal(x$auth$username, "a")

  x <- episodic_settings_set_path(x, "auth.password", "p")
  expect_equal(x$auth$username, "a")
  expect_equal(x$auth$password, "p")

  x <- episodic_settings_set_path(x, "server", "https://ntfy.sh")
  expect_equal(x$server, "https://ntfy.sh")
})

test_that("episodic_settings_set_path() with NULL removes the leaf, like base[[key]] <- NULL always does", {
  x <- list(server = "https://ntfy.sh")
  x <- episodic_settings_set_path(x, "server", NULL)
  expect_false("server" %in% names(x))
})

test_that("every channel spec's field ids are unique within a channel", {
  specs <- episodic_settings_channel_specs()
  for (ch in names(specs)) {
    ids <- vapply(
      specs[[ch]]$fields,
      function(f) episodic_settings_field_id(ch, f$key),
      character(1)
    )
    expect_equal(length(ids), length(unique(ids)), info = ch)
  }
})

test_that("episodic_app_settings_build_notifications() assembles a full notifications list from submitted inputs", {
  input <- list(
    stg_notif_enabled = TRUE,
    stg_notif_dashboard_url = "https://dash.example.org",
    stg_notif_trigger_new_clusters = TRUE,
    stg_notif_trigger_run_failure = FALSE,
    stg_notif_trigger_stale_data = TRUE,
    stg_notif_ntfy_enabled = TRUE,
    stg_notif_ntfy_server = "https://ntfy.sh",
    stg_notif_ntfy_topic = "alerts",
    stg_notif_ntfy_priority = "4",
    stg_notif_ntfy_auth_username = "",
    stg_notif_ntfy_auth_password = "",
    stg_notif_smtp_enabled = FALSE,
    stg_notif_smtp_host = "",
    stg_notif_smtp_port = "",
    stg_notif_smtp_tls = TRUE,
    stg_notif_smtp_from = "",
    stg_notif_smtp_to = "",
    stg_notif_smtp_username = "",
    stg_notif_smtp_password = ""
  )

  notif <- episodic_app_settings_build_notifications(input, existing = NULL)

  expect_true(notif$enabled)
  expect_equal(notif$dashboard_url, "https://dash.example.org")
  expect_true(notif$triggers$new_clusters)
  expect_false(notif$triggers$run_failure)
  expect_true(notif$triggers$stale_data)
  expect_true(notif$channels$ntfy$enabled)
  expect_equal(notif$channels$ntfy$server, "https://ntfy.sh")
  expect_equal(notif$channels$ntfy$topic, "alerts")
  expect_equal(notif$channels$ntfy$priority, 4)
  expect_null(notif$channels$ntfy$auth$username)
  expect_false(notif$channels$smtp$enabled)
  expect_null(notif$channels$smtp$host)
})

test_that("episodic_app_settings_build_notifications() parses a comma-separated recipient list", {
  input <- list(
    stg_notif_smtp_enabled = TRUE,
    stg_notif_smtp_to = "a@x.nl, b@x.nl,  c@x.nl"
  )
  notif <- episodic_app_settings_build_notifications(input, existing = NULL)
  expect_equal(unlist(notif$channels$smtp$to), c("a@x.nl", "b@x.nl", "c@x.nl"))
})

test_that("episodic_app_settings_build_notifications() keeps a secret unchanged when its field is left blank", {
  existing <- list(
    channels = list(
      teams = list(
        enabled = TRUE,
        webhook_url = "https://hooks.example/secret-token"
      )
    )
  )
  input <- list(
    stg_notif_teams_enabled = TRUE,
    stg_notif_teams_webhook_url = "" # left blank on screen
  )
  notif <- episodic_app_settings_build_notifications(input, existing = existing)
  expect_equal(
    notif$channels$teams$webhook_url,
    "https://hooks.example/secret-token"
  )
})

test_that("episodic_app_settings_build_notifications() overwrites a secret when a new value is submitted", {
  existing <- list(
    channels = list(
      teams = list(
        enabled = TRUE,
        webhook_url = "https://hooks.example/old-token"
      )
    )
  )
  input <- list(
    stg_notif_teams_enabled = TRUE,
    stg_notif_teams_webhook_url = "https://hooks.example/new-token"
  )
  notif <- episodic_app_settings_build_notifications(input, existing = existing)
  expect_equal(
    notif$channels$teams$webhook_url,
    "https://hooks.example/new-token"
  )
})

test_that("episodic_settings_flatten() flattens a nested config list to dotted keys", {
  flat <- episodic_settings_flatten(list(
    a = list(b = 1, c = list(d = 2)),
    e = c(1, 2, 3)
  ))
  expect_equal(flat[["a.b"]], "1")
  expect_equal(flat[["a.c.d"]], "2")
  expect_equal(flat[["e"]], "1, 2, 3")
})

test_that("a writable configuration file gives the Settings screen nothing to announce", {
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path))
  writeLines("notifications:\n  dashboard_url: https://file.example", path)
  withr::local_envvar(EPISODIC_CONFIG = path)
  expect_identical(as.character(episodic_ui_settings_file_notices(lang = "en")), "")
})

test_that("without a configuration file the Settings screen says its settings cannot be saved", {
  withr::local_envvar(EPISODIC_CONFIG = NA)
  expect_match(
    as.character(episodic_ui_settings_file_notices(lang = "en")),
    "No configuration file is set",
    fixed = TRUE
  )
})

test_that("episodic_db_app_users() lists every account", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  expect_equal(nrow(episodic_db_app_users(con)), 0)

  episodic_db_app_user_insert(
    con,
    "b",
    "B",
    "b@x.nl",
    sodium::password_store("pw12345678")
  )
  episodic_db_app_user_insert(
    con,
    "a",
    "A",
    "a@x.nl",
    sodium::password_store("pw12345678")
  )

  users <- episodic_db_app_users(con)
  expect_equal(nrow(users), 2)
  expect_equal(users$username, c("a", "b")) # ORDER BY username
})

test_that("episodic_app_settings_build_notifications() refuses a dashboard URL without its scheme", {
  expect_error(
    episodic_app_settings_build_notifications(list(stg_notif_dashboard_url = "dash.example.org"), existing = NULL, lang = "en"),
    episodic_tr("notif.problem.dashboard_url", lang = "en"),
    fixed = TRUE
  )
  notif <- episodic_app_settings_build_notifications(list(stg_notif_dashboard_url = "http://10.0.0.5:3838"), existing = NULL)
  expect_equal(notif$dashboard_url, "http://10.0.0.5:3838")
})

test_that("episodic_app_settings_build_notifications() stores the demography threshold, or leaves it to the default", {
  notif <- episodic_app_settings_build_notifications(list(stg_notif_min_patients = 8), existing = NULL)
  expect_identical(notif$min_patients_for_demography, 8L)
  notif <- episodic_app_settings_build_notifications(list(stg_notif_min_patients = NA), existing = NULL)
  expect_null(notif$min_patients_for_demography)
  for (bad in list(0, 2.5, -3)) {
    expect_error(
      episodic_app_settings_build_notifications(list(stg_notif_min_patients = bad), existing = NULL, lang = "en"),
      episodic_tr("notif.problem.min_patients", lang = "en"),
      fixed = TRUE
    )
  }
})
