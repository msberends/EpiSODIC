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

signals_test_result <- function(...) {
  utils::modifyList(
    list(status = "success", n_cases_supplied = 120L, n_cases_held = 0L, imports_failed = character(0), is_backfill = FALSE),
    list(...)
  )
}

signals_test_model <- function(s, min_patients = 5L, dashboard_url = "https://episodic.example.org", lang = "en", ...) {
  episodic_notify_signals(
    s$con,
    s$cluster_id,
    signals_test_result(...),
    "2026-08-15",
    dashboard_url = dashboard_url,
    min_patients = min_patients,
    config = episodic_test_config(),
    lang = lang
  )
}

test_that("an outbreak is notified in its dossier's own words and figures", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  m <- episodic_ov_model(s$con, s$cluster_id, open = episodic_app_open_clusters(s$con, lang = "en"), lang = "en")
  model <- signals_test_model(s)
  x <- model$outbreaks[[1]]
  expect_identical(x$headline, episodic_ov_headline_text(m, lang = "en"))
  expect_identical(x$ref, m$ref)
  expect_identical(x$url, episodic_notify_cluster_url("https://episodic.example.org", s$cluster_id))
  expect_identical(
    vapply(x$figures, function(f) f$cap, ""),
    vapply(c("ov.kpi.cases", "ov.kpi.age", "ov.kpi.running", "ov.kpi.casefree", "ov.kpi.priority"), episodic_tr, "", lang = "en", USE.NAMES = FALSE)
  )
  expect_identical(
    vapply(x$context, function(r) r$chip, ""),
    vapply(episodic_ov_related_rows(m, actions = FALSE, lang = "en"), function(r) r$chip, "")
  )
  msg <- episodic_notify_build_new_clusters(model)
  expect_match(msg$title, m$ref, fixed = TRUE)
  for (text in list(msg$html, msg$plain, msg$ntfy_text, msg$slack_text, as.character(msg$teams_card))) {
    expect_match(text, m$ref, fixed = TRUE)
  }
})

test_that("age, sex and postcode are shown only from the configured number of patients", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  # The fixture's outbreak has six patients, aged 30 to 88 (median 77.5).
  shown <- signals_test_model(s, min_patients = 6L)$outbreaks[[1]]
  expect_identical(shown$figures[[2]]$value, "78")
  expect_match(shown$sub[1], "aged 30 to 88", fixed = TRUE)

  withheld <- signals_test_model(s, min_patients = 7L)
  x <- withheld$outbreaks[[1]]
  expect_identical(x$figures[[2]]$value, episodic_tr("misc.dash", lang = "en"))
  expect_identical(x$figures[[2]]$sub, episodic_tr("notif.signals.age_withheld", n = 7L, lang = "en"))
  expect_length(x$sub, 0L)
  msg <- episodic_notify_build_new_clusters(withheld)
  for (text in list(msg$html, msg$plain, msg$ntfy_text, msg$slack_text, as.character(msg$teams_card))) {
    expect_false(grepl("30 to 88", text, fixed = TRUE))
    expect_false(grepl("median", text, fixed = TRUE))
  }
})

test_that("the demography setting defaults to five and refuses anything but a whole number of at least one", {
  expect_identical(episodic_notify_demography_min(list()), 5L)
  expect_identical(episodic_notify_demography_min(list(min_patients_for_demography = 3)), 3L)
  for (bad in list(0, 2.5, "5", NA, c(3, 4))) {
    expect_error(episodic_notify_demography_min(list(min_patients_for_demography = bad)), "whole number")
  }
  problems <- episodic_notify_validate_config(list(notifications = list(
    enabled = TRUE,
    min_patients_for_demography = 0,
    channels = list(ntfy = list(enabled = FALSE))
  )))
  expect_true(any(grepl("min_patients_for_demography", problems, fixed = TRUE)))
})

test_that("a run with an unreadable demography setting still notifies, with demography withheld", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  sent <- new.env()
  traced <- character(0)
  local_mocked_bindings(
    episodic_notify_dispatch = function(channels, message) sent$message <- message,
    episodic_trace = function(..., severity = "plain") traced <<- c(traced, paste0(severity, ": ", paste0(..., collapse = "")))
  )
  config <- episodic_test_config()
  config$notifications <- list(
    enabled = TRUE,
    min_patients_for_demography = "five",
    triggers = list(new_clusters = TRUE),
    channels = list(ntfy = list(enabled = TRUE))
  )
  episodic_notify(s$con, config, signals_test_result(n_signals_new = 1L, new_cluster_ids = s$cluster_id), 1L, "2026-08-15", "host")
  expect_false(is.null(sent$message))
  expect_false(grepl("30 to 88", sent$message$plain, fixed = TRUE))
  expect_true(any(grepl("^danger: .*demography withheld", traced)))
})

test_that("a dashboard URL needs its scheme, and without one the notification has no links", {
  for (ok in c("https://episodic.example.org", "http://10.0.0.5:3838", "https://sub.domain.org/episodic/", "http://localhost:8080?x=1")) {
    expect_true(is.na(episodic_notify_dashboard_url_problem(ok)), info = ok)
  }
  expect_true(is.na(episodic_notify_dashboard_url_problem(NULL)))
  expect_true(is.na(episodic_notify_dashboard_url_problem("")))
  for (bad in c("episodic.example.org", "1.1.1.1:1234", "sub.domain.org/episodic", "ftp://example.org", "https://", "https://exa mple.org")) {
    expect_false(is.na(episodic_notify_dashboard_url_problem(bad)), info = bad)
  }
  problems <- episodic_notify_validate_config(list(notifications = list(
    enabled = TRUE,
    dashboard_url = "episodic.example.org",
    channels = list(ntfy = list(enabled = FALSE))
  )))
  expect_true(any(startsWith(problems, "dashboard_url: ")))
  expect_identical(
    episodic_notify_dashboard_url_problem("10.0.0.5", lang = "nl"),
    episodic_tr("notif.problem.dashboard_url", lang = "nl")
  )

  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  sent <- new.env()
  local_mocked_bindings(
    episodic_notify_dispatch = function(channels, message) sent$message <- message,
    episodic_trace = function(...) NULL
  )
  config <- episodic_test_config()
  config$notifications <- list(
    enabled = TRUE,
    dashboard_url = "1.1.1.1:1234",
    triggers = list(new_clusters = TRUE),
    channels = list(ntfy = list(enabled = TRUE))
  )
  episodic_notify(s$con, config, signals_test_result(n_signals_new = 1L, new_cluster_ids = s$cluster_id), 1L, "2026-08-15", "host")
  expect_false(grepl("1.1.1.1", sent$message$html, fixed = TRUE))
  expect_false(grepl("href=", sent$message$html, fixed = TRUE))
})

test_that("the email is styled from the palette and keeps time left to right in every language", {
  model <- episodic_notify_signals_example(lang = "en")
  html <- episodic_notify_signals_html(model)$html
  pal <- episodic_palette()
  colours <- unique(toupper(regmatches(html, gregexpr("#[0-9A-Fa-f]{6}\\b", html))[[1]]))
  palette_colours <- toupper(unlist(pal[vapply(pal, function(x) is.character(x) && all(grepl("^#[0-9A-Fa-f]{6}$", x)), logical(1))]))
  on_colours <- toupper(vapply(palette_colours, episodic_ui_text_on, ""))
  expect_true(all(colours %in% c(palette_colours, on_colours)), info = paste(setdiff(colours, c(palette_colours, on_colours)), collapse = ", "))
  expect_match(html, paste0("background-color:", pal$header_navbar), fixed = TRUE)
  for (colour in pal$header_brand_bar) {
    expect_match(html, paste0("background-color:", colour), fixed = TRUE)
  }

  ar <- episodic_notify_signals_html(episodic_notify_signals_example(lang = "ar"))$html
  expect_match(ar, "dir='rtl'", fixed = TRUE)
  expect_match(ar, "<table role='presentation' dir='ltr'", fixed = TRUE)
})

test_that("rich text becomes each channel's own markup, escaped for it", {
  html <- "<i>Klebsiella</i> &amp; <strong>co</strong> in <a href='https://x.org/?cluster=1' style='color:red'>O-1</a>, ward_2 [a]"
  expect_identical(
    episodic_notify_inline(html, "markdown"),
    "*Klebsiella* & **co** in [O-1](https://x.org/?cluster=1), ward\\_2 \\[a\\]"
  )
  expect_identical(
    episodic_notify_inline(html, "slack"),
    "_Klebsiella_ &amp; *co* in <https://x.org/?cluster=1|O-1>, ward_2 [a]"
  )
  expect_identical(episodic_notify_inline("<a href=\"https://x.org\">a &lt;b&gt;</a>", "slack"), "<https://x.org|a &lt;b&gt;>")
})

test_that("a sparkline marks days without a case and days still coming in, apart from low counts", {
  expect_identical(
    episodic_notify_sparkline(c(1L, 0L, 8L, 4L, 2L), c(FALSE, FALSE, FALSE, FALSE, TRUE)),
    "\u2581\u00b7\u2588\u2584\u2591"
  )
})

test_that("an outbreak longer than six weeks is drawn per week, its incomplete days marking their week", {
  m <- list(
    first_day = as.Date("2026-01-05"),
    asof = as.Date("2026-03-01"),
    cases = data.frame(sample_date = c("2026-01-05", "2026-01-06", "2026-02-10")),
    incomplete_days = 2L
  )
  curve <- episodic_notify_curve(m)
  expect_identical(curve$unit, "week")
  expect_identical(sum(curve$values$n), 3L)
  expect_identical(curve$values$n[1], 2L)
  expect_true(utils::tail(curve$values$incomplete, 1))
  expect_identical(curve$days_free, as.integer(as.Date("2026-03-01") - as.Date("2026-02-10")))
  m$asof <- as.Date("2026-01-20")
  m$cases <- data.frame(sample_date = c("2026-01-05", "2026-01-06"))
  expect_identical(episodic_notify_curve(m)$unit, "day")
})

test_that("every channel's message stays within what the channel accepts, and says what it leaves out", {
  replicate_signals <- function(lang) {
    m <- episodic_notify_signals_example(lang = lang)
    m$outbreaks <- rep(m$outbreaks, 40)
    m
  }
  for (lang in c("en", "ar", "zh")) {
    many <- replicate_signals(lang)
    msg <- episodic_notify_build_new_clusters(many)
    expect_lte(nchar(msg$ntfy_text, type = "bytes"), 4096L)
    expect_lte(nchar(msg$teams_card, type = "bytes"), 28000L)
    expect_lte(nchar(msg$slack_text, type = "chars"), 40000L)
    expect_match(msg$ntfy_text, "EpiSODIC App", fixed = TRUE)
  }
  model <- episodic_notify_signals_example(lang = "en")
  msg <- episodic_notify_build_new_clusters(replicate_signals("en"))
  left_out <- function(text) {
    n <- regmatches(text, regexpr("and [0-9,]+ more; open the EpiSODIC App", text))
    as.integer(gsub("[^0-9]", "", n))
  }
  expect_gt(left_out(msg$ntfy_text), 0L)
  expect_gt(left_out(msg$teams_card), 0L)
  expect_lt(left_out(msg$teams_card), left_out(msg$ntfy_text))
  expect_false(grepl("more; open the EpiSODIC App", episodic_notify_build_new_clusters(model)$ntfy_text, fixed = TRUE))
})

test_that("the Teams card is an Adaptive Card with a container, facts and a dossier button per signal", {
  model <- episodic_notify_signals_example(lang = "en")
  card <- jsonlite::fromJSON(as.character(episodic_notify_signals_teams(model)), simplifyVector = FALSE)
  content <- card$attachments[[1]]$content
  expect_identical(content$type, "AdaptiveCard")
  containers <- Filter(function(e) identical(e$type, "Container") && isTRUE(e$separator) && length(e$items) > 3, content$body)
  expect_length(containers, 3L)
  for (c in containers) {
    types <- vapply(c$items, function(e) e$type, "")
    expect_true("FactSet" %in% types)
    expect_true("ActionSet" %in% types)
  }
  expect_identical(content$actions[[1]]$url, model$dashboard_url)
})

test_that("ntfy is told its message is Markdown, and an email carries the Markdown as its plain-text part", {
  msg <- episodic_notify_build_new_clusters(episodic_notify_signals_example(lang = "en"))
  expect_true(msg$ntfy_markdown)
  mime <- episodic_notify_mime_message("a@example.org", "b@example.org", msg$title, msg$html, text_body = msg$plain)
  expect_match(mime, "Content-Type: multipart/alternative", fixed = TRUE)
  boundary <- sub('^.*boundary="([^"]+)".*$', "\\1", strsplit(mime, "\r\n", fixed = TRUE)[[1]][5])
  parts <- strsplit(mime, paste0("--", boundary), fixed = TRUE)[[1]][2:3]
  expect_match(parts[1], "Content-Type: text/plain; charset=UTF-8", fixed = TRUE)
  expect_match(parts[2], "Content-Type: text/html; charset=UTF-8", fixed = TRUE)
  b64 <- gsub("[^A-Za-z0-9+/=]", "", sub("(?s)^.*?\\r\\n\\r\\n", "", parts[1], perl = TRUE))
  decoded <- rawToChar(jsonlite::base64_dec(b64))
  Encoding(decoded) <- "UTF-8"
  expect_identical(trimws(decoded), trimws(msg$plain))
})

test_that("the first run lists its signals without describing them", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  model <- signals_test_model(s, is_backfill = TRUE)
  expect_null(model$outbreaks[[1]]$figures)
  msg <- episodic_notify_build_new_clusters(model)
  expect_match(msg$html, episodic_html_escape(episodic_tr("notif.signals.backfill", lang = "en")), fixed = TRUE)
  expect_false(grepl(episodic_tr("ov.kpi.casefree", lang = "en"), msg$plain, fixed = TRUE))
})

test_that("what the run took in closes the message, a partial run flagged", {
  model <- episodic_notify_signals_example(lang = "en")
  model$run <- list(status = "partial", n_cases_supplied = 10L, n_cases_held = 2L, imports_failed = c("Lab B", "Lab C"))
  lines <- episodic_notify_signals_run_lines(model)
  expect_true(all(vapply(lines, function(l) l$concern, logical(1))))
  expect_match(lines[[2]]$text, "Lab B, Lab C", fixed = TRUE)
  expect_match(lines[[3]]$text, "2 cases", fixed = TRUE)
  model$run <- list(status = "success", n_cases_supplied = 10L, n_cases_held = 0L, imports_failed = character(0))
  lines <- episodic_notify_signals_run_lines(model)
  expect_length(lines, 1L)
  expect_false(lines[[1]]$concern)
})

test_that("every language says everything the notification says, with the same placeholders", {
  keys <- c(
    grep("^notif\\.(signals|problem)\\.", names(episodic_i18n_load("en")), value = TRUE),
    "settings.notif.min_patients", "settings.notif.min_patients_hint"
  )
  expect_gt(length(keys), 30L)
  placeholders <- function(x) sort(unique(regmatches(x, gregexpr("\\{[a-z_]+\\}", x))[[1]]))
  for (lang in c("ar", "nl", "fr", "de", "hi", "zh", "es")) {
    strings <- episodic_i18n_load(lang)
    for (key in keys) {
      expect_true(key %in% names(strings), info = paste(lang, key))
      expect_identical(placeholders(strings[[key]]), placeholders(episodic_i18n_load("en")[[key]]), info = paste(lang, key))
    }
    expect_no_error(episodic_notify_build_new_clusters(episodic_notify_signals_example(lang = lang)))
  }
})

test_that("ntfy is sent the shorter Markdown text with its Markdown header", {
  skip_if_not_installed("httr2")
  sent <- NULL
  local_mocked_bindings(req_perform = function(req, ...) sent <<- req, .package = "httr2")
  msg <- episodic_notify_build_new_clusters(episodic_notify_signals_example(lang = "en"))
  episodic_notify_ntfy(list(server = "https://ntfy.example/", topic = "t"), msg)
  expect_identical(sent$url, "https://ntfy.example/t")
  expect_identical(sent$headers$Markdown, "yes")
  expect_identical(rawToChar(sent$body$data), enc2native(msg$ntfy_text))

  episodic_notify_ntfy(list(server = "https://ntfy.example", topic = "t"), list(title = "x", plain = "plain text"))
  expect_null(sent$headers$Markdown)
  expect_identical(rawToChar(sent$body$data), "plain text")
})
