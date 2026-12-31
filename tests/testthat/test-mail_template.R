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

test_that("an email template kind is one of the two, and names its own variable", {
  expect_equal(
    unname(episodic_mail_template_variables),
    c("EPISODIC_MAIL_TEMPLATE_NEW_CLUSTERS", "EPISODIC_MAIL_TEMPLATE_REPORT")
  )
  expect_error(episodic_mail_template_kind("failure"), "must be one of")
  expect_error(episodic_mail_template_kind(c("report", "report")), "must be one of")
})

test_that("an unset template is not a problem, and a set one is checked for existence, format and Quarto", {
  expect_true(is.na(episodic_mail_template_problem("report", NA_character_)))
  expect_true(is.na(episodic_mail_template_problem("report", "")))
  expect_equal(
    episodic_mail_template_problem("report", tempfile(fileext = ".qmd")),
    "missing_file"
  )

  rmd <- tempfile(fileext = ".Rmd")
  qmd <- tempfile(fileext = ".QMD")
  writeLines("---\n---", rmd)
  writeLines("---\n---", qmd)
  on.exit(unlink(c(rmd, qmd)))
  expect_equal(episodic_mail_template_problem("report", rmd), "not_qmd")

  local_mocked_bindings(episodic_quarto_available = function() FALSE)
  expect_equal(episodic_mail_template_problem("report", qmd), "no_quarto")
  local_mocked_bindings(episodic_quarto_available = function() TRUE)
  expect_true(is.na(episodic_mail_template_problem("report", qmd)))
})

test_that("every template problem is described in every shipped language", {
  for (lang in c("en", "en-US", "nl", "de", "fr", "es", "ar", "hi", "zh")) {
    for (reason in c("missing_file", "not_qmd", "no_quarto")) {
      text <- episodic_mail_template_problem_text(reason, lang = lang)
      expect_false(grepl("[[", text, fixed = TRUE), info = paste(lang, reason))
    }
  }
})

test_that("the email styles are built from the palette, not from fixed colours", {
  pal <- episodic_palette_shipped()
  pal$primary_text <- "#0A0B0C"
  pal$ink <- "#010203"
  pal$font <- "\"Noto Sans\", Arial, sans-serif"
  pal$font_size_base <- "15px"
  style <- episodic_mail_style(pal)

  expect_match(style$body, "font-family:\"Noto Sans\", Arial, sans-serif", fixed = TRUE)
  expect_match(style$body, "font-size:15px", fixed = TRUE)
  expect_match(style$body, "color:#010203", fixed = TRUE)
  expect_match(style$heading, "#0A0B0C", fixed = TRUE)
  expect_match(style$link, "#0A0B0C", fixed = TRUE)

  # a font stack's double quotes cannot end the single-quoted attribute
  expect_equal(
    episodic_mail_style_attr("font-family:\"A B\", 'C'"),
    " style='font-family:&quot;A B&quot;, &#39;C&#39;'"
  )
})

test_that("the built-in emails carry the palette's colours and font, and no fixed ones", {
  pal <- episodic_palette_shipped()
  pal$primary_text <- "#123456"
  pal$bg_subtle <- "#ABCDEF"
  pal$font <- "Georgia, serif"
  style <- episodic_mail_style(pal)

  msg <- episodic_notify_build_new_clusters(episodic_notify_signals_example(lang = "en"), pal = pal)
  expect_match(msg$html, "font-family:Georgia, serif", fixed = TRUE)
  expect_match(msg$html, "background-color:#ABCDEF", fixed = TRUE)
  expect_match(msg$html, "color:#123456", fixed = TRUE)
  expect_false(grepl("#f0f0f0", msg$html, fixed = TRUE))
  expect_false(grepl("font-family:sans-serif;font-size:14px", msg$html, fixed = TRUE))
  # the content sits inside the document, not beside it
  expect_true(grepl(msg$html_content, msg$html, fixed = TRUE))
  expect_false(grepl("<body", msg$html_content, fixed = TRUE))

  failure <- episodic_notify_build_failure("boom", "2026-08-15", "host", lang = "en", style = style)
  expect_match(failure$html, "font-family:Georgia, serif", fixed = TRUE)

  report <- episodic_scheduled_report_build(
    episodic_notify_signals_example(lang = "en")$outbreaks[[1]],
    diff = list(n_new_cases = 2L),
    final = FALSE,
    interval_days = 7L,
    attachment_name = "outbreak-102-v2.html",
    run_date = "2025-01-16",
    lang = "en",
    pal = pal
  )
  expect_match(report$html, "font-family:Georgia, serif", fixed = TRUE)
  expect_match(report$html, paste0("color:", pal$muted), fixed = TRUE)
  expect_false(grepl("#666", report$html, fixed = TRUE))
})

test_that("a new-clusters template receives the signals as the built-in body shows them", {
  model <- episodic_notify_signals_example(lang = "en", dashboard_url = NULL)
  built <- episodic_notify_build_new_clusters(model)
  data <- episodic_mail_data_new_clusters(model, built)
  expect_equal(data$kind, "new_clusters")
  expect_null(data$dashboard_url)
  expect_length(data$outbreaks, 2L)
  expect_length(data$epidemics, 1L)
  expect_true(all(c(
    "kind", "id", "ref", "url", "pathogen", "short", "title_html", "place", "first_day", "last_day", "level",
    "state", "meta_html", "headline", "sub", "figures", "context", "priority", "curve", "card_html"
  ) %in% names(data$outbreaks[[1]])))
  # highest priority first
  expect_equal(vapply(data$outbreaks, function(x) x$ref, ""), c("O-102", "O-101"))
  # without a dashboard URL there is nothing to link to
  expect_null(data$outbreaks[[1]]$url)
  # four patients are fewer than the default five: no age, and no age range
  small <- data$outbreaks[[2]]
  expect_identical(small$figures[[2]]$value, episodic_tr("misc.dash", lang = "en"))
  expect_length(small$sub, 0L)
  expect_identical(data$min_patients, episodic_notify_demography_default)
  expect_equal(data$markdown, built$plain)
  expect_equal(data$palette, episodic_palette())
  # the blocks, in order, are the built-in message
  expect_named(data$blocks, c("header", "heading", "epidemics", "outbreaks", "run", "footer"))
  expect_identical(
    paste0(data$preheader_html, data$frame_open, paste(unlist(data$blocks), collapse = ""), data$frame_close),
    data$default_content
  )
  for (x in c(data$outbreaks, data$epidemics)) {
    expect_true(grepl(x$card_html, data$default_content, fixed = TRUE), info = x$ref)
  }
  expect_true(all(c("text", "muted", "small", "heading", "caption", "link") %in% names(data$attr)))
  expect_match(data$card_open, "^<tr><td")
  expect_identical(data$default_html, built$html)
})

test_that("a report template receives its signal, and no diff when there is nothing to compare", {
  built <- episodic_scheduled_report_example(lang = "en", final = TRUE, diff = NULL)
  data <- episodic_mail_data_report(built)
  expect_equal(data$kind, "report")
  expect_equal(data$signal$ref, "O-102")
  expect_null(data$diff)
  expect_true(data$final)
  expect_equal(data$attachment_name, "outbreak-102-v2.html")
  expect_equal(data$palette, episodic_palette())
  expect_named(data$blocks, c("header", "heading", "changes", "signal", "attachment", "footer"))
  expect_identical(
    paste0(data$preheader_html, data$frame_open, paste(unlist(data$blocks), collapse = ""), data$frame_close),
    data$default_content
  )
  expect_match(data$blocks$changes, episodic_html_escape(episodic_tr("scheduled_report.since_first", lang = "en")), fixed = TRUE)
  expect_match(data$blocks$heading, episodic_html_escape(episodic_tr("scheduled_report.email_final", lang = "en")), fixed = TRUE)
})

test_that("a scheduled report's email gives what changed, signed, and the signal as its dossier does", {
  built <- episodic_scheduled_report_example(lang = "en")
  expect_identical(built$title, "Report update: Norovirus, Example Hospital (O-102)")
  expect_match(built$html, "\u200e+5", fixed = TRUE)
  expect_match(built$html, "\u200e+0.4", fixed = TRUE)
  expect_match(built$html, "The period now runs to 11 January 2025.", fixed = TRUE)
  expect_match(built$html, episodic_html_escape(built$item$headline), fixed = TRUE)
  expect_match(built$html, "outbreak-102-v2.html", fixed = TRUE)
  expect_match(built$plain, "**New cases** 3", fixed = TRUE)
  expect_match(built$plain, "> 11 cases in one hospital", fixed = TRUE)
  down <- episodic_scheduled_report_changes(list(n_new_cases = 0L, priority_score_delta = -3, ratio_delta = NA), built$item, lang = "en")
  expect_identical(vapply(down$figures, function(f) f$value, ""), c("0", "\u200e\u22123", episodic_tr("misc.dash", lang = "en")))
  ar <- episodic_scheduled_report_example(lang = "ar")
  expect_match(ar$html, "dir='rtl'", fixed = TRUE)
})

test_that("with no template configured, the built-in body goes out and nothing is rendered", {
  local_mocked_bindings(episodic_mail_render = function(...) stop("must not render"))
  expect_equal(
    episodic_mail_body("report", list(default_html = "<p>built-in</p>"), NA_character_),
    "<p>built-in</p>"
  )
})

test_that("a template that cannot be used still sends the email, with the built-in body and a danger line", {
  missing <- tempfile(fileext = ".qmd")
  expect_message(
    html <- episodic_mail_body(
      "new_clusters",
      list(default_html = "<p>built-in</p>"),
      missing
    ),
    "EPISODIC_MAIL_TEMPLATE_NEW_CLUSTERS could not be used"
  )
  expect_equal(html, "<p>built-in</p>")

  local_mocked_bindings(episodic_mail_render = function(...) stop("Quarto broke"))
  expect_message(
    html <- episodic_mail_body("report", list(default_html = "<p>built-in</p>"), missing),
    "Quarto broke"
  )
  expect_equal(html, "<p>built-in</p>")
})

test_that("a template that renders replaces the built-in body", {
  local_mocked_bindings(episodic_mail_render = function(kind, data, template_path) {
    paste0("<p>", kind, " from ", basename(template_path), "</p>")
  })
  expect_equal(
    episodic_mail_body("report", list(default_html = "<p>built-in</p>"), "/x/mine.qmd"),
    "<p>report from mine.qmd</p>"
  )
})

test_that("rendering refuses a template it cannot use, naming the variable", {
  expect_error(
    episodic_mail_render("report", list(), tempfile(fileext = ".qmd")),
    "EPISODIC_MAIL_TEMPLATE_REPORT .*does not exist"
  )
})

test_that("the new-clusters alert renders the template only for an email channel", {
  qmd <- tempfile(fileext = ".qmd")
  writeLines("---\n---", qmd)
  on.exit(unlink(qmd))
  withr::local_envvar(EPISODIC_MAIL_TEMPLATE_NEW_CLUSTERS = qmd)

  rendered <- new.env()
  rendered$n <- 0L
  sent <- new.env()
  local_mocked_bindings(
    episodic_notify_signals = function(con, cluster_ids, ...) episodic_notify_signals_example(lang = "en"),
    episodic_quarto_available = function() TRUE,
    episodic_mail_render = function(kind, data, template_path) {
      rendered$n <- rendered$n + 1L
      "<p>from the template</p>"
    },
    episodic_notify_ntfy = function(channel, message) sent$ntfy <- message$html,
    episodic_notify_smtp = function(channel, message) sent$smtp <- message$html
  )
  result <- list(status = "success", n_signals_new = 2L, new_cluster_ids = 1:2)

  ntfy_only <- list(notifications = list(
    enabled = TRUE,
    triggers = list(new_clusters = TRUE),
    channels = list(ntfy = list(enabled = TRUE))
  ))
  episodic_notify(NULL, ntfy_only, result, 1L, "2026-08-15", "host")
  expect_equal(rendered$n, 0L)
  expect_false(grepl("from the template", sent$ntfy, fixed = TRUE))

  both <- ntfy_only
  both$notifications$channels$smtp <- list(enabled = TRUE)
  episodic_notify(NULL, both, result, 1L, "2026-08-15", "host")
  expect_equal(rendered$n, 1L)
  expect_equal(sent$smtp, "<p>from the template</p>")
  expect_false(grepl("from the template", sent$ntfy, fixed = TRUE))
})

test_that("a scheduled report's email uses the report template when one is configured", {
  s <- app_read_setup()
  on.exit(DBI::dbDisconnect(s$con))
  qmd <- tempfile(fileext = ".qmd")
  writeLines("---\n---", qmd)
  on.exit(unlink(qmd), add = TRUE)

  captured <- new.env()
  local_mocked_bindings(
    episodic_scheduled_report_latest_diff = function(con, cluster_id) NULL,
    episodic_quarto_available = function() TRUE,
    episodic_mail_render = function(kind, data, template_path) {
      captured$data <- data
      "<p>report template</p>"
    }
  )
  subscription <- list(cluster_id = s$cluster_id, interval_days = 7L)
  config <- episodic_test_config()
  config$notifications <- list(dashboard_url = "https://episodic.example.org", min_patients_for_demography = 7L)

  withr::local_envvar(EPISODIC_MAIL_TEMPLATE_REPORT = NA)
  msg <- episodic_scheduled_report_message(s$con, config, subscription, FALSE, "outbreak-1-v1.html", run_date = "2026-08-15", lang = "en")
  expect_match(msg$html, "<html lang='en' dir='ltr'>", fixed = TRUE)
  expect_match(msg$html, paste0("cluster=", s$cluster_id), fixed = TRUE)
  expect_match(msg$plain, "outbreak-1-v1.html", fixed = TRUE)
  # six patients are fewer than the seven configured: no ages
  expect_false(grepl("30 to 88", msg$plain, fixed = TRUE))
  expect_null(captured$data)

  withr::local_envvar(EPISODIC_MAIL_TEMPLATE_REPORT = qmd)
  msg <- episodic_scheduled_report_message(s$con, config, subscription, FALSE, "outbreak-1-v1.html", run_date = "2026-08-15", lang = "en")
  expect_equal(msg$html, "<p>report template</p>")
  expect_equal(msg$attachment_path, "outbreak-1-v1.html")
  expect_equal(captured$data$kind, "report")
  expect_equal(captured$data$attachment_name, "outbreak-1-v1.html")
  expect_null(captured$data$diff)
})

test_that("a rendered template is placed in EpiSODIC's own email document, without Quarto's head", {
  qmd <- tempfile(fileext = ".qmd")
  writeLines("---\n---", qmd)
  on.exit(unlink(qmd))
  local_mocked_bindings(episodic_quarto_available = function() TRUE)
  local_mocked_bindings(
    quarto_render = function(input, output_file, ...) {
      writeLines(
        "<!DOCTYPE html><html lang='en'><head><title>x</title><style>body{color:red}</style></head><body>\n<p>mine</p>\n</body></html>",
        file.path(dirname(input), output_file)
      )
    },
    .package = "quarto"
  )
  data <- episodic_mail_preview_data("report", lang = "ar")
  html <- episodic_mail_render("report", data, qmd)
  expect_match(html, "^<!DOCTYPE html><html lang='ar' dir='rtl'>")
  expect_match(html, paste0("<title>", episodic_html_escape(data$title), "</title>"), fixed = TRUE)
  expect_match(html, "<p>mine</p></body></html>", fixed = TRUE)
  expect_false(grepl("color:red", html, fixed = TRUE))
  expect_identical(episodic_mail_template_body("<p>no document</p>"), "<p>no document</p>")
})

test_that("the shipped templates need no internal EpiSODIC function", {
  for (kind in c("new_clusters", "report")) {
    path <- system.file("mail", paste0("episodic_default_mail_", kind, ".qmd"), package = "EpiSODIC")
    text <- readLines(path, warn = FALSE)
    expect_false(any(grepl(":::", text, fixed = TRUE)), info = kind)
    expect_true(any(grepl("html-table-processing: none", text, fixed = TRUE)), info = kind)
  }
})

test_that("the notification check reports an email template that cannot be used", {
  withr::local_envvar(EPISODIC_MAIL_TEMPLATE_REPORT = tempfile(fileext = ".qmd"))
  config <- list(notifications = list(
    enabled = TRUE,
    channels = list(ntfy = list(enabled = FALSE))
  ))
  problems <- episodic_notify_validate_config(config)
  expect_true(any(grepl("^EPISODIC_MAIL_TEMPLATE_REPORT: .*does not exist", problems)))
})

test_that("the cron run log names a configured template that cannot be used, as a warning line", {
  withr::local_envvar(
    EPISODIC_MAIL_TEMPLATE_NEW_CLUSTERS = tempfile(fileext = ".qmd"),
    EPISODIC_MAIL_TEMPLATE_REPORT = NA
  )
  expect_message(
    episodic_mail_template_trace(),
    "EPISODIC_MAIL_TEMPLATE_NEW_CLUSTERS: .*does not exist"
  )
  withr::local_envvar(EPISODIC_MAIL_TEMPLATE_NEW_CLUSTERS = NA)
  expect_silent(episodic_mail_template_trace())
})

test_that("a preview with no template writes the built-in body the email would go out with", {
  withr::local_envvar(
    EPISODIC_MAIL_TEMPLATE_NEW_CLUSTERS = NA,
    EPISODIC_MAIL_TEMPLATE_REPORT = NA
  )
  for (kind in c("new_clusters", "report")) {
    out <- tempfile(fileext = ".html")
    expect_message(
      path <- episodic_mail_template_preview(kind, output_file = out, lang = "en"),
      "built-in body"
    )
    expect_equal(path, out)
    html <- paste(readLines(out, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    expect_match(html, "<body", fixed = TRUE)
    expect_match(html, episodic_palette()$primary_text, fixed = TRUE)
    unlink(out)
  }
})

test_that("both shipped templates render, in the instance palette and the reader's language", {
  skip_if_not(episodic_quarto_available(), "needs the quarto CLI")
  for (kind in c("new_clusters", "report")) {
    template <- system.file(
      "mail",
      paste0("episodic_default_mail_", kind, ".qmd"),
      package = "EpiSODIC"
    )
    expect_true(nzchar(template), info = kind)
    for (lang in c("en", "ar")) {
      out <- tempfile(fileext = ".html")
      suppressMessages(episodic_mail_template_preview(
        kind,
        template_path = template,
        output_file = out,
        lang = lang
      ))
      html <- paste(readLines(out, encoding = "UTF-8", warn = FALSE), collapse = "\n")
      data <- episodic_mail_preview_data(kind, lang = lang)
      ref <- if (kind == "report") data$signal$ref else data$outbreaks[[1]]$ref
      expect_match(html, episodic_palette()$primary_text, fixed = TRUE, info = kind)
      expect_match(html, paste0("dir='", if (lang == "ar") "rtl" else "ltr", "'"), fixed = TRUE, info = kind)
      expect_false(grepl("<script", html, fixed = TRUE), info = kind)
      # Quarto left the layout's tables as they were
      expect_false(grepl("data-quarto-postprocess", html, fixed = TRUE), info = kind)
      expect_match(html, "table.episodic-mail-figures", fixed = TRUE, info = kind)
      expect_match(html, ref, fixed = TRUE, info = kind)
      unlink(out)
    }
  }
})
