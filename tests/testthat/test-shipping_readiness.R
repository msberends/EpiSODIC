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

# The complete-week rule, the language fallback, the schema version and
# the mail encoding: four things that fail silently when they fail, and
# that a laboratory outside the one this package was written at meets
# first.

# ---- Farrington weekly bins --------------------------------------------

test_that("the last weekly bin is the last COMPLETE week, not a partial one", {
  # 2025-06-30 is a Monday. The week starting that day has one day of data
  # in it; binning to it and comparing that against a baseline of full
  # weeks is a systematic undercount that suppresses the alarm.
  expect_equal(
    episodic_last_complete_week_start(as.Date("2025-06-30")),
    as.Date("2025-06-23")
  )
  # 2025-06-29 is a Sunday: its own week has just finished, so it counts.
  expect_equal(
    episodic_last_complete_week_start(as.Date("2025-06-29")),
    as.Date("2025-06-23")
  )
  expect_equal(
    episodic_last_complete_week_start(as.Date("2025-07-05")),
    as.Date("2025-06-23")
  )
  # %u is locale-independent, so a Monday is a Monday everywhere.
  expect_equal(episodic_week_start(as.Date("2025-06-25")), as.Date("2025-06-23"))
})

test_that("weekly bins end on a complete week and count every case in it", {
  dates <- as.Date(c("2025-06-23", "2025-06-24", "2025-06-29", "2025-07-01"))
  weekly <- episodic_weekly_bins(dates, run_date = as.Date("2025-07-02"))
  expect_equal(weekly$week_start[length(weekly$week_start)], as.Date("2025-06-23"))
  # The case on 2025-07-01 falls in the still-running week and is
  # correctly not counted anywhere yet.
  expect_equal(sum(weekly$counts), 3)
})

test_that("no complete week yet yields no bins rather than an error", {
  weekly <- episodic_weekly_bins(
    as.Date("2025-07-01"),
    run_date = as.Date("2025-07-02")
  )
  expect_equal(length(weekly$counts), 0)
  expect_s3_class(weekly$week_start, "Date")
})

# ---- Language resolution ------------------------------------------------

test_that("an unsupported EPISODIC_LANGUAGE falls back to English instead of crashing", {
  # A hard error here took the whole dashboard down on every render, and
  # a locale-shaped value is a reasonable thing for an operator to set.
  expect_warning(resolved <- episodic_lang("pt"), "no translations")
  expect_equal(resolved, "en")
  # Warned once per value per session, not on every render.
  expect_silent(episodic_lang("pt"))
  expect_equal(episodic_lang(""), "en")
  expect_equal(episodic_lang(NA), "en")
  expect_equal(episodic_lang("nl"), "nl")

  # `en_GB` is British English written out, which is what `en` is - not
  # a language EpiSODIC has no translations for.
  expect_silent(resolved <- episodic_lang("en_GB"))
  expect_equal(resolved, "en")
})

test_that("every shipped language has a file, and Arabic is right to left", {
  for (lang in episodic_languages) {
    expect_type(episodic_i18n_load(lang), "character")
  }
  expect_true(episodic_lang_is_rtl("ar"))
  expect_equal(episodic_lang_dir("ar"), "rtl")
  expect_false(episodic_lang_is_rtl("en"))
  expect_equal(episodic_lang_dir("nl"), "ltr")
  expect_warning(expect_equal(episodic_lang_dir("pt-BR"), "ltr"))
})

test_that("the dashboard declares its language and direction on the document", {
  # `as.character()` on a bslib page renders the body only - the <head>
  # is carried separately and comes back from `htmltools::renderTags()`,
  # which is where anything in `shiny::tags$head()` actually lands.
  head_of <- function(lang) {
    rendered <- htmltools::renderTags(episodic_app_ui(lang = lang))
    paste(
      c(as.character(rendered$head), as.character(rendered$html)),
      collapse = "\n"
    )
  }
  ar <- head_of("ar")
  expect_match(ar, "setAttribute('lang', 'ar')", fixed = TRUE)
  expect_match(ar, "setAttribute('dir', 'rtl')", fixed = TRUE)

  en <- head_of("en")
  expect_match(en, "setAttribute('lang', 'en')", fixed = TRUE)
  expect_match(en, "setAttribute('dir', 'ltr')", fixed = TRUE)

  # An unshipped language falls back to English in both attributes, so
  # the page never claims a language it has no text for.
  #
  # `episodic_lang()` warns once per unrecognised value per session, and
  # an earlier test in this file has already spent "pt" - so clear that
  # registry rather than assert a warning that has already been issued.
  rm(list = ls(envir = episodic_lang_warned), envir = episodic_lang_warned)
  expect_warning(pt <- head_of("pt"), "no translations")
  expect_match(pt, "setAttribute('lang', 'en')", fixed = TRUE)
})

test_that("the stylesheet stays free of physical left/right properties", {
  # Logical properties are what make the whole layout mirror itself in
  # Arabic with no per-direction rules to keep in step; a margin-left
  # added later is a component that stays stubbornly left-aligned.
  css_path <- system.file("app", "www", "episodic.css", package = "EpiSODIC")
  if (identical(css_path, "")) {
    css_path <- file.path("inst", "app", "www", "episodic.css")
  }
  skip_if_not(file.exists(css_path))
  declarations <- grep(
    "^\\s*(margin|padding|border)-(left|right)\\b|^\\s*text-align:\\s*(left|right)\\b",
    readLines(css_path, warn = FALSE),
    value = TRUE
  )
  expect_equal(declarations, character(0))
})

# ---- Schema versioning --------------------------------------------------

test_that("a freshly created database records the schema version it was built at", {
  path <- episodic_test_db_path()
  on.exit(unlink(path))
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  expect_equal(episodic_db_schema_version(con), episodic_schema_version)
})

# A database from a pre-release schema: the current one with its version
# rows replaced by `version`, or with the version table dropped when
# `version` is NA.
prerelease_db <- function(version) {
  path <- episodic_test_db_path()
  con <- episodic_db_connect(path)
  if (is.na(version)) {
    DBI::dbExecute(con, "DROP TABLE episodic_schema_version")
  } else {
    DBI::dbExecute(con, "DELETE FROM episodic_schema_version")
    DBI::dbExecute(
      con,
      "INSERT INTO episodic_schema_version (version, applied_at, applied_by)
       VALUES (?, '2026-01-01T00:00:00Z', '0.27.0')",
      params = list(as.integer(version))
    )
  }
  DBI::dbDisconnect(con)
  path
}

test_that("a database with no schema version is refused as pre-release, and left as it was", {
  path <- prerelease_db(NA)
  on.exit(unlink(c(path, Sys.glob(paste0(path, ".schema-*.bak")))))

  expect_error(episodic_db_connect(path), "pre-release EpiSODIC")
  expect_error(episodic_db_connect(path), "episodic_db_create(path, overwrite = TRUE)", fixed = TRUE)
  expect_error(episodic_db_migrate(path), "carries no schema version")
  expect_error(episodic_db_migrate(path), "cannot be brought forward")

  con <- episodic_db_connect(path, check_schema_version = FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  # Not adopted: no version table is created, nothing is stamped, and no
  # copy is taken of a database nothing was done to.
  expect_false(DBI::dbExistsTable(con, "episodic_schema_version"))
  expect_length(Sys.glob(paste0(path, ".schema-*.bak")), 0L)
})

test_that("a database below the baseline is refused as pre-release by connect, migrate and a run", {
  path <- prerelease_db(episodic_schema_baseline - 1L)
  on.exit(unlink(c(path, Sys.glob(paste0(path, ".schema-*.bak")))))

  below <- paste0("schema version ", episodic_schema_baseline - 1L)
  expect_error(episodic_db_connect(path), below)
  expect_error(episodic_db_connect(path), "pre-release EpiSODIC")
  expect_error(episodic_db_migrate(path), "cannot be brought forward")
  expect_error(
    suppressMessages(episodic_run_cron(
      cases = episodic_synthetic_cases(
        start_date = as.Date("2024-06-01"),
        end_date = as.Date("2024-08-31"),
        seed = 3
      ),
      db_path = path,
      run_date = as.Date("2024-08-31")
    )),
    "pre-release EpiSODIC"
  )

  con <- episodic_db_connect(path, check_schema_version = FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  # Never brought forward, whatever asked.
  expect_equal(episodic_db_schema_version(con), episodic_schema_baseline - 1L)
  expect_length(Sys.glob(paste0(path, ".schema-*.bak")), 0L)
  # The refused run is recorded where the database can hold it.
  runs <- DBI::dbGetQuery(con, "SELECT status, error_text FROM episodic_detection_run")
  expect_identical(runs$status, "failed")
  expect_match(runs$error_text, "pre-release EpiSODIC")
})

test_that("the pre-release refusal names the remedy and what is not carried over", {
  message <- episodic_db_schema_prerelease_message(7L)
  expect_match(message, "schema version 7", fixed = TRUE)
  expect_match(message, paste0("before schema version ", episodic_schema_baseline), fixed = TRUE)
  expect_match(message, "episodic_db_create(path, overwrite = TRUE)", fixed = TRUE)
  expect_match(message, "episodic_run_cron()", fixed = TRUE)
  expect_match(message, "not carried over", fixed = TRUE)
  expect_match(episodic_db_schema_prerelease_message(NA_integer_), "carries no schema version")
})

test_that("the baseline is not above the current schema version", {
  expect_true(episodic_schema_baseline <= episodic_schema_version)
})

test_that("a database from a newer EpiSODIC is refused rather than half-read", {
  path <- episodic_test_db_path()
  on.exit(unlink(path))
  con <- episodic_db_connect(path)
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_schema_version (version, applied_at, applied_by)
     VALUES (?, ?, ?)",
    params = list(episodic_schema_version + 1L, "2099-01-01T00:00:00Z", "99.0.0")
  )
  DBI::dbDisconnect(con)

  expect_error(episodic_db_connect(path), "newer than the version")
  expect_error(episodic_db_migrate(path), "newer than the version")
})

test_that("migrating an already-current database changes nothing", {
  path <- episodic_test_db_path()
  on.exit(unlink(path))
  expect_message(version <- episodic_db_migrate(path), "schema version")
  expect_equal(version, episodic_schema_version)
})

test_that("every version above the baseline up to the current one has a migration registered", {
  # A version bumped without a migration is a database nobody can bring
  # forward, discovered by an operator on upgrade day rather than here.
  migrations <- episodic_db_migrations()
  versions <- seq_len(episodic_schema_version)
  expect_identical(
    as.character(names(migrations)),
    as.character(versions[versions > episodic_schema_baseline])
  )
  for (step in migrations) {
    expect_type(step, "closure")
    expect_named(formals(step), c("con", "dialect"))
  }
})

# ---- Mail encoding ------------------------------------------------------

test_that("a non-ASCII subject is RFC 2047 encoded, and an ASCII one is left alone", {
  expect_equal(episodic_notify_header_encode("Outbreak report"), "Outbreak report")
  encoded <- episodic_notify_header_encode("Uitbraak Fryslân")
  expect_match(encoded, "^=\\?UTF-8\\?B\\?")
  expect_match(encoded, "\\?=$")
  expect_false(grepl("[^\x01-\x7F]", encoded, useBytes = TRUE))
})

test_that("a newline in a header value cannot inject a header", {
  # The subject is built from a pathogen name and a location, which came
  # from an operator's own data feed.
  expect_false(grepl(
    "[\r\n]",
    episodic_notify_header_encode("Norovirus\r\nBcc: someone@example.org")
  ))
})

test_that("base64 bodies are wrapped to the length RFC 2045 allows", {
  wrapped <- episodic_notify_base64_wrap(strrep("A", 500))
  expect_true(all(nchar(strsplit(wrapped, "\r\n")[[1]]) <= 76))
  expect_equal(gsub("[\r\n]", "", wrapped), strrep("A", 500))
  expect_equal(episodic_notify_base64_wrap(""), "")
})

test_that("a MIME message is 7-bit clean whatever language it is written in", {
  message_body <- "<p>إنذار تفشي</p>"
  mime <- episodic_notify_mime_message(
    from = "a@example.org",
    to = "b@example.org",
    subject = "爆发报告",
    html_body = message_body
  )
  expect_false(grepl("[^\x01-\x7F]", mime, useBytes = TRUE))
  expect_match(mime, "Content-Transfer-Encoding: base64", fixed = TRUE)
  expect_match(mime, "Subject: =?UTF-8?B?", fixed = TRUE)
})

test_that("an attached report is base64, wrapped, and named safely", {
  attachment <- tempfile(fileext = ".html")
  on.exit(unlink(attachment))
  writeLines(strrep("x", 4000), attachment)

  mime <- episodic_notify_mime_message(
    from = "a@example.org",
    to = c("b@example.org", "c@example.org"),
    subject = "Report",
    html_body = "<p>see attached</p>",
    attachment_path = attachment
  )
  expect_match(mime, "multipart/mixed", fixed = TRUE)
  expect_match(mime, "Content-Disposition: attachment", fixed = TRUE)
  expect_true(all(nchar(strsplit(mime, "\r\n")[[1]]) <= 998))
})

test_that("no test helper changes the session's environment variables", {
  # `devtools::load_all()` sources every helper-*.R into the interactive
  # session, so a helper that sets an environment variable sets it for
  # the operator's console too - and EPISODIC_CONFIG, EPISODIC_DB and the
  # like decide what every dashboard and detection run started there
  # reads. What the suite needs set goes in a setup-*.R file, which only
  # the test runner sources and which restores what it changed.
  helpers <- list.files(
    testthat::test_path(),
    pattern = "^helper.*\\.R$",
    full.names = TRUE
  )
  expect_gt(length(helpers), 0)
  for (f in helpers) {
    code <- readLines(f, warn = FALSE)
    code <- code[!grepl("^\\s*#", code)]
    expect_false(
      any(grepl("Sys\\.setenv\\(|Sys\\.unsetenv\\(|local_envvar\\(", code)),
      info = basename(f)
    )
  }
})
