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

#' Try the EpiSODIC App with Synthetic Outbreak Data
#'
#' The fastest way to see what EpiSODIC does: this single call creates a
#' fresh database, loads four years of synthetic laboratory data that
#' ship with the package, runs detection over it, creates a demo assessor account, and opens the
#' dashboard - all without needing access to any real laboratory system or
#' an instance configuration file. It needs nothing but the package: the
#' shipped defaults, plus the few files it writes beside the database
#' (see below).
#'
#' @param db_path Path to the SQLite database to create. Defaults to a
#'   temporary file, so repeated calls never collide and nothing is left
#'   behind once the R session ends. A database that already exists is
#'   refused, and a MariaDB/MySQL DSN is refused outright: this call
#'   generates synthetic cases and runs detection over them, which is
#'   contamination anywhere but a throwaway database.
#' @param overwrite If `TRUE`, an existing demo database at `db_path` and
#'   the three configuration files beside it are deleted and rebuilt.
#'   `FALSE` (the default) refuses instead. This deletes whatever is at
#'   that path, so it is deliberately not something the demo decides for
#'   you.
#' @param username,full_name,email,password Credentials for the demo
#'   assessor account this creates, so you can sign in and classify a
#'   cluster right away. These are placeholder values - change them for
#'   anything beyond a local demo.
#' @param launch If `TRUE` (default), opens the dashboard afterwards (see
#'   [episodic_app()]); this call blocks until you close it. Set to
#'   `FALSE` to only build the demo database and return its path, e.g. for
#'   scripting or screenshots.
#' @param run_date The date to run detection as of. Left `NULL` (the
#'   default) it is chosen for you, and which way depends on whose data
#'   this is: for the bundled synthetic data, the fixed date they were
#'   built to end on, in an influenza season, so that every demo shows
#'   the same epidemic and outbreaks; for a `cases` extract you supply
#'   yourself, the last day that extract covers, and the demo says so
#'   when it does it.
#'
#'   Neither rule is that of a scheduled run. Detection is bounded to a
#'   lookback window around `run_date`, so a run dated today against an
#'   extract from last year correctly finds nothing - which is right for
#'   a scheduled run and useless for someone trying the system out on a
#'   historical export. [episodic_cron()] therefore keeps dating its
#'   runs from the system date, as a real surveillance run must.
#' @param replay_days For the bundled synthetic data, how many of its
#'   last days are replayed as daily runs, each loading only the cases
#'   received by its date, after a first run over everything before them.
#'   A scheduled instance learns its reporting delays this way, one run
#'   at a time, and the delays are what the reporting completeness, the
#'   nowcast and the end-of-outbreak probability are computed from: with
#'   a single run there are none to learn from. Each replayed day adds a
#'   few seconds; the default, 3, is enough for the end-of-outbreak
#'   probability, and `0` builds the demo in one run, without them. A `cases`
#'   extract you supply is always run once, as of `run_date`: its receipt
#'   dates are not necessarily the dates its cases were reported.
#' @param lang Language of the dashboard and of the pathogen names in the
#'   console: `"en"`, `"ar"`,
#'   `"nl"`, `"fr"`, `"de"`, `"hi"`, `"zh"`, or `"es"`, or a regional variant of
#'   one (`"en-US"`, `"es-419"`). Defaults to the
#'   `EPISODIC_LANGUAGE` environment variable, falling back to `"en"` if
#'   that is unset.
#' @param cases,denominators The data to generate the demo
#'   from - normally data frames (or tibbles), passed on unchanged to
#'   [episodic_cron()]. Default to four years of synthetic data from
#'   the EpiSODIC Generator, [episodic_generator()], whose outbreaks
#'   are sized, timed and spread after published outbreak studies, with
#'   Influenza A as its one seasonal pathogen. They ship with the
#'   package rather than being generated on the spot, so the demo is
#'   the same every time; generate data of your own with
#'   [episodic_generator()] and pass them here to see another picture. Trying the demo with your own extract is a good way to see
#'   EpiSODIC work end to end: `cases` is checked against the
#'   [episodic_case_data] requirements first, so data it cannot use stops here
#'   with an explanation of what to fix, rather than opening a dashboard
#'   with nothing in it. Run [episodic_check_cases()] on your extract
#'   yourself to see the same findings, plus the advisory ones.
#' @param ... Arguments passed on to [episodic_app()].
#' @return Invisibly, `db_path`, with an attribute `files` naming every
#'   other file the demo leaves beside it, so that
#'   `unlink(c(db_path, attr(db_path, "files")))` removes the demo.
#' @section What the demo writes beside the database:
#' EpiSODIC has no built-in geography - no default map, and no built-in
#' rule for turning a postcode into a province - because a default for
#' either would be a default for one country. The demo therefore
#' configures its own, exactly the way a real deployment does: two files
#' named after `db_path` (`<name>-config.yaml` and
#' `<name>-pc-province.csv`), plus the postcode geometry of the northern
#' and eastern Netherlands (7000-9999) bundled with the package. A third, `<name>-pathogens.csv`, gives the
#' transmissible pathogens in the synthetic data an offspring
#' distribution (`end_r`, `end_k`), which ships empty, so the outbreak
#' dossier can show its end-of-outbreak probability. Its values are
#' illustrative, chosen for the demo, not estimates for any setting.
#' A fourth, `<name>-detection.log`, holds the detection runs' full
#' progress trace, which the console summarises in one line per step.
#'
#' The console names the three parts of EpiSODIC in turn: the EpiSODIC
#' Generator and the cases it made (or your own, when `cases` is given),
#' the EpiSODIC Detector and the outbreaks and epidemics it leaves open,
#' as the App counts them, and the EpiSODIC App with the account to sign
#' in with.
#'
#' They are left in place, so a database built with `launch = FALSE` can
#' be re-opened later with the same geography by setting `EPISODIC_DB`,
#' `EPISODIC_CONFIG`, `EPISODIC_PC_PROVINCE_MAP`,
#' `EPISODIC_PATHOGEN_CONFIG` and `EPISODIC_GEO_DATA` back to them - the paths are printed when the demo finishes. Without
#' them the database still opens; it simply shows no map and no
#' provinces. The value returned names them in its `files` attribute.
#'
#' Nothing else of the session changes: the environment variables the
#' demo sets while it runs are set back afterwards, or unset where they
#' were not set, and so is the state of the random number generator.
#' @inheritSection episodic_case_data Check your data before you run anything
#' @seealso [episodic_check_cases()] to see what EpiSODIC makes of your
#'   own extract first, and [episodic_case_data] for the shape it expects.
#' @examples
#' \dontrun{
#' # launches a blocking, interactive Shiny session against several years
#' # of freshly-generated synthetic data
#' episodic_demo()
#' }
#'
#' \donttest{
#' # non-interactive: populate a database and stop there, e.g. for scripting
#' cases <- episodic_generator(
#'   n_rows = 250, n_outbreaks = 2,
#'   start_date = as.Date("2025-01-01"), end_date = as.Date("2025-03-31")
#' )
#' cases$outbreak_id <- NULL # the answer, which no detector may see
#' db_path <- episodic_demo(launch = FALSE, cases = cases, denominators = NULL)
#' unlink(c(db_path, attr(db_path, "files")))
#' }
#' @export
episodic_demo <- function(db_path = tempfile(fileext = ".sqlite"),
                          username = "demo",
                          full_name = "Demo User",
                          email = "demo@example.org",
                          password = "demo",
                          launch = TRUE,
                          run_date = NULL,
                          replay_days = 3L,
                          lang = Sys.getenv("EPISODIC_LANGUAGE"),
                          cases = NULL,
                          denominators = NULL,
                          overwrite = FALSE,
                          ...) {
  episodic_demo_check_db_path(db_path, overwrite = overwrite)
  if (
    !is.numeric(replay_days) || length(replay_days) != 1 || is.na(replay_days) ||
      replay_days < 0 || replay_days != round(replay_days)
  ) {
    stop("`replay_days` must be a whole number of at least 0.", call. = FALSE)
  }

  # Resolved here rather than in the signature, because each of these
  # defaults depends on the others and R cannot express that: the bundled
  # demo data come with their own `run_date`, while `run_date` for
  # somebody's own extract has to come from the extract.
  #
  # `missing()`, not a `NULL` sentinel: `denominators = NULL` is a
  # meaningful thing for a caller to write - it says "no denominator
  # feed at all", and the examples below do exactly that - so "not
  # supplied" and "supplied as NULL" have to stay distinguishable.
  # Captured up front, since `missing()` stops being reliable once the
  # formal it asks about has been assigned to.
  # `NULL` counts as "not supplied" for `cases` and `run_date`, where it
  # says nothing a caller could mean, and as a real value for
  # `denominators`, where it means "no denominator feed".
  supplied_cases <- !missing(cases) && !is.null(cases)
  supplied_run_date <- !missing(run_date) && !is.null(run_date)
  supplied_denominators <- !missing(denominators)

  # `cases` is resolved to a data frame once, and the data frame is what
  # goes to `episodic_cron()`. Resolving a generator function twice
  # would produce two different data sets, and date the run from one of
  # them while detecting on the other.
  if (supplied_cases) {
    cases <- episodic_resolve_data(cases)
    if (!supplied_run_date) {
      run_date <- episodic_demo_run_date(cases)
    }
  }
  if (!supplied_cases) {
    bundled <- episodic_demo_data()
    cases <- bundled$cases
    if (!supplied_run_date) {
      run_date <- bundled$run_date
    }
    if (!supplied_denominators) {
      denominators <- bundled$denominators
    }
  }
  run_dates <- if (supplied_cases) {
    as.Date(run_date)
  } else {
    as.Date(run_date) - rev(seq_len(replay_days + 1L) - 1L)
  }

  # The session is left as it was found: each variable the demo sets is
  # set back, or unset where it was not set, and the random number
  # generator's state is put back as a whole, over everything the demo
  # runs.
  env_old <- Sys.getenv(episodic_demo_env_vars, unset = NA, names = TRUE)
  seed_old <- episodic_seed_snapshot()
  on.exit(episodic_demo_restore(env_old, seed_old), add = TRUE)

  # The demo configures its own geography exactly the way a real
  # deployment does, through the documented environment variables, rather
  # than relying on EpiSODIC guessing. There is no guess left to rely on:
  # neither the map nor the province level has a built-in default,
  # because a default for either is a default for one *country*, and this
  # package is meant to run in any of them.
  #
  # Written beside the database rather than into a temporary file, and
  # not removed afterwards, so that `episodic_demo(launch = FALSE)`
  # leaves behind a demo somebody can actually re-open: the database on
  # its own, with these variables unset again, would show no map and no
  # provinces. `episodic_demo_files()` names them.
  demo <- episodic_demo_files(db_path)
  writeLines(episodic_demo_config_yaml(), demo$config)
  utils::write.csv(
    episodic_demo_pc_province_map(),
    demo$pc_province_map,
    row.names = FALSE,
    quote = FALSE
  )
  utils::write.csv(
    episodic_demo_pathogen_config(),
    demo$pathogen_config,
    row.names = FALSE
  )
  geo_path <- episodic_geo_source_default_path()
  Sys.setenv(
    EPISODIC_CONFIG = demo$config,
    EPISODIC_DB = db_path,
    EPISODIC_PC_PROVINCE_MAP = demo$pc_province_map,
    EPISODIC_PATHOGEN_CONFIG = demo$pathogen_config
  )
  if (file.exists(geo_path)) {
    Sys.setenv(EPISODIC_GEO_DATA = geo_path)
  }

  cases <- episodic_resolve_data(cases)
  denominators <- episodic_resolve_data(denominators)
  # Every run writes its full progress trace, a few hundred lines a run;
  # that is what a scheduled run's log is for, not what somebody trying
  # the system out wants to scroll through. It goes to a file beside the
  # database, and the console shows one line per step.
  # Each of the three parts of EpiSODIC under its own name, since the
  # demo is where most people first meet them: what the Generator made,
  # what the Detector found in it, and the App to assess it in.
  episodic_demo_say_cases(cases, generated = !supplied_cases)
  cli::cli_rule(left = cli::style_bold("EpiSODIC Detector"))
  if (supplied_cases && !supplied_run_date) {
    cli::cli_alert_info("Detecting as of {format(run_date)}, the last day your case data covers")
  }
  episodic_demo_detect(db_path, cases, denominators, run_dates, log = demo$log)
  episodic_demo_say_found(db_path, lang = lang)
  cli::cli_alert_info("Detection log: {.path {demo$log}}")

  episodic_add_user(
    db_path = db_path,
    username = username,
    full_name = full_name,
    email = email,
    password = password,
    is_admin = TRUE,
    role = "assessor",
    # The one account in a throwaway database, whose password is printed
    # two lines below - there is nothing for a forced change to protect.
    # Recorded on the account, not arranged by `episodic_auth_must_change()`
    # special-casing the username: that would be a hardcoded credential in
    # the sign-in path of a package other people deploy.
    must_change = FALSE
  )
  cli::cli_rule(left = cli::style_bold("EpiSODIC App"))
  if (isTRUE(launch)) {
    cli::cli_alert_success("Starting the App")
  } else {
    cli::cli_alert_success("The App is ready")
  }
  cli::cli_bullets(c(
    " " = "Sign in as {.strong {username}}, password {.strong {password}} (admin)",
    " " = paste0(
      "To re-open this demo later",
      # R removes its session's temporary directory when the session
      # ends, and the demo's files with it.
      if (episodic_demo_in_tempdir(db_path)) " (ONLY in this session)" else "",
      ", with its geography:"
    )
  ))
  # Indented under the line that introduces them, as the sign-in is.
  cli::cli_code(paste0("  ", c(
    paste0("Sys.setenv("),
    paste0("  EPISODIC_DB = \"", db_path, "\","),
    paste0("  EPISODIC_CONFIG = \"", demo$config, "\","),
    paste0("  EPISODIC_PC_PROVINCE_MAP = \"", demo$pc_province_map, "\","),
    paste0(
      "  EPISODIC_PATHOGEN_CONFIG = \"", demo$pathogen_config, "\"",
      if (file.exists(geo_path)) ","
    ),
    if (file.exists(geo_path)) paste0("  EPISODIC_GEO_DATA = \"", geo_path, "\""),
    ")",
    "episodic_app()"
  )))
  cli::cli_rule()

  if (isTRUE(launch)) {
    episodic_app(db_path = db_path, lang = lang, ...)
  }

  invisible(structure(db_path, files = episodic_demo_written(db_path)))
}

#' The environment variables `episodic_demo()` sets for its run
#' @keywords internal
#' @noRd
episodic_demo_env_vars <- c(
  "EPISODIC_CONFIG",
  "EPISODIC_DB",
  "EPISODIC_GEO_DATA",
  "EPISODIC_PC_PROVINCE_MAP",
  "EPISODIC_PATHOGEN_CONFIG"
)

#' Put the session back as `episodic_demo()` found it
#'
#' @param env_old The variables' values before the demo, `NA` where one
#'   was not set.
#' @param seed_old From `episodic_seed_snapshot()` before the demo.
#' @keywords internal
#' @noRd
episodic_demo_restore <- function(env_old, seed_old) {
  set <- !is.na(env_old)
  if (any(set)) {
    do.call(Sys.setenv, as.list(env_old[set]))
  }
  if (any(!set)) {
    Sys.unsetenv(names(env_old)[!set])
  }
  episodic_seed_restore(seed_old)
}

#' Every file `episodic_demo()` leaves beside its database
#'
#' The four it writes, and SQLite's write-ahead log and shared-memory
#' files, which exist only while a connection is open but are named so
#' that a clean-up removes them in any case.
#' @param db_path The demo database.
#' @return A character vector of paths, some of which may not exist.
#' @keywords internal
#' @noRd
episodic_demo_written <- function(db_path) {
  c(unname(unlist(episodic_demo_files(db_path))), paste0(db_path, c("-wal", "-shm")))
}

#' Whether a path lies in this R session's temporary directory
#' @param path A file path.
#' @return `TRUE` or `FALSE`.
#' @keywords internal
#' @noRd
episodic_demo_in_tempdir <- function(path) {
  dir <- normalizePath(dirname(path), winslash = "/", mustWork = FALSE)
  temp <- normalizePath(tempdir(), winslash = "/", mustWork = FALSE)
  identical(dir, temp) || startsWith(dir, paste0(temp, "/"))
}

#' Say what the demo detects on, under the EpiSODIC Generator's name
#'
#' The bundled cases are the Generator's, with outbreaks seeded in them;
#' somebody's own extract is announced as theirs, not as the Generator's.
#'
#' @param cases The case data the demo detects on.
#' @param generated Whether they are the bundled, generated ones.
#' @return Invisible `NULL`.
#' @keywords internal
#' @noRd
episodic_demo_say_cases <- function(cases, generated) {
  # Grouped for reading, so cli is told the count apart from its text.
  n_cases <- nrow(cases)
  n_cases_text <- format(n_cases, big.mark = ",")
  n_pathogens <- length(unique(cases$pathogen))
  n_institutions <- length(unique(cases$institution_key))
  dates <- as.Date(cases$sample_date)
  from <- format(min(dates, na.rm = TRUE))
  to <- format(max(dates, na.rm = TRUE))
  if (generated) {
    cli::cli_rule(left = cli::style_bold("EpiSODIC Generator"))
  } else {
    cli::cli_rule(left = cli::style_bold("Your case data"))
  }
  cli::cli_alert_success(paste0(
    "Cases retrieved: {n_cases_text} {cli::qty(n_cases)}", if (generated) "synthetic " else "",
    "case{?s} of {n_pathogens} pathogen{?s} from {n_institutions} institution{?s}, ",
    "{from} to {to}"
  ))
  invisible(NULL)
}

#' Say what the demo's detection leaves open, as the App counts it
#'
#' The same two lists the App's navigation bar counts
#' (`episodic_app_open_clusters()`, `episodic_app_open_epidemics()`), so
#' the numbers here are the ones the App opens with.
#'
#' @param db_path The demo database.
#' @param lang The language of the pathogen names, the one the App opens in.
#' @return Invisible `NULL`.
#' @keywords internal
#' @noRd
episodic_demo_say_found <- function(db_path, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  con <- episodic_db_connect(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  outbreaks <- episodic_app_open_clusters(con, lang = lang)
  epidemics <- episodic_app_open_epidemics(con, lang = lang)
  n_outbreaks <- nrow(outbreaks)
  n_epidemics <- nrow(epidemics)
  if (n_outbreaks + n_epidemics == 0) {
    cli::cli_alert_info("No outbreak or epidemic is open at the end of the runs")
    return(invisible(NULL))
  }
  cli::cli_alert_success(paste0(
    "Found {n_outbreaks} open outbreak{?s} and {n_epidemics} open epidemic{?s}, ",
    "ready to assess"
  ))
  by_pathogen <- function(rows) {
    names <- episodic_ov_short_name(rows$pathogen, lang = lang)
    counts <- sort(table(names), decreasing = TRUE)
    paste0(names(counts), " (", as.integer(counts), ")", collapse = ", ")
  }
  found <- c(
    if (n_outbreaks > 0) paste0("Outbreaks: ", by_pathogen(outbreaks)),
    if (n_epidemics > 0) {
      paste0(
        if (n_epidemics == 1) "Epidemic: " else "Epidemics: ",
        paste0(
          episodic_ov_short_name(epidemics$pathogen, lang = lang),
          " (", sub("^pathogen_", "", epidemics$level), ")",
          collapse = ", "
        )
      )
    }
  )
  # Interpolated, not passed as format strings: a pathogen name is text.
  for (line in found) {
    cli::cli_bullets(c(" " = "{line}"))
  }
  invisible(NULL)
}

#' Run the demo's detection, once or as a replay of daily runs
#'
#' With one date, one run over all of `cases`. With several, one run per
#' date, oldest first, each over the cases received by that date and the
#' denominators sampled by it, as a scheduled instance would have loaded
#' them: the first run sees the history, and each later one what arrived
#' since, so the runs record when each case was first seen.
#'
#' The runs' own progress trace goes to `log` rather than the console,
#' which shows one updating line per step instead. A line a run marks as
#' a failure (`episodic_trace(severity = "danger")`) is still counted, and
#' the console says how many there were and where to read them.
#'
#' @param db_path The demo database.
#' @param cases,denominators Data frames; `denominators` may be `NULL`.
#' @param run_dates The dates to run as of, oldest first.
#' @param log Path of the file the runs' progress trace is written to, or
#'   `NULL` to leave it on the console, as `episodic_cron()` writes it.
#' @return Invisible `NULL`.
#' @keywords internal
#' @noRd
episodic_demo_detect <- function(db_path, cases, denominators, run_dates, log = NULL) {
  run_dates <- as.Date(run_dates)
  replay <- length(run_dates) > 1
  failures <- 0L
  if (!is.null(log)) {
    log_con <- file(log, open = "w")
    on.exit(close(log_con), add = TRUE)
  }
  run_one <- function(day) {
    run <- function() {
      episodic_cron(
        cases = if (replay) {
          cases[which(as.Date(cases$receipt_date) <= day), , drop = FALSE]
        } else {
          cases
        },
        db_path = db_path,
        denominators = if (replay && !is.null(denominators)) {
          denominators[which(as.Date(denominators$sample_date) <= day), , drop = FALSE]
        } else {
          denominators
        },
        run_date = day
      )
    }
    if (is.null(log)) {
      return(run())
    }
    withCallingHandlers(
      run(),
      message = function(m) {
        if (inherits(m, "episodic_trace_danger")) {
          failures <<- failures + 1L
        }
        cat(conditionMessage(m), file = log_con, sep = "")
        invokeRestart("muffleMessage")
      }
    )
  }

  first <- format(run_dates[1])
  cli::cli_progress_step(
    "Detecting clusters in the case history",
    msg_done = "Detected clusters up to {first}",
    msg_failed = "Detection over the case history failed; see {.path {log}}"
  )
  run_one(run_dates[1])
  if (replay) {
    n <- length(run_dates) - 1L
    i <- 0L
    day_label <- format(run_dates[2])
    cli::cli_progress_step(
      "Replaying daily run {i + 1} of {n} ({day_label})",
      msg_done = "Replayed {n} daily run{?s}, up to {format(run_dates[length(run_dates)])}",
      msg_failed = "Daily run {i + 1} of {n} ({day_label}) failed; see {.path {log}}"
    )
    for (k in seq_len(n)) {
      i <- k - 1L
      day_label <- format(run_dates[k + 1L])
      cli::cli_progress_update()
      run_one(run_dates[k + 1L])
    }
  }
  cli::cli_progress_done()
  if (failures > 0) {
    cli::cli_alert_danger(
      "{failures} step{?s} of the detection runs failed; see {.path {log}}."
    )
  }
  invisible(NULL)
}

#' Refuse to build a demo anywhere but a throwaway database
#'
#' `episodic_demo()` generates synthetic cases and runs detection over
#' them. Pointed at a database that already holds data, that is not a
#' demo: the synthetic cases land in `episodic_case` alongside the real
#' ones, reach every denominator, line list and patient search, and
#' cannot be told apart afterwards without knowing which run wrote them.
#' A MariaDB/MySQL DSN is refused whatever it contains, since the demo
#' writes three configuration files named after `db_path` and a DSN is a
#' server instance rather than a scratch file.
#'
#' @param db_path The path the demo was asked to build at.
#' @param overwrite Whether the caller explicitly asked for an existing
#'   demo database to be deleted and rebuilt.
#' @return Invisible `NULL`, or an error.
#' @keywords internal
#' @noRd
episodic_demo_check_db_path <- function(db_path, overwrite = FALSE) {
  usable <- is.character(db_path) && length(db_path) == 1 &&
    !is.na(db_path) && nzchar(db_path)
  if (!usable) {
    stop(
      "`db_path` must be a single non-empty path to an SQLite file.",
      call. = FALSE
    )
  }
  if (episodic_db_dialect(db_path) != "sqlite") {
    stop(
      "episodic_demo() builds a throwaway SQLite database and writes two ",
      "configuration files beside it, so it cannot be pointed at a ",
      "MariaDB/MySQL instance. Leave `db_path` at its default, or give a ",
      "path to a file that does not exist yet.",
      call. = FALSE
    )
  }
  if (!file.exists(db_path)) {
    return(invisible(NULL))
  }
  if (!isTRUE(overwrite)) {
    stop(
      "There is already a database at ",
      db_path,
      ". episodic_demo() generates synthetic cases and runs detection over ",
      "them, so building a demo here would mix synthetic data into whatever ",
      "is already stored - irreversibly, and invisibly, if this is a real ",
      "instance. Give a `db_path` that does not exist yet, or pass ",
      "overwrite = TRUE to delete this one and rebuild it.",
      call. = FALSE
    )
  }

  demo <- episodic_demo_files(db_path)
  existing <- c(db_path, unlist(demo, use.names = FALSE))
  existing <- existing[file.exists(existing)]
  removed <- unlink(existing)
  if (removed != 0 || any(file.exists(existing))) {
    stop(
      "Could not remove the existing demo at ",
      db_path,
      " - delete it yourself, or give a `db_path` that does not exist yet.",
      call. = FALSE
    )
  }
  message("Removed the existing demo at ", db_path, ".")
  invisible(NULL)
}

#' Where `episodic_demo()` writes the configuration it runs against
#'
#' Beside the database, named after it, so a demo built with
#' `launch = FALSE` can be re-opened later by pointing `EPISODIC_CONFIG`,
#' `EPISODIC_PC_PROVINCE_MAP` and `EPISODIC_PATHOGEN_CONFIG` back at these
#' three files. The fourth, `log`, is the detection runs' progress trace.
#' @param db_path The demo database's path.
#' @return A list with `config`, `pc_province_map`, `pathogen_config` and
#'   `log` paths.
#' @keywords internal
#' @noRd
episodic_demo_files <- function(db_path) {
  base <- tools::file_path_sans_ext(db_path)
  list(
    config = paste0(base, "-config.yaml"),
    pc_province_map = paste0(base, "-pc-province.csv"),
    pathogen_config = paste0(base, "-pathogens.csv"),
    log = paste0(base, "-detection.log")
  )
}

#' The pathogen configuration overlay `episodic_demo()` runs against
#'
#' An offspring distribution for each transmissible pathogen the
#' synthetic generator draws, which the shipped configuration leaves
#' empty, so the demo's outbreaks of them get an end-of-outbreak
#' probability. The values are illustrative, chosen so the demo has
#' something to show: a mean below one and strong overdispersion, not an
#' estimate for any pathogen or setting. An instance sets its own, from a
#' source it has checked.
#' @return A data frame with `pathogen`, `end_r` and `end_k`.
#' @keywords internal
#' @noRd
episodic_demo_pathogen_config <- function() {
  data.frame(
    pathogen = c("Bordetella pertussis", "Influenza A", "Norovirus", "RSV"),
    end_r = 0.8,
    end_k = 0.5,
    stringsAsFactors = FALSE
  )
}

#' The demo's bundled synthetic data
#'
#' Four years of cases from the EpiSODIC Generator,
#' [episodic_generator()], with their denominators and the date the demo
#' runs as of, built once by `data-raw/demo_data.R` and shipped in
#' `inst/demo/`. Bundled rather than generated on the spot, so every demo
#' shows the same, chosen picture: detection is stochastic in which
#' streams it flags, and a draw anchored to today's date would show a
#' different set of epidemics and outbreaks every week. The run date is
#' fixed for the same reason, and falls in an influenza season.
#' @return A list of `cases` and `denominators` (data frames) and
#'   `run_date` (a `Date`).
#' @keywords internal
#' @noRd
episodic_demo_data <- function() {
  path <- system.file("demo", "episodic_demo_data.rds", package = "EpiSODIC")
  if (!nzchar(path)) {
    stop("The bundled demo data are missing from this installation of EpiSODIC.", call. = FALSE)
  }
  readRDS(path)
}

#' The instance configuration `episodic_demo()` runs against
#'
#' The shipped defaults plus the demo's own geography: the synthetic data
#' covers the northern Netherlands, and naming that in a config file is
#' how any instance names its own. And a nowcast reporting horizon of a
#' week, which the synthetic data's receipt delays stay within, so the
#' replayed days (`replay_days`) observe delays in full.
#' @return A character vector of YAML lines.
#' @keywords internal
#' @noRd
episodic_demo_config_yaml <- function() {
  c(
    "geography:",
    "  region_code: NORTHERN_NETHERLANDS",
    "  area_code_prefix: \"AREA-\"",
    "  area_pc_characters: 2",
    # MEM at the region alone: the demo's one seasonal pathogen is then
    # one epidemic, not one per province besides.
    "mem:",
    "  levels:",
    "    - pathogen_region",
    # The synthetic cases are received within days of sampling, so a week
    # covers their reporting delays; with the shipped three weeks, the
    # replayed days would not yet have observed one delay in full, and
    # the demo would have no nowcast to show.
    "forecast:",
    "  nowcast:",
    "    max_delay_days: 7"
  )
}

#' The postcode-to-province mapping `episodic_demo()` runs against
#'
#' The synthetic generator draws its postcodes from three Dutch
#' provinces (`episodic_synthetic_pc_pool()`), and EpiSODIC has no
#' built-in rule for turning a postcode into a province in any country -
#' so the demo supplies one, in exactly the CSV form
#' `EPISODIC_PC_PROVINCE_MAP` documents. Covering the whole 7000-9999
#' range rather than only the pool a given run happens to draw keeps it
#' correct for every run.
#'
#' @return A data frame with `pc` and `province_code` columns.
#' @keywords internal
#' @noRd
episodic_demo_pc_province_map <- function() {
  pc <- sprintf("%04d", 7000:9999)
  province <- c(
    "7" = "PROV_DRENTHE",
    "8" = "PROV_FRYSLAN",
    "9" = "PROV_GRONINGEN"
  )[substr(pc, 1, 1)]
  data.frame(
    pc = pc,
    province_code = unname(province),
    stringsAsFactors = FALSE
  )
}

#' The date to run a demo of somebody's own extract as of
#'
#' The last day the extract covers. Anything later is a run that looks
#' back at data older than its own detection window and finds nothing,
#' which is correct behaviour and a poor first impression - and the
#' reason `episodic_demo()` does this while `episodic_cron()`
#' deliberately does not.
#'
#' @param cases A resolved case data frame.
#' @return A single `Date`; the bundled demo data's run date when the
#'   extract carries no usable `sample_date` at all, since there is
#'   nothing in it to date the run from.
#' @keywords internal
#' @noRd
episodic_demo_run_date <- function(cases) {
  dates <- suppressWarnings(as.Date(cases$sample_date))
  dates <- dates[!is.na(dates)]
  if (length(dates) == 0) {
    return(episodic_demo_data()$run_date)
  }
  max(dates)
}
