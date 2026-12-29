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

#' The EpiSODIC Detector: Find Outbreaks and Epidemics in a Data Frame
#'
#' @description
#' \if{html}{\figure{episodic_detector.svg}{options: style="height: 130px;" alt="The EpiSODIC Detector"}}
#'
#' The EpiSODIC Detector is one of the three parts of EpiSODIC, beside the
#' EpiSODIC Generator ([episodic_simulate_cases()]) and the EpiSODIC App
#' ([episodic_run_app()]). It works without the App: laboratory cases go in as a
#' data frame, and the outbreaks and epidemics found in them come out as
#' one, a row each. Nothing has to be set up first, and nothing is sent
#' anywhere.
#'
#' [episodic_detected_cases()] returns the cases each of them consists of.
#'
#' @section What the case data needs:
#'
#' Three things: `sample_date`, `pathogen`, and a place, which is an
#' institution (`institution_display_name` or `institution_key`), a `ward`,
#' a postcode area (`pc`), or any combination of them. Every other column
#' of the [case data][episodic_case_data] may be left out, and is used when
#' it is there. What is assumed for a column that is left out is said in a
#' message:
#'
#' - without `patient_key`, every row counts as a patient of its own, so a
#'   patient who is tested twice counts twice;
#' - without `institution_type`, every institution counts as a hospital,
#'   the type that is followed both per ward and as a whole;
#' - without an institution, wards are taken to be those of one hospital;
#' - with postcode areas only, the same-place rule, which looks at wards and
#'   institutions, is left out.
#'
#' Columns that are not part of the case data are not used for detection,
#' and are still there in the result of [episodic_detected_cases()]. This
#' includes the `outbreak_id` of [episodic_simulate_cases()], so simulated
#' cases can be used as they are and the result compared with the truth.
#'
#' A pathogen name that is not recognised gives a warning, since its cases
#' are in no outbreak; `episodic_pathogen_catalogue_table()` and
#' `AMR::microorganisms` hold the names that are.
#'
#' @section How detection runs:
#'
#' Week by week, as it would have run at the time: on every Sunday of the
#' period, and on `to` when that is another day, with the cases sampled up
#' to that day. Up to 13 weekly runs before `from` come first, so that the
#' period does not begin with everything already going on. This is how
#' detection was validated, see `vignette("detection-validation")`, and it
#' is what gives each outbreak the date it was detected on. A year takes a
#' few minutes.
#'
#' With `weekly = FALSE`, detection runs once, on `to`, and looks back as
#' far as the detectors do, up to 90 days. This is the situation on that
#' day, in seconds, without dates of detection.
#'
#' The shipped configuration is used, unless `config` or `pathogen_config`
#' changes it. The configuration of an instance (`EPISODIC_CONFIG`,
#' `EPISODIC_PATHOGEN_CONFIG`) is not read, so a script gives the same
#' result everywhere. Provinces are only known when
#' `EPISODIC_PC_PROVINCE_MAP` says which postcode lies in which.
#'
#' Improved Farrington needs three years of cases with the shipped
#' configuration, and so does the Moving Epidemic Method. With fewer, a
#' message says so, and outbreaks are found by the other detectors.
#'
#' @param cases A data frame of laboratory-confirmed cases, one row per
#'   result, or a function that returns one.
#' @param from,to The period to detect in. `to` is the last sample date
#'   by default, and `from` is a year (52 weekly runs) before it. All
#'   earlier cases serve as history.
#' @param weekly Whether to detect week by week (the default), or once, on
#'   `to`.
#' @param config Settings that differ from the shipped configuration: a
#'   nested list, such as `list(farrington = list(alpha = 0.01))`, or the
#'   path of a YAML file. `vignette("tuning-detection")` describes them.
#'   Settings for notifications and plugins are ignored.
#' @param pathogen_config Settings that differ per pathogen: a data frame
#'   or the path of a CSV file, with a `pathogen` column and any of the
#'   columns of
#'   `r doc_system_file("inst/config/episodic_default_pathogen_config.csv")`.
#' @param db_path Where to keep the database detection works in, as the
#'   path of a new SQLite file. By default it is a temporary file that is
#'   removed afterwards. A database that is kept can be opened in the
#'   dashboard with [episodic_run_app()]. A path that is already in use is
#'   refused.
#' @param quiet Whether to leave out the messages and the progress bar.
#'   Warnings are always given.
#' @return `episodic_detect()` returns a data frame with one row per
#'   outbreak or epidemic, in the order they were detected:
#'   \describe{
#'     \item{`cluster_id`}{Its number, which [episodic_detected_cases()]
#'       and a kept database use as well.}
#'     \item{`type`}{`"outbreak"` or `"epidemic"`.}
#'     \item{`pathogen`}{The formal name of the pathogen.}
#'     \item{`level`}{Where it was found: `"ward"`, `"institution"`,
#'       `"area"`, `"province"` or `"region"`. An event that shows at
#'       several levels is one row.}
#'     \item{`place`}{The place itself: the ward with its institution, the
#'       institution, the code of the area or province, or
#'       `"whole region"`. `NA` for an institution the cases do not name.}
#'     \item{`institution`, `ward`}{The same, in columns of their own; `NA`
#'       where they do not apply.}
#'     \item{`first_day`, `last_day`}{The sample dates of its first and
#'       last case.}
#'     \item{`n_cases`}{Its number of cases.}
#'     \item{`expected`}{The number of cases expected in the same days, from
#'       the detector that estimated the most; `NA` when none could.}
#'     \item{`detected_on`}{The date of the run that first showed it. `NA`
#'       when it was already there before `from`, and with
#'       `weekly = FALSE`.}
#'     \item{`detectors`}{The detectors that found it, separated by
#'       commas.}
#'     \item{`priority`}{Its priority score, from 0 to 100.}
#'     \item{`open`}{Whether it was still open on `to`.}
#'   }
#'   What was detected before `from` is left out, unless it has a case in
#'   the period.
#'
#'   `episodic_detected_cases()` returns one row per case of these outbreaks
#'   and epidemics: `cluster_id` and `type`, followed by the columns of
#'   `cases` as they were given. A case that belongs to an outbreak and to
#'   an epidemic is there twice, and a repeated positive of a patient within
#'   one episode is not.
#' @seealso [episodic_simulate_cases()] for cases with known outbreaks,
#'   [episodic_validate_detection()] to measure detection against them, and
#'   [episodic_run_cron()] for detection on a schedule, behind the
#'   dashboard.
#' @examples
#' cases <- episodic_simulate_cases(n_rows = 1000, n_outbreaks = 10, seed = 1)
#'
#' # The situation on the last day
#' \donttest{
#' now <- episodic_detect(cases, weekly = FALSE)
#' now[, c("type", "pathogen", "place", "first_day", "last_day", "n_cases")]
#'
#' # The cases of the largest, with the outbreak they were simulated in
#' largest <- now[which.max(now$n_cases), ]
#' episodic_detected_cases(largest)[, c("sample_date", "ward", "outbreak_id")]
#' }
#'
#' # Week by week over the last year, as a surveillance system would have
#' \dontrun{
#' outbreaks <- episodic_detect(cases)
#' }
#' @export
episodic_detect <- function(cases,
                            from = NULL,
                            to = NULL,
                            weekly = TRUE,
                            config = NULL,
                            pathogen_config = NULL,
                            db_path = NULL,
                            quiet = FALSE) {
  if (!isTRUE(weekly) && !isFALSE(weekly)) {
    stop("`weekly` must be TRUE or FALSE.", call. = FALSE)
  }
  if (isFALSE(weekly) && !is.null(from)) {
    stop("`from` cannot be used with `weekly = FALSE`, which detects once, on `to`.", call. = FALSE)
  }
  say <- function(...) if (!isTRUE(quiet)) message(...)

  supplied <- episodic_resolve_data(cases)
  if (is.null(supplied)) {
    stop("`cases` must be a data frame.", call. = FALSE)
  }
  prepared <- episodic_detect_prepare(supplied)
  episodic_check_cases(prepared$cases, stop_on_problem = TRUE)
  if (nrow(prepared$cases) == 0) {
    stop("`cases` has no rows.", call. = FALSE)
  }
  for (note in prepared$notes) say(note)
  cases <- prepared$cases
  sampled <- as.Date(cases$sample_date)
  dates <- episodic_detect_dates(sampled, from, to, weekly)

  own_db <- is.null(db_path)
  if (own_db) {
    folder <- tempfile(pattern = "episodic-detect-")
    dir.create(folder)
    on.exit(unlink(folder, recursive = TRUE), add = TRUE)
    db_path <- file.path(folder, "episodic.sqlite")
  } else if (episodic_db_exists(db_path)) {
    # Runs dated in the past do not belong in a database that is in use.
    stop(
      "`db_path` is already in use: '", db_path, "'. ",
      "episodic_detect() only writes to a new database.",
      call. = FALSE
    )
  }
  config_path <- episodic_detect_config_file(config, same_place = prepared$same_place)
  on.exit(if (!is.na(config_path)) unlink(config_path), add = TRUE)
  pathogen_config_path <- episodic_validation_pathogen_config_file(pathogen_config)
  on.exit(if (is.data.frame(pathogen_config)) unlink(pathogen_config_path), add = TRUE)
  settings <- episodic_config_resolve(config_path)

  for (note in episodic_detect_history_notes(sampled, dates, settings)) say(note)
  if (isTRUE(weekly)) {
    say(
      "Detecting week by week from ", format(dates$from), " to ", format(dates$to), ": ",
      length(dates$runs), " runs, after ", length(dates$warmup), " to start from."
    )
  }

  run_dates <- c(dates$warmup, dates$runs)
  progress <- if (!isTRUE(quiet) && interactive() && length(run_dates) > 1) {
    utils::txtProgressBar(max = length(run_dates), style = 3)
  }
  on.exit(if (!is.null(progress)) close(progress), add = TRUE)
  shown <- vector("list", length(run_dates))
  previous <- min(sampled) - 1
  warned <- character(0)
  for (i in seq_along(run_dates)) {
    run_date <- run_dates[i]
    new <- sampled > previous & sampled <= run_date
    withCallingHandlers(
      run_id <- suppressMessages(episodic_run_cron(
        cases = cases[new, , drop = FALSE],
        db_path = db_path,
        episodic_config_path = config_path,
        pathogen_config_path = pathogen_config_path,
        host = "episodic_detect",
        account = "episodic_detect",
        run_date = run_date,
        backfill = FALSE
      )),
      warning = function(w) {
        # A week without cases is an ordinary week here, and what holds for
        # every run is worth saying once.
        text <- conditionMessage(w)
        if ((!any(new) && grepl("has no rows", text, fixed = TRUE)) || text %in% warned) {
          invokeRestart("muffleWarning")
        }
        warned <<- c(warned, text)
      }
    )
    shown[[i]] <- episodic_detect_shown(db_path, run_id, run_date)
    previous <- run_date
    if (!is.null(progress)) utils::setTxtProgressBar(progress, i)
  }

  found <- episodic_detect_read(db_path)
  episodic_detect_warn_names(found$held, cases$pathogen[sampled <= dates$to])
  outbreaks <- episodic_detect_table(found, do.call(rbind, shown), dates, weekly)

  members <- found$members[found$members$cluster_id %in% outbreaks$cluster_id, , drop = FALSE]
  row <- match(members$source_key, cases$source_key)
  members <- members[order(members$cluster_id, row), , drop = FALSE]
  detected <- as.data.frame(supplied, stringsAsFactors = FALSE)[
    match(members$source_key, cases$source_key), ,
    drop = FALSE
  ]
  detected <- cbind(
    data.frame(
      cluster_id = members$cluster_id,
      type = outbreaks$type[match(members$cluster_id, outbreaks$cluster_id)],
      stringsAsFactors = FALSE
    ),
    detected
  )
  names(detected) <- make.unique(names(detected))
  rownames(detected) <- NULL
  attr(outbreaks, "episodic_detected") <- list(
    cases = detected,
    run_dates = dates$runs,
    version = as.character(utils::packageVersion("EpiSODIC")),
    config_hash = episodic_config_hash(settings)$hash
  )
  if (!own_db) {
    say("The database is kept at '", db_path, "'; episodic_run_app() opens it.")
  }
  outbreaks
}

#' @rdname episodic_detect
#' @param outbreaks The result of `episodic_detect()`, or some of its rows.
#' @export
episodic_detected_cases <- function(outbreaks) {
  detected <- attr(outbreaks, "episodic_detected", exact = TRUE)
  if (is.null(detected) || !"cluster_id" %in% names(outbreaks)) {
    stop(
      "`outbreaks` must be the result of episodic_detect(). Selecting rows ",
      "with `[` keeps what is needed here, while subset() and other ",
      "packages may not: use the original result, and select from the cases.",
      call. = FALSE
    )
  }
  cases <- detected$cases[detected$cases$cluster_id %in% outbreaks$cluster_id, , drop = FALSE]
  rownames(cases) <- NULL
  cases
}

#' The case data a run takes, made from what an analyst has
#'
#' @param cases The data frame as supplied.
#' @return A list: `cases`, with every column of the case data and no other,
#'   `notes`, what was assumed for the columns that were not there, and
#'   `same_place`, whether any case has a place the same-place rule looks at.
#' @keywords internal
#' @noRd
episodic_detect_prepare <- function(cases) {
  cases <- as.data.frame(cases, stringsAsFactors = FALSE)
  has <- function(column) column %in% names(cases)
  absent <- setdiff(c("sample_date", "pathogen"), names(cases))
  if (length(absent) > 0) {
    stop("`cases` has no column ", paste0("`", absent, "`", collapse = " and no column "), ".", call. = FALSE)
  }
  has_institution <- has("institution_key") || has("institution_display_name")
  has_ward <- has("ward")
  if (!has_institution && !has_ward && !has("pc")) {
    stop(
      "`cases` has no place to detect outbreaks at. Add at least one of ",
      "`institution_display_name`, `ward` and `pc` (postcode area).",
      call. = FALSE
    )
  }
  notes <- character(0)
  unused <- setdiff(names(cases), episodic_case_columns)
  if (length(unused) > 0) {
    notes <- c(notes, paste0("Not used for detection: ", paste0("`", unused, "`", collapse = ", "), "."))
  }

  n <- nrow(cases)
  # Identifiers and codes are text to every part of EpiSODIC. A number is
  # written out in full: as.character(100000) is "1e+05".
  text <- setdiff(episodic_case_columns, c("sample_date", "receipt_date", "age"))
  for (column in intersect(text, names(cases))) {
    value <- cases[[column]]
    cases[[column]] <- if (is.numeric(value)) {
      ifelse(is.na(value), NA_character_, format(value, scientific = FALSE, trim = TRUE, digits = 15))
    } else {
      as.character(value)
    }
  }
  fill <- function(column, value) {
    if (!has(column)) cases[[column]] <<- rep(value, length.out = n)
  }
  if (!has("source_key")) cases$source_key <- sprintf("row-%d", seq_len(n))
  if (!has("lab_number")) cases$lab_number <- cases$source_key
  if (!has("patient_key")) {
    cases$patient_key <- cases$source_key
    notes <- c(notes, "There is no `patient_key`: every row counts as a patient of its own.")
  }
  if (has_institution) {
    if (!has("institution_key")) cases$institution_key <- cases$institution_display_name
    if (!has("institution_display_name")) cases$institution_display_name <- cases$institution_key
    if (!has("institution_type")) {
      cases$institution_type <- rep("hospital", n)
      notes <- c(notes, "There is no `institution_type`: every institution counts as a hospital.")
    }
  } else {
    cases$institution_key <- rep(episodic_detect_no_institution, n)
    cases$institution_display_name <- rep(episodic_detect_no_institution, n)
    # Wards without an institution are those of one hospital.
    cases$institution_type <- rep(if (has_ward) "hospital" else "other", n)
    notes <- c(notes, if (has_ward) {
      "There is no institution: the wards are taken to be those of one hospital."
    } else {
      paste(
        "There is no institution or ward: the same-place rule has nothing to look at,",
        "and detection is by postcode area and for the region as a whole."
      )
    })
  }
  fill("receipt_date", as.Date(NA))
  fill("age", NA_integer_)
  for (column in c("care_line", "municipality", "ward", "specialism", "pc", "sex", "marker")) {
    fill(column, NA_character_)
  }
  list(
    cases = cases[, episodic_case_columns, drop = FALSE],
    notes = notes,
    same_place = has_institution || has_ward
  )
}

#' The institution of cases that were supplied without one
#' @noRd
episodic_detect_no_institution <- "(no institution)"

#' The dates detection runs on
#'
#' @param sampled The sample dates.
#' @param from,to,weekly As given to [episodic_detect()].
#' @return A list: `from`, `to`, `runs` and `warmup`.
#' @keywords internal
#' @noRd
episodic_detect_dates <- function(sampled, from, to, weekly) {
  one_date <- function(value, name) {
    date <- tryCatch(as.Date(value), error = function(e) NA)
    if (length(date) != 1 || is.na(date)) {
      stop("`", name, "` must be a single date.", call. = FALSE)
    }
    date
  }
  to <- if (is.null(to)) max(sampled) else one_date(to, "to")
  if (to < min(sampled)) {
    stop("There are no cases up to `to` (", format(to), "); the first is of ", format(min(sampled)), ".", call. = FALSE)
  }
  if (!isTRUE(weekly)) {
    return(list(from = to, to = to, runs = to, warmup = as.Date(character(0))))
  }
  from <- if (is.null(from)) max(to - 363, min(sampled)) else one_date(from, "from")
  if (from > to) {
    stop("`from` (", format(from), ") must not be after `to` (", format(to), ").", call. = FALSE)
  }
  last_sunday <- episodic_validation_last_run_date(to)
  sundays <- rev(seq(last_sunday, by = -7, length.out = max(1, as.integer(to - from) %/% 7 + 2)))
  runs <- unique(c(sundays[sundays >= from & sundays <= to], to))
  warmup <- episodic_validation_warmup_dates(
    if (length(runs) > 1) runs[1] else last_sunday + if (last_sunday < to) 7 else 0,
    13
  )
  list(from = from, to = to, runs = runs, warmup = warmup[warmup >= min(sampled) & warmup < runs[1]])
}

#' The configuration file detection runs under
#'
#' Notifications and plugins act on the world outside the analysis, so
#' neither is taken over from a file that was written for an instance.
#' @param config `NULL`, a nested list, or the path of a YAML file.
#' @param same_place Whether the cases have a place for the same-place rule.
#'   Without one it is switched off: all cases together are not one place.
#' @return The path of a temporary file, or `NA` for the shipped
#'   configuration.
#' @keywords internal
#' @noRd
episodic_detect_config_file <- function(config, same_place = TRUE) {
  if (is.character(config) && length(config) == 1 && !is.na(config)) {
    if (!file.exists(config)) {
      stop("`config` points at '", config, "', which does not exist.", call. = FALSE)
    }
    config <- yaml::read_yaml(config)
  }
  if (!is.null(config) && !is.list(config)) {
    stop("`config` must be a nested list or the path of a YAML file.", call. = FALSE)
  }
  config <- config[setdiff(names(config), c("notifications", "plugins"))]
  if (!isTRUE(same_place)) {
    config$same_place$enabled <- FALSE
  }
  if (length(config) == 0) {
    return(NA_character_)
  }
  path <- tempfile(pattern = "episodic-detect-config-", fileext = ".yaml")
  writeLines(yaml::as.yaml(config), path)
  path
}

#' What the length of the history rules out
#'
#' @param sampled The sample dates.
#' @param dates From `episodic_detect_dates()`.
#' @param config The resolved configuration.
#' @return A character vector of messages, empty when there is enough.
#' @keywords internal
#' @noRd
episodic_detect_history_notes <- function(sampled, dates, config) {
  weeks <- as.integer(dates$to - min(sampled) + 1) %/% 7
  short <- c(
    if (episodic_detector_enabled(config, "farrington") && weeks < (config$farrington$b + 1) * 52) {
      paste0("Improved Farrington (", (config$farrington$b + 1) * 52, " weeks)")
    },
    if (episodic_detector_enabled(config, "mem") && weeks < config$mem$min_climatology_years * 52) {
      paste0("the Moving Epidemic Method (", config$mem$min_climatology_years, " years)")
    }
  )
  if (length(short) == 0) {
    return(character(0))
  }
  paste0(
    "The cases span ", weeks, " weeks up to ", format(dates$to), ". That is too short for ",
    paste(short, collapse = " and "), ", so the other detectors do the work."
  )
}

#' What a run left on the board
#'
#' @param db_path,run_id,run_date The run.
#' @return A data frame of `run_date` and `cluster_id`. Stops when the run
#'   did not complete: a history with a week missing is not a result.
#' @keywords internal
#' @noRd
episodic_detect_shown <- function(db_path, run_id, run_date) {
  con <- episodic_db_connect(db_path)
  on.exit(DBI::dbDisconnect(con))
  run <- episodic_db_get_query(
    con, "SELECT status, error_text FROM episodic_detection_run WHERE run_id = ?",
    params = list(run_id)
  )
  if (!run$status[1] %in% c("success", "partial")) {
    stop("Detection on ", format(run_date), " did not complete: ", run$error_text[1], call. = FALSE)
  }
  shown <- episodic_db_get_query(
    con,
    "SELECT cluster_id FROM episodic_cluster
      WHERE origin = 'detected' AND suppressed_by IS NULL AND merged_into IS NULL"
  )$cluster_id
  data.frame(run_date = rep(run_date, length(shown)), cluster_id = shown)
}

#' Everything the result is made of, read once
#' @param db_path The database.
#' @return A list of data frames: `clusters`, `detectors`, `members` and
#'   `held` (pathogen names that were not recognised).
#' @keywords internal
#' @noRd
episodic_detect_read <- function(db_path) {
  con <- episodic_db_connect(db_path)
  on.exit(DBI::dbDisconnect(con))
  clusters <- episodic_db_get_query(
    con,
    "SELECT c.cluster_id, c.scale, c.expected, c.priority_score, s.level, s.pathogen, s.region_code, s.ward,
            i.display_name AS institution
       FROM episodic_cluster c
       JOIN episodic_stream s ON s.stream_id = c.stream_id
       LEFT JOIN episodic_institution i ON i.institution_id = s.institution_id
      WHERE c.origin = 'detected' AND c.suppressed_by IS NULL AND c.merged_into IS NULL"
  )
  open <- lapply(
    c("outbreak", "epidemic"),
    function(scale) episodic_db_clusters_not_closed(con, scale)$cluster_id
  )
  clusters$open <- clusters$cluster_id %in% unlist(open)
  # Size and days are those of the cases filed under it. The number a run
  # stores with an epidemic is of the places that carry its excess in the
  # latest week, while its cases accumulate.
  filed <- episodic_db_get_query(
    con,
    "SELECT cc.cluster_id AS cluster_id, COUNT(*) AS n_cases,
            MIN(c.sample_date) AS first_day, MAX(c.sample_date) AS last_day
       FROM episodic_cluster_case cc
       JOIN episodic_case c ON c.case_id = cc.case_id
      GROUP BY cc.cluster_id"
  )
  own <- match(clusters$cluster_id, filed$cluster_id)
  clusters[c("n_cases", "first_day", "last_day")] <- filed[own, c("n_cases", "first_day", "last_day")]
  list(
    clusters = clusters,
    detectors = episodic_db_get_query(
      con,
      "SELECT DISTINCT cluster_id, detector FROM episodic_detection WHERE cluster_id IS NOT NULL"
    ),
    members = episodic_db_get_query(
      con,
      "SELECT cc.cluster_id AS cluster_id, c.source_key AS source_key
         FROM episodic_cluster_case cc
         JOIN episodic_case c ON c.case_id = cc.case_id"
    ),
    held = episodic_db_get_query(
      con,
      "SELECT name_key, reported FROM episodic_pathogen_name WHERE status = 'held'"
    )
  )
}

#' Name the pathogen names that were not recognised
#' @param held From `episodic_detect_read()`.
#' @param pathogen The names of the cases that were detected on.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
episodic_detect_warn_names <- function(held, pathogen) {
  if (nrow(held) == 0) {
    return(invisible(NULL))
  }
  held <- held[order(held$reported), , drop = FALSE]
  n <- vapply(held$name_key, function(key) sum(episodic_pathogen_key(pathogen) == key), integer(1))
  warning(
    nrow(held), " pathogen name(s) were not recognised, and their ", sum(n),
    " case(s) are in no outbreak: ",
    paste0("\"", utils::head(held$reported, 10), "\" (", utils::head(n, 10), ")", collapse = ", "),
    if (nrow(held) > 10) paste0(" and ", nrow(held) - 10, " more"),
    ". Rename them to a name in episodic_pathogen_catalogue_table() or AMR::microorganisms.",
    call. = FALSE
  )
  invisible(NULL)
}

#' The outbreaks and epidemics of a period, one row each
#' @param found From `episodic_detect_read()`.
#' @param shown What was on the board after each run.
#' @param dates From `episodic_detect_dates()`.
#' @param weekly As given to [episodic_detect()].
#' @return The data frame [episodic_detect()] documents.
#' @keywords internal
#' @noRd
episodic_detect_table <- function(found, shown, dates, weekly) {
  clusters <- found$clusters
  days <- function(x) as.Date(as.character(x))
  first_shown <- shown$run_date[match(clusters$cluster_id, shown$cluster_id)]
  before <- !first_shown %in% dates$runs
  institution <- clusters$institution
  institution[institution %in% episodic_detect_no_institution] <- NA_character_
  at_ward <- clusters$level == "pathogen_ward"
  place <- ifelse(is.na(clusters$institution), clusters$region_code, institution)
  place[at_ward] <- ifelse(
    is.na(institution[at_ward]), clusters$ward[at_ward],
    paste0(institution[at_ward], ", ", clusters$ward[at_ward])
  )
  place[clusters$level == "pathogen_region"] <- "whole region"
  detectors <- split(found$detectors$detector, factor(found$detectors$cluster_id, clusters$cluster_id))

  out <- data.frame(
    cluster_id = as.integer(clusters$cluster_id),
    type = as.character(clusters$scale),
    pathogen = as.character(clusters$pathogen),
    level = sub("^pathogen_", "", clusters$level),
    place = as.character(place),
    institution = as.character(institution),
    ward = as.character(clusters$ward),
    first_day = days(clusters$first_day),
    last_day = days(clusters$last_day),
    n_cases = as.integer(clusters$n_cases),
    expected = as.numeric(clusters$expected),
    detected_on = days(first_shown),
    detectors = unname(vapply(detectors, function(d) paste(sort(d), collapse = ", "), character(1))),
    priority = as.numeric(clusters$priority_score),
    open = as.logical(clusters$open),
    stringsAsFactors = FALSE
  )
  if (isTRUE(weekly)) {
    out$detected_on[before] <- NA
    out <- out[!before | out$last_day >= dates$from, , drop = FALSE]
  } else {
    out$detected_on <- rep(as.Date(NA), nrow(out))
  }
  out <- out[order(out$detected_on, -out$priority, na.last = FALSE), , drop = FALSE]
  rownames(out) <- NULL
  out
}
