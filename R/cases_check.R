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

#' Check Your Case Data Before You Hand It to EpiSODIC
#'
#' Runs every check the [episodic_case_data] requirements imply over your
#' extract and reports *everything* it finds in one go - what is wrong,
#' how many rows are affected, which rows those are, what the offending
#' values look like, and what to do about each one. Nothing is written,
#' nothing is changed, and no database is needed: this is the call to make
#' while you are still building your extract step, and the first call to
#' make when a run did not produce what you expected.
#'
#' Use `episodic_check_cases()` plainly when you want to *look*, or
#' `episodic_check_cases(..., stop_on_problem = TRUE)` when you want a script
#' to stop. The latter is what [episodic_cron()] itself calls before a run.
#'
#' None of this applies to a cluster added with [episodic_add_manual_cluster()]:
#' it is never connected to your own case data, so it never goes through these
#' requirements (or any other check here) at all.
#'
#' @section What it reports:
#'
#' Two kinds of finding, deliberately kept apart:
#'
#' \describe{
#'   \item{Problems}{Things EpiSODIC cannot work around: a missing or
#'     unexpected column, an empty value in a column that must be filled,
#'     a value outside a fixed set, a date that does not read as a date, a
#'     duplicated `source_key`. A run refuses to start while any of these
#'     stand.}
#'   \item{Advice}{Things that are *allowed* but rarely intended, and that
#'     quietly cost you signal: no `ward` on any hospital row (so
#'     ward-level detection has nothing to group on), one pathogen spelled
#'     two ways (so its cases are split over two streams), a `marker` that
#'     is not recognised or means nothing for its species (so the case
#'     counts towards the species alone), a `patient_key` that is unique per row (so deduplication and episode
#'     grouping cannot do anything), postcodes that the geography panel
#'     cannot place, sample dates in the future. A run proceeds
#'     regardless; these are for you to judge.}
#' }
#'
#' The value prints as a report: the verdict first, then what was read,
#' then each problem and each piece of advice with its values, rows and
#' fix, then what to do next. It is also a plain data frame, one row
#' per finding, so you can work with it programmatically (see the
#' examples).
#'
#' @param cases Your case data: a data frame or `tibble` in the shape
#'   [episodic_case_data] describes, or a zero-argument function returning
#'   one. Anything else is itself reported as a problem rather
#'   than throwing - the point of this function is that it always answers.
#' @param stop_on_problem A [logical] to indicate whether an error must be
#'   thrown if any problem is found. Default is `FALSE`.
#' @return A data frame of findings with class `episodic_case_check` and
#'   one row per finding, with columns `severity` (`"problem"` or
#'   `"advice"`), `issue`, `column`, `n_rows`, `rows`, `values`,
#'   `message` and `fix`. Zero rows means the data set passed every check.
#'   A summary of what was read (rows, columns, date range, the
#'   pathogens with most cases, institutions by type, patients, and how
#'   much of each column that may be empty is filled) is attached as the
#'   `"summary"` attribute and shown when printing.
#' @seealso [episodic_case_data] for what each column means and which
#'   values it accepts.
#' @examples
#' cases <- episodic_generator(
#'   n_rows = 100, n_outbreaks = 2,
#'   start_date = as.Date("2025-01-01"), end_date = as.Date("2025-01-31")
#' )
#' cases$outbreak_id <- NULL # the answer, which no detector may see
#' episodic_check_cases(cases)
#'
#' # a typical extract mistake: dates written day-first, sex as words
#' broken <- cases
#' broken$sample_date <- format(as.Date(broken$sample_date), "%d-%m-%Y")
#' broken$sex <- ifelse(broken$sex == "M", "male", "female")
#' report <- episodic_check_cases(broken)
#' report
#'
#' # it is a data frame too
#' report$column[report$severity == "problem"]
#' @export
episodic_check_cases <- function(cases, stop_on_problem = FALSE) {
  resolved <- tryCatch(episodic_resolve_data(cases), error = function(e) e)
  report <- if (inherits(resolved, "condition")) {
    episodic_check_report(list(episodic_check_finding(
      severity = "problem",
      issue = "not_a_data_set",
      message = paste0(
        "Case data must be a data frame (or tibble), or a function ",
        "returning one, not ",
        paste(class(cases), collapse = "/"),
        "."
      ),
      fix = paste0(
        "Hand over the extract itself, e.g. ",
        "episodic_check_cases(my_cases)."
      )
    )))
  } else if (!is.data.frame(resolved)) {
    episodic_check_report(list(episodic_check_finding(
      severity = "problem",
      issue = "not_a_data_set",
      message = paste0(
        "Case data must be a data frame (or tibble), not ",
        paste(class(resolved), collapse = "/"),
        "."
      ),
      fix = paste0(
        "A function passed as `cases` must return the data set itself, ",
        "not something built from it."
      )
    )))
  } else {
    found <- c(
      episodic_check_structure(resolved),
      episodic_check_values(resolved),
      episodic_check_advice(resolved)
    )
    episodic_check_report(found, info = episodic_check_summary(resolved))
  }

  # The report is built once and then thrown on, rather than the checks
  # being run a second time behind `episodic_validate_cases()`: on a
  # large extract that second pass is the whole check suite again, and
  # the caller who asked to stop is the one paying for it.
  if (isTRUE(stop_on_problem)) {
    problems <- report[report$severity == "problem", , drop = FALSE]
    if (nrow(problems) > 0) {
      stop(episodic_check_failure_message(problems), call. = FALSE)
    }
  }
  report
}

#' Columns: present, allow-listed, and one row per result
#' @keywords internal
#' @noRd
episodic_check_structure <- function(cases) {
  found <- list()

  missing_cols <- setdiff(
    episodic_case_columns,
    c(names(cases), episodic_case_columns_optional)
  )
  if (length(missing_cols) > 0) {
    found[[length(found) + 1]] <- episodic_check_finding(
      severity = "problem",
      issue = "missing_column",
      column = paste(missing_cols, collapse = ", "),
      values = missing_cols,
      message = paste0(
        "Case data is missing the required ",
        if (length(missing_cols) == 1) "column " else "columns ",
        paste0("`", missing_cols, "`", collapse = ", "),
        "."
      ),
      fix = paste0(
        (guesses <- episodic_check_column_guesses(
          setdiff(names(cases), episodic_case_columns),
          only = missing_cols
        )),
        if (nzchar(guesses)) "Otherwise add " else "Add ",
        if (length(missing_cols) == 1) "the column. " else "the columns. ",
        "`episodic_case_columns` lists all ",
        length(episodic_case_columns),
        " in order. A column your laboratory does not record may be ",
        "all-NA, except ",
        episodic_check_and(paste0("`", episodic_case_columns_required, "`")),
        "; only ",
        episodic_check_and(paste0("`", episodic_case_columns_optional, "`")),
        " may be left out."
      )
    )
  }

  extra_cols <- setdiff(names(cases), episodic_case_columns)
  if (length(extra_cols) > 0) {
    guesses <- episodic_check_column_guesses(extra_cols)
    found[[length(found) + 1]] <- episodic_check_finding(
      severity = "problem",
      issue = "unexpected_column",
      column = paste(extra_cols, collapse = ", "),
      values = extra_cols,
      message = paste0(
        "Case data has ",
        if (length(extra_cols) == 1) "a column" else "columns",
        " outside the allow-list: ",
        paste0("`", extra_cols, "`", collapse = ", "),
        ". The case data interface is an explicit allow-list; a new ",
        "upstream column must not leak in silently."
      ),
      fix = paste0(
        if (nzchar(guesses)) paste0(guesses, "Otherwise drop") else "Drop",
        if (length(extra_cols) == 1) " it" else " them",
        " in your extract step, e.g. ",
        "cases <- cases[, intersect(episodic_case_columns, names(cases))]."
      )
    )
  }

  if ("source_key" %in% names(cases)) {
    key <- cases$source_key
    duplicate <- duplicated(key) | duplicated(key, fromLast = TRUE)
    if (any(duplicate)) {
      idx <- which(duplicate)
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "problem",
        issue = "duplicate_source_key",
        column = "source_key",
        n_rows = length(idx),
        rows = idx,
        values = key[idx],
        message = paste0(
          "Case data contains duplicate `source_key` values, in ",
          length(idx),
          " of ",
          nrow(cases),
          " rows."
        ),
        fix = paste0(
          "source_key must identify one laboratory result, not one ",
          "specimen - it needs its own value on every row. If your ",
          "extract joins a table that multiplies rows, de-duplicate ",
          "before handing the data over. If the repeats are legitimate - ",
          "one culture yielding results under two pathogen names, or two ",
          "isolates of the same pathogen from one culture with different ",
          "antibiograms - build source_key from whatever combination of ",
          "your own columns is unique per row: many laboratory systems ",
          "need all of lab_number, patient_key, a test/panel code and a ",
          "strain/isolate number, e.g. paste(lab_number, patient_key, ",
          "test_code, isolate_number)."
        )
      )
    }
  }

  found
}

#' Values: filled, inside their allowed set, and readable as what they claim
#' @keywords internal
#' @noRd
episodic_check_values <- function(cases) {
  found <- list()

  for (column in intersect(episodic_case_columns_required, names(cases))) {
    values <- episodic_check_chr(cases[[column]])
    idx <- which(is.na(values) | !nzchar(trimws(values)))
    if (length(idx) > 0) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "problem",
        issue = "empty_required_value",
        column = column,
        n_rows = length(idx),
        rows = idx,
        message = paste0(
          "`",
          column,
          "` is empty in ",
          length(idx),
          " of ",
          nrow(cases),
          " rows, and must always be filled."
        ),
        fix = episodic_check_required_fix(column)
      )
    }
  }

  allowed_sets <- list(
    care_line = list(
      values = episodic_care_lines,
      na_ok = TRUE,
      holder = "episodic_care_lines"
    ),
    institution_type = list(
      values = episodic_institution_types,
      na_ok = FALSE,
      holder = "episodic_institution_types"
    ),
    sex = list(
      values = episodic_sex_codes,
      na_ok = TRUE,
      holder = "episodic_sex_codes"
    )
  )
  for (column in intersect(names(allowed_sets), names(cases))) {
    spec <- allowed_sets[[column]]
    values <- episodic_check_chr(cases[[column]])
    bad <- !is.na(values) & !values %in% spec$values
    if (!isTRUE(spec$na_ok)) {
      bad <- bad | is.na(values)
    }
    idx <- which(bad)
    if (length(idx) > 0) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "problem",
        issue = "value_outside_allowed_set",
        column = column,
        n_rows = length(idx),
        rows = idx,
        values = values[idx],
        message = paste0(
          "`",
          column,
          "` has ",
          length(idx),
          " of ",
          nrow(cases),
          " rows with a value outside the allowed set (",
          paste0("\"", spec$values, "\"", collapse = ", "),
          if (isTRUE(spec$na_ok)) ", or NA" else "",
          ")."
        ),
        fix = paste0(
          episodic_check_case_hint(values[idx], spec$values),
          "Map your own coding onto the allowed values in your extract ",
          "step; they are in `",
          spec$holder,
          "`, so you need not copy the strings by hand."
        )
      )
    }
  }

  for (column in intersect(c("sample_date", "receipt_date"), names(cases))) {
    values <- cases[[column]]
    bad <- episodic_check_unreadable_dates(values)
    idx <- which(bad)
    if (length(idx) > 0) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "problem",
        issue = "unreadable_date",
        column = column,
        n_rows = length(idx),
        rows = idx,
        values = episodic_check_chr(values)[idx],
        message = paste0(
          "`",
          column,
          "` has ",
          length(idx),
          " of ",
          nrow(cases),
          " rows that are not a Date and do not read as YYYY-MM-DD."
        ),
        fix = episodic_check_date_fix(values, idx)
      )
    }
  }

  if ("age" %in% names(cases)) {
    age <- cases$age
    if (!all(is.na(age)) && !is.numeric(age)) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "problem",
        issue = "age_not_numeric",
        column = "age",
        message = paste0(
          "`age` is ",
          paste(class(age), collapse = "/"),
          ", not a number."
        ),
        fix = paste0(
          "Give age in whole years at sampling, as a number - not an age ",
          "group such as \"65+\" or \"20-24\". The dashboard bands ages ",
          "itself."
        )
      )
    }
  }

  found
}

#' Things that are allowed, but cost you signal if they were not intended
#' @keywords internal
#' @noRd
episodic_check_advice <- function(cases) {
  found <- list()
  n <- nrow(cases)
  has <- function(...) all(c(...) %in% names(cases))

  if (n == 0) {
    found[[length(found) + 1]] <- episodic_check_finding(
      severity = "advice",
      issue = "no_rows",
      n_rows = 0L,
      message = "Case data has no rows at all.",
      fix = paste0(
        "A run over an empty extract completes, writes nothing, and ",
        "leaves the dashboard empty. Check the date filter and the ",
        "positives-only filter in your own query first."
      )
    )
    return(found)
  }

  factor_cols <- names(cases)[vapply(cases, is.factor, logical(1))]
  if (length(factor_cols) > 0) {
    found[[length(found) + 1]] <- episodic_check_finding(
      severity = "advice",
      issue = "factor_column",
      column = paste(factor_cols, collapse = ", "),
      values = factor_cols,
      message = paste0(
        if (length(factor_cols) == 1) "A column is" else "Columns are",
        " held as a factor rather than text: ",
        paste(factor_cols, collapse = ", "),
        "."
      ),
      fix = paste0(
        "read.csv(stringsAsFactors = TRUE) and read.table() produce ",
        "factors. Convert with as.character() so a value never travels ",
        "as the number behind its level."
      )
    )
  }

  if (has("sample_date")) {
    dates <- episodic_check_as_date(cases$sample_date)
    ahead <- which(!is.na(dates) & dates > Sys.Date())
    if (length(ahead) > 0) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "advice",
        issue = "sample_date_in_future",
        column = "sample_date",
        n_rows = length(ahead),
        rows = ahead,
        values = as.character(dates[ahead]),
        message = paste0(
          "`sample_date` lies in the future for ",
          length(ahead),
          " of ",
          n,
          " rows, up to ",
          max(dates[ahead]),
          "."
        ),
        fix = paste0(
          "Every detector anchors on sample_date, so future dates land ",
          "in weeks that have not happened yet and distort the current ",
          "week's counts. Usually a year typo, or a receipt date used as ",
          "a fallback."
        )
      )
    }
    if (has("receipt_date")) {
      received <- episodic_check_as_date(cases$receipt_date)
      early <- which(!is.na(dates) & !is.na(received) & received < dates)
      if (length(early) > 0) {
        found[[length(found) + 1]] <- episodic_check_finding(
          severity = "advice",
          issue = "receipt_before_sample",
          column = "receipt_date",
          n_rows = length(early),
          rows = early,
          message = paste0(
            "`receipt_date` is earlier than `sample_date` in ",
            length(early),
            " of ",
            n,
            " rows."
          ),
          fix = paste0(
            "The laboratory cannot receive a sample before it is taken. ",
            "Harmless to EpiSODIC (receipt_date is stored for provenance ",
            "only), but it usually means the two columns are swapped."
          )
        )
      }
    }
  }

  if (has("patient_key")) {
    # Two shapes of the same mistake - a sample identifier where a patient
    # identifier belongs. Identical columns say it outright; all-distinct
    # values only suggest it, and only once there are enough rows for
    # "every patient appears once" to be implausible rather than ordinary
    # for a rare pathogen.
    same_as_source <- has("source_key") &&
      identical(
        episodic_check_chr(cases$patient_key),
        episodic_check_chr(cases$source_key)
      )
    unique_per_row <- length(unique(cases$patient_key)) == n && n >= 20
    if (same_as_source || unique_per_row) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "advice",
        issue = "patient_key_unique_per_row",
        column = "patient_key",
        n_rows = n,
        message = if (same_as_source) {
          "`patient_key` holds exactly the same values as `source_key`."
        } else {
          paste0(
            "`patient_key` is different on every one of the ",
            n,
            " rows."
          )
        },
        fix = paste0(
          "Deduplication and episode grouping key on patient_key: with a ",
          "value that never repeats, every positive becomes its own case ",
          "and repeat positives inflate the counts. Use a pseudonymised ",
          "patient identifier that is stable across results, not the ",
          "sample identifier."
        )
      )
    }
    looks_raw <- grepl("^[0-9]{8,10}$", episodic_check_chr(cases$patient_key))
    if (any(looks_raw, na.rm = TRUE)) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "advice",
        issue = "patient_key_looks_identifying",
        column = "patient_key",
        n_rows = sum(looks_raw, na.rm = TRUE),
        message = paste0(
          "`patient_key` is a bare 8-10 digit number in ",
          sum(looks_raw, na.rm = TRUE),
          " of ",
          n,
          " rows."
        ),
        fix = paste0(
          "That is the shape of a national identification number or a ",
          "hospital number. Pseudonymise ",
          "before the data reaches EpiSODIC - it only needs a value that ",
          "is the same for the same patient, never the number itself."
        )
      )
    }
  }

  if (has("pathogen")) {
    found <- c(found, episodic_check_pathogen_advice(cases))
  }
  if (has("pathogen", "marker")) {
    found <- c(found, episodic_check_marker_advice(cases))
  }
  if (has("institution_key", "institution_display_name", "institution_type")) {
    found <- c(found, episodic_check_institution_advice(cases))
  }
  if (has("pc")) {
    pc <- episodic_check_chr(cases$pc)
    found <- c(found, episodic_check_pc_geo_advice(pc))
    if (all(is.na(pc) | !nzchar(pc))) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "advice",
        issue = "pc_never_filled",
        column = "pc",
        n_rows = n,
        message = "`pc` is empty on every row.",
        fix = paste0(
          "Allowed, but area-level (L3) detection, the geography panel ",
          "and the concentration measure that feeds the priority score ",
          "all read the patient's postcode. Without it they stay blank."
        )
      )
    }
  }
  if (has("age")) {
    age <- suppressWarnings(as.numeric(cases$age))
    odd <- which(!is.na(age) & (age < 0 | age > 120))
    if (length(odd) > 0) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "advice",
        issue = "age_out_of_range",
        column = "age",
        n_rows = length(odd),
        rows = odd,
        values = age[odd],
        message = paste0(
          "`age` is below 0 or above 120 in ",
          length(odd),
          " of ",
          n,
          " rows."
        ),
        fix = paste0(
          "Age is in whole years at sampling. Ages in months or days, ",
          "and a placeholder such as 999, both land here."
        )
      )
    }
  }

  found
}

#' Postcodes the configured geographic reference data cannot place
#'
#' Only an operator's own `EPISODIC_GEO_DATA` says what a valid `pc` looks
#' like: five digits, four digits, letters and digits, or a region name
#' are all postcode areas somewhere. So the check is membership in that
#' file's `pc` column, and with no file configured there is nothing to
#' check against - area-level (L3) detection and the bar-chart fallback
#' take any value as it comes.
#'
#' @param pc The `pc` column, as character.
#' @param geo_data An `sf` object with a `pc` column, or `NULL` to resolve
#'   the configured one via `episodic_geo_source_resolve()`.
#' @return A list of findings, empty when nothing is configured or every
#'   filled `pc` is placed.
#' @keywords internal
#' @noRd
episodic_check_pc_geo_advice <- function(pc, geo_data = NULL) {
  filled <- which(!is.na(pc) & nzchar(pc))
  if (length(filled) == 0) {
    return(list())
  }
  if (is.null(geo_data)) {
    geo_data <- episodic_geo_source_resolve()
  }
  if (is.null(geo_data)) {
    return(list())
  }
  odd <- filled[!pc[filled] %in% as.character(geo_data$pc)]
  if (length(odd) == 0) {
    return(list())
  }
  list(episodic_check_finding(
    severity = "advice",
    issue = "pc_not_in_geo_data",
    column = "pc",
    n_rows = length(odd),
    rows = odd,
    values = pc[odd],
    message = paste0(
      "`pc` has no area in EPISODIC_GEO_DATA in ",
      length(odd),
      " of ",
      length(pc),
      " rows."
    ),
    fix = paste0(
      "The map joins cases on the `pc` column of the file EPISODIC_GEO_DATA ",
      "points at, exactly as written there (as text, so a leading zero ",
      "survives). Values it cannot place are left off the map. Supply ",
      "`pc` in the same form as that file, or extend the file."
    )
  ))
}

#' Pathogen names no run will count on its own, and ones with no settings
#'
#' A name resolves on a literal match only (see `episodic_pathogen_names`),
#' so this says, before any run, which names a run would hold until an
#' admin decides on them, with what the matcher would suggest. Without a
#' database it cannot know a decision already taken, and says so.
#' @keywords internal
#' @noRd
episodic_check_pathogen_advice <- function(cases) {
  found <- list()
  pathogens <- unique(episodic_check_chr(cases$pathogen))
  pathogens <- pathogens[!is.na(pathogens) & nzchar(pathogens)]
  if (length(pathogens) == 0) {
    return(found)
  }

  resolved <- episodic_pathogen_resolve(pathogens)
  held <- resolved[resolved$status != "resolved", , drop = FALSE]
  if (nrow(held) > 0) {
    suggestion <- episodic_pathogen_canonical(held$suggestion_id)$pathogen
    found[[length(found) + 1]] <- episodic_check_finding(
      severity = "advice",
      issue = "pathogen_unresolved",
      column = "pathogen",
      n_rows = nrow(held),
      values = paste0(
        "\"", held$reported, "\"",
        ifelse(is.na(suggestion), "", paste0(" (perhaps ", suggestion, ")"))
      ),
      message = paste0(
        nrow(held),
        " of ",
        nrow(resolved),
        if (nrow(held) == 1) {
          " pathogen names does not resolve to a known pathogen on its own."
        } else {
          " pathogen names do not resolve to a known pathogen on its own."
        }
      ),
      fix = paste0(
        "A run holds the cases of such a name, counted by no detector, ",
        "until an admin decides what it is (Instance, Pathogen names, or ",
        "episodic_pathogen_decide()); a decision already taken on this ",
        "database is not visible here. A name resolves on its own when it ",
        "is a name in AMR::microorganisms or in ",
        "episodic_pathogen_catalogue_table(), letter case and spacing aside."
      )
    )
  }

  configured <- episodic_check_configured_pathogens()
  if (!is.null(configured)) {
    known <- resolved[resolved$status == "resolved", , drop = FALSE]
    configured_names <- episodic_pathogen_resolve(configured)
    has_settings <- vapply(known$pathogen_id, function(id) {
      any(c(id, episodic_combined_parents(id)) %in% configured_names$pathogen_id)
    }, logical(1))
    unknown <- known$reported[!has_settings]
    if (length(unknown) > 0) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "advice",
        issue = "pathogen_not_configured",
        column = "pathogen",
        n_rows = length(unknown),
        values = unknown,
        message = paste0(
          length(unknown),
          " of ",
          length(pathogens),
          if (length(unknown) == 1) {
            " pathogen names is not in the shipped pathogen configuration."
          } else {
            " pathogen names are not in the shipped pathogen configuration."
          }
        ),
        fix = paste0(
          "Not an error: these fall back to the schema defaults - a ",
          "30-day episode, 14 case-free days before a cluster closes, no ",
          "reproduction number and no MEM. Add them to your own pathogen ",
          "configuration (EPISODIC_PATHOGEN_CONFIG) to get ",
          "pathogen-specific behaviour."
        )
      )
    }
  }

  found
}

#' Markers that put no case in a group
#'
#' One finding for the spellings the marker table does not know, and one
#' for those it knows but that mean nothing for the species in their row.
#' Judged for the rows whose pathogen name resolves without a database;
#' one that does not is a finding of its own
#' (`episodic_check_pathogen_advice()`).
#' @keywords internal
#' @noRd
episodic_check_marker_advice <- function(cases) {
  marker <- episodic_check_chr(cases$marker)
  given <- which(episodic_marker_given(marker))
  if (length(given) == 0) {
    return(list())
  }
  pathogens <- episodic_check_chr(cases$pathogen)[given]
  names <- episodic_pathogen_resolve(unique(pathogens[!is.na(pathogens)]))
  names <- names[names$status == "resolved", , drop = FALSE]
  at <- match(pathogens, names$reported)
  parts <- episodic_marker_split(marker[given])
  each <- data.frame(
    row = rep(given, lengths(parts)),
    at = rep(at, lengths(parts)),
    marker = as.character(unlist(parts)),
    stringsAsFactors = FALSE
  )
  each$code <- episodic_marker_code(each$marker)
  finding <- function(rows, issue, message, fix) {
    if (nrow(rows) == 0) {
      return(list())
    }
    list(episodic_check_finding(
      severity = "advice",
      issue = issue,
      column = "marker",
      n_rows = length(unique(rows$row)),
      rows = unique(rows$row),
      values = unique(rows$value),
      message = paste0(
        message, " in ", length(unique(rows$row)), " of ",
        length(given), if (length(given) == 1) " row with a marker." else " rows with a marker."
      ),
      fix = fix
    ))
  }
  unknown <- each[is.na(each$code), , drop = FALSE]
  unknown$value <- unknown$marker
  read <- each[!is.na(each$code) & !is.na(each$at), , drop = FALSE]
  pairs <- unique(read[, c("at", "code")])
  pairs$group <- vapply(seq_len(nrow(pairs)), function(i) {
    episodic_marker_group(pairs$code[i], names$pathogen_id[pairs$at[i]])
  }, character(1))
  group <- pairs$group[match(paste(read$at, read$code), paste(pairs$at, pairs$code))]
  read <- read[is.na(group), , drop = FALSE]
  read$value <- sprintf("%s (%s)", read$marker, names$pathogen[read$at])
  c(
    finding(
      unknown,
      issue = "marker_unrecognised",
      message = "`marker` holds a value that is not recognised",
      fix = paste0(
        "These cases count towards their species only. ",
        "episodic_pathogen_marker_table() lists the markers that are read, ",
        "and episodic_pathogen_marker_table(spellings = TRUE) every ",
        "spelling of them. Separate markers with a semicolon, and leave ",
        "the column empty where nothing was found."
      )
    ),
    finding(
      read,
      issue = "marker_without_meaning",
      message = "`marker` holds a marker with no meaning for the species",
      fix = paste0(
        "These cases count towards their species only: no group in ",
        "episodic_pathogen_catalogue_table() is defined by this marker in ",
        "this species. Check that the marker stands on the row of the ",
        "isolate it was found in."
      )
    )
  )
}

#' An institution keyed two ways, or a hospital with no wards
#' @keywords internal
#' @noRd
episodic_check_institution_advice <- function(cases) {
  found <- list()
  keys <- episodic_check_chr(cases$institution_key)
  usable <- !is.na(keys) & nzchar(keys)
  if (!any(usable)) {
    return(found)
  }

  for (column in c("institution_display_name", "institution_type")) {
    values <- episodic_check_chr(cases[[column]])
    per_key <- tapply(values[usable], keys[usable], function(x) {
      length(unique(x[!is.na(x)]))
    })
    inconsistent <- names(per_key)[!is.na(per_key) & per_key > 1]
    if (length(inconsistent) > 0) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "advice",
        issue = "institution_inconsistent",
        column = column,
        n_rows = length(inconsistent),
        values = inconsistent,
        message = paste0(
          length(inconsistent),
          if (length(inconsistent) == 1) {
            " institution_key value carries"
          } else {
            " institution_key values carry"
          },
          " more than one `",
          column,
          "`."
        ),
        fix = paste0(
          "Institutions are keyed on institution_key, and the last row ",
          "read wins for the rest. Two names (or two types) behind one ",
          "key make an institution's own history read inconsistently ",
          "from one run to the next."
        )
      )
    }
  }

  if ("ward" %in% names(cases)) {
    types <- episodic_check_chr(cases$institution_type)
    wards <- episodic_check_chr(cases$ward)
    clinical <- types %in% c("hospital", "ltc_institution")
    clinical_wards <- wards[clinical]
    if (
      any(clinical) &&
        all(is.na(clinical_wards) | !nzchar(clinical_wards))
    ) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "advice",
        issue = "ward_never_filled",
        column = "ward",
        n_rows = sum(clinical),
        message = paste0(
          "`ward` is empty on all ",
          sum(clinical),
          " hospital and long-term care rows."
        ),
        fix = paste0(
          "Ward-level (L1) detection - the level that finds two cases on ",
          "one ward within days of each other - has nothing to group on ",
          "without it, so only institution level and above will run."
        )
      )
    }
    stray <- which(!clinical & !is.na(wards) & nzchar(wards))
    if (length(stray) > 0) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "advice",
        issue = "ward_outside_institution",
        column = "ward",
        n_rows = length(stray),
        rows = stray,
        values = wards[stray],
        message = paste0(
          "`ward` is filled on ",
          length(stray),
          if (length(stray) == 1) " row whose" else " rows whose",
          " institution_type is neither hospital nor ",
          "ltc_institution."
        ),
        fix = paste0(
          "Harmless - it is simply never read for those rows - but if ",
          "these are wards of a hospital, their institution_type is ",
          "wrong and they are not being watched at ward level."
        )
      )
    }
  }

  if ("municipality" %in% names(cases)) {
    types <- episodic_check_chr(cases$institution_type)
    municipality <- episodic_check_chr(cases$municipality)
    idx <- which(
      types == "gp_municipality" &
        (is.na(municipality) | !nzchar(municipality))
    )
    if (length(idx) > 0) {
      found[[length(found) + 1]] <- episodic_check_finding(
        severity = "advice",
        issue = "municipality_missing",
        column = "municipality",
        n_rows = length(idx),
        rows = idx,
        message = paste0(
          "`municipality` is empty on ",
          length(idx),
          if (length(idx) == 1) " row" else " rows",
          " of type gp_municipality."
        ),
        fix = paste0(
          "A general practice is stored as the municipality it is in, ",
          "not as itself - deliberately, since a single-handed practice ",
          "is no transmission unit. With an empty municipality those ",
          "rows all collapse onto one nameless institution."
        )
      )
    }
  }

  found
}

#' Assemble one finding
#'
#' Every check produces the same shape, so the report is a plain data
#' frame an operator can filter, and the printed version is one code path.
#' @keywords internal
#' @noRd
episodic_check_finding <- function(severity,
                                   issue,
                                   column = NA_character_,
                                   n_rows = NA_integer_,
                                   rows = integer(0),
                                   values = character(0),
                                   message,
                                   fix = NA_character_) {
  # The values themselves, beside their text, so the printed report can
  # style each one; the data frame keeps the text.
  distinct <- unique(episodic_check_chr(values))
  finding <- data.frame(
    severity = severity,
    issue = issue,
    column = column,
    n_rows = as.integer(n_rows),
    rows = episodic_check_rows_text(rows),
    values = episodic_check_values_text(values),
    message = message,
    fix = fix,
    stringsAsFactors = FALSE
  )
  attr(finding, "values_shown") <- list(
    values = utils::head(distinct, 5),
    n_more = max(0L, length(distinct) - 5L)
  )
  finding
}

#' @param title Heading shown by `print.episodic_case_check()`, and the
#'   "what" named in the thrown message if the report is ever turned into
#'   one. Defaults to the case data wording, since that is this
#'   function's original and most common caller;
#'   `episodic_check_denominators()` and
#'   `episodic_check_institution_activity()` pass their own.
#' @keywords internal
#' @noRd
episodic_check_report <- function(found,
                                  info = list(),
                                  title = "EpiSODIC case data check",
                                  what = "Case data",
                                  feed = "cases") {
  problems <- if (length(found) == 0) {
    data.frame(
      severity = character(0),
      issue = character(0),
      column = character(0),
      n_rows = integer(0),
      rows = character(0),
      values = character(0),
      message = character(0),
      fix = character(0),
      stringsAsFactors = FALSE
    )
  } else {
    do.call(rbind, found)
  }
  rownames(problems) <- NULL
  attr(problems, "values_shown") <- lapply(found, attr, "values_shown")
  attr(problems, "summary") <- info
  attr(problems, "title") <- title
  attr(problems, "what") <- what
  attr(problems, "feed") <- feed
  class(problems) <- c("episodic_case_check", "data.frame")
  problems
}

#' What was read, shown above the findings
#'
#' An operator's first question when a run comes back empty is rarely
#' "which column is wrong" but "did it read what I think it read". The
#' header answers that before any finding does.
#' @keywords internal
#' @noRd
episodic_check_summary <- function(cases) {
  info <- list(n_rows = nrow(cases), n_cols = ncol(cases))
  if ("sample_date" %in% names(cases)) {
    dates <- episodic_check_as_date(cases$sample_date)
    if (any(!is.na(dates))) {
      info$date_min <- min(dates, na.rm = TRUE)
      info$date_max <- max(dates, na.rm = TRUE)
    }
    info$n_dates_unread <- sum(is.na(dates) & !is.na(cases$sample_date))
  }
  distinct <- function(column) {
    if (!column %in% names(cases)) {
      return(NULL)
    }
    values <- episodic_check_chr(cases[[column]])
    length(unique(values[!is.na(values) & nzchar(values)]))
  }
  info$n_pathogens <- distinct("pathogen")
  info$n_institutions <- distinct("institution_key")
  info$n_patients <- distinct("patient_key")
  if ("pathogen" %in% names(cases) && nrow(cases) > 0) {
    names_given <- episodic_check_chr(cases$pathogen)
    names_given <- names_given[!is.na(names_given) & nzchar(names_given)]
    if (length(names_given) > 0) {
      counts <- sort(table(names_given), decreasing = TRUE)
      info$pathogens <- stats::setNames(as.integer(counts), names(counts))
    }
  }
  if (all(c("institution_key", "institution_type") %in% names(cases)) && nrow(cases) > 0) {
    keys <- episodic_check_chr(cases$institution_key)
    first <- !duplicated(keys) & !is.na(keys) & nzchar(keys)
    types <- table(episodic_check_chr(cases$institution_type)[first], useNA = "no")
    info$institution_types <- stats::setNames(as.integer(types), names(types))
  }
  # How much of each column a laboratory may leave empty is filled: the
  # first thing to know about what detection at each level has to go on.
  optional <- setdiff(episodic_case_columns, episodic_case_columns_required)
  present <- intersect(optional, names(cases))
  if (length(present) > 0 && nrow(cases) > 0) {
    info$filled <- vapply(
      present,
      function(column) {
        values <- episodic_check_chr(cases[[column]])
        mean(!is.na(values) & nzchar(trimws(values)))
      },
      numeric(1)
    )
  }
  info
}

#' @keywords internal
#' @noRd
episodic_check_chr <- function(values) {
  as.character(values)
}

#' Parse only what the requirements call a date, so nothing reads as year 1
#' @keywords internal
#' @noRd
episodic_check_as_date <- function(values) {
  if (inherits(values, "Date")) {
    return(values)
  }
  text <- episodic_check_chr(values)
  parsed <- suppressWarnings(as.Date(text, format = "%Y-%m-%d"))
  parsed[!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", text)] <- NA
  parsed
}

#' @keywords internal
#' @noRd
episodic_check_unreadable_dates <- function(values) {
  if (inherits(values, "Date")) {
    return(rep(FALSE, length(values)))
  }
  text <- episodic_check_chr(values)
  # Shape first, then reality: as.Date(format = "%Y-%m-%d") matches a
  # prefix and ignores the rest, so "01-01-2025" would otherwise come
  # back as the first of January in the year 1 rather than as a problem.
  bad <- !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", text) |
    is.na(suppressWarnings(as.Date(text, format = "%Y-%m-%d")))
  # An empty value is the "must be filled" check's business, not this
  # one, so it is never reported twice.
  bad & !is.na(values)
}

#' Name the format the offending dates are actually in
#'
#' The single most common extract mistake, and the one an operator can act
#' on fastest if told which conversion to apply.
#' @keywords internal
#' @noRd
episodic_check_date_fix <- function(values, idx) {
  text <- episodic_check_chr(values)[idx]
  text <- text[!is.na(text)]
  hint <- if (inherits(values, "POSIXt")) {
    paste0(
      "These are date-times rather than dates: convert with as.Date(x), ",
      "minding the timezone."
    )
  } else if (any(grepl("^[0-9]{1,2}[-/][0-9]{1,2}[-/][0-9]{4}$", text))) {
    paste0(
      "These look day-first (e.g. 31-12-2025): convert with ",
      "as.Date(x, format = \"%d-%m-%Y\")."
    )
  } else if (any(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}[T ]", text))) {
    paste0(
      "These carry a time component: as.Date(substr(x, 1, 10)) keeps the ",
      "date."
    )
  } else if (any(grepl("^[0-9]{5}$", text))) {
    paste0(
      "These look like Excel date serial numbers: ",
      "as.Date(as.numeric(x), origin = \"1899-12-30\")."
    )
  } else if (any(grepl("^[0-9]{8}$", text))) {
    paste0(
      "These look like YYYYMMDD: as.Date(x, format = \"%Y%m%d\")."
    )
  } else {
    NULL
  }
  paste0(
    if (!is.null(hint)) paste0(hint, " ") else "",
    "EpiSODIC accepts a Date column, or text in ISO 8601 YYYY-MM-DD ",
    "form, and nothing else - a date silently read the wrong way round ",
    "is worse than one that refuses to read."
  )
}

#' @keywords internal
#' @noRd
episodic_check_case_hint <- function(bad, allowed) {
  normalised <- trimws(tolower(unique(episodic_check_chr(bad))))
  normalised <- normalised[!is.na(normalised)]
  if (any(normalised %in% tolower(allowed))) {
    paste0(
      "Some of these match an allowed value apart from capitalisation ",
      "or surrounding spaces, and the comparison is exact. "
    )
  } else {
    ""
  }
}

#' @keywords internal
#' @noRd
episodic_check_required_fix <- function(column) {
  hints <- c(
    source_key = paste0(
      "source_key identifies the result in your own source system, so a ",
      "re-run of the same extract cannot create the case twice. Any ",
      "stable string will do, as long as it is unique per row - see ",
      "?episodic_case_data if a bare specimen number is not."
    ),
    lab_number = paste0(
      "lab_number is your laboratory's own specimen or culture number. ",
      "Unlike source_key it need not be unique - two rows may share one ",
      "when a single culture produced more than one reported result."
    ),
    patient_key = paste0(
      "patient_key is what deduplication and episode grouping key on. ",
      "Supply a pseudonymised identifier that is the same for the same ",
      "patient across results."
    ),
    sample_date = paste0(
      "sample_date is the anchor every detector, trend and report is ",
      "built against. If your system falls back to a receipt date when ",
      "it is unfilled, apply that fallback in your own extract step."
    ),
    pathogen = paste0(
      "pathogen is the name your laboratory reports. Fill it on every ",
      "row; a name EpiSODIC does not know is held until an admin decides ",
      "what it is."
    ),
    institution_key = paste0(
      "institution_key identifies the reporting institution; it is ",
      "hashed on the way in, so it never reaches the database as-is."
    ),
    institution_display_name = paste0(
      "institution_display_name is the name shown in the dashboard. Fall ",
      "back to the key itself rather than leaving it empty."
    ),
    institution_type = paste0(
      "institution_type decides how the institution is handled; use ",
      "\"other\" when none of the specific types fit."
    )
  )
  hint <- if (column %in% names(hints)) hints[[column]] else ""
  paste0(
    hint,
    if (nzchar(hint)) " " else "",
    "Rows are never dropped silently, so a run refuses to start rather ",
    "than load a case it cannot place."
  )
}

#' Columns your source system may well call something else
#'
#' Deliberately covers the Dutch names too: the extract step is usually
#' written against a Dutch laboratory system, and `afnamedatum` reaching
#' EpiSODIC as an unexpected column is a likelier mistake than a typo.
#' @keywords internal
#' @noRd
episodic_check_column_synonyms <- c(
  id = "source_key",
  sampleid = "source_key",
  specimenid = "source_key",
  isolateid = "source_key",
  labid = "lab_number",
  labnr = "lab_number",
  labnummer = "lab_number",
  labnumber = "lab_number",
  monsternummer = "lab_number",
  kweeknummer = "lab_number",
  culturenumber = "lab_number",
  accessionnumber = "lab_number",
  patientid = "patient_key",
  patient = "patient_key",
  patientnumber = "patient_key",
  patientnr = "patient_key",
  pseudoid = "patient_key",
  date = "sample_date",
  sampledate = "sample_date",
  samplingdate = "sample_date",
  specimendate = "sample_date",
  collectiondate = "sample_date",
  afnamedatum = "sample_date",
  datum = "sample_date",
  receiptdate = "receipt_date",
  ontvangstdatum = "receipt_date",
  organism = "pathogen",
  microorganism = "pathogen",
  mo = "pathogen",
  agent = "pathogen",
  micoorganism = "pathogen",
  verwekker = "pathogen",
  resistance = "marker",
  resistancemarker = "marker",
  resistancegene = "marker",
  resistancemechanism = "marker",
  resistentie = "marker",
  resistentiemechanisme = "marker",
  brmo = "marker",
  mdro = "marker",
  gene = "marker",
  echelon = "care_line",
  lijn = "care_line",
  hospital = "institution_key",
  institution = "institution_key",
  institutionid = "institution_key",
  organisation = "institution_key",
  instelling = "institution_key",
  institutionname = "institution_display_name",
  hospitalname = "institution_display_name",
  gemeente = "municipality",
  city = "municipality",
  place = "municipality",
  department = "ward",
  afdeling = "ward",
  unit = "ward",
  specialty = "specialism",
  speciality = "specialism",
  specialisme = "specialism",
  postcode = "pc",
  postcodearea = "pc",
  pcarea = "pc",
  pc6 = "pc",
  postalcode = "pc",
  zip = "pc",
  zipcode = "pc",
  pc4 = "pc",
  gender = "sex",
  geslacht = "sex",
  ageyears = "age",
  leeftijd = "age"
)

#' @keywords internal
#' @noRd
episodic_check_column_guesses <- function(extra_cols, only = NULL) {
  guesses <- character(0)
  for (column in extra_cols) {
    key <- gsub("[^a-z0-9]", "", tolower(column))
    target <- if (key %in% names(episodic_check_column_synonyms)) {
      episodic_check_column_synonyms[[key]]
    } else {
      distances <- utils::adist(key, episodic_case_columns)[1, ]
      if (min(distances) <= 3) {
        episodic_case_columns[which.min(distances)]
      } else {
        NA_character_
      }
    }
    if (!is.na(target) && (is.null(only) || target %in% only)) {
      guesses <- c(
        guesses,
        paste0("`", column, "` looks like `", target, "`")
      )
    }
  }
  if (length(guesses) == 0) {
    return("")
  }
  paste0(
    paste(guesses, collapse = "; "),
    if (length(guesses) == 1) ": rename it if so. " else ": rename them if so. "
  )
}

#' Words joined as a sentence lists them: `a`, `a and b`, `a, b and c`
#' @keywords internal
#' @noRd
episodic_check_and <- function(words) {
  if (length(words) <= 1) {
    return(paste(words, collapse = ""))
  }
  paste(paste(utils::head(words, -1), collapse = ", "), "and", utils::tail(words, 1))
}

#' The pathogens the shipped configuration knows about, or NULL
#'
#' Read defensively: a missing or unreadable configuration file must cost
#' one piece of advice, never the whole report.
#' @keywords internal
#' @noRd
episodic_check_configured_pathogens <- function() {
  path <- system.file("config", "episodic_default_pathogen_config.csv", package = "EpiSODIC")
  if (identical(path, "")) {
    path <- file.path("inst", "config", "episodic_default_pathogen_config.csv")
  }
  if (!file.exists(path)) {
    return(NULL)
  }
  config <- tryCatch(
    utils::read.csv(path, stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  if (is.null(config) || !"pathogen" %in% names(config)) {
    return(NULL)
  }
  config$pathogen
}

#' @keywords internal
#' @noRd
episodic_check_rows_text <- function(rows, max_shown = 5) {
  if (length(rows) == 0) {
    return("")
  }
  shown <- utils::head(rows, max_shown)
  paste0(
    paste(shown, collapse = ", "),
    if (length(rows) > max_shown) {
      paste0(" (and ", length(rows) - max_shown, " more)")
    } else {
      ""
    }
  )
}

#' @keywords internal
#' @noRd
episodic_check_values_text <- function(values, max_shown = 5) {
  if (length(values) == 0) {
    return("")
  }
  distinct <- unique(episodic_check_chr(values))
  shown <- utils::head(distinct, max_shown)
  shown[is.na(shown)] <- "NA"
  paste0(
    paste(shown, collapse = ", "),
    if (length(distinct) > max_shown) {
      paste0(" (and ", length(distinct) - max_shown, " more)")
    } else {
      ""
    }
  )
}

#' Everything that must be fixed, as one error message
#'
#' Written to be read in a console, in a cron log, and in the dashboard's
#' activity screen - all three are places an operator meets a failed run.
#' @keywords internal
#' @noRd
episodic_check_failure_message <- function(problems, what = "Case data") {
  bullets <- vapply(
    seq_len(nrow(problems)),
    function(i) {
      paste0(
        "  ",
        i,
        ". ",
        problems$message[i],
        if (nzchar(problems$values[i])) {
          paste0(" Values: ", problems$values[i], ".")
        } else {
          ""
        },
        if (nzchar(problems$rows[i])) {
          paste0(" Rows: ", problems$rows[i], ".")
        } else {
          ""
        },
        if (!is.na(problems$fix[i])) {
          paste0("\n     Fix: ", problems$fix[i])
        } else {
          ""
        }
      )
    },
    character(1)
  )
  paste0(
    what,
    " cannot be used by EpiSODIC: ",
    nrow(problems),
    if (nrow(problems) == 1) " problem." else " problems.",
    "\n",
    paste(bullets, collapse = "\n"),
    "\n  Run episodic_check_cases(your_data) for the full report, ",
    "including the rows involved and what is merely worth a look. See ",
    episodic_check_case_data_link(),
    " for what each column means."
  )
}

#' A `?episodic_case_data` reference for console output
#'
#' `cat()`/`stop()`/`message()` text is not markdown, so a link a
#' terminal or the RStudio console can follow takes `cli`'s own
#' hyperlink markup. Where the output has no hyperlink support (a log
#' file, `Rscript`, a cron mail) it is the plain text
#' `?episodic_case_data`, which is what a reader types: `cli`'s own
#' fallback there adds the markup's target in parentheses.
#' @keywords internal
#' @noRd
episodic_check_case_data_link <- function(topic = "episodic_case_data") {
  if (isTRUE(cli::ansi_has_hyperlink_support())) {
    cli::format_inline(paste0("{.help [?", topic, "](EpiSODIC::", topic, ")}"))
  } else {
    paste0("?", topic)
  }
}

#' @param x An `episodic_case_check` report, as returned by
#'   `episodic_check_cases()`.
#' @param ... Ignored, for compatibility with the print generic.
#' @export
#' @noRd
print.episodic_case_check <- function(x, ...) {
  cat(episodic_check_format(x), sep = "\n")
  invisible(x)
}

#' The printed report, as lines
#'
#' The verdict first, because it is what the reader came for; then what
#' was read, so "did it read what I think it read" is answered before any
#' finding is; then every problem and every piece of advice, numbered,
#' each with its values, rows and fix; then what to do next. Written to
#' standard output through `cli`'s ANSI helpers, so colour and symbols
#' follow the console and fall back to plain ASCII in a log, and `sink()`
#' or `capture.output()` catch all of it.
#'
#' @param x An `episodic_case_check` report.
#' @param width The width to wrap to; at most 100, so a wide console
#'   still gives lines that read.
#' @return A character vector of lines.
#' @keywords internal
#' @noRd
episodic_check_format <- function(x, width = min(cli::console_width(), 100L)) {
  info <- attr(x, "summary") %||% list()
  title <- attr(x, "title") %||% "EpiSODIC case data check"
  what <- attr(x, "what") %||% "Case data"
  feed <- attr(x, "feed") %||% "cases"
  shown <- attr(x, "values_shown")
  problems <- x[x$severity == "problem", , drop = FALSE]
  advice <- x[x$severity == "advice", , drop = FALSE]
  shown_of <- list(
    problem = shown[which(x$severity == "problem")],
    advice = shown[which(x$severity == "advice")]
  )

  count <- function(n) formatC(n, format = "d", big.mark = ",")
  counted <- function(n, singular, plural = paste0(singular, "s")) {
    paste0(count(n), " ", ifelse(n == 1, singular, plural))
  }
  # Labels in the console's own colour: cli's grey all but disappears on
  # a dark theme, and the fixed column already sets them apart.
  wrap <- function(text, indent = 0L, exdent = indent) {
    cli::ansi_strwrap(text, width = width, indent = indent, exdent = exdent)
  }
  # A label and its colon in a fixed column, its text wrapped beside it.
  labelled <- function(label, text, indent, label_width) {
    rows <- cli::ansi_strwrap(text, width = max(20L, width - indent - label_width))
    c(
      paste0(strrep(" ", indent), formatC(paste0(label, ":"), width = -label_width), rows[1]),
      if (length(rows) > 1) paste0(strrep(" ", indent + label_width), rows[-1])
    )
  }

  out <- cli::rule(left = cli::style_bold(title), width = width)

  # The verdict.
  verdict <- c(
    if (nrow(problems) > 0) {
      paste0(
        cli::col_red(cli::symbol$cross), " ",
        cli::style_bold(counted(nrow(problems), "problem")),
        ": a detection run refuses this data until ",
        if (nrow(problems) == 1) "it is" else "they are",
        " fixed"
      )
    },
    if (nrow(advice) > 0) {
      paste0(
        cli::col_yellow("!"), " ",
        cli::style_bold(counted(nrow(advice), "piece of advice", "pieces of advice")),
        ": allowed, and a run proceeds, but rarely intended"
      )
    },
    if (nrow(problems) == 0 && nrow(advice) == 0) {
      paste0(
        cli::col_green(cli::symbol$tick), " ",
        cli::style_bold("No problems and no advice"),
        ": ready for episodic_cron()"
      )
    } else if (nrow(problems) == 0) {
      paste0(cli::col_green(cli::symbol$tick), " No problems: ready for episodic_cron()")
    }
  )
  out <- c(out, "", unlist(lapply(verdict, wrap, indent = 0L, exdent = 2L)))

  # What was read.
  read <- list()
  if (!is.null(info$n_rows)) {
    read$Rows <- paste0(counted(info$n_rows, "row"), " in ", counted(info$n_cols, "column"))
  }
  if (!is.null(info$date_min)) {
    weeks <- as.integer(info$date_max - info$date_min) %/% 7L + 1L
    read[[info$date_label %||% "Sample dates"]] <- paste0(
      cli::format_inline("{.val {info$date_min}}"), " to ",
      cli::format_inline("{.val {info$date_max}}"),
      ", ", counted(weeks, "week"),
      if (isTRUE(info$n_dates_unread > 0)) {
        paste0("; ", count(info$n_dates_unread), " not read as a date")
      } else {
        ""
      }
    )
  } else if (isTRUE(info$n_dates_unread > 0)) {
    read[[info$date_label %||% "Sample dates"]] <- "none read as a date"
  }
  # On no rows, the counts below are all zero and say nothing the row
  # count has not.
  if (isTRUE(info$n_rows == 0)) {
    info <- info["n_rows" == names(info) | "n_cols" == names(info)]
  }
  if (!is.null(info$n_pathogens)) {
    top <- utils::head(info$pathogens, 3)
    read$Pathogens <- paste0(
      count(info$n_pathogens),
      if (length(top) > 0) {
        paste0(
          ", most ", info$pathogens_unit %||% "cases", ": ",
          paste0(
            vapply(names(top), function(name) cli::format_inline("{.val {name}}"), character(1)),
            " (", count(top), ")",
            collapse = ", "
          ),
          if (length(info$pathogens) > 3) paste0(" and ", count(length(info$pathogens) - 3), " more") else ""
        )
      } else {
        ""
      }
    )
  }
  if (!is.null(info$n_institutions)) {
    types <- info$institution_types
    read$Institutions <- paste0(
      count(info$n_institutions),
      if (length(types) > 0) {
        types <- sort(types, decreasing = TRUE)
        kinds <- list(
          hospital = c("hospital", "hospitals"),
          ltc_institution = c("long-term care institution", "long-term care institutions"),
          gp_municipality = c("municipality of GP practices", "municipalities of GP practices"),
          ooh_service = c("out-of-hours service", "out-of-hours services"),
          other = c("other", "other")
        )
        named <- vapply(seq_along(types), function(i) {
          kind <- kinds[[names(types)[i]]] %||% rep(names(types)[i], 2)
          paste(count(types[[i]]), kind[if (types[[i]] == 1) 1 else 2])
        }, character(1))
        paste0(": ", paste(named, collapse = ", "))
      } else {
        ""
      }
    )
  }
  if (!is.null(info$n_patients)) {
    read$Patients <- count(info$n_patients)
  }
  if (!is.null(info$care_lines)) {
    read$`Care lines` <- if (length(info$care_lines) == 0) {
      "none given"
    } else {
      paste0(
        vapply(names(info$care_lines), function(name) cli::format_inline("{.val {name}}"), character(1)),
        " (", counted(info$care_lines, "row"), ")",
        collapse = ", "
      )
    }
  }
  if (!is.null(info$n_tests_total)) {
    read$Tests <- paste0(count(info$n_tests_total), " in total")
  }
  if (!is.null(info$patient_days_total)) {
    read$`Patient-days` <- paste0(count(info$patient_days_total), " in total")
  }
  if (length(info$filled) > 0) {
    pct <- round(100 * info$filled)
    # Under 1% and over 99% are said as such, not rounded to 0 or 100.
    shown <- ifelse(
      info$filled == 0, "none",
      ifelse(info$filled == 1, "all",
        ifelse(pct < 1, "<1%", ifelse(pct > 99 & info$filled < 1, ">99%", paste0(pct, "%")))
      )
    )
    read$`Filled in` <- paste0(
      vapply(names(info$filled), function(column) cli::format_inline("{.field {column}}"), character(1)),
      " ", shown,
      collapse = ", "
    )
  }
  if (length(read) > 0) {
    label_width <- max(nchar(names(read))) + 3L
    out <- c(out, "", cli::style_bold("What was read"))
    for (label in names(read)) {
      out <- c(out, labelled(label, read[[label]], indent = 2L, label_width = label_width))
    }
  }

  # Every finding, numbered, with what it concerns.
  section <- function(rows, heading, mark, values_shown) {
    lines <- c("", cli::style_bold(heading))
    for (i in seq_len(nrow(rows))) {
      number <- formatC(paste0(i, "."), width = -4)
      text <- cli::ansi_strwrap(episodic_check_inline(rows$message[i]), width = width - 6L)
      lines <- c(
        lines,
        "",
        paste0("  ", mark(number), text[1]),
        if (length(text) > 1) paste0("      ", text[-1])
      )
      # The values are left out when the sentence already names them.
      listed <- values_shown[[i]]$values %||% rows$values[i]
      named <- isTRUE((values_shown[[i]]$n_more %||% 0L) == 0L) &&
        all(vapply(listed, grepl, logical(1), x = rows$message[i], fixed = TRUE))
      if (nzchar(rows$values[i]) && !named) {
        lines <- c(lines, labelled(
          "Values",
          episodic_check_inline_values(values_shown[[i]], rows$values[i]),
          indent = 6L,
          label_width = 8L
        ))
      }
      if (nzchar(rows$rows[i])) {
        lines <- c(lines, labelled("Rows", rows$rows[i], indent = 6L, label_width = 8L))
      }
      if (!is.na(rows$fix[i]) && nzchar(rows$fix[i])) {
        lines <- c(lines, labelled("Fix", episodic_check_inline(rows$fix[i]), indent = 6L, label_width = 8L))
      }
    }
    lines
  }
  if (nrow(problems) > 0) {
    out <- c(out, section(problems, "Problems", cli::col_red, shown_of$problem))
  }
  if (nrow(advice) > 0) {
    out <- c(out, section(advice, "Advice", cli::col_yellow, shown_of$advice))
  }

  # What to do next: each feed has its own reference and its own place
  # in a run.
  reference <- switch(feed,
    cases = paste0(
      " ", episodic_check_case_data_link(), " describes each column and the values it accepts."
    ),
    denominators = paste0(
      " ", episodic_check_case_data_link("episodic_synthetic_denominators"),
      " shows the shape of this feed."
    ),
    institution_activity = paste0(
      " ", episodic_check_case_data_link("episodic_synthetic_institution_activity"),
      " shows the shape of this feed."
    ),
    ""
  )
  next_step <- if (nrow(problems) > 0) {
    paste0(
      "Nothing was changed. Fix the problems in your own extract step, then check again.",
      reference
    )
  } else if (nrow(advice) > 0) {
    paste0(
      "Judge the advice above; ",
      if (feed == "cases") {
        "a scheduled run names it in its log each time."
      } else {
        "a scheduled run takes this data as it is, without a word."
      },
      reference
    )
  } else {
    trimws(reference)
  }
  if (nrow(problems) == 0) {
    follow_up <- switch(feed,
      cases = paste0(
        "Next: episodic_cron(cases = ...) runs detection into a database for the App, ",
        "and episodic_detector(...) finds outbreaks in this data frame without one."
      ),
      denominators = paste0(
        "Next: episodic_cron(cases = ..., denominators = ...) stores this feed, ",
        "and the App shows positivity beside each pathogen's case counts."
      ),
      institution_activity = paste0(
        "Next: episodic_cron(cases = ..., institution_activity = ...) stores this feed, ",
        "and Farrington weighs each institution's case counts against its patient-days."
      ),
      ""
    )
    next_step <- paste0(next_step, if (nzchar(next_step) && nzchar(follow_up)) " " else "", follow_up)
  }
  c(out, "", cli::rule(width = width), wrap(next_step))
}

#' A finding's sentence, with its names styled for the console
#'
#' The sentences keep plain backticks, since they also reach an error, a
#' run's log and the Activity screen. Printed, a column name in
#' backticks is a `{.field}`, a function `{.fun}`, and any other R name
#' or code `{.code}`; a value in double quotes outside them is a
#' `{.val}`. The text around them is left as written, so a brace in it
#' is never read as `cli` markup.
#'
#' @param text One sentence.
#' @return The sentence, with ANSI styling where the console has it.
#' @keywords internal
#' @noRd
episodic_check_inline <- function(text) {
  if (is.na(text) || !grepl("[`\"]", text)) {
    return(text)
  }
  parts <- strsplit(text, "`", fixed = TRUE)[[1]]
  # Inside backticks are the even parts; a backtick left unpaired at the
  # end leaves what follows it as written.
  inside <- seq_along(parts) %% 2 == 0
  if (length(parts) %% 2 == 0 && !endsWith(text, "`")) {
    inside[length(parts)] <- FALSE
    parts[length(parts)] <- paste0("`", parts[length(parts)])
  }
  parts[inside] <- vapply(parts[inside], function(name) {
    if (grepl("^[A-Za-z_.][A-Za-z0-9_.]*\\(\\)$", name)) {
      name <- sub("\\(\\)$", "", name)
      cli::format_inline("{.fun {name}}")
    } else if (grepl("^[a-z][a-z0-9_]*$", name) && !startsWith(name, "episodic_")) {
      cli::format_inline("{.field {name}}")
    } else {
      cli::format_inline("{.code {name}}")
    }
  }, character(1))
  parts[!inside] <- vapply(parts[!inside], function(plain) {
    quoted <- gregexpr("\"[^\"\n]*\"", plain)
    regmatches(plain, quoted) <- lapply(regmatches(plain, quoted), function(found) {
      vapply(found, function(q) {
        value <- substr(q, 2L, nchar(q) - 1L)
        cli::format_inline("{.val {value}}")
      }, character(1))
    })
    plain
  }, character(1))
  paste(parts, collapse = "")
}

#' A finding's values, each styled as a value for the console
#'
#' @param shown The finding's `values_shown`: the first distinct values
#'   and how many more there are, or `NULL`.
#' @param text The finding's `values` text, used where `shown` is absent.
#' @return One string.
#' @keywords internal
#' @noRd
episodic_check_inline_values <- function(shown, text) {
  if (is.null(shown) || length(shown$values) == 0) {
    return(text)
  }
  paste0(
    paste(
      vapply(shown$values, function(value) cli::format_inline("{.val {value}}"), character(1)),
      collapse = ", "
    ),
    if (shown$n_more > 0) paste0(" (and ", shown$n_more, " more)") else ""
  )
}
