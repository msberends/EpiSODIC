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


#' The EpiSODIC Detector: Make a Line List
#'
#' A line list is the working table of an outbreak investigation: a row per
#' case and a column per variable, describing the outbreak by person, place
#' and time. This makes one from the result of [episodic_detector()]. What
#' the laboratory knows is filled in; what has to be asked per case, such as
#' the day of onset, symptoms and exposures, is there as empty columns.
#'
#' @param outbreaks The result of [episodic_detector()], or some of its
#'   rows.
#' @param cases The data frame of cases that `outbreaks` was detected in,
#'   with the same rows in the same order.
#' @param to_complete Names of the columns to add for what the laboratory
#'   does not know. Give one per symptom or exposure once it is clear which
#'   matter, and `NULL` for none. A column that `cases` already has is kept
#'   as it is.
#' @return A data frame with one row per case, by outbreak and then by
#'   sample date:
#'   \describe{
#'     \item{`cluster_id`, `case_number`}{The outbreak or epidemic, and the
#'       number of the case in it, 1 for the first.}
#'     \item{Laboratory}{`lab_number`, `pathogen` and `marker`.}
#'     \item{Time}{`sample_date` and `receipt_date`.}
#'     \item{Person}{`patient_key`, `age` and `sex`.}
#'     \item{Place}{`institution_display_name`, `ward`, `specialism`,
#'       `municipality` and `pc`.}
#'     \item{All other columns of `cases`}{Such as a typing result.}
#'     \item{`to_complete`}{Empty: `onset_date` as a date, the others as
#'       text.}
#'   }
#'   Columns that `cases` does not have are left out. A case that is in an
#'   outbreak and in an epidemic has a row in each.
#'
#'   Every case is laboratory-confirmed. Whether it is a confirmed, probable
#'   or suspected case of the outbreak depends on the case definition of the
#'   investigation, so `case_status` is left empty.
#' @section Privacy:
#' A line list describes individual patients. Keep it where patient data may
#' be kept.
#' @references
#' Outbreak Tools. Line lists.
#' \url{https://outbreaktools.ca/background/line-lists/}
#' @seealso [episodic_detector()]
#' @examples
#' cases <- episodic_generator(n_rows = 1000, n_outbreaks = 10, seed = 1)
#' \donttest{
#' outbreaks <- episodic_detector(cases, weekly = FALSE)
#' line_list <- episodic_line_list(outbreaks[1, ], cases)
#' head(line_list)
#'
#' # With a column for each symptom
#' episodic_line_list(
#'   outbreaks[1, ], cases,
#'   to_complete = c("case_status", "onset_date", "diarrhoea", "vomiting", "notes")
#' )
#' }
#' @export
episodic_line_list <- function(outbreaks,
                               cases,
                               to_complete = c(
                                 "case_status", "onset_date", "symptoms",
                                 "hospitalised", "died", "exposures", "notes"
                               )) {
  if (!is.data.frame(outbreaks) || !all(c("cluster_id", "case_rows", "first_day", "last_day") %in% names(outbreaks))) {
    stop("`outbreaks` must be the result of episodic_detector().", call. = FALSE)
  }
  cases <- episodic_resolve_data(cases)
  if (is.null(cases) || !"sample_date" %in% names(cases)) {
    stop("`cases` must be the data frame that `outbreaks` was detected in.", call. = FALSE)
  }
  if (!is.null(to_complete) && (!is.character(to_complete) || anyNA(to_complete))) {
    stop("`to_complete` must be column names, or NULL.", call. = FALSE)
  }
  cases <- as.data.frame(cases, stringsAsFactors = FALSE)
  sampled <- as.Date(cases$sample_date)
  # Row numbers mean nothing in another data frame, or in this one once it
  # has been sorted or filtered: a line list of the wrong patients.
  same <- vapply(seq_len(nrow(outbreaks)), function(i) {
    days <- sampled[outbreaks$case_rows[[i]]]
    !anyNA(days) && min(days) == outbreaks$first_day[i] && max(days) == outbreaks$last_day[i]
  }, logical(1))
  if (!all(same)) {
    stop(
      "`cases` is not the data frame that `outbreaks` was detected in, or its ",
      "rows have been sorted or filtered since.",
      call. = FALSE
    )
  }

  rows <- lapply(outbreaks$case_rows, function(i) i[order(sampled[i], i)])
  index <- as.integer(unlist(rows))
  own <- cases[index, setdiff(names(cases), c("cluster_id", "case_number")), drop = FALSE]
  first <- episodic_line_list_known
  own <- own[c(intersect(first, names(own)), setdiff(names(own), c(first, to_complete)), intersect(to_complete, names(own)))]
  line_list <- cbind(
    data.frame(
      cluster_id = rep(outbreaks$cluster_id, lengths(rows)),
      case_number = sequence(lengths(rows))
    ),
    own
  )
  rownames(line_list) <- NULL
  episodic_line_list_complete(line_list, to_complete)
}

# What a laboratory knows of a case, in the order of a line list:
# laboratory, time, person, place.
episodic_line_list_known <- c(
  "lab_number", "pathogen", "marker",
  "sample_date", "receipt_date",
  "patient_key", "age", "sex",
  "institution_display_name", "ward", "specialism", "municipality", "pc"
)

#' Add the empty columns of a line list
#' @param line_list A data frame.
#' @param to_complete Names of the columns; those it has already are kept.
#' @return `line_list` with the columns added.
#' @keywords internal
#' @noRd
episodic_line_list_complete <- function(line_list, to_complete) {
  for (column in setdiff(to_complete, names(line_list))) {
    line_list[[column]] <- rep(if (column == "onset_date") as.Date(NA) else NA_character_, nrow(line_list))
  }
  line_list
}

#' The line list of an outbreak in the dashboard, to download
#'
#' The cases on the dossier's line list, with the institution and the date
#' of receipt, as `episodic_line_list()` lays them out.
#' @param con A [DBI::DBIConnection-class].
#' @param cluster_id A cluster id.
#' @return A data frame, one row per case by sample date.
#' @keywords internal
#' @noRd
episodic_app_line_list_table <- function(con, cluster_id) {
  cases <- episodic_db_cluster_cases(con, cluster_id)
  institutions <- episodic_db_get_query(con, "SELECT institution_id, display_name FROM episodic_institution")
  cases$institution_display_name <- institutions$display_name[match(cases$institution_id, institutions$institution_id)]
  cases$sample_date <- as.Date(cases$sample_date)
  cases$receipt_date <- as.Date(cases$receipt_date)
  cases <- cases[order(cases$sample_date, cases$case_id), , drop = FALSE]
  known <- intersect(episodic_line_list_known, names(cases))
  if (all(is.na(cases$marker))) known <- setdiff(known, "marker")
  line_list <- cbind(data.frame(case_number = seq_len(nrow(cases))), cases[known])
  rownames(line_list) <- NULL
  episodic_line_list_complete(line_list, eval(formals(episodic_line_list)$to_complete))
}

#' Whether this server can write an Excel file
#'
#' Asked each time the line list is drawn and again at the download, so
#' installing openxlsx2 needs no restart and removing it breaks nothing.
#' @return `TRUE` or `FALSE`.
#' @keywords internal
#' @noRd
episodic_excel_available <- function() {
  requireNamespace("openxlsx2", quietly = TRUE)
}

#' Write a line list as an Excel workbook to be filled in
#'
#' Headings and choices are in the reader's language. The columns to
#' complete have a colour of their own, a list of choices where the answers
#' are fixed, and accept only a date for the day of onset. Those rules run
#' on for rows below the last case, for cases found by other means.
#' @param line_list From `episodic_app_line_list_table()`.
#' @param path Where to write the file.
#' @param lang Language of the headings.
#' @return `path`, invisibly.
#' @keywords internal
#' @noRd
episodic_line_list_xlsx <- function(line_list, path, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  tr <- function(key) episodic_tr(key, lang = lang)
  col <- function(name) paste0("panel.linelist.col.", name)
  heading <- c(
    case_number = col("case_number"), lab_number = col("lab_number"),
    pathogen = col("pathogen"), marker = col("marker"),
    sample_date = col("date"), receipt_date = col("receipt_date"),
    patient_key = col("patient"), age = col("age"), sex = col("sex"),
    institution_display_name = "in.side.institution", ward = col("ward"),
    specialism = col("specialism"), pc = col("pc"),
    case_status = col("case_status"), onset_date = col("onset_date"),
    symptoms = col("symptoms"), hospitalised = col("hospitalised"),
    died = col("died"), exposures = col("exposures"), notes = "panel.notes.title"
  )
  yes_no <- vapply(c("misc.yes", "misc.no", "misc.sex.unknown"), tr, character(1))
  choices <- list(
    case_status = vapply(
      paste0("panel.linelist.status.", c("confirmed", "probable", "suspected", "not_a_case")), tr, character(1)
    ),
    hospitalised = yes_no,
    died = yes_no
  )
  dates <- c("sample_date", "receipt_date", "onset_date")
  ask <- eval(formals(episodic_line_list)$to_complete)

  shown <- line_list
  shown$sex <- episodic_sex_label(shown$sex, lang = lang)
  names(shown) <- vapply(heading[names(line_list)], tr, character(1))
  last <- nrow(line_list) + 1L
  room <- last + 200L
  at <- function(column, from = 2L, to = room) {
    letter <- openxlsx2::int2col(match(column, names(line_list)))
    paste0(letter, from, ":", letter, to)
  }

  # No creator but EpiSODIC: by default it is the account of the server.
  wb <- openxlsx2::wb_workbook(creator = "EpiSODIC")
  wb$add_worksheet(substr(tr("panel.linelist.title"), 1, 31))
  wb$add_data(x = shown, na = "")
  wb$freeze_pane(first_active_row = 2, first_active_col = 3)
  wb$add_filter(rows = 1, cols = seq_along(shown))
  for (column in names(line_list)) {
    head <- at(column, 1L, 1L)
    fill <- if (column %in% ask) episodic_palette()$warning else episodic_palette()$primary_strong
    wb$add_fill(dims = head, color = openxlsx2::wb_color(hex = fill))
    wb$add_font(dims = head, bold = TRUE, color = openxlsx2::wb_color(hex = episodic_ui_text_on(fill)))
    # To the last case only: a cell with a format counts as a row when the
    # file is read back.
    if (column %in% dates && last > 1) {
      wb$add_numfmt(dims = at(column, to = last), numfmt = "yyyy-mm-dd")
    }
    if (column %in% names(choices)) {
      wb$add_data_validation(
        dims = at(column),
        type = "list",
        value = paste0('"', paste(choices[[column]], collapse = ","), '"')
      )
    }
    width <- max(nchar(c(names(shown)[match(column, names(line_list))], as.character(line_list[[column]])), type = "width"), na.rm = TRUE)
    wb$set_col_widths(cols = match(column, names(line_list)), widths = min(max(width + 5, if (column %in% ask) 18 else 8), 40))
  }
  wb$add_data_validation(
    dims = at("onset_date"),
    type = "date",
    operator = "between",
    value = as.Date(c("1900-01-01", "2999-12-31"))
  )
  if (episodic_lang_is_rtl(lang)) {
    wb$set_sheetview(right_to_left = TRUE)
  }
  wb$save(path)
  invisible(path)
}
