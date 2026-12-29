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
  first <- c(
    "lab_number", "pathogen", "marker",
    "sample_date", "receipt_date",
    "patient_key", "age", "sex",
    "institution_display_name", "ward", "specialism", "municipality", "pc"
  )
  own <- own[c(intersect(first, names(own)), setdiff(names(own), c(first, to_complete)), intersect(to_complete, names(own)))]
  line_list <- cbind(
    data.frame(
      cluster_id = rep(outbreaks$cluster_id, lengths(rows)),
      case_number = sequence(lengths(rows))
    ),
    own
  )
  for (column in setdiff(to_complete, names(line_list))) {
    line_list[[column]] <- rep(if (column == "onset_date") as.Date(NA) else NA_character_, nrow(line_list))
  }
  rownames(line_list) <- NULL
  line_list
}
