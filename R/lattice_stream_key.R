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

#' Compute a deterministic `stream_key` for a stream definition
#'
#' `stream_key` identifies a monitored slice of the data and must hash to
#' the same value for the same slice across runs and across hosts,
#' regardless of insertion order. The detector is deliberately not part
#' of the key, since every detector watches the same stream. Neither is
#' the care line: a stream is a pathogen at a level and a place, and one
#' place may report under several care lines. Keyed on it, a stream would
#' depend on which of its cases comes first, and a detector that knows no
#' care line would open a second stream for the same place. The care line
#' is stored with the stream as a description of it
#' (`episodic_stream_care_line()`).
#'
#' Algorithm: SHA-1 of the dimension values, coerced to character, `NA`
#' mapped to the literal string `"NA"`, joined with `"|"` in a fixed
#' field order.
#'
#' @param level One of the five lattice levels, e.g. `"pathogen_ward"`.
#' @param pathogen_id The pathogen's id (`episodic_case.pathogen_id`), not
#'   its name: a name is a label, and a pathogen whose formal name changes
#'   while its id stays is the same stream. A taxonomic rename gives a
#'   species a new id; `episodic_pathogen_relabel()` then recomputes the
#'   key of each of its streams in place, keeping the stream.
#' @param region_code The region/area code, or `NA`.
#' @param institution_id The institution id for hospital streams, or `NA`.
#' @param ward The ward, for L1 (`pathogen_ward`) streams, or `NA`.
#' @return A 40-character lowercase hex SHA-1 digest.
#' @keywords internal
#' @noRd
episodic_stream_key <- function(level,
                                pathogen_id,
                                region_code = NA,
                                institution_id = NA,
                                ward = NA) {
  if (length(level) != 1 || length(pathogen_id) != 1 || is.na(pathogen_id) ||
    !nzchar(pathogen_id)) {
    stop(
      "episodic_stream_key(): a stream needs one level and one pathogen id.",
      call. = FALSE
    )
  }
  fields <- vapply(
    list(level, pathogen_id, region_code, institution_id, ward),
    function(x) if (is.na(x)) "NA" else as.character(x),
    character(1)
  )
  digest::digest(
    paste(fields, collapse = "|"),
    algo = "sha1",
    serialize = FALSE
  )
}

#' The care line a stream is described by
#'
#' The care line most of its cases were reported under, `"unknown"`
#' counted only when no case has a known one, and ties settled by the
#' order of `episodic_care_lines`. So it depends on the stream's cases
#' and never on the order they arrive in.
#'
#' @param care_line The `care_line` of each of the stream's cases.
#' @return One of `episodic_care_lines`, or `NA` when no case carries a
#'   care line at all.
#' @keywords internal
#' @noRd
episodic_stream_care_line <- function(care_line) {
  care_line <- care_line[!is.na(care_line)]
  known <- care_line[care_line != "unknown"]
  if (length(known) == 0) {
    return(if (length(care_line) == 0) NA_character_ else "unknown")
  }
  counts <- tabulate(
    match(known, episodic_care_lines),
    nbins = length(episodic_care_lines)
  )
  episodic_care_lines[which.max(counts)]
}
