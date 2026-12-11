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

#' The cases a cluster holds: its stream's cases in its window, localised
#'
#' A coarse stream's window holds every case of its pathogen across its
#' whole area: an outbreak at three care homes, and the hundred
#' background cases elsewhere that week. The dossier is meant to be the
#' excess, so at the levels listed in `localise$levels` it keeps the
#' cases at the places carrying it, and only those.
#'
#' A place is an institution (`institution_id`); cases with none form
#' one place of their own. Each place's expectation is what its share of
#' the stream over the `history_weeks` before the window makes of what
#' every other place holds in the window, with half a case added to every
#' place's history so that a place with none is not expected to stay at
#' none. Against the rest rather than the window's total, so that an
#' outbreak cannot raise its own expectation. A
#' place carries excess when its window count is at least
#' `min_place_cases` and the Poisson probability of a count that high is
#' below `alpha`. Conditioning on what the rest holds now is what keeps a
#' rise every place shares, a season, from localising to anywhere: no
#' place then stands out from its share, and the whole window is kept.
#' Likewise when the excess is diffuse, one case at each of many places,
#' and nothing in the data says which cases are the outbreak's: the
#' dossier stays whole rather than guess.
#'
#' @param con A database connection.
#' @param stream_id,first_day,last_day The cluster's stream and window.
#' @param geography The run's resolved geography.
#' @param localise The `localise` configuration section, or `NULL` for
#'   none.
#' @return The cases, as `episodic_db_cases_for_stream_id()` returns
#'   them, with its `episodic_stream_exists` marker, and an
#'   `episodic_localised` attribute: `TRUE` when the window was narrowed
#'   to the places carrying the excess.
#' @keywords internal
#' @noRd
episodic_reconcile_cluster_cases <- function(con,
                                             stream_id,
                                             first_day,
                                             last_day,
                                             geography = episodic_geography_config(),
                                             localise = NULL) {
  cases <- episodic_db_cases_for_stream_id(
    con,
    stream_id,
    columns = c("case_id", "sample_date", "institution_id"),
    first_day = as.character(first_day),
    last_day = as.character(last_day),
    geography = geography
  )
  attr(cases, "episodic_localised") <- FALSE
  if (!isTRUE(localise$enabled) || nrow(cases) == 0 ||
    is.null(attr(cases, "episodic_stream_exists", exact = TRUE))) {
    return(cases)
  }
  level <- episodic_db_get_query(
    con,
    "SELECT level FROM episodic_stream WHERE stream_id = ?",
    params = list(stream_id)
  )$level
  if (!level %in% unlist(localise$levels)) {
    return(cases)
  }
  history <- episodic_db_cases_for_stream_id(
    con,
    stream_id,
    columns = c("case_id", "sample_date", "institution_id"),
    first_day = as.character(as.Date(first_day) - 7L * as.integer(localise$history_weeks)),
    last_day = as.character(as.Date(first_day) - 1L),
    geography = geography
  )
  keep <- episodic_localise_places(
    episodic_localise_place(cases$institution_id),
    episodic_localise_place(history$institution_id),
    alpha = localise$alpha,
    min_place_cases = localise$min_place_cases
  )
  if (length(keep) == 0) {
    return(cases)
  }
  marker <- attributes(cases)[c("episodic_stream_exists")]
  cases <- cases[episodic_localise_place(cases$institution_id) %in% keep, , drop = FALSE]
  attr(cases, "episodic_stream_exists") <- marker$episodic_stream_exists
  attr(cases, "episodic_localised") <- TRUE
  cases
}

#' A case's place for localisation: its institution, or one place for none
#' @keywords internal
#' @noRd
episodic_localise_place <- function(institution_id) {
  ifelse(is.na(institution_id), "\r", sprintf("%.0f", as.numeric(institution_id)))
}

#' The places carrying a window's excess
#'
#' @param window,history One place per case, in the window and in the
#'   history before it.
#' @param alpha,min_place_cases See `episodic_reconcile_cluster_cases()`.
#' @return The places that carry excess; none when no place stands out
#'   from its share.
#' @keywords internal
#' @noRd
episodic_localise_places <- function(window, history, alpha, min_place_cases) {
  if (length(window) == 0) {
    return(character(0))
  }
  places <- sort(unique(c(window, history)))
  observed <- as.numeric(table(factor(window, levels = places)))
  past <- as.numeric(table(factor(history, levels = places))) + 0.5
  # Each place against the rest of the window: its usual share of the
  # stream, scaled to what every other place holds now. The window's
  # total would let a place's own outbreak raise its own expectation.
  share <- past / sum(past)
  expected <- share / (1 - share) * (length(window) - observed)
  # A stream with one place has nothing to localise to.
  if (length(places) < 2) {
    return(character(0))
  }
  p <- stats::ppois(observed - 1, expected, lower.tail = FALSE)
  places[observed >= min_place_cases & p < alpha]
}
