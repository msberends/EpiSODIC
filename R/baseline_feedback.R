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

#' Baseline feedback: exclude confirmed-epidemic periods from detection
#'
#' Periods classified as a confirmed epidemic are excluded from the
#' baseline of subsequent Farrington runs for that stream, derived from
#' `episodic_assessment_event` so it updates
#' automatically when a verdict is revised. `farringtonFlexible()`
#' downweights past aberrations statistically, but a human verdict is
#' better evidence than a residual - without this exclusion, last winter's
#' outbreak silently raises this winter's threshold.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param stream_id A stream id.
#' @return A data frame with `first_day`, `last_day` (character, ISO
#'   dates), one row per cluster in this stream whose latest verdict,
#'   season declarations aside, is `confirmed_epidemic`. Zero rows if none.
#' @keywords internal
#' @noRd
episodic_baseline_excluded_windows <- function(con, stream_id) {
  episodic_baseline_excluded_windows_many(con, stream_id)[[1]]
}

#' The same, for many streams at once
#'
#' The Streams screen asks this of every stream on the page, and the cron
#' of every eligible stream. One cluster query per stream plus one
#' assessment-event query per cluster made that a per-row round trip
#' count; both readers are the same two queries however many streams are
#' asked about.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param stream_ids The streams to answer for.
#' @return A list of data frames, one per id, in the order given.
#' @keywords internal
#' @noRd
episodic_baseline_excluded_windows_many <- function(con, stream_ids) {
  empty <- data.frame(
    first_day = character(0),
    last_day = character(0),
    stringsAsFactors = FALSE
  )
  if (length(stream_ids) == 0) {
    return(list())
  }
  clusters_all <- episodic_db_clusters_for_streams(con, stream_ids)
  if (nrow(clusters_all) == 0) {
    return(rep(list(empty), length(stream_ids)))
  }
  events_all <- episodic_db_assessment_events_batch(
    con,
    clusters_all$cluster_id
  )
  # A season declaration is stored as a verdict too and says nothing about
  # whether the epidemic was confirmed.
  classified <- events_all[
    !is.na(events_all$verdict) & !events_all$verdict %in% episodic_ev_declarations,
  ]
  # The latest verdict per cluster: the batch reader orders by
  # cluster_id, created_at, event_id, so that is each cluster's last row.
  latest <- classified[!duplicated(classified$cluster_id, fromLast = TRUE), ]
  confirmed <- latest$cluster_id[latest$verdict == "confirmed_epidemic"]

  keep <- clusters_all[clusters_all$cluster_id %in% confirmed, , drop = FALSE]
  lapply(stream_ids, function(sid) {
    rows <- keep[keep$stream_id == sid, , drop = FALSE]
    if (nrow(rows) == 0) {
      return(empty)
    }
    data.frame(
      first_day = rows$first_day,
      last_day = rows$last_day,
      stringsAsFactors = FALSE
    )
  })
}

#' Which weeks a confirmed epidemic takes out of a baseline
#'
#' A week is excluded when any day of it falls inside an excluded window.
#' It is then a week the baseline knows nothing about, not a week without
#' cases: the detectors leave it out of what they fit, where taking its
#' cases away and keeping the week would tell them that nothing at all
#' happened at the height of a season, and so lower what they expect of
#' the next one. A week only partly inside a window is left out whole,
#' because the days outside it are a partial count and not a small one.
#'
#' Only the baseline is affected. A week being tested keeps its real
#' count, whatever window it falls in: an epidemic that has been confirmed
#' and is still going on is still detected, and stays the same cluster.
#'
#' @param week_start The `Date` vector of `episodic_weekly_bins()`.
#' @param excluded_windows `episodic_baseline_excluded_windows()`'s
#'   output, or `NULL` for none.
#' @return A logical vector, one per element of `week_start`.
#' @keywords internal
#' @noRd
episodic_baseline_excluded_weeks <- function(week_start, excluded_windows) {
  excluded <- rep(FALSE, length(week_start))
  if (is.null(excluded_windows)) {
    return(excluded)
  }
  for (i in seq_len(nrow(excluded_windows))) {
    excluded <- excluded |
      (week_start <= as.Date(excluded_windows$last_day[i]) &
        week_start + 6 >= as.Date(excluded_windows$first_day[i]))
  }
  excluded
}
