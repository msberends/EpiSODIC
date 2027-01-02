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

# What the Epidemics screen shows of one epidemic, read in one pass.
#
# `episodic_ev_model()` adds to the epidemic object what the redesigned
# screen draws beyond it: the cases per week counted in the epidemic,
# the intensity band of each week, the earlier seasons summarised one
# row each, the detections, and the state. The main pane and the
# assessment pane both read it, so they show the same numbers.

#' Everything the Epidemics screen shows of one epidemic
#' @param con A [DBI::DBIConnection-class].
#' @param cluster_id The epidemic's cluster id.
#' @param open The open epidemics, from `episodic_app_open_epidemics()`.
#' @keywords internal
#' @noRd
episodic_ev_model <- function(con,
                              cluster_id,
                              open = NULL,
                              lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  cluster_id <- as.integer(cluster_id)
  obj <- episodic_epidemic_object(con, cluster_id, lang = lang)
  head <- episodic_db_get_query(
    con,
    "SELECT c.runs_since_detected, s.region_code
       FROM episodic_cluster c
       INNER JOIN episodic_stream s ON s.stream_id = c.stream_id
      WHERE c.cluster_id = ?",
    params = list(cluster_id)
  )[1, ]
  detections <- episodic_db_get_query(
    con,
    "SELECT d.detector, d.n_cases, d.run_id, r.run_date
       FROM episodic_detection d
       INNER JOIN episodic_detection_run r ON r.run_id = d.run_id
      WHERE d.cluster_id = ?
      ORDER BY r.run_date, d.detector",
    params = list(cluster_id)
  )
  detections$run_date <- substr(detections$run_date, 1, 10)
  own <- episodic_db_get_query(
    con,
    "SELECT c.sample_date
       FROM episodic_cluster_case cc
       INNER JOIN episodic_case c ON c.case_id = cc.case_id
      WHERE cc.cluster_id = ?",
    params = list(cluster_id)
  )
  own_weeks <- format(episodic_week_start(as.Date(own$sample_date)))

  weekly <- obj$weekly
  weekly$week_start <- as.Date(weekly$week_start)
  weekly$counted <- vapply(format(weekly$week_start), function(w) sum(own_weeks == w), integer(1))
  weekly$counted <- pmin(weekly$counted, weekly$n_cases)
  # The cases filed under the epidemic: what its rail row, its chart and
  # its "counted" figure all show.
  n_linked <- nrow(own)
  weekly$week <- as.integer(format(weekly$week_start, "%V"))
  th <- obj$thresholds
  weekly$level <- if (is.null(th) || is.null(th$intensity)) {
    NA_character_
  } else {
    vapply(weekly$n_cases, episodic_mem_intensity_level, character(1),
      pre_threshold = th$pre_epidemic, intensity = th$intensity
    )
  }

  state <- episodic_app_derive_state_for_cluster(con, cluster_id)
  rank <- NA_integer_
  n_open <- NA_integer_
  if (!is.null(open) && nrow(open) > 0) {
    n_open <- nrow(open)
    ord <- open$cluster_id[order(-open$priority_score)]
    rank <- match(cluster_id, ord)
  }

  # Every case of the stream since the week the epidemic's first case
  # fell in: what "counted" is a part of.
  first_week <- episodic_week_start(as.Date(obj$first_day))
  stream_total <- sum(weekly$n_cases[weekly$week_start >= first_week], na.rm = TRUE)

  m <- obj
  m[c(
    "kind", "ref", "short", "region_code", "runs_since_detected", "state",
    "changed", "detections", "weekly", "stream_total", "n_linked", "rank", "n_open",
    "seasons"
  )] <- list(
    kind = "epidemic",
    ref = episodic_object_ref(cluster_id, "epidemic", lang = lang),
    short = episodic_ov_short_name(obj$pathogen, lang = lang),
    region_code = head$region_code,
    runs_since_detected = head$runs_since_detected,
    state = state,
    changed = isTRUE(as.logical(obj$changed_since_assessment)),
    detections = detections,
    weekly = weekly,
    stream_total = stream_total,
    n_linked = n_linked,
    rank = rank,
    n_open = n_open,
    seasons = episodic_ev_seasons(obj, weekly)
  )
  m$suggestions <- episodic_ev_suggestions(m, lang)
  m
}

#' The earlier seasons and this one, one row each
#'
#' From the weekly counts per season that the overlay carries: cases,
#' the highest week and when it fell, and the highest intensity band
#' reached against this season's MEM thresholds. Only what the counts
#' themselves give; MEM stores an onset and a length for the typical
#' season alone.
#' @keywords internal
#' @noRd
episodic_ev_seasons <- function(obj, weekly) {
  ov <- obj$overlay
  if (is.null(ov) || !identical(ov$kind, "season")) {
    return(NULL)
  }
  th <- obj$thresholds
  rows <- ov$rows
  labels <- rows$week_label[rows$group == ov$current]
  labels <- labels[order(rows$week_index[rows$group == ov$current])]
  level_of <- function(n) {
    if (is.null(th) || is.null(th$intensity)) {
      return(NA_character_)
    }
    lv <- vapply(n[!is.na(n)], episodic_mem_intensity_level, character(1),
      pre_threshold = th$pre_epidemic, intensity = th$intensity
    )
    if (length(lv) == 0) NA_character_ else episodic_mem_intensity_max(lv)
  }
  one <- lapply(rev(ov$groups), function(g) {
    r <- rows[rows$group == g, , drop = FALSE]
    r <- r[order(r$week_index), , drop = FALSE]
    n <- r$n_cases
    has <- !is.na(n)
    peak_at <- if (any(has)) which.max(replace(n, !has, -1)) else NA_integer_
    list(
      season = g,
      current = identical(g, ov$current),
      used = g %in% (th$seasons_used %||% character(0)),
      n = n,
      cases = if (any(has)) sum(n, na.rm = TRUE) else NA_integer_,
      peak = if (any(has)) max(n, na.rm = TRUE) else NA_integer_,
      peak_index = peak_at,
      peak_week = if (is.na(peak_at)) NA_character_ else r$week_label[peak_at],
      level = level_of(n)
    )
  })
  names(one) <- rev(ov$groups)

  # The date of the season's first week: the current season's last
  # counted week is the epidemic curve's last week.
  cur <- one[[ov$current]]
  last_i <- max(which(!is.na(cur$n)), 0L)
  season_start <- NA
  if (last_i > 0 && nrow(weekly) > 0) {
    last_week <- max(weekly$week_start)
    if (identical(as.integer(labels[last_i]), as.integer(format(last_week, "%V")))) {
      season_start <- last_week - (last_i - 1L) * 7L
    }
  }

  typical <- NULL
  if (!is.null(obj$typical) && !is.na(season_start)) {
    tc <- obj$typical$curve
    # Drawn beside the earlier seasons in their calendar weeks, the
    # typical season starts at the typical onset, as the onset line and
    # the legend say. An epidemic's stored curve starts at its own onset
    # (`episodic_epidemic_typical()`), so it is moved back by the weeks
    # this epidemic began later than usual; a pathogen's starts at the
    # typical onset already and carries no shift.
    shift <- obj$typical$onset_shift_weeks
    if (length(shift) == 1 && !is.na(shift)) {
      tc$week_start <- as.Date(tc$week_start) - 7L * as.integer(shift)
    }
    idx <- as.integer(as.Date(tc$week_start) - season_start) %/% 7L + 1L
    keep <- idx >= 1 & idx <= length(labels)
    middle <- rep(NA_real_, length(labels))
    lower <- middle
    upper <- middle
    middle[idx[keep]] <- tc$middle[keep]
    lower[idx[keep]] <- tc$lower[keep]
    upper[idx[keep]] <- tc$upper[keep]
    onset <- match(as.character(obj$typical$onset_week), labels)
    earlier <- Filter(function(s) !s$current && s$used, one)
    peaks <- vapply(earlier, function(s) s$peak_index, integer(1))
    typical <- list(
      middle = middle,
      lower = lower,
      upper = upper,
      onset_index = onset,
      peak = if (any(!is.na(middle))) max(middle, na.rm = TRUE) else NA_real_,
      peak_from = if (length(peaks) > 0) labels[min(peaks)] else NA_character_,
      peak_to = if (length(peaks) > 0) labels[max(peaks)] else NA_character_,
      peak_after_from = if (length(peaks) > 0 && !is.na(onset)) min(peaks) - onset else NA_integer_,
      peak_after_to = if (length(peaks) > 0 && !is.na(onset)) max(peaks) - onset else NA_integer_,
      peak_median = if (length(earlier) > 0) stats::median(vapply(earlier, function(s) as.numeric(s$peak), numeric(1))) else NA_real_,
      level = level_of(middle)
    )
  }
  list(
    current = ov$current,
    labels = labels,
    season_start = season_start,
    rows = one,
    typical = typical,
    onset_index = if (!is.null(obj$season) && !is.na(season_start)) {
      as.integer(as.Date(obj$season$onset_week_start) - season_start) %/% 7L + 1L
    } else {
      NA_integer_
    }
  )
}

#' The open epidemics with what their rail rows show
#'
#' As `episodic_ov_rail_data()` for outbreaks, plus whether a season has
#' been declared for each.
#' @keywords internal
#' @noRd
episodic_ev_rail_data <- function(con, open, asof = episodic_app_data_asof(con), lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (nrow(open) == 0) {
    return(open)
  }
  rail <- episodic_ov_rail_data(con, open, asof = asof, lang = lang)
  ids <- as.integer(rail$cluster_id)
  declared <- episodic_db_get_query_in(
    con,
    "SELECT DISTINCT cluster_id FROM episodic_assessment_event
      WHERE verdict = 'season_started' AND cluster_id IN (%s)",
    ids
  )
  rail$declared <- ids %in% declared$cluster_id
  rail <- episodic_app_filed_cases(con, rail)
  region <- rail$level == "pathogen_region"
  rail$place[region] <- episodic_tr("ev.level.pathogen_region", lang = lang)
  rail
}
