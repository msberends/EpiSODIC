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

# The Pathogens screen: one pathogen across the whole catchment, read
# from the summaries the last run wrote (`episodic_view_cache_pathogens()`)
# so that no case table is read when a pathogen or a period is chosen.
#
# Its headline is built from fixed sentences only, each with a condition
# (ui-redesign/pathogens_headline_rules.md, approved 2026-12-28). It
# states counts, MEM thresholds and what assessors recorded; it
# never says that a season has started unless one was declared, never
# calls an unassessed signal an outbreak or an epidemic, and never names
# a cause.

#' The Monday of the week each day number falls in
#'
#' Day 0, 1970-01-01, was a Thursday.
#' @keywords internal
#' @noRd
episodic_pv_monday <- function(day) {
  day <- as.integer(day)
  day - ((day + 3L) %% 7L)
}

#' The periods the Pathogens screen offers, and what each resolves as
#' @keywords internal
#' @noRd
episodic_pv_periods <- c(
  season = "season_current",
  season_prev = "season_previous",
  `12m` = "last_12m",
  `5y` = "last_5y",
  custom = "custom"
)

#' Every signal of every pathogen, each counted once
#'
#' Clusters of both scales, not merged and not suppressed, so that one
#' event seen at several lattice levels is counted at the one it is
#' shown at, each with whether it is open, decided on the rule
#' `episodic_db_clusters_not_closed()` applies.
#'
#' @param con A [DBI::DBIConnection-class].
#' @return A data frame: `cluster_id`, `scale`, `level`, `pathogen_id`,
#'   `pathogen`, `first_day`, `last_day` (`Date`), `n_cases`,
#'   `priority_score`, `institution_id`, `ward`, `region_code`,
#'   `is_open`.
#' @keywords internal
#' @noRd
episodic_db_pathogen_signals <- function(con) {
  rows <- episodic_db_get_query(
    con,
    "SELECT c.cluster_id, c.scale, c.first_day, c.last_day, c.n_cases, c.priority_score,
            s.level, s.pathogen_id, s.pathogen, s.institution_id, s.ward, s.region_code,
            CASE WHEN cl.closed_at IS NOT NULL
                  AND c.changed_since_assessment = 0
                  AND (ev.event_at IS NULL OR cl.closed_at >= ev.event_at)
                 THEN 0 ELSE 1 END AS is_open
       FROM episodic_cluster c
       JOIN episodic_stream s ON s.stream_id = c.stream_id
       LEFT JOIN (
         SELECT cluster_id, MAX(entered_at) AS closed_at
         FROM episodic_cluster_state
         WHERE state = 'closed' AND `trigger` IN ('closure', 'system')
         GROUP BY cluster_id
       ) cl ON cl.cluster_id = c.cluster_id
       LEFT JOIN (
         SELECT cluster_id, MAX(created_at) AS event_at
         FROM episodic_assessment_event
         GROUP BY cluster_id
       ) ev ON ev.cluster_id = c.cluster_id
      WHERE c.merged_into IS NULL AND c.suppressed_by IS NULL"
  )
  rows <- episodic_shown_clusters(rows)
  rows$cluster_id <- as.integer(rows$cluster_id)
  rows <- episodic_app_filed_cases(con, rows)
  rows$first_day <- as.Date(substr(rows$first_day, 1, 10))
  rows$last_day <- as.Date(substr(rows$last_day, 1, 10))
  rows$is_open <- as.integer(rows$is_open) == 1L
  rows
}

#' The latest verdict of each of many clusters
#' @keywords internal
#' @noRd
episodic_pv_verdicts <- function(con, cluster_ids) {
  out <- rep(NA_character_, length(cluster_ids))
  if (length(cluster_ids) == 0) {
    return(out)
  }
  events <- episodic_db_assessment_events_batch(con, cluster_ids)
  events <- events[!is.na(events$verdict), , drop = FALSE]
  if (nrow(events) == 0) {
    return(out)
  }
  events <- events[order(events$cluster_id, events$event_id), , drop = FALSE]
  last <- events[!duplicated(events$cluster_id, fromLast = TRUE), , drop = FALSE]
  last$verdict[match(cluster_ids, last$cluster_id)]
}

#' What the Pathogens screen's rail lists, as the last run summarised it
#'
#' One row per pathogen the run followed across the catchment: its cases
#' in the last eight complete weeks, week by week, against the same eight
#' weeks a year earlier where the data covers them, its MEM intensity
#' band in the last complete week where it is seasonal, and its open
#' signals.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param geography The dashboard's geography; summaries written under
#'   another are not used.
#' @param asof The date the data is current as of.
#' @return `NULL` when no run has written the summaries (or under another
#'   geography); otherwise a list with `pathogens` (a data frame in
#'   activity order), `signals` (`episodic_db_pathogen_signals()`),
#'   `asof`, `last_week` (the last complete week's Monday) and `weeks`.
#' @keywords internal
#' @noRd
episodic_app_pathogens <- function(con,
                                   geography = episodic_geography_config(),
                                   asof = episodic_app_data_asof(con),
                                   lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (!DBI::dbExistsTable(con, "episodic_cache_pathogen")) {
    return(NULL)
  }
  p <- episodic_db_get_query(con, "SELECT * FROM episodic_cache_pathogen")
  if (nrow(p) == 0) {
    return(NULL)
  }
  same <- p$region_code == geography$region_code &
    p$area_code_prefix == geography$area_code_prefix &
    as.integer(p$area_pc_characters) == as.integer(geography$area_pc_characters)
  if (!all(same)) {
    return(NULL)
  }
  asof <- as.Date(asof)
  last_week <- episodic_last_complete_week_start(asof)
  weeks <- last_week - 7L * (7:0)
  shift <- 364L
  days <- episodic_db_get_query(
    con,
    "SELECT d.stream_id, d.sample_day, SUM(d.n_cases) AS n
       FROM episodic_cache_stream_day d
       JOIN episodic_cache_pathogen p ON p.stream_id = d.stream_id
      WHERE d.sample_day >= ? AND d.sample_day <= ?
      GROUP BY d.stream_id, d.sample_day",
    params = list(as.integer(weeks[1] - shift), as.integer(last_week + 6L))
  )
  days$monday <- episodic_pv_monday(days$sample_day)
  p$stream_id <- as.integer(p$stream_id)
  p$seasonal <- as.integer(p$seasonal) == 1L
  p$first_day <- as.Date(p$first_day)
  p$last_day <- as.Date(p$last_day)
  wk <- as.integer(weeks)
  p$spark <- lapply(p$stream_id, function(id) {
    d <- days[days$stream_id == id & days$monday %in% wk, , drop = FALSE]
    as.integer(vapply(wk, function(w) sum(d$n[d$monday == w]), numeric(1)))
  })
  p$n_8w <- vapply(p$spark, sum, integer(1))
  p$n_8w_before <- vapply(p$stream_id, function(id) {
    as.integer(sum(days$n[days$stream_id == id & days$monday %in% (wk - shift)]))
  }, integer(1))
  covered <- !is.na(p$first_day) & p$first_day <= weeks[1] - shift
  p$change <- ifelse(covered & p$n_8w_before > 0, (p$n_8w - p$n_8w_before) / p$n_8w_before * 100, NA_real_)
  current_band <- p$seasonal & !is.na(p$week_start) & as.Date(p$week_start) == last_week
  p$band <- ifelse(current_band, p$intensity_level, NA_character_)

  signals <- episodic_db_pathogen_signals(con)
  open <- signals[signals$is_open, , drop = FALSE]
  p$n_open_outbreaks <- vapply(p$pathogen_id, function(id) sum(open$pathogen_id == id & open$scale == "outbreak"), integer(1))
  p$n_open_epidemics <- vapply(p$pathogen_id, function(id) sum(open$pathogen_id == id & open$scale == "epidemic"), integer(1))
  p$top_epidemic <- vapply(p$pathogen_id, function(id) {
    e <- open[open$pathogen_id == id & open$scale == "epidemic", , drop = FALSE]
    if (nrow(e) == 0) NA_integer_ else e$cluster_id[which.max(e$priority_score)]
  }, integer(1))
  p$short <- episodic_ov_short_name(p$pathogen, lang = lang)
  rank <- c(very_high = 5, high = 4, medium = 3, low = 2, baseline = 0)
  p$band_rank <- ifelse(is.na(p$band), 0, unname(rank[p$band]))
  p$band_rank[is.na(p$band_rank)] <- 0
  p$active <- p$n_8w > 0 | p$n_open_outbreaks + p$n_open_epidemics > 0
  p <- p[order(-p$band_rank, -(p$n_open_epidemics + p$n_open_outbreaks), -p$n_8w, tolower(p$short)), , drop = FALSE]
  rownames(p) <- NULL
  list(pathogens = p, signals = signals, asof = asof, last_week = last_week, weeks = weeks)
}

#' The pathogen the screen opens on: the top of the rail
#' @keywords internal
#' @noRd
episodic_pv_default <- function(data) {
  if (is.null(data) || nrow(data$pathogens) == 0) {
    return(NULL)
  }
  active <- data$pathogens[data$pathogens$active, , drop = FALSE]
  if (nrow(active) == 0) data$pathogens$stream_id[1] else active$stream_id[1]
}

#' The period the screen opens on for a pathogen
#'
#' "This season" for a seasonal pathogen, otherwise the last twelve
#' months.
#' @keywords internal
#' @noRd
episodic_pv_default_period <- function(row) {
  list(kind = if (isTRUE(row$seasonal) && !is.na(row$anchor_week)) "season" else "12m", from = NULL, to = NULL)
}

#' One pathogen's days, as the run counted them
#' @keywords internal
#' @noRd
episodic_pv_history <- function(con, stream_id) {
  days <- episodic_db_get_query(
    con,
    "SELECT sample_day, first_seen_run, n_cases FROM episodic_cache_stream_day WHERE stream_id = ?",
    params = list(as.integer(stream_id))
  )
  n <- as.integer(days$n_cases)
  list(
    days = days,
    history = data.frame(
      sample_date = as.Date(rep(as.integer(days$sample_day), n), origin = "1970-01-01"),
      first_seen_run = rep(as.integer(days$first_seen_run), n)
    )
  )
}

#' Weekly counts over a run of Mondays
#' @keywords internal
#' @noRd
episodic_pv_weekly_counts <- function(daily, mondays) {
  monday <- episodic_pv_monday(daily$sample_day)
  vapply(as.integer(mondays), function(w) as.integer(sum(daily$n[monday == w])), integer(1))
}

#' Everything the Pathogens screen shows for one pathogen and period
#'
#' @param con A [DBI::DBIConnection-class].
#' @param stream_id The pathogen's region stream.
#' @param data `episodic_app_pathogens()`'s result.
#' @param period A list with `kind` (one of `names(episodic_pv_periods)`)
#'   and, for `"custom"`, `from` and `to`.
#' @param lang Session language.
#' @param config The resolved configuration, for MEM.
#' @return A list; see the source.
#' @keywords internal
#' @noRd
episodic_pv_model <- function(con,
                              stream_id,
                              data,
                              period = NULL,
                              lang = Sys.getenv("EPISODIC_LANGUAGE"),
                              config = episodic_config_resolve()) {
  p <- data$pathogens[data$pathogens$stream_id == as.integer(stream_id), , drop = FALSE]
  if (nrow(p) == 0) {
    return(NULL)
  }
  p <- p[1, , drop = FALSE]
  asof <- data$asof
  last_week <- data$last_week
  seasonal <- isTRUE(p$seasonal) && !is.na(p$anchor_week)
  anchor_week <- if (seasonal) as.integer(p$anchor_week) else NULL
  period <- period %||% episodic_pv_default_period(p)
  kind <- if (is.null(period$kind) || !period$kind %in% names(episodic_pv_periods)) "12m" else period$kind
  if (!seasonal && kind %in% c("season", "season_prev")) {
    kind <- "12m"
  }
  resolved <- episodic_app_resolve_period(
    episodic_pv_periods[[kind]],
    from = period$from,
    to = period$to,
    asof = asof,
    data_from = p$first_day,
    anchor_week = anchor_week
  )
  kind <- names(episodic_pv_periods)[match(resolved$id, episodic_pv_periods)]

  h <- episodic_pv_history(con, p$stream_id)
  daily <- stats::aggregate(list(n = as.integer(h$days$n_cases)), by = list(sample_day = as.integer(h$days$sample_day)), FUN = sum)
  if (nrow(daily) == 0) {
    daily <- data.frame(sample_day = integer(0), n = integer(0))
  }
  in_period <- function(from, to) {
    sum(daily$n[daily$sample_day >= as.integer(from) & daily$sample_day <= as.integer(to)])
  }
  present <- resolved$to >= last_week + 6L

  # The complete weeks of the period, from the first week the database
  # has cases for: weeks before the data begin are not weeks without
  # cases.
  first_case <- episodic_db_get_query(con, "SELECT MIN(sample_date) AS d FROM episodic_case")$d
  first_case <- if (length(first_case) == 1 && !is.na(first_case)) as.Date(substr(first_case, 1, 10)) else as.Date(NA)
  data_from <- suppressWarnings(min(first_case, p$first_day, na.rm = TRUE))
  first_monday <- episodic_pv_monday(as.integer(resolved$from))
  if (is.finite(data_from)) {
    first_monday <- max(first_monday, episodic_pv_monday(as.integer(data_from)))
  }
  last_monday <- min(episodic_pv_monday(as.integer(resolved$to)), as.integer(last_week))
  mondays <- if (last_monday >= first_monday) seq(first_monday, last_monday, by = 7L) else integer(0)
  weekly <- data.frame(
    week_start = as.Date(mondays, origin = "1970-01-01"),
    n_cases = episodic_pv_weekly_counts(daily, mondays)
  )
  weekly$week <- as.integer(format(weekly$week_start, "%V"))

  pc <- episodic_db_pathogen_config_get(con, p$pathogen)
  completeness <- tryCatch(
    episodic_app_completeness(con, p$stream_id, cases = h$history),
    error = function(e) list(incomplete_days = NA_integer_)
  )
  incomplete_days <- completeness$incomplete_days
  weekly$incomplete <- if (is.na(incomplete_days)) {
    rep(FALSE, nrow(weekly))
  } else {
    weekly$week_start + 6L > asof - incomplete_days
  }

  n_period <- in_period(resolved$from, resolved$to)
  # The same weeks a year earlier: a season's own previous season, or
  # 52 weeks back; only for a period of at most a year, and only where
  # the data covers the earlier weeks.
  shift <- if (!is.null(resolved$previous) && !is.na(resolved$season %||% NA)) {
    as.integer(resolved$from - resolved$previous$from)
  } else {
    364L
  }
  span <- as.integer(resolved$to - resolved$from)
  earlier <- if (span <= 371L && !is.na(p$first_day) && p$first_day <= resolved$from - shift) {
    list(
      n = in_period(resolved$from - shift, resolved$to - shift),
      label = if (!is.na(resolved$season %||% NA)) resolved$previous$label else NA_character_
    )
  }

  mem <- episodic_pv_mem(p, h$history, weekly, resolved, kind, present, last_week, daily, config)
  weekly$level <- if (!is.null(mem$thresholds$intensity)) {
    vapply(weekly$n_cases, episodic_mem_intensity_level, character(1),
      pre_threshold = mem$thresholds$pre_epidemic, intensity = mem$thresholds$intensity
    )
  } else {
    rep(NA_character_, nrow(weekly))
  }
  weekly$counted <- if (present && nrow(weekly) > 0) {
    ifelse(weekly$week_start == last_week, weekly$n_cases, 0L)
  } else {
    rep(0L, nrow(weekly))
  }

  # Signals of the pathogen in the period, newest first.
  sig <- data$signals[data$signals$pathogen_id == p$pathogen_id, , drop = FALSE]
  sig_period <- sig[sig$last_day >= resolved$from & sig$first_day <= resolved$to, , drop = FALSE]
  sig_period <- sig_period[order(sig_period$first_day, sig_period$cluster_id, decreasing = TRUE), , drop = FALSE]
  sig_period$verdict <- episodic_pv_verdicts(con, sig_period$cluster_id)
  open <- sig[sig$is_open, , drop = FALSE]
  open$verdict <- episodic_pv_verdicts(con, open$cluster_id)

  declaration <- if (seasonal && !is.na(mem$season %||% NA)) episodic_pv_declaration(con, p$pathogen_id, mem$season, lang) else NULL

  parts <- episodic_pv_parts(con, p$stream_id, resolved)
  ids <- suppressWarnings(as.integer(parts$institution$part_key))
  institution_names <- if (length(ids) > 0) {
    inst <- episodic_db_get_query_in(
      con,
      "SELECT institution_id, display_name FROM episodic_institution WHERE institution_id IN (%s)",
      ids[!is.na(ids)]
    )
    stats::setNames(as.character(inst$display_name), as.character(inst$institution_id))
  } else {
    character(0)
  }
  rt <- if (!is.null(pc)) {
    tryCatch(episodic_app_pathogen_rt(h$history, pc, resolved, incomplete_days, asof), error = function(e) NULL)
  }
  has_tests <- nrow(episodic_db_get_query(
    con,
    "SELECT 1 AS x FROM episodic_denominator WHERE pathogen = ? LIMIT 1",
    params = list(p$pathogen)
  )) > 0

  list(
    pathogen = p,
    stream_id = p$stream_id,
    short = p$short,
    seasonal = seasonal,
    anchor_week = anchor_week,
    asof = asof,
    last_week = last_week,
    kind = kind,
    period = resolved,
    present = present,
    weekly = weekly,
    n_period = n_period,
    earlier = earlier,
    mem = mem,
    signals = sig_period,
    open = open,
    all_signals = sig,
    declaration = declaration,
    parts = parts,
    institution_names = institution_names,
    config = pc,
    rt = rt,
    rt_unavailable = if (is.null(rt)) episodic_rt_unavailable_reason(pc, incomplete_days = incomplete_days) else NA_character_,
    incomplete_days = incomplete_days,
    has_tests = has_tests,
    history = h$history,
    seasons = if (seasonal) episodic_pv_seasons(con, p, h$history, mem, asof) else NULL
  )
}

#' The MEM reading of the period: thresholds, the weeks above them, and
#' what the headline may say of them
#'
#' For a period reaching the present, the thresholds the run fitted for
#' the current season and the weeks of this season against them. For a
#' past season, the thresholds fitted on the seasons before it
#' (`episodic_mem_thresholds_for_season()`). Otherwise none: a past
#' period that is not a season is not read against MEM.
#' @keywords internal
#' @noRd
episodic_pv_mem <- function(p, history, weekly, resolved, kind, present, last_week, daily, config) {
  out <- list(
    unavailable = if (is.na(p$mem_unavailable)) NA_character_ else p$mem_unavailable,
    thresholds = NULL,
    case = NA_character_,
    season = NA_character_
  )
  if (!isTRUE(p$seasonal) || is.na(p$anchor_week)) {
    return(out)
  }
  anchor_week <- as.integer(p$anchor_week)
  if (present) {
    if (is.na(p$pre_epidemic_threshold)) {
      return(out)
    }
    season <- p$season_label
    bounds <- episodic_mem_season_bounds(season, anchor_week)
    mondays <- seq(as.integer(bounds$start), as.integer(last_week), by = 7L)
    n <- episodic_pv_weekly_counts(daily, mondays)
    intensity <- if (!is.na(p$intensity_medium)) {
      c(medium = p$intensity_medium, high = p$intensity_high, very_high = p$intensity_very_high)
    }
    out$thresholds <- list(
      pre_epidemic = p$pre_epidemic_threshold,
      post_epidemic = p$post_epidemic_threshold,
      intensity = intensity,
      seasons_used = strsplit(p$seasons_used %||% "", ", ", fixed = TRUE)[[1]]
    )
    out$season <- season
    above <- n > p$pre_epidemic_threshold
    k <- length(n)
    weeks <- as.integer(format(as.Date(mondays, origin = "1970-01-01"), "%V"))
    out$latest <- n[k]
    out$latest_week <- weeks[k]
    out$band <- p$intensity_level
    if (k > 0 && above[k]) {
      run_start <- k
      while (run_start > 1 && above[run_start - 1]) run_start <- run_start - 1
      onset <- which(above)[1]
      out$case <- if (sum(above) == 1) "first" else "above"
      out$since_week <- weeks[run_start]
      out$onset_week <- weeks[onset]
      out$onset_monday <- as.Date(mondays[onset], origin = "1970-01-01")
      out$weeks_since_onset <- k - onset + 1L
      if (!is.na(p$typical_onset_week)) {
        order <- as.integer(episodic_mem_week_order(anchor_week))
        out$onset_shift <- match(weeks[onset], order) - match(as.integer(p$typical_onset_week), order)
      }
    } else if (!any(above)) {
      out$case <- "below"
    } else if (k > 0 && n[k] <= p$post_epidemic_threshold) {
      last_above <- max(which(above))
      after <- which(seq_len(k) > last_above & n <= p$post_epidemic_threshold)
      out$case <- "back_below"
      out$since_week <- weeks[after[1]]
    }
    return(out)
  }
  if (identical(kind, "season_prev") && !is.na(resolved$season %||% NA)) {
    th <- tryCatch(
      episodic_mem_thresholds_for_season(history, resolved$season, config, anchor_week),
      error = function(e) NULL
    )
    if (is.null(th)) {
      out$unavailable <- "too_few_seasons"
      return(out)
    }
    out$thresholds <- list(
      pre_epidemic = th$pre_epidemic,
      post_epidemic = th$post_epidemic,
      intensity = th$intensity,
      seasons_used = th$seasons_used
    )
    out$season <- resolved$season
    above <- weekly$n_cases > th$pre_epidemic
    if (any(above)) {
      peak <- which.max(weekly$n_cases)
      out$case <- "past_above"
      out$from_week <- weekly$week[which(above)[1]]
      out$to_week <- weekly$week[max(which(above))]
      out$peak_week <- weekly$week[peak]
      out$from_monday <- as.Date(weekly$week_start[which(above)[1]])
      out$to_monday <- as.Date(weekly$week_start[max(which(above))])
      out$peak_monday <- as.Date(weekly$week_start[peak])
      out$peak_band <- episodic_mem_intensity_level(weekly$n_cases[peak], th$pre_epidemic, th$intensity)
    } else {
      out$case <- "past_never"
    }
  }
  out
}

#' The latest season declaration of a pathogen for one season
#'
#' `NULL` where the dashboard shows no epidemics: a declaration is made on
#' one, and names it.
#' @keywords internal
#' @noRd
episodic_pv_declaration <- function(con, pathogen_id, season, lang) {
  if (episodic_single_institution()) {
    return(NULL)
  }
  rows <- episodic_db_get_query(
    con,
    "SELECT e.event_id, e.cluster_id, e.verdict, e.created_at, u.full_name
       FROM episodic_assessment_event e
       JOIN episodic_epidemic_season es ON es.cluster_id = e.cluster_id
       JOIN episodic_cluster c ON c.cluster_id = e.cluster_id
       JOIN episodic_stream s ON s.stream_id = c.stream_id
       LEFT JOIN episodic_app_user u ON u.user_id = e.user_id
      WHERE s.pathogen_id = ? AND es.season_label = ?
        AND e.verdict IN ('season_started', 'season_not_yet', 'season_ended')
      ORDER BY e.created_at, e.event_id",
    params = list(pathogen_id, season)
  )
  if (nrow(rows) == 0) {
    return(NULL)
  }
  last <- rows[nrow(rows), , drop = FALSE]
  list(
    cluster_id = as.integer(last$cluster_id),
    verdict = last$verdict,
    day = as.Date(substr(last$created_at, 1, 10)),
    who = if (is.na(last$full_name)) "" else last$full_name
  )
}

#' The period's cases by care line, age and sex, area and institution
#' @keywords internal
#' @noRd
episodic_pv_parts <- function(con, stream_id, resolved) {
  from <- episodic_pv_monday(as.integer(resolved$from))
  to <- episodic_pv_monday(as.integer(resolved$to))
  rows <- episodic_db_get_query(
    con,
    "SELECT part, part_key, SUM(n_cases) AS n, MIN(week_day) AS first_week
       FROM episodic_cache_pathogen_week
      WHERE stream_id = ? AND week_day >= ? AND week_day <= ?
      GROUP BY part, part_key",
    params = list(as.integer(stream_id), as.integer(from), as.integer(to))
  )
  earlier <- episodic_db_get_query(
    con,
    "SELECT part_key, SUM(n_cases) AS n
       FROM episodic_cache_pathogen_week
      WHERE stream_id = ? AND part = 'age_sex' AND week_day < ?
      GROUP BY part_key",
    params = list(as.integer(stream_id), as.integer(from))
  )
  of <- function(part) {
    x <- rows[rows$part == part, c("part_key", "n"), drop = FALSE]
    x$n <- as.integer(x$n)
    x[order(-x$n, x$part_key), , drop = FALSE]
  }
  ages <- function(x) {
    band <- sub(":.*$", "", x$part_key)
    sex <- sub("^.*:", "", x$part_key)
    list(band = band, sex = sex, n = as.integer(x$n))
  }
  a <- ages(of("age_sex"))
  e <- ages(earlier)
  share60 <- function(z) {
    known <- z$band != "NA"
    total <- sum(z$n[known])
    if (total == 0) NA_real_ else sum(z$n[known & z$band %in% c("60", "80")]) / total * 100
  }
  bands <- c("0", "20", "40", "60", "80")
  pyramid <- data.frame(
    band = c("0-19", "20-39", "40-59", "60-79", "80+"),
    m = vapply(bands, function(b) sum(a$n[a$band == b & a$sex == "M"]), integer(1)),
    v = vapply(bands, function(b) sum(a$n[a$band == b & a$sex == "F"]), integer(1)),
    stringsAsFactors = FALSE
  )
  list(
    care_line = of("care_line"),
    area = of("area"),
    institution = of("institution"),
    pyramid = pyramid,
    n_male = sum(a$n[a$sex == "M"]),
    n_female = sum(a$n[a$sex == "F"]),
    share60 = share60(a),
    share60_before = if (sum(e$n[e$band != "NA"]) >= 20) share60(e) else NA_real_,
    n_age_known = sum(a$n[a$band != "NA"])
  )
}

#' This season against the earlier ones, in the shape the Epidemics
#' screen's "Against earlier seasons" tab draws
#'
#' The thresholds are those of the current season; the typical season,
#' its curve included, is the one the run's MEM fit stored.
#' @keywords internal
#' @noRd
episodic_pv_seasons <- function(con, p, history, mem, asof) {
  anchor_week <- as.integer(p$anchor_week)
  current <- episodic_app_resolve_period("season_current", asof = asof, anchor_week = anchor_week)
  overlay <- tryCatch(
    episodic_app_pathogen_overlay(history, current, seasonal = TRUE, asof = asof, anchor_week = anchor_week),
    error = function(e) NULL
  )
  if (is.null(overlay)) {
    return(NULL)
  }
  thresholds <- if (!is.na(p$pre_epidemic_threshold)) {
    list(
      pre_epidemic = p$pre_epidemic_threshold,
      post_epidemic = p$post_epidemic_threshold,
      intensity = if (!is.na(p$intensity_medium)) c(medium = p$intensity_medium, high = p$intensity_high, very_high = p$intensity_very_high),
      seasons_used = strsplit(p$seasons_used %||% "", ", ", fixed = TRUE)[[1]]
    )
  }
  bounds <- episodic_mem_season_bounds(p$season_label %||% current$season, anchor_week)
  season_weeks <- if (!is.null(bounds)) {
    mondays <- seq(as.integer(bounds$start), as.integer(episodic_last_complete_week_start(asof)), by = 7L)
    data.frame(week_start = as.Date(mondays, origin = "1970-01-01"))
  } else {
    data.frame(week_start = as.Date(character(0)))
  }
  typical <- NULL
  stored <- episodic_db_get_query(
    con,
    "SELECT result FROM episodic_detector_cache WHERE stream_id = ? AND detector = 'mem'",
    params = list(as.integer(p$stream_id))
  )
  fit <- if (nrow(stored) == 1) episodic_mem_fit_decode(stored$result) else NULL
  tc <- fit$typical
  if (!is.null(tc) && !is.null(bounds) && !is.na(p$typical_onset_week)) {
    k <- length(tc$middle)
    typical <- list(
      curve = data.frame(
        week_start = format(bounds$start + 7L * (seq_len(k) - 1L)),
        middle = as.numeric(tc$middle),
        lower = as.numeric(tc$lower),
        upper = as.numeric(tc$upper)
      ),
      onset_week = as.integer(p$typical_onset_week)
    )
  }
  obj <- list(
    overlay = overlay,
    thresholds = thresholds,
    typical = typical,
    season = if (!is.null(mem$onset_monday)) list(onset_week_start = format(mem$onset_monday)) else NULL
  )
  list(
    seasons = episodic_ev_seasons(obj, season_weeks),
    thresholds = thresholds
  )
}
