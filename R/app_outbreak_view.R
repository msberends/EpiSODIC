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

# What the Outbreaks screen shows of one outbreak, read in one pass.
#
# Everything the main pane and the assessment pane draw comes from
# `episodic_ov_model()`: a plain list of values, worked out once per
# outbreak and per run, so that both panes and every tab read the same
# numbers. It reads the outbreak itself, its cases and detections, and
# the summaries the latest run wrote (see `episodic_view_cache_run()`),
# and never resolves a pathogen's cases itself: that is what made a
# dossier slow on a large instance.

#' Everything the Outbreaks screen shows of one outbreak
#'
#' @param con A database connection.
#' @param cluster_id The outbreak's `cluster_id`.
#' @param open The open outbreaks as `episodic_app_open_clusters()`
#'   returns them, for the rank and the other outbreaks of the same
#'   pathogen; `NULL` reads them.
#' @param lang Session language.
#' @param config The resolved configuration, for the outbreak-end
#'   threshold; `NULL` resolves the instance's own. A detection run passes
#'   its own, so that its notification reads the settings it ran with.
#' @return A list; see the fields set below.
#' @keywords internal
#' @noRd
episodic_ov_model <- function(con,
                              cluster_id,
                              open = NULL,
                              lang = Sys.getenv("EPISODIC_LANGUAGE"),
                              config = NULL) {
  cluster_id <- as.integer(cluster_id)
  head <- episodic_db_get_query(
    con,
    "SELECT c.*, s.level, s.pathogen, s.care_line, s.region_code, s.ward,
            s.institution_id, i.display_name AS institution_name,
            i.institution_type
       FROM episodic_cluster c
       INNER JOIN episodic_stream s ON s.stream_id = c.stream_id
       LEFT JOIN episodic_institution i ON i.institution_id = s.institution_id
      WHERE c.cluster_id = ?",
    params = list(cluster_id)
  )
  if (nrow(head) == 0) {
    stop("No such cluster: ", cluster_id, call. = FALSE)
  }
  head <- episodic_app_filed_cases(con, head[1, ])
  if (is.null(open)) {
    open <- episodic_app_open_clusters(con, lang = lang)
  }
  asof <- episodic_app_data_asof(con)
  pc <- episodic_db_pathogen_config_get(con, head$pathogen)
  cases <- if (identical(head$origin, "manual")) {
    episodic_db_cluster_manual_cases(con, cluster_id)
  } else {
    episodic_db_cluster_cases(con, cluster_id)
  }
  cases <- cases[order(cases$sample_date), , drop = FALSE]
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

  first <- as.Date(head$first_day)
  last <- as.Date(head$last_day)
  dates <- as.Date(cases$sample_date)
  since <- if (length(dates) > 0) as.integer(asof - max(dates)) else NA_integer_
  need <- if (!is.null(pc)) as.integer(pc$case_free_days) else NA_integer_
  ages <- suppressWarnings(as.numeric(cases$age))
  ages <- ages[!is.na(ages)]

  row <- match(cluster_id, open$cluster_id)
  ranked <- open[order(-open$priority_score, open$cluster_id), , drop = FALSE]
  same_pathogen <- open[
    open$pathogen == head$pathogen & open$cluster_id != cluster_id, ,
    drop = FALSE
  ]

  state <- if (is.na(row)) {
    episodic_app_derive_state_for_cluster(con, cluster_id)
  } else {
    open$state[row]
  }

  list(
    id = cluster_id,
    ref = episodic_object_ref(cluster_id, "outbreak", lang = lang),
    stream_id = head$stream_id,
    pathogen = head$pathogen,
    level = head$level,
    care_line = head$care_line,
    ward = head$ward,
    institution_id = head$institution_id,
    institution_name = head$institution_name,
    institution_type = head$institution_type,
    region_code = head$region_code,
    place = episodic_ov_place(head, lang = lang),
    origin = head$origin,
    opened_at = head$opened_at,
    first_day = first,
    last_day = last,
    asof = asof,
    n_cases = as.integer(head$n_cases),
    n_patients = length(unique(stats::na.omit(cases$patient_key))),
    expected = head$expected,
    ratio = head$ratio,
    priority = head$priority_score,
    rank = if (is.na(row)) NA_integer_ else match(cluster_id, ranked$cluster_id),
    n_open = nrow(open),
    state = state,
    changed = isTRUE(as.logical(head$changed_since_assessment)),
    runs_since_detected = as.integer(head$runs_since_detected),
    others = same_pathogen$cluster_id,
    earlier = episodic_ov_earlier(con, head, open),
    running_days = as.integer(last - first) + 1L,
    case_free = list(since = since, need = need),
    ages = ages,
    cases = cases,
    detections = detections,
    detectors = unique(detections$detector),
    incomplete_days = episodic_app_completeness(con, head$stream_id)$incomplete_days,
    pc = pc,
    scope = episodic_ov_scope(con, cluster_id, head),
    # The latest run's estimates. A manual cluster's cases are not this
    # instance's case data, and a closed outbreak is not what its stream
    # is still nowcast for.
    nowcast = if (identical(head$origin, "manual") || identical(state, "closed")) {
      NULL
    } else {
      episodic_db_forecast_latest(con, head$stream_id, "nowcast")
    },
    outbreak_end = episodic_db_cluster_forecast_latest(con, cluster_id, "outbreak_end"),
    outbreak_end_threshold = episodic_outbreak_end_settings(
      if (is.null(config)) episodic_config_resolve() else config
    )$probability_threshold,
    history = episodic_db_get_query(
      con,
      "SELECT month_start, n_pathogen, n_other
         FROM episodic_cache_cluster_place_month
        WHERE cluster_id = ?
        ORDER BY month_start",
      params = list(cluster_id)
    ),
    epidemics = episodic_app_filed_cases(con, episodic_shown_clusters(episodic_db_epidemics_during_for_outbreak(con, cluster_id))),
    linked = episodic_app_filed_cases(con, episodic_db_clusters_linked_to(con, cluster_id)),
    shown_under = if (!is.na(head$suppressed_by)) head$suppressed_by else NA_integer_,
    concentration = episodic_app_concentration(cases),
    has_denominator = episodic_ov_has_denominator(con, head$pathogen)
  )
}

#' Where an outbreak is, in a few words
#' @keywords internal
#' @noRd
episodic_ov_place <- function(head, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (identical(head$level, "pathogen_ward") && !is.na(head$institution_name)) {
    return(paste0(head$institution_name, ", ", head$ward))
  }
  if (!is.na(head$institution_name)) {
    return(head$institution_name)
  }
  episodic_app_format_region(head$region_code)
}

#' Whether any test volumes were ever loaded for a pathogen
#' @keywords internal
#' @noRd
episodic_ov_has_denominator <- function(con, pathogen) {
  n <- episodic_db_get_query(
    con,
    "SELECT COUNT(*) AS n FROM episodic_denominator WHERE pathogen = ?",
    params = list(pathogen)
  )$n
  length(n) == 1 && !is.na(n) && n > 0
}

#' The cases around an outbreak, as the latest run summarised them
#'
#' One row per case of the pathogen in the outbreak's window at its
#' area, with the flags for the narrower scopes, and the dossier each
#' case is in: this outbreak, another outbreak, or none. A case in more
#' than one other outbreak is given the finest of them, since that is
#' the dossier that says the most about where it was.
#'
#' @return A list with `window_from`, `window_to`, `area_code` and
#'   `cases` (a data frame), or `NULL` when the latest run has not
#'   summarised this outbreak (it opened after that run, or is closed).
#' @keywords internal
#' @noRd
episodic_ov_scope <- function(con, cluster_id, head) {
  scope <- episodic_db_get_query(
    con,
    "SELECT window_from, window_to, area_code
       FROM episodic_cache_cluster_scope WHERE cluster_id = ?",
    params = list(cluster_id)
  )
  if (nrow(scope) == 0) {
    return(NULL)
  }
  cases <- episodic_db_get_query(
    con,
    "SELECT sc.case_id, sc.in_ward, sc.in_institution, sc.in_area,
            c.sample_date, c.sex, c.age, c.ward, c.institution_id,
            i.display_name AS institution_name
       FROM episodic_cache_cluster_scope_case sc
       INNER JOIN episodic_case c ON c.case_id = sc.case_id
       LEFT JOIN episodic_institution i ON i.institution_id = c.institution_id
      WHERE sc.cluster_id = ?
      ORDER BY c.sample_date, sc.case_id",
    params = list(cluster_id)
  )
  member <- episodic_db_get_query(
    con,
    "SELECT cc.case_id, cl.cluster_id, cl.suppressed_by, cl.scale,
            sup.scale AS suppressed_by_scale, s.level, s.ward, i.display_name AS institution_name,
            s.region_code, cl.n_cases, cl.first_day, cl.last_day
       FROM episodic_cache_cluster_scope_case sc
       INNER JOIN episodic_cluster_case cc ON cc.case_id = sc.case_id
       INNER JOIN episodic_cluster cl ON cl.cluster_id = cc.cluster_id
       INNER JOIN episodic_stream s ON s.stream_id = cl.stream_id
       LEFT JOIN episodic_institution i ON i.institution_id = s.institution_id
       LEFT JOIN episodic_cluster sup ON sup.cluster_id = cl.suppressed_by
      WHERE sc.cluster_id = ?
        AND cl.merged_into IS NULL",
    params = list(cluster_id)
  )
  member <- episodic_shown_clusters(member)
  if (episodic_single_institution()) {
    # Filed under an epidemic, which has no dossier to refer to here.
    member$suppressed_by[member$suppressed_by_scale %in% "epidemic"] <- NA
  }
  levels <- c(
    "pathogen_ward",
    "pathogen_institution",
    "pathogen_area",
    "pathogen_province",
    "pathogen_region"
  )
  member$depth <- match(member$level, levels)
  own_depth <- match(head$level, levels)
  mine <- member$case_id[member$cluster_id == cluster_id]
  others <- member[member$cluster_id != cluster_id & member$scale == "outbreak", , drop = FALSE]
  others <- others[order(others$depth, others$cluster_id), , drop = FALSE]
  others <- others[!duplicated(others$case_id), , drop = FALSE]
  coarser <- member[member$cluster_id != cluster_id & member$depth > own_depth, , drop = FALSE]

  cases$self <- cases$case_id %in% mine
  cases$other <- others$cluster_id[match(cases$case_id, others$case_id)]
  cases$other[cases$self] <- NA_integer_
  cases$wider <- cases$case_id %in% coarser$case_id
  rest <- member[member$cluster_id != cluster_id, , drop = FALSE]
  by_case <- split(rest$cluster_id, rest$case_id)
  cases$member <- unname(lapply(as.character(cases$case_id), function(id) by_case[[id]] %||% integer(0)))

  list(
    window_from = as.Date(scope$window_from),
    window_to = as.Date(scope$window_to),
    area_code = scope$area_code,
    cases = cases,
    clusters = episodic_app_filed_cases(con, unique(member[member$cluster_id != cluster_id, c(
      "cluster_id",
      "suppressed_by",
      "suppressed_by_scale",
      "scale",
      "level",
      "depth",
      "ward",
      "institution_name",
      "region_code",
      "n_cases",
      "first_day",
      "last_day"
    ), drop = FALSE]))
  )
}

#' Age and sex of an outbreak's cases, in the four bands the Patients card shows
#' @keywords internal
#' @noRd
episodic_ov_patients <- function(cases) {
  age <- suppressWarnings(as.numeric(cases$age))
  band <- cut(age, c(-Inf, 40, 60, 80, Inf), right = FALSE, labels = c("lt40", "40_59", "60_79", "80plus"))
  sex <- ifelse(cases$sex %in% c("M", "F"), cases$sex, "U")
  bands <- rev(levels(band))
  data.frame(
    band = bands,
    male = vapply(bands, function(b) sum(band == b & sex == "M", na.rm = TRUE), integer(1)),
    female = vapply(bands, function(b) sum(band == b & sex == "F", na.rm = TRUE), integer(1)),
    other = vapply(bands, function(b) sum(band == b & sex == "U", na.rm = TRUE), integer(1)),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

#' The closed outbreaks of the same stream before this one
#'
#' Same pathogen, same place, same lattice level: the stream's earlier
#' clusters that ended before this one began and are no longer open. A
#' cluster merged into another, or suppressed under one, is left out, as
#' it was never an outbreak of its own. Each carries its latest verdict,
#' if anyone gave one (a season declaration is not one).
#'
#' @param con A [DBI::DBIConnection-class].
#' @param head The outbreak's own cluster row, joined to its stream.
#' @param open `episodic_app_open_clusters()`'s output.
#' @return A data frame of `cluster_id`, `first_day`, `last_day`,
#'   `n_cases` and `verdict` (`NA` without one), most recent first;
#'   zero rows when there are none.
#' @keywords internal
#' @noRd
episodic_ov_earlier <- function(con, head, open) {
  rows <- episodic_db_get_query(
    con,
    "SELECT cluster_id, first_day, last_day, n_cases
       FROM episodic_cluster
      WHERE stream_id = ? AND cluster_id <> ? AND last_day < ?
        AND merged_into IS NULL AND suppressed_by IS NULL
        AND scale = 'outbreak'
      ORDER BY last_day DESC, cluster_id DESC",
    params = list(head$stream_id, head$cluster_id, head$first_day)
  )
  rows <- episodic_app_filed_cases(con, rows[!rows$cluster_id %in% open$cluster_id, , drop = FALSE])
  rows$verdict <- rep(NA_character_, nrow(rows))
  if (nrow(rows) == 0) {
    return(rows)
  }
  events <- episodic_db_assessment_events_batch(con, rows$cluster_id)
  events <- events[!is.na(events$verdict) & !events$verdict %in% episodic_ev_declarations, , drop = FALSE]
  if (nrow(events) > 0) {
    latest <- events[!duplicated(events$cluster_id, fromLast = TRUE), , drop = FALSE]
    rows$verdict <- latest$verdict[match(rows$cluster_id, latest$cluster_id)]
  }
  rows
}
