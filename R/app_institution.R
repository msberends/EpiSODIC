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

# The Institutions screen: what one hospital, care home or general
# practice has had, against the institutions of its own kind. Read from
# three places only: the institution table, the outbreak clusters whose
# stream belongs to an institution (a few thousand rows at most, read in
# one query), and the positives per institution, pathogen and month that
# every run writes into `episodic_cache_institution_month`. Nothing here
# reads the case table.
#
# Nothing on this screen is assessed. Its verdicts are the ones recorded
# in each outbreak's own dossier, and its headline states counts and
# comparisons only, never a cause or a judgement.

#' The order the rail's groups are listed in when nothing else decides it
#' @keywords internal
#' @noRd
episodic_in_types <- c("hospital", "ltc_institution", "gp_municipality", "ooh_service", "other")

#' Every outbreak whose stream belongs to an institution
#'
#' Ward (L1) and institution (L2) outbreaks, not merged away, each with
#' whether it is still open, decided on the rule
#' `episodic_db_clusters_not_closed()` applies. An outbreak suppressed by
#' another outbreak of the same institution is left out, so that one
#' event seen on a ward and in the whole institution is counted once; one
#' suppressed by an area or regional signal is kept, since that one does
#' not belong to the institution.
#'
#' @param con A [DBI::DBIConnection-class].
#' @return A data frame: `cluster_id`, `first_day`, `last_day`, `n_cases`,
#'   `level`, `pathogen`, `institution_id`, `ward`, `is_open` (logical).
#' @keywords internal
#' @noRd
episodic_db_institution_outbreaks <- function(con) {
  rows <- episodic_db_get_query(
    con,
    "SELECT c.cluster_id, c.first_day, c.last_day, c.n_cases, c.suppressed_by,
            s.level, s.pathogen, s.institution_id, s.ward,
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
      WHERE c.merged_into IS NULL
        AND c.scale = 'outbreak'
        AND s.institution_id IS NOT NULL"
  )
  if (nrow(rows) == 0) {
    rows$is_open <- logical(0)
    return(rows[, setdiff(names(rows), "suppressed_by"), drop = FALSE])
  }
  rows$cluster_id <- as.integer(rows$cluster_id)
  rows$institution_id <- as.integer(rows$institution_id)
  rows <- episodic_app_filed_cases(con, rows)
  rows$first_day <- as.Date(substr(rows$first_day, 1, 10))
  rows$last_day <- as.Date(substr(rows$last_day, 1, 10))
  rows$is_open <- as.integer(rows$is_open) == 1L
  suppressor_inst <- rows$institution_id[match(rows$suppressed_by, rows$cluster_id)]
  same_place <- !is.na(suppressor_inst) & suppressor_inst == rows$institution_id
  rows <- rows[!same_place, setdiff(names(rows), "suppressed_by"), drop = FALSE]
  rows[order(rows$first_day, rows$cluster_id, decreasing = TRUE), , drop = FALSE]
}

#' Positives per institution, pathogen and month, as the last run counted them
#' @param con A [DBI::DBIConnection-class].
#' @param institution_id One institution, or `NULL` for all of them.
#' @return A data frame: `institution_id`, `pathogen`, `month` (the first
#'   day of the month, a `Date`), `n_cases`. Empty when no run has
#'   written the table yet.
#' @keywords internal
#' @noRd
episodic_db_institution_months <- function(con, institution_id = NULL) {
  rows <- if (is.null(institution_id)) {
    episodic_db_get_query(
      con,
      "SELECT institution_id, pathogen, month_start, n_cases FROM episodic_cache_institution_month"
    )
  } else {
    episodic_db_get_query(
      con,
      "SELECT institution_id, pathogen, month_start, n_cases
         FROM episodic_cache_institution_month WHERE institution_id = ?",
      params = list(as.integer(institution_id))
    )
  }
  if (nrow(rows) == 0) {
    return(data.frame(
      institution_id = integer(0),
      pathogen = character(0),
      month = as.Date(character(0)),
      n_cases = integer(0),
      stringsAsFactors = FALSE
    ))
  }
  data.frame(
    institution_id = as.integer(rows$institution_id),
    pathogen = as.character(rows$pathogen),
    month = as.Date(paste0(rows$month_start, "-01")),
    n_cases = as.integer(rows$n_cases),
    stringsAsFactors = FALSE
  )
}

#' The twelve complete months before the data's date, and the two years before them
#'
#' Positives are compared over complete months only: the month the data
#' is current in is partial, and set against whole months it would read
#' as a fall every time.
#' @param asof The date the data is current as of.
#' @return A list of three `c(from, to)` month pairs (first days of
#'   months), newest first.
#' @keywords internal
#' @noRd
episodic_in_year_windows <- function(asof) {
  this_month <- episodic_view_month_start(as.Date(asof))
  ends <- seq(this_month, by = "-1 month", length.out = 2)[2]
  lapply(0:2, function(k) {
    to <- seq(ends, by = "-1 year", length.out = k + 1)[k + 1]
    from <- seq(to, by = "-11 months", length.out = 2)[2]
    c(from, to)
  })
}

#' Everything the Institutions screen's rail lists
#'
#' Read once per database change and shared by the rail and the selected
#' institution's panes.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param asof The date the data is current as of
#'   (`episodic_app_data_asof()`).
#' @return A list: `institutions` (one row per active institution, with
#'   `n_open`, `n_12m`, `n_total`, `n_type` and `spark`, its positives in
#'   each of the last twelve complete months), `outbreaks`
#'   (`episodic_db_institution_outbreaks()`), `since` (the first case or
#'   the first outbreak, whichever is earlier), `asof`.
#' @keywords internal
#' @noRd
episodic_app_institutions <- function(con, asof = episodic_app_data_asof(con)) {
  asof <- as.Date(asof)
  inst <- episodic_db_get_query(
    con,
    "SELECT institution_id, display_name, institution_type, care_line,
            municipality, pc, n_beds, is_monitored
       FROM episodic_institution WHERE is_active = 1"
  )
  inst$institution_id <- as.integer(inst$institution_id)
  outbreaks <- episodic_db_institution_outbreaks(con)
  year_ago <- asof - 365
  count_by <- function(keep) {
    tab <- table(factor(outbreaks$institution_id[keep], levels = inst$institution_id))
    as.integer(tab)
  }
  inst$n_open <- count_by(outbreaks$is_open)
  inst$n_12m <- count_by(outbreaks$last_day >= year_ago)
  inst$n_total <- count_by(rep(TRUE, nrow(outbreaks)))
  inst$n_type <- as.integer(table(inst$institution_type)[inst$institution_type])

  months <- episodic_db_institution_months(con)
  window <- episodic_in_year_windows(asof)[[1]]
  steps <- seq(window[1], window[2], by = "1 month")
  recent <- months[months$month >= window[1] & months$month <= window[2], , drop = FALSE]
  inst$spark <- lapply(inst$institution_id, function(id) {
    of <- recent[recent$institution_id == id, , drop = FALSE]
    vapply(steps, function(m) sum(of$n_cases[of$month == m]), numeric(1))
  })

  since <- episodic_db_get_query(con, "SELECT MIN(sample_date) AS d FROM episodic_case")$d
  since <- if (length(since) == 1 && !is.na(since)) as.Date(substr(since, 1, 10)) else as.Date(NA)
  # The whole history starts at the first case or the first outbreak,
  # whichever is earlier: a manual outbreak carries no cases of this
  # instance and can predate every case it holds.
  if (nrow(outbreaks) > 0) {
    since <- min(c(since, outbreaks$first_day), na.rm = TRUE)
  }
  list(
    institutions = inst,
    outbreaks = outbreaks,
    since = since,
    asof = asof
  )
}

#' The institution a screen opens on: the most open outbreaks, then the most in a year
#' @keywords internal
#' @noRd
episodic_in_default <- function(data) {
  inst <- data$institutions
  if (nrow(inst) == 0) {
    return(NULL)
  }
  o <- order(-inst$n_open, -inst$n_12m, -inst$n_total, inst$display_name)
  inst$institution_id[o[1]]
}

#' The period the selected institution is shown over
#'
#' @param period `"12m"`, `"all"` or `"custom"`.
#' @param range For `"custom"`, a list with `from` and `to`.
#' @param data `episodic_app_institutions()`'s result.
#' @return A list with `kind`, `from` and `to` (`Date`s).
#' @keywords internal
#' @noRd
episodic_in_period <- function(period, range, data) {
  asof <- data$asof
  if (identical(period, "12m")) {
    return(list(kind = "12m", from = asof - 365, to = asof))
  }
  if (identical(period, "custom") && !is.null(range)) {
    from <- suppressWarnings(as.Date(range$from))
    to <- suppressWarnings(as.Date(range$to))
    if (length(from) == 1 && length(to) == 1 && !is.na(from) && !is.na(to) && from <= to) {
      return(list(kind = "custom", from = from, to = to))
    }
  }
  from <- if (is.na(data$since)) as.Date(NA) else data$since
  list(kind = "all", from = from, to = asof)
}

#' What the Institutions screen shows of one institution
#'
#' @param con A [DBI::DBIConnection-class].
#' @param institution_id The institution.
#' @param data `episodic_app_institutions()`'s result.
#' @param period `episodic_in_period()`'s result.
#' @param lang Session language.
#' @return A list, the model `episodic_ui_in_main()` and
#'   `episodic_ui_in_side()` draw from, or `NULL` for an institution that
#'   is not active.
#' @keywords internal
#' @noRd
episodic_in_model <- function(con, institution_id, data, period, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  inst <- data$institutions
  row <- inst[inst$institution_id == institution_id, , drop = FALSE]
  if (nrow(row) != 1) {
    return(NULL)
  }
  asof <- data$asof
  all_here <- data$outbreaks[data$outbreaks$institution_id == institution_id, , drop = FALSE]
  from <- if (is.na(period$from)) as.Date(-Inf) else period$from
  here <- all_here[all_here$last_day >= from & all_here$first_day <= period$to, , drop = FALSE]

  # The latest verdict each outbreak was given, with its rationale and
  # who recorded it: the same rule as the Performance screen, the last
  # event carrying a verdict.
  events <- episodic_db_assessment_events_batch(con, all_here$cluster_id)
  events <- events[!is.na(events$verdict), , drop = FALSE]
  events <- events[!duplicated(events$cluster_id, fromLast = TRUE), , drop = FALSE]
  users <- if (nrow(events) > 0) {
    episodic_db_get_query_in(
      con,
      "SELECT user_id, full_name FROM episodic_app_user WHERE user_id IN (%s)",
      unique(events$user_id)
    )
  } else {
    data.frame(user_id = integer(0), full_name = character(0))
  }
  at <- match(all_here$cluster_id, events$cluster_id)
  all_here$verdict <- events$verdict[at]
  all_here$rationale <- events$rationale[at]
  all_here$assessor <- users$full_name[match(events$user_id[at], users$user_id)]
  here <- all_here[all_here$cluster_id %in% here$cluster_id, , drop = FALSE]

  # Institutions of the same kind, by their outbreaks over the past
  # twelve months, this one included.
  peers <- inst[inst$institution_type == row$institution_type, , drop = FALSE]

  months <- episodic_db_institution_months(con, institution_id)
  in_period <- months[months$month >= episodic_view_month_start(from) & months$month <= period$to, , drop = FALSE]
  by_pathogen <- if (nrow(in_period) > 0) {
    agg <- stats::aggregate(list(n = in_period$n_cases), by = list(pathogen = in_period$pathogen), FUN = sum)
    agg[order(-agg$n, agg$pathogen), , drop = FALSE]
  } else {
    data.frame(pathogen = character(0), n = integer(0))
  }
  years <- vapply(episodic_in_year_windows(asof), function(w) {
    sum(months$n_cases[months$month >= w[1] & months$month <= w[2]])
  }, numeric(1))

  # Signals of the same pathogens open anywhere else, newest first: what
  # an assessor looking at this institution would want to know is
  # going on around it. Only pathogens it has had an outbreak of.
  pathogens_here <- unique(all_here$pathogen)
  elsewhere <- episodic_in_open_elsewhere(con, pathogens_here, institution_id, lang = lang)

  streams <- episodic_db_get_query(
    con,
    "SELECT level, pathogen_id FROM episodic_stream WHERE institution_id = ?",
    params = list(as.integer(institution_id))
  )

  list(
    institution = row,
    asof = asof,
    since = data$since,
    period = period,
    outbreaks = here,
    all_outbreaks = all_here,
    open = all_here[all_here$is_open, , drop = FALSE],
    n_12m = row$n_12m,
    peers = data.frame(
      institution_id = peers$institution_id,
      display_name = peers$display_name,
      n_12m = peers$n_12m,
      stringsAsFactors = FALSE
    ),
    positives = by_pathogen,
    positives_months = in_period,
    positives_years = years,
    positives_from = if (nrow(months) > 0) min(months$month) else as.Date(NA),
    elsewhere = elsewhere,
    n_stream_pathogens = length(unique(streams$pathogen_id)),
    has_ward_streams = any(streams$level == "pathogen_ward")
  )
}

#' Open signals of some pathogens outside one institution
#' @keywords internal
#' @noRd
episodic_in_open_elsewhere <- function(con, pathogens, institution_id, lang = Sys.getenv("EPISODIC_LANGUAGE"), n = 5L) {
  empty <- data.frame(
    cluster_id = integer(0), scale = character(0), pathogen = character(0),
    place = character(0), first_day = as.Date(character(0))
  )
  if (length(pathogens) == 0) {
    return(empty)
  }
  open <- rbind(
    episodic_db_clusters_not_closed(con, "outbreak")[, c("cluster_id", "stream_id", "first_day", "scale")],
    episodic_db_clusters_not_closed(con, "epidemic")[, c("cluster_id", "stream_id", "first_day", "scale")]
  )
  open <- episodic_shown_clusters(open)
  if (nrow(open) == 0) {
    return(empty)
  }
  streams <- episodic_db_get_query_in(
    con,
    "SELECT s.stream_id, s.level, s.pathogen, s.institution_id, s.ward, s.region_code,
            i.display_name AS institution_name
       FROM episodic_stream s
       LEFT JOIN episodic_institution i ON i.institution_id = s.institution_id
      WHERE s.stream_id IN (%s)",
    open$stream_id
  )
  open <- merge(open, streams, by = "stream_id")
  keep <- open$pathogen %in% pathogens &
    (is.na(open$institution_id) | open$institution_id != institution_id)
  open <- open[keep, , drop = FALSE]
  if (nrow(open) == 0) {
    return(empty)
  }
  open$first_day <- as.Date(substr(open$first_day, 1, 10))
  open <- open[order(open$first_day, decreasing = TRUE), , drop = FALSE]
  open <- utils::head(open, n)
  open$place <- vapply(seq_len(nrow(open)), function(i) {
    episodic_ov_place(open[i, , drop = FALSE], lang = lang)
  }, character(1))
  open$cluster_id <- as.integer(open$cluster_id)
  open[, c("cluster_id", "scale", "pathogen", "place", "first_day", "level")]
}

#' The headline of the Institutions screen
#'
#' Built from fixed sentences, each written only when its condition
#' holds, as the Pathogens screen's headline is:
#'
#' 1. The open outbreaks: none, one (with its pathogen and first day), or
#'    how many, each by its reference.
#' 2. The outbreaks of the past twelve months against the institutions of
#'    the same kind, when there are at least three of them: the most of
#'    them, as many as the most, or the median across them.
#'
#' It says nothing about why, and never calls an outbreak confirmed
#' unless its dossier records that verdict.
#'
#' @param m `episodic_in_model()`'s result.
#' @param lang Session language.
#' @return A list of two `shiny::tags` fragments: `open` and `peers`
#'   (`NULL` when there are too few institutions to compare with).
#' @keywords internal
#' @noRd
episodic_in_headline <- function(m, lang) {
  open <- m$open
  ref <- function(i) {
    episodic_ui_cluster_link(
      episodic_object_ref(open$cluster_id[i], "outbreak", lang = lang),
      open$cluster_id[i],
      lang = lang
    )
  }
  first <- if (nrow(open) == 0) {
    episodic_tr("in.headline.open_none", lang = lang)
  } else if (nrow(open) == 1) {
    episodic_tr_html(
      "in.headline.open_one",
      html = list(
        ref = as.character(ref(1)),
        pathogen = episodic_ui_italicise_taxon(episodic_ov_short_name(open$pathogen[1], lang = lang), lang = lang)
      ),
      day = episodic_ov_day(open$first_day[1], lang = lang),
      lang = lang
    )
  } else {
    refs <- vapply(seq_len(nrow(open)), function(i) {
      paste0(as.character(ref(i)), " ", episodic_ui_italicise_taxon(episodic_ov_short_name(open$pathogen[i], lang = lang), lang = lang))
    }, character(1))
    episodic_tr_html(
      "in.headline.open_many",
      html = list(refs = paste(refs, collapse = ", ")),
      n = nrow(open),
      lang = lang
    )
  }

  peers <- m$peers
  second <- NULL
  if (nrow(peers) >= 3) {
    type <- m$institution$institution_type
    kind <- episodic_tr(paste0("in.type_plural.", type), lang = lang)
    others <- peers$n_12m[peers$institution_id != m$institution$institution_id]
    n <- m$n_12m
    key <- if (n > 0 && n > max(others)) {
      "in.headline.peers_most"
    } else if (n > 0 && n == max(others)) {
      "in.headline.peers_tied"
    } else {
      "in.headline.peers_median"
    }
    second <- episodic_tr(
      key,
      count = episodic_ov_count(n, "outbreak", lang = lang),
      total = nrow(peers),
      kind = kind,
      median = episodic_format_number(stats::median(peers$n_12m), lang = lang),
      lang = lang
    )
  }
  list(open = first, peers = second)
}
