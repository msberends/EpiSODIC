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

#' Rewrite the dashboard summaries for this run's open outbreaks
#'
#' The last step of a detection run, inside its transaction: empties the
#' `episodic_cache_*` tables (schema.sql, 5.11d) and fills them for
#' every outbreak and epidemic the run leaves open, so the dashboard reads a few
#' hundred rows for a dossier instead of the whole history of its
#' pathogen. Every pathogen with an open outbreak is read once, here,
#' rather than once per dossier opened.
#'
#' What it writes, per open outbreak:
#' - the age profile of its stream's pathogen, over the cases of that
#'   pathogen in no cluster of the stream (the background the dossier's
#'   Patients card compares against);
#' - every case of its pathogen from `episodic_view_scope_weeks` weeks
#'   before its first case up to the run date on its ward, in its
#'   institution and in its area, flagged per scope, with the area most
#'   of its own cases live in;
#' - per month over the five years before the run, the cases at its
#'   place (its institution, or its area for an area outbreak), of its
#'   pathogen and of all others.
#'
#' And for every institution, whether or not it has an open outbreak,
#' its positives per pathogen and month over the same five years
#' (`episodic_view_cache_institutions()`), for the Institutions screen;
#' and for every pathogen, its cases per day, per week by care line, age
#' and sex, area and institution, and its MEM status
#' (`episodic_view_cache_pathogens()`), for the Pathogens screen.
#'
#' @param con A [DBI::DBIConnection-class], inside the run's transaction.
#' @param run_id The run writing them.
#' @param run_date The run's date.
#' @param geography The run's geography, from `episodic_geography_config()`.
#' @param config The run's resolved configuration, for MEM.
#' @return Invisibly, the counts summarised: a named integer vector of
#'   `outbreaks`, `epidemics`, `pathogens` and `institution_months`.
#' @keywords internal
#' @noRd
episodic_view_cache_run <- function(con,
                                    run_id,
                                    run_date,
                                    geography = episodic_geography_config(),
                                    config = episodic_config_resolve()) {
  run_date <- as.Date(run_date)
  for (table in episodic_view_cache_tables) {
    episodic_db_execute(con, paste0("DELETE FROM ", table))
  }
  # Before the epidemics: an epidemic on a region stream finds that
  # stream's day counts already written.
  n_pathogens <- episodic_view_cache_pathogens(con, run_id, run_date, geography, config)
  n_epidemics <- episodic_view_cache_epidemics(con, run_id, geography)
  n_months <- episodic_view_cache_institutions(con, run_id, run_date)
  n_outbreaks <- episodic_view_cache_outbreaks(con, run_id, run_date, geography)
  episodic_trace(
    "Dashboard summaries: ",
    episodic_trace_n(n_outbreaks, "open outbreak"),
    ", ",
    episodic_trace_n(n_epidemics, "open epidemic"),
    ", ",
    episodic_trace_n(n_pathogens, "pathogen"),
    ", ",
    episodic_trace_n(n_months, "institution month")
  )
  invisible(c(
    outbreaks = as.integer(n_outbreaks),
    epidemics = as.integer(n_epidemics),
    pathogens = as.integer(n_pathogens),
    institution_months = as.integer(n_months)
  ))
}

#' Write the summaries of every open outbreak
#'
#' The part of `episodic_view_cache_run()` described there for each
#' open outbreak.
#'
#' @inheritParams episodic_view_cache_run
#' @return The number of open outbreaks summarised, invisibly.
#' @keywords internal
#' @noRd
episodic_view_cache_outbreaks <- function(con, run_id, run_date, geography) {
  open <- episodic_db_clusters_not_closed(con, "outbreak")
  if (nrow(open) == 0) {
    return(invisible(0L))
  }
  streams <- episodic_db_get_query_in(
    con,
    "SELECT stream_id, level, pathogen_id, institution_id, ward, region_code
       FROM episodic_stream WHERE stream_id IN (%s)",
    open$stream_id
  )
  open <- merge(open[, c("cluster_id", "stream_id", "first_day")], streams, by = "stream_id")
  members <- episodic_db_get_query_in(
    con,
    "SELECT cc.cluster_id, cc.case_id, cl.stream_id
       FROM episodic_cluster_case cc
       JOIN episodic_cluster cl ON cl.cluster_id = cc.cluster_id
      WHERE cl.stream_id IN (%s)",
    open$stream_id
  )
  place_from <- episodic_view_month_start(seq(run_date, by = "-5 years", length.out = 2)[2])
  # Not before the first case the database holds: a month before the data
  # begin is a month nobody counted, not one without cases, and written
  # as zero it would widen the chart and count into "the months before
  # this outbreak".
  first_case <- episodic_db_get_query(con, "SELECT MIN(sample_date) AS d FROM episodic_case")$d
  first_case <- if (length(first_case) == 1 && !is.na(first_case)) as.Date(substr(first_case, 1, 10)) else as.Date(NA)
  if (!is.na(first_case)) {
    place_from <- max(place_from, episodic_view_month_start(first_case))
  }

  for (pathogen_id in unique(open$pathogen_id)) {
    cases <- episodic_db_cases_of_pathogen(
      con,
      pathogen_id,
      columns = c("institution_id", "ward", "pc", "age")
    )
    cases <- cases[!duplicated(cases$case_id), , drop = FALSE]
    cases$sample_date <- as.Date(cases$sample_date)
    cases$area_code <- episodic_case_region_code(cases, "pathogen_area", geography)
    of_pathogen <- open[open$pathogen_id == pathogen_id, , drop = FALSE]

    for (stream_id in unique(of_pathogen$stream_id)) {
      in_stream <- members$case_id[members$stream_id == stream_id]
      ages <- cases$age[!cases$case_id %in% in_stream & !is.na(cases$age)]
      episodic_view_cache_write_ages(con, run_id, stream_id, ages)
    }
    for (i in seq_len(nrow(of_pathogen))) {
      episodic_view_cache_write_cluster(
        con, run_id, run_date, of_pathogen[i, , drop = FALSE], cases,
        own_ids = members$case_id[members$cluster_id == of_pathogen$cluster_id[i]],
        place_from = place_from,
        geography = geography
      )
    }
  }
  invisible(nrow(open))
}

#' Write the day counts of every stream with an open epidemic
#'
#' An epidemic's panels read its stream's whole history, for the curve's
#' lead-in, the earlier seasons and Rt, and use nothing of it but the
#' dates and the run that first saw each case. Read here once per stream,
#' under the run's geography, and kept as cases per day and run; with the geography it was read under and the number
#' of the epidemic's own cases it did not hold, which is what the
#' dashboard checks the history against.
#'
#' @inheritParams episodic_view_cache_run
#' @return The number of open epidemics summarised, invisibly.
#' @keywords internal
#' @noRd
episodic_view_cache_epidemics <- function(con, run_id, geography) {
  open <- episodic_db_clusters_not_closed(con, "epidemic")
  if (nrow(open) == 0) {
    return(invisible(0L))
  }
  own <- episodic_db_get_query_in(
    con,
    "SELECT cluster_id, case_id FROM episodic_cluster_case WHERE cluster_id IN (%s)",
    open$cluster_id
  )
  written <- episodic_db_get_query(con, "SELECT DISTINCT stream_id FROM episodic_cache_stream_day")$stream_id
  for (stream_id in unique(open$stream_id)) {
    history <- episodic_db_cases_for_stream_id(
      con,
      stream_id,
      columns = c("case_id", "sample_date", "first_seen_run"),
      geography = geography
    )
    days <- data.frame(
      sample_day = as.integer(as.Date(history$sample_date)),
      first_seen_run = as.integer(history$first_seen_run)
    )
    days <- days[!is.na(days$sample_day) & !is.na(days$first_seen_run), , drop = FALSE]
    if (nrow(days) > 0 && !stream_id %in% written) {
      counts <- stats::aggregate(
        list(n_cases = rep(1L, nrow(days))),
        by = days,
        FUN = length
      )
      episodic_db_write_many(
        con,
        table = "episodic_cache_stream_day",
        cols = c("stream_id", "run_id", "sample_day", "first_seen_run", "n_cases"),
        values = list(
          stream_id = rep(as.integer(stream_id), nrow(counts)),
          run_id = rep(as.integer(run_id), nrow(counts)),
          sample_day = as.integer(counts$sample_day),
          first_seen_run = as.integer(counts$first_seen_run),
          n_cases = as.integer(counts$n_cases)
        )
      )
    }
    of_stream <- open$cluster_id[open$stream_id == stream_id]
    k <- length(of_stream)
    episodic_db_write_many(
      con,
      table = "episodic_cache_epidemic",
      cols = c(
        "cluster_id", "run_id", "stream_id", "region_code",
        "area_code_prefix", "area_pc_characters", "n_missing"
      ),
      values = list(
        cluster_id = as.integer(of_stream),
        run_id = rep(as.integer(run_id), k),
        stream_id = rep(as.integer(stream_id), k),
        region_code = rep(geography$region_code, k),
        area_code_prefix = rep(geography$area_code_prefix, k),
        area_pc_characters = rep(as.integer(geography$area_pc_characters), k),
        n_missing = vapply(of_stream, function(id) {
          sum(!own$case_id[own$cluster_id == id] %in% history$case_id)
        }, integer(1))
      )
    )
  }
  invisible(nrow(open))
}

#' Write every pathogen's summaries for the Pathogens screen
#'
#' One pass over each pathogen's region (L5) stream, the pathogen across
#' the whole catchment as the run counts it, with its family, markers and
#' geography: its cases per day and per run that first saw them
#' (`episodic_cache_stream_day`, the whole history, for the curve, MEM
#' and Rt), its cases per ISO week over six years by care line, by age
#' band and sex, by area and by institution
#' (`episodic_cache_pathogen_week`, for any period the screen offers),
#' and one row with its MEM status as of the last complete week
#' (`episodic_cache_pathogen`). The MEM fit is the one the run's
#' detector stored when its input is unchanged; otherwise it is fitted
#' here and not stored, so this never changes what the detector reuses.
#'
#' @inheritParams episodic_view_cache_run
#' @return The number of pathogens summarised, invisibly.
#' @keywords internal
#' @noRd
episodic_view_cache_pathogens <- function(con, run_id, run_date, geography, config) {
  streams <- episodic_db_get_query(
    con,
    "SELECT stream_id, pathogen, pathogen_id FROM episodic_stream WHERE level = 'pathogen_region'"
  )
  if (nrow(streams) == 0) {
    return(invisible(0L))
  }
  pathogen_config <- episodic_db_pathogen_config(con)
  cached <- episodic_db_detector_cache(con, "mem")
  mem_on <- episodic_detector_enabled(config, "mem")
  has_mem <- requireNamespace("mem", quietly = TRUE)
  week_from <- as.integer(run_date - 6L * 364L)
  rows <- vector("list", nrow(streams))
  for (i in seq_len(nrow(streams))) {
    stream_id <- streams$stream_id[i]
    history <- episodic_db_cases_for_stream_id(
      con,
      stream_id,
      columns = c("case_id", "sample_date", "first_seen_run", "care_line", "age", "sex", "pc", "institution_id"),
      geography = geography
    )
    history <- history[!duplicated(history$case_id), , drop = FALSE]
    history$sample_date <- as.Date(history$sample_date)
    history <- history[!is.na(history$sample_date), , drop = FALSE]
    # The days are kept whole, as for an open epidemic's stream, which
    # reads the same rows; what the screen counts stops at the run date.
    all_day <- as.integer(history$sample_date)
    all_first_seen <- as.integer(history$first_seen_run)
    history <- history[history$sample_date <= run_date, , drop = FALSE]
    n <- nrow(history)
    day <- as.integer(history$sample_date)
    if (length(all_day) > 0) {
      ok <- !is.na(all_first_seen)
      key <- paste(all_day[ok], all_first_seen[ok])
      counts <- table(key)
      parts <- do.call(rbind, strsplit(names(counts), " ", fixed = TRUE))
      episodic_db_write_many(
        con,
        table = "episodic_cache_stream_day",
        cols = c("stream_id", "run_id", "sample_day", "first_seen_run", "n_cases"),
        values = list(
          stream_id = rep(as.integer(stream_id), length(counts)),
          run_id = rep(as.integer(run_id), length(counts)),
          sample_day = as.integer(parts[, 1]),
          first_seen_run = as.integer(parts[, 2]),
          n_cases = as.integer(counts)
        )
      )
      recent <- day >= week_from
      if (any(recent)) {
        r <- history[recent, , drop = FALSE]
        monday <- day[recent] - (as.integer(format(r$sample_date, "%u")) - 1L)
        age <- suppressWarnings(as.numeric(r$age))
        band <- ifelse(is.na(age), "NA", as.character(pmin(80L, 20L * (as.integer(age) %/% 20L))))
        sex <- ifelse(is.na(r$sex) | !nzchar(r$sex), "U", as.character(r$sex))
        area <- episodic_case_region_code(r, "pathogen_area", geography)
        long <- data.frame(
          week_day = rep(monday, 4),
          part = rep(c("care_line", "age_sex", "area", "institution"), each = nrow(r)),
          part_key = c(
            ifelse(is.na(r$care_line) | !nzchar(r$care_line), "unknown", as.character(r$care_line)),
            paste0(band, ":", sex),
            as.character(area),
            as.character(r$institution_id)
          ),
          stringsAsFactors = FALSE
        )
        long <- long[!is.na(long$part_key) & long$part_key != "NA", , drop = FALSE]
        key <- paste(long$week_day, long$part, long$part_key, sep = "\u0001")
        counts <- table(key)
        parts <- do.call(rbind, strsplit(names(counts), "\u0001", fixed = TRUE))
        episodic_db_write_many(
          con,
          table = "episodic_cache_pathogen_week",
          cols = c("stream_id", "run_id", "week_day", "part", "part_key", "n_cases"),
          values = list(
            stream_id = rep(as.integer(stream_id), length(counts)),
            run_id = rep(as.integer(run_id), length(counts)),
            week_day = as.integer(parts[, 1]),
            part = parts[, 2],
            part_key = parts[, 3],
            n_cases = as.integer(counts)
          )
        )
      }
    }
    pc <- pathogen_config[pathogen_config$pathogen == streams$pathogen[i], , drop = FALSE]
    mem_mode <- if (nrow(pc) > 0 && !is.na(pc$mem_mode[1])) as.character(pc$mem_mode[1]) else "auto"
    own <- cached[cached$stream_id == stream_id, , drop = FALSE]
    rows[[i]] <- episodic_view_pathogen_mem(
      history, run_date, config, mem_mode,
      cached = if (nrow(own) > 0) own[1, , drop = FALSE] else NULL,
      mem_on = mem_on, has_mem = has_mem
    )
    rows[[i]]$stream_id <- as.integer(stream_id)
    rows[[i]]$pathogen_id <- streams$pathogen_id[i]
    rows[[i]]$pathogen <- streams$pathogen[i]
    rows[[i]]$region_code <- as.character(geography$region_code)
    rows[[i]]$area_code_prefix <- as.character(geography$area_code_prefix)
    rows[[i]]$area_pc_characters <- as.integer(geography$area_pc_characters)
    rows[[i]]$n_cases <- n
    rows[[i]]$first_day <- if (n > 0) as.character(min(history$sample_date)) else NA_character_
    rows[[i]]$last_day <- if (n > 0) as.character(max(history$sample_date)) else NA_character_
  }
  cols <- c(
    "stream_id", "run_id", "pathogen_id", "pathogen", "region_code", "area_code_prefix",
    "area_pc_characters", "n_cases", "first_day", "last_day",
    "seasonal", "anchor_week", "season_label", "week_start", "week_count",
    "pre_epidemic_threshold", "post_epidemic_threshold", "intensity_medium",
    "intensity_high", "intensity_very_high", "intensity_level", "typical_onset_week",
    "typical_length_weeks", "typical_length_lower", "typical_length_upper",
    "seasons_used", "mem_unavailable"
  )
  values <- lapply(stats::setNames(cols, cols), function(col) {
    if (col == "run_id") {
      return(rep(as.integer(run_id), length(rows)))
    }
    unlist(lapply(rows, function(r) r[[col]]))
  })
  episodic_db_write_many(con, table = "episodic_cache_pathogen", cols = cols, values = values)
  invisible(nrow(streams))
}

#' A pathogen's MEM status as the Pathogens screen shows it
#'
#' The same decisions, in the same order, as the MEM detector
#' (`episodic_detect_mem()`): whether MEM runs at all, whether there is
#' enough history for a climatology and the seasonality test, whether the
#' pathogen is seasonal, and whether enough completed seasons fit.
#'
#' @param history The region stream's cases, with `sample_date`.
#' @param cached This stream's row of `episodic_db_detector_cache()`, or
#'   `NULL`.
#' @param mem_on,has_mem Whether the MEM detector is enabled, and the
#'   `mem` package installed.
#' @return A named list of the `episodic_cache_pathogen` MEM columns.
#' @keywords internal
#' @noRd
episodic_view_pathogen_mem <- function(history, run_date, config, mem_mode, cached = NULL, mem_on = TRUE, has_mem = TRUE) {
  out <- list(
    seasonal = 0L, anchor_week = NA_integer_, season_label = NA_character_,
    week_start = NA_character_, week_count = NA_integer_,
    pre_epidemic_threshold = NA_real_, post_epidemic_threshold = NA_real_,
    intensity_medium = NA_real_, intensity_high = NA_real_, intensity_very_high = NA_real_,
    intensity_level = NA_character_, typical_onset_week = NA_integer_,
    typical_length_weeks = NA_real_, typical_length_lower = NA_real_, typical_length_upper = NA_real_,
    seasons_used = NA_character_, mem_unavailable = NA_character_
  )
  unavailable <- function(reason) {
    out$mem_unavailable <- reason
    out
  }
  if (!mem_on) {
    return(unavailable("mem_off"))
  }
  if (identical(mem_mode, "no")) {
    return(unavailable("mode_no"))
  }
  if (!has_mem) {
    return(unavailable("no_package"))
  }
  if (nrow(history) == 0) {
    return(unavailable("short_history"))
  }
  anchor <- episodic_mem_season_anchor(history, config)
  if (is.null(anchor)) {
    return(unavailable("short_history"))
  }
  out$anchor_week <- as.integer(anchor$anchor_week)
  if (identical(mem_mode, "auto")) {
    seas <- episodic_mem_seasonality(history, config)
    if (is.null(seas)) {
      return(unavailable("short_history"))
    }
    if (!isTRUE(seas$seasonal)) {
      return(unavailable("not_seasonal"))
    }
  }
  out$seasonal <- 1L
  fit <- function(historical) {
    if (!is.null(cached)) {
      hash <- episodic_mem_fit_input_hash(historical, config, mem_mode)
      if (identical(cached$input_hash, hash)) {
        decoded <- episodic_mem_fit_decode(cached$result)
        if (!is.null(decoded)) {
          return(decoded)
        }
      }
    }
    episodic_mem_fit(historical, typical_curve = episodic_mem_typical_curve(config))
  }
  status <- episodic_mem_status(history, run_date, config, anchor, fit = fit)
  if (is.null(status)) {
    return(unavailable("too_few_seasons"))
  }
  intensity <- status$intensity_thresholds
  typical <- status$typical
  out$season_label <- status$season
  out$week_start <- as.character(status$week_start)
  out$week_count <- as.integer(status$current_week_count)
  out$pre_epidemic_threshold <- as.numeric(status$pre_epidemic_threshold)
  out$post_epidemic_threshold <- as.numeric(status$post_epidemic_threshold)
  if (!is.null(intensity)) {
    out$intensity_medium <- as.numeric(intensity[["medium"]])
    out$intensity_high <- as.numeric(intensity[["high"]])
    out$intensity_very_high <- as.numeric(intensity[["very_high"]])
  }
  out$intensity_level <- as.character(status$intensity_level %||% NA_character_)
  if (!is.null(typical)) {
    out$typical_onset_week <- as.integer(episodic_mem_week_order(anchor$anchor_week)[typical$start])
    out$typical_length_weeks <- as.numeric(typical$length)
    out$typical_length_lower <- as.numeric(typical$length_lower)
    out$typical_length_upper <- as.numeric(typical$length_upper)
  }
  out$seasons_used <- paste(status$seasons_used, collapse = ", ")
  out
}

#' Write every institution's positives per pathogen and month
#'
#' What the Institutions screen counts: the positives of each institution
#' over the five years before the run, per pathogen and month, counted in
#' the database in one grouped query. A month without positives has no
#' row, so the table holds no more rows than there are institution,
#' pathogen and month combinations that occurred.
#'
#' @inheritParams episodic_view_cache_run
#' @return The number of rows written, invisibly.
#' @keywords internal
#' @noRd
episodic_view_cache_institutions <- function(con, run_id, run_date) {
  run_date <- as.Date(run_date)
  from <- episodic_view_month_start(seq(run_date, by = "-5 years", length.out = 2)[2])
  counts <- episodic_db_get_query(
    con,
    "SELECT institution_id, pathogen_id, pathogen,
            SUBSTR(sample_date, 1, 7) AS month_start, COUNT(*) AS n_cases
       FROM episodic_case
      WHERE institution_id IS NOT NULL AND sample_date >= ? AND sample_date <= ?
      GROUP BY institution_id, pathogen_id, pathogen, SUBSTR(sample_date, 1, 7)",
    params = list(episodic_sql_date(from), episodic_sql_date(run_date))
  )
  if (nrow(counts) == 0) {
    return(invisible(0L))
  }
  k <- nrow(counts)
  episodic_db_write_many(
    con,
    table = "episodic_cache_institution_month",
    cols = c("institution_id", "run_id", "pathogen_id", "pathogen", "month_start", "n_cases"),
    values = list(
      institution_id = as.integer(counts$institution_id),
      run_id = rep(as.integer(run_id), k),
      pathogen_id = as.character(counts$pathogen_id),
      pathogen = as.character(counts$pathogen),
      month_start = as.character(counts$month_start),
      n_cases = as.integer(counts$n_cases)
    )
  )
  invisible(k)
}

#' The dashboard summary tables, in the order they are emptied
#' @keywords internal
#' @noRd
episodic_view_cache_tables <- c(
  "episodic_cache_pathogen_week",
  "episodic_cache_pathogen",
  "episodic_cache_institution_month",
  "episodic_cache_epidemic",
  "episodic_cache_stream_day",
  "episodic_cache_cluster_place_month",
  "episodic_cache_cluster_scope_case",
  "episodic_cache_cluster_scope",
  "episodic_cache_stream_age"
)

#' How far before an outbreak's first case its scope cases are collected
#'
#' The epicurve's window stepper goes up to this many weeks before the
#' first case; the dashboard never asks for more.
#' @keywords internal
#' @noRd
episodic_view_scope_weeks <- 26L

#' The lower bounds of the age bands the dashboard counts in
#' @keywords internal
#' @noRd
episodic_view_age_from <- c(0L, 20L, 40L, 60L, 80L)

#' The age band (its lower bound) each age falls in
#' @keywords internal
#' @noRd
episodic_view_age_band <- function(age) {
  episodic_view_age_from[findInterval(age, episodic_view_age_from)]
}

#' The first day of each date's month
#' @keywords internal
#' @noRd
episodic_view_month_start <- function(date) {
  as.Date(format(as.Date(date), "%Y-%m-01"))
}

#' Write one stream's age profile
#' @keywords internal
#' @noRd
episodic_view_cache_write_ages <- function(con, run_id, stream_id, ages) {
  ages <- ages[ages >= 0]
  n <- tabulate(match(episodic_view_age_band(ages), episodic_view_age_from),
    nbins = length(episodic_view_age_from)
  )
  episodic_db_write_many(
    con,
    table = "episodic_cache_stream_age",
    cols = c("stream_id", "run_id", "age_from", "n_cases"),
    values = list(
      stream_id = rep(as.integer(stream_id), length(n)),
      run_id = rep(as.integer(run_id), length(n)),
      age_from = episodic_view_age_from,
      n_cases = as.integer(n)
    )
  )
  invisible(NULL)
}

#' Write one open outbreak's scope cases and place history
#'
#' @param cluster One row of open outbreaks, with its stream's columns.
#' @param cases Every case of its pathogen, with `area_code`.
#' @param own_ids The outbreak's own case ids.
#' @keywords internal
#' @noRd
episodic_view_cache_write_cluster <- function(con,
                                              run_id,
                                              run_date,
                                              cluster,
                                              cases,
                                              own_ids,
                                              place_from,
                                              geography) {
  cluster_id <- as.integer(cluster$cluster_id)
  own <- cases[cases$case_id %in% own_ids, , drop = FALSE]
  area_code <- if (cluster$level == "pathogen_area") {
    cluster$region_code
  } else {
    areas <- own$area_code[!is.na(own$area_code)]
    if (length(areas) == 0) NA_character_ else names(sort(-table(areas)))[1]
  }
  window_from <- as.Date(cluster$first_day) - 7L * episodic_view_scope_weeks
  in_window <- cases[cases$sample_date >= window_from & cases$sample_date <= run_date, , drop = FALSE]

  # A ward outbreak has all three scopes, an institution outbreak the
  # institution and its area, an area outbreak its area alone.
  same_institution <- !is.na(cluster$institution_id) &
    !is.na(in_window$institution_id) &
    in_window$institution_id == cluster$institution_id
  in_ward <- cluster$level == "pathogen_ward" & same_institution &
    !is.na(in_window$ward) & in_window$ward == cluster$ward
  in_institution <- cluster$level %in% c("pathogen_ward", "pathogen_institution") & same_institution
  in_area <- !is.na(area_code) & !is.na(in_window$area_code) & in_window$area_code == area_code
  keep <- in_ward | in_institution | in_area | in_window$case_id %in% own_ids

  episodic_db_execute(
    con,
    "INSERT INTO episodic_cache_cluster_scope (cluster_id, run_id, window_from, window_to, area_code)
     VALUES (?, ?, ?, ?, ?)",
    params = list(cluster_id, as.integer(run_id), format(window_from), format(run_date), area_code)
  )
  if (any(keep)) {
    episodic_db_write_many(
      con,
      table = "episodic_cache_cluster_scope_case",
      cols = c("cluster_id", "case_id", "in_ward", "in_institution", "in_area"),
      values = list(
        cluster_id = rep(cluster_id, sum(keep)),
        case_id = as.integer(in_window$case_id[keep]),
        in_ward = as.integer(in_ward[keep]),
        in_institution = as.integer(in_institution[keep]),
        in_area = as.integer(in_area[keep])
      )
    )
  }

  # The place: the institution, or the area for an area outbreak. Its
  # other pathogens are counted as delivered, one row a case.
  place_other <- if (cluster$level == "pathogen_area") {
    if (is.na(area_code)) {
      return(invisible(NULL))
    }
    k <- geography$area_pc_characters
    rows <- episodic_db_get_query(
      con,
      "SELECT case_id, sample_date, pc FROM episodic_case WHERE sample_date >= ? AND pc IS NOT NULL",
      params = list(format(place_from))
    )
    rows[paste0(geography$area_code_prefix, substr(rows$pc, 1, k)) == area_code, , drop = FALSE]
  } else {
    if (is.na(cluster$institution_id)) {
      return(invisible(NULL))
    }
    episodic_db_get_query(
      con,
      "SELECT case_id, sample_date FROM episodic_case WHERE institution_id = ? AND sample_date >= ?",
      params = list(as.integer(cluster$institution_id), format(place_from))
    )
  }
  at_place <- if (cluster$level == "pathogen_area") {
    cases$area_code == area_code
  } else {
    same <- !is.na(cases$institution_id) & cases$institution_id == cluster$institution_id
    same
  }
  pathogen_dates <- cases$sample_date[at_place & !is.na(at_place) & cases$sample_date >= place_from]
  other_dates <- as.Date(place_other$sample_date[!place_other$case_id %in% cases$case_id])
  months <- seq(place_from, episodic_view_month_start(run_date), by = "1 month")
  # Counted on a month number rather than on formatted dates: formatting
  # every case's date is most of the cost of this step on a large place.
  month_no <- function(dates) {
    lt <- as.POSIXlt(dates)
    lt$year * 12L + lt$mon
  }
  count_in <- function(dates) {
    tabulate(match(month_no(dates), month_no(months)), nbins = length(months))
  }
  episodic_db_write_many(
    con,
    table = "episodic_cache_cluster_place_month",
    cols = c("cluster_id", "month_start", "n_pathogen", "n_other"),
    values = list(
      cluster_id = rep(cluster_id, length(months)),
      month_start = format(months),
      n_pathogen = as.integer(count_in(pathogen_dates)),
      n_other = as.integer(count_in(other_dates))
    )
  )
  invisible(NULL)
}
