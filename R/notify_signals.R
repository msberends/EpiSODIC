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

# The notification of new signals.
#
# One message, worked out once per run by `episodic_notify_signals()`,
# and rendered for each channel: an email in the house style
# (`episodic_notify_signals_html()`), Markdown for the email's plain-text
# part and for ntfy (`episodic_notify_signals_markdown()`), Slack's own
# markup from the same lines, and a Teams Adaptive Card
# (`episodic_notify_signals_teams()`). Every sentence, figure and context
# row comes from the dossier's own functions (`episodic_ov_model()`,
# `episodic_ov_headline_text()`, `episodic_ov_related_rows()`,
# `episodic_ev_model()`), so an alert says what the App says, in the same
# words and in every language the App speaks.
#
# The rich text of a message is HTML (escaped text, `<i>` for a taxon,
# `<a>` for a signal), the form the dossier's sentences already take;
# `episodic_notify_inline()` turns it into each channel's markup.

#' Patients below which an outbreak's notification shows no demography
#' @keywords internal
#' @noRd
episodic_notify_demography_default <- 5L

#' The largest messages each channel takes
#'
#' ntfy turns a longer message into an attachment, Teams refuses a card
#' over 28 KB, and Slack cuts text after 40,000 characters. A message is
#' built to stay under each, with a closing line naming how many signals
#' it leaves out.
#' @keywords internal
#' @noRd
episodic_notify_limits <- list(ntfy = 3900L, teams = 26000L, slack = 38000L)

#' The setting `notifications.min_patients_for_demography`
#'
#' Age, sex and postcode of an outbreak's patients are shown only for an
#' outbreak of at least this many patients: an alert passes through mail
#' servers, ntfy, Teams and Slack, and below it the figures come close to
#' describing a person. Absent, the shipped default applies.
#'
#' @param notif `config$notifications`.
#' @return A single integer of at least 1.
#' @keywords internal
#' @noRd
episodic_notify_demography_min <- function(notif) {
  x <- notif$min_patients_for_demography
  if (is.null(x)) {
    return(episodic_notify_demography_default)
  }
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < 1 || x != round(x)) {
    stop(
      "notifications.min_patients_for_demography must be a whole number of at least 1",
      call. = FALSE
    )
  }
  as.integer(x)
}

#' Everything a notification of new signals says
#'
#' @param con A database connection, after the run committed.
#' @param cluster_ids The run's new signals, as `episodic_notify()` filters
#'   them.
#' @param result The run's result.
#' @param run_date The run date.
#' @param dashboard_url The configured dashboard URL, or `NULL`.
#' @param min_patients From `episodic_notify_demography_min()`.
#' @param config The run's resolved configuration.
#' @param lang Language.
#' @return A list: `outbreaks` and `epidemics` (items, highest priority
#'   first), `n_open_outbreaks`, `n_open_epidemics` (`NA` on an instance of
#'   one institution), `run` (what the run took in), `backfill`, and the
#'   arguments the renderers need.
#' @keywords internal
#' @noRd
episodic_notify_signals <- function(con,
                                    cluster_ids,
                                    result,
                                    run_date,
                                    dashboard_url = NULL,
                                    min_patients = episodic_notify_demography_default,
                                    config = NULL,
                                    lang = episodic_lang()) {
  if (is.null(dashboard_url) || !nzchar(dashboard_url)) {
    dashboard_url <- NULL
  }
  if (is.null(config)) {
    config <- episodic_config_resolve()
  }
  scales <- episodic_db_get_query_in(
    con,
    "SELECT cluster_id, scale FROM episodic_cluster WHERE cluster_id IN (%s)",
    as.integer(cluster_ids)
  )
  outbreak_ids <- scales$cluster_id[scales$scale != "epidemic"]
  epidemic_ids <- scales$cluster_id[scales$scale == "epidemic"]
  single <- episodic_single_institution(config)
  open <- episodic_app_open_clusters(con, lang = lang)
  open_epidemics <- if (single) NULL else episodic_app_open_epidemics(con, lang = lang)
  backfill <- isTRUE(result$is_backfill)

  item <- function(id, scale) {
    episodic_notify_signal_item(
      con, id, scale,
      open = open, open_epidemics = open_epidemics, min_patients = min_patients,
      dashboard_url = dashboard_url, config = config, brief = backfill, lang = lang
    )
  }
  outbreaks <- lapply(outbreak_ids, item, scale = "outbreak")
  epidemics <- if (single) list() else lapply(epidemic_ids, item, scale = "epidemic")
  by_priority <- function(items) {
    if (length(items) == 0) {
      return(items)
    }
    items[order(
      -vapply(items, function(x) x$priority, numeric(1)),
      vapply(items, function(x) x$id, integer(1))
    )]
  }

  list(
    lang = lang,
    run_date = as.Date(run_date),
    dashboard_url = dashboard_url,
    min_patients = min_patients,
    backfill = backfill,
    outbreaks = by_priority(outbreaks),
    epidemics = by_priority(epidemics),
    n_open_outbreaks = nrow(open),
    n_open_epidemics = if (single) NA_integer_ else nrow(open_epidemics),
    run = list(
      status = result$status %||% "success",
      n_cases_supplied = result$n_cases_supplied,
      n_cases_held = result$n_cases_held,
      imports_failed = result$imports_failed %||% character(0)
    )
  )
}

#' One signal, as a notification shows it
#'
#' @param con A [DBI::DBIConnection-class].
#' @param cluster_id The signal's cluster id.
#' @param scale `"outbreak"` or `"epidemic"`.
#' @param open,open_epidemics The open outbreaks and epidemics, from
#'   `episodic_app_open_clusters()` and `episodic_app_open_epidemics()`.
#' @param min_patients The fewest patients an outbreak shows its age, sex
#'   and postcode for.
#' @param dashboard_url The checked dashboard URL, or `NULL`.
#' @param config The resolved configuration.
#' @param brief Whether to give only what names and links the signal, as a
#'   first run does.
#' @param lang Language.
#' @return An item list.
#' @keywords internal
#' @noRd
episodic_notify_signal_item <- function(con,
                                        cluster_id,
                                        scale,
                                        open,
                                        open_epidemics,
                                        min_patients,
                                        dashboard_url,
                                        config,
                                        brief = FALSE,
                                        lang = episodic_lang()) {
  if (identical(scale, "epidemic")) {
    m <- episodic_ev_model(con, cluster_id, open = open_epidemics, lang = lang)
    if (brief) episodic_notify_brief_item(m, "epidemic", dashboard_url, lang = lang) else episodic_notify_epidemic_item(m, dashboard_url, lang = lang)
  } else {
    m <- episodic_ov_model(con, cluster_id, open = open, lang = lang, config = config)
    if (brief) episodic_notify_brief_item(m, "outbreak", dashboard_url, lang = lang) else episodic_notify_outbreak_item(m, min_patients, dashboard_url, lang = lang)
  }
}

#' Plain text from an HTML fragment
#' @keywords internal
#' @noRd
episodic_notify_text <- function(html) {
  episodic_notify_unescape(gsub("<[^>]+>", "", as.character(html)))
}

#' @keywords internal
#' @noRd
episodic_notify_unescape <- function(x) {
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&#39;", "'", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
}

#' A reference to another signal, as the email links it
#' @keywords internal
#' @noRd
episodic_notify_ref_link <- function(dashboard_url, pal = episodic_palette()) {
  function(text, cluster_id, scale) {
    url <- episodic_notify_cluster_url(dashboard_url, cluster_id)
    if (is.null(url)) {
      return(episodic_html_escape(text))
    }
    paste0(
      "<a href='", episodic_html_escape(url), "'",
      episodic_mail_style_attr(paste0("color:", pal$primary_text, ";text-decoration:none")),
      ">", episodic_html_escape(text), "</a>"
    )
  }
}

#' The line under a signal's title: place, first and last case, detectors
#' @keywords internal
#' @noRd
episodic_notify_meta <- function(place, first_day, last_day, detectors, manual, lang) {
  parts <- c(
    episodic_html_escape(place),
    episodic_html_escape(episodic_tr(
      "ov.header.first_last",
      first = episodic_ov_day(first_day, lang = lang),
      last = episodic_format_date(last_day, lang = lang),
      lang = lang
    )),
    if (manual) {
      episodic_html_escape(episodic_tr("ov.header.manual", lang = lang))
    } else if (length(detectors) > 0) {
      episodic_html_escape(episodic_tr(
        "ov.header.detected_by",
        detectors = episodic_ui_detector_names(detectors, lang = lang),
        lang = lang
      ))
    }
  )
  paste(parts, collapse = " \u00b7 ")
}

#' An outbreak's cases per day since its first case, or per week when
#' that is longer than six weeks; one box per case either way
#'
#' Days whose results are still coming in are marked: a count there is
#' not yet the count. A day without a case in a complete stretch is a
#' measured zero.
#' @keywords internal
#' @noRd
episodic_notify_curve <- function(m) {
  if (is.na(m$first_day) || is.na(m$asof) || m$asof < m$first_day) {
    return(NULL)
  }
  days <- seq(m$first_day, m$asof, by = "day")
  dates <- as.Date(m$cases$sample_date)
  n <- as.integer(table(factor(format(dates), levels = format(days))))
  incomplete <- if (isTRUE(m$incomplete_days > 0)) {
    seq_along(days) > length(days) - m$incomplete_days
  } else {
    rep(FALSE, length(days))
  }
  last_case <- if (length(dates) > 0) max(dates) else as.Date(NA)
  curve <- data.frame(start = days, n = n, incomplete = incomplete)
  unit <- "day"
  if (nrow(curve) > 42L) {
    week <- as.Date(cut(days, "week"))
    curve <- data.frame(
      start = unique(week),
      n = as.integer(tapply(n, week, sum)),
      incomplete = as.logical(tapply(incomplete, week, any))
    )
    unit <- "week"
  }
  list(
    values = curve,
    unit = unit,
    last_case = last_case,
    days_with = if (is.na(last_case)) NA_integer_ else as.integer(last_case - m$first_day) + 1L,
    days_free = if (is.na(last_case)) NA_integer_ else as.integer(m$asof - last_case)
  )
}

#' The five key figures of an outbreak, as the dossier gives them
#'
#' Each a list of `cap`, `value`, `unit`, `chip` (a danger chip beside the
#' value), `sub` (lines under it), `meter` (0 to 1, or `NULL`) and
#' `reached`.
#' @keywords internal
#' @noRd
episodic_notify_outbreak_figures <- function(m, demography, min_patients, lang) {
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  since <- m$case_free$since
  need <- m$case_free$need
  reached <- !is.na(since) && !is.na(need) && since >= need
  over <- episodic_ui_ov_over(m, lang = lang)
  cases_sub <- if (m$n_patients == 0) {
    if (!is.na(m$expected)) tr("ov.kpi.expected", expected = episodic_ov_num(m$expected, lang = lang))
  } else if (is.na(m$expected)) {
    tr("ov.kpi.patients", patients = episodic_ov_count(m$n_patients, "patient", lang = lang))
  } else {
    tr(
      "ov.kpi.patients_expected",
      patients = episodic_ov_count(m$n_patients, "patient", lang = lang),
      expected = episodic_ov_num(m$expected, lang = lang)
    )
  }
  age <- if (!demography) {
    list(
      cap = tr("ov.kpi.age"),
      value = tr("misc.dash"),
      sub = if (is.finite(min_patients)) tr("notif.signals.age_withheld", n = min_patients) else tr("notif.signals.age_withheld_all")
    )
  } else if (length(m$ages) > 0) {
    list(
      cap = tr("ov.kpi.age"),
      value = episodic_format_number(round(stats::median(m$ages)), lang = lang),
      unit = tr("ov.kpi.median"),
      sub = tr("ov.kpi.range", min = min(m$ages), max = max(m$ages))
    )
  } else {
    list(cap = tr("ov.kpi.age"), value = tr("misc.dash"), sub = tr("ov.kpi.not_recorded"))
  }
  list(
    list(
      cap = tr("ov.kpi.cases"),
      value = episodic_format_number(m$n_cases, lang = lang),
      chip = if (!is.na(m$ratio) && is.finite(m$ratio)) tr("ov.kpi.ratio", x = episodic_ov_num(m$ratio, lang = lang)),
      sub = cases_sub
    ),
    age,
    list(
      cap = tr("ov.kpi.running"),
      value = episodic_format_number(m$running_days, lang = lang),
      unit = tr("ov.kpi.d"),
      sub = tr(
        "ov.kpi.span",
        from = episodic_ov_day(m$first_day, lang = lang),
        to = episodic_ov_day(m$last_day, lang = lang)
      )
    ),
    list(
      cap = tr("ov.kpi.casefree"),
      value = if (is.na(since)) tr("misc.dash") else episodic_format_number(since, lang = lang),
      unit = if (is.na(need)) tr("ov.kpi.d") else tr("ov.kpi.of_need", need = need),
      meter = if (!is.na(since) && !is.na(need) && need > 0) min(1, since / need),
      reached = reached,
      sub = c(
        if (is.na(need)) tr("ov.kpi.no_threshold") else if (reached) tr("ov.kpi.reached") else tr("ov.kpi.to_go", n = need - since),
        if (!is.null(over)) episodic_notify_text(as.character(over))
      )
    ),
    list(
      cap = tr("ov.kpi.priority"),
      value = episodic_format_number(round(m$priority), lang = lang),
      sub = if (!is.na(m$rank)) tr("ov.kpi.rank", rank = m$rank, n = m$n_open)
    )
  )
}

#' One new outbreak, as its notification shows it
#' @keywords internal
#' @noRd
episodic_notify_outbreak_item <- function(m, min_patients, dashboard_url, lang) {
  # Counted on patients, not cases: two samples of one person are one
  # person to recognise.
  demography <- m$n_patients >= min_patients
  sub <- character(0)
  if (demography && length(m$ages) > 0) {
    sub <- c(sub, if (min(m$ages) == max(m$ages)) {
      episodic_tr("ov.headline.aged_one", age = min(m$ages), lang = lang)
    } else {
      episodic_tr("ov.headline.aged", min = min(m$ages), max = max(m$ages), lang = lang)
    })
  }
  conc <- m$concentration
  if (demography && !is.null(conc) && !is.na(conc$dominant_label) && isTRUE(conc$dominant_share >= 0.5) && m$n_cases > 1) {
    sub <- c(sub, if (conc$dominant_n == conc$total) {
      episodic_tr("ov.headline.pc_all", n = conc$total, pc = conc$dominant_label, lang = lang)
    } else {
      episodic_tr("ov.headline.pc_most", part = conc$dominant_n, n = conc$total, pc = conc$dominant_label, lang = lang)
    })
  }
  list(
    kind = "outbreak",
    id = m$id,
    ref = m$ref,
    url = episodic_notify_cluster_url(dashboard_url, m$id),
    pathogen = m$pathogen,
    short = episodic_ov_short_name(m$pathogen, lang = lang),
    title_html = as.character(episodic_ui_pathogen_title(m$pathogen, lang = lang)),
    place = m$place,
    first_day = m$first_day,
    last_day = m$last_day,
    level = episodic_app_level_label(m$level, m$care_line, lang = lang),
    state = m$state,
    meta_html = episodic_notify_meta(
      m$place, m$first_day, m$last_day, m$detectors,
      manual = identical(m$origin, "manual"), lang = lang
    ),
    headline = episodic_ov_headline_text(m, lang = lang),
    sub = sub,
    curve = episodic_notify_curve(m),
    figures = episodic_notify_outbreak_figures(m, demography, min_patients, lang = lang),
    context = episodic_ov_related_rows(
      m,
      link = episodic_notify_ref_link(dashboard_url),
      actions = FALSE,
      lang = lang
    ),
    priority = as.numeric(m$priority)
  )
}

#' The key figures of an epidemic, as its dossier gives them
#' @keywords internal
#' @noRd
episodic_notify_epidemic_figures <- function(m, lang) {
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  course <- m$course
  has_course <- !is.null(course) && !is.na(course$latest_n)
  rt <- episodic_ev_rt_latest(m)
  num2 <- function(x) episodic_format_number(x, digits = 2, lang = lang)
  incoming <- episodic_ui_ev_incoming(m, lang = lang)
  level <- if (has_course) course$latest_level else NA_character_
  if (is.null(level)) level <- NA_character_
  onset <- if (!is.null(m$season)) as.Date(m$season$onset_week_start) else as.Date(NA)
  latest_week <- if (has_course) as.Date(course$latest_week) else as.Date(NA)
  week <- if (length(onset) == 1 && !is.na(onset) && !is.na(latest_week)) {
    k <- as.integer(latest_week - onset) %/% 7L + 1L
    typical <- m$typical
    len <- if (!is.null(typical)) round(typical$length) else NA
    list(
      cap = tr("ev.kpi.epiweek"),
      value = episodic_format_number(k, lang = lang),
      unit = if (!is.na(len)) tr("ev.kpi.of_about", n = len),
      meter = if (!is.na(len)) min(1, k / len),
      sub = if (!is.null(typical)) {
        tr("ev.kpi.since_onset_typical", week = as.integer(format(onset, "%V")), lower = floor(typical$length_lower), upper = ceiling(typical$length_upper))
      } else {
        tr("ev.kpi.since_onset", week = as.integer(format(onset, "%V")))
      }
    )
  } else {
    weeks <- as.integer(as.Date(m$last_day) - as.Date(m$first_day)) %/% 7L + 1L
    list(
      cap = tr("ev.kpi.running"),
      value = episodic_format_number(weeks, lang = lang),
      unit = tr("ev.kpi.wk"),
      sub = tr("ev.kpi.since", date = episodic_ov_day(m$first_day, lang = lang))
    )
  }
  doubling <- if (!is.null(rt)) episodic_rt_doubling_days(rt, m$si) else NA
  list(
    list(
      cap = tr("ev.kpi.latest"),
      value = if (has_course) episodic_format_number(course$latest_n, lang = lang) else tr("misc.dash"),
      sub = c(
        if (has_course) {
          if (course$latest_n >= course$peak_n) {
            tr("ev.kpi.peak_so_far")
          } else {
            tr("ev.kpi.peak_was", n = episodic_format_number(course$peak_n, lang = lang), date = episodic_ov_day(course$peak_week, lang = lang))
          }
        },
        if (!is.null(incoming)) episodic_notify_text(as.character(incoming))
      )
    ),
    list(
      cap = tr("ev.intensity"),
      value = tr(paste0("pathogen.intensity.", if (is.na(level)) "baseline" else level)),
      band = if (is.na(level)) "baseline" else level
    ),
    week,
    list(
      cap = tr("ev.kpi.rt"),
      value = if (is.null(rt)) tr("misc.dash") else num2(rt$mean),
      sub = if (is.null(rt)) {
        tr("ev.kpi.rt_none")
      } else {
        c(
          tr("ev.kpi.rt_cri", lower = num2(rt$lower), upper = num2(rt$upper)),
          if (!is.na(doubling)) {
            paste0(
              tr(if (doubling > 0) "ev.kpi.doubling" else "ev.kpi.halving"), " ",
              tr("ev.kpi.days", n = episodic_format_number(max(1, round(abs(doubling))), lang = lang))
            )
          }
        )
      }
    ),
    list(
      cap = tr("ov.kpi.priority"),
      value = episodic_format_number(round(m$priority_score), lang = lang),
      sub = if (!is.na(m$rank)) tr("ov.kpi.rank", rank = m$rank, n = m$n_open)
    )
  )
}

#' One new epidemic, as its notification shows it
#' @keywords internal
#' @noRd
episodic_notify_epidemic_item <- function(m, dashboard_url, lang) {
  w <- m$weekly
  weekly <- if (is.null(w) || nrow(w) == 0) {
    NULL
  } else {
    data.frame(
      start = as.Date(w$week_start),
      week = as.integer(format(as.Date(w$week_start), "%V")),
      n = as.integer(w$n_cases),
      incomplete = as.logical(w$incomplete),
      level = as.character(w$level)
    )
  }
  during <- m$during_outbreaks
  link <- episodic_notify_ref_link(dashboard_url)
  context <- list()
  if (!is.null(during) && nrow(during) > 0) {
    refs <- vapply(during$cluster_id, function(id) {
      link(episodic_object_ref(id, "outbreak", lang = lang), id, "outbreak")
    }, character(1))
    context[[1]] <- list(
      chip = episodic_tr("notif.signals.within", lang = lang),
      html = as.character(episodic_tr_html(
        "notif.signals.within_text",
        html = list(list = shiny::HTML(paste(refs, collapse = ", "))),
        lang = lang
      ))
    )
  }
  level <- m$course$latest_level
  list(
    kind = "epidemic",
    id = m$id,
    ref = m$ref,
    url = episodic_notify_cluster_url(dashboard_url, m$id),
    pathogen = m$pathogen,
    short = episodic_ov_short_name(m$pathogen, lang = lang),
    title_html = as.character(episodic_ui_pathogen_title(m$pathogen, lang = lang)),
    place = episodic_ev_place_label(m, lang),
    first_day = m$first_day,
    last_day = m$last_day,
    level = episodic_app_level_label(m$level, m$care_line, lang = lang),
    state = m$state,
    season = if (!is.null(m$season)) episodic_tr("ev.header.season", season = m$season$season_label, lang = lang),
    band = if (is.null(level) || is.na(level)) "baseline" else level,
    meta_html = episodic_notify_meta(
      episodic_ev_place_label(m, lang), m$first_day, m$last_day, m$detectors,
      manual = identical(m$origin, "manual"), lang = lang
    ),
    headline = episodic_ev_headline_text(m, lang = lang),
    sub = character(0),
    weekly = weekly,
    figures = episodic_notify_epidemic_figures(m, lang = lang),
    context = context,
    priority = as.numeric(m$priority_score)
  )
}

#' A signal of a backfill run: named, not described
#'
#' The first run against a database searches the whole case history, and
#' its signals are mostly long over; the notification lists them for the
#' App rather than describing each.
#' @keywords internal
#' @noRd
episodic_notify_brief_item <- function(m, kind, dashboard_url, lang) {
  list(
    kind = kind,
    id = m$id,
    ref = m$ref,
    url = episodic_notify_cluster_url(dashboard_url, m$id),
    pathogen = m$pathogen,
    short = episodic_ov_short_name(m$pathogen, lang = lang),
    title_html = as.character(episodic_ui_pathogen_title(m$pathogen, lang = lang)),
    place = if (identical(kind, "epidemic")) episodic_ev_place_label(m, lang) else m$place,
    first_day = m$first_day,
    last_day = m$last_day,
    priority = as.numeric(if (identical(kind, "epidemic")) m$priority_score else m$priority)
  )
}

# -- Wording shared by every channel --------------------------------------------

#' The subject line: the signal of highest priority, and how many more
#' @keywords internal
#' @noRd
episodic_notify_signals_subject <- function(model) {
  lang <- model$lang
  items <- c(model$epidemics, model$outbreaks)
  top <- items[[which.max(vapply(items, function(x) x$priority, numeric(1)))]]
  signal <- episodic_tr("notif.signals.signal", pathogen = top$short, place = top$place, ref = top$ref, lang = lang)
  if (length(items) == 1) {
    episodic_tr("notif.signals.subject_one", signal = signal, lang = lang)
  } else {
    episodic_tr(
      "notif.signals.subject_more",
      signal = signal,
      n = episodic_format_number(length(items) - 1L, lang = lang),
      lang = lang
    )
  }
}

#' The heading ("3 new outbreaks and 1 new epidemic") and the line under it
#' @keywords internal
#' @noRd
episodic_notify_signals_heading <- function(model) {
  lang <- model$lang
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  count <- function(n, one, many) episodic_count_phrase(n, tr(one), tr(many), lang = lang)
  n_o <- length(model$outbreaks)
  n_e <- length(model$epidemics)
  outbreaks <- count(n_o, "notif.signals.new_outbreak", "notif.signals.new_outbreaks")
  epidemics <- count(n_e, "notif.signals.new_epidemic", "notif.signals.new_epidemics")
  heading <- if (n_o > 0 && n_e > 0) {
    tr("notif.signals.heading_both", outbreaks = outbreaks, epidemics = epidemics)
  } else if (n_e > 0) {
    epidemics
  } else {
    outbreaks
  }
  open_o <- count(model$n_open_outbreaks, "unit.outbreak", "unit.outbreaks")
  open <- if (is.na(model$n_open_epidemics)) {
    tr("notif.signals.open_outbreaks", outbreaks = open_o)
  } else {
    tr(
      "notif.signals.open_both",
      outbreaks = open_o,
      epidemics = count(model$n_open_epidemics, "unit.epidemic", "unit.epidemics")
    )
  }
  rest <- c(open, if (!model$backfill) tr("notif.signals.order"))
  run_of <- tr("notif.signals.run_of", date = episodic_format_date(model$run_date, lang = lang))
  # `sub` for a channel with no header of its own; `sub_after_header` for
  # the email, whose navigation bar already names the run.
  list(
    heading = heading,
    sub = paste(c(run_of, rest), collapse = " \u00b7 "),
    sub_after_header = paste(rest, collapse = " \u00b7 ")
  )
}

#' What the run took in, one line each, with whether it is a concern
#' @keywords internal
#' @noRd
episodic_notify_signals_run_lines <- function(model) {
  lang <- model$lang
  run <- model$run
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  lines <- list()
  if (!is.null(run$n_cases_supplied) && !is.na(run$n_cases_supplied)) {
    cases <- episodic_count_phrase(run$n_cases_supplied, tr("unit.case"), tr("unit.cases"), lang = lang)
    complete <- identical(run$status, "success")
    lines[[1]] <- list(
      concern = !complete,
      text = tr(if (complete) "notif.signals.run_complete" else "notif.signals.run_partial", cases = cases)
    )
  }
  if (length(run$imports_failed) > 0) {
    lines[[length(lines) + 1]] <- list(
      concern = TRUE,
      text = tr("notif.signals.run_imports_failed", sources = paste(run$imports_failed, collapse = tr("misc.list_separator")))
    )
  }
  if (isTRUE(run$n_cases_held > 0)) {
    lines[[length(lines) + 1]] <- list(
      concern = TRUE,
      text = tr("notif.signals.run_held", cases = episodic_count_phrase(run$n_cases_held, tr("unit.case"), tr("unit.cases"), lang = lang))
    )
  }
  lines
}

#' The closing note: who sent it, and the demography rule
#' @keywords internal
#' @noRd
episodic_notify_signals_footer <- function(model) {
  date <- episodic_format_date(model$run_date, lang = model$lang)
  if (!is.finite(model$min_patients)) {
    return(episodic_tr("notif.signals.footer_withheld", date = date, lang = model$lang))
  }
  episodic_tr("notif.signals.footer", date = date, n = model$min_patients, lang = model$lang)
}

#' Signals grouped by pathogen, the group with the highest priority first
#' @keywords internal
#' @noRd
episodic_notify_by_pathogen <- function(items) {
  if (length(items) == 0) {
    return(list())
  }
  groups <- split(items, factor(
    vapply(items, function(x) x$pathogen, character(1)),
    levels = unique(vapply(items, function(x) x$pathogen, character(1)))
  ))
  # `items` arrive highest priority first, so the order of first
  # appearance is the order of each group's best.
  unname(groups)
}

# -- The email ------------------------------------------------------------------

#' The pieces EpiSODIC's emails are built from
#'
#' Laid out in tables and styled inline from the palette, which is what
#' every mail client draws, Outlook included. Shared by the notification of
#' new signals, the email a scheduled report is attached to, and the
#' blocks an email template receives, so the three look the same.
#'
#' Every block meant for the message column is a table row
#' (`<tr><td>...</td></tr>`), to go between `frame_open` and
#' `frame_close`; `card_open` and `card_close` wrap a block of one's own in
#' a card.
#'
#' @param pal The palette, from `episodic_palette()`.
#' @param lang Language.
#' @return A list of functions and strings.
#' @keywords internal
#' @noRd
episodic_mail_kit <- function(pal = episodic_palette(), lang = episodic_lang()) {
  esc <- episodic_html_escape
  st <- episodic_mail_style_attr
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  font <- paste0("font-family:", pal$font)

  # Each chip in the colours the App's dossier gives it: the level as a
  # tint of primary, the state filled in its own colour, the ratio as a
  # tint of danger, context and season in grey.
  chip <- function(text, fill, colour = episodic_ui_text_on(fill)) {
    paste0(
      "<span", st(paste0(
        "display:inline-block;padding:1px 8px;margin:0 4px 2px 0;border-radius:9px;font-size:11px;font-weight:600;",
        "background-color:", fill, ";color:", colour
      )), ">", esc(text), "</span>"
    )
  }
  caption <- function(text) {
    paste0(
      "<div", st(paste0("font-size:11px;font-weight:600;letter-spacing:0.8px;text-transform:uppercase;margin:0 2px 8px;color:", pal$muted)), ">",
      esc(text), "</div>"
    )
  }
  button <- function(text, url, filled = TRUE) {
    if (is.null(url)) {
      return("")
    }
    paste0(
      "<table role='presentation' cellpadding='0' cellspacing='0'", st("display:inline-table;margin:0 8px 0 0"), "><tr>",
      "<td", st(paste0(
        "border-radius:6px;border:1px solid ", pal$primary, ";background-color:", if (filled) pal$primary else pal$surface
      )), ">",
      "<a href='", esc(url), "'", st(paste0(
        "display:inline-block;padding:7px 14px;", font, ";font-size:13px;font-weight:600;text-decoration:none;color:",
        if (filled) pal$primary_on else pal$primary_text
      )), ">", esc(text), "</a></td></tr></table>"
    )
  }
  card <- function(inner, accent = NULL) {
    paste0(
      "<table role='presentation' width='100%' cellpadding='0' cellspacing='0'", st(paste0(
        "margin:0 0 14px;border-collapse:separate;background-color:", pal$surface, ";border:1px solid ", pal$border,
        if (!is.null(accent)) paste0(";border-inline-start:5px solid ", accent), ";border-radius:10px"
      )), "><tr><td", st("padding:16px 18px"), ">", inner, "</td></tr></table>"
    )
  }
  figures <- function(figs) {
    cells <- vapply(figs, function(f) {
      value_colour <- if (isTRUE(f$reached)) pal$success_text else pal$ink
      value <- paste0(
        "<span", st(paste0("font-size:22px;font-weight:600;line-height:1.2;color:", value_colour)), ">", esc(f$value), "</span>",
        if (!is.null(f$unit)) paste0("<span", st(paste0("font-size:13px;font-weight:600;color:", value_colour)), "> ", esc(f$unit), "</span>"),
        if (!is.null(f$chip)) paste0(" ", chip(f$chip, pal$danger_tint, pal$danger_text)),
        if (!is.null(f$band)) paste0(" <span", st(paste0("color:", episodic_ui_severity_colour(f$band))), ">\u25cf</span>")
      )
      meter <- if (!is.null(f$meter)) {
        paste0(
          "<div", st(paste0("height:4px;margin:4px 0 2px;border-radius:2px;background-color:", pal$bg_subtle)), ">",
          "<div", st(paste0(
            "height:4px;border-radius:2px;width:", round(100 * f$meter), "%;background-color:",
            if (isTRUE(f$reached)) pal$success else pal$primary_bright
          )), "></div></div>"
        )
      }
      subs <- paste0(
        vapply(f$sub, function(s) paste0("<div", st(paste0("font-size:11px;line-height:1.4;color:", pal$muted)), ">", esc(s), "</div>"), character(1)),
        collapse = ""
      )
      paste0(
        "<td valign='top'", st(paste0(
          "padding:9px 10px 8px;border:1px solid ", pal$border, ";border-radius:8px;background-color:", pal$surface
        )), ">",
        "<div", st(paste0("font-size:10px;font-weight:600;letter-spacing:0.8px;text-transform:uppercase;color:", pal$muted)), ">", esc(f$cap), "</div>",
        value, meter, subs, "</td>"
      )
    }, character(1))
    paste0(
      "<table class='episodic-mail-figures' role='presentation' width='100%' cellpadding='0' cellspacing='6'",
      st("margin:6px 0 8px;border-collapse:separate;table-layout:fixed"), "><tr>", paste(cells, collapse = ""), "</tr></table>"
    )
  }
  context <- function(rows) {
    if (length(rows) == 0) {
      return("")
    }
    paste0(
      "<table role='presentation' cellpadding='0' cellspacing='0'", st("margin:2px 0 12px;font-size:13px;line-height:1.5"), ">",
      paste(vapply(rows, function(r) {
        paste0(
          "<tr><td valign='top'", st("padding:2px 8px 2px 0;white-space:nowrap"), ">", chip(r$chip, pal$bg_subtle, pal$muted), "</td>",
          "<td valign='top'", st(paste0("padding:2px 0;color:", pal$ink)), ">", r$html, "</td></tr>"
        )
      }, character(1)), collapse = ""),
      "</table>"
    )
  }
  title_block <- function(x, badge = TRUE) {
    paste0(
      "<table role='presentation' width='100%' cellpadding='0' cellspacing='0'><tr>",
      if (badge) {
        paste0(
          "<td width='40' valign='top'", st("padding-top:2px"), "><div", st(paste0(
            "width:32px;height:24px;line-height:24px;text-align:center;border-radius:5px;font-size:13px;font-weight:600;",
            "background-color:", pal$primary, ";color:", pal$primary_on
          )), ">", esc(episodic_format_number(round(x$priority), lang = lang)), "</div></td>"
        )
      },
      "<td valign='top'>",
      "<span", st(paste0("font-size:19px;font-weight:600;color:", pal$ink)), ">", x$title_html, "</span> ",
      if (is.null(x$url)) {
        paste0("<span", st(paste0("font-size:15px;color:", pal$muted)), ">", esc(x$ref), "</span>")
      } else {
        paste0("<a href='", esc(x$url), "'", st(paste0("font-size:15px;color:", pal$muted, ";text-decoration:none")), ">", esc(x$ref), "</a>")
      },
      "<div", st("margin-top:5px"), ">",
      chip(x$level, pal$primary_tint, pal$primary_text),
      chip(
        tr(paste0("state.", x$state)),
        pal[[paste0("state_", x$state)]] %||% pal$state_new,
        pal[[paste0("state_", x$state, "_on")]] %||% pal$state_new_on
      ),
      if (!is.null(x$season)) chip(x$season, pal$bg_subtle, pal$muted),
      "</div>",
      "<div", st(paste0("font-size:12px;line-height:1.5;margin-top:4px;color:", pal$muted)), ">", x$meta_html, "</div>",
      "</td></tr></table>"
    )
  }
  headline <- function(x) {
    paste0(
      "<div", st(paste0("font-size:16px;line-height:1.45;font-weight:500;margin:12px 0 2px;color:", pal$ink)), ">", esc(x$headline), "</div>",
      if (length(x$sub) > 0) {
        paste0("<div", st(paste0("font-size:12px;color:", pal$muted)), ">", esc(paste(x$sub, collapse = " \u00b7 ")), "</div>")
      }
    )
  }
  curve_html <- function(curve, asof) {
    if (is.null(curve)) {
      return("")
    }
    v <- curve$values
    # Sized so the curve fits a phone's width as well as a desktop's.
    box <- max(5L, min(14L, floor(330 / nrow(v)) - 2L))
    top <- max(1L, max(v$n))
    if (top * (box + 1L) > 120L) box <- max(4L, floor(120 / top) - 1L)
    cells <- vapply(seq_len(nrow(v)), function(i) {
      fill <- if (v$incomplete[i]) pal$surface else pal$chart_this_lane
      boxes <- if (v$n[i] == 0) {
        "&nbsp;"
      } else {
        paste(rep(paste0(
          "<div", st(paste0(
            "width:", box, "px;height:", box, "px;margin:1px auto 0;box-sizing:border-box;",
            "background-color:", fill, ";border:1px solid ", pal$chart_this_lane
          )), "></div>"
        ), v$n[i]), collapse = "")
      }
      paste0(
        "<td valign='bottom' width='", box + 2L, "'", st(paste0(
          "width:", box + 2L, "px;padding:0;font-size:0;line-height:0;height:", top * (box + 1L), "px"
        )), ">", boxes, "</td>"
      )
    }, character(1))
    after <- if (is.na(curve$last_case)) rep(FALSE, nrow(v)) else v$start > curve$last_case
    track <- vapply(after, function(a) {
      paste0(
        "<td", st(paste0(
          "font-size:0;line-height:0;height:5px;border-top:2px ", if (a) "dashed " else "solid ",
          if (a) pal$success else pal$chart_this_lane
        )), ">&nbsp;</td>"
      )
    }, character(1))
    width <- nrow(v) * (box + 2L)
    label <- function(n, one, many) {
      if (is.na(n)) "" else if (n == 1) tr(one) else tr(many, n = n)
    }
    paste0(
      # Time runs left to right in every language, as on the App's charts.
      "<table role='presentation' dir='ltr' cellpadding='0' cellspacing='0'", st("margin:10px 0 0;border-collapse:collapse"), ">",
      "<tr>", paste(cells, collapse = ""), "</tr><tr>", paste(track, collapse = ""), "</tr></table>",
      "<table role='presentation' dir='ltr' cellpadding='0' cellspacing='0' width='", max(width, 160L), "'", st(paste0("font-size:10px;line-height:1.4;color:", pal$muted)), ">",
      "<tr><td>", esc(episodic_ov_day(v$start[1], lang = lang)), "</td><td align='right'>", esc(episodic_ov_day(asof, lang = lang)), "</td></tr>",
      "<tr><td", st(paste0("color:", pal$primary_text)), ">", esc(label(curve$days_with, "ov.curve.day_with", "ov.curve.days_with")), "</td>",
      "<td align='right'", st(paste0("color:", pal$success_text)), ">", esc(label(curve$days_free, "ov.curve.day_free", "ov.curve.days_free")), "</td></tr>",
      "<tr><td colspan='2'>", esc(tr(if (curve$unit == "week") "notif.signals.curve_weeks" else "notif.signals.curve_days")), "</td></tr>",
      "</table>"
    )
  }
  weekly_html <- function(w) {
    if (is.null(w)) {
      return("")
    }
    top <- max(1L, max(w$n))
    bars <- vapply(seq_len(nrow(w)), function(i) {
      colour <- if (is.na(w$level[i])) pal$chart_bars else episodic_ui_severity_colour(w$level[i])
      paste0(
        "<td valign='bottom'", st("padding:0 2px"), ">",
        "<div", st(paste0(
          "width:20px;height:", max(2L, round(60 * w$n[i] / top)), "px;box-sizing:border-box;",
          "background-color:", if (isTRUE(w$incomplete[i])) pal$surface else colour, ";border:1px solid ", colour
        )), "></div>",
        "<div", st(paste0("font-size:9px;text-align:center;color:", pal$muted)), ">", w$week[i], "</div></td>"
      )
    }, character(1))
    paste0(
      "<table role='presentation' dir='ltr' cellpadding='0' cellspacing='0'", st("margin:10px 0 2px"), "><tr>", paste(bars, collapse = ""), "</tr></table>",
      "<div", st(paste0("font-size:11px;margin:0 0 4px;color:", pal$muted)), ">", esc(tr("notif.signals.weekly_note")), "</div>"
    )
  }
  open_text <- function(x) tr(if (x$kind == "epidemic") "notif.signals.open_epidemic" else "notif.signals.open_dossier")
  signal_card <- function(x, asof) {
    accent <- if (x$kind == "epidemic") episodic_ui_severity_colour(x$band) else NULL
    card(paste0(
      title_block(x, badge = x$kind == "outbreak"),
      headline(x),
      if (x$kind == "epidemic") weekly_html(x$weekly) else curve_html(x$curve, asof),
      figures(x$figures),
      context(x$context),
      button(open_text(x), x$url)
    ), accent = accent)
  }
  row <- function(inner, padding = "4px 0 0") {
    paste0("<tr><td", st(paste0("padding:", padding)), ">", inner, "</td></tr>")
  }
  stripe <- paste(vapply(pal$header_brand_bar, function(colour) {
    paste0("<td height='4'", st(paste0("height:4px;line-height:4px;font-size:0;background-color:", colour)), ">&nbsp;</td>")
  }, character(1)), collapse = "")
  header <- function(right) {
    paste0(
      "<tr><td", st(paste0("padding:12px 18px;border-radius:10px 10px 0 0;background-color:", pal$header_navbar)), ">",
      "<table role='presentation' width='100%' cellpadding='0' cellspacing='0'><tr>",
      "<td", st(paste0(font, ";font-size:17px;font-weight:600;letter-spacing:0.4px;color:", pal$header_navbar_on)), ">EpiSODIC</td>",
      "<td align='right'", st(paste0("font-size:12px;color:", pal$header_navbar_on)), ">", esc(right), "</td>",
      "</tr></table></td></tr>",
      "<tr><td><table role='presentation' width='100%' cellpadding='0' cellspacing='0'><tr>", stripe, "</tr></table></td></tr>"
    )
  }
  heading <- function(title, sub = NULL) {
    row(paste0(
      "<div", st(paste0("font-size:24px;font-weight:600;line-height:1.25;color:", pal$ink)), ">", esc(title), "</div>",
      if (length(sub) > 0 && nzchar(sub)) paste0("<div", st(paste0("font-size:13px;margin:4px 0 0;color:", pal$muted)), ">", esc(sub), "</div>")
    ), padding = "22px 2px 4px")
  }
  footer <- function(text) {
    paste0("<tr><td", st(paste0("padding:4px 4px 0;font-size:11px;line-height:1.5;color:", pal$muted)), ">", esc(text), "</td></tr>")
  }
  text <- function(html, colour = pal$ink) {
    paste0("<div", st(paste0("font-size:13px;line-height:1.6;margin:0 0 10px;color:", colour)), ">", html, "</div>")
  }
  dot_line <- function(text, concern) {
    paste0(
      "<div><span", st(paste0("color:", if (concern) pal$notice_action_needed else pal$success)), ">\u25cf</span> ",
      esc(text), "</div>"
    )
  }
  list(
    pal = pal,
    lang = lang,
    chip = chip,
    caption = caption,
    button = button,
    card = card,
    figures = figures,
    context = context,
    title_block = title_block,
    headline = headline,
    curve = curve_html,
    weekly = weekly_html,
    signal_card = signal_card,
    row = row,
    header = header,
    heading = heading,
    footer = footer,
    text = text,
    dot_line = dot_line,
    preheader = function(text) paste0("<div", st("display:none;max-height:0;overflow:hidden"), ">", esc(text), "</div>"),
    frame_open = paste0(
      "<table role='presentation' width='100%' cellpadding='0' cellspacing='0'", st(paste0("background-color:", pal$bg)), "><tr><td align='center'", st("padding:20px 10px"), ">",
      "<table role='presentation' width='100%' cellpadding='0' cellspacing='0'", st("max-width:640px;width:100%"), ">"
    ),
    frame_close = "</table></td></tr></table>",
    card_open = paste0(
      "<tr><td", st("padding:4px 0 0"), "><table role='presentation' width='100%' cellpadding='0' cellspacing='0'", st(paste0(
        "margin:0 0 14px;border-collapse:separate;background-color:", pal$surface, ";border:1px solid ", pal$border, ";border-radius:10px"
      )), "><tr><td", st(paste0("padding:16px 18px;font-size:13px;line-height:1.6;color:", pal$ink)), ">"
    ),
    card_close = "</td></tr></table></td></tr>"
  )
}

#' An email's HTML document around its content
#'
#' The one shell every EpiSODIC email has, the body of a template
#' included: the language and its direction, the subject as the title,
#' and the one `<style>` block, a media query that lets the key figures
#' wrap on a phone (a client that drops it shows the wide layout).
#'
#' @param content The inside of `<body>`.
#' @param title The subject line.
#' @param lang Language.
#' @param pal The palette.
#' @return A single HTML string.
#' @keywords internal
#' @noRd
episodic_mail_document <- function(content, title, lang = episodic_lang(), pal = episodic_palette()) {
  esc <- episodic_html_escape
  paste0(
    "<!DOCTYPE html><html lang='", esc(lang), "' dir='", if (identical(episodic_lang_base(lang), "ar")) "rtl" else "ltr", "'>",
    "<head><meta charset='utf-8'><meta name='viewport' content='width=device-width, initial-scale=1'>",
    "<title>", esc(title), "</title>",
    "<style>@media (max-width:600px){table.episodic-mail-figures td{display:inline-block !important;box-sizing:border-box !important;width:47% !important;margin:0 1% 6px !important}}</style>",
    "</head><body", episodic_mail_style_attr(paste0(
      "margin:0;padding:0;font-family:", pal$font, ";font-size:13px;color:", pal$ink, ";background-color:", pal$bg
    )), ">",
    content,
    "</body></html>"
  )
}

#' The HTML of a notification of new signals
#'
#' The App's navigation bar and brand stripe, the heading, one card per
#' signal (by pathogen, highest priority first), what the run took in, and
#' the closing note; see `episodic_mail_kit()`.
#'
#' @param model From `episodic_notify_signals()`.
#' @param pal The palette, from `episodic_palette()`.
#' @return A list of `html` (the whole document), `content` (the inside of
#'   its `<body>`), `blocks` (the rows `content` is made of: `header`,
#'   `heading`, `epidemics`, `outbreaks`, `run`, `footer`), `preheader`,
#'   and `cards` (each signal's card, by `ref`).
#' @keywords internal
#' @noRd
episodic_notify_signals_html <- function(model, pal = episodic_palette()) {
  lang <- model$lang
  k <- episodic_mail_kit(pal, lang)
  esc <- episodic_html_escape
  st <- episodic_mail_style_attr
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  h <- episodic_notify_signals_heading(model)
  items <- c(model$epidemics, model$outbreaks)
  cards <- if (model$backfill) list() else stats::setNames(lapply(items, function(x) k$signal_card(x, model$run_date)), vapply(items, function(x) x$ref, ""))

  section <- function(items, key) {
    if (length(items) == 0) {
      return("")
    }
    groups <- episodic_notify_by_pathogen(items)
    paste0(
      "<tr><td", st("padding:14px 0 0"), ">",
      k$caption(paste0(tr(key), " \u00b7 ", episodic_format_number(length(items), lang = lang))),
      if (model$backfill) {
        k$card(paste0(
          "<p", st(paste0("margin:0 0 10px;font-size:13px;line-height:1.5;color:", pal$ink)), ">", esc(tr("notif.signals.backfill")), "</p>",
          paste(vapply(groups, function(g) {
            refs <- vapply(g, function(x) {
              if (is.null(x$url)) esc(x$ref) else paste0("<a href='", esc(x$url), "'", st(paste0("color:", pal$primary_text, ";text-decoration:none")), ">", esc(x$ref), "</a>")
            }, character(1))
            paste0(
              "<div", st("font-size:13px;line-height:1.6"), "><strong>", g[[1]]$title_html, "</strong> \u00b7 ",
              episodic_format_number(length(g), lang = lang), ": ", paste(refs, collapse = ", "), "</div>"
            )
          }, character(1)), collapse = "")
        ))
      } else {
        paste(vapply(groups, function(g) {
          paste0(
            if (length(groups) > 1 || length(g) > 1) {
              paste0(
                "<div", st(paste0("font-size:14px;font-weight:600;margin:4px 2px 8px;color:", pal$ink)), ">", g[[1]]$title_html,
                " <span", st(paste0("font-weight:400;color:", pal$muted)), ">\u00b7 ", episodic_format_number(length(g), lang = lang), "</span></div>"
              )
            },
            paste(unlist(cards[vapply(g, function(x) x$ref, "")]), collapse = "")
          )
        }, character(1)), collapse = "")
      },
      "</td></tr>"
    )
  }
  run_html <- paste(vapply(episodic_notify_signals_run_lines(model), function(l) k$dot_line(l$text, l$concern), character(1)), collapse = "")
  blocks <- list(
    header = k$header(tr("notif.signals.run_of", date = episodic_format_date(model$run_date, lang = lang))),
    heading = k$heading(h$heading, h$sub_after_header),
    epidemics = section(model$epidemics, "notif.signals.section_epidemics"),
    outbreaks = section(model$outbreaks, "notif.signals.section_outbreaks"),
    run = k$row(k$card(paste0(
      k$caption(tr("notif.signals.run_title")),
      "<div", st(paste0("font-size:13px;line-height:1.7;margin:0 0 12px;color:", pal$ink)), ">", run_html, "</div>",
      k$button(tr("notif.signals.open_app"), model$dashboard_url)
    ))),
    footer = k$footer(episodic_notify_signals_footer(model))
  )
  # The preview line a mail client shows beside the subject.
  preheader <- if (model$backfill) h$heading else items[[1]]$headline
  content <- paste0(k$preheader(preheader), k$frame_open, paste(unlist(blocks), collapse = ""), k$frame_close)
  list(
    html = episodic_mail_document(content, episodic_notify_signals_subject(model), lang = lang, pal = pal),
    content = content,
    blocks = blocks,
    preheader = preheader,
    cards = cards
  )
}

# -- Markdown, Slack and Teams -------------------------------------------------

#' An HTML fragment in a channel's own markup
#'
#' Reads the inline HTML this file builds: escaped text, `<i>`/`<em>`,
#' `<strong>`/`<b>` and `<a href>`; any other tag is dropped. Text is
#' escaped for the target: Markdown's special characters behind a
#' backslash, Slack's `&`, `<` and `>` as entities (the three it
#' reserves; it has no escape for its own emphasis).
#'
#' @param html A single HTML string.
#' @param flavour `"markdown"` (CommonMark: the email's plain-text part,
#'   ntfy, Teams) or `"slack"` (Slack's mrkdwn).
#' @return A single string.
#' @keywords internal
#' @noRd
episodic_notify_inline <- function(html, flavour = c("markdown", "slack")) {
  flavour <- match.arg(flavour)
  marks <- if (flavour == "slack") c(i = "_", b = "*") else c(i = "*", b = "**")
  escape <- function(x) {
    if (flavour == "slack") {
      x <- gsub("&", "&amp;", x, fixed = TRUE)
      x <- gsub("<", "&lt;", x, fixed = TRUE)
      gsub(">", "&gt;", x, fixed = TRUE)
    } else {
      gsub("([\\\\`*_\\[\\]<>#|])", "\\\\\\1", x, perl = TRUE)
    }
  }
  tokens <- regmatches(html, gregexpr("<[^>]+>|[^<]+", html))[[1]]
  out <- character(0)
  link <- NULL
  for (t in tokens) {
    if (!startsWith(t, "<")) {
      text <- episodic_notify_unescape(t)
      if (is.null(link)) {
        out <- c(out, escape(text))
      } else {
        link$text <- c(link$text, text)
      }
      next
    }
    closing <- startsWith(t, "</")
    tag <- tolower(sub("^</?\\s*([A-Za-z0-9]+).*$", "\\1", t))
    if (tag == "a") {
      if (!closing) {
        href <- regmatches(t, regexec("href\\s*=\\s*(?:'([^']*)'|\"([^\"]*)\")", t, perl = TRUE))[[1]]
        url <- if (length(href) == 3) paste0(href[2], href[3]) else ""
        link <- list(url = if (nzchar(url)) episodic_notify_unescape(url) else NA_character_, text = character(0))
      } else if (!is.null(link)) {
        text <- paste(link$text, collapse = "")
        out <- c(out, if (is.na(link$url)) {
          escape(text)
        } else if (flavour == "slack") {
          paste0("<", link$url, "|", escape(text), ">")
        } else {
          paste0("[", escape(text), "](", gsub(")", "%29", gsub(" ", "%20", link$url, fixed = TRUE), fixed = TRUE), ")")
        })
        link <- NULL
      }
    } else if (is.null(link) && tag %in% c("i", "em")) {
      out <- c(out, marks[["i"]])
    } else if (is.null(link) && tag %in% c("b", "strong")) {
      out <- c(out, marks[["b"]])
    }
  }
  paste(out, collapse = "")
}

#' A curve as one line of block characters
#'
#' One character per day (or week), as tall as its count; `\u00b7` for a
#' day without a case, `\u2591` for one whose results are still coming in.
#' @keywords internal
#' @noRd
episodic_notify_sparkline <- function(counts, incomplete = rep(FALSE, length(counts))) {
  blocks <- c("\u2581", "\u2582", "\u2583", "\u2584", "\u2585", "\u2586", "\u2587", "\u2588")
  top <- max(1L, counts)
  paste(vapply(seq_along(counts), function(i) {
    if (isTRUE(incomplete[i])) {
      "\u2591"
    } else if (counts[i] == 0) {
      "\u00b7"
    } else {
      blocks[max(1L, ceiling(counts[i] / top * 8))]
    }
  }, character(1)), collapse = "")
}

#' A figure in one line of text ("Case-free 6 of 14 d, 8 d to go")
#' @keywords internal
#' @noRd
episodic_notify_figure_text <- function(f) {
  value <- paste(c(f$value, f$unit, if (!is.null(f$chip)) paste0("(", f$chip, ")")), collapse = " ")
  paste(c(value, f$sub), collapse = ", ")
}

#' A signal's title line in Markdown: pathogen, linked reference, place
#' @keywords internal
#' @noRd
episodic_notify_signal_markdown_title <- function(x, flavour = "markdown") {
  md <- function(html) episodic_notify_inline(html, flavour)
  esc <- episodic_html_escape
  ref <- if (is.null(x$url)) esc(x$ref) else paste0("<a href='", esc(x$url), "'>", esc(x$ref), "</a>")
  paste0(md(x$title_html), " \u00b7 ", md(ref), " \u00b7 ", md(esc(x$place)))
}

#' One signal in Markdown, as its email card shows it
#'
#' @param x An item, from `episodic_notify_signal_item()`.
#' @param asof The run date the curve runs to.
#' @param flavour `"markdown"` or `"slack"`.
#' @param compact Whether to give the signal one paragraph rather than
#'   all its figures, for ntfy's short messages.
#' @param lang Language.
#' @return A single string.
#' @keywords internal
#' @noRd
episodic_notify_signal_markdown <- function(x,
                                            asof,
                                            flavour = c("markdown", "slack"),
                                            compact = FALSE,
                                            lang = episodic_lang()) {
  flavour <- match.arg(flavour)
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  md <- function(html) episodic_notify_inline(html, flavour)
  txt <- function(text) episodic_notify_inline(episodic_html_escape(text), flavour)
  bold <- function(text) if (flavour == "slack") paste0("*", text, "*") else paste0("**", text, "**")
  title <- episodic_notify_signal_markdown_title(x, flavour)
  spark <- if (x$kind == "epidemic" && !is.null(x$weekly)) {
    paste0("`", episodic_notify_sparkline(x$weekly$n, x$weekly$incomplete), "` ", txt(tr("notif.signals.curve_weekly_short")))
  } else if (!is.null(x$curve)) {
    paste0(
      "`", episodic_notify_sparkline(x$curve$values$n, x$curve$values$incomplete), "` ",
      txt(tr(
        "ov.kpi.span",
        from = episodic_ov_day(x$curve$values$start[1], lang = lang),
        to = episodic_ov_day(asof, lang = lang)
      ))
    )
  }
  figures <- paste(vapply(x$figures, function(f) {
    paste0(bold(txt(f$cap)), " ", txt(episodic_notify_figure_text(f)))
  }, character(1)), collapse = if (compact) " \u00b7 " else "  \n")
  context <- vapply(x$context, function(r) paste0(bold(txt(r$chip)), " ", md(r$html)), character(1))
  paste(c(
    if (flavour == "slack") bold(title) else paste0("### ", title),
    paste0("> ", txt(x$headline)),
    if (length(x$sub) > 0) txt(paste(x$sub, collapse = " \u00b7 ")),
    spark,
    if (compact) {
      paste(vapply(x$figures[c(1, length(x$figures))], function(f) paste0(bold(txt(f$cap)), " ", txt(f$value)), character(1)), collapse = " \u00b7 ")
    } else {
      c(md(x$meta_html), figures, if (length(context) > 0) paste(context, collapse = "  \n"))
    }
  ), collapse = "\n\n")
}

#' A notification of new signals in Markdown
#'
#' @param model From `episodic_notify_signals()`.
#' @param flavour `"markdown"` (CommonMark) or `"slack"`.
#' @param compact Whether to give each signal one paragraph rather than
#'   all its figures, for ntfy's short messages.
#' @param limit The most bytes to write; signals that would not fit
#'   are counted in a closing line instead.
#' @return A single string.
#' @keywords internal
#' @noRd
episodic_notify_signals_markdown <- function(model,
                                             flavour = c("markdown", "slack"),
                                             compact = FALSE,
                                             limit = Inf) {
  flavour <- match.arg(flavour)
  lang <- model$lang
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  md <- function(html) episodic_notify_inline(html, flavour)
  txt <- function(text) episodic_notify_inline(episodic_html_escape(text), flavour)
  bold <- function(text) if (flavour == "slack") paste0("*", text, "*") else paste0("**", text, "**")
  heading <- function(text, level) if (flavour == "slack") bold(text) else paste0(strrep("#", level), " ", text)
  link <- function(text, url) {
    if (is.null(url)) txt(text) else md(paste0("<a href='", episodic_html_escape(url), "'>", episodic_html_escape(text), "</a>"))
  }
  h <- episodic_notify_signals_heading(model)

  signal <- function(x) {
    if (model$backfill) {
      return(paste0("- ", episodic_notify_signal_markdown_title(x, flavour)))
    }
    episodic_notify_signal_markdown(x, model$run_date, flavour = flavour, compact = compact, lang = lang)
  }
  section <- function(items, key) {
    if (length(items) == 0) {
      return(list())
    }
    c(
      list(heading(paste0(txt(tr(key)), " \u00b7 ", length(items)), 2)),
      if (model$backfill) list(txt(tr("notif.signals.backfill"))),
      lapply(items, signal)
    )
  }
  run <- vapply(episodic_notify_signals_run_lines(model), function(l) txt(l$text), character(1))
  closing <- paste(c(
    # Slack draws no rule; a blank paragraph is its separator.
    if (flavour == "markdown") "---",
    if (length(run) > 0) paste(run, collapse = "  \n"),
    if (!is.null(model$dashboard_url)) link(tr("notif.signals.open_app"), model$dashboard_url)
  ), collapse = "\n\n")
  head <- paste0(heading(txt(h$heading), if (flavour == "slack") 1 else 2), "\n\n", txt(h$sub))

  blocks <- c(section(model$epidemics, "notif.signals.section_epidemics"), section(model$outbreaks, "notif.signals.section_outbreaks"))
  is_signal <- vapply(blocks, function(b) !startsWith(b, heading("", 2)) && !startsWith(b, txt(tr("notif.signals.backfill"))), logical(1))
  n_signals <- sum(is_signal)
  more <- function(n) paste0("_", txt(tr("notif.signals.more", n = episodic_format_number(n, lang = lang))), "_")
  # Counted in bytes, which is what ntfy limits: Arabic, Hindi and Chinese
  # text takes two to three bytes a character.
  size <- function(x) nchar(x, type = "bytes")
  kept <- character(0)
  used <- size(head) + size(closing) + size(more(n_signals)) + 8L
  shown <- 0L
  for (i in seq_along(blocks)) {
    if (used + size(blocks[[i]]) + 2L > limit) {
      break
    }
    kept <- c(kept, blocks[[i]])
    used <- used + size(blocks[[i]]) + 2L
    shown <- shown + is_signal[i]
  }
  paste(c(head, kept, if (shown < n_signals) more(n_signals - shown), closing), collapse = "\n\n")
}

#' A notification of new signals as a Teams Adaptive Card
#'
#' Adaptive Cards read a subset of Markdown inside a TextBlock (emphasis
#' and links, no headings, quotes or code), so the card is built from its
#' own elements: a container per signal, its figures as a FactSet, its
#' dossier as an action.
#'
#' @param model From `episodic_notify_signals()`.
#' @param limit The most bytes of JSON to send.
#' @return A JSON string.
#' @keywords internal
#' @noRd
episodic_notify_signals_teams <- function(model, limit = episodic_notify_limits$teams) {
  lang <- model$lang
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  md <- function(html) episodic_notify_inline(html, "markdown")
  txt <- function(text) md(episodic_html_escape(text))
  h <- episodic_notify_signals_heading(model)
  text_block <- function(text, ...) list(type = "TextBlock", text = text, wrap = TRUE, ...)

  signal <- function(x) {
    items <- list(
      text_block(
        paste0(if (x$kind == "outbreak") paste0("**", round(x$priority), "** \u00b7 ") else "", md(x$title_html), " \u00b7 ", x$ref),
        size = "Medium", weight = "Bolder"
      ),
      text_block(txt(paste(c(x$level, tr(paste0("state.", x$state)), x$season), collapse = " \u00b7 ")), isSubtle = TRUE, size = "Small", spacing = "None")
    )
    if (model$backfill) {
      return(list(type = "Container", separator = TRUE, spacing = "Medium", items = items, selectAction = if (!is.null(x$url)) list(type = "Action.OpenUrl", url = x$url)))
    }
    spark <- if (x$kind == "epidemic" && !is.null(x$weekly)) {
      episodic_notify_sparkline(x$weekly$n, x$weekly$incomplete)
    } else if (!is.null(x$curve)) {
      episodic_notify_sparkline(x$curve$values$n, x$curve$values$incomplete)
    }
    items <- c(items, list(
      text_block(md(x$meta_html), isSubtle = TRUE, size = "Small", spacing = "Small"),
      text_block(txt(x$headline), spacing = "Medium"),
      if (length(x$sub) > 0) text_block(txt(paste(x$sub, collapse = " \u00b7 ")), isSubtle = TRUE, size = "Small", spacing = "None"),
      if (!is.null(spark)) text_block(spark, fontType = "Monospace", spacing = "Small"),
      list(type = "FactSet", facts = lapply(x$figures, function(f) list(title = f$cap, value = episodic_notify_figure_text(f)))),
      if (length(x$context) > 0) {
        list(type = "FactSet", spacing = "Small", facts = lapply(x$context, function(r) list(title = r$chip, value = md(r$html))))
      },
      if (!is.null(x$url)) {
        list(type = "ActionSet", actions = list(list(
          type = "Action.OpenUrl",
          title = tr(if (x$kind == "epidemic") "notif.signals.open_epidemic" else "notif.signals.open_dossier"),
          url = x$url
        )))
      }
    ))
    list(type = "Container", separator = TRUE, spacing = "Large", items = Filter(Negate(is.null), items))
  }
  section <- function(items, key) {
    if (length(items) == 0) {
      return(list())
    }
    c(
      list(text_block(paste0(tr(key), " \u00b7 ", length(items)), weight = "Bolder", color = "Accent", spacing = "Large")),
      if (model$backfill) list(text_block(txt(tr("notif.signals.backfill")))),
      lapply(items, signal)
    )
  }
  run <- vapply(episodic_notify_signals_run_lines(model), function(l) txt(l$text), character(1))
  head <- list(
    text_block("EpiSODIC", weight = "Bolder", color = "Accent", size = "Small"),
    text_block(txt(h$heading), size = "Large", weight = "Bolder", spacing = "None"),
    text_block(txt(h$sub), isSubtle = TRUE, spacing = "None")
  )
  tail <- list(list(
    type = "Container", separator = TRUE, spacing = "Large",
    items = list(
      text_block(tr("notif.signals.run_title"), weight = "Bolder", size = "Small"),
      if (length(run) > 0) text_block(paste(run, collapse = "\n\n"), size = "Small", spacing = "Small"),
      text_block(txt(episodic_notify_signals_footer(model)), isSubtle = TRUE, size = "Small")
    )
  ))
  card <- function(body) {
    content <- list(
      `$schema` = "http://adaptivecards.io/schemas/adaptive-card.json",
      type = "AdaptiveCard",
      version = "1.4",
      msteams = list(width = "Full"),
      body = body,
      actions = if (!is.null(model$dashboard_url)) {
        list(list(type = "Action.OpenUrl", title = tr("notif.signals.open_app"), url = model$dashboard_url))
      } else {
        list()
      }
    )
    jsonlite::toJSON(
      list(type = "message", attachments = list(list(contentType = "application/vnd.microsoft.card.adaptive", content = content))),
      auto_unbox = TRUE,
      null = "null"
    )
  }
  blocks <- c(section(model$epidemics, "notif.signals.section_epidemics"), section(model$outbreaks, "notif.signals.section_outbreaks"))
  is_signal <- vapply(blocks, function(b) identical(b$type, "Container"), logical(1))
  for (keep in rev(seq(0L, length(blocks)))) {
    kept <- blocks[seq_len(keep)]
    left <- sum(is_signal) - sum(is_signal[seq_len(keep)])
    more <- if (left > 0) list(text_block(paste0("_", txt(tr("notif.signals.more", n = episodic_format_number(left, lang = lang))), "_"), spacing = "Large"))
    json <- card(c(head, kept, more, tail))
    if (nchar(json, type = "bytes") <= limit) {
      return(json)
    }
  }
  json
}

#' Build the notification of new signals for every channel
#'
#' @param model From `episodic_notify_signals()`.
#' @param pal The palette.
#' @return A message list for `episodic_notify_dispatch()`: `title`,
#'   `plain` (Markdown, the email's plain-text part), `ntfy_text` and
#'   `ntfy_markdown`, `html`, `html_content`, `teams_card`, `slack_text`.
#' @keywords internal
#' @noRd
episodic_notify_build_new_clusters <- function(model, pal = episodic_palette()) {
  html <- episodic_notify_signals_html(model, pal = pal)
  list(
    title = episodic_notify_signals_subject(model),
    plain = episodic_notify_signals_markdown(model),
    ntfy_text = episodic_notify_signals_markdown(model, compact = TRUE, limit = episodic_notify_limits$ntfy),
    ntfy_markdown = TRUE,
    html = html$html,
    html_content = html$content,
    html_parts = html,
    teams_card = episodic_notify_signals_teams(model),
    slack_text = episodic_notify_signals_markdown(model, flavour = "slack", limit = episodic_notify_limits$slack)
  )
}

#' A made-up notification of new signals, for a template preview
#'
#' Two outbreaks and one epidemic, as `episodic_ov_model()` and
#' `episodic_ev_model()` would describe them, passed through the same
#' builders a real run uses: a template that renders here renders against
#' a real run too.
#' @keywords internal
#' @noRd
episodic_notify_signals_example <- function(lang = episodic_lang(),
                                            dashboard_url = "https://episodic.example.org") {
  asof <- as.Date("2025-01-16")
  outbreak <- function(id, pathogen, level, ward, institution, type, dates, ages, expected, priority, rank, need, detectors) {
    dates <- sort(as.Date(dates))
    first <- dates[1]
    n <- length(dates)
    list(
      id = id, ref = episodic_object_ref(id, "outbreak", lang = lang), pathogen = pathogen,
      level = level, care_line = "second", ward = ward, institution_name = institution,
      institution_type = type, region_code = NA_character_,
      place = if (is.na(ward)) institution else paste0(institution, ", ", ward),
      origin = "detected", first_day = first, last_day = max(dates), asof = asof,
      n_cases = n, n_patients = n, expected = expected, ratio = n / expected,
      priority = priority, rank = rank, n_open = 4L, state = "new",
      running_days = as.integer(max(dates) - first) + 1L,
      case_free = list(since = as.integer(asof - max(dates)), need = need),
      ages = ages, cases = data.frame(sample_date = format(dates)), detections = data.frame(),
      detectors = detectors, incomplete_days = 2L, outbreak_end = NULL,
      epidemics = data.frame(), linked = data.frame(), earlier = data.frame(),
      concentration = NULL
    )
  }
  o1 <- outbreak(
    102L, "Norovirus", "pathogen_institution", NA_character_, "Example Hospital", "hospital",
    as.Date("2025-01-02") + c(0L, 0L, 1L, 2L, 2L, 2L, 3L, 4L, 5L, 7L, 9L),
    c(34, 51, 62, 67, 70, 74, 78, 81, 84, 88, 90), 3.2, 71, 1L, 14L, c("farrington", "same_place")
  )
  o2 <- outbreak(
    101L, "Klebsiella pneumoniae", "pathogen_ward", "Ward 3B", "Example Hospital", "hospital",
    as.Date("2025-01-06") + c(0L, 3L, 4L, 8L),
    c(55, 61, 72, 80), 0.6, 64, 2L, 30L, "same_place"
  )
  weekly <- data.frame(
    week_start = seq(as.Date("2024-11-18"), by = "week", length.out = 9),
    n_cases = c(4L, 6L, 9L, 14L, 22L, 31L, 38L, 44L, 29L),
    incomplete = c(rep(FALSE, 8), TRUE),
    level = c("baseline", "baseline", "low", "low", "medium", "medium", "high", "high", "high")
  )
  epidemic <- list(
    id = 99L, ref = episodic_object_ref(99L, "epidemic", lang = lang), pathogen = "Influenza A virus",
    level = "pathogen_region", care_line = NA_character_, place = "", state = "new", origin = "detected",
    first_day = "2024-12-02", last_day = "2025-01-15", asof = asof, detectors = "mem",
    priority_score = 74, rank = 1L, n_open = 1L, n_linked = 157L, incomplete_days = 2L,
    weekly = weekly,
    course = list(
      latest_week = as.Date("2025-01-13"), latest_n = 29L, peak_week = as.Date("2025-01-06"), peak_n = 44L,
      latest_level = "high"
    ),
    season = data.frame(season_label = "2024/2025", onset_week_start = as.Date("2024-12-02")),
    typical = list(onset_shift_weeks = -1L, length = 12, length_lower = 10, length_upper = 14),
    rt = data.frame(mean = 1.12, lower = 0.94, upper = 1.31), si = list(mean = 2.6, sd = 1.3),
    during_outbreaks = data.frame(cluster_id = 102L)
  )
  min_patients <- episodic_notify_demography_default
  list(
    lang = lang,
    run_date = asof,
    dashboard_url = dashboard_url,
    min_patients = min_patients,
    backfill = FALSE,
    outbreaks = list(
      episodic_notify_outbreak_item(o1, min_patients, dashboard_url, lang = lang),
      episodic_notify_outbreak_item(o2, min_patients, dashboard_url, lang = lang)
    ),
    epidemics = list(episodic_notify_epidemic_item(epidemic, dashboard_url, lang = lang)),
    n_open_outbreaks = 4L,
    n_open_epidemics = 1L,
    run = list(status = "success", n_cases_supplied = 18240L, n_cases_held = 0L, imports_failed = character(0))
  )
}
