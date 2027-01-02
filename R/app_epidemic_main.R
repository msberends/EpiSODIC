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

# The Epidemics screen's main pane: header, headline with the intensity
# band, five figures, the weekly chart and the comparison with earlier
# seasons. The charts are drawn in the browser (episodic-epidemic.js)
# from the values the pane carries; the Rt, Map, Report and Detection
# settings tabs are the existing panels, built only when opened.

#' Where the epidemic is, as a sentence names it ("the region")
#' @keywords internal
#' @noRd
episodic_ev_where <- function(m, lang) {
  if (identical(m$level, "pathogen_region")) {
    episodic_tr("ev.where.region", lang = lang)
  } else {
    m$place
  }
}

#' Where the epidemic is, as a label ("Region")
#' @keywords internal
#' @noRd
episodic_ev_place_label <- function(m, lang) {
  if (identical(m$level, "pathogen_region")) {
    episodic_tr("ev.level.pathogen_region", lang = lang)
  } else {
    m$place
  }
}

#' @keywords internal
#' @noRd
episodic_ev_week <- function(w, lang) {
  episodic_tr("ev.week_short", week = w, lang = lang)
}

#' @keywords internal
#' @noRd
episodic_ui_ev_main <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  seasonal <- !is.null(m$seasons)
  shiny::tags$div(
    class = "episodic-ov-main episodic-ev-main",
    `data-ov-cluster` = m$id,
    `data-ov-local` = "overview seasons",
    `data-ov-tab-input` = "ev_tab",
    episodic_ui_ev_header(m, lang = lang),
    episodic_ui_epidemic_history_problem(m, lang = lang),
    episodic_ui_ev_headline(m, lang = lang),
    episodic_ui_ev_kpis(m, lang = lang),
    episodic_ui_ev_tabs(m, seasonal, lang = lang),
    shiny::tags$div(
      class = "episodic-ov-tabpanel",
      `data-ov-panel` = "overview",
      episodic_ui_ev_weekly_card(m, lang = lang)
    ),
    if (seasonal) {
      shiny::tags$div(
        class = "episodic-ov-tabpanel",
        `data-ov-panel` = "seasons",
        hidden = NA,
        episodic_ui_ev_seasons(m, lang = lang)
      )
    },
    shiny::tags$div(
      class = "episodic-ov-tabpanel",
      `data-ov-panel` = "other",
      hidden = NA,
      shiny::uiOutput("ev_tab_panel")
    ),
    shiny::tags$div(
      class = "episodic-ov-evidence",
      episodic_ui_ev_institutions(m, lang = lang),
      episodic_ui_ev_patients(m, lang = lang),
      episodic_ui_ev_place(m, lang = lang)
    ),
    episodic_ui_ev_during(m, lang = lang),
    episodic_ui_ev_unavailable(m, lang = lang),
    shiny::tags$script(
      type = "application/json",
      class = "episodic-ev-data",
      shiny::HTML(gsub("</", "<\\/", episodic_ev_chart_json(m, lang = lang), fixed = TRUE))
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ev_header <- function(m, lang) {
  shiny::tags$div(
    class = "episodic-ov-header",
    shiny::tags$div(
      class = "episodic-ov-header-text",
      shiny::tags$div(
        class = "episodic-ov-title-row",
        shiny::tags$h1(
          class = "episodic-ov-title",
          episodic_ui_pathogen_title(m$pathogen, lang = lang),
          " ",
          shiny::tags$span(class = "episodic-ov-ref", m$ref)
        ),
        shiny::tags$span(
          class = "episodic-ov-chip episodic-ov-chip-level",
          episodic_app_level_label(m$level, m$care_line, lang = lang)
        ),
        shiny::tags$span(
          class = paste0("episodic-ov-chip episodic-ov-chip-state episodic-ov-state-", m$state),
          episodic_tr(paste0("state.", m$state), lang = lang)
        )
      ),
      if (!is.null(m$season)) {
        shiny::tags$div(
          shiny::tags$span(
            class = "episodic-ov-chip episodic-ov-chip-grey",
            episodic_tr("ev.header.season", season = m$season$season_label, lang = lang)
          )
        )
      },
      shiny::tags$div(
        class = "episodic-ov-header-meta",
        episodic_ev_place_label(m, lang),
        " \u00b7 ",
        episodic_tr(
          "ov.header.first_last",
          first = episodic_ov_day(m$first_day, lang = lang),
          last = episodic_format_date(m$last_day, lang = lang),
          lang = lang
        ),
        if (length(m$detectors) > 0) {
          shiny::tagList(
            " \u00b7 ",
            shiny::HTML(episodic_tr(
              "ov.header.detected_by",
              detectors = episodic_ui_detector_links(m$detectors, lang = lang),
              lang = lang
            ))
          )
        }
      )
    ),
    shiny::tags$div(
      class = "episodic-ov-header-actions",
      shiny::tags$button(
        type = "button",
        class = "episodic-ov-btn",
        `data-ov-tab-open` = "report",
        episodic_tr("ev.btn.report", lang = lang)
      ),
      shiny::tags$button(
        type = "button",
        class = "episodic-ov-btn",
        `data-ov-move` = "-1",
        `aria-label` = episodic_tr("ev.btn.prev", lang = lang),
        "\u2039"
      ),
      shiny::tags$button(
        type = "button",
        class = "episodic-ov-btn",
        `data-ov-move` = "1",
        `aria-label` = episodic_tr("ev.btn.next", lang = lang),
        "\u203a"
      )
    )
  )
}

#' The automatic headline of an epidemic
#' @keywords internal
#' @noRd
episodic_ev_headline_text <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  course <- m$course
  if (is.null(course) || is.na(course$latest_n)) {
    return(episodic_tr(
      "ev.headline.cases_since",
      cases = episodic_ov_count(m$n_linked, "case", lang = lang),
      date = episodic_ov_day(m$first_day, lang = lang),
      lang = lang
    ))
  }
  cases <- episodic_ov_count(course$latest_n, "case", lang = lang)
  date <- episodic_ov_day(course$latest_week, lang = lang)
  peak <- isTRUE(course$latest_n >= course$peak_n) && sum(m$weekly$n_cases > 0) > 1
  level <- course$latest_level
  first <- if (is.null(level) || is.na(level)) {
    episodic_tr(if (peak) "ev.headline.latest_peak_plain" else "ev.headline.latest_plain",
      date = date, cases = cases, lang = lang
    )
  } else {
    episodic_tr(if (peak) "ev.headline.latest_peak" else "ev.headline.latest",
      date = date,
      cases = cases,
      band = episodic_tr(paste0("ev.band.", level), lang = lang),
      lang = lang
    )
  }
  second <- NULL
  onset <- if (!is.null(m$season)) as.Date(m$season$onset_week_start) else NA
  if (length(onset) == 1 && !is.na(onset)) {
    week <- as.integer(format(onset, "%V"))
    second <- if (identical(onset, as.Date(course$latest_week))) {
      episodic_tr("ev.headline.onset_now", lang = lang)
    } else {
      episodic_tr("ev.headline.onset_week", week = week, lang = lang)
    }
    typical <- m$typical
    if (!is.null(typical)) {
      shift <- typical$onset_shift_weeks
      if (!is.na(shift)) {
        weeks <- episodic_ov_count(abs(shift), "week", lang = lang)
        second <- paste0(second, episodic_tr(
          if (shift > 0) "ev.headline.later" else if (shift < 0) "ev.headline.earlier" else "ev.headline.usual",
          weeks = weeks,
          lang = lang
        ))
      }
      lower <- floor(typical$length_lower)
      upper <- ceiling(typical$length_upper)
      second <- paste0(second, if (lower == upper) {
        episodic_tr("ev.headline.lasted_about", n = lower, lang = lang)
      } else {
        episodic_tr("ev.headline.lasted", lower = lower, upper = upper, lang = lang)
      })
    } else {
      second <- paste0(second, ".")
    }
  }
  paste(c(first, second), collapse = " ")
}

#' @keywords internal
#' @noRd
episodic_ev_rt_latest <- function(m) {
  rt <- m$rt
  if (is.null(rt) || !is.data.frame(rt) || nrow(rt) == 0) {
    return(NULL)
  }
  # The latest window, or none where it had too few cases: an earlier
  # window's reading is not the current one.
  last <- rt[nrow(rt), , drop = FALSE]
  if (is.na(last$mean)) NULL else last
}

#' @keywords internal
#' @noRd
episodic_ui_ev_headline <- function(m, lang) {
  parts <- episodic_tr("ov.headline.auto", lang = lang)
  conc <- m$concentration
  if (!is.null(conc)) {
    parts <- c(parts, episodic_tr(
      "ev.headline.institutions",
      n = episodic_ov_count(conc$n_institutions, "institution", lang = lang),
      name = conc$top_institution,
      pct = paste0(episodic_format_number(round(conc$top_share * 100), lang = lang), "%"),
      lang = lang
    ))
  }
  level <- m$course$latest_level %||% NA_character_
  meter <- if (!is.null(m$thresholds$intensity)) {
    levels <- c("low", "medium", "high", "very_high")
    shiny::tags$div(
      class = "episodic-ev-meter",
      shiny::tags$div(class = "episodic-ov-cap", episodic_tr("ev.intensity", lang = lang)),
      shiny::tags$div(
        class = "episodic-ev-meter-bar",
        role = "img",
        `aria-label` = episodic_tr(paste0("pathogen.intensity.", if (is.na(level)) "baseline" else level), lang = lang),
        lapply(levels, function(lv) {
          shiny::tags$span(
            class = if (identical(lv, level)) "episodic-ev-meter-on" else NULL,
            style = sprintf("background:%s", episodic_ui_intensity_colour(lv))
          )
        })
      ),
      shiny::tags$div(
        class = "episodic-ev-meter-label",
        episodic_tr(paste0("pathogen.intensity.", if (is.na(level)) "baseline" else level), lang = lang)
      )
    )
  }
  shiny::tags$div(
    class = "episodic-ov-headline episodic-ev-headline",
    shiny::tags$div(
      class = "episodic-ev-headline-row",
      shiny::tags$div(class = "episodic-ov-headline-text", episodic_ui_mem_link(episodic_ev_headline_text(m, lang = lang), lang = lang)),
      meter
    ),
    shiny::tags$div(class = "episodic-ov-headline-sub", paste(parts, collapse = " \u00b7 "))
  )
}

#' What of the latest week is still to come
#'
#' The expected final count when the run nowcast that week, and otherwise
#' the days whose results are not all in. A nowcast is made only for a
#' week that has ended and all of whose days could be estimated.
#' @keywords internal
#' @noRd
episodic_ui_ev_incoming <- function(m, lang) {
  latest <- m$course$latest_week
  if (is.null(latest) || is.na(latest)) {
    return(NULL)
  }
  latest <- as.Date(latest)
  w <- m$weekly[m$weekly$week_start == latest, , drop = FALSE]
  text <- if (nrow(w) == 1 && isTRUE(w$nowcast_mid > w$n_cases)) {
    episodic_tr("ev.kpi.expected", n = episodic_format_number(w$nowcast_mid, lang = lang), lang = lang)
  } else if (isTRUE(m$incomplete_days > 0)) {
    asof <- as.Date(m$asof)
    from <- max(latest, asof - m$incomplete_days + 1L)
    to <- min(latest + 6L, asof)
    if (from > to) {
      return(NULL)
    }
    dates <- episodic_ov_day(to, lang = lang)
    if (from < to) {
      dates <- episodic_tr("ov.kpi.span", from = episodic_ov_day(from, lang = lang), to = dates, lang = lang)
    }
    episodic_tr("ev.kpi.incoming", dates = dates, lang = lang)
  } else {
    return(NULL)
  }
  shiny::tags$div(class = "episodic-ov-kpi-sub episodic-ov-kpi-estimate", text)
}

#' The doubling or halving time that belongs to an Rt
#'
#' From Rt and the pathogen's gamma-distributed serial interval (Wallinga
#' and Lipsitch 2007), so that it says the same as the Rt it stands under.
#' Nothing while the credible interval includes 1: the direction itself is
#' then not known.
#' @param rt One row of an Rt series, with `mean`, `lower` and `upper`.
#' @param si The serial interval, a list with `mean` and `sd` in days.
#' @return Days until the daily count doubles, negative when it halves,
#'   or `NA`.
#' @keywords internal
#' @noRd
episodic_rt_doubling_days <- function(rt, si) {
  if (is.null(rt) || is.null(si) || anyNA(c(si$mean, si$sd)) || si$sd <= 0 ||
    (rt$lower <= 1 && rt$upper >= 1)) {
    return(NA_real_)
  }
  shape <- (si$mean / si$sd)^2
  rate <- si$mean / si$sd^2
  log(2) / (rate * (rt$mean^(1 / shape) - 1))
}

#' @keywords internal
#' @noRd
episodic_ui_ev_doubling <- function(rt, si, lang) {
  days <- episodic_rt_doubling_days(rt, si)
  if (is.na(days)) {
    return(NULL)
  }
  shiny::tags$div(
    class = "episodic-ov-kpi-sub episodic-ov-kpi-estimate",
    title = episodic_tr(if (days > 0) "ev.kpi.doubling" else "ev.kpi.halving", lang = lang),
    shiny::HTML(paste0("<i>t</i><sub>", if (days > 0) "d" else "\u00bd", "</sub> = ")),
    episodic_tr("ev.kpi.days", n = episodic_format_number(max(1, round(abs(days))), lang = lang), lang = lang)
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ev_kpis <- function(m, lang) {
  course <- m$course
  rt <- episodic_ev_rt_latest(m)
  num2 <- function(x) episodic_format_number(x, digits = 2, lang = lang)

  latest <- episodic_ui_ov_kpi(
    episodic_tr("ev.kpi.latest", lang = lang),
    shiny::tags$div(
      class = "episodic-ov-kpi-big",
      if (is.null(course) || is.na(course$latest_n)) "\u2013" else episodic_format_number(course$latest_n, lang = lang)
    ),
    if (!is.null(course) && !is.na(course$latest_n)) {
      shiny::tags$div(
        class = "episodic-ov-kpi-sub",
        if (course$latest_n >= course$peak_n) {
          episodic_tr("ev.kpi.peak_so_far", lang = lang)
        } else {
          episodic_tr("ev.kpi.peak_was", n = episodic_format_number(course$peak_n, lang = lang), date = episodic_ov_day(course$peak_week, lang = lang), lang = lang)
        }
      )
    },
    episodic_ui_ev_incoming(m, lang = lang)
  )

  rt_card <- episodic_ui_ov_kpi(
    episodic_tr("ev.kpi.rt", lang = lang),
    shiny::tags$div(class = "episodic-ov-kpi-big", if (is.null(rt)) "\u2013" else num2(rt$mean)),
    if (!is.null(rt)) {
      lo <- max(0, min(2, rt$lower))
      hi <- max(0, min(2, rt$upper))
      shiny::tagList(
        shiny::tags$div(
          class = "episodic-ev-ci",
          shiny::tags$span(class = "episodic-ev-ci-one"),
          shiny::tags$span(class = "episodic-ev-ci-range", style = sprintf("inset-inline-start:%s%%;inline-size:%s%%", round(lo / 2 * 100, 1), round((hi - lo) / 2 * 100, 1))),
          shiny::tags$span(class = "episodic-ev-ci-mid", style = sprintf("inset-inline-start:%s%%", round(max(0, min(2, rt$mean)) / 2 * 100, 1)))
        ),
        shiny::tags$div(class = "episodic-ov-kpi-sub", episodic_tr("ev.kpi.rt_cri", lower = num2(rt$lower), upper = num2(rt$upper), lang = lang)),
        episodic_ui_ev_doubling(rt, m$si, lang = lang)
      )
    } else {
      shiny::tags$div(class = "episodic-ov-kpi-sub", episodic_tr("ev.kpi.rt_none", lang = lang))
    }
  )

  d <- m$direction
  growth <- if (!is.null(d) && identical(d$status, "computed")) {
    rate <- d$estimates[d$estimates$quantity == "growth_rate_week", , drop = FALSE]
    x <- (exp(rate$estimate) - 1) * 100
    colour <- if (rate$lower > 0) "episodic-ev-up" else if (rate$upper < 0) "episodic-ev-down" else NULL
    episodic_ui_ov_kpi(
      episodic_tr("ev.kpi.growth", lang = lang),
      shiny::tags$div(
        class = paste(c("episodic-ov-kpi-big", colour), collapse = " "),
        paste0(if (x > 0) "+" else "", episodic_format_number(round(x), lang = lang), "%")
      ),
      shiny::tags$div(
        class = "episodic-ov-kpi-sub",
        episodic_tr(
          "ev.kpi.growth_sub",
          period = episodic_format_date_range(as.Date(d$params$window_start), as.Date(d$params$window_end) + 6L, lang = lang),
          lang = lang
        )
      ),
      shiny::tags$div(
        class = "episodic-ov-kpi-sub episodic-ov-kpi-estimate",
        episodic_tr(
          "ev.kpi.growth_chance",
          pct = episodic_ui_chance(d$estimates$estimate[d$estimates$quantity == "p_growing"], lang = lang),
          peak = episodic_ui_chance(d$estimates$estimate[d$estimates$quantity == "p_past_peak"], lang = lang),
          lang = lang
        )
      )
    )
  } else {
    reason <- if (is.null(d)) {
      "ev.kpi.growth_none"
    } else if (identical(d$status, "failed")) {
      "epidemics.stat.growth_failed"
    } else {
      paste0("epidemics.stat.growth_", d$detail)
    }
    episodic_ui_ov_kpi(
      episodic_tr("ev.kpi.growth", lang = lang),
      shiny::tags$div(class = "episodic-ov-kpi-big", "\u2013"),
      shiny::tags$div(class = "episodic-ov-kpi-sub", episodic_tr(reason, lang = lang))
    )
  }

  onset <- if (!is.null(m$season)) as.Date(m$season$onset_week_start) else as.Date(NA)
  latest_week <- if (!is.null(course)) as.Date(course$latest_week) else as.Date(NA)
  epiweek <- if (length(onset) == 1 && !is.na(onset) && !is.na(latest_week)) {
    k <- as.integer(latest_week - onset) %/% 7L + 1L
    typical <- m$typical
    len <- if (!is.null(typical)) round(typical$length) else NA
    episodic_ui_ov_kpi(
      episodic_tr("ev.kpi.epiweek", lang = lang),
      shiny::tags$div(
        class = "episodic-ov-kpi-big",
        k,
        if (!is.na(len)) shiny::tagList(" ", shiny::tags$span(class = "episodic-ov-kpi-unit", episodic_tr("ev.kpi.of_about", n = len, lang = lang)))
      ),
      if (!is.na(len)) {
        shiny::tags$div(class = "episodic-ov-meter", shiny::tags$div(style = sprintf("inline-size:%s%%", round(min(1, k / len) * 100))))
      },
      shiny::tags$div(
        class = "episodic-ov-kpi-sub",
        if (!is.null(typical)) {
          episodic_tr(
            "ev.kpi.since_onset_typical",
            week = as.integer(format(onset, "%V")),
            lower = floor(typical$length_lower),
            upper = ceiling(typical$length_upper),
            lang = lang
          )
        } else {
          episodic_tr("ev.kpi.since_onset", week = as.integer(format(onset, "%V")), lang = lang)
        }
      )
    )
  } else {
    weeks <- as.integer(m$asof - as.Date(m$first_day)) %/% 7L + 1L
    episodic_ui_ov_kpi(
      episodic_tr("ev.kpi.running", lang = lang),
      shiny::tags$div(
        class = "episodic-ov-kpi-big",
        weeks,
        " ",
        shiny::tags$span(class = "episodic-ov-kpi-unit", episodic_tr("ev.kpi.wk", lang = lang))
      ),
      shiny::tags$div(class = "episodic-ov-kpi-sub", episodic_tr("ev.kpi.since", date = episodic_ov_day(m$first_day, lang = lang), lang = lang))
    )
  }

  counted <- episodic_ui_ov_kpi(
    episodic_tr("ev.kpi.counted", lang = lang),
    shiny::tags$div(
      class = "episodic-ov-kpi-big",
      episodic_format_number(m$n_linked, lang = lang),
      if (m$stream_total > m$n_linked) {
        shiny::tagList(" ", shiny::tags$span(class = "episodic-ov-kpi-unit", episodic_tr("ev.kpi.of", n = episodic_format_number(m$stream_total, lang = lang), lang = lang)))
      }
    ),
    shiny::tags$div(
      class = "episodic-ov-kpi-sub",
      if (identical(m$level, "pathogen_region")) {
        episodic_tr("ev.kpi.counted_sub_region", ref = m$ref, lang = lang)
      } else {
        episodic_tr("ev.kpi.counted_sub", ref = m$ref, where = episodic_ev_where(m, lang), lang = lang)
      }
    )
  )
  shiny::tags$div(class = "episodic-ov-kpis", latest, rt_card, growth, epiweek, counted)
}

#' @keywords internal
#' @noRd
episodic_ui_ev_tabs <- function(m, seasonal, lang) {
  tabs <- c(
    overview = episodic_tr("ov.tab.overview", lang = lang),
    seasons = if (seasonal) episodic_tr("ev.tab.seasons", lang = lang),
    rt = episodic_tr("ev.tab.rt", lang = lang),
    map = episodic_tr("ev.tab.map", lang = lang),
    report = episodic_tr("ov.tab.report", lang = lang),
    settings = episodic_tr("ov.tab.settings", lang = lang)
  )
  shiny::tags$div(
    class = "episodic-ov-tabs",
    role = "tablist",
    lapply(names(tabs), function(id) {
      shiny::tags$button(
        type = "button",
        role = "tab",
        `data-ov-tab` = id,
        `aria-selected` = if (id == "overview") "true" else "false",
        tabs[[id]]
      )
    })
  )
}

#' MEM's start and end thresholds of a season, as a sentence
#'
#' @param th The thresholds, with `pre_epidemic` and `post_epidemic`, or
#'   `NULL`.
#' @return A string, or `NULL` where either threshold is not known.
#' @keywords internal
#' @noRd
episodic_ev_limits_note <- function(th, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  values <- suppressWarnings(as.numeric(c(th$pre_epidemic, th$post_epidemic)))
  if (length(values) != 2 || !all(is.finite(values))) {
    return(NULL)
  }
  episodic_tr(
    "ev.weekly.limits",
    pre = episodic_ov_num(values[1], lang = lang),
    post = episodic_ov_num(values[2], lang = lang),
    lang = lang
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ev_weekly_card <- function(m, lang) {
  w <- m$weekly
  th <- m$thresholds
  sub <- if (nrow(w) > 0) {
    episodic_tr(
      "ev.weekly.sub",
      where = episodic_ev_where(m, lang),
      from = w$week[1],
      to = w$week[nrow(w)],
      lang = lang
    )
  }
  note <- if (!is.null(th$intensity)) {
    episodic_tr(
      "ev.weekly.note",
      pre = episodic_ov_num(th$pre_epidemic, lang = lang),
      medium = episodic_ov_num(th$intensity[["medium"]], lang = lang),
      high = episodic_ov_num(th$intensity[["high"]], lang = lang),
      very_high = episodic_ov_num(th$intensity[["very_high"]], lang = lang),
      n = length(th$seasons_used),
      lang = lang
    )
  } else {
    episodic_tr("ev.weekly.note_plain", lang = lang)
  }
  note <- paste(c(episodic_ev_limits_note(th, lang = lang), note), collapse = " ")
  shiny::tags$div(
    class = "episodic-ov-card episodic-ov-curve-card",
    shiny::tags$div(
      class = "episodic-ov-card-head",
      shiny::tags$div(
        shiny::tags$span(class = "episodic-ov-card-title", episodic_tr("ev.weekly.title", lang = lang)),
        " ",
        shiny::tags$span(class = "episodic-ov-hint", sub)
      ),
      shiny::tags$div(
        class = "episodic-ov-legend",
        shiny::tags$span(shiny::tags$span(class = "episodic-ov-swatch episodic-ev-fill-counted"), episodic_tr("ev.weekly.counted", ref = m$ref, lang = lang)),
        shiny::tags$span(shiny::tags$span(class = "episodic-ov-swatch episodic-ev-fill-other"), episodic_tr_taxon("ev.weekly.other", pathogen = m$short, where = episodic_ev_where(m, lang), lang = lang)),
        if (any(w$nowcast_mid > w$n_cases, na.rm = TRUE)) {
          shiny::tags$span(shiny::tags$span(class = "episodic-ov-swatch episodic-ov-swatch-nowcast"), episodic_tr("ov.curve.nowcast", lang = lang))
        }
      )
    ),
    shiny::tags$div(class = "episodic-ev-weekly", `data-ev-chart` = "weekly"),
    shiny::tags$div(class = "episodic-ov-hint episodic-ov-curve-note", episodic_ui_mem_link(note, lang = lang))
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ev_institutions <- function(m, lang) {
  inst <- m$institutions
  top <- utils::head(inst, 3)
  max_n <- if (nrow(top) > 0) max(top$n_cases) else 1
  shiny::tags$div(
    class = "episodic-ov-card episodic-ov-evidence-card",
    shiny::tags$div(
      class = "episodic-ov-card-head",
      shiny::tags$span(class = "episodic-ov-card-title", episodic_tr("ev.card.institutions", lang = lang)),
      shiny::tags$span(class = "episodic-ov-hint", episodic_tr("ev.card.cases", lang = lang))
    ),
    if (nrow(top) == 0) {
      shiny::tags$div(class = "episodic-ov-muted", episodic_tr("ev.card.no_institutions", lang = lang))
    } else {
      shiny::tagList(
        lapply(seq_len(nrow(top)), function(i) {
          shiny::tags$div(
            class = "episodic-ev-inst",
            shiny::tags$div(
              class = "episodic-ev-inst-line",
              shiny::tags$span(top$display_name[i]),
              shiny::tags$strong(episodic_format_number(top$n_cases[i], lang = lang))
            ),
            shiny::tags$div(class = "episodic-ev-inst-bar", style = sprintf("inline-size:%s%%", round(top$n_cases[i] / max_n * 100)))
          )
        }),
        if (nrow(inst) > 3) {
          shiny::tags$div(
            class = "episodic-ov-hint",
            episodic_tr("ev.card.more_institutions", n = nrow(inst) - 3, cases = episodic_format_number(sum(inst$n_cases[-(1:3)]), lang = lang), lang = lang)
          )
        }
      )
    }
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ev_patients <- function(m, lang) {
  demo <- m$demography
  bands <- demo$bands
  text <- if (is.null(demo) || is.na(demo$median_age %||% NA)) {
    episodic_tr("ov.kpi.not_recorded", lang = lang)
  } else if (!is.na(demo$baseline_median_age %||% NA)) {
    episodic_tr("ev.card.median_age_against", age = round(demo$median_age), baseline = round(demo$baseline_median_age), lang = lang)
  } else {
    episodic_tr("ev.card.median_age", age = round(demo$median_age), lang = lang)
  }
  pyramid <- if (!is.null(bands) && nrow(bands) > 0) {
    top <- max(c(bands$m, bands$v, 1), na.rm = TRUE)
    shiny::tags$div(
      class = "episodic-ev-pyramid",
      role = "img",
      `aria-label` = paste(sprintf("%s: %d / %d", bands$band, bands$m, bands$v), collapse = "; "),
      lapply(rev(seq_len(nrow(bands))), function(i) {
        shiny::tags$div(
          class = "episodic-ev-pyr-row",
          shiny::tags$span(class = "episodic-ev-pyr-side episodic-ev-pyr-m", shiny::tags$span(style = sprintf("inline-size:%s%%", round(bands$m[i] / top * 100)))),
          shiny::tags$span(class = "episodic-ev-pyr-band", bands$band[i]),
          shiny::tags$span(class = "episodic-ev-pyr-side episodic-ev-pyr-v", shiny::tags$span(style = sprintf("inline-size:%s%%", round(bands$v[i] / top * 100))))
        )
      }),
      shiny::tags$div(
        class = "episodic-ev-pyr-legend episodic-ov-hint",
        shiny::tags$span(shiny::tags$span(class = "episodic-ov-swatch episodic-ev-pyr-m-swatch"), episodic_tr("misc.sex.male", lang = lang)),
        shiny::tags$span(shiny::tags$span(class = "episodic-ov-swatch episodic-ev-pyr-v-swatch"), episodic_tr("misc.sex.female", lang = lang))
      )
    )
  }
  shiny::tags$div(
    class = "episodic-ov-card episodic-ov-evidence-card",
    shiny::tags$div(
      class = "episodic-ov-card-head",
      shiny::tags$span(class = "episodic-ov-card-title", episodic_tr("ov.patients.title", lang = lang)),
      shiny::tags$span(class = "episodic-ov-hint", episodic_tr("ev.card.age_sex", lang = lang))
    ),
    shiny::tags$div(class = "episodic-ov-muted", text),
    pyramid
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ev_place <- function(m, lang) {
  geo <- m$concentration_geo
  rows <- if (!is.null(geo) && !is.null(geo$rows)) utils::head(geo$rows, 4) else NULL
  max_n <- if (!is.null(rows) && nrow(rows) > 0) max(rows$n) else 1
  shiny::tags$div(
    class = "episodic-ov-card episodic-ov-evidence-card",
    shiny::tags$div(
      class = "episodic-ov-card-head",
      shiny::tags$span(class = "episodic-ov-card-title", episodic_tr("ov.place.title", lang = lang)),
      shiny::tags$span(class = "episodic-ov-hint", episodic_tr("ev.card.top_postcodes", lang = lang))
    ),
    if (is.null(rows) || nrow(rows) == 0) {
      shiny::tags$div(class = "episodic-ov-muted", episodic_tr("ev.card.no_postcodes", lang = lang))
    } else {
      lapply(seq_len(nrow(rows)), function(i) {
        shiny::tags$div(
          class = "episodic-ev-pc",
          shiny::tags$span(class = "episodic-ev-pc-label", rows$label[i]),
          shiny::tags$span(class = "episodic-ev-pc-track", shiny::tags$span(style = sprintf("inline-size:%s%%", round(rows$n[i] / max_n * 100)))),
          shiny::tags$span(class = "episodic-ev-pc-n", episodic_format_number(rows$n[i], lang = lang))
        )
      })
    },
    shiny::tags$a(href = "#", class = "episodic-ov-link", `data-ov-tab-open` = "map", episodic_tr("ev.card.open_map", lang = lang))
  )
}

#' The outbreaks of the same pathogen that ran during the epidemic
#' @keywords internal
#' @noRd
episodic_ui_ev_during <- function(m, lang) {
  d <- m$during_outbreaks
  if (is.null(d) || nrow(d) == 0) {
    return(NULL)
  }
  shiny::tags$div(
    class = "episodic-ov-card",
    shiny::tags$div(
      class = "episodic-ov-card-head",
      shiny::tags$span(class = "episodic-ov-card-title", episodic_tr("ev.during.title", lang = lang)),
      shiny::tags$span(class = "episodic-ov-hint", episodic_tr("ev.during.aside", lang = lang))
    ),
    lapply(seq_len(nrow(d)), function(i) {
      shiny::tags$button(
        type = "button",
        class = "episodic-ev-during",
        `data-episodic-outbreak` = d$cluster_id[i],
        shiny::tags$span(class = "episodic-ov-chip episodic-ov-chip-level", episodic_object_ref(d$cluster_id[i], "outbreak", lang = lang)),
        shiny::tags$span(class = "episodic-ev-during-place", d$place[i]),
        shiny::tags$span(class = "episodic-ov-hint", paste(c(d$state_label[i], episodic_ov_count(d$n_cases[i], "case", lang = lang)), collapse = " \u00b7 "))
      )
    })
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ev_unavailable <- function(m, lang) {
  items <- c(
    if (!is.null(m$outlook) && !isTRUE(m$outlook$shown)) {
      episodic_tr("ev.na.outlook", min = m$outlook$min_scored, n = m$outlook$n_scored, lang = lang)
    },
    if (is.null(m$denominator)) episodic_tr("ev.na.tests", lang = lang),
    if (is.null(episodic_ev_rt_latest(m))) episodic_tr("ev.na.rt", lang = lang),
    if (is.null(m$seasons)) episodic_tr("ev.na.seasons", lang = lang),
    if (is.null(m$during_outbreaks) || nrow(m$during_outbreaks) == 0) episodic_tr("ev.na.during", lang = lang)
  )
  if (length(items) == 0) {
    return(NULL)
  }
  shiny::tags$div(
    class = "episodic-ov-unavailable",
    shiny::tags$strong(episodic_tr("ev.na.title", lang = lang)),
    " ",
    paste(items, collapse = " \u00b7 ")
  )
}

# -- Against earlier seasons ----------------------------------------------

#' @keywords internal
#' @noRd
episodic_ui_ev_seasons <- function(m, lang) {
  s <- m$seasons
  limits <- episodic_ev_limits_note(m$thresholds, lang = lang)
  cur <- s$rows[[s$current]]
  earlier <- Filter(function(r) !r$current && r$used, s$rows)
  biggest <- if (length(earlier) > 0) earlier[[which.max(vapply(earlier, function(r) as.numeric(r$cases), numeric(1)))]] else NULL
  peaks <- vapply(earlier, function(r) as.numeric(r$peak), numeric(1))
  typ <- s$typical
  fact <- function(big, text, colour) {
    shiny::tags$div(
      class = "episodic-ev-fact",
      style = sprintf("border-inline-start-color:%s", colour),
      shiny::tags$div(class = "episodic-ev-fact-big", big),
      shiny::tags$div(class = "episodic-ov-muted", text)
    )
  }
  pal <- episodic_palette()
  onset_week <- if (!is.null(m$season) && !is.na(m$season$onset_week_start)) as.integer(format(as.Date(m$season$onset_week_start), "%V")) else NA
  facts <- list(
    fact(
      episodic_ov_count(cur$cases, "case", lang = lang),
      if (!is.null(biggest)) {
        episodic_tr("ev.seasons.f_cases", n = episodic_format_number(biggest$cases, lang = lang), season = biggest$season, lang = lang)
      } else {
        episodic_tr("ev.seasons.f_cases_plain", lang = lang)
      },
      "var(--episodic-primary-line)"
    ),
    fact(
      episodic_tr("ev.seasons.f_peak", n = episodic_format_number(cur$peak, lang = lang), lang = lang),
      if (length(peaks) > 0) {
        episodic_tr("ev.seasons.f_peak_sub", lower = episodic_format_number(min(peaks), lang = lang), upper = episodic_format_number(max(peaks), lang = lang), lang = lang)
      },
      "var(--episodic-ink)"
    ),
    if (!is.na(onset_week)) {
      shift <- m$typical$onset_shift_weeks %||% NA
      fact(
        episodic_tr("ev.seasons.f_onset", week = onset_week, lang = lang),
        if (!is.na(shift)) {
          episodic_tr(
            if (shift > 0) "ev.seasons.f_onset_later" else if (shift < 0) "ev.seasons.f_onset_earlier" else "ev.seasons.f_onset_usual",
            weeks = episodic_ov_count(abs(shift), "week", lang = lang),
            week = m$typical$onset_week,
            lang = lang
          )
        },
        "var(--episodic-primary-bright)"
      )
    },
    if (!is.null(typ) && !is.na(typ$peak_from)) {
      fact(
        if (identical(typ$peak_from, typ$peak_to)) {
          episodic_tr("ev.seasons.f_typical_one", week = typ$peak_from, lang = lang)
        } else {
          episodic_tr("ev.seasons.f_typical", from = typ$peak_from, to = typ$peak_to, lang = lang)
        },
        if (!is.na(typ$peak_after_from)) {
          episodic_tr(
            "ev.seasons.f_typical_sub",
            from = typ$peak_after_from,
            to = typ$peak_after_to,
            n = episodic_ov_num(typ$peak_median, lang = lang),
            lang = lang
          )
        } else {
          episodic_tr("ev.seasons.f_typical_sub_plain", n = episodic_ov_num(typ$peak_median, lang = lang), lang = lang)
        },
        episodic_ui_intensity_colour("medium")
      )
    }
  )
  shiny::tagList(
    shiny::tags$div(
      class = "episodic-ov-card",
      shiny::tags$div(
        class = "episodic-ov-card-head",
        shiny::tags$div(
          shiny::tags$span(class = "episodic-ov-card-title", episodic_tr("ev.seasons.title", n = length(earlier), lang = lang)),
          " ",
          shiny::tags$span(class = "episodic-ov-hint", episodic_tr_taxon("ev.seasons.sub", pathogen = m$short, where = episodic_ev_where(m, lang), lang = lang))
        ),
        episodic_ov_segmented(
          "ev-scale",
          list(sqrt = episodic_tr("ev.seasons.sqrt", lang = lang), linear = episodic_tr("ev.seasons.linear", lang = lang)),
          "linear",
          episodic_tr("ev.seasons.scale_label", lang = lang)
        )
      ),
      shiny::tags$div(class = "episodic-ev-facts", facts),
      shiny::tags$div(class = "episodic-ev-overlay", `data-ev-chart` = "overlay"),
      shiny::tags$div(
        class = "episodic-ov-legend episodic-ev-overlay-legend",
        shiny::tags$span(shiny::tags$span(class = "episodic-ev-line episodic-ev-line-current"), s$current),
        if (length(earlier) > 0) {
          shiny::tags$span(
            shiny::tags$span(class = "episodic-ev-line episodic-ev-line-earlier"),
            if (length(earlier) == 1) earlier[[1]]$season else episodic_tr("ev.seasons.range", from = earlier[[1]]$season, to = earlier[[length(earlier)]]$season, lang = lang)
          )
        },
        if (!is.null(typ)) shiny::tags$span(shiny::tags$span(class = "episodic-ev-line episodic-ev-line-typical"), episodic_tr("ev.seasons.typical_legend", lang = lang)),
        if (!is.null(m$thresholds$intensity)) shiny::tags$span(shiny::tags$span(class = "episodic-ov-swatch episodic-ev-bands-swatch"), shiny::tags$span(episodic_ui_mem_link(episodic_tr("ev.seasons.bands_legend", lang = lang), lang = lang)))
      ),
      if (!is.null(limits)) shiny::tags$div(class = "episodic-ov-hint episodic-ov-curve-note", episodic_ui_mem_link(limits, lang = lang))
    ),
    episodic_ui_ev_season_table(m, lang = lang)
  )
}

#' A season's course as a small line, drawn as SVG on the server
#' @keywords internal
#' @noRd
episodic_ev_spark_svg <- function(n, top, colour, width = 140, height = 18, dash = FALSE) {
  if (all(is.na(n)) || !is.finite(top) || top <= 0) {
    return(NULL)
  }
  x <- (seq_along(n) - 1) / max(1, length(n) - 1) * width
  y <- height - 1 - pmin(n, top) / top * (height - 2)
  keep <- !is.na(n)
  pts <- paste(sprintf("%.1f,%.1f", x[keep], y[keep]), collapse = " ")
  shiny::HTML(sprintf(
    '<svg class="episodic-ev-spark" viewBox="0 0 %d %d" width="%d" height="%d" aria-hidden="true"><polyline points="%s" fill="none" stroke="%s" stroke-width="1.4"%s/></svg>',
    width, height, width, height, pts, colour, if (dash) ' stroke-dasharray="3 2"' else ""
  ))
}

#' @keywords internal
#' @noRd
episodic_ui_ev_season_table <- function(m, lang) {
  s <- m$seasons
  rows <- s$rows
  earlier <- Filter(function(r) !r$current, rows)
  top <- max(c(1, unlist(lapply(rows, function(r) r$n)), s$typical$middle), na.rm = TRUE)
  first <- s$labels[1]
  last <- s$labels[length(s$labels)]
  level_cell <- function(level) {
    if (is.na(level)) {
      return(shiny::tags$td(episodic_tr("misc.dash", lang = lang)))
    }
    shiny::tags$td(
      shiny::tags$span(class = "episodic-ov-swatch", style = sprintf("background:%s", episodic_ui_intensity_colour(level))),
      tolower(episodic_tr(paste0("pathogen.intensity.", level), lang = lang))
    )
  }
  fmt <- function(x) if (is.na(x)) episodic_tr("misc.dash", lang = lang) else episodic_format_number(x, lang = lang)
  row_tag <- function(r) {
    shiny::tags$tr(
      class = if (!r$used) "episodic-ev-row-unused" else NULL,
      `data-ev-season` = r$season,
      tabindex = "0",
      shiny::tags$td(r$season),
      shiny::tags$td(class = "episodic-ev-num", fmt(r$cases)),
      shiny::tags$td(class = "episodic-ev-num", fmt(r$peak)),
      shiny::tags$td(if (is.na(r$peak_week)) episodic_tr("misc.dash", lang = lang) else episodic_ev_week(r$peak_week, lang)),
      shiny::tags$td(episodic_ev_spark_svg(r$n, top, "var(--episodic-muted)")),
      level_cell(r$level)
    )
  }
  cur <- rows[[s$current]]
  typ <- s$typical
  rising <- {
    n <- cur$n[!is.na(cur$n)]
    length(n) >= 2 && n[length(n)] > n[length(n) - 1]
  }
  shiny::tags$div(
    class = "episodic-ov-card",
    shiny::tags$div(
      class = "episodic-ov-card-head",
      shiny::tags$span(class = "episodic-ov-card-title", episodic_tr("ev.table.title", lang = lang)),
      shiny::tags$span(class = "episodic-ov-hint", episodic_tr("ev.table.aside", lang = lang))
    ),
    shiny::tags$table(
      class = "episodic-ev-table",
      shiny::tags$thead(shiny::tags$tr(
        shiny::tags$th(episodic_tr("ev.table.season", lang = lang)),
        shiny::tags$th(class = "episodic-ev-num", episodic_tr("ev.table.cases", lang = lang)),
        shiny::tags$th(class = "episodic-ev-num", episodic_tr("ev.table.peak", lang = lang)),
        shiny::tags$th(episodic_tr("ev.table.peak_week", lang = lang)),
        shiny::tags$th(episodic_tr("ev.table.course", from = first, to = last, lang = lang)),
        shiny::tags$th(episodic_tr("ev.table.highest", lang = lang))
      )),
      shiny::tags$tbody(
        lapply(earlier, row_tag),
        if (!is.null(typ)) {
          shiny::tags$tr(
            class = "episodic-ev-row-typical",
            `data-ev-season` = "typical",
            tabindex = "0",
            shiny::tags$td(episodic_tr("ev.table.typical", lang = lang)),
            shiny::tags$td(""),
            shiny::tags$td(class = "episodic-ev-num", episodic_ov_num(typ$peak, lang = lang)),
            shiny::tags$td(if (!is.na(typ$peak_after_from)) episodic_tr("ev.table.after_onset", from = typ$peak_after_from, to = typ$peak_after_to, lang = lang) else episodic_tr("misc.dash", lang = lang)),
            shiny::tags$td(episodic_ev_spark_svg(typ$middle, top, "var(--episodic-primary-bright)", dash = TRUE)),
            level_cell(typ$level)
          )
        },
        shiny::tags$tr(
          class = "episodic-ev-row-current",
          `data-ev-season` = cur$season,
          tabindex = "0",
          shiny::tags$td(shiny::tags$strong(cur$season)),
          shiny::tags$td(class = "episodic-ev-num", shiny::tags$strong(episodic_tr("ev.table.so_far", n = fmt(cur$cases), lang = lang))),
          shiny::tags$td(class = "episodic-ev-num", shiny::tags$strong(fmt(cur$peak))),
          shiny::tags$td(paste0(
            if (is.na(cur$peak_week)) episodic_tr("misc.dash", lang = lang) else episodic_ev_week(cur$peak_week, lang),
            if (rising && identical(cur$peak_index, max(which(!is.na(cur$n))))) episodic_tr("ev.table.rising", lang = lang) else ""
          )),
          shiny::tags$td(episodic_ev_spark_svg(cur$n, top, "var(--episodic-primary-line)")),
          level_cell(cur$level)
        )
      )
    ),
    shiny::tags$div(
      class = "episodic-ov-hint episodic-ov-curve-note",
      episodic_ui_mem_link(paste(c(
        if (!is.null(m$thresholds$intensity)) {
          th <- m$thresholds
          episodic_tr(
            "ev.table.note",
            n = length(th$seasons_used),
            pre = episodic_ov_num(th$pre_epidemic, lang = lang),
            medium = episodic_ov_num(th$intensity[["medium"]], lang = lang),
            high = episodic_ov_num(th$intensity[["high"]], lang = lang),
            very_high = episodic_ov_num(th$intensity[["very_high"]], lang = lang),
            lang = lang
          )
        },
        vapply(Filter(function(r) !r$current && !r$used, rows), function(r) {
          episodic_tr("ev.table.unused", season = r$season, lang = lang)
        }, character(1)),
        episodic_tr("ev.table.stored", lang = lang)
      ), collapse = " "), lang = lang)
    )
  )
}

# -- Chart values -----------------------------------------------------------

#' The y axis of a chart of weekly counts: its breaks, from 0 to the top
#'
#' Round breaks from the scales package, the axis top being the last. Of
#' the candidate sets (pretty and extended breaks, whole numbers, 4 to 7
#' breaks) the one with the lowest top that still clears the highest
#' value with room for its label is taken, so that the headroom stays
#' within about a quarter (106 cases: 0, 40, 80, 120). Where no set
#' does, the lowest top of 4 to 7 breaks is taken, as more breaks crowd
#' the axis (19 cases: 0 to 25 by 5, not 0 to 22 by 2).
#' @param max The highest value on the chart.
#' @return An integer vector of breaks.
#' @keywords internal
#' @noRd
episodic_ui_axis_breaks <- function(max) {
  max <- suppressWarnings(max(c(max, 0), na.rm = TRUE))
  v <- max(max * 1.08, 4)
  candidates <- c(
    lapply(3:8, function(n) scales::breaks_pretty(n = n)(c(0, v))),
    lapply(3:6, function(n) scales::breaks_extended(n = n, only.loose = TRUE, Q = c(1, 5, 2, 2.5))(c(0, v)))
  )
  candidates <- Filter(function(b) min(b) == 0 && max(b) >= v && all(b == round(b)), candidates)
  top <- vapply(candidates, max, numeric(1))
  k <- lengths(candidates)
  ok <- top <= max(max * 1.25, 5) & k >= 4 & k <= 7
  if (!any(ok)) {
    ok <- k >= 4 & k <= 7
  }
  if (!any(ok)) {
    ok <- top == min(top)
  }
  i <- which(ok)[order(top[ok], k[ok])][1]
  as.integer(candidates[[i]])
}

#' The tooltip of each week in the chart of confirmed cases per week
#'
#' @param w The weekly rows (`week_start`, `n_cases`, and optionally
#'   `counted`, `level`, `incomplete` and the nowcast's `nowcast_low`,
#'   `nowcast_mid`, `nowcast_high`).
#' @param ref The epidemic's reference, for the cases it counted; `NULL`
#'   where the chart is of a pathogen, which counts nothing.
#' @param level_names The intensity bands' names, by level.
#' @keywords internal
#' @noRd
episodic_ev_weekly_tips <- function(w, ref, level_names, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  head <- episodic_ui_chart_tip_week(w$week_start, lang = lang)
  num <- function(x) episodic_ov_num(x, lang = lang)
  vapply(seq_len(nrow(w)), function(i) {
    nowcast <- isTRUE(w$nowcast_mid[i] > w$n_cases[i])
    level <- if (is.null(w$level)) NA_character_ else w$level[i]
    episodic_ui_chart_tip(
      head[i],
      episodic_ov_count(w$n_cases[i], "case", lang = lang),
      # Only a week with cases the epidemic counted: before it began,
      # every week would say that it counted none.
      if (!is.null(ref) && isTRUE(w$counted[i] > 0)) {
        episodic_tr("ev.weekly.tip_counted", n = episodic_format_number(w$counted[i], lang = lang), ref = ref, lang = lang)
      },
      if (!is.na(level)) {
        episodic_tr("ev.weekly.tip_band", band = level_names[[level]], lang = lang)
      },
      if (nowcast) {
        episodic_tr(
          "ov.curve.tip_nowcast",
          mid = num(w$nowcast_mid[i]), low = num(w$nowcast_low[i]), high = num(w$nowcast_high[i]),
          lang = lang
        )
      } else if (isTRUE(w$incomplete[i])) {
        episodic_tr("ev.weekly.tip_incomplete", lang = lang)
      }
    )
  }, character(1))
}

#' The tooltip of each week in the chart of this season against the
#' earlier ones
#'
#' Every season drawn, at the same week: this season, the typical one and
#' each earlier season MEM was fitted on, newest first.
#' @param s The seasons, from `episodic_ev_seasons()`.
#' @keywords internal
#' @noRd
episodic_ev_overlay_tips <- function(s, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  num <- function(x) episodic_ov_num(x, lang = lang)
  drawn <- Filter(function(r) isTRUE(r$used) && !isTRUE(r$current), s$rows)
  # Newest first, as a list of seasons is read.
  drawn <- drawn[order(vapply(drawn, function(r) r$season, character(1)), decreasing = TRUE)]
  current <- Filter(function(r) isTRUE(r$current), s$rows)
  vapply(seq_along(s$labels), function(i) {
    head <- if (is.na(s$season_start)) {
      episodic_tr("chart.tip.week_only", week = s$labels[i], lang = lang)
    } else {
      episodic_ui_chart_tip_week(s$season_start + (i - 1L) * 7L, lang = lang)
    }
    this <- lapply(current, function(r) {
      if (!is.na(r$n[i])) {
        episodic_tr("ev.seasons.tip_this", season = r$season, count = episodic_ov_count(r$n[i], "case", lang = lang), lang = lang)
      }
    })
    typical <- if (!is.null(s$typical) && !is.na(s$typical$middle[i])) {
      episodic_tr(
        "ev.seasons.tip_typical",
        n = num(s$typical$middle[i]), lower = num(s$typical$lower[i]), upper = num(s$typical$upper[i]),
        lang = lang
      )
    }
    earlier <- lapply(drawn, function(r) {
      if (!is.na(r$n[i])) sprintf("%s: %s", r$season, episodic_format_number(r$n[i], lang = lang))
    })
    episodic_ui_chart_tip(head, this, typical, earlier)
  }, character(1))
}

#' The values the browser draws the epidemic's charts from
#'
#' @param counted Whether the weekly bars show which cases the epidemic
#'   counted: on the Epidemics screen, not on the Pathogens screen.
#' @keywords internal
#' @noRd
episodic_ev_chart_json <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE"), counted = TRUE) {
  w <- m$weekly
  th <- m$thresholds
  th_json <- function(th) {
    if (!is.null(th$pre_epidemic)) {
      list(pre = th$pre_epidemic, medium = th$intensity[["medium"]], high = th$intensity[["high"]], very_high = th$intensity[["very_high"]])
    }
  }
  # The axes reach the start threshold also in a season that stays below
  # it: how far below is what the line is there to show.
  start_of <- function(th) suppressWarnings(as.numeric(th$pre_epidemic))
  levels <- c("low", "medium", "high", "very_high", "baseline")
  colours <- stats::setNames(lapply(levels, episodic_ui_intensity_colour), levels)
  level_names <- stats::setNames(lapply(levels, function(lv) tolower(episodic_tr(paste0("pathogen.intensity.", lv), lang = lang))), levels)
  s <- m$seasons
  overlay <- if (!is.null(s)) {
    list(
      current = s$current,
      labels = s$labels,
      start = if (is.na(s$season_start)) NULL else format(s$season_start),
      onset = if (is.na(s$onset_index)) NULL else s$onset_index,
      seasons = unname(lapply(s$rows, function(r) list(season = r$season, current = r$current, used = r$used, n = r$n))),
      typical = if (!is.null(s$typical)) {
        list(middle = s$typical$middle, lower = s$typical$lower, upper = s$typical$upper, onset = s$typical$onset_index)
      },
      tips = episodic_ev_overlay_tips(s, lang = lang),
      thresholds = if (!is.null(m$overlay_thresholds)) th_json(m$overlay_thresholds)
    )
  }
  tips <- episodic_ev_weekly_tips(w, if (isTRUE(counted)) m$ref, level_names, lang = lang)
  months <- vapply(sprintf("%02d", 1:12), function(k) episodic_tr(paste0("date.month.", k), lang = lang), character(1))
  jsonlite::toJSON(
    list(
      id = m$id,
      ref = m$ref,
      weeks = lapply(seq_len(nrow(w)), function(i) {
        list(
          d = format(w$week_start[i]),
          w = w$week[i],
          n = w$n_cases[i],
          c = w$counted[i],
          inc = isTRUE(w$incomplete[i]),
          e = if (isTRUE(w$nowcast_mid[i] > w$n_cases[i])) {
            list(low = w$nowcast_low[i], mid = w$nowcast_mid[i], high = w$nowcast_high[i])
          },
          l = if (is.na(w$level[i])) NULL else w$level[i],
          tip = tips[i]
        )
      }),
      thresholds = th_json(th),
      colours = colours,
      levels = level_names,
      overlay = overlay,
      axis = list(
        weekly = episodic_ui_axis_breaks(max(w$n_cases, w$nowcast_high, start_of(th), 0, na.rm = TRUE)),
        overlay = if (!is.null(s)) {
          shown <- Filter(function(r) isTRUE(r$used) || isTRUE(r$current), s$rows)
          values <- suppressWarnings(as.numeric(unlist(c(lapply(shown, function(r) r$n), s$typical$upper, start_of(m$overlay_thresholds %||% th)))))
          episodic_ui_axis_breaks(max(c(values, 0), na.rm = TRUE))
        }
      ),
      months = unname(months),
      t = list(
        very_high_from = episodic_tr("ev.weekly.very_high_from", lang = lang),
        start_threshold = episodic_tr("ev.weekly.start_threshold", lang = lang),
        # The language's decimal mark, for the numbers the browser writes.
        decimal = substr(episodic_format_number(1.5, digits = 1, lang = lang), 2, 2),
        week = episodic_tr("ev.week_short", lang = lang),
        typical_onset = episodic_tr("ev.seasons.typical_onset", lang = lang),
        now = episodic_tr("ev.seasons.now", lang = lang)
      )
    ),
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = 4
  )
}

# -- Assessment pane --------------------------------------------------------

#' The season declarations, recorded apart from the classification
#' @keywords internal
#' @noRd
episodic_ev_declarations <- c("season_started", "season_not_yet", "season_ended")

#' Phrases the rationale can be started from, taken from the epidemic
#' @keywords internal
#' @noRd
episodic_ev_suggestions <- function(m, lang) {
  level <- m$course$latest_level %||% NA_character_
  rt <- episodic_ev_rt_latest(m)
  c(
    if (!is.na(level) && level != "baseline") {
      episodic_tr("ev.as.sug_intensity", band = tolower(episodic_tr(paste0("pathogen.intensity.", level), lang = lang)), lang = lang)
    },
    if (!is.null(rt)) {
      episodic_tr(
        "ev.headline.rt",
        rt = episodic_format_number(rt$mean, digits = 2, lang = lang),
        lower = episodic_format_number(rt$lower, digits = 2, lang = lang),
        upper = episodic_format_number(rt$upper, digits = 2, lang = lang),
        lang = lang
      )
    },
    if (!is.null(m$concentration) && m$concentration$n_institutions > 0) {
      episodic_tr("ov.as.sug_places", n = m$concentration$n_institutions, lang = lang)
    }
  )
}

#' The season declaration, with MEM's onset as its evidence
#' @keywords internal
#' @noRd
episodic_ui_ev_declaration <- function(m, lang) {
  if (is.null(m$season)) {
    return(NULL)
  }
  onset <- as.Date(m$season$onset_week_start)
  typical_week <- m$typical$onset_week %||% NA
  evidence <- if (length(onset) == 1 && !is.na(onset)) {
    paste0(
      episodic_tr("ev.as.onset", week = as.integer(format(onset, "%V")), date = episodic_ov_day(onset, lang = lang), lang = lang),
      if (!is.na(typical_week)) episodic_tr("ev.as.onset_typical", week = typical_week, lang = lang) else "."
    )
  } else {
    episodic_tr("ev.as.no_onset", lang = lang)
  }
  shiny::tags$div(
    class = "episodic-ev-declare",
    shiny::tags$div(
      class = "episodic-ov-assess-head",
      shiny::tags$span(class = "episodic-ov-cap", episodic_tr("ev.as.declaration", lang = lang)),
      shiny::tags$span(
        class = "episodic-ev-declare-chosen",
        `data-ov-template` = episodic_tr("ev.as.to_record", lang = lang)
      )
    ),
    shiny::tags$div(class = "episodic-ev-declare-text", episodic_ui_mem_link(paste(evidence, episodic_tr("ev.as.apart", lang = lang)), lang = lang)),
    shiny::tags$div(
      class = "episodic-ev-declare-buttons",
      lapply(episodic_ev_declarations, function(d) {
        shiny::tags$button(
          type = "button",
          class = "episodic-ov-btn episodic-ev-declare-btn",
          `data-ov-declare` = d,
          `data-ov-label` = episodic_tr(paste0("verdict.", d), lang = lang),
          `aria-pressed` = "false",
          episodic_tr(paste0("verdict.", d), lang = lang)
        )
      })
    )
  )
}
