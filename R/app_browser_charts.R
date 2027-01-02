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

# The charts the browser draws for the panels below the main ones: Rt, tests
# and positivity, and the multi-year trend. R sends the values, the axes and
# every text already formatted in the session language;
# `www/episodic-charts.js` only draws them.

#' A chart drawn in the browser
#'
#' @param type `"rt"`, `"tests"` or `"trend"`.
#' @param data The values, from one of the `episodic_ui_*_values()` functions.
#' @param label What the chart shows, for screen readers.
#' @param height Height in pixels.
#' @return A `shiny::tags` element.
#' @keywords internal
#' @noRd
episodic_ui_browser_chart <- function(type, data, label, height = 230) {
  json <- jsonlite::toJSON(
    data,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = 6
  )
  shiny::tags$div(
    class = "episodic-chart",
    `data-episodic-chart` = type,
    `data-height` = height,
    `data-label` = label,
    style = sprintf("min-block-size:%dpx;", as.integer(height)),
    shiny::tags$script(
      type = "application/json",
      shiny::HTML(gsub("</", "<\\/", json, fixed = TRUE))
    )
  )
}

#' The legend above a browser-drawn chart
#'
#' @param ... Named by the entry's kind, a class suffix in `episodic.css`
#'   (`line`, `dash`, `band`, `bars`, `points`); each value is its text.
#' @keywords internal
#' @noRd
episodic_ui_chart_legend <- function(...) {
  items <- list(...)
  shiny::tags$div(
    class = "episodic-ov-legend episodic-ov-legend-start",
    lapply(names(items), function(kind) {
      shiny::tags$span(
        shiny::tags$span(class = paste0("episodic-chart-key episodic-chart-key-", kind)),
        items[[kind]]
      )
    })
  )
}

#' Days since the first date, which is where a value sits on the x axis
#' @keywords internal
#' @noRd
episodic_ui_chart_days <- function(dates, from = min(dates, na.rm = TRUE)) {
  as.integer(as.Date(dates) - as.Date(from))
}

#' The week axis of a browser-drawn chart
#' @keywords internal
#' @noRd
episodic_ui_chart_week_ticks <- function(week_starts, lang) {
  axis <- episodic_chart_week_axis(week_starts, lang = lang)
  data.frame(
    x = episodic_ui_chart_days(axis$breaks, min(week_starts)),
    label = axis$labels
  )
}

#' The values of the Rt chart
#'
#' On a log2 scale labelled in Rt itself, so that a doubling and a halving
#' sit equally far from 1. A credible interval that reaches zero has no
#' logarithm and runs off the bottom of the chart, which is what it means.
#'
#' @param rt A data frame with `window_end`, `mean`, `lower`, `upper`.
#' @param lang Session language.
#' @return A list for `episodic_ui_browser_chart()`.
#' @keywords internal
#' @noRd
episodic_ui_rt_values <- function(rt, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  rt <- rt[order(as.Date(rt$window_end)), , drop = FALSE]
  dates <- as.Date(rt$window_end)
  log2_or_na <- function(x) {
    x <- as.numeric(x)
    ifelse(!is.na(x) & x > 0, log2(pmax(x, .Machine$double.xmin)), NA_real_)
  }
  shown <- log2_or_na(c(rt$mean, rt$lower, rt$upper))
  axis <- episodic_chart_rt_axis(shown, lang = lang, log_estimates = log2_or_na(rt$mean))
  bottom <- axis$limits[1]
  # Zero is a value, drawn at the bottom; a missing one is not drawn.
  place <- function(x) {
    y <- log2_or_na(x)
    y[!is.na(x) & as.numeric(x) <= 0] <- bottom
    y
  }
  number <- function(x) episodic_format_number(as.numeric(x), digits = 2, fixed = TRUE, lang = lang)
  every <- max(1L, as.integer(ceiling(length(dates) / 10)))
  at <- seq(1L, length(dates), by = every)
  months <- episodic_chart_month_abbrevs(lang)
  list(
    y = list(at = axis$breaks, label = axis$labels),
    ticks = data.frame(
      x = episodic_ui_chart_days(dates)[at],
      # Over more than about a year and a half, as on the week axis: the
      # month and its year, as a day and month no longer say which year.
      label = if (length(dates) > 0 && as.numeric(max(dates) - min(dates)) > 550) {
        sprintf("%s\n%s", months[as.integer(format(dates[at], "%m"))], format(dates[at], "%Y"))
      } else {
        paste(
          as.integer(format(dates[at], "%d")),
          months[as.integer(format(dates[at], "%m"))]
        )
      }
    ),
    points = data.frame(
      x = episodic_ui_chart_days(dates),
      mid = place(rt$mean),
      low = place(rt$lower),
      high = place(rt$upper),
      # Each estimate is over the seven days that end on its date
      # (`episodic_compute_rt()`), so the heading names the days.
      tip = vapply(seq_along(dates), function(i) {
        episodic_ui_chart_tip(
          episodic_format_date_range(dates[i] - 6L, dates[i], lang = lang),
          if (!is.na(rt$mean[i])) paste("Rt", number(rt$mean[i])),
          if (!is.na(rt$lower[i]) && !is.na(rt$upper[i])) {
            episodic_tr("ev.kpi.rt_cri", lower = number(rt$lower[i]), upper = number(rt$upper[i]), lang = lang)
          }
        )
      }, character(1))
    )
  )
}

#' The text of a chart's tooltip
#'
#' One line each, the first the heading; a line that is `NULL`, `NA` or
#' empty is left out, so that a value that is not there is not shown as
#' one. `www/episodic-charts.js` shows it.
#'
#' @param head The heading, usually the date or the week.
#' @param ... The lines under it.
#' @return One string, the lines separated by a newline.
#' @keywords internal
#' @noRd
episodic_ui_chart_tip <- function(head, ...) {
  lines <- unlist(list(head, ...), use.names = FALSE)
  lines <- lines[!is.na(lines) & nzchar(lines)]
  paste(lines, collapse = "\n")
}

#' The heading of a tooltip about one week
#'
#' The week number as the screens give it (ISO 8601), with the date of its
#' Monday.
#' @keywords internal
#' @noRd
episodic_ui_chart_tip_week <- function(week_start, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  week_start <- as.Date(week_start)
  vapply(seq_along(week_start), function(i) {
    episodic_tr(
      "chart.tip.week",
      week = as.integer(format(week_start[i], "%V")),
      date = episodic_format_date(week_start[i], lang = lang),
      lang = lang
    )
  }, character(1))
}

#' The values of the tests and positivity chart
#'
#' Positivity has its own axis, up to the highest the series reaches: on
#' 0-100%, a change from 2% to 6% would be a flat line. A positivity above
#' 100% is not drawn: the test volumes then do not cover every case, and it
#' is not a measurement. A week without test volume stays empty, and with no
#' positivity in any week its axis is left out.
#'
#' @param series A data frame with `week_start`, `n_tests`, `positivity`.
#' @param lang Session language.
#' @return A list for `episodic_ui_browser_chart()`.
#' @keywords internal
#' @noRd
episodic_ui_tests_values <- function(series, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  weeks <- as.Date(series$week_start)
  tests <- as.numeric(series$n_tests)
  positivity <- as.numeric(series$positivity) * 100
  positivity[!is.finite(positivity) | positivity > 100] <- NA_real_
  measured <- !all(is.na(positivity))
  # Every measured week at 0% is a measurement, along the bottom.
  highest <- if (measured) max(positivity, na.rm = TRUE) else NA_real_
  if (isTRUE(highest <= 0)) {
    highest <- 100
  }
  y <- episodic_ui_axis_breaks(max(c(tests, 0), na.rm = TRUE))
  right <- if (measured) pretty(c(0, highest), n = length(y) - 1)
  number <- function(x, ...) episodic_format_number(x, lang = lang, ...)
  tests_label <- episodic_tr("panel.denominator.legend_tests", lang = lang)
  positivity_label <- episodic_tr("panel.denominator.legend_positivity", lang = lang)
  # The positives the positivity is computed from, where the series
  # carries them: a percentage of a handful of tests reads differently
  # from the same percentage of hundreds.
  positives <- if (!is.null(series$n_cases)) as.numeric(series$n_cases) else rep(NA_real_, length(weeks))
  head <- episodic_ui_chart_tip_week(weeks, lang = lang)
  tip <- vapply(seq_along(weeks), function(i) {
    episodic_ui_chart_tip(
      head[i],
      if (!is.na(tests[i])) sprintf("%s: %s", tests_label, number(tests[i])),
      if (!is.na(tests[i]) && !is.na(positives[i])) {
        episodic_tr("panel.denominator.tip_positives", count = episodic_ov_count(positives[i], "positive", lang = lang), lang = lang)
      },
      if (!is.na(positivity[i])) sprintf("%s: %s", positivity_label, number(positivity[i], digits = 1))
    )
  }, character(1))
  list(
    y = list(at = y, label = number(y)),
    right = if (measured) list(at = right, label = number(right)),
    ticks = episodic_ui_chart_week_ticks(weeks, lang),
    points = data.frame(
      x = episodic_ui_chart_days(weeks),
      bar = tests,
      line = positivity,
      tip = tip
    )
  )
}

#' The values of the multi-year trend chart
#'
#' @param trend A data frame with `week_start`, `n_cases`, `expected` and
#'   `upperbound`.
#' @param lang Session language.
#' @return A list for `episodic_ui_browser_chart()`.
#' @keywords internal
#' @noRd
episodic_ui_trend_values <- function(trend, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  weeks <- as.Date(trend$week_start)
  y <- episodic_ui_axis_breaks(max(c(trend$n_cases, trend$expected, trend$upperbound, 0), na.rm = TRUE))
  number <- function(x, ...) episodic_format_number(as.numeric(x), lang = lang, ...)
  line <- function(key, x, ...) {
    ifelse(
      is.na(x),
      "",
      sprintf("%s: %s", episodic_tr(paste0("panel.trend.legend_", key), lang = lang), number(x, ...))
    )
  }
  observed <- as.numeric(trend$n_cases)
  upper <- as.numeric(trend$upperbound)
  above <- !is.na(observed) & !is.na(upper) & observed > upper
  list(
    y = list(at = y, label = number(y)),
    ticks = episodic_ui_chart_week_ticks(weeks, lang),
    points = data.frame(
      x = episodic_ui_chart_days(weeks),
      n = as.numeric(trend$n_cases),
      expected = as.numeric(trend$expected),
      upper = as.numeric(trend$upperbound),
      tip = vapply(seq_along(weeks), function(i) {
        episodic_ui_chart_tip(
          episodic_ui_chart_tip_week(weeks[i], lang = lang),
          line("observed", observed[i]),
          line("expected", trend$expected[i], digits = 1),
          line("upperbound", upper[i], digits = 1),
          if (above[i]) episodic_tr("panel.trend.tip_above", lang = lang)
        )
      }, character(1))
    )
  )
}

#' The Rt chart, for every screen that shows one
#' @keywords internal
#' @noRd
episodic_ui_rt_plot <- function(rt, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  episodic_ui_browser_chart(
    "rt",
    episodic_ui_rt_values(rt, lang = lang),
    label = episodic_tr("panel.rt.title", lang = lang)
  )
}

#' The tests and positivity chart with its legend
#' @keywords internal
#' @noRd
episodic_ui_tests_plot <- function(series, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  values <- episodic_ui_tests_values(series, lang = lang)
  legend <- list(bars = episodic_tr("panel.denominator.legend_tests", lang = lang))
  if (!is.null(values$right)) {
    legend$points <- episodic_tr("panel.denominator.legend_positivity", lang = lang)
  }
  shiny::tagList(
    do.call(episodic_ui_chart_legend, legend),
    episodic_ui_browser_chart(
      "tests",
      values,
      label = episodic_tr("panel.denominator.title", lang = lang)
    )
  )
}

#' The multi-year trend chart with its legend
#' @keywords internal
#' @noRd
episodic_ui_trend_plot <- function(trend, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  shiny::tagList(
    episodic_ui_chart_legend(
      line = episodic_tr("panel.trend.legend_observed", lang = lang),
      dash = episodic_tr("panel.trend.legend_expected", lang = lang),
      band = episodic_tr("panel.trend.legend_upperbound", lang = lang)
    ),
    episodic_ui_browser_chart(
      "trend",
      episodic_ui_trend_values(trend, lang = lang),
      label = episodic_tr("panel.trend.title", lang = lang)
    )
  )
}
