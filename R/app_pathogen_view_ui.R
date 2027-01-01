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

# The Pathogens screen's three panes, in the style of the Outbreaks,
# Epidemics and Institutions screens. The weekly chart and the earlier
# seasons are drawn by the Epidemics screen's own chart code
# (episodic-epidemic.js), against the same MEM bands.

#' A number with its sign, as a percentage
#' @keywords internal
#' @noRd
episodic_pv_pct <- function(x, lang) {
  if (is.na(x)) {
    return(NA_character_)
  }
  r <- round(x)
  paste0(if (r > 0) "+" else if (r < 0) "\u2212" else "", episodic_format_number(abs(r), lang = lang), "%")
}

#' An ISO week as "week 43", or "week 43 (2024)" outside the year of `current`
#'
#' The year is the ISO week's own: the week starting 30 December 2024 is
#' "week 1 (2025)", never week 1 with the year of its Monday.
#' @param monday The week's Monday.
#' @keywords internal
#' @noRd
episodic_pv_week <- function(monday, current = NULL, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  monday <- as.Date(monday)
  week <- as.integer(format(monday, "%V"))
  year <- format(monday, "%G")
  if (!is.null(current) && !is.na(current) && year != format(as.Date(current), "%G")) {
    return(episodic_tr("pv.week_year", week = week, year = year, lang = lang))
  }
  episodic_tr("pv.side.week", week = week, lang = lang)
}

#' A run of seasons by its first and last, both included: "2022/2023 t/m 2024/2025"
#' @keywords internal
#' @noRd
episodic_pv_seasons_span <- function(seasons, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (length(seasons) == 1 || identical(seasons[1], seasons[length(seasons)])) {
    return(seasons[1])
  }
  episodic_tr("pv.seasons_span", from = seasons[1], to = seasons[length(seasons)], lang = lang)
}

#' A pathogen's name with its taxon in italics, as HTML
#' @keywords internal
#' @noRd
episodic_pv_name_html <- function(name, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  shiny::HTML(episodic_ui_italicise_taxon(name, lang = lang))
}

#' The headline's sentences, by the approved rules
#'
#' @param m `episodic_pv_model()`'s result.
#' @param lang Session language.
#' @return A list of sentences: strings, or HTML where a sentence names a
#'   signal by its reference.
#' @keywords internal
#' @noRd
episodic_pv_headline <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  out <- list()
  sub <- logical(0)
  # `below`: a sentence for the grey line beneath the headline rather than
  # the headline itself (the open signals and how many are unassessed).
  add <- function(x, below = FALSE) {
    out[[length(out) + 1L]] <<- x
    sub[length(sub) + 1L] <<- below
  }
  w <- m$weekly
  num <- function(x) episodic_ov_num(x, lang = lang)
  if (m$n_period == 0) {
    add(episodic_tr("pv.h.none", lang = lang))
  } else if (nrow(w) > 0) {
    if (m$present) {
      latest <- w[w$week_start == m$last_week, , drop = FALSE]
      if (nrow(latest) == 1) {
        add(episodic_tr(
          "pv.h.week",
          day = episodic_ov_day(latest$week_start, lang = lang, current = m$asof),
          count = episodic_ov_count(latest$n_cases, "case", lang = lang),
          lang = lang
        ))
      }
    } else {
      peak <- w[which.max(w$n_cases), , drop = FALSE]
      add(episodic_tr(
        "pv.h.peak",
        day = episodic_ov_day(peak$week_start, lang = lang, current = m$asof),
        count = episodic_ov_count(peak$n_cases, "case", lang = lang),
        lang = lang
      ))
    }
    if (!is.null(m$earlier) && m$earlier$n > 0) {
      pct <- (m$n_period - m$earlier$n) / m$earlier$n * 100
      span <- episodic_tr(paste0("pv.h.span.", m$kind), lang = lang)
      ref <- if (!is.na(m$earlier$label)) {
        episodic_tr("pv.h.ref.season", season = m$earlier$label, lang = lang)
      } else {
        episodic_tr("pv.h.ref.year", lang = lang)
      }
      key <- if (round(pct) < 0) "pv.h.cmp.fewer" else if (round(pct) > 0) "pv.h.cmp.more" else "pv.h.cmp.same"
      add(episodic_tr(
        key,
        count = episodic_ov_count(m$n_period, "case", lang = lang),
        span = span,
        pct = episodic_format_number(abs(round(pct)), lang = lang),
        ref = ref,
        lang = lang
      ))
    }
  }

  mem <- m$mem
  th <- mem$thresholds
  case <- mem$case %||% NA_character_
  if (!is.na(case)) {
    if (case == "first") {
      add(episodic_tr("pv.h.mem.first", x = num(th$pre_epidemic), lang = lang))
    } else if (case == "above") {
      add(episodic_tr(
        "pv.h.mem.above",
        week = mem$since_week,
        band = episodic_tr(paste0("ev.band.", mem$band %||% "baseline"), lang = lang),
        lang = lang
      ))
    } else if (case == "below") {
      add(episodic_tr("pv.h.mem.below", x = num(th$pre_epidemic), lang = lang))
    } else if (case == "back_below") {
      add(episodic_tr("pv.h.mem.back_below", x = num(th$post_epidemic), week = mem$since_week, lang = lang))
    } else if (case == "past_above") {
      add(episodic_tr(
        "pv.h.mem.past_above",
        from = episodic_pv_week(mem$from_monday, current = m$asof, lang = lang),
        to = episodic_pv_week(mem$to_monday, current = m$asof, lang = lang),
        week = episodic_pv_week(mem$peak_monday, current = m$asof, lang = lang),
        band = episodic_tr(paste0("ev.band.", mem$peak_band %||% "baseline"), lang = lang),
        lang = lang
      ))
    } else if (case == "past_never") {
      add(episodic_tr("pv.h.mem.past_never", x = num(th$pre_epidemic), lang = lang))
    }
    if (case %in% c("first", "above") && !is.null(mem$onset_shift) && !is.na(mem$onset_shift) && !is.na(m$pathogen$typical_onset_week)) {
      shift <- mem$onset_shift
      key <- if (shift > 0) "pv.h.mem.later" else if (shift < 0) "pv.h.mem.earlier" else "pv.h.mem.usual"
      add(episodic_tr(
        key,
        weeks = episodic_ov_count(abs(shift), "week", lang = lang),
        week = m$pathogen$typical_onset_week,
        lang = lang
      ))
    }
  }

  d <- m$declaration
  if (!is.null(d)) {
    add(episodic_tr_html(
      paste0("pv.h.decl.", d$verdict),
      who = if (nzchar(d$who)) d$who else episodic_tr("pv.someone", lang = lang),
      day = episodic_ov_day(d$day, lang = lang, current = m$asof),
      html = list(ref = episodic_ui_cluster_link(episodic_object_ref(d$cluster_id, "epidemic", lang = lang), d$cluster_id, scale = "epidemic", lang = lang)),
      lang = lang
    ))
  } else if (!episodic_single_institution() && m$seasonal && m$present && case %in% c("first", "above", "back_below")) {
    add(episodic_tr("pv.h.decl.none", lang = lang))
  }

  if (m$present) {
    open <- m$open
    if (nrow(open) > 0) {
      levels <- c("pathogen_ward", "pathogen_institution", "pathogen_area", "pathogen_province", "pathogen_region")
      parts <- character(0)
      for (lv in levels) {
        for (sc in c("outbreak", "epidemic")) {
          k <- sum(open$level == lv & open$scale == sc)
          if (k > 0) {
            parts <- c(parts, episodic_tr("pv.h.open_at", count = episodic_ov_count(k, sc, lang = lang), level = episodic_tr(paste0("pv.level.", lv), lang = lang), lang = lang))
          }
        }
      }
      parts <- if (length(parts) > 1) {
        paste0(paste(parts[-length(parts)], collapse = ", "), episodic_tr("pv.and", lang = lang), parts[length(parts)])
      } else {
        parts
      }
      if (!episodic_single_institution() && !any(open$level == "pathogen_region")) {
        parts <- episodic_tr("pv.h.open_no_region", list = parts, lang = lang)
      }
      add(episodic_tr("pv.h.open", list = parts, lang = lang), below = TRUE)
      k <- sum(is.na(open$verdict))
      if (k > 0) {
        add(if (nrow(open) == 1) {
          episodic_tr("pv.h.unassessed_one", lang = lang)
        } else if (k == nrow(open)) {
          episodic_tr("pv.h.unassessed_all", n = episodic_format_number(nrow(open), lang = lang), lang = lang)
        } else {
          episodic_tr("pv.h.unassessed", done = episodic_format_number(k, lang = lang), n = episodic_format_number(nrow(open), lang = lang), lang = lang)
        }, below = TRUE)
      }
    } else if (nrow(m$signals) == 0) {
      add(episodic_tr(if (episodic_single_institution()) "pv.h.no_outbreaks" else "pv.h.no_signals", lang = lang))
    }
  } else if (nrow(m$signals) > 0) {
    s <- m$signals
    counts <- c(
      if (any(s$scale == "outbreak")) episodic_ov_count(sum(s$scale == "outbreak"), "outbreak", lang = lang),
      if (any(s$scale == "epidemic")) episodic_ov_count(sum(s$scale == "epidemic"), "epidemic", lang = lang)
    )
    confirmed <- sum(s$verdict == "confirmed_epidemic", na.rm = TRUE)
    add(if (confirmed > 0) {
      episodic_tr("pv.h.period_signals", list = paste(counts, collapse = episodic_tr("pv.and", lang = lang)), n = episodic_format_number(confirmed, lang = lang), lang = lang)
    } else {
      episodic_tr("pv.h.period_signals_plain", list = paste(counts, collapse = episodic_tr("pv.and", lang = lang)), lang = lang)
    })
  } else {
    add(episodic_tr(if (episodic_single_institution()) "pv.h.no_outbreaks" else "pv.h.no_signals", lang = lang))
  }
  structure(out, below = sub)
}

# -- Rail ----------------------------------------------------------------------

#' The Pathogens screen's rail
#'
#' The pathogens with cases in the last eight weeks or an open signal,
#' most active first: by MEM intensity band, then open signals, then
#' cases. The others are counted beneath, and found with the find box,
#' so that an instance with hundreds of pathogens lists the few that
#' matter now.
#'
#' @param data `episodic_app_pathogens()`'s result.
#' @param lang Session language.
#' @return A `shiny::tagList`.
#' @keywords internal
#' @noRd
episodic_ui_pv_rail <- function(data, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  p <- data$pathogens
  shown <- p[p$active, , drop = FALSE]
  n_hidden <- sum(!p$active)
  # Sent in alphabetical order, the rail's default; `data-pv-top` keeps
  # the activity order for the other sort.
  shown$activity_rank <- nrow(shown) - seq_len(nrow(shown))
  shown <- shown[order(tolower(shown$short)), , drop = FALSE]
  rows <- lapply(seq_len(nrow(shown)), function(i) {
    r <- shown[i, , drop = FALSE]
    chip <- if (!is.na(r$band)) {
      shiny::tags$span(
        class = paste("episodic-pv-band", if (r$band == "baseline") "episodic-pv-band-below"),
        style = if (r$band != "baseline") {
          fill <- episodic_ui_intensity_colour(r$band)
          sprintf("background:%s;color:%s", fill, episodic_ui_text_on(fill))
        },
        episodic_tr(paste0("pathogen.intensity.", r$band), lang = lang)
      )
    }
    change <- episodic_pv_pct(r$change, lang)
    signals <- shiny::tagList(
      if (!is.na(r$top_epidemic)) {
        shiny::tagList(
          episodic_ui_cluster_link(episodic_object_ref(r$top_epidemic, "epidemic", lang = lang), r$top_epidemic, scale = "epidemic", lang = lang),
          " ", episodic_tr("pv.rail.open", lang = lang)
        )
      },
      if (!is.na(r$top_epidemic) && r$n_open_outbreaks > 0) " \u00b7 ",
      if (r$n_open_outbreaks > 0) episodic_tr("pv.rail.outbreaks", count = episodic_ov_count(r$n_open_outbreaks, "outbreak", lang = lang), lang = lang)
    )
    shiny::tags$div(
      class = "episodic-rail-item episodic-ov-row episodic-pv-row",
      role = "link",
      tabindex = "0",
      `data-pv-row` = r$stream_id,
      `data-pv-name` = tolower(r$short),
      `data-pv-top` = r$activity_rank,
      `data-pv-seasonal` = if (isTRUE(r$seasonal)) "1" else "0",
      `data-pv-signals` = if (r$n_open_outbreaks + r$n_open_epidemics > 0) "1" else "0",
      `data-pv-find` = tolower(paste(r$short, r$pathogen, episodic_pathogen_display_name(r$pathogen, lang = lang))),
      shiny::tags$div(
        class = "episodic-ov-row-body",
        shiny::tags$div(
          class = "episodic-ov-row-line",
          shiny::tags$span(class = "episodic-ov-row-place episodic-pv-name", episodic_pv_name_html(r$short, lang = lang)),
          chip
        ),
        shiny::tags$div(
          class = "episodic-ov-row-line episodic-ov-row-sub",
          shiny::tags$span(class = "episodic-ov-row-n", episodic_ov_count(r$n_8w, "case", lang = lang)),
          episodic_ui_in_spark(
            r$spark[[1]],
            w = 72, h = 18,
            tip = episodic_ui_spark_tip(r$spark[[1]], "chart.tip.spark_weeks", lang = lang)
          ),
          # A year-on-year change says something only of a seasonal
          # pathogen; the others show their eight weeks alone.
          if (isTRUE(r$seasonal)) {
            shiny::tags$span(
              class = paste(
                "episodic-pv-change",
                if (!is.na(r$change) && round(r$change) > 0) "episodic-pv-up",
                if (!is.na(r$change) && round(r$change) < 0) "episodic-pv-down"
              ),
              title = episodic_tr("pv.rail.change_title", lang = lang),
              if (is.na(change)) episodic_tr("misc.dash", lang = lang) else change
            )
          } else {
            shiny::tags$span(class = "episodic-pv-change", `aria-hidden` = "true")
          }
        ),
        if (r$n_open_outbreaks + r$n_open_epidemics > 0) {
          shiny::tags$div(class = "episodic-ov-row-line episodic-pv-signals", signals)
        }
      )
    )
  })
  n_seasonal <- sum(shown$seasonal)
  n_signals <- sum(shown$n_open_outbreaks + shown$n_open_epidemics > 0)
  shiny::tagList(
    shiny::tags$div(
      class = "episodic-ov-rail-head",
      shiny::tags$div(
        class = "episodic-ov-rail-title",
        shiny::tags$span(class = "episodic-ov-cap", episodic_tr("nav.pathogens", lang = lang)),
        shiny::tags$span(
          class = "episodic-ov-seg",
          role = "group",
          `data-pv-seg` = "sort",
          shiny::tags$button(type = "button", `data-value` = "activity", `aria-pressed` = "false", episodic_tr("pv.rail.sort_activity", lang = lang)),
          shiny::tags$button(type = "button", `data-value` = "az", `aria-pressed` = "true", episodic_tr("pv.rail.sort_az", lang = lang))
        )
      ),
      if (nrow(p) > 12) {
        shiny::tags$input(
          type = "search",
          id = "episodic-pv-find",
          class = "episodic-in-find",
          placeholder = episodic_tr("pv.rail.find", lang = lang),
          `aria-label` = episodic_tr("pv.rail.find", lang = lang)
        )
      },
      shiny::tags$div(
        class = "episodic-ov-filters",
        shiny::tags$button(
          type = "button", class = "episodic-ov-chip episodic-ov-filter", `data-pv-filter` = "all", `aria-pressed` = "true",
          episodic_tr("pv.rail.all", n = episodic_format_number(nrow(shown), lang = lang), lang = lang)
        ),
        if (n_seasonal > 0) {
          shiny::tags$button(
            type = "button", class = "episodic-ov-chip episodic-ov-filter", `data-pv-filter` = "seasonal", `aria-pressed` = "false",
            episodic_tr("pv.rail.seasonal", n = episodic_format_number(n_seasonal, lang = lang), lang = lang)
          )
        },
        shiny::tags$button(
          type = "button", class = "episodic-ov-chip episodic-ov-filter", `data-pv-filter` = "signals", `aria-pressed` = "false",
          episodic_tr("pv.rail.with_signals", n = episodic_format_number(n_signals, lang = lang), lang = lang)
        )
      )
    ),
    shiny::tags$div(
      class = "episodic-ov-rail-list",
      shiny::tags$div(class = "episodic-ov-rail-section episodic-ov-cap", episodic_tr("pv.rail.section", lang = lang)),
      if (nrow(shown) == 0) shiny::tags$p(class = "episodic-panel-empty", episodic_tr("pv.rail.empty", lang = lang)),
      shiny::tags$div(class = "episodic-pv-rows", rows),
      if (n_hidden > 0) {
        shiny::tags$p(
          class = "episodic-ov-hint episodic-pv-hidden",
          episodic_tr("pv.rail.hidden", count = episodic_ov_count(n_hidden, "pathogen", lang = lang), lang = lang)
        )
      }
    )
  )
}

# -- Main pane -------------------------------------------------------------------

#' The Pathogens screen's main pane
#' @param m `episodic_pv_model()`'s result.
#' @param lang Session language.
#' @return A `shiny::tags$div`.
#' @keywords internal
#' @noRd
episodic_ui_pv_main <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  tabs <- c(
    overview = episodic_tr("ov.tab.overview", lang = lang),
    seasons = if (!is.null(m$seasons$seasons)) episodic_tr("ev.tab.seasons", lang = lang),
    signals = episodic_tr("pv.tab.signals", n = episodic_format_number(nrow(m$signals), lang = lang), lang = lang),
    rt = episodic_tr("ev.tab.rt", lang = lang),
    map = episodic_tr("ev.tab.map", lang = lang),
    tests = episodic_tr("pv.tab.tests", lang = lang),
    settings = episodic_tr("ov.tab.settings", lang = lang)
  )
  shiny::tags$div(
    class = "episodic-ov-main episodic-pv-main",
    `data-pv-pathogen` = m$stream_id,
    episodic_ui_pv_header(m, lang),
    episodic_ui_pv_headline(m, lang),
    episodic_ui_pv_kpis(m, lang),
    shiny::tags$div(
      class = "episodic-ov-tabs",
      role = "tablist",
      lapply(names(tabs), function(id) {
        shiny::tags$button(
          type = "button",
          role = "tab",
          `data-pv-tab` = id,
          `aria-selected` = if (id == "overview") "true" else "false",
          tabs[[id]]
        )
      })
    ),
    shiny::tags$div(
      class = "episodic-ov-tabpanel",
      `data-pv-panel` = "overview",
      episodic_ui_pv_weekly_card(m, lang),
      shiny::tags$div(
        class = "episodic-ov-evidence",
        episodic_ui_pv_institutions(m, lang),
        episodic_ui_pv_patients(m, lang),
        episodic_ui_pv_place(m, lang)
      ),
      episodic_ui_pv_signals_card(m, lang),
      episodic_ui_pv_unavailable(m, lang)
    ),
    if (!is.null(m$seasons$seasons)) {
      shiny::tags$div(
        class = "episodic-ov-tabpanel",
        `data-pv-panel` = "seasons",
        hidden = NA,
        episodic_ui_ev_seasons(episodic_pv_ev_shape(m), lang = lang)
      )
    },
    shiny::tags$div(
      class = "episodic-ov-tabpanel",
      `data-pv-panel` = "signals",
      hidden = NA,
      episodic_ui_pv_signal_table(m, lang)
    ),
    shiny::tags$div(
      class = "episodic-ov-tabpanel",
      `data-pv-panel` = "other",
      hidden = NA,
      shiny::uiOutput("pathogen_tab_panel")
    ),
    shiny::tags$script(
      type = "application/json",
      class = "episodic-ev-data",
      shiny::HTML(gsub("</", "<\\/", episodic_pv_chart_json(m, lang = lang), fixed = TRUE))
    )
  )
}

#' The model in the shape the Epidemics screen's season views read
#' @keywords internal
#' @noRd
episodic_pv_ev_shape <- function(m) {
  shift <- m$mem$onset_shift %||% NA_integer_
  list(
    id = paste0("pv-", m$stream_id),
    ref = m$short,
    short = m$short,
    level = "pathogen_region",
    weekly = m$weekly,
    thresholds = m$seasons$thresholds %||% m$mem$thresholds,
    seasons = m$seasons$seasons,
    season = if (!is.null(m$mem$onset_monday)) list(onset_week_start = format(m$mem$onset_monday)) else NULL,
    typical = if (!is.na(m$pathogen$typical_onset_week)) list(onset_week = m$pathogen$typical_onset_week, onset_shift_weeks = shift) else NULL
  )
}

#' The values the browser draws the pathogen's charts from
#' @keywords internal
#' @noRd
episodic_pv_chart_json <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  shape <- episodic_pv_ev_shape(m)
  # The weekly chart takes the thresholds of the period shown; the
  # seasons chart draws the current season, against its own.
  shape$overlay_thresholds <- shape$thresholds
  shape$thresholds <- m$mem$thresholds %||% shape$thresholds
  episodic_ev_chart_json(shape, lang = lang, counted = FALSE)
}

#' @keywords internal
#' @noRd
episodic_ui_pv_header <- function(m, lang) {
  p <- m$pathogen
  r <- m$period
  chips <- if (m$seasonal) shiny::tags$span(class = "episodic-ov-chip episodic-ov-chip-level", episodic_ui_mem_link(episodic_tr("pv.chip.seasonal", lang = lang), lang = lang))
  season <- if (m$kind %in% c("season", "season_prev") && !is.na(r$season %||% NA)) {
    shiny::tags$div(
      shiny::tags$span(
        class = "episodic-ov-chip episodic-pv-season-chip",
        episodic_tr("pv.chip.season", season = r$season, week = m$anchor_week, lang = lang)
      )
    )
  }
  span <- episodic_tr(paste0("pv.h.span.", m$kind), lang = lang)
  meta <- c(
    episodic_tr("pv.meta.catchment", lang = lang),
    episodic_tr("pv.meta.cases", count = episodic_ov_count(m$n_period, "case", lang = lang), span = span, lang = lang),
    episodic_tr("pv.meta.to", day = episodic_ov_day(m$asof, lang = lang), year = format(m$asof, "%Y"), lang = lang)
  )
  options <- c(
    if (m$seasonal) c(season = episodic_tr("pv.period.season", lang = lang), season_prev = episodic_tr("pv.period.season_prev", lang = lang)),
    `12m` = episodic_tr("in.period.12m", lang = lang),
    `5y` = episodic_tr("pv.period.5y", lang = lang),
    custom = episodic_tr("in.period.custom", lang = lang)
  )
  shiny::tags$div(
    class = "episodic-ov-header",
    shiny::tags$div(
      class = "episodic-ov-header-text",
      shiny::tags$div(
        class = "episodic-ov-title-row",
        shiny::tags$h1(class = "episodic-ov-title", episodic_ui_pathogen_title(p$pathogen, p$short, lang = lang)),
        chips
      ),
      season,
      shiny::tags$div(class = "episodic-ov-header-meta", paste(meta, collapse = " \u00b7 "))
    ),
    shiny::tags$div(
      class = "episodic-ov-header-actions episodic-in-period",
      shiny::tags$span(
        class = "episodic-ov-seg",
        role = "group",
        `aria-label` = episodic_tr("in.period.label", lang = lang),
        `data-pv-seg` = "period",
        lapply(names(options), function(k) {
          shiny::tags$button(type = "button", `data-value` = k, `aria-pressed` = if (m$kind == k) "true" else "false", options[[k]])
        })
      ),
      shiny::tags$div(
        class = "episodic-in-range episodic-pv-range",
        hidden = if (m$kind != "custom") NA,
        shiny::tags$input(type = "date", class = "episodic-pv-range-from", value = format(r$from), `aria-label` = episodic_tr("in.period.from", lang = lang)),
        shiny::tags$input(type = "date", class = "episodic-pv-range-to", value = format(r$to), `aria-label` = episodic_tr("in.period.to", lang = lang)),
        shiny::tags$button(type = "button", class = "episodic-ov-chip episodic-ov-filter", `data-pv-apply` = "1", episodic_tr("in.period.apply", lang = lang))
      )
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_pv_headline <- function(m, lang) {
  all <- episodic_pv_headline(m, lang)
  below <- attr(all, "below")
  sentences <- all[!below]
  signals <- all[below]
  parts <- m$parts
  care <- parts$care_line[parts$care_line$part_key != "unknown", , drop = FALSE]
  care_text <- if (nrow(care) > 0) {
    paste(vapply(seq_len(min(3, nrow(care))), function(i) {
      episodic_tr("pv.sub.care", n = episodic_format_number(care$n[i], lang = lang), line = episodic_tr(paste0("careline.", care$part_key[i]), lang = lang), lang = lang)
    }, character(1)), collapse = ", ")
  }
  age_text <- if (!is.na(parts$share60)) {
    if (!is.na(parts$share60_before)) {
      episodic_tr("pv.sub.age_against", pct = round(parts$share60), before = round(parts$share60_before), lang = lang)
    } else {
      episodic_tr("pv.sub.age", pct = round(parts$share60), lang = lang)
    }
  }
  sub <- c(episodic_tr("in.headline.auto", lang = lang), care_text, age_text)
  band <- m$mem$band %||% NA_character_
  meter <- if (m$present && !is.null(m$mem$thresholds$intensity) && !is.na(band)) {
    levels <- c("low", "medium", "high", "very_high")
    shiny::tags$div(
      class = "episodic-ev-meter",
      shiny::tags$div(class = "episodic-ov-cap", episodic_ui_mem_link(episodic_tr("pv.meter", lang = lang), lang = lang)),
      shiny::tags$div(
        class = "episodic-ev-meter-bar",
        lapply(levels, function(lv) {
          shiny::tags$span(
            class = if (lv == band) "episodic-ev-meter-on" else NULL,
            style = sprintf("background:%s", episodic_ui_intensity_colour(lv))
          )
        })
      ),
      shiny::tags$div(class = "episodic-ev-meter-label", episodic_tr(paste0("pathogen.intensity.", band), lang = lang))
    )
  }
  shiny::tags$div(
    class = "episodic-ov-headline episodic-pv-headline",
    shiny::tags$div(
      class = "episodic-ev-headline-row",
      shiny::tags$div(
        class = "episodic-ov-headline-text",
        lapply(seq_along(sentences), function(i) shiny::tagList(if (i > 1) " ", episodic_ui_mem_link(sentences[[i]], lang = lang)))
      ),
      meter
    ),
    shiny::tags$div(
      class = "episodic-ov-headline-sub",
      if (length(signals) > 0) {
        shiny::tags$div(
          class = "episodic-pv-headline-signals",
          lapply(seq_along(signals), function(i) shiny::tagList(if (i > 1) " ", signals[[i]]))
        )
      },
      paste(sub, collapse = " \u00b7 ")
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_pv_kpis <- function(m, lang) {
  w <- m$weekly
  big <- function(x) shiny::tags$div(class = "episodic-ov-kpi-big", x)
  sub <- function(...) shiny::tags$div(class = "episodic-ov-kpi-sub", ...)
  dash <- episodic_tr("misc.dash", lang = lang)
  latest <- if (nrow(w) > 0) {
    if (m$present) w[w$week_start == m$last_week, , drop = FALSE] else w[which.max(w$n_cases), , drop = FALSE]
  }
  kpi_week <- if (!is.null(latest) && nrow(latest) == 1) {
    highest <- latest$n_cases >= max(w$n_cases)
    episodic_ui_ov_kpi(
      episodic_tr(if (m$present) "pv.kpi.latest" else "pv.kpi.peak", lang = lang),
      big(episodic_format_number(latest$n_cases, lang = lang)),
      sub(if (m$present && highest && nrow(w) > 1) {
        episodic_tr(paste0("pv.kpi.highest.", m$kind), lang = lang)
      } else {
        episodic_tr("pv.kpi.week_of", day = episodic_ov_day(latest$week_start, lang = lang, current = m$asof), lang = lang)
      })
    )
  } else {
    episodic_ui_ov_kpi(episodic_tr("pv.kpi.latest", lang = lang), big(dash), sub(episodic_tr("pv.kpi.no_weeks", lang = lang)))
  }
  span <- episodic_tr(paste0("pv.kpi.span.", m$kind), lang = lang)
  kpi_total <- episodic_ui_ov_kpi(
    span,
    big(episodic_format_number(m$n_period, lang = lang)),
    sub(if (!is.null(m$earlier)) {
      if (!is.na(m$earlier$label)) {
        episodic_tr("pv.kpi.earlier_season", n = episodic_format_number(m$earlier$n, lang = lang), season = m$earlier$label, lang = lang)
      } else {
        episodic_tr("pv.kpi.earlier_year", n = episodic_format_number(m$earlier$n, lang = lang), lang = lang)
      }
    } else {
      episodic_tr("pv.kpi.no_earlier", lang = lang)
    })
  )
  mem <- m$mem
  kpi_season <- if (m$seasonal) {
    if (m$present && isTRUE(mem$case %in% c("first", "above"))) {
      len <- m$pathogen$typical_length_weeks
      episodic_ui_ov_kpi(
        episodic_tr("pv.kpi.season_week", lang = lang),
        shiny::tags$div(
          class = "episodic-ov-kpi-big",
          episodic_format_number(mem$weeks_since_onset, lang = lang),
          if (!is.na(len)) shiny::tags$span(class = "episodic-in-kpi-of", episodic_tr("pv.kpi.of_about", n = round(len), lang = lang))
        ),
        sub(if (!is.na(m$pathogen$typical_onset_week)) {
          episodic_tr("pv.kpi.since_onset_typical", week = mem$onset_week, typical = m$pathogen$typical_onset_week, lang = lang)
        } else {
          episodic_tr("pv.kpi.since_onset", week = mem$onset_week, lang = lang)
        })
      )
    } else if (isTRUE(mem$case == "past_above")) {
      th <- mem$thresholds$pre_epidemic
      episodic_ui_ov_kpi(
        episodic_tr("pv.kpi.weeks_above", lang = lang),
        big(episodic_format_number(sum(w$n_cases > th), lang = lang)),
        sub(episodic_tr(
          "pv.kpi.weeks_range",
          from = episodic_pv_week(mem$from_monday, current = m$asof, lang = lang),
          to = episodic_pv_week(mem$to_monday, current = m$asof, lang = lang),
          lang = lang
        ))
      )
    } else {
      episodic_ui_ov_kpi(
        episodic_tr("pv.kpi.season_week", lang = lang),
        big(dash),
        sub(episodic_ui_mem_link(episodic_tr(if (is.null(mem$thresholds)) "pv.kpi.no_mem" else "pv.kpi.below_start", lang = lang), lang = lang))
      )
    }
  } else {
    complete <- w[!w$incomplete, , drop = FALSE]
    episodic_ui_ov_kpi(
      episodic_tr("pv.kpi.per_week", lang = lang),
      big(if (nrow(complete) > 0) episodic_ov_num(mean(complete$n_cases), lang = lang) else dash),
      sub(if (nrow(complete) > 0) {
        episodic_tr("pv.kpi.per_week_range", min = episodic_format_number(min(complete$n_cases), lang = lang), max = episodic_format_number(max(complete$n_cases), lang = lang), lang = lang)
      })
    )
  }
  rt <- m$rt
  rt_last <- if (!is.null(rt) && nrow(rt) > 0 && !is.na(rt$mean[nrow(rt)])) rt[nrow(rt), , drop = FALSE]
  kpi_rt <- episodic_ui_ov_kpi(
    episodic_tr("ev.tab.rt", lang = lang),
    big(if (!is.null(rt_last)) episodic_ov_num(rt_last$mean, lang = lang) else dash),
    sub(if (!is.null(rt_last)) {
      episodic_tr("pv.kpi.rt_interval", lower = episodic_ov_num(rt_last$lower, lang = lang), upper = episodic_ov_num(rt_last$upper, lang = lang), lang = lang)
    } else {
      episodic_tr("pv.kpi.rt_none", lang = lang)
    })
  )
  shown <- if (m$present) m$open else m$signals
  ids <- utils::head(shown, 3)
  kpi_signals <- episodic_ui_ov_kpi(
    episodic_tr(if (episodic_single_institution()) "nav.outbreaks" else if (m$present) "pv.kpi.open" else "pv.kpi.signals", lang = lang),
    big(episodic_format_number(nrow(shown), lang = lang)),
    sub(if (nrow(ids) > 0) {
      links <- vapply(seq_len(nrow(ids)), function(i) {
        as.character(episodic_ui_cluster_link(episodic_object_ref(ids$cluster_id[i], ids$scale[i], lang = lang), ids$cluster_id[i], scale = ids$scale[i], lang = lang))
      }, character(1))
      shiny::HTML(paste0(
        paste(links, collapse = ", "),
        if (nrow(shown) > 3) episodic_in_esc(episodic_tr("pv.kpi.more", n = nrow(shown) - 3, lang = lang))
      ))
    } else {
      episodic_tr(if (m$present) "pv.kpi.open_none" else "pv.kpi.signals_none", lang = lang)
    })
  )
  shiny::tags$div(class = "episodic-ov-kpis", kpi_week, kpi_total, kpi_season, kpi_rt, kpi_signals)
}

#' @keywords internal
#' @noRd
episodic_ui_pv_weekly_card <- function(m, lang) {
  w <- m$weekly
  th <- m$mem$thresholds
  sub <- if (nrow(w) > 0) {
    episodic_tr("pv.weekly.sub", from = w$week[1], to = w$week[nrow(w)], lang = lang)
  }
  note <- if (!is.null(th$intensity)) {
    episodic_tr(
      "pv.weekly.note",
      pre = episodic_ov_num(th$pre_epidemic, lang = lang),
      post = episodic_ov_num(th$post_epidemic, lang = lang),
      medium = episodic_ov_num(th$intensity[["medium"]], lang = lang),
      high = episodic_ov_num(th$intensity[["high"]], lang = lang),
      very_high = episodic_ov_num(th$intensity[["very_high"]], lang = lang),
      seasons = episodic_pv_seasons_span(range(th$seasons_used), lang = lang),
      lang = lang
    )
  } else if (m$seasonal) {
    episodic_ev_limits_note(th, lang = lang) %||% episodic_tr("pv.weekly.note_no_mem", lang = lang)
  } else {
    episodic_tr("pv.weekly.note_plain", lang = lang)
  }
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
        shiny::tags$span(shiny::tags$span(class = "episodic-ov-swatch episodic-ev-fill-other"), episodic_tr("pv.weekly.cases", lang = lang)),
        if (m$present) shiny::tags$span(shiny::tags$span(class = "episodic-ov-swatch episodic-ev-fill-counted"), episodic_tr("pv.weekly.latest", lang = lang))
      )
    ),
    if (nrow(w) == 0) shiny::tags$p(class = "episodic-ov-muted", episodic_tr("pv.kpi.no_weeks", lang = lang)),
    shiny::tags$div(class = "episodic-ev-weekly", `data-ev-chart` = "weekly"),
    shiny::tags$div(class = "episodic-ov-hint episodic-ov-curve-note", episodic_ui_mem_link(note, lang = lang))
  )
}

#' @keywords internal
#' @noRd
episodic_ui_pv_institutions <- function(m, lang) {
  inst <- m$parts$institution
  names <- m$institution_names
  top <- utils::head(inst, 3)
  max_n <- if (nrow(top) > 0) max(top$n) else 1
  label <- function(id) {
    x <- names[as.character(id)]
    if (is.null(x) || is.na(x)) as.character(id) else unname(x)
  }
  episodic_ui_in_card(
    episodic_tr("ev.card.institutions", lang = lang),
    episodic_tr(paste0("pv.card.cases.", m$kind), lang = lang),
    if (nrow(top) == 0) {
      shiny::tags$div(class = "episodic-ov-muted", episodic_tr("ev.card.no_institutions", lang = lang))
    } else {
      shiny::tagList(
        lapply(seq_len(nrow(top)), function(i) {
          shiny::tags$div(
            class = "episodic-ev-inst",
            shiny::tags$div(
              class = "episodic-ev-inst-line",
              shiny::tags$span(label(top$part_key[i])),
              shiny::tags$strong(episodic_format_number(top$n[i], lang = lang))
            ),
            shiny::tags$div(class = "episodic-ev-inst-bar", style = sprintf("inline-size:%s%%", round(top$n[i] / max_n * 100)))
          )
        }),
        if (nrow(inst) > 3) {
          shiny::tags$div(
            class = "episodic-ov-hint",
            episodic_tr("ev.card.more_institutions", n = nrow(inst) - 3, cases = episodic_format_number(sum(inst$n[-(1:3)]), lang = lang), lang = lang)
          )
        }
      )
    }
  )
}

#' @keywords internal
#' @noRd
episodic_ui_pv_patients <- function(m, lang) {
  parts <- m$parts
  bands <- parts$pyramid
  text <- if (is.na(parts$share60)) {
    episodic_tr("ov.kpi.not_recorded", lang = lang)
  } else if (!is.na(parts$share60_before)) {
    episodic_tr("pv.patients.against", pct = round(parts$share60), before = round(parts$share60_before), lang = lang)
  } else {
    episodic_tr("pv.patients.share", pct = round(parts$share60), lang = lang)
  }
  top <- max(c(bands$m, bands$v, 1))
  episodic_ui_in_card(
    episodic_tr("ov.patients.title", lang = lang),
    episodic_tr("ev.card.age_sex", lang = lang),
    shiny::tags$div(class = "episodic-ov-muted", text),
    if (sum(bands$m + bands$v) > 0) {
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
          shiny::tags$span(shiny::tags$span(class = "episodic-ov-swatch episodic-ev-pyr-m-swatch"), episodic_tr("pv.patients.male", n = episodic_format_number(parts$n_male, lang = lang), lang = lang)),
          shiny::tags$span(shiny::tags$span(class = "episodic-ov-swatch episodic-ev-pyr-v-swatch"), episodic_tr("pv.patients.female", n = episodic_format_number(parts$n_female, lang = lang), lang = lang))
        )
      )
    }
  )
}

#' @keywords internal
#' @noRd
episodic_ui_pv_place <- function(m, lang) {
  area <- m$parts$area
  rows <- utils::head(area, 4)
  total <- sum(area$n)
  max_n <- if (nrow(rows) > 0) max(rows$n) else 1
  episodic_ui_in_card(
    episodic_tr("ov.place.title", lang = lang),
    episodic_tr("pv.place.areas", lang = lang),
    if (nrow(rows) == 0) {
      shiny::tags$div(class = "episodic-ov-muted", episodic_tr("pv.place.none", lang = lang))
    } else {
      shiny::tagList(
        lapply(seq_len(nrow(rows)), function(i) {
          shiny::tags$div(
            class = "episodic-ev-pc",
            shiny::tags$span(class = "episodic-ev-pc-label", rows$part_key[i]),
            shiny::tags$span(class = "episodic-ev-pc-track", shiny::tags$span(style = sprintf("inline-size:%s%%", round(rows$n[i] / max_n * 100)))),
            shiny::tags$span(class = "episodic-ev-pc-n", episodic_format_number(rows$n[i], lang = lang))
          )
        }),
        shiny::tags$div(
          class = "episodic-ov-hint",
          episodic_tr("pv.place.largest", pct = round(rows$n[1] / total * 100), n = episodic_format_number(nrow(area), lang = lang), lang = lang)
        )
      )
    },
    shiny::tags$a(href = "#", class = "episodic-ov-link", `data-pv-tab-open` = "map", episodic_tr("ev.card.open_map", lang = lang))
  )
}

#' The signals of the period, as a short list on the Overview tab
#' @keywords internal
#' @noRd
episodic_ui_pv_signals_card <- function(m, lang) {
  s <- m$signals
  top <- utils::head(s, 6)
  shiny::tags$div(
    class = "episodic-ov-card",
    shiny::tags$div(
      class = "episodic-ov-card-head",
      shiny::tags$span(class = "episodic-ov-card-title", episodic_tr(paste0("pv.signals.title.", m$kind), lang = lang)),
      shiny::tags$span(class = "episodic-ov-hint", episodic_tr("pv.signals.aside", lang = lang))
    ),
    if (nrow(top) == 0) {
      shiny::tags$p(class = "episodic-ov-muted", episodic_tr(if (episodic_single_institution()) "pv.h.no_outbreaks" else "pv.signals.none", lang = lang))
    } else {
      shiny::tagList(
        lapply(seq_len(nrow(top)), function(i) {
          r <- top[i, , drop = FALSE]
          attr <- if (r$scale == "epidemic") list(`data-episodic-epidemic` = r$cluster_id) else list(`data-episodic-outbreak` = r$cluster_id)
          do.call(shiny::tags$button, c(
            list(type = "button", class = "episodic-ev-during"),
            attr,
            list(
              shiny::tags$span(class = "episodic-ov-chip episodic-ov-chip-level", episodic_object_ref(r$cluster_id, r$scale, lang = lang)),
              shiny::tags$span(class = "episodic-ev-during-place", paste(
                episodic_tr(paste0("pv.level.", r$level), lang = lang),
                episodic_tr("pv.signals.first", day = episodic_ov_day(r$first_day, lang = lang, current = m$asof), lang = lang),
                sep = " \u00b7 "
              )),
              shiny::tags$span(class = "episodic-ov-hint", paste(c(
                episodic_ui_in_status(r$verdict, r$is_open, r$level, lang),
                episodic_ov_count(r$n_cases, "case", lang = lang)
              ), collapse = " \u00b7 "))
            )
          ))
        }),
        if (nrow(s) > nrow(top)) {
          shiny::tags$button(
            type = "button", class = "episodic-ov-link episodic-in-all", `data-pv-tab-open` = "signals",
            episodic_tr("pv.signals.all", n = episodic_format_number(nrow(s), lang = lang), lang = lang)
          )
        }
      )
    }
  )
}

#' Every signal of the period
#' @keywords internal
#' @noRd
episodic_ui_pv_signal_table <- function(m, lang) {
  s <- m$signals
  if (nrow(s) == 0) {
    return(shiny::tags$p(class = "episodic-panel-empty", episodic_tr(if (episodic_single_institution()) "pv.h.no_outbreaks" else "pv.signals.none", lang = lang)))
  }
  refs <- vapply(seq_len(nrow(s)), function(i) episodic_object_ref(s$cluster_id[i], s$scale[i], lang = lang), character(1))
  spans <- episodic_ui_in_spans(s$first_day, s$last_day, lang)
  statuses <- episodic_ui_in_statuses(s$verdict, s$is_open, s$level, lang)
  colours <- episodic_ui_in_colours(s$verdict, s$is_open)
  levels <- vapply(s$level, function(lv) episodic_tr(paste0("pv.level.", lv), lang = lang), character(1))
  hint <- episodic_in_esc(episodic_tr("cluster.open_hint", lang = lang))
  body <- paste0(
    '<tr><td><span class="episodic-cluster-link" tabindex="0" role="link" title="', hint, '" ',
    ifelse(s$scale == "epidemic", "data-episodic-epidemic", "data-episodic-outbreak"), '="', s$cluster_id, '">',
    episodic_in_esc(refs), "</span></td>",
    "<td>", episodic_in_esc(levels), "</td>",
    "<td>", episodic_in_esc(spans), "</td>",
    '<td class="episodic-in-num">', episodic_format_number(s$n_cases, lang = lang), "</td>",
    '<td><span class="episodic-ov-dot" style="background:', colours, '"></span> ', episodic_in_esc(statuses), "</td></tr>",
    collapse = ""
  )
  head <- c("ref", "level", "period", "cases", "status")
  shiny::tags$div(
    class = "episodic-ov-card",
    shiny::tags$table(
      class = "episodic-table episodic-in-table",
      shiny::tags$thead(shiny::tags$tr(lapply(head, function(h) shiny::tags$th(episodic_tr(paste0("pv.table.", h), lang = lang))))),
      shiny::tags$tbody(shiny::HTML(body))
    )
  )
}

#' What the screen cannot show for this pathogen, and why
#' @keywords internal
#' @noRd
episodic_ui_pv_unavailable <- function(m, lang) {
  items <- c(
    # MEM is only said to be missing where the pathogen has a season.
    if (m$seasonal && !is.na(m$mem$unavailable)) episodic_tr(paste0("pv.na.mem.", m$mem$unavailable), lang = lang),
    if (!m$has_tests) episodic_tr("pv.na.tests", lang = lang),
    if (is.null(m$rt)) {
      reason <- m$rt_unavailable
      episodic_tr(if (is.na(reason)) "pv.na.rt.not_applicable" else paste0("pv.na.rt.", reason), lang = lang)
    }
  )
  if (length(items) == 0) {
    return(NULL)
  }
  shiny::tags$div(
    class = "episodic-ov-unavailable",
    shiny::tags$strong(episodic_tr("ev.na.title", lang = lang)),
    " ",
    episodic_ui_mem_link(paste(items, collapse = " \u00b7 "), lang = lang)
  )
}

# -- Side pane -------------------------------------------------------------------

#' The side pane's taxonomy of a pathogen, or `NULL` when none is known
#' @keywords internal
#' @noRd
episodic_ui_pv_taxonomy <- function(pathogen_id, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  tax <- episodic_pathogen_taxonomy(pathogen_id, lang = lang)
  if (nrow(tax) == 0) {
    return(NULL)
  }
  rows <- stats::setNames(
    lapply(seq_len(nrow(tax)), function(i) {
      if (tax$rank[i] == "serovar") {
        shiny::HTML(paste0("<em>", htmltools::htmlEscape(sub(" .*$", "", tax$value[i])), "</em>", htmltools::htmlEscape(sub("^\\S+", "", tax$value[i]))))
      } else if (tax$italic[i]) {
        # A rank marker inside a name ("subsp.") stays upright.
        words <- strsplit(tax$value[i], " ", fixed = TRUE)[[1]]
        marker <- words %in% c("subsp.", "var.", "f.")
        words <- htmltools::htmlEscape(words)
        words[!marker] <- paste0("<em>", words[!marker], "</em>")
        shiny::HTML(gsub("</em> <em>", " ", paste(words, collapse = " "), fixed = TRUE))
      } else {
        tax$value[i]
      }
    }),
    vapply(tax$rank, function(r) episodic_tr(paste0("pv.tax.", r), lang = lang), character(1))
  )
  source <- attr(tax, "source")
  link <- if (identical(source, "AMR")) {
    list(href = "https://amr-for-r.org", text = "AMR")
  } else if (!is.null(source) && !is.na(source)) {
    list(href = "https://ictv.global/taxonomy", text = "ICTV")
  }
  episodic_ui_in_section(
    episodic_tr("pv.side.taxonomy", lang = lang),
    episodic_ui_in_kv(rows),
    aside = if (!is.null(link)) {
      episodic_tr_html(
        "pv.side.taxonomy_source",
        html = list(source = shiny::tags$a(href = link$href, target = "_blank", rel = "noopener noreferrer", link$text)),
        lang = lang
      )
    }
  )
}

#' The Pathogens screen's side pane: the season as MEM reads it, the
#' signals per season, and how the pathogen is detected
#' @keywords internal
#' @noRd
episodic_ui_pv_side <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  p <- m$pathogen
  mem <- m$mem
  season_rows <- list()
  if (m$seasonal && !is.na(p$pre_epidemic_threshold)) {
    status <- switch(mem$case %||% "none",
      first = episodic_tr("pv.side.status.first", week = mem$since_week, lang = lang),
      above = episodic_tr("pv.side.status.above", week = mem$since_week, lang = lang),
      below = episodic_tr("pv.side.status.below", lang = lang),
      back_below = episodic_tr("pv.side.status.back_below", week = mem$since_week, lang = lang),
      episodic_tr("pv.side.status.between", lang = lang)
    )
    season_rows[[episodic_tr("pv.side.status", lang = lang)]] <- status
    if (!is.na(p$typical_onset_week)) season_rows[[episodic_tr("pv.side.onset", lang = lang)]] <- episodic_tr("pv.side.week", week = p$typical_onset_week, lang = lang)
    if (!is.na(p$typical_length_weeks)) {
      season_rows[[episodic_tr("pv.side.length", lang = lang)]] <- if (!is.na(p$typical_length_lower) && round(p$typical_length_lower) != round(p$typical_length_upper)) {
        episodic_tr("pv.side.length_range", lower = round(p$typical_length_lower), upper = round(p$typical_length_upper), lang = lang)
      } else {
        episodic_ov_count(round(p$typical_length_weeks), "week", lang = lang)
      }
    }
    season_rows[[episodic_tr("pv.side.anchor", lang = lang)]] <- episodic_tr("pv.side.week", week = p$anchor_week, lang = lang)
    used <- strsplit(p$seasons_used %||% "", ", ", fixed = TRUE)[[1]]
    if (length(used) > 0) {
      season_rows[[episodic_tr("pv.side.fitted", lang = lang)]] <- episodic_pv_seasons_span(used, lang = lang)
    }
    thresholds <- episodic_tr("pv.side.thresholds_value", pre = episodic_ov_num(p$pre_epidemic_threshold, lang = lang), post = episodic_ov_num(p$post_epidemic_threshold, lang = lang), lang = lang)
    season_rows[[episodic_tr("pv.side.thresholds", lang = lang)]] <- thresholds
    d <- m$declaration
    # `NULL` adds no row: a season is declared on an epidemic.
    season_rows[[episodic_tr("pv.side.declaration", lang = lang)]] <- if (episodic_single_institution()) {
      NULL
    } else if (!is.null(d)) {
      episodic_tr_html(
        paste0("pv.side.decl.", d$verdict),
        day = episodic_ov_day(d$day, lang = lang, current = m$asof),
        html = list(ref = episodic_ui_cluster_link(episodic_object_ref(d$cluster_id, "epidemic", lang = lang), d$cluster_id, scale = "epidemic", lang = lang)),
        lang = lang
      )
    } else {
      episodic_tr("pv.side.decl.none", lang = lang)
    }
  }

  # Signals per season, or per year where the pathogen is not seasonal.
  single <- episodic_single_institution()
  all <- m$all_signals
  group <- if (m$seasonal) {
    vapply(all$first_day, function(d) episodic_season_containing(d, m$anchor_week), character(1))
  } else {
    format(all$first_day, "%Y")
  }
  groups <- utils::head(sort(unique(group), decreasing = TRUE), 6)
  table <- if (length(groups) > 0) {
    shiny::tags$table(
      class = "episodic-pv-season-table",
      shiny::tags$thead(shiny::tags$tr(
        shiny::tags$th(episodic_tr(if (m$seasonal) "ev.table.season" else "pv.side.year", lang = lang)),
        if (!single) shiny::tags$th(class = "episodic-in-num", episodic_tr("pv.side.epidemics", lang = lang)),
        shiny::tags$th(class = "episodic-in-num", episodic_tr("pv.side.outbreaks", lang = lang))
      )),
      shiny::tags$tbody(lapply(groups, function(g) {
        e <- sum(group == g & all$scale == "epidemic")
        o <- sum(group == g & all$scale == "outbreak")
        shiny::tags$tr(
          shiny::tags$td(g),
          if (!single) shiny::tags$td(class = "episodic-in-num", episodic_format_number(e, lang = lang)),
          shiny::tags$td(class = "episodic-in-num", episodic_format_number(o, lang = lang))
        )
      }))
    )
  }

  pc <- m$config
  detection <- list()
  if (!is.null(pc)) {
    detection[[episodic_tr("pv.side.episode", lang = lang)]] <- episodic_ov_count(pc$episode_days, "day", lang = lang)
    if (!is.na(pc$incub_min_days) && !is.na(pc$incub_max_days)) {
      detection[[episodic_tr("pv.side.incubation", lang = lang)]] <- episodic_tr("pv.side.days_range", lower = episodic_ov_num(pc$incub_min_days, lang = lang), upper = episodic_ov_num(pc$incub_max_days, lang = lang), lang = lang)
    }
    if (!is.na(pc$case_free_days)) detection[[episodic_tr("pv.side.case_free", lang = lang)]] <- episodic_ov_count(pc$case_free_days, "day", lang = lang)
    if (isTRUE(as.logical(pc$rt_applicable)) && !is.na(pc$si_mean_days)) {
      detection[[episodic_tr("pv.side.si", lang = lang)]] <- episodic_tr("pv.side.si_value", mean = episodic_ov_num(pc$si_mean_days, lang = lang), sd = episodic_ov_num(pc$si_sd_days, lang = lang), lang = lang)
    }
    detection[[episodic_tr("pv.side.severity", lang = lang)]] <- episodic_ov_num(pc$severity_weight, lang = lang)
    detection[[episodic_tr("pv.side.mem_mode", lang = lang)]] <- episodic_tr(paste0("pv.side.mem_mode.", pc$mem_mode), lang = lang)
  }

  shiny::tags$div(
    class = "episodic-ov-assess episodic-in-side",
    episodic_ui_in_section(
      episodic_tr("pv.side.this", lang = lang),
      shiny::tags$p(class = "episodic-ov-muted", episodic_tr(if (single) "pv.side.this_text_single" else "pv.side.this_text", lang = lang)),
      aside = episodic_tr("pv.side.this_aside", lang = lang)
    ),
    if (length(season_rows) > 0) {
      episodic_ui_in_section(
        episodic_tr("pv.side.season", lang = lang),
        episodic_ui_in_kv(season_rows),
        aside = episodic_ui_mem_link(episodic_tr("pv.side.season_aside", season = p$season_label %||% "", lang = lang), lang = lang)
      )
    } else if (m$seasonal && !is.na(m$mem$unavailable)) {
      episodic_ui_in_section(
        episodic_tr("pv.side.season", lang = lang),
        shiny::tags$p(class = "episodic-ov-muted", episodic_ui_mem_link(episodic_tr(paste0("pv.na.mem.", m$mem$unavailable), lang = lang), lang = lang)),
        aside = "MEM"
      )
    },
    episodic_ui_in_section(
      episodic_tr(if (m$seasonal) "pv.side.per_season" else "pv.side.per_year", lang = lang),
      if (is.null(table)) shiny::tags$p(class = "episodic-ov-muted", episodic_tr(if (episodic_single_institution()) "pv.h.no_outbreaks" else "pv.signals.none", lang = lang)) else table
    ),
    if (length(detection) > 0) {
      episodic_ui_in_section(
        episodic_tr("pv.side.detection", lang = lang),
        episodic_ui_in_kv(detection),
        shiny::tags$button(type = "button", class = "episodic-ov-link episodic-in-all", `data-pv-tab-open` = "settings", episodic_tr("pv.side.settings", lang = lang)),
        aside = episodic_tr("pv.side.detection_aside", lang = lang)
      )
    },
    episodic_ui_pv_taxonomy(m$pathogen$pathogen_id, lang = lang)
  )
}
