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

#' Colour for a MEM intensity band
#'
#' MEM's five bands are the five steps of the severity scale, by the same
#' names, so an intensity reads in the colours a verdict does.
#'
#' @param level One of `episodic_mem_intensity_level()`'s values.
#' @keywords internal
#' @noRd
episodic_ui_intensity_colour <- function(level) {
  episodic_ui_severity_colour(level)
}

#' A MEM intensity band as a filled chip: "Intensity: high"
#'
#' Filled in the band's severity colour and written in words, so the band
#' is read at a glance from the colour and confirmed by the text, and
#' never carried by colour alone.
#'
#' @param level One of `episodic_mem_intensity_level()`'s values.
#' @param lang Session language.
#' @return A chip tag, or `NULL` when `level` is `NA` (no intensity bands
#'   could be fitted).
#' @keywords internal
#' @noRd
episodic_ui_intensity_chip <- function(level,
                                       lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (length(level) != 1 || is.na(level)) {
    return(NULL)
  }
  episodic_ui_chip(
    episodic_tr(
      "pathogen.intensity_chip",
      level = episodic_tr(paste0("pathogen.intensity.", level), lang = lang),
      lang = lang
    ),
    episodic_ui_intensity_colour(level),
    filled = TRUE
  )
}

#' Pathogen-level Rt
#' @keywords internal
#' @noRd
episodic_ui_pathogen_rt_panel <- function(screen,
                                          lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (is.null(screen$rt)) {
    reason <- screen$rt_unavailable_reason
    msg <- if (is.na(reason)) {
      episodic_tr("pathogen.panel.rt.not_applicable", lang = lang)
    } else {
      episodic_tr(paste0("panel.rt.unavailable.", reason), lang = lang)
    }
    return(episodic_ui_panel_empty(
      episodic_tr("pathogen.panel.rt.title", lang = lang),
      msg
    ))
  }
  episodic_ui_panel(
    episodic_tr("pathogen.panel.rt.title", lang = lang),
    note = episodic_tr("pathogen.panel.rt.note", lang = lang),
    episodic_ui_rt_plot(screen$rt, lang = lang)
  )
}

#' Tests and positivity across the catchment
#' @keywords internal
#' @noRd
episodic_ui_pathogen_denominator_panel <- function(screen,
                                                   lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (is.null(screen$denominator)) {
    return(episodic_ui_panel_empty(
      episodic_tr("panel.denominator.title", lang = lang),
      episodic_tr("panel.denominator.unavailable", lang = lang)
    ))
  }
  episodic_ui_panel(
    episodic_tr("panel.denominator.title", lang = lang),
    aside = episodic_tr("panel.denominator.aside", lang = lang),
    note = episodic_tr("pathogen.panel.denominator.note", lang = lang),
    episodic_ui_tests_plot(screen$denominator, lang = lang)
  )
}

#' Where the period's cases were, full width
#' @keywords internal
#' @noRd
episodic_ui_pathogen_geo_panel <- function(screen,
                                           lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  concentration <- screen$concentration
  if (is.null(concentration)) {
    return(episodic_ui_panel_empty(
      episodic_tr("panel.geo.title", lang = lang),
      episodic_tr("panel.geo.empty", lang = lang)
    ))
  }
  map_chart <- episodic_ui_geo_map_chart(concentration$rows)
  # A broken chart-rendering environment (see episodic_graphics_probe())
  # cannot draw the map at all - fall back to the bar breakdown exactly as
  # if no geographic data were available, but say why the map itself is
  # missing rather than leaving that silent.
  graphics_issue <- if (!is.null(map_chart)) episodic_graphics_probe()
  if (!is.null(graphics_issue)) {
    map_chart <- NULL
  }
  # Postcodes named with their province here too, so the same breakdown
  # reads the same way on this screen as it does in a dossier.
  bars <- episodic_ui_geo_bar_rows(concentration$rows, lang = lang)
  notes <- c(
    if (!is.null(graphics_issue)) {
      episodic_graphics_error_message(graphics_issue, lang = lang)
    },
    if (!is.na(concentration$province_error %||% NA_character_)) {
      episodic_tr(
        "panel.geo.province_error",
        reason = concentration$province_error,
        lang = lang
      )
    }
  )
  episodic_ui_panel(
    episodic_tr("panel.geo.title", lang = lang),
    aside = episodic_tr("panel.geo.aside", lang = lang),
    note = if (length(notes) > 0) paste(notes, collapse = " "),
    if (is.null(map_chart)) {
      episodic_ui_bars(
        utils::head(bars, 12),
        unit = episodic_tr("panel.geo.unit", lang = lang),
        lang = lang
      )
    } else {
      shiny::tagList(
        shiny::tags$div(
          class = "episodic-geo-single",
          shiny::renderPlot(
            map_chart,
            height = episodic_ui_map_render_height(map_chart)
          )
        ),
        shiny::tags$p(
          class = "episodic-panel-note",
          episodic_tr("panel.geo.map_note", lang = lang)
        ),
        episodic_ui_bars(utils::head(bars, 12), lang = lang)
      )
    }
  )
}

#' The pathogen's own row from the loaded pathogen configuration
#'
#' What this instance is actually working from for this pathogen: the
#' episode window that decides one case per episode
#' (`episodic_cases_deduplicate()`), the case-free/cool-down days that
#' separate clusters and decide when a never-assessed one auto-closes,
#' whether Rt and a seasonal baseline apply, and what feeds them. All of
#' it lives in
#' `inst/config/episodic_default_pathogen_config.csv` (or an instance's own override of
#' it) and is otherwise invisible from this screen - readable here
#' rather than only in the source file.
#' @keywords internal
#' @noRd
episodic_ui_pathogen_config_panel <- function(screen,
                                              lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  pc <- screen$config
  title <- shiny::tagList(
    episodic_tr("pathogen.panel.config.title", lang = lang),
    " ",
    shiny::HTML(episodic_ui_italicise_taxon(screen$pathogen))
  )
  if (is.null(pc)) {
    return(episodic_ui_panel(
      title,
      shiny::tags$p(
        class = "episodic-panel-empty",
        episodic_tr_taxon(
          "pathogen.panel.config.none",
          pathogen = screen$pathogen,
          lang = lang
        )
      )
    ))
  }

  dash <- episodic_tr("misc.dash", lang = lang)
  # Every quantity on this panel is written in the session language's own
  # marks, so a serial interval reads 2,6 to a Dutch reader and 2.6 to an
  # English one. `episodic_format_number()` gives back `NA_character_` for
  # a value the configuration leaves empty, which `%||%` turns into the
  # dash - a parameter this instance does not set, rather than a nought.
  num <- function(x) {
    if (length(x) != 1) {
      return(dash)
    }
    episodic_format_number(x, lang = lang) %||% dash
  }
  yes_no <- function(x) {
    episodic_tr(
      if (isTRUE(as.logical(x))) "misc.yes" else "misc.no",
      lang = lang
    )
  }
  day_phrase <- function(n) {
    if (is.na(n)) {
      return(dash)
    }
    episodic_count_phrase(
      n,
      episodic_tr("unit.day", lang = lang),
      episodic_tr("unit.days", lang = lang),
      lang = lang
    )
  }

  rows <- list(list(
    label = episodic_tr("pathogen.panel.config.episode.label", lang = lang),
    value = day_phrase(pc$episode_days),
    meaning = episodic_tr("pathogen.panel.config.episode.meaning", lang = lang)
  ))

  if (!is.na(pc$incub_min_days) || !is.na(pc$incub_max_days)) {
    rows <- c(
      rows,
      list(list(
        label = episodic_tr(
          "pathogen.panel.config.incubation.label",
          lang = lang
        ),
        value = episodic_tr(
          "pathogen.panel.config.incubation.value",
          min = num(pc$incub_min_days),
          max = num(pc$incub_max_days),
          lang = lang
        ),
        meaning = episodic_tr(
          "pathogen.panel.config.incubation.meaning",
          lang = lang
        )
      ))
    )
  }

  rows <- c(
    rows,
    list(
      list(
        label = episodic_tr(
          "pathogen.panel.config.case_free.label",
          lang = lang
        ),
        value = day_phrase(pc$case_free_days),
        meaning = episodic_tr(
          "pathogen.panel.config.case_free.meaning",
          lang = lang
        )
      ),
      list(
        label = episodic_tr(
          "pathogen.panel.config.cooldown.label",
          lang = lang
        ),
        value = day_phrase(pc$cooldown_days),
        meaning = episodic_tr(
          "pathogen.panel.config.cooldown.meaning",
          lang = lang
        )
      ),
      list(
        label = episodic_tr("pathogen.panel.config.rt.label", lang = lang),
        value = yes_no(pc$rt_applicable),
        meaning = episodic_tr("pathogen.panel.config.rt.meaning", lang = lang)
      )
    )
  )

  if (isTRUE(as.logical(pc$rt_applicable)) && !is.na(pc$si_mean_days)) {
    rows <- c(
      rows,
      list(list(
        label = episodic_tr("pathogen.panel.config.si.label", lang = lang),
        value = episodic_tr(
          "pathogen.panel.config.si.value",
          mean = num(pc$si_mean_days),
          sd = num(pc$si_sd_days),
          dist = pc$si_dist %||% dash,
          lang = lang
        ),
        meaning = episodic_tr("pathogen.panel.config.si.meaning", lang = lang)
      ))
    )
    rows <- c(
      rows,
      list(list(
        label = episodic_tr("pathogen.panel.config.end.label", lang = lang),
        value = if (is.null(pc$end_r) || is.na(pc$end_r)) {
          episodic_tr("pathogen.panel.config.end.unset", lang = lang)
        } else {
          episodic_tr(
            "pathogen.panel.config.end.value",
            mean = num(pc$end_r),
            dispersion = num(pc$end_k),
            lang = lang
          )
        },
        meaning = episodic_tr("pathogen.panel.config.end.meaning", lang = lang)
      ))
    )
  }

  rows <- c(
    rows,
    list(
      list(
        label = episodic_tr(
          "pathogen.panel.config.seasonal.label",
          lang = lang
        ),
        value = episodic_tr(
          paste0("pathogen.panel.config.seasonal.", pc$mem_mode %||% "auto"),
          lang = lang
        ),
        meaning = episodic_tr(
          "pathogen.panel.config.seasonal.meaning",
          lang = lang
        )
      ),
      list(
        label = episodic_tr(
          "pathogen.panel.config.severity.label",
          lang = lang
        ),
        value = if (is.null(pc$severity_weight) || is.na(pc$severity_weight)) {
          dash
        } else {
          episodic_format_number(pc$severity_weight, lang = lang)
        },
        meaning = episodic_tr(
          "pathogen.panel.config.severity.meaning",
          lang = lang
        )
      )
    )
  )

  if (!is.na(pc$source_ref) && nzchar(trimws(pc$source_ref %||% ""))) {
    rows <- c(
      rows,
      list(list(
        label = episodic_tr("pathogen.panel.config.source.label", lang = lang),
        # The reference itself is often a long citation string, so it goes
        # in the wide "What it does" column rather than "Value" - the
        # narrower column that every other row's short number or yes/no
        # has to keep sized for.
        value = dash,
        meaning = pc$source_ref
      ))
    )
  }

  episodic_ui_panel(
    title,
    shiny::tags$p(
      style = "font-size:12.5px;margin:0 0 12px;",
      episodic_tr_taxon(
        "pathogen.panel.config.note",
        pathogen = screen$pathogen,
        lang = lang
      )
    ),
    shiny::tags$table(
      class = "episodic-table",
      shiny::tags$thead(shiny::tags$tr(
        shiny::tags$th(episodic_tr(
          "pathogen.panel.config.col.parameter",
          lang = lang
        )),
        shiny::tags$th(episodic_tr(
          "pathogen.panel.config.col.value",
          lang = lang
        )),
        shiny::tags$th(episodic_tr(
          "pathogen.panel.config.col.meaning",
          lang = lang
        ))
      )),
      shiny::tags$tbody(
        lapply(rows, function(r) {
          shiny::tags$tr(
            shiny::tags$td(r$label),
            shiny::tags$td(r$value),
            shiny::tags$td(r$meaning)
          )
        })
      )
    )
  )
}

#' A stat tile whose value is a MEM intensity band
#'
#' The band is written on a fill of its severity colour rather than in
#' it: text in the colour itself is unreadable for the light steps (a
#' pale baseline, a yellow medium) against the tile.
#'
#' @param label,sub As for `episodic_ui_stat()`.
#' @param level One of `episodic_mem_intensity_level()`'s values, not
#'   `NA`.
#' @param lang Session language.
#' @return A stat tile.
#' @keywords internal
#' @noRd
episodic_ui_intensity_stat <- function(label,
                                       level,
                                       sub = NULL,
                                       lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  colour <- episodic_ui_intensity_colour(level)
  episodic_ui_stat(
    label,
    shiny::tags$span(
      class = "episodic-stat-badge",
      style = sprintf(
        "color:%s;background:%s;",
        episodic_ui_text_on(colour),
        colour
      ),
      episodic_tr(paste0("pathogen.intensity.", level), lang = lang)
    ),
    sub
  )
}
