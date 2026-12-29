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

# The Epidemics screen: a rail of open epidemics, a dossier with
# seasonal evidence, and the assessment pane an epidemiologist declares
# the season in.
#
# The screen's own three-pane body is in `episodic_app_ui()`, beside the
# Outbreaks screen's, rather than behind an output that renders all of
# it: a rail whose DOM is replaced whenever the list of open epidemics
# changes loses its scroll position and the row `episodic-nav.js`
# marked, on every run and every write.

#' Say so when the stream's history is missing cases the epidemic holds
#'
#' See `episodic_epidemic_object()`: the curve then falls back to the
#' epidemic's own cases, and the panels read against the history - the
#' comparison with earlier seasons, Rt, the age baseline - are drawn
#' from part of the population, or not at all. Where the cause is
#' visible (an L5 stream's code that is not the dashboard's), both codes
#' are named, since that is what the operator has to reconcile.
#'
#' @param obj The epidemic object.
#' @param lang Session language.
#' @return A `shiny::tags$div`, or `NULL` when the history is whole.
#' @keywords internal
#' @noRd
episodic_ui_epidemic_history_problem <- function(obj,
                                                 lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  problem <- obj$history_problem
  if (is.null(problem)) {
    return(NULL)
  }
  shiny::tags$div(
    class = "episodic-dossier-problem",
    role = "alert",
    shiny::tags$p(episodic_tr(
      "epidemics.history_problem",
      read = episodic_format_number(problem$n_read, lang = lang),
      linked = episodic_format_number(problem$n_linked, lang = lang),
      lang = lang
    )),
    if (!is.na(problem$dashboard_code)) {
      shiny::tags$p(episodic_tr(
        "epidemics.history_problem_region",
        stream_code = problem$stream_code,
        dashboard_code = problem$dashboard_code,
        lang = lang
      ))
    }
  )
}

#' The epidemic's outlook for the weeks ahead
#'
#' Each week ahead with its expected count and 90% interval, and, for an
#' epidemic with MEM thresholds, the chance of reaching each band that
#' week and in any of them. Shown only once the pathogen's outlooks have
#' a track record that beats expecting no change
#' (`episodic_app_epidemic_outlook()`), which the note gives; until then
#' the panel says how far along that record is, or that it does not beat
#' it. When
#' the latest run could not make one, it says why. No panel when the
#' latest run made none.
#'
#' @param obj The epidemic object.
#' @param lang Session language.
#' @return A panel, or `NULL`.
#' @keywords internal
#' @noRd
episodic_ui_epidemic_outlook_panel <- function(obj,
                                               lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  outlook <- obj$outlook
  if (is.null(outlook)) {
    return(NULL)
  }
  title <- episodic_tr("epidemics.panel.outlook.title", lang = lang)
  forecast <- outlook$forecast
  number <- function(x) episodic_format_number(x, lang = lang)
  if (!identical(forecast$status, "computed")) {
    message <- switch(forecast$status,
      insufficient_data = episodic_tr(
        paste0("epidemics.panel.outlook.", forecast$detail),
        weeks = number(outlook$min_history_weeks),
        lang = lang
      ),
      failed = episodic_tr("epidemics.panel.outlook.failed", lang = lang),
      stop("Unknown forecast status \"", forecast$status, "\".", call. = FALSE)
    )
    return(episodic_ui_panel_empty(title, message))
  }
  if (!isTRUE(outlook$shown)) {
    return(episodic_ui_panel_empty(
      title,
      if (outlook$n_scored < outlook$min_scored) {
        episodic_tr(
          "epidemics.panel.outlook.withheld",
          required = number(outlook$min_scored),
          scored = number(outlook$n_scored),
          lang = lang
        )
      } else {
        episodic_tr(
          "epidemics.panel.outlook.worse",
          scored = number(outlook$n_scored),
          relative = if (is.na(outlook$relative_wis)) {
            episodic_tr("misc.dash", lang = lang)
          } else {
            episodic_format_number(outlook$relative_wis, digits = 2, fixed = TRUE, lang = lang)
          },
          lang = lang
        )
      }
    ))
  }
  pct <- function(p) {
    if (is.na(p)) {
      episodic_tr("misc.dash", lang = lang)
    } else if (p < 0.01) {
      paste0("< ", episodic_format_number(1, lang = lang), "%")
    } else if (p > 0.99) {
      paste0("> ", episodic_format_number(99, lang = lang), "%")
    } else {
      paste0(episodic_format_number(p * 100, digits = 0, lang = lang), "%")
    }
  }
  weeks <- forecast$weeks
  bands <- episodic_outlook_bands[vapply(
    episodic_outlook_bands,
    function(band) any(!is.na(weeks[[paste0("p_", band)]])),
    logical(1)
  )]
  reach <- forecast$estimates
  band_header <- function(band) {
    episodic_tr(
      "epidemics.panel.outlook.col.band",
      band = episodic_tr(paste0("pathogen.intensity.", band), lang = lang),
      lang = lang
    )
  }
  table <- shiny::tags$table(
    class = "episodic-table",
    shiny::tags$thead(shiny::tags$tr(
      shiny::tags$th(episodic_tr("epidemics.panel.outlook.col.week", lang = lang)),
      shiny::tags$th(episodic_tr("epidemics.panel.outlook.col.expected", lang = lang)),
      lapply(bands, function(band) shiny::tags$th(band_header(band)))
    )),
    shiny::tags$tbody(
      lapply(seq_len(nrow(weeks)), function(i) {
        shiny::tags$tr(
          shiny::tags$td(episodic_format_date(weeks$target_date[i], lang = lang)),
          shiny::tags$td(episodic_tr(
            "epidemics.panel.outlook.expected_value",
            median = number(weeks$q50[i]),
            lower = number(weeks$q05[i]),
            upper = number(weeks$q95[i]),
            lang = lang
          )),
          lapply(bands, function(band) {
            shiny::tags$td(pct(weeks[[paste0("p_", band)]][i]))
          })
        )
      }),
      if (length(bands) > 0) {
        shiny::tags$tr(
          shiny::tags$td(
            colspan = 2,
            episodic_tr("epidemics.panel.outlook.any_week", lang = lang)
          ),
          lapply(bands, function(band) {
            shiny::tags$td(pct(reach$estimate[reach$quantity == paste0("p_reach_", band)]))
          })
        )
      }
    )
  )
  scored <- outlook$n_scored
  covered <- outlook$coverage_90
  relative <- outlook$relative_wis
  notes <- c(
    if ("trend" %in% forecast$params$components) {
      episodic_tr(
        "epidemics.panel.outlook.note",
        weeks = number(forecast$params$n_history_weeks),
        trend = number(forecast$params$trend_window_weeks),
        lang = lang
      )
    } else {
      episodic_tr(
        "epidemics.panel.outlook.note_history_only",
        weeks = number(forecast$params$n_history_weeks),
        lang = lang
      )
    },
    if (!is.na(relative)) {
      episodic_tr(
        "epidemics.panel.outlook.track",
        scored = number(scored),
        coverage = number(round(covered * 100)),
        relative = episodic_format_number(relative, digits = 2, fixed = TRUE, lang = lang),
        lang = lang
      )
    } else {
      episodic_tr(
        "epidemics.panel.outlook.track_no_relative",
        scored = number(scored),
        coverage = number(round(covered * 100)),
        lang = lang
      )
    },
    if (length(bands) == 0) episodic_tr("epidemics.panel.outlook.no_bands", lang = lang)
  )
  episodic_ui_panel(
    title,
    note = paste(notes, collapse = " "),
    table
  )
}

#' Rt on the epidemic area's whole incidence
#' @keywords internal
#' @noRd
episodic_ui_epidemic_rt_panel <- function(obj,
                                          lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  # Suppressed entirely where Rt does not apply to the pathogen, as on
  # the Outbreaks dossier: a panel explaining that a food-borne pathogen
  # has no reproduction number is not something to read on every visit.
  if (!isTRUE(obj$rt_applicable)) {
    return(NULL)
  }
  if (is.null(obj$rt) || nrow(obj$rt) == 0) {
    return(episodic_ui_panel_empty(
      episodic_tr("panel.rt.title", lang = lang),
      episodic_tr(
        paste0(
          "panel.rt.unavailable.",
          if (is.na(obj$rt_unavailable_reason)) {
            "insufficient_history"
          } else {
            obj$rt_unavailable_reason
          }
        ),
        lang = lang
      )
    ))
  }
  episodic_ui_panel(
    episodic_tr("panel.rt.title", lang = lang),
    note = episodic_tr("epidemics.panel.rt.note", lang = lang),
    episodic_ui_rt_plot(obj$rt, lang = lang)
  )
}

#' Tests performed and positivity
#' @keywords internal
#' @noRd
episodic_ui_epidemic_denominator_panel <- function(obj,
                                                   lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (is.null(obj$denominator)) {
    return(episodic_ui_panel_empty(
      episodic_tr("epidemics.panel.denominator.title", lang = lang),
      episodic_tr("epidemics.panel.denominator.empty", lang = lang)
    ))
  }
  note <- episodic_tr("epidemics.panel.denominator.note", lang = lang)
  if (isTRUE(obj$denominator_catchment_only)) {
    note <- paste(
      note,
      episodic_tr("epidemics.panel.denominator.catchment_only", lang = lang)
    )
  }
  episodic_ui_panel(
    episodic_tr("epidemics.panel.denominator.title", lang = lang),
    aside = episodic_tr("panel.denominator.aside", lang = lang),
    note = shiny::HTML(note),
    episodic_ui_tests_plot(obj$denominator, lang = lang)
  )
}

#' Where the epidemic's cases are: the choropleth
#'
#' The Outbreaks dossier's geography panel on the epidemic's own cases:
#' one map cropped to them, and the postcode bars.
#' @keywords internal
#' @noRd
episodic_ui_epidemic_geo_panel <- function(obj,
                                           lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  geo <- obj$concentration_geo
  episodic_ui_geo_panel(
    list(
      concentration = geo,
      n_cases = if (is.null(geo)) {
        obj$n_cases
      } else {
        geo$total + geo$n_unknown_pc
      }
    ),
    lang = lang,
    # One map: an epidemic's cases span its region or province, so the
    # cropped frame is already the whole of it.
    context_map = FALSE
  )
}

#' Which care lines the epidemic's cases were found in
#' @keywords internal
#' @noRd
episodic_ui_epidemic_care_line_panel <- function(obj,
                                                 lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (is.null(obj$care_lines)) {
    return(episodic_ui_panel_empty(
      episodic_tr("pathogen.panel.care_line.title", lang = lang),
      episodic_tr("misc.none", lang = lang)
    ))
  }
  episodic_ui_panel(
    episodic_tr("pathogen.panel.care_line.title", lang = lang),
    note = episodic_tr("pathogen.panel.care_line.note", lang = lang),
    episodic_ui_bars(obj$care_lines, lang = lang)
  )
}

#' Contributing institutions
#' @keywords internal
#' @noRd
episodic_ui_epidemic_institutions_panel <- function(obj,
                                                    lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  inst <- obj$institutions
  if (is.null(inst) || nrow(inst) == 0) {
    return(episodic_ui_panel_empty(
      episodic_tr("epidemics.panel.institutions.title", lang = lang),
      episodic_tr("epidemics.panel.institutions.empty", lang = lang)
    ))
  }

  total <- sum(inst$n_cases)
  rows <- lapply(seq_len(nrow(inst)), function(i) {
    shiny::tags$tr(
      shiny::tags$td(inst$display_name[i]),
      shiny::tags$td(episodic_format_number(inst$n_cases[i], lang = lang)),
      shiny::tags$td(episodic_format_number(
        inst$n_cases[i] / total * 100,
        digits = 1,
        lang = lang
      ))
    )
  })

  episodic_ui_panel(
    episodic_tr("epidemics.panel.institutions.title", lang = lang),
    shiny::tags$div(
      style = "overflow-x:auto;",
      shiny::tags$table(
        class = "episodic-table",
        shiny::tags$thead(shiny::tags$tr(
          shiny::tags$th(episodic_tr("epidemics.panel.institutions.col_name", lang = lang)),
          shiny::tags$th(episodic_tr("column.cases", lang = lang)),
          shiny::tags$th(episodic_tr("epidemics.panel.institutions.col_share", lang = lang))
        )),
        shiny::tags$tbody(rows)
      )
    )
  )
}

#' Outbreaks occurring during this epidemic
#'
#' The app's own cluster table, so a row reads, hovers and opens exactly
#' as it does on the Outbreaks and Pathogens screens, and carries the
#' outbreak's state: which of the outbreaks that ran during the epidemic
#' are still open is the question this panel is read for.
#'
#' @param obj The epidemic object.
#' @param lang Session language.
#' @return A `shiny::tags$section`.
#' @keywords internal
#' @noRd
episodic_ui_epidemic_during_panel <- function(obj,
                                              lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  during <- obj$during_outbreaks
  if (is.null(during) || nrow(during) == 0) {
    return(episodic_ui_panel(
      episodic_tr("epidemics.panel.during.title", lang = lang),
      shiny::tags$p(
        class = "episodic-panel-empty",
        episodic_tr("epidemics.none_detected", lang = lang)
      )
    ))
  }

  episodic_ui_panel(
    episodic_tr("epidemics.panel.during.title", lang = lang),
    aside = episodic_count_phrase(
      nrow(during),
      episodic_tr("unit.outbreak", lang = lang),
      episodic_tr("unit.outbreaks", lang = lang),
      lang = lang
    ),
    shiny::tags$div(
      style = "overflow-x:auto;",
      episodic_ui_cluster_table(
        during,
        context = list(
          episodic_ui_cluster_col_level(lang = lang),
          episodic_ui_cluster_col_place(lang = lang)
        ),
        outcome = list(
          episodic_ui_cluster_col(
            episodic_tr("column.state", lang = lang),
            function(row) {
              if (is.null(row$state_label) || is.na(row$state_label)) {
                episodic_tr("misc.dash", lang = lang)
              } else {
                row$state_label
              }
            }
          )
        ),
        lang = lang
      )
    )
  )
}

