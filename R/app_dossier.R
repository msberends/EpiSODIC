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

#' The line list panel's locked state for signed-out visitors
#'
#' Rendered as a locked panel explaining that signing in reveals it,
#' not as an absent tab - so it stays in the same position in the panel
#' order either way.
#' @keywords internal
#' @noRd
episodic_ui_linelist_locked_panel <- function(lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  episodic_ui_panel(
    episodic_tr("linelist.locked_title", lang = lang),
    shiny::tags$div(
      class = "episodic-locked-panel",
      shiny::tags$span(class = "episodic-lock-icon", "\U0001F512"),
      shiny::tags$p(episodic_tr("linelist.locked_message", lang = lang))
    )
  )
}

#' A free-text, markdown-formatted note per cluster
#'
#' Open to any signed-in role, not only assessors - unlike the
#' assessment rationale, this is a scratchpad, not a formal verdict. Two
#' mutually-exclusive `<div>`s (rendered view, editable textarea) and two
#' mutually-exclusive buttons ("edit" swaps to the textarea and reveals
#' "save"), toggled by plain client-side `style.display` - the same idiom
#' every other interactive element in this file uses; see
#' `episodic_ui_report_panel()`'s render button for the precedent. Saving
#' fires `note_save_submit`, handled by `episodic_app_server_notes()`,
#' which re-renders only `output$notes_pane` (see `app_server.R`) on
#' every submit, written or not, not the rest of the dossier - that
#' redraw is what puts this panel back in view mode, showing the freshly
#' saved note on a real save and the unchanged one on a Save that wrote
#' nothing, so no client-side "cancel" path is needed. Keeping this panel
#' behind its own
#' `uiOutput()` rather than inline in the pane is what
#' makes that possible: the dossier's other panels, several of them
#' plots, are otherwise untouched by a note save.
#' @param prefix The id prefix for this panel's elements. Both
#'   surveillance screens are in the page at once (see
#'   `episodic_app_ui()`), each with a notes panel of its own, and two
#'   elements sharing an id would give `getElementById()` a choice to
#'   make that neither panel intends.
#' @keywords internal
#' @noRd
episodic_ui_notes_panel <- function(con,
                                    cluster_id,
                                    current_user,
                                    lang = Sys.getenv("EPISODIC_LANGUAGE"),
                                    prefix = "notes") {
  id <- function(suffix) paste0(prefix, "-", suffix)
  note <- episodic_db_cluster_note_current(con, cluster_id)
  note_text <- if (nrow(note) > 0) note$note_text[1] else ""

  episodic_ui_panel(
    episodic_tr("panel.notes.title", lang = lang),
    aside = if (nrow(note) > 0) {
      shiny::tags$button(
        class = "episodic-btn episodic-notes-history-btn",
        type = "button",
        onclick = sprintf(
          "Shiny.setInputValue('note_history_open', %d, {priority: 'event'});",
          cluster_id
        ),
        episodic_tr("notes.history_button", lang = lang)
      )
    },
    shiny::tags$div(
      id = id("view"),
      if (nzchar(trimws(note_text))) {
        episodic_ui_render_markdown(note_text)
      } else {
        shiny::tags$p(
          class = "episodic-panel-empty",
          episodic_tr("panel.notes.empty", lang = lang)
        )
      }
    ),
    if (!is.null(current_user)) {
      shiny::tagList(
        shiny::tags$div(
          id = id("edit"),
          class = "episodic-form-group",
          style = "display:none;",
          shiny::tags$textarea(
            id = id("textarea"),
            rows = 6,
            note_text
          )
        ),
        shiny::tags$button(
          id = id("edit-button"),
          class = "episodic-btn",
          style = "margin-top:8px;",
          onclick = sprintf(
            paste0(
              "document.getElementById('%s').style.display='none'; ",
              "document.getElementById('%s').style.display='block'; ",
              "this.style.display='none'; ",
              "document.getElementById('%s').style.display='inline-block';"
            ),
            id("view"),
            id("edit"),
            id("save-button")
          ),
          episodic_tr("notes.edit_button", lang = lang)
        ),
        shiny::tags$button(
          id = id("save-button"),
          class = "episodic-btn episodic-btn-primary",
          style = "display:none;margin-top:8px;",
          # One input for both panels: the handler is about a cluster,
          # and which panel named it changes nothing about the write.
          onclick = sprintf(
            "Shiny.setInputValue('note_save_submit', {cluster_id: %d, note_text: document.getElementById('%s').value}, {priority: 'event'});",
            cluster_id,
            id("textarea")
          ),
          episodic_tr("notes.save_button", lang = lang)
        )
      )
    }
  )
}

#' The cluster notes' full change history, as a diff timeline
#'
#' Every saved version, newest first, each diffed against the version
#' that preceded it (`episodic_notes_diff_html()`) - the very first
#' version is diffed against an empty string, so it renders as one long
#' insertion, matching how a first commit reads in `git diff`. The
#' meta line reuses the "datetime \u00b7 actor" idiom of
#' `episodic_ui_timeline_entry()` in the assessment rail.
#' @param con A [DBI::DBIConnection-class].
#' @param cluster_id A cluster id.
#' @param lang Session language.
#' @return A `shiny::modalDialog`.
#' @keywords internal
#' @noRd
episodic_ui_notes_history_modal <- function(con,
                                            cluster_id,
                                            lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  history <- episodic_db_cluster_note_history(con, cluster_id)
  unknown <- episodic_tr("misc.unknown", lang = lang)

  shiny::modalDialog(
    title = episodic_tr("notes.history_modal_title", lang = lang),
    easyClose = TRUE,
    size = "l",
    footer = shiny::tags$button(
      class = "episodic-btn",
      type = "button",
      `data-bs-dismiss` = "modal",
      episodic_tr("misc.close", lang = lang)
    ),
    if (nrow(history) == 0) {
      shiny::tags$p(
        class = "episodic-panel-empty",
        episodic_tr("notes.history_empty", lang = lang)
      )
    } else {
      lapply(rev(seq_len(nrow(history))), function(i) {
        previous_text <- if (i == 1) "" else history$note_text[i - 1]
        full_name <- history$full_name[i]
        shiny::tags$div(
          class = "episodic-notes-history-entry",
          shiny::tags$div(
            class = "episodic-timeline-meta",
            sprintf(
              "%s \u00b7 %s",
              episodic_ui_format_stamp(history$created_at[i], lang = lang),
              if (is.na(full_name)) unknown else full_name
            )
          ),
          shiny::tags$div(
            class = "episodic-notes-diff-body",
            episodic_notes_diff_html(previous_text, history$note_text[i])
          )
        )
      })
    }
  )
}

#' @keywords internal
#' @noRd
episodic_ui_trend_panel <- function(con,
                                    obj,
                                    lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  trend <- episodic_app_trend(con, obj$stream_id)
  if (nrow(trend) < 4) {
    return(episodic_ui_panel_empty(
      episodic_tr("panel.trend.title", lang = lang),
      shiny::HTML(episodic_tr(
        "panel.trend.unavailable",
        detector = episodic_ui_detector_links("farrington", lang = lang),
        lang = lang
      ))
    ))
  }
  episodic_ui_panel(
    episodic_tr("panel.trend.title", lang = lang),
    aside = episodic_tr(
      "panel.trend.aside",
      weeks = episodic_format_number(nrow(trend), lang = lang),
      lang = lang
    ),
    note = shiny::HTML(episodic_tr(
      "panel.trend.note",
      detector = episodic_ui_detector_links("farrington", lang = lang),
      lang = lang
    )),
    episodic_ui_trend_plot(trend, lang = lang)
  )
}

#' @keywords internal
#' @noRd
episodic_ui_rt_panel <- function(obj, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  # Suppressed entirely when rt_applicable is false - not even an
  # empty-state panel, unlike a section that is merely awaiting more data.
  if (!isTRUE(obj$rt_applicable)) {
    return(NULL)
  }
  if (is.null(obj$rt) || nrow(obj$rt) == 0) {
    msg <- episodic_tr(
      paste0(
        "panel.rt.unavailable.",
        obj$rt_unavailable_reason %||% "insufficient_history"
      ),
      lang = lang
    )
    return(episodic_ui_panel_empty(
      episodic_tr("panel.rt.title", lang = lang),
      msg
    ))
  }
  episodic_ui_panel(
    episodic_tr("panel.rt.title", lang = lang),
    note = episodic_tr("panel.rt.note", lang = lang),
    episodic_ui_rt_plot(obj$rt, lang = lang)
  )
}

#' @keywords internal
#' @noRd
episodic_ui_similar_clusters_panel <- function(con,
                                               cluster_id,
                                               lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  similar <- episodic_app_similar_clusters(con, cluster_id, lang = lang)
  if (nrow(similar) == 0) {
    return(episodic_ui_panel_empty(
      episodic_tr("panel.similar.title", lang = lang),
      episodic_tr("panel.similar.unavailable", lang = lang)
    ))
  }
  episodic_ui_panel(
    episodic_tr("panel.similar.title", lang = lang),
    episodic_ui_cluster_table(
      similar,
      context = list(episodic_ui_cluster_col(
        episodic_tr("column.place", lang = lang),
        function(row) paste0(row$level_label, " \u00b7 ", row$place)
      )),
      outcome = list(
        episodic_ui_cluster_col_verdict(lang = lang),
        episodic_ui_cluster_col_closed_at(lang = lang)
      ),
      lang = lang
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_denominator_panel <- function(obj,
                                          lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (
    is.null(obj$denominator) ||
      is.null(obj$denominator$series) ||
      nrow(obj$denominator$series) < 2
  ) {
    return(episodic_ui_panel_empty(
      episodic_tr("panel.denominator.title", lang = lang),
      episodic_tr("panel.denominator.unavailable", lang = lang)
    ))
  }
  episodic_ui_panel(
    episodic_tr("panel.denominator.title", lang = lang),
    aside = episodic_tr("panel.denominator.aside", lang = lang),
    note = episodic_tr("panel.denominator.note", lang = lang),
    episodic_ui_tests_plot(obj$denominator$series, lang = lang)
  )
}

#' Where a cluster's cases are: a detail map, a context map and the bars
#'
#' Shared by both dossiers.
#'
#' @param obj A list with `concentration` (`episodic_app_concentration()`)
#'   and `n_cases`.
#' @param lang Session language.
#' @param context_map Whether to draw the uncropped map of the whole
#'   reference extent beside the cropped one. An outbreak's cases sit in
#'   a corner of the region, and the second map is where that corner is;
#'   an epidemic's cases span the region or province, so the cropped
#'   frame already is the whole of it and a second map repeats it.
#' @keywords internal
#' @noRd
episodic_ui_geo_panel <- function(obj,
                                  lang = Sys.getenv("EPISODIC_LANGUAGE"),
                                  context_map = TRUE) {
  if (is.null(obj$concentration)) {
    return(episodic_ui_panel_empty(
      episodic_tr("panel.geo.title", lang = lang),
      episodic_tr("panel.geo.empty", lang = lang),
      aside = episodic_tr("panel.geo.aside", lang = lang)
    ))
  }
  map_chart <- episodic_ui_geo_map_chart(obj$concentration$rows)
  # A second, uncropped map alongside the detail one: the cropped view
  # is deliberately tight around the cases (see panel.geo.map_note), which
  # is exactly what throws away where in the wider region that tight
  # frame actually sits. Only rendered when the detail map itself
  # rendered - no point showing region-wide context for a fallback bar
  # breakdown.
  context_chart <- if (!is.null(map_chart) && context_map) {
    episodic_ui_geo_map_chart(obj$concentration$rows, crop = FALSE)
  }
  # A broken chart-rendering environment (see episodic_graphics_probe())
  # cannot draw the map at all - fall back to the bar breakdown exactly as
  # if no geographic data were available, but say why the map itself is
  # missing rather than leaving that silent.
  graphics_issue <- if (!is.null(map_chart)) episodic_graphics_probe()
  if (!is.null(graphics_issue)) {
    map_chart <- NULL
    context_chart <- NULL
  }
  n_unknown <- obj$concentration$n_unknown_pc %||% 0
  notes <- c(
    if (!is.null(graphics_issue)) {
      episodic_graphics_error_message(graphics_issue, lang = lang)
    },
    if (n_unknown > 0) {
      # Stated rather than silently dropped: the concentration share, and
      # with it the spatial term of the priority score, is computed over
      # the cases with a known PC only.
      episodic_tr(
        "panel.geo.unknown_pc",
        n = episodic_format_number(n_unknown, lang = lang),
        total = episodic_format_number(obj$n_cases, lang = lang),
        lang = lang
      )
    },
    # A PC-to-province mapping that cannot be read is a configuration
    # problem an assessor reading this panel is the first to feel -
    # the provinces beside the postcodes simply stop appearing - so the
    # reason is here, in words, rather than only in the operator's log.
    if (!is.na(obj$concentration$province_error %||% NA_character_)) {
      episodic_tr(
        "panel.geo.province_error",
        reason = obj$concentration$province_error,
        lang = lang
      )
    }
  )
  note <- if (length(notes) > 0) paste(notes, collapse = " ")
  # Each postcode under the province it is actually detected under (the
  # lattice's own L4 unit, see `episodic_pc_to_province()`), because
  # "9713" says nothing on its own to anyone who does not already know
  # the region, and a cluster spread over two provinces is a different
  # thing from one inside a single province. `rows$label` itself stays
  # the bare PC - it is the map's join key.
  bars <- episodic_ui_geo_bar_rows(obj$concentration$rows, lang = lang)
  episodic_ui_panel(
    episodic_tr("panel.geo.title", lang = lang),
    aside = episodic_tr("panel.geo.aside", lang = lang),
    note = note,
    if (is.null(map_chart)) {
      episodic_ui_bars(
        utils::head(bars, 8),
        unit = episodic_tr("panel.geo.unit", lang = lang),
        lang = lang
      )
    } else {
      shiny::tagList(
        shiny::tags$div(
          class = if (is.null(context_chart)) {
            "episodic-geo-single"
          } else {
            "episodic-geo-maps"
          },
          shiny::renderPlot(
            map_chart,
            height = episodic_ui_map_render_height(
              map_chart,
              width = if (is.null(context_chart)) 640 else 400
            )
          ),
          if (!is.null(context_chart)) {
            shiny::renderPlot(
              context_chart,
              height = episodic_ui_map_render_height(
                context_chart,
                width = 400
              )
            )
          }
        ),
        # The map is cropped to the cases, so the areas around the edge
        # are context, not absence of cases elsewhere - say so.
        shiny::tags$p(
          class = "episodic-panel-note",
          episodic_tr("panel.geo.map_note", lang = lang)
        ),
        episodic_ui_bars(utils::head(bars, 8), lang = lang)
      )
    }
  )
}

#' PC bars labelled with the province each PC falls in
#'
#' The concentration rows keep `label` as the bare PC because
#' `episodic_geo_join()` joins the map geometry on it. This is the
#' display form of the same rows - `"9713"` and its province, separated
#' by a middot - and the bare PC where no province resolved, so a missing
#' mapping shows as a missing province rather than as an invented one.
#'
#' The separator is written as a `\u00b7` escape rather than as a literal
#' character, as everywhere else in this codebase: source parsed under a
#' non-UTF-8 locale mangles the literal into the text `<U+00B7>`, which
#' is then what an assessor reads on the screen.
#'
#' The province code is shown exactly as configured, for the same reason
#' `episodic_app_format_region()` does: an operator has to be able to see,
#' character for character, whether their own mapping is producing what
#' they expect.
#'
#' @param rows `episodic_app_concentration()$rows`.
#' @param lang Session language.
#' @return The same data frame with `label` rewritten for display.
#' @keywords internal
#' @noRd
episodic_ui_geo_bar_rows <- function(rows,
                                     lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  province <- rows$province %||% rep(NA_character_, nrow(rows))
  named <- !is.na(province) & nzchar(province)
  rows$label[named] <- paste0(
    rows$label[named],
    " \u00b7 ",
    province[named]
  )
  rows
}

#' Where a cluster's cases are
#'
#' By institution when they come from two or more: an epidemic, or an
#' area's outbreak, names the places its cases are at and how many each
#' holds, so it reads as these homes and these practices rather than as a
#' count. Within one place, by ward in a hospital and by specialism
#' elsewhere.
#' Cases with no institution recorded are not counted under an invented
#' one.
#' @keywords internal
#' @noRd
episodic_ui_places_panel <- function(con,
                                     cluster_id,
                                     obj,
                                     lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  cases <- episodic_db_cluster_cases(con, cluster_id)
  institutions <- episodic_epidemic_institutions(con, cases, lang = lang)
  if (nrow(institutions) >= 2) {
    return(episodic_ui_panel(
      episodic_tr("panel.places.title_institutions", lang = lang),
      episodic_ui_bars(
        data.frame(
          label = institutions$display_name,
          n = institutions$n_cases,
          stringsAsFactors = FALSE
        ),
        lang = lang
      )
    ))
  }
  is_hospital <- obj$level == "pathogen_ward" ||
    (nrow(cases) > 0 && !all(is.na(cases$ward)))
  title <- episodic_tr(
    if (is_hospital) {
      "panel.places.title_ward"
    } else {
      "panel.places.title_institution"
    },
    lang = lang
  )

  group_col <- if (is_hospital) "ward" else "specialism"
  if (nrow(cases) == 0 || all(is.na(cases[[group_col]]))) {
    return(episodic_ui_panel_empty(
      title,
      episodic_tr("misc.none", lang = lang)
    ))
  }
  tab <- sort(table(cases[[group_col]]), decreasing = TRUE)
  rows <- data.frame(
    label = names(tab),
    n = as.integer(tab),
    stringsAsFactors = FALSE
  )
  episodic_ui_panel(title, episodic_ui_bars(rows, lang = lang))
}

#' What this cluster suppressed: the same outbreak, seen wider or narrower
#'
#' The lattice watches these cases at several levels at once, and only one
#' of those levels becomes a dossier. This panel is where the others go,
#' so that "one cluster" never has to mean "we threw the other views
#' away" - an assessor can see that the ward outbreak in front of them is
#' also what the hospital-level stream was flagging. Beside them, the
#' outbreaks of the same pathogen elsewhere in the same weeks, which share
#' no case and may or may not be related.
#' @keywords internal
#' @noRd
episodic_ui_related_panel <- function(con,
                                      cluster_id,
                                      lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  suppressed <- episodic_db_clusters_suppressed_by(con, cluster_id)
  linked <- episodic_db_clusters_linked_to(con, cluster_id)
  concurrent <- episodic_db_clusters_concurrent_with(con, cluster_id)
  if (nrow(suppressed) == 0 && nrow(linked) == 0 && nrow(concurrent) == 0) {
    return(NULL)
  }

  # Both relations in one table, because to an assessor they are one
  # question - what else are these cases in? - and they differ only in
  # what was done about it: absorbed into this dossier, or left standing
  # as its own. That difference is what `unlinked_reason` carries: a
  # linked cluster is a dossier of its own and its row opens it, while a
  # suppressed one was a cluster in its own right until this dossier
  # absorbed it, so its id is marked and hovering it says exactly that.
  cols <- c(
    "cluster_id",
    "pathogen",
    "level",
    "n_cases",
    "first_day",
    "last_day",
    "priority_score"
  )
  related <- rbind(
    if (nrow(linked) > 0) {
      cbind(
        linked[, cols],
        relation = "linked",
        shared_cases = linked$shared_cases,
        unlinked_reason = NA_character_,
        stringsAsFactors = FALSE
      )
    },
    if (nrow(concurrent) > 0) {
      cbind(
        concurrent[, cols],
        relation = "concurrent",
        shared_cases = NA_integer_,
        unlinked_reason = NA_character_,
        stringsAsFactors = FALSE
      )
    },
    if (nrow(suppressed) > 0) {
      cbind(
        suppressed[, cols],
        relation = "suppressed",
        shared_cases = NA_integer_,
        unlinked_reason = episodic_tr(
          "cluster.unlinked.suppressed",
          ref = episodic_object_ref(
            cluster_id,
            episodic_app_cluster_scale(con, cluster_id),
            lang = lang
          ),
          lang = lang
        ),
        stringsAsFactors = FALSE
      )
    }
  )
  related <- episodic_db_attach_case_days(con, related)
  related <- episodic_app_filed_cases(con, related)
  # Named only where one of them is another pathogen than the dossier's.
  own <- episodic_db_get_query(
    con,
    "SELECT s.pathogen FROM episodic_cluster c
     INNER JOIN episodic_stream s ON s.stream_id = c.stream_id
     WHERE c.cluster_id = ?",
    params = list(cluster_id)
  )$pathogen
  names_differ <- any(related$pathogen != own)

  episodic_ui_panel(
    episodic_tr("panel.related.title", lang = lang),
    shiny::tagList(
      shiny::tags$p(
        class = "episodic-panel-note",
        episodic_tr("panel.related.note", lang = lang)
      ),
      episodic_ui_cluster_table(
        related,
        context = c(
          if (names_differ) {
            list(episodic_ui_cluster_col(
              episodic_tr("column.pathogen", lang = lang),
              function(row) shiny::HTML(episodic_ui_italicise_taxon(row$pathogen, lang = lang))
            ))
          },
          list(
            episodic_ui_cluster_col(
              episodic_tr("column.level", lang = lang),
              function(row) {
                episodic_tr(paste0("level.", row$level), lang = lang)
              }
            ),
            episodic_ui_cluster_col(
              episodic_tr("column.relation", lang = lang),
              function(row) {
                episodic_tr(paste0("relation.", row$relation), lang = lang)
              }
            )
          )
        ),
        outcome = list(episodic_ui_cluster_col(
          episodic_tr("column.shared_cases", lang = lang),
          function(row) {
            if (is.na(row$shared_cases)) {
              episodic_tr("misc.dash", lang = lang)
            } else {
              row$shared_cases
            }
          }
        )),
        lang = lang
      )
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_linelist_panel <- function(con,
                                       cluster_id,
                                       obj,
                                       lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  ll <- episodic_app_linelist(con, cluster_id)
  cols <- episodic_app_linelist_columns(ll, obj$pathogen)
  labels <- vapply(
    cols,
    function(c) {
      episodic_tr(
        paste0(
          "panel.linelist.col.",
          switch(c,
            patient_key = "patient",
            lab_number = "lab_number",
            sample_date = "date",
            pathogen = "pathogen",
            marker = "marker",
            sex = "sex",
            age = "age",
            pc = "pc",
            ward = "ward",
            specialism = "specialism"
          )
        ),
        lang = lang
      )
    },
    character(1)
  )

  episodic_ui_panel(
    episodic_tr("panel.linelist.title", lang = lang),
    aside = episodic_tr(
      "panel.linelist.aside",
      shown = episodic_format_number(nrow(ll), lang = lang),
      total = episodic_format_number(obj$n_cases, lang = lang),
      lang = lang
    ),
    shiny::tags$table(
      class = "episodic-table",
      shiny::tags$thead(shiny::tags$tr(lapply(labels, shiny::tags$th))),
      shiny::tags$tbody(
        lapply(seq_len(nrow(ll)), function(i) {
          row <- ll[i, ]
          shiny::tags$tr(lapply(cols, function(c) {
            value <- row[[c]]
            if (identical(c, "sex")) {
              value <- episodic_sex_label(value, lang = lang)
            }
            if (identical(c, "pathogen")) {
              return(shiny::tags$td(shiny::HTML(episodic_ui_italicise_taxon(value, lang = lang))))
            }
            if (identical(c, "marker") && is.na(value)) {
              value <- NULL
            }
            shiny::tags$td(as.character(
              value %||% episodic_tr("misc.dash", lang = lang)
            ))
          }))
        })
      )
    ),
    if (nrow(ll) > 0) episodic_ui_linelist_downloads(lang = lang)
  )
}

#' The buttons under the line list
#'
#' Excel to fill in what a laboratory does not know, CSV for R and other
#' software. Without openxlsx2 there is only the second, and a line that says why.
#' @keywords internal
#' @noRd
episodic_ui_linelist_downloads <- function(lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  excel <- episodic_excel_available()
  shiny::tagList(
    shiny::tags$p(
      class = "episodic-panel-note",
      episodic_tr("panel.linelist.download_note", lang = lang),
      if (!excel) paste0(" ", episodic_tr("panel.linelist.download_no_excel", lang = lang))
    ),
    shiny::tags$div(
      class = "episodic-form-actions",
      if (excel) {
        shiny::downloadButton(
          "linelist_xlsx",
          episodic_tr("panel.linelist.download_excel", lang = lang),
          class = "episodic-btn episodic-btn-primary",
          icon = NULL
        )
      },
      shiny::downloadButton(
        "linelist_csv",
        episodic_tr("panel.linelist.download_csv", lang = lang),
        class = "episodic-btn",
        icon = NULL
      )
    )
  )
}

#' The report panel: existing versions plus a render-on-demand button
#'
#' "The cron pre-renders for every cluster with a verdict of
#' possible_epidemic or above; admins can re-render on demand, producing
#' a new version". The button only renders for a signed-in assessor,
#' matching every other write action; the version list itself is visible
#' to anyone, since a rendered report's existence is not sensitive the
#' way its line-list *contents* are. A version links to its report, in a
#' new tab, only for a signed-in visitor and only while its file exists.
#' Under the same condition, the latest version has a share button
#' (`www/episodic-share.js`): it hands the report's file to the device's
#' share sheet, to attach it to an email or a chat message, or downloads
#' it where the browser has no share sheet for files.
#'
#' Without the Quarto CLI nothing can be rendered, so an assessor gets a
#' note saying so, with a link to the setup guide, instead of the button.
#' @param scale `"outbreak"` or `"epidemic"`, for the panel's words and
#'   the reference in the shared file's name.
#' @keywords internal
#' @noRd
episodic_ui_report_panel <- function(con,
                                     cluster_id,
                                     current_user,
                                     lang = Sys.getenv("EPISODIC_LANGUAGE"),
                                     report_href = NULL,
                                     scale = "outbreak") {
  reports <- episodic_db_reports_for_cluster(con, cluster_id)
  # The same condition the line list is shown on, since a rendered report
  # carries it by default; `episodic_app_report_response()` checks it again
  # when the link is followed.
  linkable <- !is.null(report_href) && !is.null(current_user)
  latest <- if (nrow(reports) > 0) reports[nrow(reports), ]
  shareable <- linkable && !is.null(latest) && file.exists(latest$file_path)
  epidemic <- identical(scale, "epidemic")
  episodic_ui_panel(
    episodic_tr(if (epidemic) "panel.report.title_epidemic" else "panel.report.title", lang = lang),
    if (nrow(reports) == 0) {
      shiny::tags$p(
        class = "episodic-panel-empty",
        episodic_tr(if (epidemic) "panel.report.empty_epidemic" else "panel.report.empty", lang = lang)
      )
    } else {
      shiny::tags$ul(
        style = "font-size:12.5px;padding-inline-start:18px;",
        lapply(rev(seq_len(nrow(reports))), function(i) {
          row <- reports[i, ]
          line <- episodic_tr(
            "panel.report.version_line",
            version = row$version_no,
            when = episodic_ui_format_stamp(row$rendered_at, lang = lang),
            lang = lang
          )
          if (linkable && file.exists(row$file_path)) {
            line <- shiny::tags$a(
              href = report_href(row$report_id),
              target = "_blank",
              rel = "noopener",
              line
            )
          }
          shiny::tags$li(line)
        })
      )
    },
    if (shareable) {
      episodic_ui_report_share_button(latest, cluster_id, report_href, scale = scale, lang = lang)
    },
    if (episodic_user_is_assessor(current_user) && !episodic_quarto_available()) {
      shiny::tags$p(
        class = "episodic-panel-note",
        episodic_tr("panel.report.no_quarto", lang = lang),
        " ",
        shiny::tags$a(
          href = "https://msberends.github.io/EpiSODIC/articles/deployment.html#outbreak-reports-and-quarto",
          target = "_blank",
          rel = "noopener noreferrer",
          episodic_tr("panel.report.no_quarto_link", lang = lang)
        )
      )
    } else if (episodic_user_is_assessor(current_user)) {
      shiny::tagList(
        shiny::uiOutput("report_render_error"),
        shiny::tags$button(
          id = "report-render-button",
          class = "episodic-btn",
          # Disabling the button and showing the "generating" text happens
          # here, client-side, at click time: without background workers
          # the render blocks the session, so nothing pushed from a Shiny
          # observer could appear before it finishes. With workers it runs
          # as a task. episodic_app_server_report() clears both again once
          # it is done (a fresh dossier pane on success, a small reset
          # script alongside the error message on failure).
          onclick = sprintf(
            "this.disabled=true; document.getElementById('report-render-pending').style.display='block'; Shiny.setInputValue('report_render_submit', %d, {priority: 'event'})",
            cluster_id
          ),
          episodic_tr("panel.report.render_button", lang = lang)
        ),
        shiny::tags$p(
          id = "report-render-pending",
          style = "display:none;font-size:12.5px;color:var(--episodic-muted);margin-top:6px;",
          episodic_tr("panel.report.pending", lang = lang)
        )
      )
    },
    if (episodic_user_is_assessor(current_user)) {
      episodic_ui_report_schedule_section(con, cluster_id, lang = lang)
    }
  )
}

#' The button that shares the latest rendered report as a file
#'
#' Handled by `www/episodic-share.js`, which fetches the report through
#' the session's own route (`report_href`, so the same sign-in check
#' applies) and hands it to the share sheet, or downloads it.
#' @param report One row of `episodic_db_reports_for_cluster()`.
#' @keywords internal
#' @noRd
episodic_ui_report_share_button <- function(report,
                                            cluster_id,
                                            report_href,
                                            scale = "outbreak",
                                            lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  ref <- episodic_object_ref(cluster_id, scale, lang = lang)
  date <- episodic_ui_format_datetime(report$rendered_at, fmt = "%Y-%m-%d")
  if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date)) {
    date <- ""
  }
  name <- trimws(paste(
    episodic_tr("panel.report.share_file", ref = ref, version = report$version_no, lang = lang),
    date
  ))
  label <- episodic_tr("panel.report.share_button", lang = lang)
  shiny::tags$button(
    type = "button",
    class = "episodic-btn episodic-share-file",
    style = "margin-block-end:10px;",
    `data-share-url` = report_href(report$report_id),
    `data-share-name` = paste0(gsub("[\\\\/:*?\"<>|]+", " ", name), ".html"),
    `data-share-title` = name,
    `data-share-failed` = episodic_tr("panel.report.share_failed", lang = lang),
    shiny::HTML(paste0(
      '<svg viewBox="0 0 24 24" aria-hidden="true" focusable="false">',
      '<path d="M8.75 10.25H7.5A2.25 2.25 0 0 0 5.25 12.5v6A2.25 2.25 0 0 0 7.5 20.75h9',
      'a2.25 2.25 0 0 0 2.25-2.25v-6a2.25 2.25 0 0 0-2.25-2.25h-1.25"/>',
      '<path d="M12 14.25V3.5M8.5 7 12 3.5 15.5 7"/>',
      "</svg>"
    )),
    shiny::tags$span(label)
  )
}

#' The "scheduled reports" section of the Reports panel
#'
#' A standing subscription is for colleagues without an EpiSODIC account
#' (or only a `viewer` one) who need this report on a cadence without
#' opening the dashboard - see [episodic_scheduled_reports]. Shows either
#' the form to set one up (no active schedule), or the current schedule
#' plus its most recent send attempt and a cancel button - including,
#' when the cron already ended it, a note saying so, rather than the
#' cancel button silently doing nothing were an assessor to click
#' it on an already-finalised schedule.
#' @keywords internal
#' @noRd
episodic_ui_report_schedule_section <- function(con,
                                                cluster_id,
                                                lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  config <- episodic_config_resolve()
  available_channels <- episodic_report_subscription_available_channels(config)
  subscription <- episodic_report_subscription_current(con, cluster_id)
  sends <- episodic_db_report_subscription_sends(con, cluster_id)

  shiny::tags$div(
    class = "episodic-report-schedule",
    style = "margin-top:16px;padding-top:12px;border-top:1px solid var(--episodic-border);",
    shiny::tags$strong(episodic_tr("panel.report.schedule_title", lang = lang)),
    shiny::tags$p(
      class = "episodic-panel-empty",
      style = "margin:4px 0 10px;",
      episodic_tr("panel.report.schedule_intro", lang = lang)
    ),
    shiny::uiOutput("report_schedule_error"),
    if (!is.null(subscription)) {
      # Shown regardless of available_channels: a schedule already set
      # up (and, until now, actually sending) must stay visible and
      # cancellable even if its channel was disabled afterwards - not
      # disappear behind the "no channel configured" message below,
      # which only concerns setting up a *new* schedule.
      episodic_ui_report_schedule_current(con, cluster_id, subscription, sends, lang = lang)
    } else if (length(available_channels) == 0) {
      # Not an error: most instances send no email, and a report can
      # still be shared by hand with the share button above.
      shiny::tags$p(
        class = "episodic-panel-note",
        style = "margin-top:4px;",
        episodic_tr("panel.report.schedule_no_channel", lang = lang),
        " ",
        shiny::tags$a(
          href = "https://msberends.github.io/EpiSODIC/articles/notifications.html",
          target = "_blank",
          rel = "noopener noreferrer",
          episodic_tr("panel.report.schedule_no_channel_link", lang = lang)
        )
      )
    } else {
      episodic_ui_report_schedule_form(cluster_id, available_channels, lang = lang)
    }
  )
}

#' @keywords internal
#' @noRd
episodic_ui_report_schedule_current <- function(con, cluster_id, subscription, sends, lang) {
  set_by <- episodic_db_user_by_id(con, subscription$user_id)
  last_send <- sends[sends$subscription_event_id == subscription$event_id, , drop = FALSE]
  last_send <- if (nrow(last_send) > 0) last_send[1, ] else NULL
  finalised <- !is.null(last_send) && isTRUE(as.logical(last_send$final))

  shiny::tagList(
    shiny::tags$p(
      episodic_tr(
        "panel.report.schedule_current",
        interval = episodic_count_phrase(
          subscription$interval_days,
          episodic_tr("unit.day", lang = lang),
          episodic_tr("unit.days", lang = lang),
          lang = lang
        ),
        recipients = paste(subscription$recipients, collapse = ", "),
        channel = episodic_tr(paste0("channel.", subscription$channel), lang = lang),
        lang = lang
      )
    ),
    if (isTRUE(subscription$include_linelist)) {
      shiny::tags$p(episodic_tr("panel.report.schedule_current_linelist", lang = lang))
    },
    shiny::tags$p(
      style = "font-size:12.5px;color:var(--episodic-muted);",
      episodic_tr(
        "panel.report.schedule_set_by",
        user = if (!is.null(set_by)) set_by$full_name else episodic_tr("misc.unknown", lang = lang),
        when = episodic_ui_format_stamp(subscription$set_at, lang = lang),
        lang = lang
      )
    ),
    if (!is.null(last_send)) {
      shiny::tags$p(
        style = "font-size:12.5px;color:var(--episodic-muted);",
        episodic_tr(
          "panel.report.schedule_last_attempt",
          when = episodic_ui_format_stamp(last_send$sent_at, lang = lang),
          status = episodic_tr(
            paste0("panel.report.schedule_status_", last_send$status),
            lang = lang
          ),
          lang = lang
        )
      )
    },
    if (finalised) {
      shiny::tags$p(
        class = "episodic-panel-empty",
        episodic_tr("panel.report.schedule_finalised", lang = lang)
      )
    } else {
      shiny::tags$button(
        class = "episodic-btn",
        onclick = sprintf(
          "Shiny.setInputValue('report_schedule_cancel', %d, {priority: 'event'})",
          cluster_id
        ),
        episodic_tr("panel.report.schedule_cancel_button", lang = lang)
      )
    }
  )
}

#' @keywords internal
#' @noRd
episodic_ui_report_schedule_form <- function(cluster_id, available_channels, lang) {
  shiny::tagList(
    shiny::tags$div(
      class = "episodic-form-group",
      shiny::tags$label(episodic_tr("panel.report.schedule_interval_label", lang = lang)),
      shiny::tags$input(
        id = "report-schedule-interval",
        type = "number",
        min = 1,
        step = 1,
        value = 7,
        style = "width:70px;margin-inline-start:8px;margin-inline-end:6px;"
      ),
      episodic_tr("panel.report.schedule_interval_unit", lang = lang)
    ),
    shiny::tags$div(
      class = "episodic-form-group",
      shiny::tags$label(episodic_tr("panel.report.schedule_recipients_label", lang = lang)),
      shiny::tags$textarea(
        id = "report-schedule-recipients",
        rows = 3,
        style = "width:100%;",
        placeholder = episodic_tr("panel.report.schedule_recipients_hint", lang = lang)
      )
    ),
    shiny::tags$div(
      class = "episodic-form-group",
      shiny::tags$label(episodic_tr("panel.report.schedule_channel_label", lang = lang)),
      shiny::tags$select(
        id = "report-schedule-channel",
        lapply(available_channels, function(ch) {
          shiny::tags$option(value = ch, episodic_tr(paste0("channel.", ch), lang = lang))
        })
      )
    ),
    shiny::tags$div(
      class = "episodic-form-group",
      shiny::tags$label(
        shiny::tags$input(id = "report-schedule-linelist", type = "checkbox"),
        episodic_tr("panel.report.schedule_linelist_label", lang = lang)
      )
    ),
    shiny::tags$button(
      class = "episodic-btn episodic-btn-primary",
      onclick = sprintf(
        paste0(
          "Shiny.setInputValue('report_schedule_save', {cluster_id: %d, ",
          "interval_days: document.getElementById('report-schedule-interval').value, ",
          "recipients: document.getElementById('report-schedule-recipients').value, ",
          "channel: document.getElementById('report-schedule-channel').value, ",
          "include_linelist: document.getElementById('report-schedule-linelist').checked}, ",
          "{priority: 'event'});"
        ),
        cluster_id
      ),
      episodic_tr("panel.report.schedule_save_button", lang = lang)
    )
  )
}

#' The dossier's detection-settings panel
#'
#' @param con A [DBI::DBIConnection-class].
#' @param cluster_id A cluster id.
#' @param lang Session language.
#' @param obj The cluster object from `episodic_cluster_object()`, or
#'   `NULL` to build one.
#' @param scale `"outbreak"` or `"epidemic"`, for the panel's title.
#' @keywords internal
#' @noRd
episodic_ui_settings_panel <- function(con,
                                       cluster_id,
                                       lang = Sys.getenv("EPISODIC_LANGUAGE"),
                                       obj = NULL,
                                       scale = "outbreak") {
  settings <- episodic_app_detection_settings(con, cluster_id, obj = obj)
  settings$pkg_versions <- episodic_ui_pkg_versions_html(settings$pkg_versions)
  # list(), not c(): a shiny::HTML() value (the detectors row) loses its
  # "html" class and gets escaped as literal text if combined with a
  # plain string via c() - list() keeps each element intact.
  rows <- list(
    list(
      episodic_tr("panel.settings.detectors", lang = lang),
      shiny::HTML(episodic_ui_detector_links(settings$detectors, lang = lang))
    ),
    list(
      episodic_tr("panel.settings.aggregation", lang = lang),
      episodic_tr("panel.settings.aggregation_value", lang = lang)
    ),
    list(
      episodic_tr("panel.settings.population_offset", lang = lang),
      episodic_tr(
        if (!is.null(settings$population_offset)) {
          "panel.settings.population_offset_patient_days"
        } else {
          "panel.settings.population_offset_none"
        },
        lang = lang
      )
    ),
    list(
      episodic_tr("panel.settings.case_free_days", lang = lang),
      as.character(settings$case_free_days)
    ),
    list(
      episodic_tr("panel.settings.last_run", lang = lang),
      episodic_tr(
        "panel.settings.last_run_value",
        when = if (
          is.null(settings$last_run_when) || is.na(settings$last_run_when)
        ) {
          episodic_tr("misc.unknown", lang = lang)
        } else {
          episodic_ui_format_stamp(settings$last_run_when, lang = lang)
        },
        host = settings$last_run_host %||%
          episodic_tr("misc.unknown", lang = lang),
        lang = lang
      )
    ),
    list(
      episodic_tr("panel.settings.pkg_versions", lang = lang),
      settings$pkg_versions %||% episodic_tr("misc.unknown", lang = lang)
    )
  )
  episodic_ui_panel(
    episodic_tr(
      if (identical(scale, "epidemic")) {
        "panel.settings.title_epidemic"
      } else {
        "panel.settings.title_outbreak"
      },
      lang = lang
    ),
    note = episodic_tr("panel.settings.note", lang = lang),
    shiny::tags$dl(
      class = "episodic-settings",
      lapply(rows, function(r) {
        shiny::tags$div(shiny::tags$dt(r[[1]]), shiny::tags$dd(r[[2]]))
      })
    )
  )
}

#' The read-only Streams screen
#' @keywords internal
#' @noRd
episodic_ui_streams_screen <- function(screen,
                                       lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  streams <- screen$streams
  pager <- episodic_ui_pager(
    "streams_page_select",
    page = screen$page,
    n_pages = screen$n_pages,
    lang = lang
  )
  shiny::tags$div(
    class = "episodic-streams-screen",
    shiny::tags$h1(
      class = "episodic-screen-title",
      episodic_tr("streams.title", lang = lang)
    ),
    shiny::tags$p(
      style = "font-size:12.5px;color:var(--episodic-muted);margin-bottom:16px;",
      episodic_tr("streams.note", lang = lang)
    ),
    pager,
    if (nrow(streams) == 0) {
      shiny::tags$p(
        class = "episodic-panel-empty",
        episodic_tr("rail.empty", lang = lang)
      )
    } else {
      shiny::tags$table(
        class = "episodic-table",
        shiny::tags$thead(shiny::tags$tr(
          shiny::tags$th(episodic_tr("streams.col.stream", lang = lang)),
          shiny::tags$th(episodic_tr("streams.col.level", lang = lang)),
          shiny::tags$th(episodic_tr("streams.col.place", lang = lang)),
          shiny::tags$th(episodic_tr("streams.col.denominator", lang = lang)),
          shiny::tags$th(episodic_tr("streams.col.first_seen", lang = lang)),
          shiny::tags$th(episodic_tr("streams.col.last_seen", lang = lang)),
          shiny::tags$th(episodic_tr(
            "streams.col.baseline_excluded",
            lang = lang
          )),
          shiny::tags$th(shiny::HTML(
            episodic_ui_detector_links("farrington", lang = lang)
          ))
        )),
        shiny::tags$tbody(
          lapply(seq_len(nrow(streams)), function(i) {
            row <- streams[i, ]
            excluded <- if (!is.null(streams$baseline_excluded)) {
              streams$baseline_excluded[[i]]
            } else {
              NULL
            }
            excluded_text <- if (is.null(excluded) || nrow(excluded) == 0) {
              episodic_tr("misc.dash", lang = lang)
            } else {
              paste(
                vapply(
                  seq_len(nrow(excluded)),
                  function(j) {
                    episodic_format_date_range(
                      excluded$first_day[j],
                      excluded$last_day[j],
                      lang = lang
                    )
                  },
                  character(1)
                ),
                collapse = "; "
              )
            }
            shiny::tags$tr(
              shiny::tags$td(shiny::HTML(episodic_ui_italicise_taxon(
                row$pathogen,
                lang = lang
              ))),
              shiny::tags$td(episodic_tr(
                paste0("level.", row$level),
                lang = lang
              )),
              shiny::tags$td(if (is.null(row$place)) "" else row$place),
              shiny::tags$td(row$denominator),
              shiny::tags$td(episodic_format_date(row$first_seen, lang = lang)),
              shiny::tags$td(episodic_format_date(row$last_seen, lang = lang)),
              shiny::tags$td(excluded_text),
              # The cell itself is numbers only, deliberately: "weeks of
              # history / weeks the configured b needs", with a dash when
              # Farrington is running on this stream. The tooltip that
              # says what those two numbers are is a sentence, though,
              # and a sentence on a screen shipped in eight languages is
              # a translation key: written in English here, it stays
              # English in all eight.
              shiny::tags$td(
                title = episodic_tr(
                  "streams.farrington_hint",
                  need = episodic_format_number(
                    row$farrington_weeks_need,
                    lang = lang
                  ),
                  have = episodic_format_number(
                    row$farrington_weeks_have,
                    lang = lang
                  ),
                  lang = lang
                ),
                if (isTRUE(row$farrington_ready)) {
                  episodic_tr("misc.dash", lang = lang)
                } else {
                  sprintf(
                    "%s / %s",
                    episodic_format_number(
                      row$farrington_weeks_have,
                      lang = lang
                    ),
                    episodic_format_number(
                      row$farrington_weeks_need,
                      lang = lang
                    )
                  )
                }
              )
            )
          })
        )
      )
    },
    if (!is.null(screen$config_snapshot)) {
      episodic_ui_panel(
        episodic_tr("streams.config.title", lang = lang),
        shiny::tags$pre(
          style = "font-size:11.5px;white-space:pre-wrap;",
          jsonlite::toJSON(
            screen$config_snapshot,
            auto_unbox = TRUE,
            pretty = TRUE
          )
        )
      )
    }
  )
}
