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

# The Outbreaks screen's assessment pane.
#
# What the outbreak's record holds (its detections, its assessments,
# its notes and its plugin runs) above the classification, and below it
# what recording it will do, so that the consequence of a classification
# is read before it is recorded. It sends exactly what the earlier form
# sent: `assess_submit`, `bulk_assess_submit`, `assess_mute_submit`,
# `note_save_submit` and `plugin_button`, so every write still goes
# through `episodic_app_server_assessment_actions()` and its siblings.

#' The verdicts an outbreak can be given, in the order of the keys 1 to 5
#' @keywords internal
#' @noRd
episodic_ov_verdicts <- c(
  "artefact",
  "expected_variation",
  "cluster_not_yet",
  "possible_epidemic",
  "confirmed_epidemic"
)

#' The verdicts that close an outbreak unless the reader unticks it
#' @keywords internal
#' @noRd
episodic_ov_closing <- c("artefact", "expected_variation")

#' The keys whose wording names the outbreak, with an epidemic's own
#' wording under `ev.as.*`
#' @keywords internal
#' @noRd
episodic_ev_own_keys <- c(
  "ov.as.close", "ov.as.close_auto", "ov.as.close_ticked", "ov.as.closes",
  "ov.as.mute_intro", "ov.as.plugins_note", "ov.as.rat_optional",
  "ov.as.sends_cases", "ov.as.sends_summary", "ov.as.then_close",
  "ov.as.then_none"
)

#' The key for an outbreak's wording, or for an epidemic's
#' @keywords internal
#' @noRd
episodic_ov_akey <- function(key, m) {
  if (identical(m$kind, "epidemic") && key %in% episodic_ev_own_keys) {
    sub("^ov\\.", "ev.", key)
  } else {
    key
  }
}

#' The record the assessment pane shows
#' @param m From `episodic_ov_model()`.
#' @param plugins The plugins runnable from an outbreak's dossier.
#' @keywords internal
#' @noRd
episodic_ov_record <- function(con, m, plugins = list(), lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  events <- episodic_db_assessment_events(con, m$id)
  states <- episodic_db_cluster_states(con, m$id)
  closures <- states[states$trigger == "closure", , drop = FALSE]
  notes <- episodic_db_cluster_note_history(con, m$id)
  runs <- episodic_db_get_query(
    con,
    "SELECT plugin_id, user_id, status, message, link, started_at
       FROM episodic_plugin_run_event
      WHERE cluster_id = ?
      ORDER BY started_at DESC, event_id DESC",
    params = list(m$id)
  )
  user_ids <- unique(stats::na.omit(c(events$user_id, closures$user_id, runs$user_id)))
  users <- if (length(user_ids) > 0) {
    episodic_db_get_query_in(
      con,
      "SELECT user_id, full_name FROM episodic_app_user WHERE user_id IN (%s)",
      as.integer(user_ids)
    )
  } else {
    data.frame(user_id = integer(0), full_name = character(0))
  }
  actor <- function(id) {
    if (is.na(id)) {
      return(episodic_tr("activity.actor_system", lang = lang))
    }
    name <- users$full_name[match(id, users$user_id)]
    if (is.na(name)) episodic_tr("misc.unknown", lang = lang) else name
  }
  close_after <- episodic_config_resolve()$reconciliation$close_after_runs
  list(
    events = events,
    closures = closures,
    notes = notes,
    runs = runs,
    actor = actor,
    plugins = plugins,
    # A cluster added by hand never closes by itself.
    close_after = if (is.null(close_after) || identical(m$origin, "manual")) NA_integer_ else as.integer(close_after),
    reopened = episodic_app_reopened_closure(con, m$id, lang = lang)
  )
}

#' The Outbreaks assessment pane
#' @param m From `episodic_ov_model()`.
#' @param rec From `episodic_ov_record()`.
#' @param can_assess Whether the reader may record an assessment.
#' @keywords internal
#' @noRd
episodic_ui_ov_assessment <- function(m, rec, can_assess, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  epidemic <- identical(m$kind, "epidemic")
  shiny::tags$div(
    class = "episodic-ov-assess",
    `data-ov-cluster` = m$id,
    if (can_assess && !epidemic) episodic_ui_ov_bulk(lang = lang),
    shiny::tags$div(
      class = "episodic-ov-assess-single",
      episodic_ui_ov_status(m, rec, lang = lang),
      if (!epidemic) episodic_ui_ov_detections(m, rec, lang = lang),
      shiny::tags$div(
        class = "episodic-ov-assess-body",
        if (can_assess) episodic_ui_ov_classify(m, lang = lang),
        if (can_assess && length(rec$plugins) > 0) episodic_ui_ov_actions(m, rec, lang = lang),
        episodic_ui_ov_history(m, rec, can_assess, lang = lang),
        if (can_assess) episodic_ui_ov_mute(m, lang = lang)
      ),
      if (can_assess) episodic_ui_ov_footer(m, rec, lang = lang)
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_status <- function(m, rec, lang) {
  ev <- rec$events[!(rec$events$verdict %in% episodic_ev_declarations), , drop = FALSE]
  last <- if (nrow(ev) > 0) ev[nrow(ev), ] else NULL
  chip <- if (is.null(last)) {
    list(key = "ov.as.unassessed", class = "episodic-ov-chip-grey")
  } else if (m$changed) {
    list(key = "ov.as.changed", class = "episodic-ov-chip-warning")
  } else {
    list(key = paste0("state.", m$state), class = "episodic-ov-chip-level")
  }
  body <- if (is.null(last)) {
    first_run <- if (nrow(m$detections) > 0) m$detections$run_date[1] else NA
    shiny::tags$div(
      class = "episodic-ov-detected",
      shiny::tags$span(class = "episodic-ov-dot episodic-ov-fill-detection"),
      shiny::tags$div(
        if (identical(m$origin, "manual")) {
          shiny::tagList(
            shiny::tags$strong(episodic_tr("dossier.manual_badge", lang = lang)),
            " ",
            episodic_format_date(as.Date(substr(m$opened_at, 1, 10)), lang = lang)
          )
        } else {
          shiny::tagList(
            shiny::tags$strong(episodic_tr("ov.as.detected", lang = lang)),
            " ",
            shiny::HTML(episodic_tr(
              "ov.as.detected_on",
              date = htmltools::htmlEscape(episodic_format_date(first_run, lang = lang)),
              detectors = episodic_ui_detector_links(m$detectors, lang = lang),
              lang = lang
            ))
          )
        },
        shiny::tags$br(),
        if (!is.na(rec$close_after)) {
          episodic_tr(
            "ov.as.autoclose",
            n = rec$close_after,
            part = m$runs_since_detected,
            lang = lang
          )
        }
      )
    )
  } else {
    when <- as.Date(substr(last$created_at, 1, 10))
    later <- m$detections[as.Date(m$detections$run_date) > when, , drop = FALSE]
    before <- m$detections[as.Date(m$detections$run_date) <= when, , drop = FALSE]
    added <- if (nrow(before) > 0) m$n_cases - max(before$n_cases) else 0L
    shiny::tagList(
      shiny::tags$div(
        class = "episodic-ov-prior",
        style = sprintf("border-inline-start-color:%s", episodic_ui_verdict_colour(last$verdict)),
        shiny::tags$div(
          shiny::tags$strong(episodic_verdict_label(last$verdict, level = m$level, lang = lang)),
          paste0(" \u00b7 ", rec$actor(last$user_id), ", ", episodic_ov_day(when, lang = lang))
        ),
        if (!is.na(last$rationale) && nzchar(last$rationale)) {
          shiny::tags$div(class = "episodic-ov-quote", paste0("\u201c", last$rationale, "\u201d"))
        }
      ),
      if (m$changed) {
        shiny::tags$div(
          class = "episodic-ov-changed",
          shiny::tags$strong(episodic_tr("ov.as.changed_since", date = episodic_ov_day(when, lang = lang), lang = lang)),
          if (!is.null(rec$reopened)) {
            shiny::tags$div(episodic_tr(
              "assessment.reopened_banner",
              actor = rec$reopened$actor,
              date = episodic_format_date(as.Date(substr(rec$reopened$at, 1, 10)), lang = lang),
              lang = lang
            ))
          },
          shiny::tags$div(shiny::HTML(paste(c(
            if (added > 0) episodic_tr("ov.as.more_cases", n = added, lang = lang),
            if (nrow(later) > 0) {
              vapply(seq_len(nrow(later)), function(i) {
                episodic_tr(
                  "ov.as.new_detection",
                  detector = episodic_ui_detector_links(later$detector[i], lang = lang),
                  date = episodic_ov_day(later$run_date[i], lang = lang),
                  lang = lang
                )
              }, character(1))
            }
          ), collapse = " \u00b7 ")))
        )
      }
    )
  }
  shiny::tags$div(
    class = "episodic-ov-assess-section episodic-ov-assess-status",
    shiny::tags$div(
      class = "episodic-ov-assess-head",
      shiny::tags$span(class = "episodic-ov-cap", episodic_tr("ov.as.title", lang = lang)),
      shiny::tags$span(class = paste("episodic-ov-chip", chip$class), episodic_tr(chip$key, lang = lang))
    ),
    body
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_detections <- function(m, rec, lang) {
  # Added by hand: no detector found it.
  if (identical(m$origin, "manual") && nrow(m$detections) == 0) {
    return(NULL)
  }
  det <- m$detections
  n_det <- length(unique(det$detector))
  n_runs <- nrow(unique(det[, c("detector", "run_id"), drop = FALSE]))
  steps <- if (nrow(det) > 0) {
    first <- !duplicated(det[, c("run_id", "detector")])
    det <- det[first, , drop = FALSE]
    last_assessed <- if (nrow(rec$events) > 0) as.Date(substr(rec$events$created_at[nrow(rec$events)], 1, 10)) else NA
    # Runs in a row by the same detector with the same number of cases are
    # one line, from its first to its last date: a daily schedule detects
    # an unchanged outbreak again every day. Detections since the last
    # assessment stay apart from those before it.
    is_new <- !is.na(last_assessed) & as.Date(det$run_date) > last_assessed
    key <- paste(det$detector, det$n_cases, is_new)
    group <- cumsum(c(TRUE, key[-1] != key[-length(key)]))
    to <- tapply(as.character(det$run_date), group, function(x) x[length(x)])
    runs <- tabulate(group)
    det <- det[!duplicated(group), , drop = FALSE]
    det$to <- unname(to)
    det$runs <- runs
    previous <- c(NA, det$n_cases[-nrow(det)])
    lapply(seq_len(nrow(det)), function(i) {
      delta <- if (!is.na(previous[i]) && det$n_cases[i] > previous[i]) {
        paste0(", +", det$n_cases[i] - previous[i])
      } else {
        ""
      }
      shiny::tags$div(
        class = paste(
          "episodic-ov-step",
          if (!is.na(last_assessed) && as.Date(det$run_date[i]) > last_assessed) "episodic-ov-step-new"
        ),
        shiny::tags$span(
          class = "episodic-ov-step-date",
          if (det$runs[i] > 1) {
            episodic_tr(
              "ov.as.step_span",
              from = episodic_ov_day(det$run_date[i], lang = lang),
              to = episodic_ov_day(det$to[i], lang = lang),
              lang = lang
            )
          } else {
            episodic_ov_day(det$run_date[i], lang = lang)
          }
        ),
        shiny::tags$span(
          shiny::HTML(episodic_tr(
            "ov.as.by_detector",
            detector = episodic_ui_detector_links(det$detector[i], lang = lang),
            lang = lang
          )),
          " \u00b7 ",
          paste0(
            episodic_ov_count(det$n_cases[i], "case", lang = lang),
            delta,
            if (det$runs[i] > 1) paste0(" \u00b7 ", episodic_ov_count(det$runs[i], "run", lang = lang))
          )
        )
      )
    })
  }
  shiny::tags$div(
    class = "episodic-ov-assess-section",
    shiny::tags$div(
      class = "episodic-ov-assess-head",
      shiny::tags$span(class = "episodic-ov-cap", episodic_tr("ov.as.detections", lang = lang)),
      shiny::tags$span(
        class = "episodic-ov-assess-aside",
        episodic_tr(
          "ov.as.det_summary",
          part = n_det,
          n = length(episodic_detectors),
          detections = episodic_ov_count(n_runs, "detection", lang = lang),
          lang = lang
        )
      )
    ),
    shiny::tags$div(class = "episodic-ov-track", `data-ov-chart` = "track"),
    shiny::tags$div(class = "episodic-ov-steps", steps)
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_verdict_button <- function(verdict, key, m, lang) {
  shiny::tags$button(
    type = "button",
    class = "episodic-ov-verdict",
    `data-ov-verdict` = verdict,
    `data-ov-key` = key,
    `aria-pressed` = "false",
    style = sprintf("--ov-verdict:%s", episodic_ui_verdict_colour(verdict)),
    shiny::tags$span(class = "episodic-ov-dot"),
    shiny::tags$span(
      class = "episodic-ov-verdict-text",
      shiny::tags$span(
        class = "episodic-ov-verdict-label",
        shiny::tags$span(episodic_verdict_label(verdict, level = m$level, lang = lang)),
        shiny::tags$span(class = "episodic-ov-kbd", key)
      ),
      shiny::tags$span(
        class = "episodic-ov-verdict-hint",
        episodic_tr(paste0("verdict.", verdict, ".hint"), lang = lang)
      )
    )
  )
}

#' Phrases a rationale can be started from, taken from the outbreak
#'
#' What the dossier shows, in words that read on their own in a
#' rationale: where it is, how many patients, how far above expected, how
#' long without a new case, and what detected it.
#' @param m From `episodic_ov_model()`.
#' @param lang Language.
#' @return A character vector.
#' @keywords internal
#' @noRd
episodic_ov_suggestions <- function(m, lang) {
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  institutions <- length(unique(stats::na.omit(m$cases$institution_id)))
  since <- m$case_free$since
  need <- m$case_free$need
  c(
    if (identical(m$level, "pathogen_ward") && institutions == 1) {
      tr("ov.as.sug_one_ward")
    } else if (institutions == 1) {
      tr("ov.as.sug_one_place")
    } else if (institutions > 1) {
      tr("ov.as.sug_places", n = institutions)
    },
    if (isTRUE(m$n_patients > 0)) {
      tr(
        "ov.as.sug_patients",
        cases = episodic_ov_count(m$n_cases, "case", lang = lang),
        patients = episodic_ov_count(m$n_patients, "patient", lang = lang)
      )
    },
    if (!is.na(m$ratio) && is.finite(m$ratio)) {
      tr("ov.as.sug_ratio", x = episodic_ov_num(m$ratio, lang = lang))
    },
    if (!is.na(since) && !is.na(need) && since >= need) {
      tr("ov.as.sug_casefree_reached", n = since, need = need)
    } else if (!is.na(since) && since > 0) {
      tr("ov.as.sug_casefree", n = since)
    },
    if (length(m$detectors) > 0) {
      tr("ov.as.sug_detected", detectors = episodic_list_phrase(episodic_detector_label(m$detectors, lang = lang), lang = lang))
    }
  )
}

#' The usual reasons for a classification, to start a rationale from
#'
#' Each with the verdicts it supports, so the pane offers a reason only
#' once a verdict it fits is chosen: that the patients have no
#' epidemiological link, say, fits a verdict that closes the outbreak or
#' keeps watching it, not one that confirms spread.
#' @param kind `"outbreak"` or `"epidemic"`.
#' @param lang Language.
#' @return A list of `text` and `verdicts`.
#' @keywords internal
#' @noRd
episodic_ov_reasons <- function(kind = "outbreak", lang = episodic_lang()) {
  closing <- c("artefact", "expected_variation")
  no_spread <- c("expected_variation", "cluster_not_yet")
  spread <- c("possible_epidemic", "confirmed_epidemic")
  reasons <- if (identical(kind, "epidemic")) {
    list(
      seasonal = "expected_variation",
      more_testing = closing,
      reporting_delay = c("artefact", "cluster_not_yet"),
      watch = c("cluster_not_yet", "possible_epidemic")
    )
  } else {
    list(
      no_link = no_spread,
      sporadic = no_spread,
      seasonal = "expected_variation",
      more_testing = closing,
      repeat_samples = "artefact",
      registration = "artefact",
      typing_unrelated = c(closing, "cluster_not_yet"),
      typing_pending = c("cluster_not_yet", "possible_epidemic"),
      watch = c("cluster_not_yet", "possible_epidemic"),
      link_found = spread,
      typing_related = spread,
      common_source = spread,
      measures = spread,
      discussed = NULL
    )
  }
  # A reason without classifications suits every one and is always offered.
  lapply(names(reasons), function(id) {
    list(text = episodic_tr(paste0("ov.as.reason.", id), lang = lang), verdicts = reasons[[id]])
  })
}

#' @keywords internal
#' @noRd
episodic_ui_ov_classify <- function(m, lang) {
  keys <- as.character(seq_along(episodic_ov_verdicts))
  names(keys) <- episodic_ov_verdicts
  epidemic <- identical(m$kind, "epidemic")
  suggestions <- c(
    lapply(if (epidemic) m$suggestions else episodic_ov_suggestions(m, lang = lang), function(text) list(text = text)),
    episodic_ov_reasons(if (epidemic) "epidemic" else "outbreak", lang = lang)
  )
  shiny::tagList(
    shiny::tags$div(
      class = "episodic-ov-classify",
      shiny::tags$div(class = "episodic-ov-cap", episodic_tr("ov.as.classification", lang = lang)),
      shiny::tags$div(class = "episodic-ov-group-label", episodic_tr(episodic_ov_akey("ov.as.closes", m), lang = lang)),
      lapply(episodic_ov_closing, function(v) episodic_ui_ov_verdict_button(v, keys[[v]], m, lang)),
      shiny::tags$div(class = "episodic-ov-group-label", episodic_tr("ov.as.keeps", lang = lang)),
      lapply(setdiff(episodic_ov_verdicts, episodic_ov_closing), function(v) {
        episodic_ui_ov_verdict_button(v, keys[[v]], m, lang)
      })
    ),
    if (epidemic) episodic_ui_ev_declaration(m, lang = lang),
    shiny::tags$div(
      shiny::tags$label(
        class = "episodic-ov-cap",
        `for` = if (epidemic) "episodic-ev-rationale" else "episodic-ov-rationale",
        episodic_tr("ov.as.rationale", lang = lang)
      ),
      shiny::tags$textarea(
        id = if (epidemic) "episodic-ev-rationale" else "episodic-ov-rationale",
        class = "episodic-ov-rationale",
        `data-ov-rationale` = "",
        rows = 3,
        placeholder = episodic_tr("ov.as.rat_why", lang = lang),
        # Both spellings of the shortcut: the page shows the Mac one on a
        # Mac (episodic-outbreak.js), as the footer's key hint does.
        `data-ov-placeholder-chosen` = episodic_tr(episodic_ov_akey("ov.as.rat_optional", m), keys = episodic_ov_keys_record, lang = lang),
        `data-ov-placeholder-chosen-mac` = episodic_tr(episodic_ov_akey("ov.as.rat_optional", m), keys = episodic_ov_keys_record_mac, lang = lang)
      ),
      shiny::tags$div(
        class = "episodic-ov-suggestions",
        hidden = NA,
        lapply(suggestions, function(s) {
          shiny::tags$button(
            type = "button",
            class = "episodic-ov-chip episodic-ov-suggestion",
            `data-ov-suggest` = s$text,
            # A reason that fits some verdicts only is shown once one of
            # them is chosen (episodic-outbreak.js).
            `data-ov-suggest-for` = if (!is.null(s$verdicts)) paste(s$verdicts, collapse = " "),
            paste("+", s$text)
          )
        })
      )
    ),
    shiny::tags$div(
      shiny::tags$div(class = "episodic-ov-cap", episodic_tr("ov.as.followup", lang = lang)),
      shiny::tags$div(
        class = "episodic-ov-snoozes",
        shiny::tags$button(
          type = "button",
          class = "episodic-ov-btn episodic-ov-btn-small",
          `data-ov-snooze` = format(m$asof + 7L),
          `aria-pressed` = "false",
          episodic_tr("ov.as.snooze_1w", lang = lang)
        ),
        shiny::tags$button(
          type = "button",
          class = "episodic-ov-btn episodic-ov-btn-small",
          `data-ov-snooze` = format(m$asof + 14L),
          `aria-pressed` = "false",
          episodic_tr("ov.as.snooze_2w", lang = lang)
        ),
        shiny::tags$label(
          class = "episodic-ov-btn episodic-ov-btn-small episodic-ov-snooze-date",
          shiny::tags$span(episodic_tr("ov.as.snooze_date", lang = lang)),
          shiny::tags$input(
            type = "date",
            class = "episodic-ov-snooze-input",
            min = format(m$asof + 1L),
            `aria-label` = episodic_tr("ov.as.snooze_date_label", lang = lang)
          )
        )
      ),
      shiny::tags$label(
        class = "episodic-ov-close",
        shiny::tags$input(type = "checkbox", class = "episodic-ov-close-box"),
        episodic_tr(episodic_ov_akey("ov.as.close", m), lang = lang)
      ),
      # For an epidemic the note appears only when a choice ticks the box:
      # its standing text would explain a box nobody has touched.
      if (identical(m$kind, "epidemic")) {
        shiny::tags$div(
          class = "episodic-ov-hint episodic-ov-close-hint",
          `data-ov-ticked` = episodic_tr(episodic_ov_akey("ov.as.close_ticked", m), lang = lang),
          `data-ov-auto` = ""
        )
      } else {
        shiny::tags$div(
          class = "episodic-ov-hint episodic-ov-close-hint",
          `data-ov-ticked` = episodic_tr(episodic_ov_akey("ov.as.close_ticked", m), lang = lang),
          episodic_tr(episodic_ov_akey("ov.as.close_auto", m), lang = lang)
        )
      }
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_actions <- function(m, rec, lang) {
  shiny::tags$div(
    class = "episodic-ov-actions",
    shiny::tags$div(
      class = "episodic-ov-assess-head",
      shiny::tags$span(class = "episodic-ov-cap", episodic_tr("ov.as.actions", lang = lang)),
      shiny::tags$span(class = "episodic-ov-assess-aside", episodic_tr("ov.as.plugins_here", lang = lang))
    ),
    shiny::tags$div(
      class = "episodic-ov-plugins",
      lapply(rec$plugins, function(plugin) {
        label <- episodic_plugin_label(plugin, lang = lang)
        last <- rec$runs[rec$runs$plugin_id == plugin$id, , drop = FALSE]
        sends <- episodic_ov_akey(if ("cluster_cases" %in% plugin$permissions) "ov.as.sends_cases" else "ov.as.sends_summary", m)
        shiny::tags$div(
          class = "episodic-ov-plugin",
          shiny::tags$div(
            class = "episodic-ov-plugin-row",
            shiny::tags$span(class = "episodic-ov-plugin-mono", toupper(substr(label, 1, 1))),
            shiny::tags$div(
              class = "episodic-ov-plugin-text",
              shiny::tags$div(class = "episodic-ov-plugin-label", label),
              shiny::tags$div(class = "episodic-ov-hint", episodic_tr(sends, lang = lang))
            ),
            shiny::tags$button(
              type = "button",
              class = "episodic-ov-btn episodic-ov-btn-small episodic-plugin-button",
              `data-plugin` = plugin$id,
              `data-cluster` = m$id,
              episodic_tr("ov.as.run", lang = lang)
            )
          ),
          if (nrow(last) > 0) {
            ok <- identical(last$status[1], "success")
            shiny::tags$div(
              class = "episodic-ov-plugin-last",
              shiny::tags$span(class = paste("episodic-ov-dot-small", if (ok) "episodic-ov-fill-success" else "episodic-ov-fill-danger")),
              shiny::tags$span(
                episodic_tr(
                  if (ok) "ov.as.last_run_ok" else "ov.as.last_run_failed",
                  user = rec$actor(last$user_id[1]),
                  date = episodic_ui_format_stamp(last$started_at[1], lang = lang),
                  lang = lang
                ),
                if (!is.na(last$link[1]) && nzchar(last$link[1])) {
                  shiny::tagList(" ", shiny::tags$a(
                    href = last$link[1],
                    target = "_blank",
                    rel = "noopener",
                    episodic_tr("ov.as.open_link", lang = lang)
                  ))
                }
              )
            )
          }
        )
      })
    ),
    shiny::tags$div(class = "episodic-ov-hint", episodic_tr(episodic_ov_akey("ov.as.plugins_note", m), lang = lang))
  )
}

#' The record-and-next shortcut as the key hints spell it
#'
#' Ctrl and Cmd both work; the page shows the Mac spelling on a Mac.
#' @keywords internal
#' @noRd
episodic_ov_keys_record <- "Ctrl Enter"

#' @rdname episodic_ov_keys_record
#' @keywords internal
#' @noRd
episodic_ov_keys_record_mac <- "\u2318 Enter"

#' Everything that happened to the outbreak, newest first
#' @keywords internal
#' @noRd
episodic_ov_history_rows <- function(m, rec, lang) {
  rows <- list()
  add <- function(at, kind, what, when, text = NA_character_) {
    rows[[length(rows) + 1]] <<- data.frame(at = at, kind = kind, what = what, when = when, text = text, stringsAsFactors = FALSE)
  }
  det <- m$detections
  if (nrow(det) > 0) {
    runs <- unique(det$run_date)
    # An epidemic is detected again by MEM in every weekly run it lasts:
    # its history names the first detection and a detector that joins
    # later, not each week of the same signal.
    if (identical(m$kind, "epidemic")) {
      seen <- character(0)
      keep <- vapply(runs, function(r) {
        fired <- unique(det$detector[det$run_date == r])
        new <- setdiff(fired, seen)
        seen <<- union(seen, fired)
        length(new) > 0
      }, logical(1))
      runs <- runs[keep]
    }
    for (i in seq_along(runs)) {
      fired <- unique(det$detector[det$run_date == runs[i]])
      add(
        paste0(runs[i], "T00:00:00Z"),
        "detection",
        episodic_tr(
          if (i == 1) "ov.as.h_detected" else "ov.as.h_detection",
          detectors = episodic_ui_detector_links(fired, lang = lang),
          lang = lang
        ),
        episodic_ov_day(runs[i], lang = lang)
      )
    }
  }
  ev <- rec$events
  for (i in seq_len(nrow(ev))) {
    add(
      ev$created_at[i],
      paste0("verdict_", ev$verdict[i]),
      if (is.na(ev$verdict[i])) episodic_tr("ov.as.h_follow_up", lang = lang) else episodic_verdict_label(ev$verdict[i], level = m$level, lang = lang),
      paste0(rec$actor(ev$user_id[i]), ", ", episodic_ov_day(substr(ev$created_at[i], 1, 10), lang = lang)),
      ev$rationale[i]
    )
  }
  cl <- rec$closures
  for (i in seq_len(nrow(cl))) {
    add(
      cl$entered_at[i], "closure", episodic_tr("activity.action_closed", lang = lang),
      paste0(rec$actor(cl$user_id[i]), ", ", episodic_ov_day(substr(cl$entered_at[i], 1, 10), lang = lang))
    )
  }
  runs <- rec$runs
  for (i in seq_len(nrow(runs))) {
    plugin <- rec$plugins[[runs$plugin_id[i]]]
    add(
      runs$started_at[i],
      if (identical(runs$status[i], "success")) "plugin" else "plugin_failed",
      if (is.null(plugin)) runs$plugin_id[i] else episodic_plugin_label(plugin, lang = lang),
      episodic_tr("ov.as.h_plugin", user = rec$actor(runs$user_id[i]), date = episodic_ov_day(substr(runs$started_at[i], 1, 10), lang = lang), lang = lang),
      runs$message[i]
    )
  }
  notes <- rec$notes
  for (i in seq_len(nrow(notes))) {
    add(
      notes$created_at[i],
      "note",
      episodic_tr("ov.as.h_note", lang = lang),
      paste0(if (is.na(notes$full_name[i])) episodic_tr("misc.unknown", lang = lang) else notes$full_name[i], ", ", episodic_ov_day(substr(notes$created_at[i], 1, 10), lang = lang)),
      notes$note_text[i]
    )
  }
  if (length(rows) == 0) {
    return(data.frame(at = character(0), kind = character(0), what = character(0), when = character(0), text = character(0)))
  }
  out <- do.call(rbind, rows)
  out[order(out$at, decreasing = TRUE), , drop = FALSE]
}

#' @keywords internal
#' @noRd
episodic_ui_ov_history <- function(m, rec, can_assess, lang) {
  rows <- episodic_ov_history_rows(m, rec, lang)
  colour <- function(kind) {
    if (startsWith(kind, "verdict_")) {
      return(sprintf("background:%s", episodic_ui_verdict_colour(sub("^verdict_", "", kind))))
    }
    NULL
  }
  counts <- if (identical(m$kind, "epidemic")) {
    c(
      episodic_ov_count(sum(rows$kind == "detection"), "detection", lang = lang),
      if (nrow(rec$events) > 0) episodic_ov_count(nrow(rec$events), "assessment", lang = lang),
      if (nrow(rec$runs) > 0) episodic_ov_count(nrow(rec$runs), "plugin_run", lang = lang),
      episodic_ov_count(nrow(rec$notes), "note", lang = lang)
    )
  } else {
    c(
      episodic_ov_count(nrow(rec$events), "assessment", lang = lang),
      episodic_ov_count(nrow(rec$runs), "plugin_run", lang = lang),
      episodic_ov_count(nrow(rec$notes), "note", lang = lang)
    )
  }
  shiny::tags$div(
    class = "episodic-ov-history-block",
    shiny::tags$div(
      class = "episodic-ov-assess-head",
      shiny::tags$span(class = "episodic-ov-cap", episodic_tr("ov.as.history", lang = lang)),
      shiny::tags$span(class = "episodic-ov-assess-aside", paste(counts, collapse = " \u00b7 "))
    ),
    shiny::tags$div(
      class = "episodic-ov-timeline",
      lapply(seq_len(nrow(rows)), function(i) {
        shiny::tags$div(
          class = "episodic-ov-tl-entry",
          shiny::tags$div(
            class = "episodic-ov-tl-rail",
            shiny::tags$span(class = paste0("episodic-ov-tl-dot episodic-ov-tl-", sub("_.*$", "", rows$kind[i])), style = colour(rows$kind[i])),
            shiny::tags$span(class = "episodic-ov-tl-line")
          ),
          shiny::tags$div(
            class = "episodic-ov-tl-body",
            shiny::tags$div(shiny::tags$strong(
              # A detection names its detectors as links; the rest is text.
              if (rows$kind[i] == "detection") shiny::HTML(rows$what[i]) else rows$what[i]
            ), " ", shiny::tags$span(class = "episodic-ov-hint", rows$when[i])),
            if (!is.na(rows$text[i]) && nzchar(rows$text[i])) shiny::tags$div(class = "episodic-ov-muted", rows$text[i])
          )
        )
      })
    ),
    if (can_assess) {
      current <- if (nrow(rec$notes) > 0) rec$notes$note_text[nrow(rec$notes)] else ""
      shiny::tagList(
        shiny::tags$button(
          type = "button",
          class = "episodic-ov-add-note",
          `data-ov-note-open` = "",
          episodic_tr(if (nzchar(current)) "ov.as.edit_note" else "ov.as.add_note", lang = lang)
        ),
        shiny::tags$div(
          class = "episodic-ov-note-form",
          hidden = NA,
          shiny::tags$textarea(
            class = "episodic-ov-note-text",
            rows = 3,
            `aria-label` = episodic_tr("ov.as.note_label", lang = lang),
            current
          ),
          shiny::tags$div(
            class = "episodic-ov-note-actions",
            shiny::tags$button(type = "button", class = "episodic-ov-btn episodic-ov-btn-small", `data-ov-note-cancel` = "", episodic_tr("ov.as.cancel", lang = lang)),
            shiny::tags$button(type = "button", class = "episodic-ov-btn episodic-ov-btn-small episodic-ov-btn-primary", `data-ov-note-save` = m$id, episodic_tr("ov.as.save_note", lang = lang))
          )
        )
      )
    }
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_mute <- function(m, lang) {
  reasons <- c("seasonal", "screening_campaign", "method_change", "known_source", "other")
  shiny::tags$details(
    class = "episodic-ov-mute",
    shiny::tags$summary(episodic_tr_taxon("ov.as.mute", pathogen = m$pathogen, place = m$place, lang = lang)),
    shiny::tags$div(class = "episodic-ov-hint", episodic_tr(episodic_ov_akey("ov.as.mute_intro", m), lang = lang)),
    shiny::tags$div(
      class = "episodic-ov-mute-form",
      shiny::tags$label(
        episodic_tr("assessment.mute_reason_label", lang = lang),
        shiny::tags$select(
          class = "episodic-ov-mute-reason",
          shiny::tags$option(value = "", selected = NA, episodic_tr("ov.as.mute_choose", lang = lang)),
          lapply(reasons, function(r) {
            shiny::tags$option(value = r, episodic_tr(paste0("assessment.mute_reason.", r), lang = lang))
          })
        )
      ),
      shiny::tags$label(
        episodic_tr("assessment.mute_from_label", lang = lang),
        shiny::tags$input(type = "date", class = "episodic-ov-mute-from")
      ),
      shiny::tags$label(
        episodic_tr("assessment.mute_until_label", lang = lang),
        shiny::tags$input(type = "date", class = "episodic-ov-mute-until")
      ),
      shiny::tags$button(
        type = "button",
        class = "episodic-ov-btn episodic-ov-btn-small",
        `data-ov-mute` = m$stream_id,
        disabled = NA,
        episodic_tr("assessment.mute_submit", lang = lang)
      )
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_footer <- function(m, rec, lang) {
  epidemic <- identical(m$kind, "epidemic")
  verdicts <- c(episodic_ov_verdicts, if (epidemic) episodic_ev_declarations)
  labels <- vapply(verdicts, episodic_verdict_label, character(1), level = m$level, lang = lang)
  colours <- vapply(verdicts, episodic_ui_verdict_colour, character(1))
  shiny::tags$div(
    class = "episodic-ov-footer",
    `data-ov-input` = if (epidemic) "epidemic_assess_submit" else "assess_submit",
    `data-ov-verdict-labels` = jsonlite::toJSON(as.list(labels), auto_unbox = TRUE),
    `data-ov-verdict-colours` = jsonlite::toJSON(as.list(colours), auto_unbox = TRUE),
    `data-ov-closing` = paste(c(episodic_ov_closing, if (epidemic) "season_ended"), collapse = " "),
    `data-ov-declared-note` = if (epidemic) episodic_tr("ev.as.declared_note", lang = lang),
    `data-ov-declared-only` = if (epidemic) episodic_tr("ev.as.declared_only", lang = lang),
    `data-ov-then-close` = episodic_tr(episodic_ov_akey("ov.as.then_close", m), lang = lang),
    `data-ov-then-open` = episodic_tr("ov.as.then_open", lang = lang),
    `data-ov-then-snooze` = episodic_tr("ov.as.then_open_snooze", lang = lang),
    shiny::tags$div(
      class = "episodic-ov-summary",
      shiny::tags$span(class = "episodic-ov-dot episodic-ov-summary-dot"),
      shiny::tags$span(
        shiny::tags$strong(class = "episodic-ov-summary-what", episodic_tr("ov.as.nothing", lang = lang)),
        shiny::tags$br(),
        shiny::tags$span(
          class = "episodic-ov-summary-then",
          if (is.na(rec$close_after)) {
            episodic_tr("ov.as.then_none_plain", lang = lang)
          } else {
            episodic_tr(episodic_ov_akey("ov.as.then_none", m), n = rec$close_after, lang = lang)
          }
        )
      )
    ),
    shiny::tags$div(
      class = "episodic-ov-footer-buttons",
      shiny::tags$button(
        type = "button",
        class = "episodic-ov-btn episodic-ov-record",
        `data-ov-record` = "stay",
        disabled = NA,
        episodic_tr("ov.as.record", lang = lang)
      ),
      shiny::tags$button(
        type = "button",
        class = "episodic-ov-btn episodic-ov-btn-primary episodic-ov-record-next",
        `data-ov-record` = "next",
        disabled = NA,
        episodic_tr("ov.as.record_next", lang = lang),
        " \u203a"
      )
    ),
    shiny::tags$div(
      class = "episodic-ov-keys",
      shiny::tags$span(shiny::tags$span(class = "episodic-ov-kbd", "1"), "-", shiny::tags$span(class = "episodic-ov-kbd", "5"), " ", episodic_tr("ov.as.k_classify", lang = lang)),
      shiny::tags$span(shiny::tags$span(class = "episodic-ov-kbd episodic-ov-kbd-mod", `data-ov-mac` = episodic_ov_keys_record_mac, episodic_ov_keys_record), " ", episodic_tr("ov.as.k_next", lang = lang)),
      shiny::tags$span(shiny::tags$span(class = "episodic-ov-kbd", "J"), " ", shiny::tags$span(class = "episodic-ov-kbd", "K"), " ", episodic_tr("ov.as.k_move", lang = lang))
    )
  )
}

#' The bulk assessment, shown in place of the single one while rail rows are ticked
#' @keywords internal
#' @noRd
episodic_ui_ov_bulk <- function(lang) {
  shiny::tags$div(
    class = "episodic-ov-bulk",
    hidden = NA,
    `data-ov-selected` = episodic_tr("ov.bulk.selected", lang = lang),
    `data-ov-record-for` = episodic_tr("ov.bulk.record", lang = lang),
    `data-ov-close-all` = episodic_tr("ov.bulk.close_all", lang = lang),
    `data-ov-selected-one` = episodic_tr("ov.bulk.selected_one", lang = lang),
    `data-ov-record-for-one` = episodic_tr("ov.bulk.record_one", lang = lang),
    `data-ov-close-all-one` = episodic_tr("ov.as.close", lang = lang),
    shiny::tags$div(
      class = "episodic-ov-bulk-head",
      shiny::tags$div(
        class = "episodic-ov-assess-head",
        shiny::tags$span(class = "episodic-ov-cap episodic-ov-cap-brand", episodic_tr("ov.bulk.title", lang = lang)),
        shiny::tags$button(type = "button", class = "episodic-ov-linkbtn", `data-ov-bulk-clear` = "", episodic_tr("ov.bulk.clear", lang = lang))
      ),
      shiny::tags$div(class = "episodic-ov-bulk-count"),
      shiny::tags$div(class = "episodic-ov-bulk-list")
    ),
    shiny::tags$div(
      class = "episodic-ov-assess-body",
      shiny::tags$div(
        shiny::tags$div(
          class = "episodic-ov-assess-head",
          shiny::tags$span(class = "episodic-ov-cap", episodic_tr("ov.bulk.one_for_all", lang = lang)),
          shiny::tags$span(class = "episodic-ov-assess-aside", episodic_tr("ov.bulk.keys", lang = lang))
        ),
        shiny::tags$div(
          class = "episodic-ov-ladder",
          lapply(seq_along(episodic_ov_verdicts), function(i) {
            v <- episodic_ov_verdicts[i]
            shiny::tags$button(
              type = "button",
              class = "episodic-ov-rung",
              `data-ov-bulk-verdict` = v,
              `data-ov-hint` = paste0(
                episodic_verdict_label(v, level = "pathogen_institution", lang = lang),
                ": ",
                episodic_tr(paste0("verdict.", v, ".hint"), lang = lang)
              ),
              `aria-pressed` = "false",
              style = sprintf("--ov-verdict:%s", episodic_ui_verdict_colour(v)),
              shiny::tags$span(class = "episodic-ov-rung-bar"),
              shiny::tags$span(episodic_tr(paste0("ov.verdict_short.", v), lang = lang))
            )
          })
        ),
        shiny::tags$div(class = "episodic-ov-hint episodic-ov-bulk-hint", episodic_tr("ov.bulk.hint", lang = lang))
      ),
      shiny::tags$div(
        shiny::tags$label(class = "episodic-ov-cap", `for` = "episodic-ov-bulk-rationale", episodic_tr("ov.bulk.rationale", lang = lang)),
        shiny::tags$textarea(
          id = "episodic-ov-bulk-rationale",
          class = "episodic-ov-rationale",
          rows = 3,
          placeholder = episodic_tr("ov.bulk.rat_placeholder", lang = lang)
        ),
        shiny::tags$div(class = "episodic-ov-hint", episodic_tr("ov.bulk.audit", lang = lang))
      ),
      shiny::tags$label(
        class = "episodic-ov-close",
        shiny::tags$input(type = "checkbox", class = "episodic-ov-bulk-close"),
        shiny::tags$span(class = "episodic-ov-bulk-close-label")
      )
    ),
    shiny::tags$div(
      class = "episodic-ov-footer",
      shiny::tags$button(
        type = "button",
        class = "episodic-ov-btn episodic-ov-btn-primary episodic-ov-btn-wide",
        `data-ov-bulk-record` = "",
        disabled = NA
      ),
      shiny::tags$div(
        class = "episodic-ov-keys",
        shiny::tags$span(shiny::tags$span(class = "episodic-ov-kbd episodic-ov-kbd-mod", `data-ov-mac` = episodic_ov_keys_record_mac, episodic_ov_keys_record), " ", episodic_tr("ov.bulk.k_record", lang = lang))
      )
    )
  )
}
