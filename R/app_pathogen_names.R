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

#' What the dashboard says about pathogen names awaiting a decision
#'
#' A name is waiting when a run holds it and no decision on it has been
#' taken since; a name an admin has decided on is counted separately,
#' as a decision the next run applies.
#'
#' @param con A [DBI::DBIConnection-class].
#' @return A list with `n_names`, `n_cases`, `n_urgent` (names waiting)
#'   and `n_pending` (decisions the next run applies).
#' @keywords internal
#' @noRd
episodic_app_pathogen_pending <- function(con) {
  names <- episodic_pathogen_names_read(con)
  pending <- episodic_pathogen_decision_pending(names)
  waiting <- names$status == "held" & !pending
  list(
    n_names = sum(waiting),
    n_cases = sum(names$n_held[waiting]),
    n_urgent = sum(waiting & names$urgent),
    n_pending = sum(pending)
  )
}

#' Which names carry a decision no run has applied yet
#'
#' @param names From `episodic_pathogen_names_read()`.
#' @return A logical vector, one per row.
#' @keywords internal
#' @noRd
episodic_pathogen_decision_pending <- function(names) {
  decision <- names$decision
  counted_elsewhere <- is.na(names$pathogen_id) | names$pathogen_id != names$decided_id
  (decision %in% "pathogen" & (names$status != "resolved" | counted_elsewhere)) |
    (decision %in% "not_pathogen" & names$status != "excluded") |
    (decision %in% "review" & names$method %in% c("decision", "not_pathogen"))
}

#' The bar under the header while pathogen names await a decision
#'
#' Shown to everyone who can read the dashboard, because every count on it
#' is short of the held cases until the names are decided; only an admin
#' is pointed at the screen that decides them.
#'
#' @param pending From `episodic_app_pathogen_pending()`.
#' @param is_admin Whether the reader is an admin.
#' @param lang Session language.
#' @return A `shiny::tags$div`, or `NULL` when nothing waits.
#' @keywords internal
#' @noRd
episodic_ui_pathogen_banner <- function(pending,
                                        is_admin = FALSE,
                                        lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (pending$n_names == 0 && !(is_admin && pending$n_pending > 0)) {
    return(NULL)
  }
  urgent <- pending$n_urgent > 0
  text <- if (pending$n_names > 0) {
    episodic_tr(
      if (urgent) "pathogen_names.banner.urgent" else "pathogen_names.banner.waiting",
      names = episodic_count_phrase(
        pending$n_names,
        episodic_tr("unit.pathogen_name", lang = lang),
        episodic_tr("unit.pathogen_names", lang = lang),
        lang = lang
      ),
      cases = episodic_count_phrase(
        pending$n_cases,
        episodic_tr("unit.case", lang = lang),
        episodic_tr("unit.cases", lang = lang),
        lang = lang
      ),
      lang = lang
    )
  } else {
    episodic_tr(
      "pathogen_names.banner.pending",
      decisions = episodic_count_phrase(
        pending$n_pending,
        episodic_tr("unit.decision", lang = lang),
        episodic_tr("unit.decisions", lang = lang),
        lang = lang
      ),
      lang = lang
    )
  }
  shiny::tags$div(
    class = paste(
      "episodic-action-banner",
      if (urgent) "episodic-action-banner-urgent" else NULL
    ),
    role = if (urgent) "alert" else "status",
    shiny::tags$span(text),
    # Deciding is asked for only while names wait; a decision already
    # taken waits for a run, which the screen's own Run panel starts.
    if (is_admin && pending$n_names > 0) {
      shiny::tags$a(
        href = "#",
        class = "episodic-action-banner-link",
        `data-episodic-nav` = "pathogen_names",
        `data-nav` = episodic_app_nav_group("pathogen_names"),
        episodic_tr("pathogen_names.banner.open", lang = lang)
      )
    } else if (!is_admin) {
      shiny::tags$span(
        class = "episodic-action-banner-hint",
        episodic_tr("pathogen_names.banner.ask_admin", lang = lang)
      )
    }
  )
}

#' Everything the Pathogen names screen shows
#'
#' @param con A [DBI::DBIConnection-class].
#' @return A list with `names` (`episodic_pathogen_names_read()`, with
#'   `pending` and, for a combined pathogen, `counted_as`), `choices` (the names offered while typing: the catalogue,
#'   this instance's own pathogens and every suggestion), `custom`,
#'   `markers` (`episodic_app_pathogen_markers()`) and `run` (the latest
#'   run row, or `NULL`).
#' @keywords internal
#' @noRd
episodic_app_pathogen_names <- function(con) {
  names <- episodic_pathogen_names_read(con)
  names$pending <- episodic_pathogen_decision_pending(names)
  # A marker in front of a species is counted as more than its own name.
  names$counted_as <- rep(list(character(0)), nrow(names))
  combined <- episodic_is_combined(names$pathogen_id)
  names$counted_as[combined] <- episodic_pathogen_counted_as(con, names$pathogen_id[combined])
  catalogue <- episodic_pathogen_catalogue()$pathogens
  custom <- episodic_pathogen_custom(con)
  list(
    names = names,
    choices = sort(unique(c(
      catalogue$name,
      custom$name,
      stats::na.omit(names$suggestion),
      stats::na.omit(names$pathogen)
    ))),
    custom = custom,
    markers = episodic_app_pathogen_markers(con),
    run = episodic_db_latest_run(con)
  )
}

#' The markers delivered with the cases on file, and what they led to
#'
#' @param con A [DBI::DBIConnection-class].
#' @return A data frame, one row per value of the marker column and
#'   pathogen on file: `marker` as delivered, `pathogen`, `n_cases`,
#'   `counted_as` (a list, `episodic_pathogen_counted_as()`), and `unknown` and `no_meaning`, the parts of the value that
#'   could not be read (joined by `"; "`, `NA` for none). Values with such a
#'   part come first, then by number of cases.
#' @keywords internal
#' @noRd
episodic_app_pathogen_markers <- function(con) {
  rows <- episodic_db_get_query(
    con,
    "SELECT marker, pathogen_id, pathogen, COUNT(*) AS n_cases
       FROM episodic_case
      WHERE marker IS NOT NULL
      GROUP BY marker, pathogen_id, pathogen"
  )
  rows$counted_as <- episodic_pathogen_counted_as(con, rows$pathogen_id)
  rows$unknown <- rep(NA_character_, nrow(rows))
  rows$no_meaning <- rep(NA_character_, nrow(rows))
  for (i in seq_len(nrow(rows))) {
    unread <- episodic_marker_apply(
      rows$pathogen_id[i], rows$pathogen[i], rows$marker[i],
      con = con
    )$unread
    for (reason in intersect(c("unknown", "no_meaning"), unread$reason)) {
      rows[[reason]][i] <- paste(unread$marker[unread$reason == reason], collapse = "; ")
    }
  }
  read <- is.na(rows$unknown) & is.na(rows$no_meaning)
  rows <- rows[order(read, -rows$n_cases, tolower(rows$marker), rows$pathogen), , drop = FALSE]
  rownames(rows) <- NULL
  rows
}

#' The Pathogen names screen
#'
#' @param data From `episodic_app_pathogen_names()`.
#' @param run_command The configured `run.command`, or `NULL`.
#' @param run_active Whether a run this dashboard started is still going.
#' @param lang Session language.
#' @param message A list with `type` and `text`, or `NULL`.
#' @return A `shiny::tags$div`.
#' @keywords internal
#' @noRd
episodic_ui_pathogen_names_screen <- function(data,
                                              run_command = NULL,
                                              run_active = FALSE,
                                              lang = Sys.getenv("EPISODIC_LANGUAGE"),
                                              message = NULL,
                                              page = 1L) {
  names <- data$names
  waiting <- names[names$status == "held" & !names$pending, , drop = FALSE]
  shiny::tags$div(
    class = "episodic-streams-screen",
    shiny::tags$h1(class = "episodic-screen-title", episodic_tr("nav.pathogen_names", lang = lang)),
    shiny::tags$p(
      class = "episodic-screen-lead",
      episodic_tr_html(
        "pathogen_names.lead",
        html = list(amr = shiny::tags$a(
          href = "https://amr-for-r.org",
          target = "_blank",
          rel = "noopener noreferrer",
          "AMR"
        )),
        lang = lang
      )
    ),
    if (!is.null(message)) {
      shiny::tags$div(
        class = if (identical(message$type, "error")) "episodic-form-error" else "episodic-form-hint",
        role = if (identical(message$type, "error")) "alert" else "status",
        style = "margin-bottom:14px;font-size:12.5px;",
        message$text
      )
    },
    shiny::tags$datalist(
      id = "episodic-pathogen-choices",
      # The browser lists the value, so that is the name the reader knows;
      # the stored name, which a decision is matched on, goes along beside
      # it and is what the screen sends (pathogenOf() in the bind script).
      lapply(data$choices, function(choice) {
        shiny::tags$option(value = episodic_pathogen_display_name(choice, lang = lang), `data-pathogen` = choice)
      })
    ),
    episodic_ui_panel(
      episodic_tr("pathogen_names.waiting.title", lang = lang),
      note = episodic_tr("pathogen_names.waiting.note", lang = lang),
      if (nrow(waiting) == 0) {
        shiny::tags$p(class = "episodic-panel-empty", episodic_tr("pathogen_names.waiting.empty", lang = lang))
      } else {
        shiny::tagList(
          episodic_ui_pathogen_names_table(waiting, held = TRUE, lang = lang),
          # Beside the buttons on each row: every box at once, as it now
          # reads, so a long list can be checked, a few boxes changed, and
          # the rest taken as suggested.
          shiny::tags$div(
            class = "episodic-form-actions",
            shiny::tags$button(
              type = "button",
              class = "episodic-btn episodic-btn-primary episodic-pathogen-assign-all",
              episodic_tr("pathogen_names.action.assign_all", lang = lang)
            ),
            shiny::tags$span(class = "episodic-form-hint", episodic_tr("pathogen_names.assign_all_note", lang = lang))
          )
        )
      }
    ),
    episodic_ui_pathogen_names_run_panel(data, run_command, run_active, lang = lang),
    episodic_ui_pathogen_names_add_panel(data, lang = lang),
    episodic_ui_pathogen_markers_panel(data$markers, lang = lang),
    episodic_ui_panel(
      episodic_tr("pathogen_names.all.title", lang = lang),
      note = episodic_tr("pathogen_names.all.note", lang = lang),
      if (nrow(names) == 0) {
        shiny::tags$p(class = "episodic-panel-empty", episodic_tr("pathogen_names.all.empty", lang = lang))
      } else {
        episodic_ui_pathogen_names_all(names, page = page, lang = lang)
      }
    ),
    shiny::tags$script(shiny::HTML(episodic_ui_pathogen_names_bind_script()))
  )
}

#' The markers the data delivered, on the Pathogen names screen
#'
#' Where a marker that could not be read is seen after the run that said
#' so: its cases count towards their species alone.
#'
#' @param markers From `episodic_app_pathogen_markers()`.
#' @param lang Session language.
#' @return A panel.
#' @keywords internal
#' @noRd
episodic_ui_pathogen_markers_panel <- function(markers, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  unread <- function(key, parts) {
    if (is.na(parts)) {
      return(NULL)
    }
    shiny::tags$div(
      class = "episodic-form-error",
      episodic_tr(key, markers = parts, lang = lang)
    )
  }
  episodic_ui_panel(
    episodic_tr("pathogen_names.markers.title", lang = lang),
    note = episodic_tr("pathogen_names.markers.note", lang = lang),
    if (nrow(markers) == 0) {
      shiny::tags$p(
        class = "episodic-panel-empty",
        episodic_tr("pathogen_names.markers.empty", lang = lang)
      )
    } else {
      shiny::tags$table(
        class = "episodic-table",
        shiny::tags$thead(shiny::tags$tr(
          shiny::tags$th(episodic_tr("pathogen_names.markers.col.marker", lang = lang)),
          shiny::tags$th(episodic_tr("pathogen_names.col.counted_under", lang = lang)),
          shiny::tags$th(episodic_tr("pathogen_names.markers.col.cases", lang = lang))
        )),
        shiny::tags$tbody(lapply(seq_len(nrow(markers)), function(i) {
          row <- markers[i, , drop = FALSE]
          shiny::tags$tr(
            shiny::tags$td(
              shiny::tags$code(row$marker),
              unread("pathogen_names.markers.unknown", row$unknown),
              unread("pathogen_names.markers.no_meaning", row$no_meaning)
            ),
            shiny::tags$td(shiny::HTML(paste(
              episodic_ui_italicise_taxon(row$counted_as[[1]], lang = lang),
              collapse = ", "
            ))),
            shiny::tags$td(episodic_format_number(row$n_cases, lang = lang))
          )
        }))
      )
    }
  )
}

#' How many names one page of All names shows
#' @keywords internal
#' @noRd
episodic_pathogen_names_page_size <- 100L

#' Every name, alphabetically, one page at a time
#'
#' A laboratory delivers hundreds of names over the years; alphabetical
#' order is how an admin looks one up, and a page of them is what a
#' browser draws without stalling.
#'
#' @param names Rows of `episodic_app_pathogen_names()$names`.
#' @param page The page wanted, from 1; held to the pages there are.
#' @param lang Session language.
#' @return A `shiny::tagList` of the pager and the table.
#' @keywords internal
#' @noRd
episodic_ui_pathogen_names_all <- function(names, page = 1L, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  names <- names[order(tolower(names$reported), names$reported, method = "radix"), , drop = FALSE]
  n_pages <- as.integer(ceiling(nrow(names) / episodic_pathogen_names_page_size))
  page <- min(max(1L, as.integer(page)), n_pages)
  rows <- seq.int(
    (page - 1L) * episodic_pathogen_names_page_size + 1L,
    min(page * episodic_pathogen_names_page_size, nrow(names))
  )
  shiny::tagList(
    episodic_ui_pager("pathogen_names_page_select", page = page, n_pages = n_pages, lang = lang),
    episodic_ui_pathogen_names_table(names[rows, , drop = FALSE], held = FALSE, lang = lang)
  )
}

#' One table of pathogen names, with what an admin can do to each
#'
#' @param names Rows of `episodic_app_pathogen_names()$names`.
#' @param held Whether these are the names waiting for a decision: their
#'   box starts at the suggestion.
#' @param lang Session language.
#' @return A `shiny::tags$table`.
#' @keywords internal
#' @noRd
episodic_ui_pathogen_names_table <- function(names, held, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  num <- function(x) episodic_format_number(x, lang = lang)
  properties <- if (held) NULL else episodic_pathogen_properties(names$pathogen_id, lang = lang)
  shiny::tags$table(
    class = paste("episodic-table episodic-pathogen-names", if (held) "episodic-pathogen-held"),
    shiny::tags$thead(shiny::tags$tr(
      shiny::tags$th(episodic_tr("pathogen_names.col.reported", lang = lang)),
      if (held) {
        shiny::tags$th(episodic_tr("pathogen_names.col.held", lang = lang))
      } else {
        shiny::tags$th(episodic_tr("pathogen_names.col.counted_under", lang = lang))
      },
      if (!held) {
        shiny::tags$th(episodic_tr("pathogen_names.col.properties", lang = lang))
      },
      if (held) {
        shiny::tags$th(episodic_tr("pathogen_names.col.suggestion", lang = lang))
      } else {
        shiny::tags$th(episodic_tr("pathogen_names.col.how", lang = lang))
      },
      shiny::tags$th(episodic_tr("pathogen_names.col.decide", lang = lang))
    )),
    shiny::tags$tbody(lapply(seq_len(nrow(names)), function(i) {
      row <- names[i, , drop = FALSE]
      shiny::tags$tr(
        `data-name` = row$reported,
        shiny::tags$td(
          shiny::tags$div(shiny::tags$code(row$reported)),
          if (isTRUE(row$urgent) && row$status == "held") {
            shiny::tags$span(
              class = "episodic-pathogen-urgent",
              episodic_tr("pathogen_names.urgent", lang = lang)
            )
          },
          if (isTRUE(row$pending)) {
            shiny::tags$div(
              class = "episodic-form-hint",
              episodic_tr("pathogen_names.pending", lang = lang)
            )
          },
          if (identical(row$flag, "taxonomic_merge")) {
            shiny::tags$div(
              class = "episodic-form-error",
              episodic_tr("pathogen_names.flag.taxonomic_merge", lang = lang)
            )
          }
        ),
        if (held) {
          shiny::tags$td(num(row$n_held))
        } else {
          shiny::tags$td(
            if (is.na(row$pathogen)) {
              episodic_tr(paste0("pathogen_names.status.", row$status), lang = lang)
            } else {
              shiny::tagList(
                shiny::HTML(episodic_ui_italicise_taxon(row$pathogen, lang = lang)),
                episodic_ui_pathogen_formerly(row$pathogen, lang = lang, class = "episodic-form-hint"),
                episodic_ui_also_counted(
                  setdiff(row$counted_as[[1]], row$pathogen),
                  lang = lang, class = "episodic-form-hint"
                ),
                shiny::tags$div(class = "episodic-form-hint", shiny::tags$code(row$pathogen_id))
              )
            }
          )
        },
        if (!held) {
          shiny::tags$td(episodic_ui_pathogen_properties(properties[i, , drop = FALSE], lang = lang))
        },
        if (held) {
          shiny::tags$td(
            if (is.na(row$suggestion)) {
              shiny::tags$span(class = "episodic-panel-empty", episodic_tr("pathogen_names.no_suggestion", lang = lang))
            } else {
              shiny::tagList(
                shiny::HTML(episodic_ui_italicise_taxon(row$suggestion, lang = lang)),
                if (!is.na(row$suggestion_score)) {
                  # The score is the AMR package's, and "AMR" alone reads as
                  # antimicrobial resistance: the label names no package, and
                  # links to the function that computed it.
                  shiny::tags$div(
                    class = "episodic-form-hint",
                    shiny::tags$a(
                      class = "episodic-term-link",
                      href = "https://amr-for-r.org/reference/as.mo.html",
                      target = "_blank",
                      rel = "noopener noreferrer",
                      title = episodic_tr("pathogen_names.score_help", lang = lang),
                      episodic_tr("pathogen_names.score", lang = lang)
                    ),
                    " ",
                    episodic_format_number(row$suggestion_score, digits = 2, fixed = TRUE, lang = lang)
                  )
                }
              )
            }
          )
        } else {
          shiny::tags$td(
            episodic_tr(paste0("pathogen_names.method.", row$method), lang = lang),
            if (!is.na(row$decided_by)) {
              shiny::tags$div(
                class = "episodic-form-hint",
                episodic_tr(
                  "pathogen_names.decided_by",
                  user = row$decided_by,
                  time = episodic_ui_format_datetime(row$decided_at),
                  lang = lang
                )
              )
            }
          )
        },
        shiny::tags$td(
          class = "episodic-pathogen-decide",
          shiny::tags$input(
            type = "text",
            class = "episodic-input episodic-pathogen-choice",
            list = "episodic-pathogen-choices",
            `aria-label` = episodic_tr("pathogen_names.choice_label", name = row$reported, lang = lang),
            value = if (held && !is.na(row$suggestion)) episodic_pathogen_display_name(row$suggestion, lang = lang) else "",
            `data-pathogen` = if (held && !is.na(row$suggestion)) row$suggestion,
            `data-shown` = if (held && !is.na(row$suggestion)) episodic_pathogen_display_name(row$suggestion, lang = lang)
          ),
          episodic_ui_pathogen_names_action("assign", episodic_tr("pathogen_names.action.assign", lang = lang), primary = held),
          if (row$status == "held") {
            episodic_ui_pathogen_names_action("exclude", episodic_tr("pathogen_names.action.exclude", lang = lang))
          },
          if (!held && row$method %in% c("decision", "not_pathogen")) {
            episodic_ui_pathogen_names_action("review", episodic_tr("pathogen_names.action.review", lang = lang))
          }
        )
      )
    }))
  )
}

#' What the AMR package records about one pathogen, for its table row
#'
#' @param properties One row of `episodic_pathogen_properties()`.
#' @param lang Session language.
#' @return A `shiny::tagList`, or `NULL` when AMR records nothing (a
#'   pathogen from the catalogue or one an admin added, or a name counted
#'   under no pathogen).
#' @keywords internal
#' @noRd
episodic_ui_pathogen_properties <- function(properties, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  line <- function(label_key, value) {
    shiny::tags$div(
      class = "episodic-pathogen-property",
      shiny::tags$span(
        class = "episodic-pathogen-property-label",
        episodic_tr(label_key, lang = lang)
      ),
      " ",
      value
    )
  }
  taxon <- function(name) {
    if (is.na(name)) NULL else shiny::HTML(episodic_ui_italicise_taxon(name, lang = lang))
  }
  snomed <- properties$snomed[[1]]
  lines <- list(
    if (!is.na(properties$genus)) line("pathogen.property.genus", taxon(properties$genus)),
    if (!is.na(properties$family)) line("pathogen.property.family", taxon(properties$family)),
    if (!is.na(properties$gramstain)) {
      shiny::tags$div(class = "episodic-pathogen-property", properties$gramstain)
    },
    if (!is.na(properties$morphology)) line("pathogen.property.morphology", properties$morphology),
    if (length(snomed) == 1) {
      line("pathogen.property.snomed", shiny::tags$code(snomed))
    } else if (length(snomed) > 1) {
      # AMR lists every SNOMED CT concept for the organism, often more than
      # ten; folded, so that a row stays as tall as its other cells.
      shiny::tags$details(
        class = "episodic-pathogen-property",
        shiny::tags$summary(
          shiny::tags$span(
            class = "episodic-pathogen-property-label",
            episodic_tr("pathogen.property.snomed", lang = lang)
          ),
          " ",
          episodic_format_number(length(snomed), lang = lang)
        ),
        shiny::tags$div(
          class = "episodic-pathogen-snomed",
          lapply(snomed, shiny::tags$code)
        )
      )
    }
  )
  lines <- Filter(Negate(is.null), lines)
  if (length(lines) == 0) {
    return(NULL)
  }
  shiny::tagList(lines)
}

#' A row action on the Pathogen names screen
#' @keywords internal
#' @noRd
episodic_ui_pathogen_names_action <- function(action, label, primary = FALSE) {
  shiny::tags$button(
    type = "button",
    class = paste("episodic-btn", if (primary) "episodic-btn-primary" else NULL, "episodic-pathogen-action"),
    `data-action` = action,
    label
  )
}

#' The panel that starts a run once names are decided
#' @keywords internal
#' @noRd
episodic_ui_pathogen_names_run_panel <- function(data,
                                                 run_command,
                                                 run_active,
                                                 lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  run <- data$run
  episodic_ui_panel(
    episodic_tr("pathogen_names.run.title", lang = lang),
    note = episodic_tr("pathogen_names.run.note", lang = lang),
    if (!is.null(run)) {
      shiny::tags$div(
        class = "episodic-settings-kv",
        shiny::tags$span(class = "episodic-settings-kv-label", episodic_tr("pathogen_names.run.latest", lang = lang)),
        shiny::tags$span(
          episodic_tr(
            paste0("pathogen_names.run.status.", run$status),
            time = episodic_ui_format_datetime(if (is.na(run$finished_at)) run$started_at else run$finished_at),
            lang = lang
          )
        )
      )
    },
    if (is.null(run_command)) {
      shiny::tags$p(class = "episodic-panel-empty", episodic_tr("pathogen_names.run.no_command", lang = lang))
    } else {
      shiny::tags$div(
        shiny::tags$button(
          type = "button",
          class = "episodic-btn episodic-btn-primary episodic-pathogen-run",
          disabled = if (isTRUE(run_active)) NA else NULL,
          episodic_tr(if (isTRUE(run_active)) "pathogen_names.run.active" else "pathogen_names.run.button", lang = lang)
        ),
        shiny::tags$div(class = "episodic-form-hint", shiny::tags$code(run_command))
      )
    }
  )
}

#' The panel that adds a pathogen of this instance's own
#' @keywords internal
#' @noRd
episodic_ui_pathogen_names_add_panel <- function(data, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  field <- function(id, label, hint = NULL, list = NULL) {
    shiny::tags$div(
      class = "episodic-form-group",
      shiny::tags$label(`for` = id, label),
      shiny::tags$input(type = "text", id = id, class = "episodic-input episodic-pathogen-input", list = list),
      if (!is.null(hint)) shiny::tags$div(class = "episodic-form-hint", hint)
    )
  }
  custom <- data$custom
  episodic_ui_panel(
    episodic_tr("pathogen_names.add.title", lang = lang),
    note = episodic_tr("pathogen_names.add.note", lang = lang),
    field("pathogen_names_add_name", episodic_tr("pathogen_names.add.name", lang = lang)),
    field(
      "pathogen_names_add_parent",
      episodic_tr("pathogen_names.add.parent", lang = lang),
      hint = episodic_tr("pathogen_names.add.parent_hint", lang = lang),
      list = "episodic-pathogen-choices"
    ),
    field("pathogen_names_add_definition", episodic_tr("pathogen_names.add.definition", lang = lang)),
    shiny::tags$button(
      type = "button",
      class = "episodic-btn episodic-btn-primary episodic-pathogen-add",
      episodic_tr("pathogen_names.add.button", lang = lang)
    ),
    if (nrow(custom) > 0) {
      shiny::tags$table(
        class = "episodic-table",
        style = "margin-top:14px;",
        shiny::tags$thead(shiny::tags$tr(
          shiny::tags$th(episodic_tr("pathogen_names.add.col.id", lang = lang)),
          shiny::tags$th(episodic_tr("pathogen_names.add.col.name", lang = lang)),
          shiny::tags$th(episodic_tr("pathogen_names.add.col.added", lang = lang))
        )),
        shiny::tags$tbody(lapply(seq_len(nrow(custom)), function(i) {
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code(custom$pathogen_id[i])),
            shiny::tags$td(
              custom$name[i],
              if (!is.na(custom$definition[i])) shiny::tags$div(class = "episodic-form-hint", custom$definition[i])
            ),
            shiny::tags$td(episodic_tr(
              "pathogen_names.decided_by",
              user = custom$username[i],
              time = episodic_ui_format_datetime(custom$created_at[i]),
              lang = lang
            ))
          )
        }))
      )
    }
  )
}

#' The screen's click handling: one event per action, carrying its row
#' @keywords internal
#' @noRd
episodic_ui_pathogen_names_bind_script <- function() {
  "(function(){
    // A box shows a pathogen by the name the reader knows it by; what is
    // sent is its stored name: the one chosen from the list, or the one
    // whose shown or stored name was typed in full. Anything else goes as
    // typed, and the server resolves it literally or refuses it.
    var pathogenOf = function(box){
      var typed = box.value.trim();
      // The suggestion the box starts at, as long as it is not changed.
      if (box.dataset.pathogen && box.dataset.shown === box.value) return box.dataset.pathogen;
      var source = document.getElementById('episodic-pathogen-choices');
      var options = source ? source.options : [];
      for (var i = 0; i < options.length; i++) {
        var o = options[i];
        var stored = o.getAttribute('data-pathogen') || o.value;
        if (o.value.toLowerCase() === typed.toLowerCase() || stored.toLowerCase() === typed.toLowerCase()) return stored;
      }
      return typed;
    };
    document.querySelectorAll('.episodic-pathogen-action').forEach(function(el){
      el.addEventListener('click', function(){
        var row = el.closest('tr');
        var box = row.querySelector('.episodic-pathogen-choice');
        Shiny.setInputValue('pathogen_names_action', {
          action: el.dataset.action, name: row.dataset.name,
          pathogen: box ? pathogenOf(box) : '', nonce: Math.random()
        }, {priority: 'event'});
      });
    });
    document.querySelectorAll('.episodic-pathogen-assign-all').forEach(function(el){
      el.addEventListener('click', function(){
        var names = [], pathogens = [];
        document.querySelectorAll('.episodic-pathogen-held tbody tr').forEach(function(row){
          var box = row.querySelector('.episodic-pathogen-choice');
          var pathogen = box ? pathogenOf(box) : '';
          if (pathogen) { names.push(row.dataset.name); pathogens.push(pathogen); }
        });
        if (names.length === 0) return;
        el.disabled = true;
        Shiny.setInputValue('pathogen_names_action', {
          action: 'assign_all', names: names, pathogens: pathogens, nonce: Math.random()
        }, {priority: 'event'});
      });
    });
    document.querySelectorAll('.episodic-pathogen-add').forEach(function(el){
      el.addEventListener('click', function(){
        var get = function(id){ var f = document.getElementById(id); return f ? f.value : ''; };
        Shiny.setInputValue('pathogen_names_action', {
          action: 'add', name: get('pathogen_names_add_name'),
          parent: (function(){ var f = document.getElementById('pathogen_names_add_parent'); return f ? pathogenOf(f) : ''; })(),
          definition: get('pathogen_names_add_definition'), nonce: Math.random()
        }, {priority: 'event'});
      });
    });
    document.querySelectorAll('.episodic-pathogen-run').forEach(function(el){
      el.addEventListener('click', function(){
        el.disabled = true;
        Shiny.setInputValue('pathogen_names_action', {action: 'run', nonce: Math.random()}, {priority: 'event'});
      });
    });
  })();"
}

#' The configured command the dashboard starts a run with
#'
#' @param config The resolved configuration.
#' @return A single string, or `NULL` when none is configured.
#' @keywords internal
#' @noRd
episodic_app_run_command <- function(config) {
  command <- config$run$command
  if (is.null(command)) {
    return(NULL)
  }
  if (!is.character(command) || length(command) != 1 || is.na(command) || !nzchar(trimws(command))) {
    stop("run.command in the configuration must be a single command, or ~.", call. = FALSE)
  }
  command
}

#' Start the configured run command in the background
#'
#' A process of its own, not tied to the dashboard session: closing the
#' browser must not stop a run halfway. Its output goes to a log file.
#'
#' @param command From `episodic_app_run_command()`.
#' @param log The log file.
#' @return The `processx::process`.
#' @keywords internal
#' @noRd
episodic_app_run_start <- function(command, log) {
  args <- if (.Platform$OS.type == "windows") {
    list(command = "cmd", args = c("/c", command))
  } else {
    list(command = "sh", args = c("-c", command))
  }
  processx::process$new(
    args$command,
    args$args,
    stdout = log,
    stderr = "2>&1",
    cleanup = FALSE,
    supervise = FALSE
  )
}

#' Server logic for the Pathogen names screen
#'
#' Admin-only, checked on every render and every action against the
#' account as it stands now, not as it signed in.
#'
#' @param input,output,session Shiny's.
#' @param con A [DBI::DBIConnection-class].
#' @param lang Session language.
#' @param current_user A reactive returning the signed-in account, or `NULL`.
#' @param access_granted A reactive: whether this reader may see
#'   surveillance data at all.
#' @return Invisible `NULL`; called for its side effects.
#' @keywords internal
#' @noRd
episodic_app_server_pathogen_names <- function(input,
                                               output,
                                               session,
                                               con,
                                               lang = Sys.getenv("EPISODIC_LANGUAGE"),
                                               current_user,
                                               access_granted) {
  notice <- shiny::reactiveVal(NULL)
  version <- shiny::reactiveVal(0)
  page <- shiny::reactiveVal(1L)
  shiny::observeEvent(input$pathogen_names_page_select, {
    page(as.integer(input$pathogen_names_page_select))
  })
  run_process <- shiny::reactiveVal(NULL)
  touch <- function() version(version() + 1)
  say <- function(type, key, ...) {
    notice(list(type = type, text = episodic_tr(key, ..., lang = lang)))
  }
  admin <- function() {
    user <- episodic_auth_refresh_user(con, current_user())
    if (episodic_user_is_admin(user)) user else NULL
  }
  run_active <- function() {
    process <- run_process()
    !is.null(process) && process$is_alive()
  }
  # A run started here changes what the screen and the bar say when it
  # ends, so the screen looks again while one is going.
  shiny::observe({
    if (run_active()) {
      shiny::invalidateLater(5000)
    } else if (!is.null(run_process())) {
      run_process(NULL)
      touch()
    }
  })

  output$pathogen_banner <- shiny::renderUI({
    version()
    if (!isTRUE(access_granted())) {
      return(NULL)
    }
    pending <- tryCatch(episodic_app_pathogen_pending(con), error = function(e) NULL)
    if (is.null(pending)) {
      return(NULL)
    }
    episodic_ui_pathogen_banner(pending, is_admin = episodic_user_is_admin(current_user()), lang = lang)
  })

  output$pathogen_names_screen <- shiny::renderUI({
    version()
    if (!episodic_user_is_admin(current_user())) {
      return(shiny::tags$p(episodic_tr("settings.no_access", lang = lang)))
    }
    data <- tryCatch(
      list(
        data = episodic_app_pathogen_names(con),
        command = episodic_app_run_command(episodic_config_resolve())
      ),
      error = function(e) e
    )
    if (inherits(data, "error")) {
      return(shiny::tags$div(
        class = "episodic-form-error", role = "alert",
        episodic_tr("pathogen_names.action.failed", error = conditionMessage(data), lang = lang)
      ))
    }
    episodic_ui_pathogen_names_screen(
      data$data,
      run_command = data$command,
      run_active = run_active(),
      lang = lang,
      message = notice(),
      page = page()
    )
  })

  shiny::observeEvent(input$pathogen_names_action, {
    user <- admin()
    shiny::req(user)
    request <- input$pathogen_names_action
    action <- request$action
    shiny::req(action %in% c("assign", "assign_all", "exclude", "review", "add", "run"))
    text <- function(x) if (is.null(x)) "" else trimws(as.character(x))
    result <- tryCatch(
      switch(action,
        assign = {
          episodic_pathogen_decision_record(
            con,
            name = text(request$name),
            pathogen = text(request$pathogen),
            decision = "pathogen",
            user_id = user$user_id
          )
          list(key = "pathogen_names.done.assign", name = text(request$name))
        },
        assign_all = {
          names <- vapply(request$names, text, character(1))
          pathogens <- vapply(request$pathogens, text, character(1))
          shiny::req(length(names) > 0, length(names) == length(pathogens))
          # Each box is decided on its own: one that cannot be (a pathogen
          # that does not resolve) stays waiting, and the rest go through.
          failed <- character(0)
          for (i in seq_along(names)) {
            outcome <- tryCatch(
              episodic_pathogen_decision_record(
                con,
                name = names[i],
                pathogen = pathogens[i],
                decision = "pathogen",
                user_id = user$user_id
              ),
              error = function(e) e
            )
            if (inherits(outcome, "error")) {
              failed <- c(failed, paste0(names[i], " (", conditionMessage(outcome), ")"))
            }
          }
          decided <- episodic_format_number(length(names) - length(failed), lang = lang)
          if (length(failed) == 0) {
            list(key = "pathogen_names.done.assign_all", n = decided)
          } else {
            list(
              key = "pathogen_names.done.assign_all_partial",
              n = decided,
              failed = paste(failed, collapse = "; "),
              type = "error"
            )
          }
        },
        exclude = {
          episodic_pathogen_decision_record(
            con,
            name = text(request$name),
            decision = "not_pathogen",
            user_id = user$user_id
          )
          list(key = "pathogen_names.done.exclude", name = text(request$name))
        },
        review = {
          episodic_pathogen_decision_record(
            con,
            name = text(request$name),
            decision = "review",
            user_id = user$user_id
          )
          list(key = "pathogen_names.done.review", name = text(request$name))
        },
        add = {
          parent <- text(request$parent)
          definition <- text(request$definition)
          id <- episodic_pathogen_custom_record(
            con,
            name = text(request$name),
            user_id = user$user_id,
            parent = if (nzchar(parent)) parent else NULL,
            definition = if (nzchar(definition)) definition else NULL
          )
          list(key = "pathogen_names.done.add", name = paste0(text(request$name), " (", id, ")"))
        },
        run = {
          shiny::req(!run_active())
          command <- episodic_app_run_command(episodic_config_resolve())
          shiny::req(command)
          log <- file.path(tempdir(), "episodic-run-now.log")
          run_process(episodic_app_run_start(command, log))
          list(key = "pathogen_names.done.run", name = log)
        }
      ),
      error = function(e) e
    )
    if (inherits(result, "error")) {
      say("error", "pathogen_names.action.failed", error = conditionMessage(result))
    } else if (identical(action, "assign_all")) {
      fill <- result[intersect(names(result), c("n", "failed"))]
      do.call(say, c(list(if (is.null(result$type)) "success" else result$type, result$key), fill))
    } else {
      say("success", result$key, name = result$name)
    }
    touch()
  })

  invisible(NULL)
}
