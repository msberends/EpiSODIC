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

# The Outbreaks screen: its rail, its main pane and its assessment pane.
#
# Each is built from `episodic_ov_model()` (or, for the rail,
# `episodic_ov_rail_data()`) and is plain HTML. The charts are drawn in
# the browser by `episodic-outbreak.js` from the values in the pane's
# `.episodic-ov-data` script element, so that changing the scope, the
# window or the colouring of the epicurve never costs a round trip, and
# so that R spends no time drawing.

# -- Small parts ---------------------------------------------------------

#' A count with its unit, through the unit.* keys
#' @keywords internal
#' @noRd
episodic_ov_count <- function(n, unit, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  episodic_count_phrase(
    n,
    episodic_tr(paste0("unit.", unit), lang = lang),
    episodic_tr(paste0("unit.", unit, "s"), lang = lang),
    lang = lang
  )
}

#' A date as "8 Nov", in the reader's language
#'
#' With `current`, a date outside the year of `current` names its year, as
#' "30 Dec 2024", so a date in an earlier season is not read as a recent one.
#' @keywords internal
#' @noRd
episodic_ov_day <- function(d,
                            lang = Sys.getenv("EPISODIC_LANGUAGE"),
                            current = NULL) {
  d <- as.Date(d)
  if (length(d) != 1 || is.na(d)) {
    return(episodic_tr("misc.unknown", lang = lang))
  }
  current <- if (is.null(current)) NA else as.Date(current)
  other_year <- length(current) == 1 && !is.na(current) && format(d, "%Y") != format(current, "%Y")
  episodic_tr(
    if (other_year) "ov.date.day_month_year" else "ov.date.day_month",
    day = as.integer(format(d, "%d")),
    month = episodic_tr(paste0("date.month.", format(d, "%m")), lang = lang),
    year = format(d, "%Y"),
    lang = lang
  )
}

#' A number of at most one decimal, the way the language writes it
#' @keywords internal
#' @noRd
episodic_ov_num <- function(x, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (length(x) != 1 || is.na(x)) {
    return(NA_character_)
  }
  digits <- if (abs(x) >= 10) 0L else 1L
  episodic_format_number(round(x, digits), digits = digits, lang = lang)
}

#' The short name a rail group is headed by, in the reader's language
#'
#' Bacteria and fungi by the AMR package's short name in that language
#' (S. aureus, CNS); a pathogen from EpiSODIC's catalogue by its
#' translated short name where it has one (RSV, VRS, MRSA, SARM), and by
#' its translated name where it has none. Any other name is its display
#' name ([episodic_pathogen_display_name()]).
#'
#' @param pathogen A character vector of stored pathogen names.
#' @param lang Session language.
#' @return A character vector of the same length.
#' @keywords internal
#' @noRd
episodic_ov_short_name <- function(pathogen, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  episodic_pathogen_names_cached("short", pathogen, lang, episodic_ov_short_name_lookup)
}

#' The short names of pathogens not yet looked up
#' @keywords internal
#' @noRd
episodic_ov_short_name_lookup <- function(pathogen, lang) {
  out <- episodic_pathogen_display_name(pathogen, lang = lang)
  mo <- episodic_pathogen_amr_code(pathogen)
  # A genus is short already; only a name below it has a short form.
  species <- !is.na(mo) & grepl(" ", pathogen, fixed = TRUE)
  if (any(species)) {
    out[species] <- suppressMessages(suppressWarnings(
      AMR::mo_shortname(mo[species], language = episodic_lang_base(lang), keep_synonyms = TRUE)
    ))
  }
  id <- episodic_pathogen_catalogue_id(pathogen)
  key <- paste0("pathogen.short.", id)
  short <- !is.na(id) & key %in% names(episodic_i18n_load(episodic_language_fallback))
  out[short] <- vapply(key[short], episodic_tr, character(1), lang = lang, USE.NAMES = FALSE)
  out
}

#' The catalogue id of a stored pathogen name, `NA` for any other name
#' @keywords internal
#' @noRd
episodic_pathogen_catalogue_id <- function(pathogen) {
  catalogue <- episodic_pathogen_catalogue()$pathogens
  catalogue$id[match(pathogen, catalogue$name)]
}

#' The AMR code of a stored pathogen name, `NA` for any other name
#'
#' A stored name is the AMR package's own full name, so this is an exact
#' lookup in `AMR::microorganisms` and never a name recognition. A
#' synonym has a code of its own, which AMR's name functions keep with
#' `keep_synonyms = TRUE`: a former name, shown as such beside the
#' current one, stays itself.
#' @keywords internal
#' @noRd
episodic_pathogen_amr_code <- function(pathogen) {
  if (is.null(episodic_ov_cache$amr)) {
    episodic_ov_cache$amr <- stats::setNames(
      as.character(AMR::microorganisms$mo),
      AMR::microorganisms$fullname
    )
  }
  unname(episodic_ov_cache$amr[pathogen])
}

#' Pathogen names per language, kept for the R process
#'
#' The AMR lookups are the slow part, so each distinct name is looked
#' up once per language and kind (`"name"` or `"short"`).
#' @param lookup A function of `(pathogen, lang)` for the names not yet
#'   known.
#' @keywords internal
#' @noRd
episodic_pathogen_names_cached <- function(kind, pathogen, lang, lookup) {
  pathogen <- as.character(pathogen)
  slot <- paste(kind, episodic_lang(lang))
  known <- episodic_ov_cache$names[[slot]] %||% character(0)
  todo <- setdiff(unique(pathogen[!is.na(pathogen)]), names(known))
  if (length(todo) > 0) {
    known <- c(known, stats::setNames(lookup(todo, lang), todo))
    if (is.null(episodic_ov_cache$names)) episodic_ov_cache$names <- list()
    episodic_ov_cache$names[[slot]] <- known
  }
  out <- unname(known[pathogen])
  out[is.na(pathogen)] <- NA_character_
  out
}

episodic_ov_cache <- new.env(parent = emptyenv())

#' A pathogen name as HTML, italicised where it is a taxon
#' @keywords internal
#' @noRd
episodic_ov_taxon <- function(pathogen, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  # An abbreviated species ("C. difficile") is not a name the
  # italicising helper knows, so it is italicised here.
  if (grepl("^[A-Z][a-z]?\\. [a-z]+$", pathogen)) {
    return(shiny::tags$em(pathogen))
  }
  shiny::HTML(episodic_ui_italicise_taxon(pathogen, lang = lang))
}

#' A segmented control; the browser keeps which segment is on
#' @keywords internal
#' @noRd
episodic_ov_segmented <- function(name, options, selected, label, disabled = character(0)) {
  shiny::tags$span(
    class = "episodic-ov-seg",
    role = "group",
    `aria-label` = label,
    `data-ov-seg` = name,
    lapply(names(options), function(value) {
      shiny::tags$button(
        type = "button",
        `data-value` = value,
        `aria-pressed` = if (identical(value, selected)) "true" else "false",
        disabled = if (value %in% disabled) NA else NULL,
        options[[value]]
      )
    })
  )
}

#' The weeks stepper of the epicurve and the lanes
#' @keywords internal
#' @noRd
episodic_ov_stepper <- function(weeks, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  shiny::tags$span(
    class = "episodic-ov-stepper",
    shiny::tags$button(
      type = "button",
      `data-ov-weeks` = "-2",
      `aria-label` = episodic_tr("ov.curve.fewer", lang = lang),
      "\u2212"
    ),
    shiny::tags$span(
      class = "episodic-ov-stepper-value",
      `data-ov-weeks-label` = "",
      episodic_tr("ov.curve.weeks", n = weeks, lang = lang)
    ),
    shiny::tags$button(
      type = "button",
      `data-ov-weeks` = "2",
      `aria-label` = episodic_tr("ov.curve.more", lang = lang),
      "+"
    )
  )
}

# -- Rail ----------------------------------------------------------------

#' What the rail shows of every open outbreak
#'
#' The open outbreaks with, for each, the place in a few words, the
#' cases per week over the last eight weeks and whether it is snoozed:
#' three reads for the whole list, never one per outbreak.
#' @keywords internal
#' @noRd
episodic_ov_rail_data <- function(con, open, asof = episodic_app_data_asof(con), lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (nrow(open) == 0) {
    return(open)
  }
  ids <- as.integer(open$cluster_id)
  places <- episodic_db_get_query_in(
    con,
    "SELECT c.cluster_id, s.ward, s.region_code, i.display_name
       FROM episodic_cluster c
       INNER JOIN episodic_stream s ON s.stream_id = c.stream_id
       LEFT JOIN episodic_institution i ON i.institution_id = s.institution_id
      WHERE c.cluster_id IN (%s)",
    ids
  )
  places <- places[match(ids, places$cluster_id), , drop = FALSE]
  open$place <- ifelse(
    !is.na(places$display_name),
    ifelse(
      open$level == "pathogen_ward" & !is.na(places$ward),
      paste0(places$display_name, ", ", places$ward),
      places$display_name
    ),
    places$region_code
  )
  open$place[is.na(open$place)] <- ""

  week_from <- asof - 8L * 7L + 1L
  cases <- episodic_db_get_query_in(
    con,
    paste0(
      "SELECT cc.cluster_id, c.sample_date
         FROM episodic_cluster_case cc
         INNER JOIN episodic_case c ON c.case_id = cc.case_id
        WHERE c.sample_date >= '", format(week_from), "'
          AND cc.cluster_id IN (%s)"
    ),
    ids
  )
  week <- as.integer(as.Date(cases$sample_date) - week_from) %/% 7L + 1L
  open$spark <- lapply(ids, function(id) {
    w <- week[cases$cluster_id == id]
    tabulate(w[w >= 1 & w <= 8], nbins = 8L)
  })

  snooze <- episodic_db_get_query_in(
    con,
    "SELECT e.cluster_id, e.snooze_until
       FROM episodic_assessment_event e
      WHERE e.event_id IN (
        SELECT MAX(event_id) FROM episodic_assessment_event
         WHERE cluster_id IN (%s) GROUP BY cluster_id
      )",
    ids
  )
  until <- snooze$snooze_until[match(ids, snooze$cluster_id)]
  open$snoozed <- !is.na(until) & as.Date(substr(until, 1, 10)) > asof
  open$short <- episodic_ov_short_name(open$pathogen, lang = lang)
  open
}

#' The Outbreaks rail
#'
#' Grouped by pathogen, each group indented under its name and its
#' outbreaks by their last case, newest first; the groups by their
#' highest priority score, or by name. Sorting, finding and filtering
#' happen in the browser, on the rows already there. The checkboxes for
#' assessing several outbreaks at once are out of sight until the "Bulk
#' assessment" switch is on.
#' @keywords internal
#' @noRd
episodic_ui_ov_rail <- function(rail,
                                lang = Sys.getenv("EPISODIC_LANGUAGE"),
                                current_user = NULL,
                                kind = "outbreak") {
  epidemic <- identical(kind, "epidemic")
  # Epidemics are assessed one at a time: a season declaration is a
  # decision about one season, so their rail has no checkboxes.
  can_assess <- episodic_user_is_assessor(current_user) && !epidemic
  n <- nrow(rail)
  counts <- if (epidemic) {
    c(
      all = n,
      unassessed = sum(rail$state == "new"),
      declared = sum(rail$declared %in% TRUE)
    )
  } else {
    c(
      all = n,
      unassessed = sum(rail$state == "new"),
      changed = sum(as.logical(rail$changed_since_assessment) %in% TRUE),
      snoozed = sum(rail$snoozed %in% TRUE)
    )
  }
  head <- shiny::tags$div(
    class = "episodic-ov-rail-head",
    shiny::tags$div(
      class = "episodic-ov-rail-title",
      shiny::tags$span(class = "episodic-ov-cap", episodic_tr(if (epidemic) "ev.rail.title" else "ov.rail.title", lang = lang)),
      episodic_ov_segmented(
        "rail-sort",
        list(
          priority = episodic_tr("ov.rail.sort_priority", lang = lang),
          az = episodic_tr("ov.rail.sort_az", lang = lang)
        ),
        "priority",
        episodic_tr("ov.rail.sort_label", lang = lang)
      )
    ),
    if (!epidemic) {
      shiny::tagList(
        shiny::tags$label(
          class = "episodic-visually-hidden",
          `for` = "episodic-ov-find",
          episodic_tr("ov.rail.search_label", lang = lang)
        ),
        shiny::tags$input(
          id = "episodic-ov-find",
          class = "episodic-ov-find",
          type = "search",
          autocomplete = "off",
          placeholder = episodic_tr("ov.rail.search", lang = lang)
        )
      )
    },
    shiny::tags$div(
      class = "episodic-ov-filters",
      lapply(names(counts), function(k) {
        shiny::tags$button(
          type = "button",
          class = "episodic-ov-chip episodic-ov-filter",
          `data-ov-filter` = k,
          `aria-pressed` = if (k == "all") "true" else "false",
          episodic_tr(paste0(if (epidemic && k == "declared") "ev" else "ov", ".rail.filter_", k), n = counts[[k]], lang = lang)
        )
      })
    ),
    # A switch of mode, not a filter: on a row of its own.
    if (can_assess && n > 1) {
      shiny::tags$div(
        class = "episodic-ov-rail-tools",
        shiny::tags$button(
          type = "button",
          class = "episodic-ov-chip episodic-ov-bulk-switch",
          `data-ov-bulk-switch` = "",
          `aria-pressed` = "false",
          episodic_tr("ov.bulk.title", lang = lang)
        )
      )
    }
  )
  if (n == 0) {
    return(shiny::tagList(
      head,
      shiny::tags$p(class = "episodic-ov-rail-empty", episodic_tr(if (epidemic) "epidemics.rail_empty" else "rail.empty", lang = lang))
    ))
  }

  needs <- rail$state %in% c("new", "reassess") | as.logical(rail$changed_since_assessment) %in% TRUE
  section <- function(rows, key) {
    if (nrow(rows) == 0) {
      return(NULL)
    }
    shiny::tagList(
      shiny::tags$div(
        class = "episodic-ov-rail-section episodic-ov-cap",
        episodic_tr(key, n = nrow(rows), lang = lang)
      ),
      episodic_ui_ov_rail_groups(rows, lang = lang, can_assess = can_assess, kind = kind)
    )
  }
  shiny::tagList(
    head,
    shiny::tags$div(
      class = "episodic-ov-rail-list",
      section(rail[needs, , drop = FALSE], "ov.rail.needs"),
      section(rail[!needs, , drop = FALSE], "ov.rail.assessed")
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_rail_groups <- function(rows, lang, can_assess, kind = "outbreak") {
  keys <- unique(rows$pathogen)
  top <- vapply(keys, function(k) max(rows$priority_score[rows$pathogen == k], na.rm = TRUE), numeric(1))
  keys <- keys[order(-top, keys)]
  shiny::tags$div(
    class = "episodic-ov-rail-groups",
    lapply(keys, function(key) {
      group <- rows[rows$pathogen == key, , drop = FALSE]
      group <- group[order(as.Date(group$last_day), decreasing = TRUE), , drop = FALSE]
      multi <- nrow(group) > 1
      shiny::tags$div(
        class = "episodic-ov-group",
        `data-ov-top` = max(group$priority_score, na.rm = TRUE),
        `data-ov-name` = group$short[1],
        shiny::tags$div(
          class = "episodic-ov-group-head",
          if (can_assess) {
            shiny::tags$input(
              type = "checkbox",
              class = "episodic-ov-group-select",
              `aria-label` = episodic_tr("ov.rail.select_group", pathogen = group$short[1], lang = lang)
            )
          },
          shiny::tags$span(
            class = "episodic-ov-group-name",
            episodic_ov_taxon(group$short[1], lang = lang)
          ),
          if (multi) {
            shiny::tags$span(
              class = "episodic-ov-group-count",
              episodic_ov_count(nrow(group), kind, lang = lang)
            )
          }
        ),
        shiny::tags$div(
          class = "episodic-ov-group-rows",
          lapply(seq_len(nrow(group)), function(i) {
            episodic_ui_ov_rail_row(group[i, ], lang = lang, can_assess = can_assess, kind = kind)
          })
        )
      )
    })
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_rail_row <- function(row, lang, can_assess, kind = "outbreak") {
  epidemic <- identical(kind, "epidemic")
  ref <- episodic_object_ref(row$cluster_id, kind, lang = lang)
  score <- round(row$priority_score)
  spark <- row$spark[[1]]
  badge <- if (score >= 60) "high" else if (score >= 50) "mid" else "low"
  shiny::tags$div(
    class = "episodic-rail-item episodic-ov-row",
    role = "link",
    tabindex = "0",
    `data-cluster-id` = row$cluster_id,
    `data-episodic-outbreak` = if (!epidemic) row$cluster_id,
    `data-episodic-epidemic` = if (epidemic) row$cluster_id,
    `data-ov-declared` = if (epidemic) (if (isTRUE(row$declared)) "1" else "0"),
    `data-ov-score` = score,
    `data-ov-last` = row$last_day,
    `data-ov-unassessed` = if (identical(row$state, "new")) "1" else "0",
    `data-ov-changed` = if (as.logical(row$changed_since_assessment) %in% TRUE) "1" else "0",
    `data-ov-snoozed` = if (isTRUE(row$snoozed)) "1" else "0",
    `data-ov-find` = tolower(paste(row$pathogen, episodic_pathogen_display_name(row$pathogen, lang = lang), row$short, row$place, ref)),
    `data-ov-ref` = ref,
    `data-ov-pathogen` = row$short,
    `data-ov-pathogen-html` = episodic_ui_italicise_taxon(row$short, lang = lang),
    `data-ov-place` = row$place,
    if (can_assess) {
      shiny::tags$input(
        type = "checkbox",
        class = "episodic-rail-select",
        value = row$cluster_id,
        `aria-label` = episodic_tr("ov.rail.select_row", ref = ref, lang = lang)
      )
    },
    shiny::tags$div(
      class = "episodic-ov-row-body",
      shiny::tags$div(
        class = "episodic-ov-row-line",
        shiny::tags$span(
          class = paste0("episodic-ov-score episodic-ov-score-", badge),
          title = episodic_tr("ov.rail.score_title", lang = lang),
          score
        ),
        shiny::tags$span(class = "episodic-ov-row-place", row$place),
        if (epidemic && !is.na(row$intensity_level %||% NA) && !identical(row$intensity_level, "baseline")) {
          shiny::tags$span(
            class = "episodic-ov-intensity-chip",
            style = sprintf(
              "--ov-intensity:%s;--ov-intensity-on:%s",
              episodic_ui_intensity_colour(row$intensity_level),
              episodic_ui_text_on(episodic_ui_intensity_colour(row$intensity_level))
            ),
            episodic_tr(paste0("pathogen.intensity.", row$intensity_level), lang = lang)
          )
        },
        shiny::tags$span(class = "episodic-ov-row-ref", ref)
      ),
      shiny::tags$div(
        class = "episodic-ov-row-line episodic-ov-row-sub",
        shiny::tags$span(class = "episodic-ov-row-n", episodic_ov_count(row$n_cases, "case", lang = lang)),
        if (sum(spark) >= 5) {
          top <- max(3, spark)
          shiny::tags$span(
            class = "episodic-ov-spark",
            role = "img",
            `aria-label` = episodic_tr("ov.rail.spark", values = paste(spark, collapse = ", "), lang = lang),
            `data-episodic-tip` = episodic_ui_spark_tip(spark, "chart.tip.spark_weeks", lang = lang),
            lapply(spark, function(v) {
              shiny::tags$span(
                class = if (v == 0) "episodic-ov-spark-zero" else NULL,
                style = sprintf("block-size:%dpx", if (v == 0) 2L else max(3L, as.integer(round(v / top * 16))))
              )
            })
          )
        },
        shiny::tags$span(
          class = "episodic-ov-row-last",
          episodic_tr("ov.rail.last", date = episodic_ov_day(row$last_day, lang = lang), lang = lang)
        )
      )
    )
  )
}

# -- Main pane -------------------------------------------------------------

#' The Outbreaks main pane: header, headline, figures, tabs
#'
#' The Overview and In context tabs are drawn here (their charts by the
#' browser); the others are the existing panels, rendered only when
#' their tab is first opened (`output$ov_tab_panel`).
#' @keywords internal
#' @noRd
episodic_ui_ov_main <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE"), can_report = TRUE) {
  shiny::tags$div(
    class = "episodic-ov-main",
    `data-ov-cluster` = m$id,
    episodic_ui_ov_header(m, lang = lang, can_report = can_report),
    episodic_ui_ov_headline(m, lang = lang),
    episodic_ui_ov_kpis(m, lang = lang),
    episodic_ui_ov_tabs(m, lang = lang),
    shiny::tags$div(
      class = "episodic-ov-tabpanel",
      `data-ov-panel` = "overview",
      episodic_ui_ov_overview(m, lang = lang)
    ),
    shiny::tags$div(
      class = "episodic-ov-tabpanel",
      `data-ov-panel` = "context",
      hidden = NA,
      episodic_ui_ov_context(m, lang = lang)
    ),
    shiny::tags$div(
      class = "episodic-ov-tabpanel",
      `data-ov-panel` = "other",
      hidden = NA,
      shiny::uiOutput("ov_tab_panel")
    ),
    shiny::tags$script(
      type = "application/json",
      class = "episodic-ov-data",
      shiny::HTML(gsub("</", "<\\/", episodic_ov_chart_json(m, lang = lang), fixed = TRUE))
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_header <- function(m, lang, can_report = TRUE) {
  type <- if (!is.na(m$institution_type) && m$level %in% c("pathogen_ward", "pathogen_institution")) {
    episodic_tr(paste0("ov.insttype.", m$institution_type), lang = lang)
  } else {
    ""
  }
  place <- if (nzchar(type)) episodic_tr("ov.header.place_type", place = m$place, type = type, lang = lang) else m$place
  others <- if (length(m$others) > 0) {
    shiny::tags$span(
      class = "episodic-ov-chip episodic-ov-chip-warning",
      episodic_tr_html(
        "ov.header.others_now",
        html = list(
          pathogen = episodic_ui_italicise_taxon(m$pathogen, lang = lang),
          refs = episodic_ui_cluster_links(m$others, "outbreak", lang = lang)
        ),
        lang = lang
      )
    )
  }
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
        ),
        others
      ),
      shiny::tags$div(
        class = "episodic-ov-header-meta",
        place,
        " \u00b7 ",
        episodic_tr(
          "ov.header.first_last",
          first = episodic_ov_day(m$first_day, lang = lang),
          last = episodic_format_date(m$last_day, lang = lang),
          lang = lang
        ),
        if (identical(m$origin, "manual")) {
          paste0(" \u00b7 ", episodic_tr("ov.header.manual", lang = lang))
        } else if (length(m$detectors) > 0) {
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
      if (can_report) {
        shiny::tags$button(
          type = "button",
          class = "episodic-ov-btn",
          `data-ov-tab-open` = "report",
          episodic_tr("ov.btn.report", lang = lang)
        )
      },
      shiny::tags$button(
        type = "button",
        class = "episodic-ov-btn",
        `data-ov-move` = "-1",
        `aria-label` = episodic_tr("ov.btn.prev", lang = lang),
        "\u2039"
      ),
      shiny::tags$button(
        type = "button",
        class = "episodic-ov-btn",
        `data-ov-move` = "1",
        `aria-label` = episodic_tr("ov.btn.next", lang = lang),
        "\u203a"
      )
    )
  )
}

#' The automatic headline: what the outbreak is, in one or two sentences
#' @keywords internal
#' @noRd
episodic_ov_headline_text <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  where <- switch(m$level,
    pathogen_ward = episodic_tr("ov.where.ward", ward = m$ward, lang = lang),
    pathogen_institution = episodic_tr(
      paste0("ov.where.", if (is.na(m$institution_type)) "other" else m$institution_type),
      lang = lang
    ),
    pathogen_area = episodic_tr("ov.where.area", area = m$region_code, lang = lang),
    episodic_tr("ov.where.larger", area = m$region_code, lang = lang)
  )
  cases <- episodic_ov_count(m$n_cases, "case", lang = lang)
  days <- episodic_ov_count(m$running_days, "day", lang = lang)
  first <- if (is.na(m$expected)) {
    episodic_tr("ov.headline.cases_noexp", cases = cases, where = where, days = days, lang = lang)
  } else {
    episodic_tr(
      "ov.headline.cases",
      cases = cases,
      where = where,
      days = days,
      expected = episodic_ov_num(m$expected, lang = lang),
      lang = lang
    )
  }
  since <- m$case_free$since
  need <- m$case_free$need
  second <- if (is.na(since)) {
    NULL
  } else if (since == 0) {
    episodic_tr("ov.headline.case_latest", date = episodic_ov_day(m$asof, lang = lang), lang = lang)
  } else if (!is.na(need) && since >= need) {
    episodic_tr(
      "ov.headline.casefree_past",
      days = episodic_ov_count(since, "day", lang = lang),
      need = need,
      lang = lang
    )
  } else if (!is.na(need)) {
    episodic_tr(
      "ov.headline.casefree_short",
      days = episodic_ov_count(since, "day", lang = lang),
      need = need,
      lang = lang
    )
  } else {
    episodic_tr("ov.headline.last_case", days = episodic_ov_count(since, "day", lang = lang), lang = lang)
  }
  paste(c(first, second), collapse = " ")
}

#' @keywords internal
#' @noRd
episodic_ui_ov_headline <- function(m, lang) {
  parts <- episodic_tr("ov.headline.auto", lang = lang)
  if (length(m$ages) > 0) {
    parts <- c(parts, if (min(m$ages) == max(m$ages)) {
      episodic_tr("ov.headline.aged_one", age = min(m$ages), lang = lang)
    } else {
      episodic_tr("ov.headline.aged", min = min(m$ages), max = max(m$ages), lang = lang)
    })
  }
  conc <- m$concentration
  if (!is.null(conc) && !is.na(conc$dominant_label) && isTRUE(conc$dominant_share >= 0.5) && m$n_cases > 1) {
    parts <- c(parts, if (conc$dominant_n == conc$total) {
      episodic_tr("ov.headline.pc_all", n = conc$total, pc = conc$dominant_label, lang = lang)
    } else {
      episodic_tr("ov.headline.pc_most", part = conc$dominant_n, n = conc$total, pc = conc$dominant_label, lang = lang)
    })
  }
  shiny::tags$div(
    class = "episodic-ov-headline",
    shiny::tags$div(class = "episodic-ov-headline-text", episodic_ov_headline_text(m, lang = lang)),
    shiny::tags$div(class = "episodic-ov-headline-sub", paste(parts, collapse = " \u00b7 "))
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_kpi <- function(cap, ..., class = NULL) {
  shiny::tags$div(
    class = paste(c("episodic-ov-card episodic-ov-kpi", class), collapse = " "),
    shiny::tags$div(class = "episodic-ov-cap", cap),
    ...
  )
}

#' The chance that an outbreak is over, as a line of text
#'
#' From the latest run's outbreak-end forecast, with the date it reaches
#' the threshold if no further case is reported. Nothing where the method
#' does not apply or had too little to go on: an estimate that was not
#' made is not a low one.
#' @keywords internal
#' @noRd
episodic_ui_ov_over <- function(m, lang) {
  forecast <- m$outbreak_end
  if (is.null(forecast) || forecast$status %in% c("not_applicable", "insufficient_data")) {
    return(NULL)
  }
  text <- if (identical(forecast$status, "computed")) {
    values <- forecast$values
    pct <- episodic_ui_chance(values$probability[1], lang = lang)
    threshold <- episodic_ui_chance(m$outbreak_end_threshold, lang = lang)
    reached <- which(values$probability >= m$outbreak_end_threshold)
    if (length(reached) == 0) {
      episodic_tr("ov.kpi.over_later", pct = pct, threshold = threshold, date = episodic_ov_day(max(values$target_date), lang = lang), lang = lang)
    } else if (reached[1] > 1L) {
      episodic_tr("ov.kpi.over_date", pct = pct, threshold = threshold, date = episodic_ov_day(values$target_date[reached[1]], lang = lang), lang = lang)
    } else {
      episodic_tr("ov.kpi.over", pct = pct, lang = lang)
    }
  } else {
    episodic_tr("ov.kpi.over_failed", lang = lang)
  }
  shiny::tags$div(class = "episodic-ov-kpi-sub episodic-ov-kpi-estimate", text)
}

#' A probability as a whole percentage, never as 0% or 100%
#' @keywords internal
#' @noRd
episodic_ui_chance <- function(p, lang) {
  pct <- paste0(episodic_format_number(min(99, max(1, round(p * 100))), digits = 0, lang = lang), "%")
  if (p < 0.01) paste("<", pct) else if (p > 0.99) paste(">", pct) else pct
}

#' The nowcast days the epicurve draws
#'
#' Only days on which more cases are expected than were reported.
#' @return `NULL`, or a data frame with the date (`d`), the count reported
#'   (`n`), the median (`mid`) and the 90% interval (`low`, `high`).
#' @keywords internal
#' @noRd
episodic_ov_nowcast <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  v <- episodic_app_nowcast_values(m$nowcast, "day")
  v <- v[v$q50 > v$n_observed, , drop = FALSE]
  if (nrow(v) == 0) {
    return(NULL)
  }
  num <- function(x) episodic_ov_num(x, lang = lang)
  tip <- vapply(seq_len(nrow(v)), function(i) {
    episodic_ui_chart_tip(
      episodic_format_date(v$target_date[i], lang = lang),
      episodic_tr("ov.curve.tip_reported", count = episodic_ov_count(v$n_observed[i], "case", lang = lang), lang = lang),
      episodic_tr("ov.curve.tip_nowcast", mid = num(v$q50[i]), low = num(v$q05[i]), high = num(v$q95[i]), lang = lang)
    )
  }, character(1))
  data.frame(d = format(v$target_date), n = v$n_observed, low = v$q05, mid = v$q50, high = v$q95, tip = tip)
}

#' @keywords internal
#' @noRd
episodic_ui_ov_kpis <- function(m, lang) {
  since <- m$case_free$since
  need <- m$case_free$need
  reached <- !is.na(since) && !is.na(need) && since >= need
  share <- if (!is.na(since) && !is.na(need) && need > 0) min(1, since / need) else 0
  shiny::tags$div(
    class = "episodic-ov-kpis",
    episodic_ui_ov_kpi(
      episodic_tr("ov.kpi.cases", lang = lang),
      shiny::tags$div(
        class = "episodic-ov-kpi-row",
        shiny::tags$span(class = "episodic-ov-kpi-big", episodic_format_number(m$n_cases, lang = lang)),
        if (!is.na(m$ratio) && is.finite(m$ratio)) {
          shiny::tags$span(
            class = "episodic-ov-chip episodic-ov-chip-danger",
            episodic_tr("ov.kpi.ratio", x = episodic_ov_num(m$ratio, lang = lang), lang = lang)
          )
        }
      ),
      shiny::tags$div(
        class = "episodic-ov-kpi-sub",
        if (m$n_patients == 0) {
          # No patient identifiers, as for a cluster added by hand: how
          # many patients the cases are is not known, and not zero.
          if (!is.na(m$expected)) {
            episodic_tr("ov.kpi.expected", expected = episodic_ov_num(m$expected, lang = lang), lang = lang)
          }
        } else if (is.na(m$expected)) {
          episodic_tr("ov.kpi.patients", patients = episodic_ov_count(m$n_patients, "patient", lang = lang), lang = lang)
        } else {
          episodic_tr(
            "ov.kpi.patients_expected",
            patients = episodic_ov_count(m$n_patients, "patient", lang = lang),
            expected = episodic_ov_num(m$expected, lang = lang),
            lang = lang
          )
        }
      )
    ),
    episodic_ui_ov_kpi(
      episodic_tr("ov.kpi.age", lang = lang),
      if (length(m$ages) > 0) {
        shiny::tagList(
          shiny::tags$div(
            class = "episodic-ov-kpi-big",
            round(stats::median(m$ages)),
            " ",
            shiny::tags$span(class = "episodic-ov-kpi-unit", episodic_tr("ov.kpi.median", lang = lang))
          ),
          shiny::tags$div(
            class = "episodic-ov-kpi-sub",
            episodic_tr("ov.kpi.range", min = min(m$ages), max = max(m$ages), lang = lang)
          )
        )
      } else {
        shiny::tags$div(class = "episodic-ov-kpi-sub", episodic_tr("ov.kpi.not_recorded", lang = lang))
      }
    ),
    episodic_ui_ov_kpi(
      episodic_tr("ov.kpi.running", lang = lang),
      shiny::tags$div(
        class = "episodic-ov-kpi-big",
        m$running_days,
        " ",
        shiny::tags$span(class = "episodic-ov-kpi-unit", episodic_tr("ov.kpi.d", lang = lang))
      ),
      shiny::tags$div(
        class = "episodic-ov-kpi-sub",
        episodic_tr(
          "ov.kpi.span",
          from = episodic_ov_day(m$first_day, lang = lang),
          to = episodic_ov_day(m$last_day, lang = lang),
          lang = lang
        )
      )
    ),
    episodic_ui_ov_kpi(
      episodic_tr("ov.kpi.casefree", lang = lang),
      class = if (reached) "episodic-ov-kpi-reached",
      shiny::tags$div(
        class = "episodic-ov-kpi-big",
        if (is.na(since)) "\u2013" else since,
        " ",
        shiny::tags$span(
          class = "episodic-ov-kpi-unit",
          if (is.na(need)) episodic_tr("ov.kpi.d", lang = lang) else episodic_tr("ov.kpi.of_need", need = need, lang = lang)
        )
      ),
      if (!is.na(need)) {
        shiny::tags$div(
          class = "episodic-ov-meter",
          shiny::tags$div(style = sprintf("inline-size:%s%%", round(share * 100)))
        )
      },
      shiny::tags$div(
        class = "episodic-ov-kpi-sub",
        if (is.na(need)) {
          episodic_tr("ov.kpi.no_threshold", lang = lang)
        } else if (reached) {
          episodic_tr("ov.kpi.reached", lang = lang)
        } else {
          episodic_tr("ov.kpi.to_go", n = need - since, lang = lang)
        }
      ),
      episodic_ui_ov_over(m, lang = lang)
    ),
    episodic_ui_ov_kpi(
      episodic_tr("ov.kpi.priority", lang = lang),
      shiny::tags$div(class = "episodic-ov-kpi-big", round(m$priority)),
      if (!is.na(m$rank)) {
        shiny::tags$div(
          class = "episodic-ov-kpi-sub",
          episodic_tr("ov.kpi.rank", rank = m$rank, n = m$n_open, lang = lang)
        )
      }
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_tabs <- function(m, lang) {
  tabs <- c(
    overview = episodic_tr("ov.tab.overview", lang = lang),
    context = episodic_tr("ov.tab.context", lang = lang),
    linelist = episodic_tr("ov.tab.linelist", n = m$n_cases, lang = lang),
    places = episodic_tr("ov.tab.places", lang = lang),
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

# -- Overview tab ---------------------------------------------------------------

#' @keywords internal
#' @noRd
episodic_ui_ov_overview <- function(m, lang) {
  shiny::tagList(
    episodic_ui_ov_curve_card(m, lang = lang),
    shiny::tags$div(
      class = "episodic-ov-evidence",
      episodic_ui_ov_patients(m, lang = lang),
      episodic_ui_ov_place(m, lang = lang),
      episodic_ui_ov_related(m, lang = lang)
    ),
    episodic_ui_ov_unavailable(m, lang = lang),
    shiny::uiOutput("ov_more")
  )
}

#' The scopes the epicurve can be shown in, for this outbreak's level
#' @keywords internal
#' @noRd
episodic_ov_scopes <- function(m, lang) {
  area <- if (!is.null(m$scope)) m$scope$area_code else m$region_code
  list(
    options = list(
      ward = if (identical(m$level, "pathogen_ward")) m$ward else episodic_tr("ov.scope.ward", lang = lang),
      institution = if (!is.na(m$institution_name)) m$institution_name else episodic_tr("ov.scope.institution", lang = lang),
      area = episodic_tr("ov.scope.area", area = if (is.na(area)) "" else area, lang = lang)
    ),
    disabled = c(
      if (!identical(m$level, "pathogen_ward")) "ward",
      if (!m$level %in% c("pathogen_ward", "pathogen_institution")) "institution"
    ),
    selected = switch(m$level,
      pathogen_ward = "ward",
      pathogen_institution = "institution",
      "area"
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_scope_controls <- function(m, lang, tail_key) {
  scopes <- episodic_ov_scopes(m, lang)
  shiny::tags$div(
    class = "episodic-ov-controls",
    shiny::tags$span(episodic_tr("ov.curve.show_in", lang = lang)),
    episodic_ov_segmented(
      "scope",
      scopes$options,
      scopes$selected,
      episodic_tr("ov.curve.scope_label", lang = lang),
      disabled = scopes$disabled
    ),
    shiny::tags$span(class = "episodic-ov-controls-from", episodic_tr("ov.curve.from", lang = lang)),
    episodic_ov_stepper(8L, lang = lang),
    shiny::tags$span(episodic_tr(tail_key, lang = lang))
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_curve_card <- function(m, lang) {
  shiny::tags$div(
    class = "episodic-ov-card episodic-ov-curve-card",
    shiny::tags$div(
      class = "episodic-ov-card-title-row",
      shiny::tags$strong(
        class = "episodic-ov-card-title",
        episodic_tr_taxon("ov.curve.title", pathogen = m$pathogen, lang = lang)
      ),
      shiny::tags$span(class = "episodic-ov-card-sub", episodic_tr("ov.curve.one_box", lang = lang)),
      episodic_ov_segmented(
        "colour",
        c(
          list(
            none = episodic_tr("ov.curve.colour_none", lang = lang),
            sex = episodic_tr("ov.curve.colour_sex", lang = lang)
          ),
          if (!episodic_single_institution()) list(region = episodic_tr("ov.curve.colour_region", lang = lang))
        ),
        "none",
        episodic_tr("ov.curve.colour_label", lang = lang)
      )
    ),
    shiny::tags$div(
      class = "episodic-ov-controls-row",
      episodic_ui_ov_scope_controls(m, lang, "ov.curve.before_first"),
      shiny::tags$div(class = "episodic-ov-legend", `data-ov-legend` = "curve")
    ),
    shiny::tags$div(class = "episodic-ov-curve", `data-ov-chart` = "curve"),
    shiny::tags$div(class = "episodic-ov-card-note", `data-ov-note` = "curve")
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_patients <- function(m, lang) {
  patients <- episodic_ov_patients(m$cases)
  top <- max(1, patients$male, patients$female)
  bar <- function(n, class) {
    if (n == 0) {
      return(shiny::tags$div())
    }
    shiny::tags$div(
      class = paste("episodic-ov-pyr-bar", class),
      title = n,
      style = sprintf("inline-size:%s%%", round(n / top * 96))
    )
  }
  sexes <- c(
    male = sum(patients$male),
    female = sum(patients$female),
    unknown = sum(patients$other)
  )
  shiny::tags$div(
    class = "episodic-ov-card episodic-ov-evidence-card",
    shiny::tags$div(
      class = "episodic-ov-card-title-row",
      shiny::tags$strong(episodic_tr("ov.patients.title", lang = lang)),
      shiny::tags$span(class = "episodic-ov-card-aside", episodic_tr("ov.patients.sub", lang = lang))
    ),
    shiny::tags$div(
      class = "episodic-ov-pyramid",
      lapply(seq_len(nrow(patients)), function(i) {
        empty <- patients$male[i] + patients$female[i] == 0
        shiny::tagList(
          shiny::tags$div(class = "episodic-ov-pyr-start", bar(patients$male[i], "episodic-ov-male")),
          shiny::tags$div(
            class = paste("episodic-ov-pyr-label", if (empty) "episodic-ov-faint"),
            episodic_tr(paste0("ov.band.", patients$band[i]), lang = lang)
          ),
          shiny::tags$div(bar(patients$female[i], "episodic-ov-female"))
        )
      })
    ),
    shiny::tags$div(
      class = "episodic-ov-pyr-foot",
      shiny::tags$span(episodic_tr("ov.patients.male", n = sexes[["male"]], lang = lang)),
      if (sexes[["unknown"]] > 0) {
        shiny::tags$span(episodic_tr("ov.patients.unknown", n = sexes[["unknown"]], lang = lang))
      },
      shiny::tags$span(episodic_tr("ov.patients.female", n = sexes[["female"]], lang = lang))
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_place <- function(m, lang) {
  cases <- m$cases
  inst <- if (nrow(cases) > 0 && "institution_id" %in% names(cases)) {
    tab <- sort(table(cases$institution_id), decreasing = TRUE)
    names_of <- if (!is.null(m$scope)) {
      m$scope$cases$institution_name[match(names(tab), m$scope$cases$institution_id)]
    } else {
      rep(NA_character_, length(tab))
    }
    names_of[is.na(names_of) & names(tab) == as.character(m$institution_id)] <- m$institution_name
    data.frame(name = names_of, n = as.integer(tab), stringsAsFactors = FALSE)
  } else {
    data.frame(name = character(0), n = integer(0))
  }
  inst <- inst[!is.na(inst$name), , drop = FALSE]
  inst <- utils::head(inst, 4)
  top <- max(1, inst$n)
  conc <- m$concentration
  wards <- unique(stats::na.omit(cases$ward))
  shiny::tags$div(
    class = "episodic-ov-card episodic-ov-evidence-card",
    shiny::tags$div(
      class = "episodic-ov-card-title-row",
      shiny::tags$strong(episodic_tr("ov.place.title", lang = lang)),
      shiny::tags$span(class = "episodic-ov-card-aside", episodic_tr("ov.place.sub", lang = lang))
    ),
    shiny::tags$div(
      class = "episodic-ov-place-list",
      lapply(seq_len(nrow(inst)), function(i) {
        shiny::tags$div(
          shiny::tags$div(
            class = "episodic-ov-place-row",
            shiny::tags$span(inst$name[i]),
            shiny::tags$strong(inst$n[i])
          ),
          shiny::tags$div(
            class = "episodic-ov-place-bar",
            style = sprintf("inline-size:%s%%", round(inst$n[i] / top * 100))
          )
        )
      }),
      if (!is.null(conc) && !is.na(conc$dominant_label)) {
        shiny::tags$div(
          class = "episodic-ov-muted",
          if (conc$dominant_n == conc$total) {
            episodic_tr("ov.place.pc_all", pc = conc$dominant_label, n = conc$total, lang = lang)
          } else {
            episodic_tr("ov.place.pc_most", pc = conc$dominant_label, part = conc$dominant_n, n = conc$total, lang = lang)
          }
        )
      },
      shiny::tags$div(
        class = "episodic-ov-muted",
        if (length(wards) == 0) {
          episodic_tr("ov.place.no_ward", lang = lang)
        } else {
          episodic_tr("ov.place.wards", wards = paste(utils::head(wards, 4), collapse = ", "), lang = lang)
        }
      )
    )
  )
}

#' The rows of an outbreak's Context card: a chip and a sentence each
#'
#' Shared by the dossier's Context card and the notification of a new
#' outbreak, so the two say the same thing in the same words. Each
#' sentence is HTML: escaped text, the pathogen italicised and every
#' other signal named through `link`.
#'
#' @param m From `episodic_ov_model()`.
#' @param link A function `(text, cluster_id, scale)` returning the HTML
#'   of a reference to another signal: an in-app link in the dossier, the
#'   dossier's address in an email.
#' @param actions Whether each row ends in its action in the dossier
#'   ("Open", "See in context"), which only the App can carry out.
#' @param lang Language.
#' @return A list of rows, each `list(chip = <text>, html = <HTML string>)`.
#' @keywords internal
#' @noRd
episodic_ov_related_rows <- function(m,
                                     link = function(text, cluster_id, scale) {
                                       as.character(episodic_ui_cluster_link(text, cluster_id, scale, lang = lang))
                                     },
                                     actions = TRUE,
                                     lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  ref <- function(id, scale = "outbreak") episodic_object_ref(id, scale, lang = lang)
  rows <- list()
  if (nrow(m$epidemics) == 0) {
    # Where epidemics are left out, there may well be one: say nothing.
    if (!episodic_single_institution()) {
      rows[[length(rows) + 1]] <- list(
        chip = episodic_tr("ov.context.epidemic", lang = lang),
        html = as.character(episodic_tr_taxon("ov.context.no_epidemic", pathogen = m$pathogen, lang = lang))
      )
    }
  } else {
    e <- m$epidemics[1, ]
    rows[[length(rows) + 1]] <- list(
      chip = episodic_tr("ov.context.epidemic", lang = lang),
      html = paste0(
        as.character(episodic_tr_html(
          "ov.context.during",
          html = list(ref = shiny::HTML(link(ref(e$cluster_id, "epidemic"), e$cluster_id, "epidemic"))),
          n = e$n_cases,
          from = episodic_ov_day(e$first_day, lang = lang),
          lang = lang
        )),
        if (actions) {
          paste0(" ", as.character(shiny::tags$a(
            href = "#",
            `data-episodic-epidemic` = e$cluster_id,
            episodic_tr("ov.context.open", lang = lang)
          )))
        }
      )
    )
  }
  linked <- m$linked
  if (nrow(linked) > 0) {
    for (i in seq_len(min(2, nrow(linked)))) {
      l <- linked[i, ]
      shown <- if (!is.na(l$suppressed_by)) l$suppressed_by else l$cluster_id
      rows[[length(rows) + 1]] <- list(
        chip = episodic_tr("ov.context.linked", lang = lang),
        html = paste0(
          as.character(episodic_tr_html(
            "ov.context.linked_text",
            part = l$shared_cases,
            n = m$n_cases,
            level = episodic_tr(paste0("level.", l$level), lang = lang),
            total = l$n_cases,
            range = episodic_tr(
              "ov.kpi.span",
              from = episodic_ov_day(l$first_day, lang = lang),
              to = episodic_ov_day(l$last_day, lang = lang),
              lang = lang
            ),
            html = list(ref = shiny::HTML(link(ref(shown), shown, "outbreak"))),
            lang = lang
          )),
          if (actions) {
            paste0(" ", as.character(shiny::tags$a(href = "#", `data-ov-tab-open` = "context", episodic_tr("ov.context.see", lang = lang))))
          }
        )
      )
    }
  } else {
    rows[[length(rows) + 1]] <- list(
      chip = episodic_tr("ov.context.linked", lang = lang),
      html = as.character(htmltools::htmlEscape(episodic_tr("ov.context.none", lang = lang)))
    )
  }
  earlier <- m$earlier
  if (!is.null(earlier) && nrow(earlier) > 0) {
    shown <- utils::head(earlier, 3)
    items <- vapply(seq_len(nrow(shown)), function(i) {
      v <- shown$verdict[i]
      parts <- c(
        link(ref(shown$cluster_id[i]), shown$cluster_id[i], "outbreak"),
        episodic_tr(
          "ov.context.earlier_ended",
          month = episodic_tr(paste0("date.month.", format(as.Date(shown$last_day[i]), "%m")), lang = lang),
          year = format(as.Date(shown$last_day[i]), "%Y"),
          lang = lang
        ),
        if (!is.na(v)) episodic_verdict_label(v, m$level, lang = lang)
      )
      parts[-1] <- htmltools::htmlEscape(parts[-1])
      paste(parts, collapse = " \u00b7 ")
    }, character(1))
    more <- nrow(earlier) - nrow(shown)
    list_text <- paste(
      c(items, if (more > 0) htmltools::htmlEscape(episodic_tr("ov.context.earlier_more", n = more, lang = lang))),
      collapse = "; "
    )
    rows[[length(rows) + 1]] <- list(
      chip = episodic_tr("ov.context.earlier", lang = lang),
      # No link to In context: its window starts weeks before this
      # outbreak, and an earlier one at the same place can be years back.
      html = as.character(episodic_tr_html(
        if (nrow(earlier) == 1) "ov.context.earlier_text_one" else "ov.context.earlier_text",
        n = nrow(earlier),
        html = list(pathogen = episodic_ui_italicise_taxon(m$pathogen, lang = lang), list = shiny::HTML(list_text)),
        lang = lang
      ))
    )
  }
  rows
}

#' @keywords internal
#' @noRd
episodic_ui_ov_related <- function(m, lang) {
  rows <- episodic_ov_related_rows(m, lang = lang)
  shiny::tags$div(
    class = "episodic-ov-card episodic-ov-evidence-card",
    shiny::tags$div(
      class = "episodic-ov-card-title-row",
      shiny::tags$strong(episodic_tr("ov.context.title", lang = lang)),
      shiny::tags$span(class = "episodic-ov-card-aside", episodic_tr("ov.context.sub", lang = lang))
    ),
    shiny::tags$div(
      class = "episodic-ov-related",
      lapply(rows, function(r) {
        shiny::tags$div(
          class = "episodic-ov-related-row",
          shiny::tags$span(class = "episodic-ov-chip episodic-ov-chip-grey", r$chip),
          shiny::tags$span(shiny::HTML(r$html))
        )
      })
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_ov_unavailable <- function(m, lang) {
  items <- c(
    if (is.na(m$expected)) episodic_tr("ov.na.expected", lang = lang),
    if (!isTRUE(m$has_denominator)) episodic_tr("ov.na.positivity", lang = lang),
    if (is.null(m$scope)) episodic_tr("ov.na.scope", lang = lang),
    if (!is.null(m$earlier) && nrow(m$earlier) == 0) episodic_tr("ov.na.earlier", lang = lang)
  )
  if (length(items) == 0) {
    return(NULL)
  }
  shiny::tags$div(
    class = "episodic-ov-unavailable",
    shiny::tags$strong(episodic_tr("ov.na.title", lang = lang)),
    lapply(seq_along(items), function(i) {
      shiny::tagList(
        if (i > 1) shiny::tags$span(class = "episodic-ov-faint", "\u00b7"),
        shiny::tags$span(items[i])
      )
    })
  )
}

# -- In context tab ---------------------------------------------------------------

#' @keywords internal
#' @noRd
episodic_ui_ov_context <- function(m, lang) {
  history <- if (nrow(m$history) > 0) {
    shiny::tags$div(
      class = "episodic-ov-card",
      shiny::tags$div(
        class = "episodic-ov-card-title-row",
        shiny::tags$strong(
          class = "episodic-ov-card-title",
          episodic_tr("ov.hist.title", place = episodic_ov_history_place(m, lang), lang = lang)
        ),
        shiny::tags$span(class = "episodic-ov-card-sub", episodic_tr("ov.hist.sub", lang = lang))
      ),
      shiny::tags$div(class = "episodic-ov-facts", `data-ov-facts` = ""),
      shiny::tags$div(class = "episodic-ov-history", `data-ov-chart` = "history"),
      shiny::tags$div(
        class = "episodic-ov-legend episodic-ov-legend-start",
        shiny::tags$span(shiny::tags$i(class = "episodic-ov-swatch episodic-ov-fill-primary"), episodic_ov_taxon(m$pathogen, lang = lang)),
        shiny::tags$span(shiny::tags$i(class = "episodic-ov-swatch episodic-ov-fill-other"), episodic_tr("ov.hist.other", lang = lang))
      )
    )
  }
  shiny::tagList(
    history,
    shiny::tags$div(
      class = "episodic-ov-card",
      shiny::tags$div(
        class = "episodic-ov-card-title-row",
        shiny::tags$strong(
          class = "episodic-ov-card-title",
          episodic_tr_taxon("ov.lanes.title", pathogen = m$pathogen, lang = lang)
        ),
        shiny::tags$span(class = "episodic-ov-card-sub", episodic_tr("ov.lanes.sub", lang = lang))
      ),
      episodic_ui_ov_scope_controls(m, lang, "ov.lanes.same"),
      shiny::tags$div(class = "episodic-ov-lanes", `data-ov-chart` = "lanes"),
      shiny::tags$div(class = "episodic-ov-card-note", `data-ov-note` = "lanes")
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ov_history_place <- function(m, lang) {
  if (m$level %in% c("pathogen_ward", "pathogen_institution") && !is.na(m$institution_name)) {
    m$institution_name
  } else {
    episodic_tr("ov.scope.area", area = if (is.null(m$scope)) m$region_code else m$scope$area_code, lang = lang)
  }
}

# -- What the browser draws ---------------------------------------------------------

#' The values the browser draws the charts from, as JSON
#' @keywords internal
#' @noRd
episodic_ov_chart_json <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  scope <- m$scope
  sc <- if (!is.null(scope)) scope$cases else NULL
  own_cases <- data.frame(
    d = as.character(m$cases$sample_date),
    s = ifelse(m$cases$sex %in% c("M", "F"), m$cases$sex, "U"),
    a = suppressWarnings(as.integer(m$cases$age)),
    stringsAsFactors = FALSE
  )
  cases <- if (!is.null(sc)) {
    data.frame(
      d = as.character(sc$sample_date),
      s = ifelse(sc$sex %in% c("M", "F"), sc$sex, "U"),
      a = suppressWarnings(as.integer(sc$age)),
      w = as.integer(sc$in_ward),
      i = as.integer(sc$in_institution),
      r = as.integer(sc$in_area),
      self = as.integer(sc$self),
      o = sc$other,
      x = as.integer(sc$wider),
      p = ifelse(is.na(sc$institution_name), "", sc$institution_name),
      stringsAsFactors = FALSE
    )
  } else {
    n <- nrow(own_cases)
    own_cases$w <- rep(1L, n)
    own_cases$i <- rep(1L, n)
    own_cases$r <- rep(1L, n)
    own_cases$self <- rep(1L, n)
    own_cases$o <- rep(NA_integer_, n)
    own_cases$x <- rep(0L, n)
    own_cases$p <- rep("", n)
    own_cases
  }
  # I(): kept an array when a case is in one cluster only, which
  # auto_unbox would otherwise write as a bare number.
  cases$m <- if (!is.null(sc)) lapply(sc$member, function(x) I(as.integer(x))) else rep(list(integer(0)), nrow(cases))
  clusters <- if (!is.null(scope) && nrow(scope$clusters) > 0) {
    cl <- scope$clusters
    # A regional signal an outbreak is shown under is an epidemic, and is
    # named and opened as one.
    under_scale <- cl$suppressed_by_scale
    under_scale[is.na(under_scale)] <- "outbreak"
    data.frame(
      id = cl$cluster_id,
      ref = vapply(seq_len(nrow(cl)), function(i) episodic_object_ref(cl$cluster_id[i], cl$scale[i], lang = lang), character(1)),
      under = ifelse(is.na(cl$suppressed_by), NA_character_, vapply(
        seq_len(nrow(cl)),
        function(i) {
          if (is.na(cl$suppressed_by[i])) "" else episodic_object_ref(cl$suppressed_by[i], under_scale[i], lang = lang)
        },
        character(1)
      )),
      underId = cl$suppressed_by,
      underEpidemic = as.integer(under_scale == "epidemic"),
      depth = cl$depth,
      level = vapply(cl$level, function(l) episodic_tr(paste0("level.", l), lang = lang), character(1)),
      place = ifelse(
        !is.na(cl$institution_name),
        ifelse(!is.na(cl$ward), paste0(cl$institution_name, ", ", cl$ward), cl$institution_name),
        ifelse(is.na(cl$region_code), "", cl$region_code)
      ),
      n = cl$n_cases,
      from = cl$first_day,
      to = cl$last_day,
      epidemic = as.integer(cl$scale == "epidemic"),
      stringsAsFactors = FALSE
    )
  } else {
    NULL
  }
  det <- m$detections
  levels <- c("pathogen_ward", "pathogen_institution", "pathogen_area", "pathogen_province", "pathogen_region")
  months <- vapply(sprintf("%02d", 1:12), function(mm) episodic_tr(paste0("date.month.", mm), lang = lang), character(1))
  jsonlite::toJSON(
    list(
      id = m$id,
      ref = m$ref,
      pathogen = episodic_pathogen_display_name(m$pathogen, lang = lang),
      # Escaped by the helper, with the taxon in italics: the script puts
      # it in as markup wherever a sentence names the pathogen.
      pathogenHtml = episodic_ui_italicise_taxon(m$pathogen, lang = lang),
      place = m$place,
      historyPlace = episodic_ov_history_place(m, lang),
      depth = match(m$level, levels),
      levelLabel = episodic_tr(paste0("level.", m$level), lang = lang),
      first = format(m$first_day),
      last = format(m$last_day),
      asof = format(m$asof),
      scoped = !is.null(scope),
      expected = if (is.na(m$expected)) NULL else episodic_ov_num(m$expected, lang = lang),
      incomplete = if (is.na(m$incomplete_days)) 0L else m$incomplete_days,
      nowcast = episodic_ov_nowcast(m, lang = lang),
      ownScope = episodic_ov_scopes(m, lang)$selected,
      caseFree = m$case_free$since,
      cases = cases,
      clusters = clusters,
      detections = if (nrow(det) > 0) {
        data.frame(d = det$run_date, k = det$detector, n = det$n_cases, stringsAsFactors = FALSE)
      } else {
        NULL
      },
      history = if (nrow(m$history) > 0) episodic_ov_history_tips(m, lang),
      historyAxis = if (nrow(m$history) > 0) episodic_ui_axis_breaks(max(m$history$n_pathogen + m$history$n_other)),
      scopes = episodic_ov_scopes(m, lang)$options,
      months = unname(months),
      dayMonth = episodic_tr("ov.date.day_month", lang = lang),
      decimal = episodic_tr("misc.decimal.mark", lang = lang),
      detectorNames = as.list(stats::setNames(
        episodic_detector_label(episodic_detectors, lang = lang),
        episodic_detectors
      )),
      t = episodic_ov_js_strings(lang)
    ),
    auto_unbox = TRUE,
    na = "null",
    null = "null",
    dataframe = "rows"
  )
}

#' The five years at the outbreak's place, each month with its tooltip
#'
#' @return `m$history` with a column `tip`.
#' @keywords internal
#' @noRd
episodic_ov_history_tips <- function(m, lang) {
  h <- m$history
  d <- as.Date(h$month_start)
  short <- episodic_ov_short_name(m$pathogen, lang = lang)
  # The month the data run up to, unless they reach its last day.
  asof <- as.Date(m$asof)
  h$partial <- !is.na(asof) & d == episodic_view_month_start(asof) &
    format(asof + 1L, "%m") == format(asof, "%m")
  h$tip <- vapply(seq_len(nrow(h)), function(i) {
    episodic_ui_chart_tip(
      paste(episodic_tr(paste0("date.month.", format(d[i], "%m")), lang = lang), format(d[i], "%Y")),
      sprintf("%s: %s", short, episodic_format_number(h$n_pathogen[i], lang = lang)),
      episodic_tr("ov.hist.tip_other", n = episodic_format_number(h$n_other[i], lang = lang), lang = lang),
      if (h$partial[i]) episodic_tr("ov.hist.tip_partial", date = episodic_ov_day(asof, lang = lang), lang = lang)
    )
  }, character(1))
  h
}

#' The words the browser writes into the charts
#' @keywords internal
#' @noRd
episodic_ov_js_strings <- function(lang) {
  keys <- c(
    "ov.curve.this", "ov.curve.male", "ov.curve.female", "ov.curve.sex_unknown",
    "ov.curve.wider", "ov.curve.only_this", "ov.curve.no_outbreak", "ov.curve.other",
    "ov.curve.detection", "ov.curve.delay", "ov.curve.days_with", "ov.curve.days_free", "ov.curve.day_with", "ov.curve.day_free",
    "ov.curve.note_alone", "ov.curve.note_more", "ov.curve.expected", "ov.curve.hover",
    "ov.curve.tip_other", "ov.curve.tip_none", "ov.curve.tip_wider",
    "ov.headline.aged_one", "ov.track.tip_case", "ov.track.tip_cases", "ov.track.tip_run", "ov.track.tip_runs", "ov.track.tip_span",
    "ov.curve.fired", "ov.curve.weeks", "ov.curve.no_scope",
    "ov.curve.nowcast", "ov.curve.tip_nowcast",
    "ov.lanes.above", "ov.lanes.in_none", "ov.lanes.none_group", "ov.lanes.this",
    "ov.lanes.open", "ov.lanes.under", "ov.lanes.no_dossier", "ov.lanes.k_of_n",
    "ov.lanes.note", "ov.lanes.window", "ov.lanes.cases", "ov.lanes.alone",
    "ov.hist.fact_before", "ov.hist.fact_before_sub", "ov.hist.fact_this",
    "ov.hist.fact_this_sub", "ov.hist.fact_alone", "ov.hist.fact_alone_sub",
    "ov.hist.fact_others", "ov.hist.fact_others_sub", "ov.hist.aria"
  )
  stats::setNames(
    as.list(vapply(keys, function(k) episodic_tr(k, lang = lang), character(1))),
    sub("^ov\\.", "", keys)
  )
}
