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

# Which detectors there are, what a reader calls each of them, and the
# modal that explains them. The stored names (`episodic_detection.detector`
# and the configuration's own section names) are identifiers: they reach a
# screen, a report or an email only through `episodic_detector_label()`.

#' The detectors, in the order a reader is shown them
#'
#' @return A list of lists: `detector` (the stored name), `label` (the name
#'   shown, `NULL` where it is a word and so translated) and `type` (the
#'   `detectors.type.*` key suffix).
#' @keywords internal
#' @noRd
episodic_detector_register <- function() {
  list(
    list(detector = "farrington", label = "Farrington", type = "baseline"),
    list(detector = "cusum", label = "CUSUM", type = "baseline"),
    list(detector = "same_place", label = NULL, type = "rule"),
    list(detector = "rare_trigger", label = NULL, type = "rule"),
    list(detector = "mem", label = "MEM", type = "seasonal")
  )
}

#' The name a reader sees for a detector
#'
#' A method known by its author or its acronym keeps that name in every
#' language; the two rules are named in words, which are translated. A
#' name that is no detector of this version (a database written by a
#' later one) is returned as it was stored: it names something, and a
#' blank would not.
#'
#' @param detectors A character vector of stored detector names.
#' @param lang Session language.
#' @return A character vector the length of `detectors`, not escaped.
#' @keywords internal
#' @noRd
episodic_detector_label <- function(detectors,
                                    lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  labels <- vapply(
    episodic_detector_register(),
    function(d) d$label %||% episodic_tr(paste0("detectors.", d$detector), lang = lang),
    character(1)
  )
  names(labels) <- vapply(episodic_detector_register(), `[[`, character(1), "detector")
  known <- detectors %in% names(labels)
  out <- as.character(detectors)
  out[known] <- unname(labels[out[known]])
  out
}

#' Join a list the way a sentence does: "A and B", "A, B, and C"
#'
#' The separator before the last of three or more is a key of its own,
#' since English takes a comma there and most other languages do not.
#'
#' @param x A character vector.
#' @param lang Session language.
#' @return A single string, empty for an empty `x`.
#' @keywords internal
#' @noRd
episodic_list_phrase <- function(x, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  n <- length(x)
  if (n < 2) {
    return(paste(x, collapse = ""))
  }
  paste0(
    paste(x[-n], collapse = episodic_tr("misc.list_separator", lang = lang)),
    episodic_tr(
      if (n > 2) "misc.list_separator_last" else "misc.list_separator_and",
      lang = lang
    ),
    x[n]
  )
}

#' Name detectors in running text
#'
#' The names of detectors as the dashboard shows them, joined into one
#' phrase in the reader's language ("Farrington, CUSUM, and Same Place").
#' For a report template of your own (set via `EPISODIC_QUARTO_REPORT`), so
#' that it names detectors as the shipped report and the dashboard do.
#'
#' @param detectors A character vector of detector names as stored, e.g.
#'   `"farrington"` or `"same_place"`.
#' @param lang Language of the names: any code [episodic_app()]
#'   accepts. Defaults to the `EPISODIC_LANGUAGE` environment variable.
#' @return A single string, HTML-escaped, safe to pass to [shiny::HTML()].
#' @examples
#' episodic_ui_detector_names(c("farrington", "same_place"), lang = "en")
#' episodic_ui_detector_names(c("farrington", "cusum", "same_place"), lang = "nl")
#' @export
episodic_ui_detector_names <- function(detectors,
                                       lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  episodic_list_phrase(
    htmltools::htmlEscape(episodic_detector_label(detectors, lang = lang)),
    lang = lang
  )
}

#' Detector names as links that open the detectors modal
#'
#' Buttons rather than anchors, because they open a dialog and go nowhere;
#' `.episodic-detector-link` gives them the look of a link. The click is
#' handled in `episodic-nav.js`, by the `data-episodic-detector` attribute.
#'
#' @param detectors A character vector of stored detector names.
#' @param lang Session language.
#' @return A single HTML string, joined as `episodic_ui_detector_names()`
#'   joins them, for a translated sentence passed to [shiny::HTML()].
#' @keywords internal
#' @noRd
episodic_ui_detector_links <- function(detectors,
                                       lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  links <- sprintf(
    paste0(
      '<button type="button" class="episodic-detector-link" ',
      'data-episodic-detector="%s" aria-haspopup="dialog">%s</button>'
    ),
    htmltools::htmlEscape(detectors, attribute = TRUE),
    htmltools::htmlEscape(episodic_detector_label(detectors, lang = lang))
  )
  episodic_list_phrase(links, lang = lang)
}

#' MEM as a link in a sentence that names it
#'
#' Sentences on seasons write "MEM" in full in every language, being the
#' name of the method. The first one in `text` becomes the link that
#' `episodic_ui_detector_links()` makes.
#'
#' @param text A single string, plain or marked with [shiny::HTML()], or
#'   anything else, which is returned as it is.
#' @param lang Session language.
#' @return HTML, with `text` escaped where it was plain.
#' @keywords internal
#' @noRd
episodic_ui_mem_link <- function(text, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (!is.character(text) || length(text) != 1) {
    return(text)
  }
  html <- if (inherits(text, "html")) as.character(text) else htmltools::htmlEscape(text)
  shiny::HTML(sub("MEM", episodic_ui_detector_links("mem", lang = lang), html, fixed = TRUE))
}

#' The settings that make Farrington the improved method
#'
#' Noufaily and colleagues (2013), as `surveillance::farringtonFlexible()`
#' documents them. The years of reference (`b`) and the significance level
#' (`alpha`) are choices within either method and so are not among them.
#'
#' @return A named list, by the configuration's own keys.
#' @keywords internal
#' @noRd
episodic_farrington_improved_settings <- function() {
  list(
    noPeriods = 10,
    thresholdMethod = "nbPlugin",
    pThresholdTrend = 1,
    weightsThreshold = 2.58,
    pastWeeksNotIncluded = 26,
    reweight = TRUE,
    trend = TRUE
  )
}

#' Which settings keep Farrington from being the improved method
#'
#' @param config The resolved configuration; uses `config$farrington`.
#' @return A character vector of configuration keys whose value differs
#'   from the improved method's, empty when it is the improved method.
#' @keywords internal
#' @noRd
episodic_farrington_improved_diff <- function(config) {
  improved <- episodic_farrington_improved_settings()
  same <- vapply(
    names(improved),
    function(key) isTRUE(all.equal(config$farrington[[key]], improved[[key]])),
    logical(1)
  )
  names(improved)[!same]
}

#' How large this detector's detection must be to open a dossier
#'
#' `config$effect_size_floor` stands between a detector that fires and a
#' new outbreak or epidemic (`episodic_reconcile_clears_floor()`), and it
#' weighs only the figures a detector records: Farrington an expected
#' number and a threshold, CUSUM an expected number, Same Place an expected
#' number where the place's history gives one, and Rare neither. MEM is not
#' held to it.
#'
#' @param detector A stored detector name.
#' @param config The resolved configuration.
#' @param lang Session language.
#' @return A sentence, or `NULL` where nothing stands in between.
#' @keywords internal
#' @noRd
episodic_ui_detector_floor <- function(detector,
                                       config,
                                       lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  excess <- config$effect_size_floor$min_excess_over_upperbound %||% NA
  ratio <- config$effect_size_floor$min_ratio_observed_expected %||% NA
  cases <- if (!is.na(excess)) {
    episodic_count_phrase(excess, tr("unit.case"), tr("unit.cases"), lang = lang)
  }
  times <- if (!is.na(ratio)) {
    episodic_format_number(ratio, digits = 3, lang = lang)
  }
  above_expected <- if (!is.null(times)) tr("detectors.floor_ratio", ratio = times)
  conditions <- switch(detector,
    farrington = c(
      if (!is.null(cases)) tr("detectors.floor_excess", cases = cases),
      above_expected
    ),
    cusum = above_expected,
    same_place = {
      measured <- identical(config$same_place$expected$method, "catchment_share")
      if (measured && !is.null(times)) {
        return(tr("detectors.floor_same_place", ratio = times))
      }
    }
  )
  if (length(conditions) == 0) {
    return(NULL)
  }
  tr("detectors.floor", conditions = episodic_list_phrase(conditions, lang = lang))
}

#' When a detector fires, in this instance's own settings
#'
#' @param detector A stored detector name.
#' @param config The resolved configuration.
#' @param lang Session language.
#' @return A character vector of HTML sentences.
#' @keywords internal
#' @noRd
episodic_ui_detector_fires <- function(detector,
                                       config,
                                       lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  num <- function(x) episodic_format_number(x, digits = 3, lang = lang)
  count <- function(n, one, many) {
    episodic_count_phrase(n, tr(one), tr(many), lang = lang)
  }
  cases <- function(n) count(n, "unit.case", "unit.cases")
  days <- function(n) count(n, "unit.day", "unit.days")
  weeks <- function(n) count(n, "unit.week", "unit.weeks")
  levels <- function(x) {
    episodic_list_phrase(
      vapply(unlist(x), function(l) tr(paste0("level.", l)), character(1)),
      lang = lang
    )
  }
  taxa <- function(x) episodic_ui_italicise_taxon(x, lang = lang)

  # Both hold back alarms of Farrington and CUSUM, and neither is on by
  # default, so each is said only where it is.
  band <- config$mem$in_season_expectation %||% "none"
  in_season <- if (
    !identical(band, "none") && episodic_detector_enabled(config, "mem")
  ) {
    tr(
      "detectors.fires.in_season",
      band = tr(paste0("pathogen.intensity.", band))
    )
  }

  switch(detector,
    farrington = {
      settings <- config$farrington
      limit <- unlist(settings$limit54)
      shared <- unlist(settings$require_cusum_levels)
      c(
        tr(
          "detectors.fires.farrington",
          alpha = num(100 * settings$alpha),
          cases = cases(limit[1]),
          weeks = weeks(limit[2]),
          history = weeks((settings$b + 1) * 52)
        ),
        if (length(shared) > 0) {
          tr("detectors.fires.farrington_cusum", levels = levels(shared))
        },
        in_season
      )
    },
    cusum = {
      settings <- config$cusum
      c(
        tr(
          "detectors.fires.cusum",
          shift = num(settings$shift),
          window = weeks(settings$window_weeks),
          threshold = num(settings$threshold),
          history = weeks(settings$min_history_weeks)
        ),
        in_season,
        tr("detectors.levels", levels = levels(settings$levels))
      )
    },
    same_place = {
      settings <- config$same_place
      rules <- lapply(names(settings$overrides), function(pathogen) {
        rule <- settings$overrides[[pathogen]]
        if (
          rule$n_cases == settings$default_n_cases &&
            rule$k_days == settings$default_k_days
        ) {
          return(NULL)
        }
        sprintf(
          "%s (%s, %s)",
          taxa(pathogen), cases(rule$n_cases), days(rule$k_days)
        )
      })
      rules <- unlist(rules)
      c(
        tr(
          "detectors.fires.same_place",
          cases = cases(settings$default_n_cases),
          days = days(settings$default_k_days)
        ),
        if (length(rules) > 0) {
          tr(
            "detectors.fires.same_place_rules",
            rules = episodic_list_phrase(rules, lang = lang)
          )
        },
        if (identical(settings$expected$method, "catchment_share")) {
          tr("detectors.fires.same_place_expected")
        }
      )
    },
    rare_trigger = {
      settings <- config$rare_trigger
      listed <- unlist(settings$pathogens)
      tr(
        "detectors.fires.rare_trigger",
        cases = cases(settings$min_cases),
        pathogens = if (length(listed) == 0) {
          tr("misc.none")
        } else {
          episodic_list_phrase(taxa(listed), lang = lang)
        }
      )
    },
    mem = {
      settings <- config$mem
      c(
        tr("detectors.fires.mem", seasons = num(settings$min_seasons)),
        tr("detectors.levels", levels = levels(settings$levels))
      )
    },
    stop("No such detector: ", detector, call. = FALSE)
  )
}

#' One detector in the detectors modal
#'
#' @param entry One element of `episodic_detector_register()`.
#' @param config The resolved configuration, or `NULL` when it could not
#'   be read: the explanation still holds, and nothing is said about
#'   settings.
#' @param selected Whether this is the detector that was clicked.
#' @param lang Session language.
#' @return A `shiny::tags$section`.
#' @keywords internal
#' @noRd
episodic_ui_detector_entry <- function(entry,
                                       config,
                                       selected = FALSE,
                                       lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  detector <- entry$detector
  enabled <- is.null(config) || episodic_detector_enabled(config, detector)
  shiny::tags$section(
    class = "episodic-detector-entry",
    `data-episodic-detector-entry` = detector,
    # Read by the stylesheet for the highlight and by episodic-nav.js to
    # scroll there, the way the rail marks its current row.
    `aria-current` = if (selected) "true",
    shiny::tags$h3(
      class = "episodic-detector-entry-name",
      episodic_detector_label(detector, lang = lang),
      shiny::tags$span(
        class = "episodic-detector-entry-type",
        episodic_tr(paste0("detectors.type.", entry$type), lang = lang)
      )
    ),
    if (!enabled) {
      shiny::tags$p(
        class = "episodic-severity-warn",
        episodic_tr("detectors.off", lang = lang)
      )
    },
    shiny::tags$p(shiny::HTML(episodic_tr(
      paste0("detectors.about.", detector),
      lang = lang
    ))),
    if (!is.null(config) && identical(detector, "farrington")) {
      differs <- episodic_farrington_improved_diff(config)
      shiny::tags$p(
        class = "episodic-detector-entry-variant",
        if (length(differs) == 0) {
          episodic_tr("detectors.farrington.improved", lang = lang)
        } else {
          episodic_tr(
            "detectors.farrington.not_improved",
            settings = episodic_list_phrase(differs, lang = lang),
            lang = lang
          )
        }
      )
    },
    if (!is.null(config)) {
      shiny::tagList(
        shiny::tags$div(
          class = "episodic-run-modal-heading",
          episodic_tr("detectors.modal.fires", lang = lang)
        ),
        shiny::tags$p(shiny::HTML(paste(
          c(
            episodic_ui_detector_fires(detector, config, lang = lang),
            episodic_ui_detector_floor(detector, config, lang = lang)
          ),
          collapse = " "
        )))
      )
    }
  )
}

#' The modal that explains every detector
#'
#' Opened by any detector's name in the dashboard. All detectors are in
#' it, so that one can be read against the others, and the one that was
#' clicked is marked and scrolled to.
#'
#' Shiny shows one modal at a time. A name clicked in a run's own modal
#' therefore replaces that modal, and `run_id` gives the reader the way
#' back to it.
#'
#' @param config The resolved configuration, or the error that resolving
#'   it raised.
#' @param selected The stored name of the detector that was clicked.
#' @param run_id The run whose modal the name was clicked in, or `NULL`.
#' @param lang Session language.
#' @return A `shiny::modalDialog`.
#' @keywords internal
#' @noRd
episodic_ui_detectors_modal <- function(config,
                                        selected = NULL,
                                        run_id = NULL,
                                        lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  unread <- if (inherits(config, "error")) conditionMessage(config)
  if (!is.null(unread)) {
    config <- NULL
  }
  shiny::modalDialog(
    title = episodic_tr("detectors.modal.title", lang = lang),
    easyClose = TRUE,
    size = "l",
    footer = shiny::tagList(
      if (!is.null(run_id)) {
        shiny::tags$button(
          class = "episodic-btn",
          type = "button",
          onclick = sprintf(
            "Shiny.setInputValue('activity_run_detail', %d, {priority: 'event'})",
            as.integer(run_id)
          ),
          episodic_tr("detectors.modal.back_to_run", id = run_id, lang = lang)
        )
      },
      shiny::tags$button(
        class = "episodic-btn",
        type = "button",
        `data-bs-dismiss` = "modal",
        episodic_tr("misc.close", lang = lang)
      )
    ),
    shiny::tags$p(
      class = "episodic-panel-note",
      episodic_tr("detectors.modal.note", lang = lang)
    ),
    if (!is.null(unread)) {
      shiny::tags$p(
        class = "episodic-severity-danger",
        episodic_tr("detectors.modal.no_config", error = unread, lang = lang)
      )
    },
    lapply(episodic_detector_register(), function(entry) {
      episodic_ui_detector_entry(
        entry,
        config,
        selected = identical(entry$detector, selected),
        lang = lang
      )
    })
  )
}
