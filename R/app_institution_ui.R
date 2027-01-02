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

# The Institutions screen's three panes, drawn from `episodic_in_model()`
# in the classes of the Outbreaks and Epidemics screens. Its charts are
# small and fixed in shape, so they are drawn here as SVG scaled by their
# viewBox; `episodic-institution.js` handles the rail's order, filter and
# search, the tabs and the period, none of which costs a round trip but
# the period.

# -- Small helpers -------------------------------------------------------------

#' One translated sentence for many rows
#'
#' The sentence is translated once with markers in its placeholders, and
#' the values are pasted into the pieces between them as vectors: a rail
#' of hundreds of institutions would otherwise translate the same
#' sentence hundreds of times.
#'
#' @param key Translation key.
#' @param ... Named vectors of plain text, one per placeholder, all of
#'   the same length.
#' @param lang Session language.
#' @return A character vector, one sentence per row, not escaped.
#' @keywords internal
#' @noRd
episodic_in_tr_vec <- function(key, ..., lang) {
  values <- list(...)
  markers <- stats::setNames(sprintf("\u0001%d\u0001", seq_along(values)), names(values))
  template <- do.call(episodic_tr, c(list(key), as.list(markers), list(lang = lang)))
  at <- vapply(markers, function(mk) regexpr(mk, template, fixed = TRUE)[1], integer(1))
  present <- names(values)[at > 0]
  present <- present[order(at[present])]
  out <- character(length(values[[1]]))
  rest <- template
  for (name in present) {
    piece <- strsplit(rest, markers[[name]], fixed = TRUE)[[1]]
    out <- paste0(out, piece[1], values[[name]])
    rest <- if (length(piece) > 1) paste(piece[-1], collapse = markers[[name]]) else ""
  }
  paste0(out, rest)
}

#' Text escaped for HTML
#' @keywords internal
#' @noRd
episodic_in_esc <- function(x) {
  htmltools::htmlEscape(x)
}

#' A row of small bars, one per value
#'
#' @param tip The tooltip (`episodic_ui_chart_tip()`), or `NULL` for none.
#' @keywords internal
#' @noRd
episodic_ui_in_spark <- function(values, w = 60, h = 16, tip = NULL) {
  values <- as.numeric(values)
  if (length(values) == 0) {
    return(NULL)
  }
  top <- max(values, 1)
  bw <- w / length(values)
  rects <- vapply(seq_along(values), function(i) {
    bh <- max(1.5, values[i] / top * h)
    sprintf(
      '<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="1"/>',
      (i - 1) * bw + 0.5, h - bh, max(0.5, bw - 1.5), bh
    )
  }, character(1))
  shiny::HTML(sprintf(
    '<svg class="episodic-in-spark" width="%d" height="%d" viewBox="0 0 %d %d" aria-hidden="true"%s>%s</svg>',
    w, h, w, h,
    if (is.null(tip)) "" else sprintf(' data-episodic-tip="%s"', htmltools::htmlEscape(tip, attribute = TRUE)),
    paste(rects, collapse = "")
  ))
}

#' The tooltip of a rail's small bars: what they count, and the counts
#'
#' @param key The heading's key, which names what is counted and over
#'   which period.
#' @keywords internal
#' @noRd
episodic_ui_spark_tip <- function(values, key, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  episodic_ui_chart_tip(
    episodic_tr(key, lang = lang),
    paste(episodic_format_number(as.numeric(values), lang = lang), collapse = ", ")
  )
}

#' The colour an outbreak is drawn in: open, its verdict, or none
#' @keywords internal
#' @noRd
episodic_ui_in_colour <- function(verdict, is_open) {
  pal <- episodic_palette()
  if (isTRUE(is_open)) {
    return(pal$primary)
  }
  if (is.na(verdict)) {
    return(pal$backdrop_other_pathogens)
  }
  episodic_ui_verdict_colour(verdict)
}

#' The colours of many outbreaks, the palette read once
#' @keywords internal
#' @noRd
episodic_ui_in_colours <- function(verdict, is_open) {
  key <- ifelse(is_open, "open", ifelse(is.na(verdict), "none", verdict))
  first <- !duplicated(key)
  colours <- stats::setNames(
    vapply(which(first), function(i) episodic_ui_in_colour(verdict[i], is_open[i]), character(1)),
    key[first]
  )
  unname(colours[key])
}

#' What an outbreak's dot says: open, its verdict, or not assessed
#' @keywords internal
#' @noRd
episodic_ui_in_status <- function(verdict, is_open, level, lang) {
  if (isTRUE(is_open)) {
    return(episodic_tr("in.status.open", lang = lang))
  }
  if (is.na(verdict)) {
    return(episodic_tr("in.status.not_assessed", lang = lang))
  }
  episodic_verdict_label(verdict, level = level, lang = lang)
}

#' A taxon in SVG text: the HTML italics as an italic tspan
#' @keywords internal
#' @noRd
episodic_ui_in_svg_taxon <- function(name, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  html <- episodic_ui_italicise_taxon(episodic_ov_short_name(name, lang = lang), lang = lang)
  html <- gsub("<i>", '<tspan font-style="italic">', html, fixed = TRUE)
  gsub("</i>", "</tspan>", html, fixed = TRUE)
}

#' An outbreak's period, "15 to 19 Dec 2026"
#' @keywords internal
#' @noRd
episodic_ui_in_span <- function(first, last, lang) {
  episodic_ui_in_spans(first, last, lang)
}

#' The periods of many outbreaks, each date formatted once
#' @keywords internal
#' @noRd
episodic_ui_in_spans <- function(first, last, lang) {
  if (length(first) == 0) {
    return(character(0))
  }
  first <- as.Date(first)
  last <- as.Date(last)
  days <- unique(c(first, last))
  label <- stats::setNames(vapply(days, function(d) episodic_ov_day(d, lang = lang), character(1)), format(days))
  out <- episodic_in_tr_vec(
    "in.span",
    from = unname(label[format(first)]),
    to = unname(label[format(last)]),
    year = format(last, "%Y"),
    lang = lang
  )
  # Across a year end, both years: "22 Dec to 5 Jan 2026" would read as
  # one December.
  across <- format(first, "%Y") != format(last, "%Y")
  if (any(across)) {
    out[across] <- episodic_in_tr_vec(
      "in.span_years",
      from = unname(label[format(first[across])]),
      year_from = format(first[across], "%Y"),
      to = unname(label[format(last[across])]),
      year = format(last[across], "%Y"),
      lang = lang
    )
  }
  out
}

#' "3 outbreaks", for many numbers at once
#' @keywords internal
#' @noRd
episodic_in_count_vec <- function(n, unit, lang) {
  one <- episodic_tr(paste0("unit.", unit), lang = lang)
  many <- episodic_tr(paste0("unit.", unit, "s"), lang = lang)
  paste(episodic_format_number(n, lang = lang), ifelse(n == 1, one, many))
}

#' What many outbreaks' dots say, each distinct status translated once
#' @keywords internal
#' @noRd
episodic_ui_in_statuses <- function(verdict, is_open, level, lang) {
  key <- paste(ifelse(is_open, "open", ifelse(is.na(verdict), "none", verdict)), level)
  first <- !duplicated(key)
  labels <- stats::setNames(
    vapply(which(first), function(i) episodic_ui_in_status(verdict[i], is_open[i], level[i], lang), character(1)),
    key[first]
  )
  unname(labels[key])
}

#' The year a period starts in, for "Since 2022"
#' @keywords internal
#' @noRd
episodic_ui_in_since <- function(since, lang) {
  if (is.na(since)) {
    return(episodic_tr("in.period.all_plain", lang = lang))
  }
  episodic_tr("in.period.all", year = format(since, "%Y"), lang = lang)
}

#' A key and its value, one line of a side-pane section
#' @keywords internal
#' @noRd
episodic_ui_in_kv <- function(rows) {
  lapply(names(rows), function(k) {
    shiny::tags$div(
      class = "episodic-in-kv",
      shiny::tags$span(class = "episodic-in-kv-key", k),
      shiny::tags$span(rows[[k]])
    )
  })
}

#' A section of the side pane, with its caption
#' @keywords internal
#' @noRd
episodic_ui_in_section <- function(caption, ..., aside = NULL) {
  shiny::tags$div(
    class = "episodic-in-section",
    shiny::tags$div(
      class = "episodic-in-section-head",
      shiny::tags$span(class = "episodic-ov-cap", caption),
      if (!is.null(aside)) shiny::tags$span(class = "episodic-ov-hint", aside)
    ),
    ...
  )
}

#' A card of the Overview tab
#' @keywords internal
#' @noRd
episodic_ui_in_card <- function(title, hint, ...) {
  shiny::tags$div(
    class = "episodic-ov-card episodic-ov-evidence-card",
    shiny::tags$div(
      class = "episodic-ov-card-head",
      shiny::tags$span(class = "episodic-ov-card-title", title),
      " ",
      shiny::tags$span(class = "episodic-ov-hint", hint)
    ),
    ...
  )
}

# -- Rail ----------------------------------------------------------------------

#' The Institutions screen's rail
#'
#' Grouped by kind of institution, the institutions with open outbreaks
#' first. Every active institution is listed: the find box and the
#' filter narrow it in the browser, so a rail of hundreds of general
#' practices is searched rather than paged.
#'
#' @param data `episodic_app_institutions()`'s result.
#' @param lang Session language.
#' @return A `shiny::tagList`.
#' @keywords internal
#' @noRd
episodic_ui_in_rail <- function(data, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  inst <- data$institutions
  since <- if (is.na(data$since)) "" else format(data$since, "%Y")
  types <- intersect(episodic_in_types, unique(inst$institution_type))
  badge <- episodic_in_esc(episodic_tr("in.rail.badge", lang = lang))
  # The rows as one string per row: a rail of hundreds of general
  # practices is built in one vectorised pass rather than tag by tag.
  rows_html <- function(rows) {
    if (nrow(rows) == 0) {
      return("")
    }
    year <- episodic_in_tr_vec("in.rail.year", n = episodic_format_number(rows$n_12m, lang = lang), lang = lang)
    since_text <- episodic_in_tr_vec(
      "in.rail.since",
      count = episodic_in_count_vec(rows$n_total, "outbreak", lang),
      year = rep(since, nrow(rows)),
      lang = lang
    )
    find <- tolower(paste(rows$display_name, ifelse(is.na(rows$municipality), "", rows$municipality)))
    spark <- vapply(rows$spark, function(v) {
      as.character(episodic_ui_in_spark(v, tip = episodic_ui_spark_tip(v, "chart.tip.spark_months", lang = lang)))
    }, character(1))
    name <- episodic_in_esc(rows$display_name)
    paste0(
      '<div class="episodic-rail-item episodic-ov-row" role="link" tabindex="0" data-in-row="', rows$institution_id,
      '" data-in-name="', name,
      '" data-in-top="', format(rows$n_open * 1e6 + rows$n_12m * 1e3 + pmin(rows$n_total, 999), scientific = FALSE, trim = TRUE),
      '" data-in-open="', ifelse(rows$n_open > 0, "1", "0"),
      '" data-in-find="', episodic_in_esc(find),
      '"><div class="episodic-ov-row-body"><div class="episodic-ov-row-line"><span class="episodic-ov-score ',
      ifelse(rows$n_open > 0, "episodic-ov-score-high", "episodic-in-score-none"),
      '" title="', badge, '">', rows$n_open,
      '</span><span class="episodic-ov-row-place">', name,
      '</span><span class="episodic-ov-row-ref">', episodic_in_esc(year),
      '</span></div><div class="episodic-ov-row-line episodic-ov-row-sub"><span class="episodic-ov-row-n">',
      episodic_in_esc(since_text), "</span>", spark, "</div></div></div>",
      collapse = ""
    )
  }
  groups <- lapply(types, function(type) {
    rows <- inst[inst$institution_type == type, , drop = FALSE]
    rows <- rows[order(-rows$n_open, -rows$n_12m, -rows$n_total, rows$display_name), , drop = FALSE]
    label <- episodic_tr(paste0("in.group.", type), lang = lang)
    shiny::tags$div(
      class = "episodic-ov-group",
      `data-in-name` = label,
      `data-in-top` = format(sum(rows$n_open) * 1e6 + sum(rows$n_12m), scientific = FALSE),
      shiny::tags$div(
        class = "episodic-ov-group-head",
        shiny::tags$span(class = "episodic-ov-group-spacer"),
        shiny::tags$span(class = "episodic-ov-group-name", label),
        shiny::tags$span(class = "episodic-ov-hint", episodic_format_number(nrow(rows), lang = lang))
      ),
      shiny::tags$div(class = "episodic-ov-group-rows", shiny::HTML(rows_html(rows)))
    )
  })
  n_open <- sum(inst$n_open > 0)
  shiny::tagList(
    shiny::tags$div(
      class = "episodic-ov-rail-head",
      shiny::tags$div(
        class = "episodic-ov-rail-title",
        shiny::tags$span(class = "episodic-ov-cap", episodic_institutions_label(lang = lang)),
        shiny::tags$span(
          class = "episodic-ov-seg",
          role = "group",
          `data-in-seg` = "sort",
          shiny::tags$button(type = "button", `data-value` = "open", `aria-pressed` = "true", episodic_tr("in.rail.sort_open", lang = lang)),
          shiny::tags$button(type = "button", `data-value` = "az", `aria-pressed` = "false", episodic_tr("in.rail.sort_az", lang = lang))
        )
      ),
      shiny::tags$input(
        type = "search",
        id = "episodic-in-find",
        class = "episodic-in-find",
        placeholder = episodic_tr("in.rail.find", lang = lang),
        `aria-label` = episodic_tr("in.rail.find", lang = lang)
      ),
      shiny::tags$div(
        class = "episodic-ov-filters",
        shiny::tags$button(
          type = "button", class = "episodic-ov-chip episodic-ov-filter",
          `data-in-filter` = "all", `aria-pressed` = "true",
          episodic_tr("in.rail.all", n = episodic_format_number(nrow(inst), lang = lang), lang = lang)
        ),
        shiny::tags$button(
          type = "button", class = "episodic-ov-chip episodic-ov-filter",
          `data-in-filter` = "open", `aria-pressed` = "false",
          episodic_tr("in.rail.with_open", n = episodic_format_number(n_open, lang = lang), lang = lang)
        )
      )
    ),
    shiny::tags$div(
      class = "episodic-ov-rail-list",
      shiny::tags$div(class = "episodic-ov-rail-section episodic-ov-cap", episodic_tr("in.rail.badge", lang = lang)),
      if (nrow(inst) == 0) {
        shiny::tags$p(class = "episodic-panel-empty", episodic_tr("in.rail.empty", lang = lang))
      },
      shiny::tags$div(class = "episodic-in-rail-groups", groups)
    )
  )
}

# -- Main pane -----------------------------------------------------------------

#' The Institutions screen's main pane
#' @param m `episodic_in_model()`'s result.
#' @param lang Session language.
#' @keywords internal
#' @noRd
episodic_ui_in_main <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  inst <- m$institution
  shiny::tags$div(
    class = "episodic-ov-main episodic-in-main",
    `data-in-institution` = inst$institution_id,
    episodic_ui_in_header(m, lang),
    episodic_ui_in_headline(m, lang),
    episodic_ui_in_kpis(m, lang),
    shiny::tags$div(
      class = "episodic-ov-tabs",
      role = "tablist",
      lapply(c("overview", "outbreaks", "positives"), function(id) {
        shiny::tags$button(
          type = "button",
          role = "tab",
          `data-in-tab` = id,
          `aria-selected` = if (id == "overview") "true" else "false",
          if (id == "outbreaks") {
            episodic_tr("in.tab.outbreaks", n = episodic_format_number(nrow(m$outbreaks), lang = lang), lang = lang)
          } else {
            episodic_tr(paste0("in.tab.", id), lang = lang)
          }
        )
      })
    ),
    shiny::tags$div(
      class = "episodic-ov-tabpanel",
      `data-in-panel` = "overview",
      episodic_ui_in_timeline(m, lang),
      shiny::tags$div(
        class = "episodic-ov-evidence",
        episodic_ui_in_positives_card(m, lang),
        episodic_ui_in_peers_card(m, lang),
        episodic_ui_in_elsewhere_card(m, lang)
      ),
      episodic_ui_in_unavailable(m, lang)
    ),
    shiny::tags$div(
      class = "episodic-ov-tabpanel",
      `data-in-panel` = "outbreaks",
      hidden = NA,
      episodic_ui_in_outbreak_table(m, lang)
    ),
    shiny::tags$div(
      class = "episodic-ov-tabpanel",
      `data-in-panel` = "positives",
      hidden = NA,
      episodic_ui_in_positives_table(m, lang)
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_in_header <- function(m, lang) {
  inst <- m$institution
  meta <- c(
    episodic_tr(paste0("careline.", inst$care_line), lang = lang),
    if (!is.na(inst$municipality) && nzchar(inst$municipality)) inst$municipality,
    if (!is.na(inst$pc) && nzchar(inst$pc)) episodic_tr("in.meta.pc", pc = inst$pc, lang = lang),
    if (is.na(inst$n_beds)) {
      episodic_tr("in.meta.no_beds", lang = lang)
    } else {
      episodic_tr("in.meta.beds", n = episodic_format_number(inst$n_beds, lang = lang), lang = lang)
    }
  )
  meta[1] <- paste0(toupper(substr(meta[1], 1, 1)), substring(meta[1], 2))
  period <- m$period
  shiny::tags$div(
    class = "episodic-ov-header",
    shiny::tags$div(
      class = "episodic-ov-header-text",
      shiny::tags$div(
        class = "episodic-ov-title-row",
        shiny::tags$h1(class = "episodic-ov-title", inst$display_name),
        shiny::tags$span(
          class = "episodic-ov-chip episodic-ov-chip-level",
          episodic_tr(paste0("ov.insttype.", inst$institution_type), lang = lang)
        ),
        shiny::tags$span(
          class = "episodic-ov-chip episodic-ov-chip-level",
          episodic_tr("level.pathogen_institution", lang = lang)
        )
      ),
      shiny::tags$div(class = "episodic-ov-header-meta", paste(meta, collapse = " \u00b7 "))
    ),
    shiny::tags$div(
      class = "episodic-ov-header-actions episodic-in-period",
      shiny::tags$span(
        class = "episodic-ov-seg",
        role = "group",
        `aria-label` = episodic_tr("in.period.label", lang = lang),
        `data-in-seg` = "period",
        shiny::tags$button(
          type = "button", `data-value` = "12m",
          `aria-pressed` = if (period$kind == "12m") "true" else "false",
          episodic_tr("in.period.12m", lang = lang)
        ),
        shiny::tags$button(
          type = "button", `data-value` = "all",
          `aria-pressed` = if (period$kind == "all") "true" else "false",
          episodic_ui_in_since(m$since, lang)
        ),
        shiny::tags$button(
          type = "button", `data-value` = "custom",
          `aria-pressed` = if (period$kind == "custom") "true" else "false",
          episodic_tr("in.period.custom", lang = lang)
        )
      ),
      shiny::tags$div(
        class = "episodic-in-range",
        hidden = if (period$kind != "custom") NA,
        shiny::tags$input(
          type = "date", class = "episodic-in-range-from",
          value = if (!is.na(period$from)) format(period$from) else "",
          `aria-label` = episodic_tr("in.period.from", lang = lang)
        ),
        shiny::tags$input(
          type = "date", class = "episodic-in-range-to",
          value = format(period$to),
          `aria-label` = episodic_tr("in.period.to", lang = lang)
        ),
        shiny::tags$button(
          type = "button", class = "episodic-ov-chip episodic-ov-filter",
          `data-in-apply` = "1",
          episodic_tr("in.period.apply", lang = lang)
        )
      )
    )
  )
}

#' @keywords internal
#' @noRd
episodic_ui_in_headline <- function(m, lang) {
  h <- episodic_in_headline(m, lang)
  n_path <- length(unique(m$outbreaks$pathogen))
  sub <- c(
    episodic_tr("in.headline.auto", lang = lang),
    episodic_tr(
      "in.headline.sub_outbreaks",
      count = episodic_ov_count(nrow(m$outbreaks), "outbreak", lang = lang),
      pathogens = episodic_ov_count(n_path, "pathogen", lang = lang),
      lang = lang
    ),
    episodic_tr(
      "in.headline.sub_positives",
      count = episodic_ov_count(m$positives_years[1], "positive", lang = lang),
      before = episodic_format_number(m$positives_years[2], lang = lang),
      lang = lang
    )
  )
  shiny::tags$div(
    class = "episodic-ov-headline",
    shiny::tags$div(class = "episodic-ov-headline-text", h$open, if (!is.null(h$peers)) " ", h$peers),
    shiny::tags$div(class = "episodic-ov-headline-sub", paste(sub, collapse = " \u00b7 "))
  )
}

#' @keywords internal
#' @noRd
episodic_ui_in_kpis <- function(m, lang) {
  open <- m$open
  peers <- m$peers
  kind <- episodic_tr(paste0("in.type_plural.", m$institution$institution_type), lang = lang)
  closed <- m$outbreaks[!m$outbreaks$is_open, , drop = FALSE]
  big <- function(x) shiny::tags$div(class = "episodic-ov-kpi-big", x)
  sub <- function(...) shiny::tags$div(class = "episodic-ov-kpi-sub", ...)
  shiny::tags$div(
    class = "episodic-ov-kpis",
    episodic_ui_ov_kpi(
      episodic_tr("in.kpi.open", lang = lang),
      big(episodic_format_number(nrow(open), lang = lang)),
      sub(if (nrow(open) > 0) episodic_ui_cluster_links(open$cluster_id, "outbreak", lang = lang) else episodic_tr("in.kpi.open_none", lang = lang))
    ),
    episodic_ui_ov_kpi(
      episodic_tr("in.kpi.year", lang = lang),
      big(episodic_format_number(m$n_12m, lang = lang)),
      sub(if (nrow(peers) >= 3) {
        episodic_tr(
          "in.kpi.year_peers",
          kind = kind,
          median = episodic_format_number(stats::median(peers$n_12m), lang = lang),
          max = episodic_format_number(max(peers$n_12m), lang = lang),
          lang = lang
        )
      } else {
        episodic_tr("in.kpi.year_sub", lang = lang)
      })
    ),
    episodic_ui_ov_kpi(
      episodic_ui_in_since(m$since, lang),
      big(episodic_format_number(nrow(m$all_outbreaks), lang = lang)),
      sub(episodic_tr(
        "in.kpi.since_sub",
        pathogens = episodic_ov_count(length(unique(m$all_outbreaks$pathogen)), "pathogen", lang = lang),
        lang = lang
      ))
    ),
    episodic_ui_ov_kpi(
      episodic_tr("in.kpi.positives", lang = lang),
      big(episodic_format_number(m$positives_years[1], lang = lang)),
      sub(episodic_tr(
        "in.kpi.positives_sub",
        a = episodic_format_number(m$positives_years[2], lang = lang),
        b = episodic_format_number(m$positives_years[3], lang = lang),
        lang = lang
      ))
    ),
    episodic_ui_ov_kpi(
      episodic_tr("in.kpi.assessed", lang = lang),
      shiny::tags$div(
        class = "episodic-ov-kpi-big",
        episodic_format_number(sum(!is.na(closed$verdict)), lang = lang),
        shiny::tags$span(
          class = "episodic-in-kpi-of",
          episodic_tr("in.kpi.of", n = episodic_format_number(nrow(closed), lang = lang), lang = lang)
        )
      ),
      sub(episodic_tr("in.kpi.assessed_sub", lang = lang))
    )
  )
}

#' The outbreaks at the institution, one lane per pathogen
#' @keywords internal
#' @noRd
episodic_ui_in_timeline <- function(m, lang) {
  ob <- m$outbreaks
  title <- episodic_tr("in.timeline.title", lang = lang)
  if (nrow(ob) == 0) {
    return(shiny::tags$div(
      class = "episodic-ov-card episodic-ov-curve-card",
      shiny::tags$div(class = "episodic-ov-card-head", shiny::tags$span(class = "episodic-ov-card-title", title)),
      shiny::tags$p(class = "episodic-ov-hint", episodic_tr("in.timeline.none", lang = lang))
    ))
  }
  d0 <- if (is.na(m$period$from)) min(ob$first_day) else max(m$period$from, as.Date("1900-01-01"))
  d1 <- m$period$to
  if (d1 <= d0) d1 <- d0 + 1
  # Oldest first, so the lanes read in the order the pathogens arrived.
  first_seen <- tapply(as.numeric(ob$first_day), ob$pathogen, min)
  lanes <- names(sort(first_seen))
  W <- 820
  L <- 120
  R <- 16
  top <- 10
  lh <- 34
  H <- top + lh * length(lanes) + 30
  x <- function(d) L + as.numeric(as.Date(d) - d0) / as.numeric(d1 - d0) * (W - L - R)
  span_days <- as.numeric(d1 - d0)
  ticks <- if (span_days > 730) {
    years <- seq(as.integer(format(d0, "%Y")) + 1L, as.integer(format(d1, "%Y")))
    data.frame(at = as.Date(sprintf("%d-01-01", years)), label = as.character(years))
  } else {
    months <- seq(episodic_view_month_start(d0), d1, by = "1 month")[-1]
    keep <- seq_along(months) %% 2 == 1
    data.frame(
      at = months[keep],
      label = vapply(months[keep], function(mo) {
        paste(episodic_tr(paste0("date.month.", format(mo, "%m")), lang = lang), format(mo, "%Y"))
      }, character(1))
    )
  }
  ticks <- ticks[ticks$at > d0 & ticks$at < d1, , drop = FALSE]
  svg <- character(0)
  for (i in seq_len(nrow(ticks))) {
    xi <- x(ticks$at[i])
    svg <- c(
      svg,
      sprintf('<line class="episodic-in-grid" x1="%.1f" x2="%.1f" y1="%d" y2="%d"/>', xi, xi, top, H - 24),
      sprintf('<text class="episodic-in-axis" x="%.1f" y="%d" text-anchor="start">%s</text>', xi + 4, H - 8, htmltools::htmlEscape(ticks$label[i]))
    )
  }
  for (i in seq_along(lanes)) {
    yy <- top + (i - 1) * lh + lh / 2
    svg <- c(
      svg,
      sprintf('<text class="episodic-in-lane" x="0" y="%.1f">%s</text>', yy + 4, episodic_ui_in_svg_taxon(lanes[i], lang = lang)),
      sprintf('<line class="episodic-in-track" x1="%d" x2="%d" y1="%.1f" y2="%.1f"/>', L, W - R, yy, yy)
    )
  }
  ob <- ob[order(ob$n_cases, decreasing = TRUE), , drop = FALSE]
  spans <- episodic_ui_in_spans(ob$first_day, ob$last_day, lang)
  statuses <- episodic_ui_in_statuses(ob$verdict, ob$is_open, ob$level, lang)
  shorts <- episodic_ov_short_name(ob$pathogen, lang = lang)
  cases <- episodic_in_count_vec(ob$n_cases, "case", lang)
  colours <- episodic_ui_in_colours(ob$verdict, ob$is_open)
  refs <- episodic_object_ref(ob$cluster_id, "outbreak", lang = lang)
  yy <- top + (match(ob$pathogen, lanes) - 1) * lh + lh / 2
  first_x <- x(pmax(ob$first_day, d0))
  last_x <- x(pmin(ob$last_day, d1))
  # The tooltip (episodic-charts.js) for the pointer, and the same as
  # the link's name for a screen reader.
  tips <- paste(paste(refs, shorts), spans, cases, statuses, sep = "\n")
  names <- paste(refs, shorts, spans, cases, statuses, sep = " \u00b7 ")
  svg <- c(svg, sprintf(
    '<circle class="episodic-in-dot%s" cx="%.1f" cy="%.1f" r="%.1f" fill="%s" role="link" tabindex="0" data-episodic-outbreak="%d" data-episodic-tip="%s" aria-label="%s"></circle>',
    ifelse(ob$is_open, " episodic-in-dot-open", ""),
    (first_x + last_x) / 2, yy, pmin(16, 4 + 2.4 * sqrt(ob$n_cases)), colours, ob$cluster_id,
    htmltools::htmlEscape(tips, attribute = TRUE), htmltools::htmlEscape(names, attribute = TRUE)
  ))
  status <- ifelse(ob$is_open, "open", ifelse(is.na(ob$verdict), "none", ob$verdict))
  order_keys <- c("open", "confirmed_epidemic", "possible_epidemic", "cluster_not_yet", "expected_variation", "artefact", "none")
  shown <- intersect(order_keys, status)
  legend <- lapply(shown, function(k) {
    colour <- switch(k,
      open = episodic_ui_in_colour(NA, TRUE),
      none = episodic_ui_in_colour(NA, FALSE),
      episodic_ui_in_colour(k, FALSE)
    )
    label <- switch(k,
      open = episodic_tr("in.status.open", lang = lang),
      none = episodic_tr("in.status.not_assessed", lang = lang),
      episodic_verdict_label(k, level = "pathogen_institution", lang = lang)
    )
    shiny::tags$span(
      class = "episodic-ov-legend-item",
      shiny::tags$i(class = "episodic-ov-swatch episodic-in-swatch", style = paste0("background:", colour)),
      label
    )
  })
  shiny::tags$div(
    class = "episodic-ov-card episodic-ov-curve-card",
    shiny::tags$div(
      class = "episodic-ov-card-head",
      shiny::tags$div(
        shiny::tags$span(class = "episodic-ov-card-title", title),
        " ",
        shiny::tags$span(class = "episodic-ov-hint", episodic_tr("in.timeline.hint", lang = lang))
      )
    ),
    shiny::tags$div(class = "episodic-ov-legend episodic-in-legend", legend),
    shiny::HTML(sprintf(
      '<svg class="episodic-in-timeline" viewBox="0 0 %d %d" role="img" aria-label="%s">%s</svg>',
      W, H, htmltools::htmlEscape(title), paste(svg, collapse = "")
    )),
    shiny::tags$div(class = "episodic-ov-hint episodic-ov-curve-note", episodic_tr("in.timeline.note", lang = lang))
  )
}

#' Bars with a label and a number, the longest full width
#' @keywords internal
#' @noRd
episodic_ui_in_bars <- function(labels, values, lang) {
  top <- max(values, 1)
  lapply(seq_along(values), function(i) {
    shiny::tags$div(
      class = "episodic-ev-inst",
      shiny::tags$div(
        class = "episodic-ev-inst-line",
        shiny::tags$span(labels[[i]]),
        shiny::tags$strong(episodic_format_number(values[i], lang = lang))
      ),
      shiny::tags$div(class = "episodic-ev-inst-bar", style = sprintf("inline-size:%.0f%%", values[i] / top * 100))
    )
  })
}

#' @keywords internal
#' @noRd
episodic_ui_in_positives_card <- function(m, lang) {
  p <- m$positives
  title <- episodic_tr("in.positives.title", lang = lang)
  hint <- episodic_tr("in.positives.hint", lang = lang)
  if (nrow(p) == 0) {
    return(episodic_ui_in_card(title, hint, shiny::tags$p(class = "episodic-ov-hint", episodic_tr("in.positives.none", lang = lang))))
  }
  head <- utils::head(p, 4)
  rest <- p[-seq_len(nrow(head)), , drop = FALSE]
  episodic_ui_in_card(
    title,
    hint,
    episodic_ui_in_bars(
      lapply(head$pathogen, function(x) shiny::HTML(episodic_ui_italicise_taxon(episodic_ov_short_name(x, lang = lang), lang = lang))),
      head$n,
      lang
    ),
    if (nrow(rest) > 0) {
      shiny::tags$div(
        class = "episodic-ov-hint",
        episodic_tr(
          "in.positives.more",
          pathogens = episodic_ov_count(nrow(rest), "pathogen", lang = lang),
          count = episodic_ov_count(sum(rest$n), "positive", lang = lang),
          lang = lang
        )
      )
    },
    if (!is.na(m$positives_from) && !is.na(m$period$from) && m$positives_from > episodic_view_month_start(m$period$from)) {
      shiny::tags$div(
        class = "episodic-ov-hint",
        episodic_tr(
          "in.positives.from",
          month = paste(episodic_tr(paste0("date.month.", format(m$positives_from, "%m")), lang = lang), format(m$positives_from, "%Y")),
          lang = lang
        )
      )
    }
  )
}

#' @keywords internal
#' @noRd
episodic_ui_in_peers_card <- function(m, lang) {
  peers <- m$peers
  type <- m$institution$institution_type
  kind <- episodic_tr(paste0("in.type_plural.", type), lang = lang)
  title <- episodic_tr("in.peers.title", kind = kind, lang = lang)
  hint <- episodic_tr("in.peers.hint", lang = lang)
  if (nrow(peers) < 3) {
    return(episodic_ui_in_card(title, hint, shiny::tags$p(class = "episodic-ov-hint", episodic_tr("in.peers.too_few", kind = kind, lang = lang))))
  }
  top <- max(peers$n_12m)
  # Bins of a round width (1, 2, 5, 10, 20, 25, 50, ...), at most eight.
  widths <- outer(c(1, 2, 2.5, 5), 10^(0:5))
  widths <- as.integer(widths[widths == round(widths)])
  width <- min(widths[(top + 1) / widths <= 8])
  bin <- peers$n_12m %/% width
  bins <- 0:max(bin)
  nb <- length(bins)
  tallest <- max(table(bin))
  # Each bin's dots stand in a block of columns, bottom row first, so
  # that a bin holding most institutions stays a count of distinct dots
  # rather than a smear. The dots shrink until the widest block fits
  # between its neighbours.
  for (gap in 13:6) {
    rows <- floor(66 / gap) + 1
    cols <- ceiling(tallest / rows)
    block <- (cols - 1) * gap + gap - 1
    step <- if (nb > 1) (208 - block) / (nb - 1) else 0
    if (nb == 1 || block <= step - 4) break
  }
  r <- min(6, gap / 2 - 0.5)
  svg <- character(0)
  for (b in bins) {
    cx <- if (nb > 1) 6 + block / 2 + b * step else 110
    of <- peers[bin == b, , drop = FALSE]
    of <- of[order(of$institution_id == m$institution$institution_id), , drop = FALSE]
    n_cols <- ceiling(nrow(of) / rows)
    for (j in seq_len(nrow(of))) {
      mine <- of$institution_id[j] == m$institution$institution_id
      row <- (j - 1) %/% n_cols
      col <- (j - 1) %% n_cols
      cy <- 90 - row * gap
      dot_x <- cx + (col - (n_cols - 1) / 2) * gap
      # Which institution a dot is, and its own count rather than its
      # bin's range.
      tip <- episodic_ui_chart_tip(
        of$display_name[j],
        episodic_tr("in.peers.tip", count = episodic_ov_count(of$n_12m[j], "outbreak", lang = lang), lang = lang)
      )
      svg <- c(svg, sprintf(
        '<circle class="episodic-in-peer%s" cx="%.1f" cy="%.1f" r="%.1f" data-episodic-tip="%s"/>',
        if (mine) " episodic-in-peer-me" else "", dot_x, cy, r, htmltools::htmlEscape(tip, attribute = TRUE)
      ))
      if (mine) {
        # Kept inside the chart at either end.
        anchor <- if (dot_x > 180) "end" else if (dot_x < 40) "start" else "middle"
        svg <- c(svg, sprintf(
          '<text class="episodic-in-peer-label" x="%.1f" y="%.1f" text-anchor="%s">%s</text>',
          if (anchor == "end") dot_x + r else if (anchor == "start") dot_x - r else dot_x,
          cy - r - 5, anchor, htmltools::htmlEscape(episodic_tr("in.peers.this", lang = lang))
        ))
      }
    }
    # Labels far enough apart not to run into each other: a range label
    # needs about 34 units, a single number 16.
    every <- max(1L, as.integer(ceiling((if (width == 1) 16 else 34) / max(step, 1))))
    if (b %% every == 0 || (b == max(bins) && b %% every >= every / 2)) {
      label <- if (width == 1) b else paste0(b * width, "\u2013", b * width + width - 1)
      svg <- c(svg, sprintf('<text class="episodic-in-axis" x="%.1f" y="112" text-anchor="middle">%s</text>', cx, label))
    }
  }
  note <- c(
    episodic_tr("in.peers.note", count = episodic_format_number(nrow(peers), lang = lang), kind = kind, lang = lang),
    if (is.na(m$institution$n_beds)) episodic_tr("in.peers.no_beds", lang = lang)
  )
  episodic_ui_in_card(
    title,
    hint,
    shiny::HTML(sprintf(
      '<svg class="episodic-in-peers" viewBox="0 0 220 118" role="img" aria-label="%s">%s</svg>',
      htmltools::htmlEscape(title), paste(svg, collapse = "")
    )),
    shiny::tags$div(class = "episodic-ov-hint", paste(note, collapse = " "))
  )
}

#' @keywords internal
#' @noRd
episodic_ui_in_elsewhere_card <- function(m, lang) {
  e <- m$elsewhere
  title <- episodic_tr("in.elsewhere.title", lang = lang)
  hint <- episodic_tr("in.elsewhere.hint", lang = lang)
  body <- if (nrow(e) == 0) {
    shiny::tags$p(class = "episodic-ov-hint", episodic_tr("in.elsewhere.none", lang = lang))
  } else {
    shiny::tags$div(
      class = "episodic-in-elsewhere",
      # One string per line, so that no whitespace between tags lands
      # before a comma.
      shiny::HTML(paste0("<div>", vapply(seq_len(nrow(e)), function(i) {
        paste0(
          as.character(episodic_ui_cluster_link(
            episodic_object_ref(e$cluster_id[i], e$scale[i], lang = lang),
            e$cluster_id[i],
            scale = e$scale[i],
            lang = lang
          )),
          " ",
          episodic_ui_italicise_taxon(episodic_ov_short_name(e$pathogen[i], lang = lang), lang = lang),
          ", ",
          episodic_in_esc(if (nzchar(e$place[i])) e$place[i] else episodic_tr(paste0("level.", e$level[i]), lang = lang)),
          ", ",
          episodic_in_esc(episodic_tr("in.elsewhere.since", day = episodic_ov_day(e$first_day[i], lang = lang), lang = lang))
        )
      }, character(1)), "</div>", collapse = ""))
    )
  }
  episodic_ui_in_card(
    title,
    hint,
    body,
    shiny::tags$div(class = "episodic-ov-hint", episodic_tr("in.elsewhere.note", lang = lang))
  )
}

#' @keywords internal
#' @noRd
episodic_ui_in_unavailable <- function(m, lang) {
  items <- c(
    if (is.na(m$institution$n_beds)) episodic_tr("in.na.beds", lang = lang),
    if (!isTRUE(m$has_ward_streams)) episodic_tr("in.na.wards", lang = lang)
  )
  if (length(items) == 0) {
    return(NULL)
  }
  shiny::tags$div(
    class = "episodic-ov-unavailable",
    shiny::tags$strong(episodic_tr("in.na.title", lang = lang)),
    lapply(seq_along(items), function(i) {
      shiny::tagList(
        if (i > 1) shiny::tags$span(class = "episodic-ov-faint", "\u00b7"),
        shiny::tags$span(items[i])
      )
    })
  )
}

#' Every outbreak of the period, newest first
#' @keywords internal
#' @noRd
episodic_ui_in_outbreak_table <- function(m, lang) {
  ob <- m$outbreaks
  if (nrow(ob) == 0) {
    return(shiny::tags$p(class = "episodic-panel-empty", episodic_tr("in.timeline.none", lang = lang)))
  }
  head <- c("ref", "pathogen", "place", "period", "cases", "status")
  names_html <- episodic_ui_italicise_taxon(episodic_ov_short_name(ob$pathogen, lang = lang), lang = lang)
  spans <- episodic_ui_in_spans(ob$first_day, ob$last_day, lang)
  statuses <- episodic_ui_in_statuses(ob$verdict, ob$is_open, ob$level, lang)
  colours <- episodic_ui_in_colours(ob$verdict, ob$is_open)
  refs <- episodic_object_ref(ob$cluster_id, "outbreak", lang = lang)
  hint <- episodic_in_esc(episodic_tr("cluster.open_hint", lang = lang))
  ward <- ob$level == "pathogen_ward" & !is.na(ob$ward)
  place <- rep(episodic_tr("in.table.whole", lang = lang), nrow(ob))
  if (any(ward)) {
    place[ward] <- episodic_in_tr_vec("in.table.ward", ward = ob$ward[ward], lang = lang)
  }
  # As one string, for the reason the rail is: a hospital can have
  # hundreds of outbreaks in the period.
  body <- paste0(
    '<tr><td><span class="episodic-cluster-link" tabindex="0" role="link" title="', hint,
    '" data-episodic-outbreak="', ob$cluster_id, '">', episodic_in_esc(refs), "</span></td>",
    "<td>", names_html, "</td>",
    "<td>", episodic_in_esc(place), "</td>",
    "<td>", episodic_in_esc(spans), "</td>",
    '<td class="episodic-in-num">', episodic_format_number(ob$n_cases, lang = lang), "</td>",
    '<td><span class="episodic-ov-dot" style="background:', colours, '"></span> ', episodic_in_esc(statuses), "</td></tr>",
    collapse = ""
  )
  shiny::tags$div(
    class = "episodic-ov-card",
    shiny::tags$table(
      class = "episodic-table episodic-in-table",
      shiny::tags$thead(shiny::tags$tr(lapply(head, function(h) shiny::tags$th(episodic_tr(paste0("in.table.", h), lang = lang))))),
      shiny::tags$tbody(shiny::HTML(body))
    )
  )
}

#' Positives per pathogen and year, over the period
#' @keywords internal
#' @noRd
episodic_ui_in_positives_table <- function(m, lang) {
  mo <- m$positives_months
  if (nrow(mo) == 0) {
    return(shiny::tags$p(class = "episodic-panel-empty", episodic_tr("in.positives.none", lang = lang)))
  }
  mo$year <- format(mo$month, "%Y")
  years <- sort(unique(mo$year))
  totals <- m$positives
  shiny::tags$div(
    class = "episodic-ov-card",
    shiny::tags$table(
      class = "episodic-table episodic-in-table",
      shiny::tags$thead(shiny::tags$tr(
        shiny::tags$th(episodic_tr("in.table.pathogen", lang = lang)),
        lapply(years, function(y) shiny::tags$th(class = "episodic-in-num", y)),
        shiny::tags$th(class = "episodic-in-num", episodic_tr("in.table.total", lang = lang))
      )),
      shiny::tags$tbody(lapply(seq_len(nrow(totals)), function(i) {
        p <- totals$pathogen[i]
        shiny::tags$tr(
          shiny::tags$td(shiny::HTML(episodic_ui_italicise_taxon(episodic_ov_short_name(p, lang = lang), lang = lang))),
          lapply(years, function(y) {
            shiny::tags$td(class = "episodic-in-num", episodic_format_number(sum(mo$n_cases[mo$pathogen == p & mo$year == y]), lang = lang))
          }),
          shiny::tags$td(class = "episodic-in-num", shiny::tags$strong(episodic_format_number(totals$n[i], lang = lang)))
        )
      }))
    ),
    shiny::tags$div(class = "episodic-ov-hint", episodic_tr("in.positives.table_note", lang = lang))
  )
}

# -- Side pane -----------------------------------------------------------------

#' The Institutions screen's right pane
#'
#' Nothing is assessed here: it lists the outbreaks of the period with
#' the verdict and rationale each was given in its own dossier, counts
#' those verdicts, and states what is recorded about the institution.
#'
#' @param m `episodic_in_model()`'s result.
#' @param lang Session language.
#' @keywords internal
#' @noRd
episodic_ui_in_side <- function(m, lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  ob <- m$outbreaks
  inst <- m$institution
  latest <- utils::head(ob, 5)
  items <- lapply(seq_len(nrow(latest)), function(i) {
    o <- latest[i, , drop = FALSE]
    note <- if (!is.na(o$rationale) && nzchar(o$rationale)) {
      text <- o$rationale
      if (nchar(text) > 140) text <- paste0(substr(text, 1, 139), "\u2026")
      episodic_tr(
        "in.side.rationale",
        text = text,
        who = if (is.na(o$assessor)) "" else o$assessor,
        lang = lang
      )
    } else if (o$is_open) {
      episodic_tr("in.side.open_unassessed", lang = lang)
    }
    shiny::tags$div(
      class = "episodic-in-item",
      shiny::tags$span(
        class = paste("episodic-ov-dot", if (o$is_open) "episodic-in-dot-open"),
        style = paste0("background:", episodic_ui_in_colour(o$verdict, o$is_open))
      ),
      shiny::tags$div(
        shiny::tags$div(
          episodic_ui_cluster_link(episodic_object_ref(o$cluster_id, "outbreak", lang = lang), o$cluster_id, lang = lang),
          " ",
          shiny::HTML(episodic_ui_italicise_taxon(episodic_ov_short_name(o$pathogen, lang = lang), lang = lang))
        ),
        shiny::tags$div(
          class = "episodic-in-item-when",
          paste(episodic_ui_in_span(o$first_day, o$last_day, lang), episodic_ov_count(o$n_cases, "case", lang = lang), sep = " \u00b7 ")
        ),
        shiny::tags$div(
          shiny::tags$strong(class = "episodic-in-item-status", episodic_ui_in_status(o$verdict, o$is_open, o$level, lang)),
          if (!is.null(note)) paste0(" \u00b7 ", note)
        )
      )
    )
  })

  closed <- ob[!ob$is_open, , drop = FALSE]
  verdict_keys <- c("confirmed_epidemic", "possible_epidemic", "cluster_not_yet", "expected_variation", "artefact")
  counts <- list()
  for (k in verdict_keys) {
    n <- sum(closed$verdict == k, na.rm = TRUE)
    if (n > 0) counts[[episodic_verdict_label(k, level = "pathogen_institution", lang = lang)]] <- episodic_format_number(n, lang = lang)
  }
  n_none <- sum(is.na(closed$verdict))
  if (n_none > 0) {
    counts[[episodic_tr("in.status.not_assessed", lang = lang)]] <- episodic_tr("in.side.closed_without", n = episodic_format_number(n_none, lang = lang), lang = lang)
  }
  if (sum(ob$is_open) > 0) {
    counts[[episodic_tr("in.status.open", lang = lang)]] <- episodic_format_number(sum(ob$is_open), lang = lang)
  }

  facts <- list()
  facts[[episodic_tr("in.side.type", lang = lang)]] <- paste0(
    episodic_tr(paste0("ov.insttype.", inst$institution_type), lang = lang), ", ",
    episodic_tr(paste0("careline.", inst$care_line), lang = lang)
  )
  if (!is.na(inst$municipality) && nzchar(inst$municipality)) facts[[episodic_tr("in.side.municipality", lang = lang)]] <- inst$municipality
  if (!is.na(inst$pc) && nzchar(inst$pc)) facts[[episodic_tr("in.side.pc", lang = lang)]] <- inst$pc
  facts[[episodic_tr("in.side.beds", lang = lang)]] <- if (is.na(inst$n_beds)) episodic_tr("in.side.not_recorded", lang = lang) else episodic_format_number(inst$n_beds, lang = lang)
  facts[[episodic_tr("in.side.streams", lang = lang)]] <- episodic_ov_count(m$n_stream_pathogens, "pathogen", lang = lang)

  shiny::tags$div(
    class = "episodic-ov-assess episodic-in-side",
    episodic_ui_in_section(
      episodic_tr("in.side.outbreaks", lang = lang),
      if (nrow(latest) == 0) shiny::tags$p(class = "episodic-ov-hint", episodic_tr("in.timeline.none", lang = lang)),
      items,
      if (nrow(ob) > nrow(latest)) {
        shiny::tags$button(
          type = "button",
          class = "episodic-ov-link episodic-in-all",
          `data-in-tab-open` = "outbreaks",
          episodic_tr("in.side.all", n = episodic_format_number(nrow(ob), lang = lang), lang = lang)
        )
      },
      aside = episodic_tr("in.side.newest", lang = lang)
    ),
    if (length(counts) > 0) {
      episodic_ui_in_section(episodic_tr("in.side.verdicts", lang = lang), episodic_ui_in_kv(counts))
    },
    episodic_ui_in_section(episodic_tr("in.side.institution", lang = lang), episodic_ui_in_kv(facts))
  )
}
