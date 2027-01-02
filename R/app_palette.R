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

#' The Dashboard's Colour Palette and Typography
#'
#' Returns the colours and typography used throughout the EpiSODIC dashboard
#' and charts, as a named list. Useful if you want to match your own plots or
#' reports to the house style, or check what colour a given status uses.
#'
#' The palette ships with an organisation-neutral default
#' (`r doc_system_file("inst/config/episodic_default_style.yaml")`). To use
#' your own institute's colours or font, copy that file, change what you
#' like, and point the `EPISODIC_STYLE` environment variable at the copy.
#' What you leave out keeps its shipped default.
#'
#' The file holds nine colours, in two groups, and the font:
#'
#' * `primary`, `secondary`, `tertiary`, `quaternary` and `quinary` are the
#'   house style, those in the bar under the header. They can be anything.
#'   The navigation bar and every filled button are in `primary`, exactly
#'   as set, so that one colour already restyles the app, the reports and
#'   the emails.
#' * `success`, `warning`, `danger` and `critical` carry a meaning and form
#'   one scale, from an ordinary outcome to the most serious, for
#'   classifications and epidemic intensity alike. A possible outbreak is
#'   an equal mix of `warning` and `danger`. The scale never takes a colour
#'   from the house style.
#' * `font`, a CSS font-family stack, and `font_size_base`, the size every
#'   other size scales from. Changing `font` only changes the CSS
#'   declaration; a webfont named there still needs delivering (a
#'   self-hosted `@font-face` or a link to its provider).
#'
#' Everything else is derived. `primary_bright`, for charts and lines, is
#' `primary` made brighter in the same hue; `<colour>_strong` is darkened until white
#' reads on it at 7:1, `<colour>_soft` has 40% white (less for a colour
#' already pale) and `<colour>_tint` 85%. Text is always readable, whatever
#' the colours: a colour written as text is darkened just enough to reach a
#' contrast of 4:1 against its background, keeping its hue; text on a
#' filled colour is ink, white or black, whichever reads; chart lines and
#' marks are lifted to 3:1 against the chart's background.
#'
#' The same palette governs everything EpiSODIC draws: the dashboard, the
#' outbreak reports rendered by [episodic_report_render()] (their charts,
#' text, headings, links and tables) and the emails it sends. The process
#' doing the render resolves it and hands it to the template, so a report
#' or an email always carries the colours and font of the instance that
#' produced it.
#'
#' Each value in the `EPISODIC_STYLE` file is checked. A value that cannot
#' be used (not a hex colour, a key that is not part of the palette) keeps the shipped value for that key only, and a
#' file that does not exist or cannot be read keeps the whole shipped
#' palette. Neither stops the dashboard, a report or an email: the problem
#' is shown on the Info screen's reference-data panel, written to every
#' detection run's log, and raised once as a warning.
#'
#' This is independent of `episodic_config_resolve()` on purpose: colours
#' and typography never affect the `config_hash` recorded with a detection
#' run, since they have no bearing on reproducibility.
#'
#' @section Default font and colours:
#' The shipped file, in full:
#'
#' `r doc_palette()`
#'
#' @return A named list: the nine colours, `font` and `font_size_base` by
#'   their names in the file, and what is derived from them, all as hex
#'   colours: the shades; the neutrals (`ink`, `muted`, `faint`, `border`,
#'   `bg_subtle`, `bg`, `surface`); the intensity steps, `severity_baseline`
#'   to `severity_very_high`; what each thing in the app is drawn in
#'   (`state_new`, `care_line_first`, `chart_bars`, `header_brand_bar`,
#'   ...); `<colour>_text`, the colour darkened to read as text; and
#'   `<colour>_on`, the text colour to write on a fill of it.
#' @examples
#' pal <- episodic_palette()
#' pal$primary
#' pal$danger_text
#' pal$state_monitoring
#' pal$font
#' @export
episodic_palette <- function() {
  episodic_palette_config_resolve()
}

# A dossier render alone calls episodic_palette() seven times, charts nine -
# every one of them re-reading and re-parsing the same YAML file(s) from
# disk, on every render, for a value that cannot change within a running
# session (it is a function of the env var and shipped/instance files, none
# of which are touched while the app is up). Cached per resolved path, not
# globally, so a caller that does pass a different `palette_config_path`
# still gets the right file, just not re-read every time.
episodic_palette_cache <- new.env(parent = emptyenv())

#' Resolve the palette, validated key by key
#'
#' The shipped `episodic_default_style.yaml` with the instance's
#' `EPISODIC_STYLE` file merged over it, key by key, and everything else
#' derived from the result. A value
#' that cannot be used keeps the shipped value for that one key; a file
#' that is missing or cannot be read keeps the whole shipped palette.
#'
#' The palette is display-only - it decides how the dashboard, the
#' reports and the emails look, never what a run computes - and it is
#' resolved by every process that draws anything, the cron included. So
#' a problem with it is announced (`episodic_palette_problems()`, the
#' Info screen's `EPISODIC_STYLE` row, one `warning()` per process and
#' one `warn` line per cron run) rather than refused: refusing would stop
#' the dashboard for every assessor and every alert and scheduled
#' report with it, over a colour. The shipped value that stands in is the
#' defined default for that key, not a guess.
#'
#' @param palette_config_path Path to an instance palette YAML, or `NA`.
#' @return The resolved palette, a named list.
#' @keywords internal
#' @noRd
episodic_palette_config_resolve <- function(palette_config_path = Sys.getenv("EPISODIC_STYLE", unset = NA)) {
  episodic_palette_state(palette_config_path)$palette
}

#' What was wrong with the instance palette, if anything
#'
#' @param palette_config_path As for `episodic_palette_config_resolve()`.
#' @return A list of problems, each a list with `reason` (one of
#'   `episodic_palette_problem_reasons`), `key` and `value`. `key` and
#'   `value` are `NA` where the problem is with the file rather than one
#'   key. Empty when there is
#'   nothing wrong, including when no instance palette is configured.
#' @keywords internal
#' @noRd
episodic_palette_problems <- function(palette_config_path = Sys.getenv("EPISODIC_STYLE", unset = NA)) {
  episodic_palette_state(palette_config_path)$problems
}

#' Every reason a palette problem can carry
#' @keywords internal
#' @noRd
episodic_palette_problem_reasons <- c(
  "missing_file",
  "unreadable",
  "not_a_mapping",
  "unknown_key",
  "invalid_colour",
  "invalid_font",
  "invalid_size"
)

#' The cached palette and its problems for one configured path
#' @keywords internal
#' @noRd
episodic_palette_state <- function(palette_config_path) {
  # `[[` on an environment requires a non-empty name - "" (from an unset
  # env var) errors with "zero-length variable name" - hence the sentinel
  # rather than caching under palette_config_path itself.
  configured <- length(palette_config_path) == 1 &&
    !is.na(palette_config_path) &&
    nzchar(palette_config_path)
  cache_key <- if (configured) palette_config_path else "._default"
  cached <- episodic_palette_cache[[cache_key]]
  if (!is.null(cached)) {
    return(cached)
  }

  state <- if (configured) {
    merged <- episodic_palette_merge_validated(
      episodic_palette_shipped_file(),
      palette_config_path
    )
    list(palette = episodic_palette_build(merged$style), problems = merged$problems)
  } else {
    list(palette = episodic_palette_shipped(), problems = list())
  }

  episodic_palette_cache[[cache_key]] <- state
  if (length(state$problems) > 0) {
    warning(
      "EPISODIC_STYLE ('", palette_config_path, "'): ",
      paste(episodic_palette_problem_texts(state$problems, lang = episodic_language_fallback), collapse = " "),
      call. = FALSE
    )
  }
  state
}

#' The shipped palette file, as written
#' @keywords internal
#' @noRd
episodic_palette_shipped_file <- function() {
  defaults_path <- system.file("config", "episodic_default_style.yaml", package = "EpiSODIC")
  if (identical(defaults_path, "")) {
    defaults_path <- file.path("inst", "config", "episodic_default_style.yaml")
  }
  yaml::read_yaml(defaults_path)
}

#' The shipped palette, with everything derived
#' @return The palette, as `episodic_palette()` returns it.
#' @keywords internal
#' @noRd
episodic_palette_shipped <- function() {
  if (is.null(episodic_palette_cache[["._shipped"]])) {
    episodic_palette_cache[["._shipped"]] <- episodic_palette_build(episodic_palette_shipped_file())
  }
  episodic_palette_cache[["._shipped"]]
}

#' The nine colours an operator sets: the house style, and the scale of
#' colours that carry a meaning
#' @keywords internal
#' @noRd
episodic_palette_house <- c("primary", "secondary", "tertiary", "quaternary", "quinary")
episodic_palette_meaning <- c("success", "warning", "danger", "critical")
episodic_palette_nine <- c(episodic_palette_house, episodic_palette_meaning)

#' Text, lines and backgrounds: a true grey scale, never tinted by the
#' house style
#' @keywords internal
#' @noRd
episodic_palette_neutrals <- list(
  ink = "#222222", # body text
  muted = "#495057", # secondary text, axis labels, anything not yet judged
  faint = "#ADB5BD", # hairlines, placeholders and reference lines; never text to be read
  border = "#DEE2E6", # panel and table borders
  bg_subtle = "#EBEBEB", # table headers, empty map areas
  bg = "#F8F9FA", # the page behind the panels
  surface = "#FFFFFF" # panels, cards, charts
)

#' A brighter version of a dark colour, in the same hue
#'
#' Charts, dots and lines are in this version of `primary`, beside the
#' navigation bar and buttons in `primary` itself. A colour that is bright
#' already hardly changes.
#' @keywords internal
#' @noRd
episodic_colour_bright <- function(colour) {
  rgb <- episodic_colour_rgb(colour)
  rgb <- round(rgb * min(1.476, 255 / max(rgb, 1)))
  sprintf("#%02X%02X%02X", rgb[1], rgb[2], rgb[3])
}

#' What each thing that carries a meaning is drawn in, by the name of a
#' colour, a shade or a neutral
#'
#' Whatever says how serious something is names a colour of
#' `episodic_palette_meaning`, and nothing else does.
#' @keywords internal
#' @noRd
episodic_palette_components <- list(
  # MEM's intensity bands. Each step reads as more severe than the last.
  severity_baseline = "faint",
  severity_low = "success",
  severity_medium = "warning",
  severity_high = "danger",
  severity_very_high = "critical",
  # An assessor's classification, closing to escalating.
  verdict_artefact = "quinary_soft",
  verdict_expected_variation = "primary_soft",
  verdict_cluster_not_yet = "warning",
  verdict_possible_epidemic = "warning_danger",
  verdict_confirmed_epidemic = "danger",
  # The navigation bar is the house colour as set.
  header_navbar = "primary",
  header_brand_accent = "quinary", # the accented part of the name in it
  header_brand_bar = c("tertiary", "secondary", "quaternary", "primary_bright", "quinary"), # the stripe under it, left to right
  # The state of an outbreak or epidemic, on its chip and its dot.
  state_new = "primary_soft",
  state_assessing = "primary_bright",
  state_monitoring = "danger",
  state_closed = "success",
  state_reassess = "warning",
  # The care line a stream belongs to, on the rail's chip. Each line also
  # differs in form (filled, tinted, outlined, dashed), so two close
  # colours still tell apart.
  care_line_first = "primary_bright",
  care_line_second = "secondary",
  care_line_third = "quinary",
  care_line_other = "muted",
  # The outlined chips in the header of an outbreak or epidemic.
  chip_level = "primary_bright", # its care line, level and place
  chip_season = "quinary", # the season an epidemic belongs to
  chip_during_epidemic = "quinary", # an epidemic an outbreak ran during
  chip_linked_cluster = "quaternary", # another outbreak or epidemic sharing these cases
  chip_concurrent_cluster = "tertiary", # another outbreak of the same pathogen elsewhere in the same weeks
  chip_flag = "primary_bright", # added by hand, or changed since assessed
  chip_mute_reason = "quinary", # the reasons for muting a stream
  # The direction of a count compared with the period before.
  trend_rising = "danger",
  trend_falling = "success",
  trend_steady = "muted",
  # Something an admin has to act on before the data is complete, on the
  # bar under the header (pathogen names not yet decided).
  notice_action_needed = "warning",
  notice_action_urgent = "danger",
  chart_bars = "primary_bright", # case counts
  chart_observed = "ink", # an observed line against an expected one
  chart_nowcast = "ink", # the expected final count of weeks still being reported
  chart_outlook = "quinary", # the forecast weeks ahead
  chart_mem_start = "quinary", # MEM's epidemic start threshold
  chart_mem_end = "secondary", # MEM's epidemic end threshold
  chart_positivity = "quaternary", # test positivity
  chart_current_period = "primary_bright", # the period being read, among earlier ones
  chart_earlier_periods = "muted", # earlier periods, fading with age
  chart_male = "primary_bright", # the age pyramid, and cases by sex
  chart_female = "tertiary",
  chart_detection = "quinary", # a detector firing, on the epicurve and the detections track
  chart_this_lane = "primary", # this outbreak's own row among the outbreaks around it
  chart_other_outbreak = "tertiary", # cases of another outbreak, on this one's epicurve
  chart_no_outbreak = "faint", # cases in no outbreak, on an epicurve
  # cases also in a signal at a coarser level: a hue apart from the house
  # colour, and from those of the other outbreaks on the same epicurve
  chart_wider_signal = "quinary",
  chart_this_only = "primary_bright", # cases in this outbreak only, as in one colour
  # fills that stay behind the marks, so not lifted to 3:1
  backdrop_other_pathogens = "faint", # the other pathogens of a place, behind its history
  backdrop_window = "tertiary_tint" # the outbreak's own period, behind a longer history
)

#' The contrast every text reaches, on the page and on a fill
#'
#' Slightly under WCAG AA's 4.5:1 for small text and above its 3:1 for
#' large text. The one place where the limit is set.
#' @keywords internal
#' @noRd
episodic_contrast_text <- 4

#' The contrast at which white text is chosen on a fill, before `ink`
#'
#' Just under `episodic_contrast_text`, on purpose. WCAG 2's contrast
#' formula rates dark text on a mid-tone blue a little above white, while
#' readers find white clearer there (as perceptual measures such as APCA
#' agree); white is therefore taken on any fill where it reaches this,
#' even when `ink` would reach a little more.
#' @keywords internal
#' @noRd
episodic_contrast_white <- 3.8

#' One shade of a colour, made with black or white alone
#'
#' @param colour A hex colour.
#' @param shade `"strong"`, `"soft"` or `"tint"`.
#' @return A hex colour.
#' @keywords internal
#' @noRd
episodic_colour_shade <- function(colour, shade) {
  white <- "#FFFFFF"
  switch(shade,
    strong = episodic_colour_readable(colour, white, min_ratio = 7),
    soft = episodic_colour_readable(episodic_colour_mix(colour, white, 0.4), white, min_ratio = 1.3),
    tint = episodic_colour_mix(colour, white, 0.85)
  )
}

#' One palette problem
#' @keywords internal
#' @noRd
episodic_palette_problem <- function(reason, key = NA_character_, value = NA_character_) {
  list(reason = reason, key = key, value = value)
}

#' Whether a value is a single non-missing string
#' @keywords internal
#' @noRd
episodic_palette_is_string <- function(value) {
  is.character(value) && length(value) == 1 && !is.na(value)
}

#' Whether a string is a hex colour: `#RGB`, `#RRGGBB` or `#RRGGBBAA`
#' @keywords internal
#' @noRd
episodic_palette_is_hex <- function(value) {
  episodic_palette_is_string(value) &&
    grepl("^#([0-9A-Fa-f]{3}|[0-9A-Fa-f]{6}|[0-9A-Fa-f]{8})$", value)
}

#' Merge an instance palette file over the shipped one, key by key
#'
#' A colour is a hex colour, the one spelling every consumer accepts
#' alike - the dashboard's CSS, ggplot2, Bootstrap's Sass in a report and
#' an email client's inline style - where a CSS colour name or `rgb()` is
#' understood by some of them and not others. A font stack may not carry
#' `;`, `{`, `}`, `<`, `>`, a backslash or a control character, since it is
#' written into a stylesheet, a Sass file and an inline `style` attribute,
#' and any of those would end the declaration it sits in.
#'
#' @param style The shipped file, as a list.
#' @param palette_config_path A configured, non-empty path.
#' @return A list with `style` (the merged file) and `problems`.
#' @keywords internal
#' @noRd
episodic_palette_merge_validated <- function(style, palette_config_path) {
  problems <- list()
  add <- function(...) problems[[length(problems) + 1]] <<- episodic_palette_problem(...)

  if (!file.exists(palette_config_path)) {
    add("missing_file")
    return(list(style = style, problems = problems))
  }
  instance <- tryCatch(yaml::read_yaml(palette_config_path), error = function(e) e)
  if (inherits(instance, "condition")) {
    add("unreadable", value = conditionMessage(instance))
    return(list(style = style, problems = problems))
  }
  # An empty file overrides nothing, which is a valid thing to ask for.
  if (!is.null(instance) && (!is.list(instance) || is.null(names(instance)) || !all(nzchar(names(instance))))) {
    add("not_a_mapping")
    return(list(style = style, problems = problems))
  }

  for (key in names(instance)) {
    value <- instance[[key]]
    reason <- if (key %in% names(style)) episodic_palette_value_problem(key, value) else "unknown_key"
    if (is.na(reason)) {
      style[[key]] <- episodic_palette_normalise(value)
    } else {
      add(reason, key, episodic_palette_value_label(value))
    }
  }
  list(style = style, problems = problems)
}

#' Why one instance palette value cannot be used, or `NA` when it can
#'
#' @param key The key, such as `"primary"`.
#' @param value The instance's value for it.
#' @return A single reason string, or `NA_character_`.
#' @keywords internal
#' @noRd
episodic_palette_value_problem <- function(key, value) {
  if (identical(key, "font")) {
    ok <- episodic_palette_is_string(value) &&
      nzchar(trimws(value)) &&
      !grepl("[;{}<>\\\\[:cntrl:]]", value, perl = TRUE)
    return(if (ok) NA_character_ else "invalid_font")
  }
  if (identical(key, "font_size_base")) {
    ok <- episodic_palette_is_string(value) &&
      grepl("^[0-9]*\\.?[0-9]+(px|pt|rem|em)$", value)
    return(if (ok) NA_character_ else "invalid_size")
  }
  if (episodic_palette_is_hex(value)) NA_character_ else "invalid_colour"
}

#' Write a valid palette value the way every consumer reads it
#'
#' `#RGB` is expanded to `#RRGGBB`, so a colour holds one of the two
#' lengths R's own colour parser and Bootstrap's Sass both take without
#' question.
#' @keywords internal
#' @noRd
episodic_palette_normalise <- function(value) {
  if (episodic_palette_is_hex(value) && nchar(value) == 4) {
    chars <- strsplit(substring(value, 2), "")[[1]]
    value <- paste0("#", paste(rep(chars, each = 2), collapse = ""))
  }
  value
}

#' A rejected value as text a reader can recognise from their own file
#' @keywords internal
#' @noRd
episodic_palette_value_label <- function(value) {
  if (is.null(value)) {
    return("~")
  }
  if (is.list(value) && !is.null(names(value))) {
    return("(a nested list)")
  }
  paste(as.character(unlist(value)), collapse = ", ")
}

#' The whole palette, from the nine colours and the font
#'
#' @param style The nine colours, `font` and `font_size_base`, as a list.
#' @return The palette, as `episodic_palette()` returns it.
#' @keywords internal
#' @noRd
episodic_palette_build <- function(style) {
  palette <- c(style, episodic_palette_neutrals)
  palette$primary_bright <- episodic_colour_bright(palette$primary)
  for (name in episodic_palette_nine) {
    # The lighter shades of `primary` are those of its bright version, so
    # that a dark house colour does not turn grey in them.
    base <- if (identical(name, "primary")) palette$primary_bright else palette[[name]]
    palette[[paste0(name, "_strong")]] <- episodic_colour_shade(palette[[name]], "strong")
    palette[[paste0(name, "_soft")]] <- episodic_colour_shade(base, "soft")
    palette[[paste0(name, "_tint")]] <- episodic_colour_shade(base, "tint")
  }
  palette$warning_danger <- episodic_colour_mix(palette$warning, palette$danger, 0.5)
  for (component in names(episodic_palette_components)) {
    palette[[component]] <- unlist(palette[episodic_palette_components[[component]]], use.names = FALSE)
  }
  episodic_palette_derive(palette)
}

#' The roles whose readable-text and text-on-fill variants are derived
#' @keywords internal
#' @noRd
episodic_palette_text_roles <- c(episodic_palette_nine, paste0(episodic_palette_nine, "_strong"))

#' Add the variants every consumer needs to stay readable
#'
#' `<role>_text` is the role as text on `surface`, `bg` and its own tint,
#' darkened to 4:1 where it falls short; `<role>_on` is the colour to
#' write on a fill of the role, a shade or a state. The header's accent is lifted to 3:1 against the
#' bar it sits on (it is large, bold text), and every chart colour to
#' 3:1 against `surface`, WCAG's minimum for a line or mark that carries
#' information.
#' @keywords internal
#' @noRd
episodic_palette_derive <- function(palette) {
  backgrounds <- c(palette$surface, palette$bg)
  for (role in episodic_palette_text_roles) {
    tint <- palette[[paste0(sub("_strong$", "", role), "_tint")]]
    palette[[paste0(role, "_text")]] <- episodic_colour_readable(palette[[role]], c(backgrounds, tint))
  }
  fills <- c(
    episodic_palette_text_roles, "primary_soft", "header_navbar",
    "notice_action_needed", "notice_action_urgent",
    grep("^state_", names(palette), value = TRUE)
  )
  for (name in fills) {
    palette[[paste0(name, "_on")]] <- episodic_colour_on(palette[[name]], palette$ink)
  }
  palette$header_brand_accent <- episodic_colour_readable(
    palette$header_brand_accent,
    palette$header_navbar,
    min_ratio = 3
  )
  # Lines and marks are lifted to 3:1. Cases drawn in the house colour are
  # filled areas, and stay that colour unless it is nearly white.
  filled <- c("chart_bars", "chart_male", "chart_female", "chart_this_lane", "chart_wider_signal", "chart_this_only", "chart_other_outbreak")
  for (name in grep("^chart_", names(palette), value = TRUE)) {
    palette[[name]] <- episodic_colour_readable(
      palette[[name]],
      palette$surface,
      min_ratio = if (name %in% filled) 1.3 else 3
    )
  }
  # The house colour as a line, and the outline of an area in its soft
  # shade: only where that shade is too pale to stand on its own.
  palette$primary_line <- episodic_colour_readable(palette$primary, palette$surface, min_ratio = 3)
  palette$primary_soft_line <- if (episodic_colour_contrast(palette$primary_soft, palette$surface) >= 1.8) {
    palette$primary_soft
  } else {
    palette$primary_line
  }
  palette$chart_detection_on <- episodic_colour_on(palette$chart_detection, palette$ink)
  # A stripe that would disappear against the navigation bar above it, as
  # with a light house colour, takes the soft shade.
  vanishes <- vapply(palette$header_brand_bar, function(colour) {
    episodic_colour_contrast(colour, palette$header_navbar) < 1.15
  }, logical(1))
  palette$header_brand_bar[vanishes] <- palette$primary_soft
  # The open link and the status strip are lit with a little of the text
  # colour; where the text would not read on that, the other way.
  away <- if (identical(palette$header_navbar_on, "#FFFFFF")) "#000000" else "#FFFFFF"
  for (lit in list(c("header_navbar_lit", 0.16), c("header_navbar_strip", 0.10))) {
    part <- as.numeric(lit[2])
    colour <- episodic_colour_mix(palette$header_navbar, palette$header_navbar_on, part)
    if (episodic_colour_contrast(colour, palette$header_navbar_on) < episodic_contrast_text) {
      colour <- episodic_colour_mix(palette$header_navbar, away, part)
    }
    palette[[lit[1]]] <- colour
  }
  # The navigation bar's quieter text, the links not open and the counts:
  # a little of the bar mixed in, as far as that still reads.
  palette$header_navbar_muted <- palette$header_navbar_on
  for (part in seq(0.28, 0.04, by = -0.04)) {
    quieter <- episodic_colour_mix(palette$header_navbar_on, palette$header_navbar, part)
    if (episodic_colour_contrast(quieter, palette$header_navbar) >= episodic_contrast_text) {
      palette$header_navbar_muted <- quieter
      break
    }
  }
  palette
}

#' A hex colour's red, green and blue channels, 0 to 255
#'
#' An `#RRGGBBAA` colour's alpha is dropped: it is not part of the
#' colour's own contrast.
#' @keywords internal
#' @noRd
episodic_colour_rgb <- function(colour) {
  strtoi(substring(colour, c(2, 4, 6), c(3, 5, 7)), base = 16L)
}

#' Mix two hex colours: `t` of the way from `a` to `b`
#' @keywords internal
#' @noRd
episodic_colour_mix <- function(a, b, t) {
  rgb <- round((1 - t) * episodic_colour_rgb(a) + t * episodic_colour_rgb(b))
  sprintf("#%02X%02X%02X", rgb[1], rgb[2], rgb[3])
}

#' The text colour to write on a filled background
#'
#' White wherever it reaches `episodic_contrast_white`; otherwise `ink`
#' or white, whichever contrasts more with `background`, as long as that
#' reaches `episodic_contrast_text`; where neither does - a mid-tone red
#' sits between them - black, which reaches further than `ink` on any
#' fill light enough to defeat white.
#'
#' @param background A hex colour.
#' @param ink The palette's `ink`.
#' @return A hex colour.
#' @keywords internal
#' @noRd
episodic_colour_on <- function(background, ink) {
  if (episodic_colour_contrast(background, "#FFFFFF") >= episodic_contrast_white) {
    return("#FFFFFF")
  }
  candidates <- c(ink, "#FFFFFF")
  contrast <- vapply(
    candidates,
    function(fg) episodic_colour_contrast(background, fg),
    numeric(1)
  )
  if (max(contrast) >= episodic_contrast_text) {
    return(unname(candidates[which.max(contrast)]))
  }
  if (episodic_colour_contrast(background, "#000000") > max(contrast)) {
    return("#000000")
  }
  unname(candidates[which.max(contrast)])
}

#' A colour made readable against its backgrounds, keeping its hue
#'
#' The colour itself when it already reaches `min_ratio` against every
#' background; otherwise mixed towards black (on light backgrounds) or
#' white (on dark ones) by the least amount that reaches it, in steps of
#' 2%. A pale lilac on white becomes a deep plum, not a grey.
#'
#' @param colour A hex colour.
#' @param backgrounds One or more hex colours it is read against.
#' @param min_ratio The contrast to reach: 4 for text, 3 for large
#'   text and for lines and marks.
#' @return A hex colour.
#' @keywords internal
#' @noRd
episodic_colour_readable <- function(colour, backgrounds, min_ratio = episodic_contrast_text) {
  worst <- function(c) {
    min(vapply(backgrounds, function(b) episodic_colour_contrast(c, b), numeric(1)))
  }
  if (worst(colour) >= min_ratio) {
    return(colour)
  }
  target <- if (worst("#000000") >= worst("#FFFFFF")) "#000000" else "#FFFFFF"
  for (t in seq(0.02, 1, by = 0.02)) {
    candidate <- episodic_colour_mix(colour, target, t)
    if (worst(candidate) >= min_ratio) {
      return(candidate)
    }
  }
  target
}

#' The palette's problems as sentences
#'
#' @param problems From `episodic_palette_problems()`.
#' @param lang Language to write them in.
#' @return A character vector, one sentence per problem.
#' @keywords internal
#' @noRd
episodic_palette_problem_texts <- function(problems, lang = episodic_lang()) {
  shipped <- episodic_palette_shipped_file()
  vapply(problems, function(p) {
    # `role`, not `key`: `key` is episodic_tr()'s own first argument, the
    # translation key, and a placeholder of that name would replace it.
    episodic_tr(
      paste0("info.reference.style.", p$reason),
      role = p$key,
      value = p$value,
      default = if (is.na(p$key)) "" else shipped[[p$key]] %||% "",
      lang = lang
    )
  }, character(1))
}

#' Say, once per cron run, what is wrong with the instance palette
#'
#' The cron resolves the palette for every email and report it sends, and
#' a problem with it never stops the run (see
#' `episodic_palette_config_resolve()`), so this is where it reaches the
#' run log - and through it the Activity screen - rather than only the
#' process's own warnings.
#' @return Invisible `NULL`.
#' @keywords internal
#' @noRd
episodic_palette_trace <- function() {
  problems <- episodic_palette_problems()
  if (length(problems) == 0) {
    return(invisible(NULL))
  }
  episodic_trace(
    "EPISODIC_STYLE: ",
    paste(episodic_palette_problem_texts(problems, lang = episodic_language_fallback), collapse = " "),
    severity = "warn"
  )
  invisible(NULL)
}

#' Hand a render process the palette the renderer resolved
#'
#' A report or an email is rendered by Quarto in an R process of its own,
#' which would otherwise resolve `episodic_palette()` afresh from whatever
#' environment it inherited. The renderer puts the palette it resolved into
#' the template's data, and the template's setup chunk passes it here, so
#' every chart in the document is drawn in exactly the colours the process
#' that asked for the render was using. Every later `episodic_palette()`
#' call in that process returns it.
#'
#' @param palette A palette, as returned by `episodic_palette()`. `NULL`
#'   leaves the process resolving its own, which is what a template
#'   written before `palette` was part of its data does.
#' @return Invisible `NULL`.
#' @keywords internal
#' @noRd
episodic_palette_use <- function(palette) {
  if (is.null(palette)) {
    return(invisible(NULL))
  }
  key <- Sys.getenv("EPISODIC_STYLE", unset = NA)
  key <- if (is.na(key) || !nzchar(key)) "._default" else key
  episodic_palette_cache[[key]] <- list(palette = palette, problems = list())
  invisible(NULL)
}

#' The stripe of colours under the app header, left to right
#' @keywords internal
#' @noRd
episodic_brand_bar <- function() {
  episodic_palette()$header_brand_bar
}
