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

# The results table of the detection validation study, for the
# manuscript: EpiSODIC and every comparator at every setting fixed before
# the results were read (comparator_settings.R), every measure the
# study reports for them, with intervals, tests against EpiSODIC, and a
# chance reference, ordered by method. The best value of each measure is in blue, and a P value
# below 0.05 in bold.
#
# Writes, to data-raw/validation/results/, named after the package
# version of the study:
#   table_results_<version>.csv   the numbers, unformatted
#   table_results_<version>.html  the formatted table
#   table_results_<version>.docx  the same, for the manuscript
#   table_results_<version>.png   the same, as an image (needs webshot2
#                                 and a Chrome or Chromium)
#
# Run it from the package root after every study:
#
#   Rscript data-raw/validation/table_results.R [min_cases] [full]
#
# With "full" as the second argument it writes the full table for the
# supplementary material, table_results_full_<version>: the same rows,
# and each weekly-count method over every other lattice level and over all
# levels at once, at every setting the study measured there, and EpiSODIC
# at each level alone (level_results.R).
#
# min_cases (default 3) restricts the evaluation to outbreaks of at
# least that many cases. The main analysis is over outbreaks of 3 or
# more cases; outbreaks of 2 cases are reported in the supplementary
# material, from min_cases 2 (every generated outbreak). Any value other
# than 3 names the files table_results_<min_cases>plus_<version>. It applies to every
# part of the F-scores: to what is found and timed, and to precision,
# where a real cluster attributed to a smaller outbreak counts as
# neither reached nor false (size_filter.R). False alarms are clusters
# that were no outbreak at all, so they do not change.

suppressPackageStartupMessages(pkgload::load_all(quiet = TRUE))
results_dir <- file.path("data-raw", "validation", "results")
if (!dir.exists(results_dir)) stop("run table_results.R from the package root", call. = FALSE)
read_required <- function(file) {
  path <- file.path(results_dir, file)
  if (!file.exists(path)) stop("missing results file: ", path, call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE)
}
source(file.path("data-raw", "validation", "comparator_settings.R"))
source(file.path("data-raw", "abstract_escmid_2027", "strategies.R"))
source(file.path("data-raw", "abstract_escmid_2027", "episodic_palette.R"))
source(file.path("data-raw", "validation", "size_filter.R"))
summary_df <- read_required("summary.csv")
outbreaks <- read_required("outbreaks.csv")
comparators <- read_required("comparators.csv")
chance <- read_required("chance_reference.csv")
clusters <- read_required("clusters.csv.gz")
sizes <- study_outbreak_sizes(results_dir)

args <- commandArgs(trailingOnly = TRUE)
min_cases <- if (length(args) >= 1) suppressWarnings(as.integer(args[[1]])) else 3L
if (length(min_cases) != 1 || is.na(min_cases) || min_cases < 2) stop("min_cases must be a whole number of at least 2", call. = FALSE)
full <- length(args) >= 2
if (full && !identical(args[[2]], "full")) stop('the second argument can only be "full"', call. = FALSE)
tag <- paste0(if (full) "_full" else "", if (min_cases != 3) sprintf("_%dplus", min_cases) else "")

# The rows of the table: EpiSODIC, and one for every comparator at every
# setting.
entries <- rbind(
  data.frame(scenario = "main", strategy = "EpiSODIC", setting = "as shipped", default = TRUE, stringsAsFactors = FALSE),
  do.call(rbind, lapply(comparator_settings, function(x) {
    data.frame(scenario = x$scenario, strategy = x$strategy, setting = x$setting, default = x$default, stringsAsFactors = FALSE)
  }))
)
rownames(entries) <- NULL
entries$level <- comparators$level[match(entries$scenario, comparators$scenario)]
entries$method <- comparators$method[match(entries$scenario, comparators$scenario)]
if (full) {
  source(file.path("data-raw", "validation", "level_results.R"))
  # A setting the study did not run outside the region has no row, and the
  # table says so.
  level_settings <- Filter(function(x) x$scenario %in% comparators$scenario, comparator_level_settings)
  unmeasured <- setdiff(names(comparator_level_settings), names(level_settings))
  if (any(vapply(comparator_level_settings[unmeasured], `[[`, logical(1), "default"))) {
    stop("comparators.csv holds no result for ", paste(unmeasured, collapse = ", "), call. = FALSE)
  }
  other_levels <- do.call(rbind, lapply(level_settings, function(x) {
    data.frame(
      scenario = x$scenario, strategy = x$strategy, setting = x$setting,
      default = x$default, level = x$level, method = x$method, stringsAsFactors = FALSE
    )
  }))
  again <- study_level_results(results_dir, comparator_settings, comparator_levels, names(level_settings))
  again$entries$method <- NA_character_
  entries <- rbind(entries, other_levels, again$entries)
  rownames(entries) <- NULL
  outbreaks <- rbind(outbreaks[, names(again$outbreaks)], again$outbreaks)
  clusters <- rbind(clusters[, names(again$clusters)], again$clusters)
}
# The rows matched again have no summary of the study's own to be checked
# against; level_results.R checks its matching instead.
entries$matched_again <- if (full) entries$scenario %in% again$entries$scenario else FALSE
missing <- setdiff(entries$scenario[!entries$matched_again], comparators$scenario)
if (length(missing)) stop("comparators.csv holds no result for ", paste(missing, collapse = ", "), call. = FALSE)

# Fixed before the table was drawn: outbreaks are broken down at the
# study's size-curve boundaries (2, 3 to 4, 5 or more cases), timeliness
# is read at 14 days (two weekly runs), a Kaplan-Meier median resting on
# fewer than 10 outbreaks still at risk is flagged, not dropped, and
# tests against EpiSODIC are Holm-adjusted over every comparator row of
# the table within each measure.
size_bins <- data.frame(from = c(2L, 3L, 5L), to = c(2L, 4L, NA_integer_))
size_bins <- size_bins[is.na(size_bins$to) | size_bins$to >= min_cases, , drop = FALSE]
size_bins$from <- pmax(size_bins$from, min_cases)
horizon_days <- 14
min_at_risk <- 10L

overall <- function(scenario, metric, group) {
  row <- summary_df[
    summary_df$scenario == scenario & summary_df$group_type == "overall" &
      summary_df$metric == metric & summary_df$group == group, ,
    drop = FALSE
  ]
  if (nrow(row) != 1) stop("summary.csv holds no single row for ", scenario, " / ", metric, " / ", group, call. = FALSE)
  row
}

f_beta <- function(found, precision, beta) {
  ifelse(
    found + precision > 0,
    (1 + beta^2) * found * precision / (beta^2 * precision + found),
    NA_real_
  )
}

watches <- c(
  lattice = "All levels, ward to region",
  region = "Region", area = "Each area", institution = "Each institution", ward = "Each ward",
  all = "All levels at once"
)
# The scan and the same-place rule both watch places, not a level.
watches_of <- function(method, level) {
  switch(if (is.na(method)) "" else method,
    scan = "Places and their wards",
    same_place = "Each place",
    if (level %in% names(watches)) watches[[level]] else stop("no name for level ", level, call. = FALSE)
  )
}

reference <- outbreaks[outbreaks$scenario == "main", , drop = FALSE]
per_strategy <- lapply(seq_len(nrow(entries)), function(i) {
  scenario <- entries$scenario[[i]]
  on_board <- scenario == "main"
  matched_again <- entries$matched_again[[i]]
  if (!matched_again && sum(comparators$scenario == scenario) != 1) stop("no single row in comparators.csv for ", scenario, call. = FALSE)
  # A row matched again is read over the outbreaks and runs of the study
  # itself, which those of `main` stand for.
  source_scenario <- if (matched_again) "main" else scenario
  found_all <- overall(source_scenario, "sensitivity", "all outbreaks")
  runs_rows <- summary_df[summary_df$scenario == source_scenario, , drop = FALSE]
  runs <- unique(runs_rows$n_runs * runs_rows$n_seeds_total)
  if (length(runs) != 1) stop("cannot resolve the runs of ", scenario, call. = FALSE)

  every <- outbreaks[outbreaks$scenario == scenario, , drop = FALSE]
  if (nrow(every) != found_all$denominator || (!matched_again && sum(every$detected) != found_all$numerator)) {
    stop("outbreaks.csv and summary.csv disagree for ", scenario, call. = FALSE)
  }
  # The tests pair outbreaks across strategies by row, so the rows must
  # be the same outbreaks in the same order.
  if (!identical(every$outbreak_id, reference$outbreak_id) || !identical(every$n_cases, reference$n_cases) ||
    !identical(every$first_day, reference$first_day)) {
    stop("the outbreaks of ", scenario, " do not pair with EpiSODIC's", call. = FALSE)
  }
  keep <- every$n_cases >= min_cases
  mine <- every[keep, , drop = FALSE]
  found_ci <- stats::binom.test(sum(mine$detected), nrow(mine))$conf.int

  precision <- if (matched_again && !any(clusters$scenario == scenario)) {
    # EpiSODIC raised no cluster at this level: no false alarm, and a
    # precision without denominator.
    list(reached = 0L, false_alarms = 0L, estimate = NA_real_, ci_low = NA_real_, ci_high = NA_real_)
  } else {
    study_precision(clusters, sizes, scenario, on_board, min_cases)
  }
  if (!matched_again) {
    false_alarms <- overall(
      scenario, "false_alarms",
      if (on_board) "clusters left after lattice suppression" else "all clusters raised"
    )
    precision_all <- overall(
      scenario, "ppv",
      if (on_board) "each outbreak counted once, after lattice suppression" else "each outbreak counted once"
    )
    check <- study_precision(clusters, sizes, scenario, on_board, 2L)
    if (check$reached != precision_all$numerator || check$reached + check$false_alarms != precision_all$denominator ||
      check$false_alarms != false_alarms$numerator) {
      stop("size_filter.R does not reproduce the study's precision for ", scenario, call. = FALSE)
    }
  }

  # The censored curve over the outbreaks counted, by the study's own
  # estimator, so the timing at any threshold is computed as the study's.
  curve <- episodic_validation_km_from(mine)
  km_median <- episodic_validation_km_median(curve)
  if (min_cases == 2 && !matched_again && !identical(
    km_median,
    overall(scenario, "time_to_detection_km_median", "outbreaks that began inside the window, misses censored")$estimate
  )) {
    stop("the Kaplan-Meier median of ", scenario, " does not reproduce the study's", call. = FALSE)
  }
  by_horizon <- curve[curve$time <= horizon_days, , drop = FALSE]
  within <- if (nrow(by_horizon) == 0) NA_real_ else by_horizon$detected[nrow(by_horizon)]
  at_median <- if (is.na(km_median)) NA_integer_ else curve$n_risk[curve$time == km_median][1]

  fa_ci <- stats::poisson.test(precision$false_alarms)$conf.int
  found_share <- mean(mine$detected)
  row <- data.frame(
    scenario = scenario,
    strategy = entries$strategy[[i]],
    setting = entries$setting[[i]],
    default_setting = entries$default[[i]],
    watches = watches_of(entries$method[[i]], entries$level[[i]]),
    min_cases = min_cases,
    outbreaks = nrow(mine),
    found = sum(mine$detected),
    found_share = found_share,
    found_ci_low = found_ci[1],
    found_ci_high = found_ci[2],
    found_recall_only = sum(mine$detected_recall_only),
    found_within_horizon = within,
    km_median_days = km_median,
    km_at_risk_at_median = at_median,
    precision = precision$estimate,
    precision_ci_low = precision$ci_low,
    precision_ci_high = precision$ci_high,
    reached = precision$reached,
    false_alarms = precision$false_alarms,
    runs = runs,
    false_alarms_per_100_runs = 100 * precision$false_alarms / runs,
    false_alarms_per_100_runs_ci_low = 100 * fa_ci[1] / runs,
    false_alarms_per_100_runs_ci_high = 100 * fa_ci[2] / runs,
    f2 = f_beta(found_share, precision$estimate, 2),
    f1 = f_beta(found_share, precision$estimate, 1),
    package_version = found_all$package_version,
    config_hash = found_all$config_hash,
    n_seeds = found_all$n_seeds_total,
    stringsAsFactors = FALSE
  )
  for (b in seq_len(nrow(size_bins))) {
    inside <- mine$n_cases >= size_bins$from[b] & (is.na(size_bins$to[b]) | mine$n_cases <= size_bins$to[b])
    row[[sprintf("size_%d_found", b)]] <- sum(mine$detected[inside])
    row[[sprintf("size_%d_outbreaks", b)]] <- sum(inside)
  }
  list(row = row, detected = mine$detected, prospective = mine[mine$fully_prospective, , drop = FALSE])
})
rows <- do.call(rbind, lapply(per_strategy, `[[`, "row"))
if (length(unique(rows$outbreaks)) != 1 || length(unique(rows$runs)) != 1) {
  stop("strategies were not measured on the same outbreaks and runs", call. = FALSE)
}
if (length(unique(rows$package_version)) != 1) stop("the results mix package versions", call. = FALSE)

# ---- tests against EpiSODIC ----
# Outbreaks found: exact McNemar on the same outbreaks, paired (an exact
# binomial test on the discordant pairs; none discordant, no test).
# Timing: log-rank over the outbreaks that began inside the window,
# misses censored. Precision: Fisher's exact test, the two strategies'
# clusters being different alarms. False alarms: exact Poisson rate
# test over the same runs. Holm-adjusted over the comparator rows.
# EpiSODIC at one level is part of the reference itself and is not tested.
ep <- per_strategy[[which(entries$scenario == "main")]]
time_of <- function(d) ifelse(d$detected, d$delay_from_first, d$censor_days)
tests <- do.call(rbind, lapply(seq_along(per_strategy), function(i) {
  if (entries$strategy[[i]] == "EpiSODIC") {
    return(data.frame(scenario = entries$scenario[[i]], p_found = NA_real_, p_time = NA_real_, p_precision = NA_real_, p_false_alarms = NA_real_))
  }
  other <- per_strategy[[i]]
  only_ep <- sum(ep$detected & !other$detected)
  only_other <- sum(!ep$detected & other$detected)
  p_found <- if (only_ep + only_other == 0) NA_real_ else stats::binom.test(only_ep, only_ep + only_other)$p.value
  both <- rbind(
    data.frame(time = time_of(ep$prospective), event = ep$prospective$detected, group = "EpiSODIC"),
    data.frame(time = time_of(other$prospective), event = other$prospective$detected, group = "other")
  )
  logrank <- survival::survdiff(survival::Surv(time, event) ~ group, data = both)
  p_time <- stats::pchisq(logrank$chisq, df = 1, lower.tail = FALSE)
  a <- ep$row
  b <- other$row
  # No alarm, no precision to compare.
  p_precision <- if (b$reached + b$false_alarms == 0) {
    NA_real_
  } else {
    stats::fisher.test(matrix(c(a$reached, a$false_alarms, b$reached, b$false_alarms), nrow = 2))$p.value
  }
  p_false_alarms <- stats::poisson.test(c(a$false_alarms, b$false_alarms), c(a$runs, b$runs))$p.value
  data.frame(scenario = entries$scenario[[i]], p_found = p_found, p_time = p_time, p_precision = p_precision, p_false_alarms = p_false_alarms)
}))
for (column in c("p_found", "p_time", "p_precision", "p_false_alarms")) {
  tests[[column]] <- stats::p.adjust(tests[[column]], method = "holm")
}
rows <- merge(rows, tests, by = "scenario", sort = FALSE)
# By method; within a method the reading over all levels, then the levels
# from large to small, and the settings from lenient to strict.
position <- match(rows$scenario, entries$scenario)
from_large <- match(entries$level[position], c("lattice", "region", "area", "institution", "ward", "all"), nomatch = 0L)
rows <- rows[order(tolower(rows$strategy), from_large, position), ]
rownames(rows) <- NULL
version <- rows$package_version[1]
utils::write.csv(rows, file.path(results_dir, sprintf("table_results%s_%s.csv", tag, version)), row.names = FALSE)

# ---- the formatted table ----
num <- function(x, digits = 0) episodic_format_number(x, digits = digits, fixed = TRUE, lang = "en")
# A share of the 204 outbreaks moves in steps of half a percentage point
# and carries one decimal; precision, out of fewer than 200, whole ones.
pct1 <- function(x) paste0(num(100 * x, 1), "%")
pct0 <- function(x) paste0(num(100 * x), "%")
ci <- function(low, high, f) sprintf("%s to %s", f(low), f(high))
dash <- "–"
p_text <- function(p) {
  ifelse(is.na(p), dash, ifelse(p < 0.001, "<0.001", num(p, 3)))
}
is_ep <- rows$scenario == "main"
own <- rows$strategy == "EpiSODIC"

shown <- data.frame(
  strategy = ifelse(own, rows$strategy, paste0(rows$strategy, ", ", short_setting(rows$setting))),
  watches = rows$watches,
  found = sprintf("%s (%s)", rows$found, pct1(rows$found_share)),
  found_ci = ci(rows$found_ci_low, rows$found_ci_high, pct1),
  found_p = ifelse(is_ep, "ref.", p_text(rows$p_found)),
  recall_only = sprintf("%s (%s)", rows$found_recall_only, pct1(rows$found_recall_only / rows$outbreaks)),
  stringsAsFactors = FALSE
)
size_columns <- sprintf("size_%d", seq_len(nrow(size_bins)))
for (b in seq_len(nrow(size_bins))) {
  size_found <- rows[[sprintf("size_%d_found", b)]]
  size_outbreaks <- rows[[sprintf("size_%d_outbreaks", b)]]
  size_pct <- if (size_outbreaks[1] >= 200) pct1 else pct0
  shown[[size_columns[b]]] <- sprintf("%s/%s (%s)", size_found, size_outbreaks, size_pct(size_found / size_outbreaks))
}
shown$within <- ifelse(is.na(rows$found_within_horizon), dash, pct1(rows$found_within_horizon))
shown$median <- ifelse(
  is.na(rows$km_median_days),
  "not reached",
  paste0(num(rows$km_median_days), ifelse(rows$km_at_risk_at_median < min_at_risk, "†", ""))
)
shown$time_p <- ifelse(is_ep, "ref.", p_text(rows$p_time))
shown$precision <- ifelse(is.na(rows$precision), dash, pct0(rows$precision))
shown$precision_ci <- ifelse(is.na(rows$precision), dash, ci(rows$precision_ci_low, rows$precision_ci_high, pct0))
shown$precision_p <- ifelse(is_ep, "ref.", p_text(rows$p_precision))
shown$false_alarms <- num(rows$false_alarms_per_100_runs, 1)
shown$false_alarms_ci <- ci(rows$false_alarms_per_100_runs_ci_low, rows$false_alarms_per_100_runs_ci_high, function(x) num(x, 1))
shown$false_alarms_p <- ifelse(is_ep, "ref.", p_text(rows$p_false_alarms))
shown$f2 <- ifelse(is.na(rows$f2), dash, num(rows$f2, 2))
shown$f1 <- ifelse(is.na(rows$f1), dash, num(rows$f1, 2))

# The best value of each measure, ties included, whichever row holds it
# (the chance reference is not a contender). An interval is marked with
# its estimate. No alarm at all is not the fewest false alarms.
best <- list(
  found = rows$found == max(rows$found),
  recall_only = rows$found_recall_only == max(rows$found_recall_only),
  within = !is.na(rows$found_within_horizon) & rows$found_within_horizon == max(rows$found_within_horizon, na.rm = TRUE),
  median = !is.na(rows$km_median_days) & rows$km_median_days == min(rows$km_median_days, na.rm = TRUE),
  precision = rows$precision %in% max(rows$precision, na.rm = TRUE),
  false_alarms = !is.na(rows$precision) & rows$false_alarms == min(rows$false_alarms[!is.na(rows$precision)]),
  f2 = round(rows$f2, 2) %in% max(round(rows$f2, 2), na.rm = TRUE),
  f1 = round(rows$f1, 2) %in% max(round(rows$f1, 2), na.rm = TRUE)
)
for (measure in c("found", "precision", "false_alarms")) best[[paste0(measure, "_ci")]] <- best[[measure]]
for (b in seq_len(nrow(size_bins))) {
  found_b <- rows[[sprintf("size_%d_found", b)]]
  best[[size_columns[b]]] <- found_b == max(found_b)
}

# Chance: as many alarms as EpiSODIC at the same levels and pathogens,
# each at a random place and week. Its intervals are the middle 95% of
# draws, its shares means over draws, so no counts are shown.
chance_value <- function(base, part = "") {
  column <- if (min_cases == 2) paste0(base, part) else sprintf("%s_%dplus%s", base, min_cases, part)
  if (!column %in% names(chance)) {
    stop("chance_reference.csv carries no ", column, "; re-run chance_reference.R", call. = FALSE)
  }
  chance[[column]]
}
chance_found <- chance_value("sensitivity")
chance_precision <- chance_value("ppv_once")
chance_row <- shown[1, , drop = FALSE]
chance_row[1, ] <- dash
chance_row$strategy <- "Chance reference"
chance_row$watches <- "As EpiSODIC, at random"
chance_row$found <- pct1(chance_found)
chance_row$found_ci <- ci(chance_value("sensitivity", "_low"), chance_value("sensitivity", "_high"), pct1)
if ("sensitivity_5plus" %in% names(chance) && any(size_bins$from == 5L)) {
  chance_row[[size_columns[size_bins$from == 5L]]] <- pct1(chance$sensitivity_5plus)
}
chance_row$precision <- pct0(chance_precision)
chance_row$precision_ci <- ci(chance_value("ppv_once", "_low"), chance_value("ppv_once", "_high"), pct0)
chance_row$f2 <- num(f_beta(chance_found, chance_precision, 2), 2)
chance_row$f1 <- num(f_beta(chance_found, chance_precision, 1), 2)
shown <- rbind(shown, chance_row)

n <- rows$outbreaks[1]
size_label <- function(b) {
  if (is.na(size_bins$to[b])) {
    sprintf("%d+ cases", size_bins$from[b])
  } else if (size_bins$from[b] == size_bins$to[b]) {
    sprintf("%d cases", size_bins$from[b])
  } else {
    sprintf("%d%s%d cases", size_bins$from[b], dash, size_bins$to[b])
  }
}
labels <- list(
  strategy = "Method",
  watches = "Watches",
  found = "n (%)",
  found_ci = "95% CI",
  found_p = "Pʰ",
  recall_only = "Recall onlyᵇ",
  within = sprintf("Within %d daysᶜ", horizon_days),
  median = "Median, daysᵈ",
  time_p = "Pʰ",
  precision = "%ᵉ",
  precision_ci = "95% CI",
  precision_p = "Pʰ",
  false_alarms = "Per 100 runsᶠ",
  false_alarms_ci = "95% CI",
  false_alarms_p = "Pʰ",
  f2 = "F2",
  f1 = "F1"
)
for (b in seq_len(nrow(size_bins))) labels[[size_columns[b]]] <- size_label(b)

compared_with <- sprintf(
  "%s comparators",
  c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")[length(unique(rows$strategy)) - 1]
)
# One colour for the best of each measure, dark enough to read as text.
style <- episodic_style(file.path("inst", "config", "episodic_default_style.yaml"))
accent <- episodic_colour_readable(style$primary_bright, "#FFFFFF", min_ratio = 4.5)

table <- gt::gt(shown) |>
  gt::tab_header(
    title = sprintf("Detection of %d generated outbreaks%s by EpiSODIC and %s%s", n, if (min_cases > 2) sprintf(" of %d or more cases", min_cases) else "", compared_with, if (full) ", at every setting and lattice level measured" else ""),
    subtitle = sprintf(
      "%d simulated regions, %d weekly runs each (%s runs in all); best value of each measure in blue, P < 0.05 in bold",
      rows$n_seeds[1], rows$runs[1] / rows$n_seeds[1], num(rows$runs[1])
    )
  ) |>
  gt::cols_label(.list = labels) |>
  gt::tab_spanner(label = "Outbreaks foundᵃ", columns = c("found", "found_ci", "found_p", "recall_only", size_columns)) |>
  gt::tab_spanner(label = "Timeliness", columns = c(within, median, time_p)) |>
  gt::tab_spanner(label = "Precision", columns = c(precision, precision_ci, precision_p)) |>
  gt::tab_spanner(label = "False alarms", columns = c(false_alarms, false_alarms_ci, false_alarms_p)) |>
  gt::tab_spanner(label = "Overallᵍ", columns = c(f2, f1)) |>
  gt::cols_align(align = "left", columns = c(strategy, watches)) |>
  gt::cols_align(align = "right", columns = -c(strategy, watches)) |>
  gt::tab_style(style = gt::cell_text(whitespace = "nowrap"), locations = gt::cells_body()) |>
  gt::tab_style(
    style = gt::cell_text(style = "italic"),
    locations = gt::cells_body(rows = shown$strategy == "Chance reference")
  )
for (column in names(best)) {
  if (any(best[[column]])) {
    table <- gt::tab_style(
      table,
      style = gt::cell_text(color = accent),
      locations = gt::cells_body(columns = column, rows = which(best[[column]]))
    )
  }
}
significant <- list(
  found_p = rows$p_found, time_p = rows$p_time,
  precision_p = rows$p_precision, false_alarms_p = rows$p_false_alarms
)
for (column in names(significant)) {
  below <- which(significant[[column]] < 0.05)
  if (length(below)) {
    table <- gt::tab_style(
      table,
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_body(columns = column, rows = below)
    )
  }
}
table <- table |>
  # One source note per footnote, in plain text with Unicode superscript
  # marks, so the Word version carries them as the HTML one does.
  gt::tab_source_note(paste0(
    "ᵃ Strict: one cluster holds at least half of the outbreak's cases and is itself at least half that outbreak. ",
    "Matched on case sets, never on overlapping dates; 95% CI exact (Clopper-Pearson). By size: found over present.",
    if (min_cases > 2) {
      sprintf(
        " Outbreaks of fewer than %d cases are left out of the evaluation: of what is found and timed, and of precision, where a real cluster attributed to one counts as neither reached nor false. False alarms, clusters that were no outbreak, are unchanged.",
        min_cases
      )
    } else {
      ""
    }
  )) |>
  gt::tab_source_note("ᵇ One cluster holds at least half of the outbreak, whatever else it holds.") |>
  gt::tab_source_note(paste0(
    sprintf("ᶜ Share of outbreaks detected within %d days of their first case, Kaplan-Meier, outbreaks never detected censored. ", horizon_days),
    "Detection is the first weekly run at which any cluster on the board, as it stood that day, met the strict rule. ",
    "It can exceed the share found, because an outbreak that began late in the window is censored rather than counted as missed."
  )) |>
  gt::tab_source_note(paste0(
    "ᵈ Kaplan-Meier median from the first case; not reached when fewer than half the outbreaks were ever detected. ",
    sprintf("† Rests on fewer than %d outbreaks still at risk.", min_at_risk)
  )) |>
  gt::tab_source_note(paste0(
    "ᵉ Each outbreak counted once: outbreaks reached over outbreaks reached plus false alarms. ",
    "A cluster is real when at least half its cases belong to seeded outbreaks. EpiSODIC as its board shows it, after lattice suppression; ",
    "the comparators have no lattice suppression. Clusters raised by the season detector (MEM) alone are season signals, counted as neither."
  )) |>
  gt::tab_source_note("ᶠ Clusters that were no outbreak, per 100 weekly runs; 95% CI exact Poisson.") |>
  gt::tab_source_note(
    "ᵍ F-beta of the share found and precision. F2, the main measure, weighs finding an outbreak twice as heavily as precision, because a missed outbreak costs infection prevention more than a false alarm; F1 weighs them equally."
  ) |>
  gt::tab_source_note(paste0(
    sprintf("ʰ Against EpiSODIC (ref.), Holm-adjusted over the %d comparator rows within each measure. ", sum(!own)),
    "Outbreaks found: exact McNemar test, paired on the same outbreaks. Timeliness: log-rank test, outbreaks never detected censored. ",
    "Precision: Fisher's exact test. False alarms: exact Poisson rate test over the same weekly runs. The F-scores are not tested."
  )) |>
  gt::tab_source_note(if (full) {
    paste0(
      "All levels at once: the clusters the method raised over the region, the areas, the institutions and the wards read as one board, every one of them counted; an outbreak counts once. ",
      "EpiSODIC at one level: every cluster it raised there, whether or not lattice suppression kept it off the board. ",
      "Of its detectors only Farrington watches areas, and only those with a median of at least one case a week; it raised none there. ",
      if (length(unmeasured)) "Outside the region each method was measured at its default setting only."
    )
  } else {
    "Results over the other lattice levels are in the supplementary table."
  }) |>
  gt::tab_source_note("α: significance level; SD: standard deviations; k and h: reference value and decision boundary.") |>
  gt::tab_source_note(paste0(
    "Chance reference: as many alarms as EpiSODIC raised, at the same levels and pathogens, each at a random place and week; ",
    sprintf("means and the middle 95%% of %d draws.", chance$n_draws)
  )) |>
  gt::tab_source_note(sprintf(
    "EpiSODIC %s, configuration hash %s; synthetic data, %d outbreaks drawn from a model that encodes no detector's trigger.",
    version, substr(rows$config_hash[rows$scenario == "main"], 1, 10), n
  )) |>
  gt::tab_options(
    # A face whose bold figures are as wide as its regular ones, so the
    # columns stay aligned.
    table.font.names = c("Arial", "Helvetica", "sans-serif"),
    table.font.size = gt::px(12),
    heading.title.font.size = gt::px(15),
    heading.subtitle.font.size = gt::px(12),
    heading.align = "left",
    source_notes.font.size = gt::px(10),
    data_row.padding = gt::px(3),
    column_labels.font.weight = "bold"
  )

gt::gtsave(table, normalizePath(file.path(results_dir, sprintf("table_results%s_%s.html", tag, version)), mustWork = FALSE))
gt::gtsave(table, normalizePath(file.path(results_dir, sprintf("table_results%s_%s.docx", tag, version)), mustWork = FALSE))
if (!requireNamespace("webshot2", quietly = TRUE)) {
  stop("the PNG of the table needs the webshot2 package", call. = FALSE)
}
# Shot from the HTML just written beside it, not from a copy in the
# session's temporary folder, which a confined browser (Ubuntu's snap
# Chromium) cannot read and then renders as an empty page. The shot is
# checked, since webshot2 reports a failed shot only as a warning.
html_path <- normalizePath(file.path(results_dir, sprintf("table_results%s_%s.html", tag, version)))
png_path <- normalizePath(file.path(results_dir, sprintf("table_results%s_%s.png", tag, version)), mustWork = FALSE)
if (file.exists(png_path)) file.remove(png_path)
suppressMessages(webshot2::webshot(
  url = paste0("file://", html_path),
  file = png_path,
  selector = "table",
  # Wide enough that the table is not cut at the right edge.
  vwidth = 1900,
  zoom = 2,
  expand = 10,
  quiet = TRUE
))
if (!file.exists(png_path) || file.size(png_path) == 0) {
  stop("the PNG of the table was not written: ", png_path, call. = FALSE)
}
message("wrote table_results", tag, "_", version, ".csv, .html, .docx and .png to ", results_dir)
