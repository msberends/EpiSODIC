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
# manuscript: EpiSODIC and the strategies fixed before the results were
# read (data-raw/abstract_escmid_2027/strategies.R), every measure the
# study reports for them, with intervals, and a chance reference.
#
# Writes, to data-raw/validation/results/, named after the package
# version of the study:
#   table_results_<version>.csv   the numbers, unformatted
#   table_results_<version>.html  the formatted table
#   table_results_<version>.docx  the same, for the manuscript
#
# Run it from the package root after every study:
#
#   Rscript data-raw/validation/table_results.R [min_cases]
#
# min_cases (default 2, every generated outbreak) restricts the
# evaluation to outbreaks of at least that many cases, and names the
# files table_results_<min_cases>plus_<version>. It applies to every
# part of the F-scores: to what is found and timed, and to precision,
# where a real cluster attributed to a smaller outbreak counts as
# neither reached nor false (size_filter.R). False alarms are clusters
# that were no outbreak at all, so they do not change. The chance
# reference must have been drawn at the same threshold
# (chance_reference.R's size_thresholds).

suppressPackageStartupMessages(pkgload::load_all(quiet = TRUE))
results_dir <- file.path("data-raw", "validation", "results")
if (!dir.exists(results_dir)) stop("run table_results.R from the package root", call. = FALSE)
read_required <- function(file) {
  path <- file.path(results_dir, file)
  if (!file.exists(path)) stop("missing results file: ", path, call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE)
}
source(file.path("data-raw", "abstract_escmid_2027", "strategies.R"))
summary_df <- read_required("summary.csv")
outbreaks <- read_required("outbreaks.csv")
km <- read_required("time_to_detection_km.csv")
comparators <- read_required("comparators.csv")
chance <- read_required("chance_reference.csv")
clusters <- read_required("clusters.csv")
source(file.path("data-raw", "validation", "size_filter.R"))
sizes <- study_outbreak_sizes(results_dir)

args <- commandArgs(trailingOnly = TRUE)
min_cases <- if (length(args) >= 1) suppressWarnings(as.integer(args[[1]])) else 2L
if (length(min_cases) != 1 || is.na(min_cases) || min_cases < 2) stop("min_cases must be a whole number of at least 2", call. = FALSE)
tag <- if (min_cases > 2) sprintf("_%dplus", min_cases) else ""

# Fixed before the table was drawn: an outbreak counts as small below
# five cases (the bin boundary of the study's size curves), timeliness is
# read at 14 days (two weekly runs), and a Kaplan-Meier median resting on
# fewer than 10 outbreaks still at risk is flagged, not dropped.
small_below <- 5L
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

false_alarms_count <- function(scenario, on_board) {
  overall(
    scenario, "false_alarms",
    if (on_board) "clusters left after lattice suppression" else "all clusters raised"
  )$numerator
}

f_beta <- function(found, precision, beta) {
  ifelse(
    found + precision > 0,
    (1 + beta^2) * found * precision / (beta^2 * precision + found),
    NA_real_
  )
}

watches <- c(
  episodic = "All levels, ward to region",
  farrington = "Region", shewhart = "Region", ears_c1 = "Region", cusum = "Region",
  scan = "Places and their wards", same_place = "Each place"
)

rows <- do.call(rbind, lapply(seq_len(nrow(strategies)), function(i) {
  scenario <- strategies$scenario[[i]]
  on_board <- scenario == "main"
  method <- comparators$method[comparators$scenario == scenario]
  if (length(method) != 1 || !method %in% names(watches)) stop("no method for ", scenario, call. = FALSE)
  found <- overall(scenario, "sensitivity", "all outbreaks")
  precision_all <- overall(
    scenario, "ppv",
    if (on_board) "each outbreak counted once, after lattice suppression" else "each outbreak counted once"
  )
  precision <- study_precision(clusters, sizes, scenario, on_board, min_cases)
  check <- study_precision(clusters, sizes, scenario, on_board, 2L)
  if (check$reached != precision_all$numerator || check$reached + check$false_alarms != precision_all$denominator) {
    stop("size_filter.R does not reproduce the study's precision for ", scenario, call. = FALSE)
  }
  if (check$false_alarms != false_alarms_count(scenario, on_board)) {
    stop("size_filter.R and summary.csv count different false alarms for ", scenario, call. = FALSE)
  }
  false_alarms <- overall(
    scenario, "false_alarms",
    if (on_board) "clusters left after lattice suppression" else "all clusters raised"
  )
  km_median_all <- overall(scenario, "time_to_detection_km_median", "outbreaks that began inside the window, misses censored")
  runs_rows <- summary_df[summary_df$scenario == scenario, , drop = FALSE]
  runs <- unique(runs_rows$n_runs * runs_rows$n_seeds_total)
  if (length(runs) != 1) stop("cannot resolve the runs of ", scenario, call. = FALSE)

  every <- outbreaks[outbreaks$scenario == scenario, , drop = FALSE]
  if (nrow(every) != found$denominator || sum(every$detected) != found$numerator) {
    stop("outbreaks.csv and summary.csv disagree for ", scenario, call. = FALSE)
  }
  mine <- every[every$n_cases >= min_cases, , drop = FALSE]
  if (nrow(mine) == 0) stop("no outbreak of ", min_cases, "+ cases for ", scenario, call. = FALSE)
  found_ci <- stats::binom.test(sum(mine$detected), nrow(mine))$conf.int
  small <- mine$n_cases < small_below

  # The censored curve over the outbreaks counted, by the study's own
  # estimator, so the timing at any threshold is computed as the study's.
  curve <- episodic_validation_km_from(mine)
  km_median <- episodic_validation_km_median(curve)
  if (min_cases == 2 && !identical(km_median, km_median_all$estimate)) {
    stop("the Kaplan-Meier median of ", scenario, " does not reproduce the study's", call. = FALSE)
  }
  by_horizon <- curve[curve$time <= horizon_days, , drop = FALSE]
  within <- if (nrow(by_horizon) == 0) NA_real_ else by_horizon$detected[nrow(by_horizon)]
  at_median <- if (is.na(km_median)) NA_integer_ else curve$n_risk[curve$time == km_median][1]

  fa_ci <- stats::poisson.test(false_alarms$numerator)$conf.int
  data.frame(
    scenario = scenario,
    strategy = strategies$label[[i]],
    watches = unname(watches[method]),
    min_cases = min_cases,
    outbreaks = nrow(mine),
    found = sum(mine$detected),
    found_share = mean(mine$detected),
    found_ci_low = found_ci[1],
    found_ci_high = found_ci[2],
    found_recall_only = sum(mine$detected_recall_only),
    small_found = sum(mine$detected[small]),
    small_outbreaks = sum(small),
    large_found = sum(mine$detected[!small]),
    large_outbreaks = sum(!small),
    found_within_horizon = within,
    km_median_days = km_median,
    km_at_risk_at_median = at_median,
    precision = precision$estimate,
    precision_ci_low = precision$ci_low,
    precision_ci_high = precision$ci_high,
    false_alarms = false_alarms$numerator,
    runs = runs,
    false_alarms_per_100_runs = 100 * false_alarms$numerator / runs,
    false_alarms_per_100_runs_ci_low = 100 * fa_ci[1] / runs,
    false_alarms_per_100_runs_ci_high = 100 * fa_ci[2] / runs,
    f2 = f_beta(mean(mine$detected), precision$estimate, 2),
    f1 = f_beta(mean(mine$detected), precision$estimate, 1),
    f05 = f_beta(mean(mine$detected), precision$estimate, 0.5),
    package_version = found$package_version,
    config_hash = found$config_hash,
    n_seeds = found$n_seeds_total,
    stringsAsFactors = FALSE
  )
}))
if (length(unique(rows$outbreaks)) != 1 || length(unique(rows$runs)) != 1) {
  stop("strategies were not measured on the same outbreaks and runs", call. = FALSE)
}
if (length(unique(rows$package_version)) != 1) stop("the results mix package versions", call. = FALSE)
rows <- rows[order(-rows$f2), ]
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

shown <- data.frame(
  strategy = rows$strategy,
  watches = rows$watches,
  found = sprintf("%s (%s)", rows$found, pct1(rows$found_share)),
  found_ci = ci(rows$found_ci_low, rows$found_ci_high, pct1),
  recall_only = sprintf("%s (%s)", rows$found_recall_only, pct1(rows$found_recall_only / rows$outbreaks)),
  small = sprintf("%s/%s", rows$small_found, rows$small_outbreaks),
  large = sprintf("%s/%s", rows$large_found, rows$large_outbreaks),
  within = ifelse(is.na(rows$found_within_horizon), dash, pct1(rows$found_within_horizon)),
  median = ifelse(
    is.na(rows$km_median_days),
    "not reached",
    paste0(num(rows$km_median_days), ifelse(rows$km_at_risk_at_median < min_at_risk, "†", ""))
  ),
  precision = pct0(rows$precision),
  precision_ci = ci(rows$precision_ci_low, rows$precision_ci_high, pct0),
  false_alarms = num(rows$false_alarms_per_100_runs, 1),
  false_alarms_ci = ci(rows$false_alarms_per_100_runs_ci_low, rows$false_alarms_per_100_runs_ci_high, function(x) num(x, 1)),
  f2 = num(rows$f2, 2),
  f1 = num(rows$f1, 2),
  f05 = num(rows$f05, 2),
  stringsAsFactors = FALSE
)

# Chance: as many alarms as EpiSODIC at the same levels and pathogens,
# each at a random place and week. Its intervals are the middle 95% of
# draws, its shares means over draws, so no counts are shown.
chance_share <- function(k, part = "") {
  column <- if (k == 2) paste0("sensitivity", part) else sprintf("sensitivity_%dplus%s", k, part)
  if (!column %in% names(chance)) {
    stop("chance_reference.csv carries no share found at ", k, "+ cases; add it to chance_reference.R's size_thresholds", call. = FALSE)
  }
  chance[[column]]
}
chance_found <- chance_share(min_cases)
chance_precision <- function(part = "") {
  column <- if (min_cases == 2) paste0("ppv_once", part) else sprintf("ppv_once_%dplus%s", min_cases, part)
  if (!column %in% names(chance)) {
    stop("chance_reference.csv carries no precision at ", min_cases, "+ cases; re-run chance_reference.R", call. = FALSE)
  }
  chance[[column]]
}
shown <- rbind(shown, data.frame(
  strategy = "Chance reference",
  watches = "As EpiSODIC, at random",
  found = pct1(chance_found),
  found_ci = ci(chance_share(min_cases, "_low"), chance_share(min_cases, "_high"), pct1),
  recall_only = dash,
  small = dash,
  large = pct1(chance_share(small_below)),
  within = dash,
  median = dash,
  precision = pct0(chance_precision()),
  precision_ci = ci(chance_precision("_low"), chance_precision("_high"), pct0),
  false_alarms = dash,
  false_alarms_ci = dash,
  f2 = num(f_beta(chance_found, chance_precision(), 2), 2),
  f1 = num(f_beta(chance_found, chance_precision(), 1), 2),
  f05 = num(f_beta(chance_found, chance_precision(), 0.5), 2),
  stringsAsFactors = FALSE
))

n <- rows$outbreaks[1]
table <- gt::gt(shown) |>
  gt::tab_header(
    title = if (min_cases > 2) {
      sprintf("Detection of %d generated outbreaks of %d or more cases by EpiSODIC and seven comparators", n, min_cases)
    } else {
      sprintf("Detection of %d generated outbreaks by EpiSODIC and seven comparators", n)
    },
    subtitle = sprintf(
      "%d simulated regions, %d weekly runs each (%s runs in all); ordered by F2",
      rows$n_seeds[1], rows$runs[1] / rows$n_seeds[1], num(rows$runs[1])
    )
  ) |>
  gt::cols_label(
    strategy = "Method",
    watches = "Watches",
    found = "n (%)",
    found_ci = "95% CI",
    recall_only = "Recall only\u1d47",
    small = sprintf("%d%s%d cases", min_cases, dash, small_below - 1),
    large = sprintf("%d+ cases", small_below),
    within = sprintf("Within %d days\u1d9c", horizon_days),
    median = "Median, days\u1d48",
    precision = "%\u1d49",
    precision_ci = "95% CI",
    false_alarms = "Per 100 runs\u1da0",
    false_alarms_ci = "95% CI",
    f2 = "F2",
    f1 = "F1",
    f05 = "F0.5"
  ) |>
  gt::tab_spanner(label = "Outbreaks found\u1d43", columns = c(found, found_ci, recall_only, small, large)) |>
  gt::tab_spanner(label = "Timeliness", columns = c(within, median)) |>
  gt::tab_spanner(label = "Precision", columns = c(precision, precision_ci)) |>
  gt::tab_spanner(label = "False alarms", columns = c(false_alarms, false_alarms_ci)) |>
  gt::tab_spanner(label = "Overall\u1d4d", columns = c(f2, f1, f05)) |>
  gt::cols_align(align = "left", columns = c(strategy, watches)) |>
  gt::cols_align(align = "right", columns = -c(strategy, watches)) |>
  gt::tab_style(
    style = gt::cell_text(weight = "bold"),
    locations = gt::cells_body(columns = f2, rows = shown$strategy != "Chance reference" & rows$f2[match(shown$strategy, rows$strategy)] == max(rows$f2))
  ) |>
  gt::tab_style(
    style = gt::cell_text(style = "italic"),
    locations = gt::cells_body(rows = shown$strategy == "Chance reference")
  ) |>
  # One source note per footnote, in plain text with Unicode superscript
  # marks, so the Word version carries them as the HTML one does.
  gt::tab_source_note(paste0(
    "\u1d43 Strict: one cluster holds at least half of the outbreak's cases and is itself at least half that outbreak. ",
    "Matched on case sets, never on overlapping dates; 95% CI exact (Clopper-Pearson). ",
    sprintf("Outbreaks of %d%s%d and %d+ cases: found over present.", min_cases, dash, small_below - 1, small_below),
    if (min_cases > 2) {
      sprintf(
        " Outbreaks of fewer than %d cases are left out of the evaluation: of what is found and timed, and of precision, where a real cluster attributed to one counts as neither reached nor false. False alarms, clusters that were no outbreak, are unchanged.",
        min_cases
      )
    } else {
      ""
    }
  )) |>
  gt::tab_source_note("\u1d47 One cluster holds at least half of the outbreak, whatever else it holds.") |>
  gt::tab_source_note(paste0(
    sprintf("\u1d9c Share of outbreaks detected within %d days of their first case, Kaplan-Meier, outbreaks never detected censored. ", horizon_days),
    "Detection is the first weekly run at which any cluster on the board, as it stood that day, met the strict rule. ",
    "It can exceed the share found, because an outbreak that began late in the window is censored rather than counted as missed."
  )) |>
  gt::tab_source_note(paste0(
    "\u1d48 Kaplan-Meier median from the first case; not reached when fewer than half the outbreaks were ever detected. ",
    sprintf("\u2020 Rests on fewer than %d outbreaks still at risk.", min_at_risk)
  )) |>
  gt::tab_source_note(paste0(
    "\u1d49 Each outbreak counted once: outbreaks reached over outbreaks reached plus false alarms. ",
    "A cluster is real when at least half its cases belong to seeded outbreaks. EpiSODIC as its board shows it, after lattice suppression; ",
    "the comparators have no lattice to suppress. Clusters raised by the season detector (MEM) alone are season signals, counted as neither."
  )) |>
  gt::tab_source_note("\u1da0 Clusters that were no outbreak, per 100 weekly runs; 95% CI exact Poisson.") |>
  gt::tab_source_note(
    "\u1d4d F-beta of the share found and precision. F2, by which the table is ordered, weighs finding an outbreak twice as heavily as precision, because a missed outbreak costs infection prevention more than a false alarm; F1 weighs them equally, F0.5 precision twice as heavily."
  ) |>
  gt::tab_source_note(paste0(
    "Chance reference: as many alarms as EpiSODIC raised, at the same levels and pathogens, each at a random place and week; ",
    sprintf("means and the middle 95%% of %d draws.", chance$n_draws)
  )) |>
  gt::tab_source_note(sprintf(
    "EpiSODIC %s, configuration hash %s; synthetic data, %d outbreaks drawn from a model that encodes no detector's trigger.",
    version, substr(rows$config_hash[rows$scenario == "main"], 1, 10), n
  )) |>
  gt::tab_options(
    table.font.size = gt::px(12),
    heading.title.font.size = gt::px(15),
    heading.subtitle.font.size = gt::px(12),
    heading.align = "left",
    source_notes.font.size = gt::px(10),
    data_row.padding = gt::px(4),
    column_labels.font.weight = "bold"
  )

# At a threshold of five or more there is no smaller size class to show.
if (min_cases >= small_below) table <- gt::cols_hide(table, small)
gt::gtsave(table, normalizePath(file.path(results_dir, sprintf("table_results%s_%s.html", tag, version)), mustWork = FALSE))
gt::gtsave(table, normalizePath(file.path(results_dir, sprintf("table_results%s_%s.docx", tag, version)), mustWork = FALSE))
message("wrote table_results", tag, "_", version, ".csv, .html and .docx to ", results_dir)
