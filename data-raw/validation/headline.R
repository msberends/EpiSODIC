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

# The headline of the validation study, for vignette("detection-validation").
#
# The vignette quotes the study's numbers inline, and none may be typed
# in. data-raw/ is in .Rbuildignore, so the vignette cannot read the
# results here when the package is built or checked; this script writes
# the few numbers it quotes to vignettes/validation_headline.csv, one row
# per strategy fixed in data-raw/abstract_escmid_2027/strategies.R, with
# the package version and config_hash of the study that produced them.
# Run it from the package root after every study:
#
#   Rscript data-raw/validation/headline.R

results_dir <- file.path("data-raw", "validation", "results")
out_csv <- file.path("vignettes", "validation_headline.csv")
if (!dir.exists(results_dir) || !dir.exists("vignettes")) {
  stop("run headline.R from the package root", call. = FALSE)
}
read_required <- function(file) {
  path <- file.path(results_dir, file)
  if (!file.exists(path)) stop("missing results file: ", path, call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE)
}
source(file.path("data-raw", "abstract_escmid_2027", "strategies.R"))
summary_df <- read_required("summary.csv")
meta <- read_required("study_meta.csv")

overall <- function(scenario, metric, group) {
  row <- summary_df[
    summary_df$scenario == scenario & summary_df$group_type == "overall" &
      summary_df$metric == metric & summary_df$group == group, ,
    drop = FALSE
  ]
  if (nrow(row) != 1) {
    stop("summary.csv holds no single row for ", scenario, " / ", metric, " / ", group, call. = FALSE)
  }
  row
}

runs_of <- function(scenario) {
  rows <- summary_df[summary_df$scenario == scenario, , drop = FALSE]
  runs <- unique(rows$n_runs * rows$n_seeds_total)
  if (length(runs) != 1 || !is.finite(runs)) stop("cannot resolve the runs of ", scenario, call. = FALSE)
  runs
}

headline <- do.call(rbind, lapply(seq_len(nrow(strategies)), function(i) {
  scenario <- strategies$scenario[[i]]
  # EpiSODIC as its board shows it, after lattice suppression; the
  # comparators raise no lattice, so their board is every cluster.
  on_board <- scenario == "main"
  precision <- overall(
    scenario, "ppv",
    if (on_board) "each outbreak counted once, after lattice suppression" else "each outbreak counted once"
  )
  precision_cluster <- overall(
    scenario, "ppv",
    if (on_board) "clusters left after lattice suppression" else "all clusters raised"
  )
  false_alarms <- overall(
    scenario, "false_alarms",
    if (on_board) "clusters left after lattice suppression" else "all clusters raised"
  )
  found <- overall(scenario, "sensitivity", "all outbreaks")
  recall_only <- overall(scenario, "sensitivity", "all outbreaks, recall only")
  km <- overall(scenario, "time_to_detection_km_median", "outbreaks that began inside the window, misses censored")
  first <- overall(scenario, "delay_from_first_case", "detected outbreaks that began inside the window")
  matched <- overall(scenario, "delay_from_first_case_matched_cluster", "detected outbreaks that began inside the window")
  runs <- runs_of(scenario)
  # F-beta weighs finding beta times as heavily as precision. None where
  # nothing was found and nothing reached: a zero there would read as a
  # measurement.
  f_beta <- function(beta) {
    if (found$estimate + precision$estimate > 0) {
      (1 + beta^2) * found$estimate * precision$estimate / (beta^2 * precision$estimate + found$estimate)
    } else {
      NA_real_
    }
  }
  data.frame(
    scenario = scenario,
    strategy = strategies$label[[i]],
    outbreaks = found$denominator,
    found = found$numerator,
    found_share = found$estimate,
    found_ci_low = found$ci_low,
    found_ci_high = found$ci_high,
    found_recall_only = recall_only$numerator,
    precision = precision$estimate,
    precision_ci_low = precision$ci_low,
    precision_ci_high = precision$ci_high,
    precision_per_cluster = precision_cluster$estimate,
    false_alarms = false_alarms$numerator,
    runs = runs,
    false_alarms_per_run = false_alarms$numerator / runs,
    f2 = f_beta(2),
    f1 = f_beta(1),
    f05 = f_beta(0.5),
    # NA where fewer than half the outbreaks were ever found: the
    # censored median is then not reached, which is not a delay.
    km_median_delay_days = km$estimate,
    median_delay_first_dossier_days = first$estimate,
    median_delay_matched_cluster_days = matched$estimate,
    package_version = found$package_version,
    config_hash = found$config_hash,
    n_seeds = found$n_seeds_total,
    stringsAsFactors = FALSE
  )
}))
if (length(unique(headline$outbreaks)) != 1) stop("strategies were not measured on the same outbreaks", call. = FALSE)
if (length(unique(headline$package_version)) != 1) stop("the results mix package versions", call. = FALSE)
utils::write.csv(headline, out_csv, row.names = FALSE)
message("wrote ", out_csv, " (", nrow(headline), " strategies, package version ", headline$package_version[1], ")")
