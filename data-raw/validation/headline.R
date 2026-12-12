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

# The headline of the validation study, for vignette("detection-validation")
# and the package's front page.
#
# The vignette quotes the study's numbers inline, and none may be typed
# in. data-raw/ is in .Rbuildignore, so the vignette cannot read the
# results here when the package is built or checked; this script writes
# the few numbers it quotes to vignettes/validation_headline.csv, one row
# per strategy fixed in data-raw/abstract_escmid_2027/strategies.R, with
# the package version and config_hash of the study that produced them.
#
# The numbers are the study's main analysis, over outbreaks of 3 or more
# cases, as table_results.R writes them (found, precision, false alarms,
# F-scores, the Kaplan-Meier median and the Holm-adjusted tests against
# EpiSODIC). The few it does not write, the median delays of detected
# outbreaks and EpiSODIC's precision per cluster, are computed here over
# the same outbreaks, and are checked to reproduce the study's own at 2
# or more cases. index.md quotes the same numbers in its "How well it
# detects" section, by hand, as a static page cannot read them: update it
# from this file after every study. Run it from the package root after
# table_results.R:
#
#   Rscript data-raw/validation/table_results.R
#   Rscript data-raw/validation/headline.R

suppressPackageStartupMessages(pkgload::load_all(quiet = TRUE))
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
source(file.path("data-raw", "validation", "size_filter.R"))
summary_df <- read_required("summary.csv")
outbreaks <- read_required("outbreaks.csv")
clusters <- read_required("clusters.csv")
sizes <- study_outbreak_sizes(results_dir)

version <- unique(summary_df$package_version[summary_df$scenario == "main"])
if (length(version) != 1) stop("summary.csv does not name one package version for main", call. = FALSE)
table <- read_required(sprintf("table_results_%s.csv", version))
min_cases <- unique(table$min_cases)
if (!identical(min_cases, 3L)) stop("table_results_", version, ".csv is not the main analysis (3 or more cases)", call. = FALSE)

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

# The median of the per-history medians, as the study summarises a delay;
# NA where no outbreak of the size was detected, never 0.
median_delay <- function(rows, column) {
  value <- rows[[column]]
  keep <- !is.na(value)
  if (!any(keep)) {
    return(NA_real_)
  }
  stats::median(vapply(split(value[keep], rows$seed[keep]), stats::median, numeric(1)))
}
delays <- function(scenario, at_least) {
  rows <- outbreaks[
    outbreaks$scenario == scenario & outbreaks$detected & outbreaks$fully_prospective &
      outbreaks$n_cases >= at_least, ,
    drop = FALSE
  ]
  c(first = median_delay(rows, "delay_from_first"), matched = median_delay(rows, "delay_from_first_matched"))
}

# Precision per cluster on the board: real clusters of outbreaks of at
# least `at_least` cases over those plus the false alarms. A real cluster
# of a smaller outbreak leaves the precision, as in size_filter.R.
precision_per_cluster <- function(scenario, at_least) {
  board <- clusters[clusters$scenario == scenario & clusters$counted, , drop = FALSE]
  if (scenario == "main") board <- board[!board$suppressed, , drop = FALSE]
  real <- board[board$true_positive, , drop = FALSE]
  key <- function(seed, id) paste(seed, id, sep = "\r")
  size <- sizes$n_cases[match(key(real$seed, real$outbreak_id), key(sizes$seed, sizes$outbreak_id))]
  if (anyNA(size)) stop("a real cluster of ", scenario, " is attributed to an outbreak main.rds does not hold", call. = FALSE)
  kept <- sum(size >= at_least)
  false_alarms <- sum(!board$true_positive)
  if (kept + false_alarms == 0) {
    return(NA_real_)
  }
  kept / (kept + false_alarms)
}

headline <- do.call(rbind, lapply(seq_len(nrow(strategies)), function(i) {
  scenario <- strategies$scenario[[i]]
  row <- table[table$scenario == scenario, , drop = FALSE]
  if (nrow(row) != 1) stop("table_results_", version, ".csv holds no single row for ", scenario, call. = FALSE)

  # The delays and the precision per cluster are computed here, so they
  # must first reproduce the study's own over every outbreak.
  all_sizes <- delays(scenario, 2L)
  first_all <- overall(scenario, "delay_from_first_case", "detected outbreaks that began inside the window")$estimate
  matched_all <- overall(scenario, "delay_from_first_case_matched_cluster", "detected outbreaks that began inside the window")$estimate
  if (!isTRUE(all.equal(unname(all_sizes), c(first_all, matched_all)))) {
    stop("the delays of ", scenario, " do not reproduce the study's", call. = FALSE)
  }
  per_cluster_all <- overall(
    scenario, "ppv",
    if (scenario == "main") "clusters left after lattice suppression" else "all clusters raised"
  )$estimate
  if (!isTRUE(all.equal(precision_per_cluster(scenario, 2L), per_cluster_all))) {
    stop("the precision per cluster of ", scenario, " does not reproduce the study's", call. = FALSE)
  }

  main_delays <- delays(scenario, min_cases)
  data.frame(
    scenario = scenario,
    strategy = strategies$label[[i]],
    watches = row$watches,
    min_cases = min_cases,
    outbreaks = row$outbreaks,
    found = row$found,
    found_share = row$found_share,
    found_ci_low = row$found_ci_low,
    found_ci_high = row$found_ci_high,
    found_recall_only = row$found_recall_only,
    found_within_14_days = row$found_within_horizon,
    precision = row$precision,
    precision_ci_low = row$precision_ci_low,
    precision_ci_high = row$precision_ci_high,
    precision_per_cluster = precision_per_cluster(scenario, min_cases),
    false_alarms = row$false_alarms,
    runs = row$runs,
    false_alarms_per_100_runs = row$false_alarms_per_100_runs,
    f2 = row$f2,
    f1 = row$f1,
    f05 = row$f05,
    # NA where fewer than half the outbreaks were ever found: the
    # censored median is then not reached, which is not a delay.
    km_median_delay_days = row$km_median_days,
    median_delay_first_dossier_days = main_delays[["first"]],
    median_delay_matched_cluster_days = main_delays[["matched"]],
    p_found = row$p_found,
    p_time = row$p_time,
    p_precision = row$p_precision,
    p_false_alarms = row$p_false_alarms,
    package_version = row$package_version,
    config_hash = table$config_hash[table$scenario == "main"],
    n_seeds = row$n_seeds,
    stringsAsFactors = FALSE
  )
}))
if (length(unique(headline$outbreaks)) != 1) stop("strategies were not measured on the same outbreaks", call. = FALSE)
if (length(unique(headline$package_version)) != 1) stop("the results mix package versions", call. = FALSE)
utils::write.csv(headline, out_csv, row.names = FALSE)
message("wrote ", out_csv, " (", nrow(headline), " strategies, package version ", headline$package_version[1], ")")
