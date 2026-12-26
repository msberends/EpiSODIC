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

# The comparators and their settings, in one place: run_study.R measures
# them, table_results.R and the figures name them.
#
# Every method is measured at several settings, so that no comparison
# rests on the one setting chosen for it, and every setting measured is in
# the results table. The settings were fixed on the grounds given here,
# before a study's result at them was read; none is left out, or added,
# for what it scores.
#
# - The methods that test at a significance level (Improved Farrington,
#   EARS, the scan) share one series, 0.05, 0.01 and 0.001, next to each
#   method's own default. Improved Farrington adds 0.005, the 0.995
#   quantile Noufaily and colleagues (2013) kept for the system of the
#   Health Protection Agency. The scan's default of 1/52 is one chance alarm a year per pathogen
#   tested weekly, the recurrence interval used for hospital clusters.
# - Shewhart: limits of 2, 2.5 and 3 standard deviations.
# - CUSUM: the `surveillance` package's default design, and the common
#   textbook design of k = 0.5 with h = 4 or 5.
# - Same place: hospitals often use 3 cases on one ward in 14 days
#   (Huang and colleagues, 2010), and 2 in 14 days has been used for MRSA;
#   around these, a shorter and a longer window and a higher count. Over
#   28 days, a gap of 28 days without a case ends an alarm, as a gap
#   shorter than the window would cut the window short.
#
# The weekly-count methods watch the whole region, as they are usually
# run, and are also run at every other lattice level at the same settings
# (`comparator_level_settings`), for the full table.
#
# `default` marks the setting each method is run at when none is asked
# for: its implementation's own, or for the same-place rule the one
# EpiSODIC's own same-place detector ships with.
#
# A scenario keeps its name once a study has measured it.
comparator_settings <- local({
  row <- function(scenario, method, strategy, setting, default = FALSE, ...) {
    list(scenario = scenario, method = method, strategy = strategy, setting = setting, default = default, args = list(...))
  }
  level <- function(alpha) paste("significance level", alpha)
  list(
    row("comparator_farrington_region", "farrington", "Improved Farrington", level("0.05"), TRUE),
    row("comparator_farrington_region_0.01", "farrington", "Improved Farrington", level("0.01"), alpha = 0.01),
    row("comparator_farrington_region_0.005", "farrington", "Improved Farrington", level("0.005"), alpha = 0.005),
    row("comparator_farrington_region_0.001", "farrington", "Improved Farrington", level("0.001"), alpha = 0.001),
    row("comparator_scan_0.05", "scan", "Space-time scan", level("0.05"), alpha = 0.05),
    row("comparator_scan", "scan", "Space-time scan", level("1/52"), TRUE),
    row("comparator_scan_0.01", "scan", "Space-time scan", level("0.01"), alpha = 0.01),
    row("comparator_scan_0.001", "scan", "Space-time scan", level("0.001"), alpha = 0.001),
    row("comparator_ears_c1_region_0.05", "ears_c1", "EARS C1", level("0.05"), alpha = 0.05),
    row("comparator_ears_c1_region_0.01", "ears_c1", "EARS C1", level("0.01"), alpha = 0.01),
    row("comparator_ears_c1_region", "ears_c1", "EARS C1", level("0.001"), TRUE),
    row("comparator_ears_c2_region_0.05", "ears_c2", "EARS C2", level("0.05"), alpha = 0.05),
    row("comparator_ears_c2_region_0.01", "ears_c2", "EARS C2", level("0.01"), alpha = 0.01),
    row("comparator_ears_c2_region", "ears_c2", "EARS C2", level("0.001"), TRUE),
    row("comparator_ears_c3_region_0.05", "ears_c3", "EARS C3", level("0.05"), alpha = 0.05),
    row("comparator_ears_c3_region", "ears_c3", "EARS C3", level("0.025"), TRUE),
    row("comparator_ears_c3_region_0.01", "ears_c3", "EARS C3", level("0.01"), alpha = 0.01),
    row("comparator_ears_c3_region_0.001", "ears_c3", "EARS C3", level("0.001"), alpha = 0.001),
    row("comparator_shewhart_region", "shewhart", "Shewhart", "2 standard deviations", TRUE),
    row("comparator_shewhart_region_2.5sd", "shewhart", "Shewhart", "2.5 standard deviations", sd_multiplier = 2.5),
    row("comparator_shewhart_region_3sd", "shewhart", "Shewhart", "3 standard deviations", sd_multiplier = 3),
    row("comparator_cusum_region", "cusum", "CUSUM", "k = 1.04, h = 2.26", TRUE),
    row("comparator_cusum_region_k0.5_h4", "cusum", "CUSUM", "k = 0.5, h = 4", cusum_k = 0.5, cusum_h = 4),
    row("comparator_cusum_region_k0.5_h5", "cusum", "CUSUM", "k = 0.5, h = 5", cusum_k = 0.5, cusum_h = 5),
    row("comparator_same_place_2_in_7", "same_place", "Same-place", "2 cases in 7 days", n_cases = 2, k_days = 7),
    row("comparator_same_place_2_in_14", "same_place", "Same-place", "2 cases in 14 days", n_cases = 2, k_days = 14),
    row("comparator_same_place_7", "same_place", "Same-place", "3 cases in 7 days", n_cases = 3, k_days = 7),
    row("comparator_same_place_14", "same_place", "Same-place", "3 cases in 14 days", TRUE, n_cases = 3, k_days = 14),
    row("comparator_same_place_3_in_28", "same_place", "Same-place", "3 cases in 28 days", n_cases = 3, k_days = 28, case_free_days = 28),
    row("comparator_same_place_4_in_14", "same_place", "Same-place", "4 cases in 14 days", n_cases = 4, k_days = 14)
  )
})
names(comparator_settings) <- vapply(comparator_settings, `[[`, character(1), "scenario")
if (anyDuplicated(names(comparator_settings))) stop("a comparator setting is listed twice", call. = FALSE)

# The other lattice levels, for the methods that take one.
comparator_levels <- c("area", "institution", "ward")
comparator_level_settings <- do.call(c, lapply(
  Filter(function(x) grepl("_region", x$scenario, fixed = TRUE), unname(comparator_settings)),
  function(x) {
    lapply(comparator_levels, function(level) {
      x$scenario <- sub("_region", paste0("_", level), x$scenario, fixed = TRUE)
      x$level <- level
      x
    })
  }
))
names(comparator_level_settings) <- vapply(comparator_level_settings, `[[`, character(1), "scenario")
if (anyDuplicated(c(names(comparator_settings), names(comparator_level_settings)))) {
  stop("a comparator setting is listed twice", call. = FALSE)
}
