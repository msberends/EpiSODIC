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

# The development harness: where changes to detection are tried, on
# seeds the study never uses.
#
# run_study.R measures on seeds up to 1000. Tuning detection against its
# seeds until the result improves would fit the method to the benchmark,
# and the study would then measure the tuning rather than the method. So
# every candidate change is tried here, on development seeds from 1001
# upwards, and the study is run on its own seeds only once the shipped
# configuration is settled. This file is the record of what was tried.
#
# Run it from the package root:
#
#   EPISODIC_VALIDATION_WORKERS=14 \
#   EPISODIC_DEVELOP_VARIANTS=shipped,no_limit54 \
#   Rscript data-raw/validation/develop.R
#
# Each (variant, seed) replicate is cached under develop/raw/<code>/,
# where <code> is a digest of every file under R/, inst/config,
# inst/pathogens and inst/sql and of the outbreak parameters, so a change to the package's code or shipped configuration
# is never answered from a replay of the state before it.

suppressMessages(pkgload::load_all(quiet = TRUE))
options(warn = 2)

develop <- list(
  end_date = as.Date("2026-06-28"),
  seeds = as.integer(strsplit(
    Sys.getenv("EPISODIC_DEVELOP_SEEDS", unset = "1001:1010"), ":"
  )[[1]]),
  history_years = 4,
  evaluation_weeks = 26,
  n_outbreaks = 6,
  min_recall = 0.5,
  min_precision = 0.5
)
develop$seeds <- seq(develop$seeds[1], develop$seeds[length(develop$seeds)])
if (any(develop$seeds <= 1000)) {
  stop("Development seeds start at 1001: seeds 1 to 1000 belong to the study.", call. = FALSE)
}

# Every variant tried, by name. A variant is the arguments it passes on
# top of the common ones; a comparator variant names its method.
variants <- list(
  shipped = list(),
  no_limit54 = list(config = list(farrington = list(limit54 = c(0, 4)))),
  no_eligibility = list(config = list(eligibility = list(
    min_median_weekly_count = 0, min_nonzero_week_share = 0
  ))),
  no_floor = list(config = list(effect_size_floor = list(
    min_excess_over_upperbound = 0, min_ratio_observed_expected = 0
  ))),
  no_gates = list(config = list(
    farrington = list(limit54 = c(0, 4)),
    eligibility = list(min_median_weekly_count = 0, min_nonzero_week_share = 0),
    effect_size_floor = list(min_excess_over_upperbound = 0, min_ratio_observed_expected = 0)
  )),
  # From here on `shipped` includes the CUSUM detector (threshold 4,
  # shift 2, institution to region); these vary it one setting at a time.
  without_cusum = list(detectors = setdiff(episodic_validation_detectors(), "cusum")),
  cusum_h3 = list(config = list(cusum = list(threshold = 3))),
  cusum_h6 = list(config = list(cusum = list(threshold = 6))),
  cusum_shift3 = list(config = list(cusum = list(shift = 3))),
  cusum_region_only = list(config = list(cusum = list(levels = list("pathogen_region")))),
  cusum_no_area = list(config = list(cusum = list(
    levels = list("pathogen_institution", "pathogen_province", "pathogen_region")
  ))),
  # On top of cusum_no_area.
  no_area_dominance_05 = list(config = list(
    cusum = list(levels = list("pathogen_institution", "pathogen_province", "pathogen_region")),
    suppression = list(child_dominance_threshold = 0.5)
  )),
  no_area_h5 = list(config = list(
    cusum = list(levels = list("pathogen_institution", "pathogen_province", "pathogen_region"), threshold = 5)
  )),
  no_area_without_mem = list(
    config = list(cusum = list(levels = list("pathogen_institution", "pathogen_province", "pathogen_region"))),
    detectors = setdiff(episodic_validation_detectors(), "mem")
  ),
  cusum_no_institution = list(config = list(cusum = list(
    levels = list("pathogen_area", "pathogen_province", "pathogen_region")
  ))),
  # From here on `shipped` is: CUSUM at institution, province and region,
  # two harmonics, and suppression's dominance threshold at 0.5.
  harmonics_1 = list(config = list(cusum = list(harmonics = 1))),
  no_localise = list(config = list(localise = list(enabled = FALSE))),
  farrington_improved = list(config = list(farrington = list(
    noPeriods = 10, thresholdMethod = "nbPlugin", pThresholdTrend = 1
  ))),
  # From 0.30.0 on `shipped` is the improved Farrington method, so
  # `farrington_improved` is the same configuration as `shipped`, and
  # this is what it replaced.
  farrington_original = list(config = list(farrington = list(
    noPeriods = 1, thresholdMethod = "delta", pThresholdTrend = 0.05
  ))),
  season_medium = list(config = list(mem = list(in_season_expectation = "medium"))),
  season_high = list(config = list(mem = list(in_season_expectation = "high"))),
  season_very_high = list(config = list(mem = list(in_season_expectation = "very_high"))),
  sp_share = list(config = list(same_place = list(expected = list(method = "catchment_share")))),
  sp_share_001 = list(config = list(same_place = list(expected = list(method = "catchment_share", alpha = 0.001)))),
  farrington_alpha_0375 = list(config = list(farrington = list(alpha = 0.0375))),
  farrington_alpha_025 = list(config = list(farrington = list(alpha = 0.025))),
  farrington_alpha_010 = list(config = list(farrington = list(alpha = 0.01))),
  without_farrington = list(detectors = setdiff(episodic_validation_detectors(), "farrington")),
  farr_needs_cusum = list(config = list(farrington = list(require_cusum_levels = list("pathogen_region")))),
  farrington_improved_season_high = list(config = list(
    farrington = list(noPeriods = 10, thresholdMethod = "nbPlugin", pThresholdTrend = 1),
    mem = list(in_season_expectation = "high")
  )),
  cusum_restart = list(config = list(cusum = list(restart_after_alarm = TRUE))),
  floor_1 = list(config = list(effect_size_floor = list(min_excess_over_upperbound = 1))),
  cusum_restart_floor_1 = list(config = list(
    cusum = list(restart_after_alarm = TRUE),
    effect_size_floor = list(min_excess_over_upperbound = 1)
  )),
  cusum_restart_no_floor = list(config = list(
    cusum = list(restart_after_alarm = TRUE),
    effect_size_floor = list(min_excess_over_upperbound = 0, min_ratio_observed_expected = 0)
  )),
  no_space_adjust = list(config = list(cusum = list(space_adjust = FALSE))),
  dominance_040 = list(config = list(suppression = list(child_dominance_threshold = 0.40))),
  dominance_045 = list(config = list(suppression = list(child_dominance_threshold = 0.45))),
  with_area = list(config = list(cusum = list(
    levels = list("pathogen_institution", "pathogen_area", "pathogen_province", "pathogen_region")
  ))),
  ref_cusum_region = list(comparator = TRUE, method = "cusum", level = "region"),
  ref_scan = list(comparator = TRUE, method = "scan"),
  ref_shewhart_region = list(comparator = TRUE, method = "shewhart", level = "region"),
  ref_ears_c2_region = list(comparator = TRUE, method = "ears_c2", level = "region"),
  ref_ears_c1_region = list(comparator = TRUE, method = "ears_c1", level = "region"),
  ref_same_place_7 = list(comparator = TRUE, method = "same_place", n_cases = 3, k_days = 7),
  ref_same_place_14 = list(comparator = TRUE, method = "same_place", n_cases = 3, k_days = 14),
  ref_farrington_region = list(comparator = TRUE, method = "farrington", level = "region"),
  ref_farrington_institution = list(comparator = TRUE, method = "farrington", level = "institution")
)

# Robustness: the shipped configuration and the main comparators under
# each departure from the plain seasonal Poisson baseline, and in the
# second synthetic region. Named `<variant>__<stress>`.
stresses <- list(
  overdispersed = list(baseline = list(overdispersion = 2)),
  trend = list(baseline = list(trend = 0.1)),
  holidays = list(baseline = list(holidays = TRUE)),
  double_season = list(baseline = list(season = "double")),
  metropolitan = list(geography = "metropolitan")
)
for (base in c("shipped", "sp_share", "sp_share_001", "farr_needs_cusum", "ref_farrington_region", "ref_shewhart_region", "ref_scan", "ref_same_place_7")) {
  for (stress in names(stresses)) {
    variants[[paste0(base, "__", stress)]] <- c(variants[[base]], stresses[[stress]])
  }
}

chosen <- strsplit(Sys.getenv("EPISODIC_DEVELOP_VARIANTS", unset = "shipped"), ",")[[1]]
chosen <- trimws(chosen)
unknown <- setdiff(chosen, names(variants))
if (length(unknown) > 0) {
  stop("Unknown variant(s): ", paste(unknown, collapse = ", "), call. = FALSE)
}

started <- Sys.time()
say <- function(...) {
  cat(
    file = stderr(),
    format(Sys.time(), "%H:%M:%S"),
    sprintf("[%6.1f min] ", as.numeric(Sys.time() - started, units = "mins")),
    ..., "\n",
    sep = ""
  )
}

# Everything a replay reads: the package code, and the shipped
# configuration, pathogen and marker tables, and schema it is resolved
# and built from.
r_files <- sort(c(
  list.files("R", pattern = "[.]R$", full.names = TRUE),
  list.files(file.path("inst", c("config", "pathogens", "sql")), full.names = TRUE),
  file.path("inst", "extdata", "outbreak_parameters.csv")
))
listing <- tempfile()
writeLines(unname(tools::md5sum(r_files)), listing)
code <- substr(unname(tools::md5sum(listing)), 1, 10)
unlink(listing)
# Re-reading an earlier code state's cached replicates, to summarise
# them again, never to add to them: with a digest given, nothing runs.
summarise_only <- nzchar(Sys.getenv("EPISODIC_DEVELOP_CODE"))
if (summarise_only) {
  code <- Sys.getenv("EPISODIC_DEVELOP_CODE")
}
develop_dir <- file.path("data-raw", "validation", "develop")
raw_dir <- file.path(develop_dir, "raw", code)
# A comparator reads none of the detection code, but it does read the
# harness that replays and scores it and the generator that makes its
# cases: its replicates are kept under a digest of those alone, so they
# survive a change to detection and never one to how they are measured.
harness_files <- sort(c(
  list.files("R", pattern = "^(validate_|cases_synthetic|simulate_outbreaks).*[.]R$", full.names = TRUE),
  file.path("inst", "extdata", "outbreak_parameters.csv")
))
listing <- tempfile()
writeLines(unname(tools::md5sum(harness_files)), listing)
harness <- substr(unname(tools::md5sum(listing)), 1, 10)
unlink(listing)
say("code digest ", code, "; seeds ", min(develop$seeds), " to ", max(develop$seeds))

unit_path <- function(variant, seed) {
  base <- if (isTRUE(variants[[variant]]$comparator)) {
    file.path(develop_dir, "raw", "comparators", harness)
  } else {
    raw_dir
  }
  file.path(base, variant, paste0("seed_", seed, ".rds"))
}

workers <- as.integer(Sys.getenv("EPISODIC_VALIDATION_WORKERS", unset = "1"))
if (is.na(workers) || workers < 1) {
  stop("EPISODIC_VALIDATION_WORKERS must be a whole number of at least 1.", call. = FALSE)
}
if (workers > 1) future::plan("multicore", workers = workers) else future::plan("sequential")
say("workers: ", workers)

units <- unlist(lapply(chosen, function(v) {
  lapply(develop$seeds, function(seed) list(variant = v, seed = seed))
}), recursive = FALSE)
units <- Filter(function(u) !file.exists(unit_path(u$variant, u$seed)), units)
if (summarise_only && length(units) > 0) {
  stop(length(units), " replicate(s) missing under code ", code, "; nothing is run for an earlier code state.", call. = FALSE)
}
units <- units[order(vapply(units, function(u) isTRUE(variants[[u$variant]]$comparator), logical(1)))]
say(length(units), " replicate(s) to run")

run_unit <- function(u) {
  t0 <- Sys.time()
  spec <- variants[[u$variant]]
  common <- list(
    seeds = u$seed,
    end_date = develop$end_date,
    history_years = develop$history_years,
    evaluation_weeks = develop$evaluation_weeks,
    min_recall = develop$min_recall,
    min_precision = develop$min_precision,
    n_outbreaks = develop$n_outbreaks
  )
  fun <- if (isTRUE(spec$comparator)) episodic_validate_comparator else episodic_validate_detection
  spec$comparator <- NULL
  result <- do.call(fun, c(common, spec))
  path <- unit_path(u$variant, u$seed)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(result, paste0(path, ".partial"))
  file.rename(paste0(path, ".partial"), path)
  say(
    u$variant, " seed ", u$seed, " done in ",
    round(as.numeric(Sys.time() - t0, units = "mins"), 1), " min"
  )
  NULL
}
invisible(episodic_validation_lapply(units, run_unit))
future::plan("sequential")

get <- function(result, metric, group, column = "estimate") {
  row <- result$summary[result$summary$metric == metric & result$summary$group == group, ]
  if (nrow(row) == 0) NA_real_ else row[[column]][1]
}

rows <- do.call(rbind, lapply(chosen, function(v) {
  result <- episodic_validate_combine(lapply(develop$seeds, function(s) readRDS(unit_path(v, s))))
  o <- result$outbreaks
  # Strict: found by a cluster that holds at least half the outbreak and
  # is itself at least half outbreak, judged on the final state, by the
  # harness's own matching, which leaves season signals out.
  strict <- o$detected
  recall_only <- o$detected_recall_only
  data.frame(
    variant = v,
    code = if (isTRUE(variants[[v]]$comparator)) paste0("comparator:", harness) else code,
    seeds = paste0(min(develop$seeds), ":", max(develop$seeds)),
    outbreaks = nrow(o),
    detected = sum(strict),
    sensitivity = round(mean(recall_only), 3),
    sens_strict = round(mean(strict), 3),
    raw_ceiling = round(get(result, "sensitivity", "without reconciliation: at least one true raw alarm"), 3),
    ppv = round(get(result, "ppv", "all clusters raised"), 3),
    false_alarms_per_run = round(get(result, "false_alarms", "with reconciliation (clusters), per run"), 3),
    # What the board shows: suppressed clusters sit inside another's
    # dossier rather than opening one of their own.
    ppv_visible = round(get(result, "ppv", "clusters left after lattice suppression"), 3),
    false_alarms_visible_per_run = round(
      sum(!result$clusters$true_positive & result$clusters$counted & !result$clusters$suppressed) /
        nrow(result$runs), 3
    ),
    # Each outbreak counted once: outbreaks reached over those and the
    # false alarms, so an outbreak raised as several clusters is one
    # real event on the board, not several.
    ppv_once = round(get(result, "ppv", "each outbreak counted once"), 3),
    ppv_once_visible = round(get(result, "ppv", "each outbreak counted once, after lattice suppression"), 3),
    clusters_per_outbreak_visible = round(
      get(result, "ppv", "clusters left after lattice suppression", "numerator") /
        get(result, "ppv", "each outbreak counted once, after lattice suppression", "numerator"), 2
    ),
    km_median_delay = get(result, "time_to_detection_km_median", "outbreaks that began inside the window, misses censored"),
    sens_le5 = round(mean(strict[o$n_cases <= 5]), 3),
    sens_6_15 = round(mean(strict[o$n_cases > 5 & o$n_cases <= 15]), 3),
    sens_gt15 = round(mean(strict[o$n_cases > 15]), 3),
    stringsAsFactors = FALSE
  )
}))
print(rows, row.names = FALSE)

summary_file <- file.path(develop_dir, "summary.csv")
rows$recorded <- format(Sys.time(), "%Y-%m-%d %H:%M")
if (file.exists(summary_file)) {
  previous <- utils::read.csv(summary_file, stringsAsFactors = FALSE)
  previous <- previous[!paste(previous$variant, previous$code, previous$seeds) %in%
    paste(rows$variant, rows$code, rows$seeds), , drop = FALSE]
  # Columns added since earlier rows were written are NA on those rows:
  # they were not measured then, not measured as zero.
  for (column in setdiff(names(rows), names(previous))) {
    previous[[column]] <- rep(NA, nrow(previous))
  }
  rows <- rbind(previous[, names(rows)], rows)
}
utils::write.csv(rows, summary_file, row.names = FALSE)
say("done; summary in ", summary_file)
