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

# The detection validation study.
#
# Runs everything the paper quotes and writes it to
# data-raw/validation/results/ as CSV, with the package version and the
# resolved config_hash that produced each number.
#
# This directory is in .Rbuildignore: nothing here ships in the built
# package, nothing here runs under R CMD check, and nothing here is
# reachable from an installed EpiSODIC. That is deliberate. The full
# study is measured in hours; episodic_validate_detection()'s own
# defaults are measured in seconds, and those are what the examples and
# the test suite use.
#
# Run it from the package root:
#
#   Rscript data-raw/validation/run_study.R
#
# or, for a smoke test of a few minutes that exercises every scenario at a
# fraction of the size:
#
#   EPISODIC_VALIDATION_QUICK=true Rscript data-raw/validation/run_study.R
#
# It writes nothing outside data-raw/validation/results/ and touches no
# database but the throwaway SQLite files each replicate creates and
# removes for itself.

suppressMessages(pkgload::load_all(quiet = TRUE))

# Every warning stops the study. A warning here is a quantity the code
# could not compute, and a five-hour run that prints "There were 50 or
# more warnings" at the end of each scenario reports nothing about which
# of them mattered: one that is expected and handled hides fifty that are
# neither. A warning worth tolerating is worth suppressing where it is
# raised, with the reason beside it.
options(warn = 2)

quick <- tolower(Sys.getenv("EPISODIC_VALIDATION_QUICK")) %in% c("true", "1", "yes")

# The rehearsal: every scenario at the size of the study, on one or two
# development histories. A fault in the last scenario then costs minutes
# instead of a study, and seeds. It measures nothing. Both it and the
# quick run write to the same results folder as the study: run them in a
# checkout of their own.
rehearsal <- tolower(Sys.getenv("EPISODIC_VALIDATION_REHEARSAL")) %in% c("true", "1", "yes")
if (quick && rehearsal) stop("Set EPISODIC_VALIDATION_QUICK or EPISODIC_VALIDATION_REHEARSAL, not both.", call. = FALSE)
trial <- quick || rehearsal

# A three-hour script that cannot resume loses three hours to any
# interruption, and to any mistake found in the last scenario. Each
# scenario's full result is saved under results/raw/ and reused if it is
# already there.
#
# The cache is keyed on the file name alone, and knows nothing about the
# package code that produced it. So it is only safe while the code has not
# moved: change anything under R/ and the scenarios that exercise it must
# be re-run. Delete results/raw/, or set EPISODIC_VALIDATION_FRESH=true,
# which ignores the cache entirely. The committed CSVs must always be
# reproducible by a fresh run, so a fresh run is what settles any
# disagreement.
fresh <- tolower(Sys.getenv("EPISODIC_VALIDATION_FRESH")) %in% c("true", "1", "yes")

# The study's histories are new to the version it measures. After any
# change to detection, move `first_seed` past every seed in
# study_seeds.csv: the study then runs on newly generated outbreaks, for
# EpiSODIC and every comparator. The check below the study's settings
# refuses anything else.
first_seed <- 69L

study <- list(
  # Pinned, not Sys.Date(): the generator anchors its seasons and its
  # outbreaks to the end of the window, so a study run on a different day
  # is a different study. Move it deliberately, and re-run everything.
  end_date = as.Date("2026-06-28"),
  # Seeds are the replicates. One realisation of a stochastic generator
  # is an anecdote. Thirty-four seeds of six generated outbreaks each is
  # 204 seeded outbreaks, so a pooled proportion moves in steps of 0.49
  # percentage points and can carry one decimal; 33 seeds (198) cannot.
  seeds = if (trial) 1001:1002 else first_seed + 0:33,
  # The robustness scenarios (other baselines, the second region, the
  # seeding densities) are compared with the main scenario on these same
  # seeds, paired: one seed gives the same generated outbreaks whatever
  # the baseline. Their purpose is a contrast, not a headline.
  secondary_seeds = if (trial) 1001 else first_seed + 0:9,
  # Outbreaks drawn per history from the generative model. Predictive
  # value depends on this and is reported beside it; sensitivity and
  # false alarms per stream-week do not.
  # The smoke test's onset window is two weeks, too short to place twelve
  # outbreaks without two of one pathogen overlapping.
  density = if (quick) c(half = 1, single = 2, double = 4) else c(half = 3, single = 6, double = 12),
  # Farrington needs (b + 1) * 52 weeks and MEM two seasons, so an
  # evaluation window starting before that measures the warm-up rather
  # than the method.
  history_years = if (quick) 4 else 4,
  evaluation_weeks = if (quick) 6 else 26,
  # Fewer seeds for the sweeps: they multiply the number of replays by
  # the number of operating points, and their purpose is the shape of a
  # curve rather than a precise point on it.
  sweep_seeds = if (trial) 1001 else first_seed + 0:4,
  # The alarm-burden scenarios: how false alarms grow with the number of
  # pathogens watched, and with a nightly schedule retesting a week as
  # its late results arrive. Both on histories with nothing seeded.
  burden_seeds = if (trial) 1001 else first_seed + 0:4,
  pathogen_copies = if (quick) c(1, 2) else c(1, 2, 4, 8),
  # Mean days from sampling to a result in the extract. An assumption,
  # not a measurement: two to three days is typical of culture, less of
  # PCR, and nothing in the synthetic data says which a case was.
  reporting_delay_days = 3,
  min_recall = 0.5,
  min_precision = 0.5
)

results_dir <- file.path("data-raw", "validation", "results")
raw_dir <- file.path(results_dir, "raw")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

started <- Sys.time()
# To stderr, which is unbuffered and which forked workers share with
# this session: a replicate's line appears in the log the moment it
# finishes, not when its worker's captured output is relayed.
say <- function(...) {
  cat(
    file = stderr(),
    format(Sys.time(), "%H:%M:%S"),
    sprintf("[%6.1f min] ", as.numeric(Sys.time() - started, units = "mins")),
    ..., "\n",
    sep = ""
  )
}

# --------------------------------------------------------------------
# Never the same histories for two versions
#
# study_seeds.csv holds every range of seeds a study was started on, with
# a digest of the code and shipped configuration it measured. Seeds are
# spent when a study starts on them, not when it ends: a run that was
# stopped has been seen. A range spent on other code is refused; the same
# code may resume or repeat its own. Rows are only ever added. For the
# versions up to 0.28.0 `started` is the day the results were committed.
# --------------------------------------------------------------------
study_code <- local({
  # The digest develop.R names its cache by, so a study can be traced to
  # the development round that settled its configuration.
  files <- sort(c(
    list.files("R", pattern = "[.]R$", full.names = TRUE),
    list.files(file.path("inst", c("config", "pathogens", "sql")), full.names = TRUE)
  ))
  listing <- tempfile()
  on.exit(unlink(listing))
  writeLines(unname(tools::md5sum(files)), listing)
  substr(unname(tools::md5sum(listing)), 1, 10)
})
if (!trial) {
  seeds_file <- file.path("data-raw", "validation", "study_seeds.csv")
  spent <- utils::read.csv(seeds_file, stringsAsFactors = FALSE)
  range_now <- range(study$seeds)
  if (range_now[2] > 1000) {
    stop("Study seeds end at 1000: seeds from 1001 upwards are for development.", call. = FALSE)
  }
  overlap <- spent$first_seed <= range_now[2] & spent$last_seed >= range_now[1]
  other <- overlap & spent$code != study_code
  if (any(other)) {
    stop(
      "Seeds ", range_now[1], " to ", range_now[2], " were used for ",
      paste(unique(spent$version[other]), collapse = ", "), ", and the code has changed since. ",
      "A changed version is studied on new histories: set `first_seed` to ",
      max(spent$last_seed) + 1L, " or higher.",
      call. = FALSE
    )
  }
  if (!any(overlap)) {
    utils::write.table(
      data.frame(
        first_seed = range_now[1], last_seed = range_now[2],
        version = as.character(utils::packageVersion("EpiSODIC")),
        code = study_code, started = format(Sys.Date())
      ),
      seeds_file,
      sep = ",", row.names = FALSE, col.names = FALSE, append = TRUE
    )
    say("seeds ", range_now[1], " to ", range_now[2], " recorded in ", seeds_file, " for code ", study_code)
  }
}

# --------------------------------------------------------------------
# Dispersing the outbreaks across the evaluation window
#
# All six are anchored to the end of the generated window by default, so
# they sit in its last few months. A prospective evaluation of a 26-week
# window in which every outbreak starts in the last eight of them is
# measuring those eight weeks. `outbreak_offsets` moves each one back,
# and the offsets are computed rather than written down: each outbreak's
# first case falls a different number of days before its own anchor, and
# that number is a property of the generator, not something a script
# should be carrying a copy of.
# --------------------------------------------------------------------
window_days <- 7 * (study$evaluation_weeks - 1)
probe <- episodic_synthetic_cases(
  start_date = study$end_date - 6 * 365,
  end_date = study$end_date,
  seed = min(study$seeds)
)
spans <- episodic_synthetic_ground_truth(probe)$outbreaks
spans$lead <- as.numeric(study$end_date - spans$first_day)
spans <- spans[order(-spans$lead), ]

# Evenly spaced nominal start days, longest-leading outbreak first, with
# a margin at each end so a seed whose draws run a little longer than the
# probe's still lands inside the window, and never earlier than the
# outbreak's own span allows.
margin <- 7
fits <- window_days - margin >= max(spans$lead) + margin
if (fits) {
  starts <- pmax(
    seq(window_days - margin, margin, length.out = nrow(spans)),
    spans$lead + margin
  )
  offsets <- round(starts - spans$lead)
  names(offsets) <- spans$outbreak_id
  say("outbreak offsets (days back from end_date): ", paste(
    names(offsets), offsets,
    sep = "=", collapse = ", "
  ))
} else if (quick) {
  # The smoke test's window is far too short to disperse anything: the
  # propagated outbreak alone spans about 110 days by construction. It
  # runs anchored, which exercises every scenario and measures nothing.
  offsets <- NULL
  say(
    "NOTE: quick mode - the ", window_days, "-day window cannot hold the ",
    max(spans$lead), "-day span of '", spans$outbreak_id[1], "', so every ",
    "outbreak stays anchored to end_date. The timeliness figures this ",
    "produces are meaningless; it is a smoke test."
  )
} else {
  stop(
    "The evaluation window is ", window_days, " days, and '",
    spans$outbreak_id[1], "' alone spans ", max(spans$lead),
    " days, so the outbreaks cannot be dispersed inside it. Raise ",
    "evaluation_weeks to at least ",
    ceiling((max(spans$lead) + 2 * margin) / 7) + 1,
    ".",
    call. = FALSE
  )
}

# --------------------------------------------------------------------
# The scenarios
#
# Every scenario is declared first and run afterwards. A scenario is a
# set of replicates, one per seed, each with its own generated history
# and its own throwaway database, so the replicates of the whole study
# go into one pool of workers rather than one scenario at a time: a
# five-seed scenario would otherwise hold five workers busy and leave
# the rest idle. episodic_validate_combine() puts each scenario's
# replicates back together into exactly the result one call over all
# its seeds returns.
#
# The headline is measured on outbreaks drawn from a generative model
# that encodes no detector's trigger condition (generated_outbreaks).
# The six reference shapes, each written for one detector, are a
# scenario of their own, reported shape by shape, and are not the basis
# of any pooled figure.
# --------------------------------------------------------------------
specs <- list()
declare <- function(name, fun, seeds, ...) {
  specs[[name]] <<- list(name = name, fun = fun, seeds = seeds, args = list(...))
}
generated <- list(outbreaks = FALSE, generated_outbreaks = study$density[["single"]])
declare_generated <- function(name, fun, seeds, ...) {
  do.call(declare, c(list(name, fun, seeds), generated, list(...)))
}

declare_generated("main", "detection", study$seeds)

# The six reference shapes, dispersed across the window. RARE is in here
# as the functional check of rare_trigger it is, and the summary gives
# the pooled proportion with and without it.
declare("reference_shapes", "detection", study$seeds, outbreak_offsets = offsets)

# The negative control: the same endemic history with nothing seeded in
# it. On seeded data every "false" alarm might be a real cluster the
# generator produced by chance, so this is the only clean specificity
# measurement available.
declare("negative_control", "detection", study$seeds, outbreaks = FALSE)

# Drop-one. Which detector fired first answers "who got there first",
# not "what does each channel add": two detectors may both find an
# outbreak, and the loser looks worthless until you remove the winner.
for (dropped in episodic_validation_detectors()) {
  declare_generated(
    paste0("drop_", dropped), "detection", study$seeds,
    detectors = setdiff(episodic_validation_detectors(), dropped)
  )
}

# Seeding density. Predictive value depends on how many true outbreaks a
# history holds, so it is shown at half and double the single density
# (whose own figure, for the same seeds, is read off `main`). The
# generated outbreaks nest: a double-density history holds the
# single-density one's outbreaks and as many again.
for (density in c("half", "double")) {
  declare(
    paste0("density_", density), "detection", study$secondary_seeds,
    outbreaks = FALSE, generated_outbreaks = study$density[[density]]
  )
}

# Baselines that break what the statistical detectors assume, one at a
# time, on the same generated outbreaks as `main`: overdispersed counts,
# a trend, holiday dips, a second winter wave, and results arriving days
# after sampling.
robustness <- list(
  baseline_overdispersed = list(baseline = list(overdispersion = 2)),
  baseline_trend = list(baseline = list(trend = 0.1)),
  baseline_holidays = list(baseline = list(holidays = TRUE)),
  baseline_double_season = list(baseline = list(season = "double")),
  baseline_reporting_delay = list(reporting_delay_days = study$reporting_delay_days),
  geography_metropolitan = list(geography = "metropolitan")
)
for (name in names(robustness)) {
  do.call(declare_generated, c(list(name, "detection", study$secondary_seeds), robustness[[name]]))
}
# The second region's own negative control: its alarm rate on nothing.
declare(
  "geography_metropolitan_control", "detection", study$secondary_seeds,
  outbreaks = FALSE, geography = "metropolitan"
)

# The comparators, on the same generated histories: every setting in
# comparator_settings.R, the weekly-count methods at every other lattice
# level as well, so none loses merely by watching one series per
# pathogen, or by the setting chosen for it.
source(file.path("data-raw", "validation", "comparator_settings.R"))
comparators <- c(
  lapply(comparator_settings, function(x) c(list(method = x$method), x$args)),
  lapply(comparator_level_settings, function(x) c(list(method = x$method, level = x$level), x$args))
)
for (name in names(comparators)) {
  do.call(declare_generated, c(list(name, "comparator", study$seeds), comparators[[name]]))
}

# And some of them on a history with nothing seeded in it, so their
# alarm rate can be read next to EpiSODIC's own negative control.
for (name in c("comparator_same_place_14", "comparator_shewhart_region", "comparator_scan")) {
  do.call(
    declare,
    c(
      list(paste0(name, "_control"), "comparator", study$seeds),
      comparators[[name]],
      list(outbreaks = FALSE)
    )
  )
}

# The alarm burden
#
# Lattice suppression removes restatements of one signal; it does nothing
# about independent false alarms, whose number grows with what is
# watched. Each copy is another eight endemic pathogens with nothing
# seeded in them, watched exactly as the originals are, so every alarm
# raised is a false one and the growth is the burden itself.
for (copies in study$pathogen_copies) {
  declare(
    paste0("burden_pathogens_x", copies), "detection", study$burden_seeds,
    outbreaks = FALSE, pathogen_copies = copies
  )
}

# A nightly schedule tests the last complete week again on every run
# until the next one completes, and with results still arriving each
# retest sees a little more of it. Weekly and nightly over the same
# delayed histories: the difference is what the retesting costs.
declare(
  "burden_delay_weekly", "detection", study$burden_seeds,
  outbreaks = FALSE, reporting_delay_days = study$reporting_delay_days
)
declare(
  "burden_delay_nightly", "detection", study$burden_seeds,
  outbreaks = FALSE, reporting_delay_days = study$reporting_delay_days,
  run_interval_days = 1L
)

# The operating-point sweep: sensitivity against false alarms per
# stream-week, which is how this literature presents an aberration
# detector. A sweep for the paper, presented as a curve, on the generated
# outbreaks. It is not a licence to move the shipped defaults.
#
# The shipped configuration is one point, run once, and belongs to both
# curves: it is farrington alpha 0.01 and same_place 3-in-14 at the same
# time. Listing it under each heading would run the identical
# configuration twice and put two identical points on the plot.
operating_points <- list(
  list(
    key = "shipped",
    dimension = "shipped",
    label = "shipped defaults (alpha 0.01, same_place 3 in 14)",
    config = NULL
  ),
  list(
    key = "farrington_alpha_0001",
    dimension = "farrington.alpha",
    label = "farrington alpha 0.001",
    config = list(farrington = list(alpha = 0.001))
  ),
  list(
    key = "farrington_alpha_005",
    dimension = "farrington.alpha",
    label = "farrington alpha 0.05",
    config = list(farrington = list(alpha = 0.05))
  ),
  list(
    key = "same_place_2_in_14",
    dimension = "same_place",
    label = "same_place 2 in 14",
    config = list(same_place = list(default_n_cases = 2, default_k_days = 14))
  ),
  list(
    key = "same_place_4_in_14",
    dimension = "same_place",
    label = "same_place 4 in 14",
    config = list(same_place = list(default_n_cases = 4, default_k_days = 14))
  ),
  list(
    key = "same_place_3_in_7",
    dimension = "same_place",
    label = "same_place 3 in 7",
    config = list(same_place = list(default_n_cases = 3, default_k_days = 7))
  )
)
for (point in operating_points) {
  declare_generated(
    paste0("sweep_", point$key), "detection", study$sweep_seeds,
    config = point$config
  )
}

# --------------------------------------------------------------------
# Running them
# --------------------------------------------------------------------
# Workers: EPISODIC_VALIDATION_WORKERS, or every core this process may
# use. Each worker is a fork of this session, which is what keeps the
# pkgload::load_all() copy of EpiSODIC in every worker; a plan that
# starts fresh R sessions would load an installed EpiSODIC instead,
# and episodic_validation_lapply() refuses that. A replicate at study
# size peaks at about 0.6 GB, so the memory to allow is roughly 0.6 GB
# per worker.
workers <- Sys.getenv("EPISODIC_VALIDATION_WORKERS", unset = "")
workers <- if (nzchar(workers)) {
  suppressWarnings(as.integer(workers))
} else {
  parallelly::availableCores()
}
if (length(workers) != 1 || is.na(workers) || workers < 1) {
  stop(
    "EPISODIC_VALIDATION_WORKERS must be a whole number of at least 1.",
    call. = FALSE
  )
}
if (workers > 1 && !parallelly::supportsMulticore()) {
  stop(
    "Running replicates in parallel here needs forked workers, which this ",
    "platform or session does not support. Set ",
    "EPISODIC_VALIDATION_WORKERS=1 to run sequentially.",
    call. = FALSE
  )
}
if (workers > 1) {
  future::plan("multicore", workers = workers)
} else {
  future::plan("sequential")
}
say("workers: ", workers)

# The cache is two levels deep: each finished replicate under
# results/raw/units/<scenario>/, and each combined scenario beside it as
# before. An interruption loses only the replicates that were running.
unit_path <- function(name, seed) {
  file.path(raw_dir, "units", name, paste0("seed_", seed, ".rds"))
}
scenario_path <- function(name) file.path(raw_dir, paste0(name, ".rds"))

# Written to a temporary name and renamed, so a replicate killed while
# saving leaves no file the cache would take for a finished one.
save_rds_atomic <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  partial <- paste0(path, ".partial")
  saveRDS(object, partial)
  if (!file.rename(partial, path)) {
    stop("Could not move ", partial, " to ", path, ".", call. = FALSE)
  }
  invisible(path)
}

pending <- Filter(
  function(spec) fresh || !file.exists(scenario_path(spec$name)),
  specs
)
for (spec in specs) {
  if (!spec$name %in% names(pending)) {
    say("scenario '", spec$name, "' reused from ", scenario_path(spec$name))
  }
}
units <- unlist(lapply(pending, function(spec) {
  lapply(spec$seeds, function(seed) list(name = spec$name, seed = seed))
}), recursive = FALSE, use.names = FALSE)
units <- Filter(
  function(u) fresh || !file.exists(unit_path(u$name, u$seed)),
  units
)

# Longest first within each part, so the slowest replicates do not start last and hold
# the study open with every other worker idle. Relative cost only, from
# a timed run: a replicate costs about its number of pathogen copies
# times its number of runs, and a comparator, which replays no detection
# run, next to nothing.
unit_cost <- function(u) {
  spec <- specs[[u$name]]
  if (spec$fun == "comparator") {
    # A comparator replays no detection run: a few seconds, except the
    # scan, with its 999 Monte Carlo replicates per pathogen per run, and
    # Farrington, which fits a model per stream per run and so costs more
    # than a detection replay where there are many streams.
    return(switch(spec$args$method,
      scan = 0.6,
      farrington = if (grepl("_(institution|ward)", u$name)) 3 else 0.6,
      0.05
    ))
  }
  copies <- if (is.null(spec$args$pathogen_copies)) 1 else spec$args$pathogen_copies
  interval <- if (is.null(spec$args$run_interval_days)) 7 else spec$args$run_interval_days
  copies * 7 / interval
}
# The headline first: EpiSODIC's main scenario and the comparators on the
# same outbreaks are what a version is judged on, and everything else
# explains them. Their replicates can be read from the cache while the
# rest still runs.
is_headline <- function(u) {
  u$name == "main" || (startsWith(u$name, "comparator_") && !endsWith(u$name, "_control"))
}
units <- units[order(
  !vapply(units, is_headline, logical(1)),
  -vapply(units, unit_cost, numeric(1))
)]
unit_paths <- vapply(units, function(u) unit_path(u$name, u$seed), character(1))
say(length(units), " replicate(s) to run, over ", length(pending), " scenario(s)")

run_unit <- function(u) {
  spec <- specs[[u$name]]
  t0 <- Sys.time()
  common <- list(
    seeds = u$seed,
    end_date = study$end_date,
    history_years = study$history_years,
    evaluation_weeks = study$evaluation_weeks,
    min_recall = study$min_recall,
    min_precision = study$min_precision
  )
  fun <- switch(spec$fun,
    detection = episodic_validate_detection,
    comparator = episodic_validate_comparator
  )
  result <- do.call(fun, c(common, spec$args))
  save_rds_atomic(result, unit_path(u$name, u$seed))
  say(
    "replicate '", u$name, "' seed ", u$seed, " done in ",
    round(as.numeric(Sys.time() - t0, units = "mins"), 1), " min (",
    sum(file.exists(unit_paths)), " of ", length(units), ")"
  )
  NULL
}
invisible(episodic_validation_lapply(units, run_unit))
future::plan("sequential")

combined <- lapply(specs, function(spec) {
  if (!spec$name %in% names(pending)) {
    return(readRDS(scenario_path(spec$name)))
  }
  result <- episodic_validate_combine(lapply(
    spec$seeds,
    function(seed) readRDS(unit_path(spec$name, seed))
  ))
  save_rds_atomic(result, scenario_path(spec$name))
  say("scenario '", spec$name, "' combined from ", length(spec$seeds), " replicate(s)")
  result
})

is_sweep <- startsWith(names(combined), "sweep_")
scenarios <- combined[!is_sweep]
sweep <- combined[is_sweep]
for (point in operating_points) {
  key <- paste0("sweep_", point$key)
  attr(sweep[[key]], "label") <- point$label
  attr(sweep[[key]], "dimension") <- point$dimension
}

# --------------------------------------------------------------------
# Writing it out
# --------------------------------------------------------------------
# Every row says what produced it and what it rests on: the package
# version and resolved config_hash, so a number in the paper traces back
# to the configuration that computed it; the seeds, runs and
# stream-weeks behind it, so a rate is never read without its
# denominator in the same file; and the outbreaks seeded per history,
# since predictive value depends on that and is not a property of the
# method alone.
stamp <- function(df, scenario, result) {
  n <- nrow(df)
  cbind(
    scenario = rep(scenario, n),
    package_version = rep(result$meta$package_version, n),
    config_hash = rep(result$meta$config_hash %||% NA_character_, n),
    n_seeds_total = rep(result$meta$n_seeds, n),
    n_runs = rep(result$meta$n_runs, n),
    n_stream_weeks = rep(result$meta$n_stream_weeks, n),
    outbreaks_per_history = rep(result$meta$outbreaks_per_history, n),
    df,
    stringsAsFactors = FALSE
  )
}

collect <- function(named_results, part) {
  do.call(rbind, lapply(names(named_results), function(name) {
    stamp(named_results[[name]][[part]], name, named_results[[name]])
  }))
}

all_results <- c(scenarios, sweep)
write_csv <- function(df, file) {
  utils::write.csv(df, file.path(results_dir, file), row.names = FALSE)
  say("wrote ", file, " (", nrow(df), " rows)")
}

write_csv(collect(all_results, "summary"), "summary.csv")
write_csv(collect(all_results, "outbreaks"), "outbreaks.csv")
write_csv(collect(all_results, "clusters"), "clusters.csv")
write_csv(collect(all_results, "runs"), "runs.csv")

headline <- function(result, metric, group, column = "estimate") {
  row <- result$summary[
    result$summary$metric == metric & result$summary$group == group,
  ]
  if (nrow(row) == 0) NA_real_ else row[[column]][1]
}

# A result restricted to some of its seeds, for the paired comparisons:
# the robustness and density scenarios run on the secondary seeds, and
# are read against `main` on exactly those.
on_seeds <- function(result, seeds) {
  keep <- function(x) x[x$seed %in% seeds, , drop = FALSE]
  out <- result
  out$outbreaks <- keep(result$outbreaks)
  out$clusters <- keep(result$clusters)
  out$runs <- keep(result$runs)
  out$detections <- keep(result$detections)
  out$stream_levels <- keep(result$stream_levels)
  out$summary <- episodic_validation_summarise(
    out$outbreaks, out$clusters, out$runs,
    detections = out$detections, stream_levels = out$stream_levels
  )
  out$meta$seeds <- seeds
  out$meta$n_seeds <- length(seeds)
  out$meta$n_stream_weeks <- sum(out$runs$stream_weeks)
  out
}
main_secondary <- on_seeds(scenarios$main, study$secondary_seeds)

# The headline numbers of one result as one row, with the counts and
# intervals behind each.
headline_row <- function(name, result) {
  get <- function(metric, group, column = "estimate") headline(result, metric, group, column)
  data.frame(
    scenario = name,
    n_seeds = result$meta$n_seeds,
    outbreaks_per_history = result$meta$outbreaks_per_history,
    sensitivity = get("sensitivity", "all outbreaks"),
    sensitivity_detected = get("sensitivity", "all outbreaks", "numerator"),
    sensitivity_outbreaks = get("sensitivity", "all outbreaks", "denominator"),
    sensitivity_ci_low = get("sensitivity", "all outbreaks", "ci_low"),
    sensitivity_ci_high = get("sensitivity", "all outbreaks", "ci_high"),
    ppv = get("ppv", "all clusters raised"),
    ppv_true = get("ppv", "all clusters raised", "numerator"),
    ppv_clusters = get("ppv", "all clusters raised", "denominator"),
    ppv_ci_low = get("ppv", "all clusters raised", "ci_low"),
    ppv_ci_high = get("ppv", "all clusters raised", "ci_high"),
    ppv_once = get("ppv", "each outbreak counted once"),
    ppv_once_reached = get("ppv", "each outbreak counted once", "numerator"),
    ppv_once_ci_low = get("ppv", "each outbreak counted once", "ci_low"),
    ppv_once_ci_high = get("ppv", "each outbreak counted once", "ci_high"),
    ppv_once_visible = get("ppv", "each outbreak counted once, after lattice suppression"),
    false_alarms = get("false_alarms", "all clusters raised", "numerator"),
    false_alarms_per_1000_stream_weeks = get("false_alarms", "all clusters raised"),
    false_alarms_ci_low = get("false_alarms", "all clusters raised", "ci_low"),
    false_alarms_ci_high = get("false_alarms", "all clusters raised", "ci_high"),
    stream_weeks = result$meta$n_stream_weeks,
    false_alarms_per_run = get("false_alarms", "with reconciliation (clusters), per run"),
    alarms_per_outbreak = get("alarms_per_outbreak", "with reconciliation (clusters)"),
    raw_alarms_per_outbreak = get("alarms_per_outbreak", "without reconciliation (raw detections)"),
    raw_false_alarms_per_run = get("false_alarms", "without reconciliation (raw detections), per run"),
    median_delay_days = get("delay_from_first_case", "detected outbreaks that began inside the window"),
    km_median_delay_days = get("time_to_detection_km_median", "outbreaks that began inside the window, misses censored"),
    stringsAsFactors = FALSE
  )
}

# Time to detection, with the outbreaks nothing found kept in as censored
# observations. A median over the detected ones alone is biased downward,
# and the bias is worst exactly where the method is weakest.
km_rows <- do.call(rbind, lapply(names(all_results), function(name) {
  km <- all_results[[name]]$time_to_detection
  if (nrow(km) == 0) {
    return(NULL)
  }
  cbind(scenario = name, km, stringsAsFactors = FALSE)
}))
write_csv(km_rows, "time_to_detection_km.csv")

# Does the priority score rank true outbreaks above false alarms? The
# score exists to decide what an epidemiologist looks at first, so its
# ranking is a claim the system makes whether or not anyone measures it.
counted <- scenarios$main$clusters[scenarios$main$clusters$counted, ]
write_csv(
  episodic_validation_calibration(counted$priority_score, counted$true_positive),
  "priority_score_calibration.csv"
)

# Sensitivity to the matching thresholds: the headline numbers should not
# depend on the particular pair chosen. Re-matched from the replay that
# has already been run, so the sweep costs arithmetic.
threshold_grid <- expand.grid(
  min_recall = c(0.2, 0.35, 0.5, 0.65, 0.8),
  min_precision = c(0.2, 0.35, 0.5, 0.65, 0.8)
)
threshold_rows <- do.call(rbind, lapply(seq_len(nrow(threshold_grid)), function(i) {
  rematched <- episodic_validate_rethreshold(
    scenarios$main,
    min_recall = threshold_grid$min_recall[i],
    min_precision = threshold_grid$min_precision[i]
  )
  kept <- rematched$summary[
    rematched$summary$group_type %in% c("overall", "outbreak_shape", "reconciliation"),
  ]
  cbind(
    min_recall = threshold_grid$min_recall[i],
    min_precision = threshold_grid$min_precision[i],
    kept,
    stringsAsFactors = FALSE
  )
}))
write_csv(threshold_rows, "threshold_sensitivity.csv")

# Sensitivity as curves along each axis of the outbreak design, for
# EpiSODIC and every method measured on the same generated outbreaks.
# Bins run below and well past every rule's threshold.
axes <- list(
  n_cases = c(2, 3, 5, 10, 20, 61),
  duration_days = c(1, 8, 15, 29, 57, 86),
  n_places = c(1, 2, 4, 8, 21),
  n_institutions = c(1, 2, 4, 8, 21),
  excess_catchment = c(0, 0.5, 1, 2, 4, Inf),
  excess_local = c(0, 10, 30, 100, 300, Inf),
  setting = NULL
)
generated_design <- names(scenarios)[vapply(
  scenarios,
  function(r) isTRUE(r$meta$generated_outbreaks > 0),
  logical(1)
)]
curves <- do.call(rbind, lapply(generated_design, function(name) {
  result <- scenarios[[name]]
  do.call(rbind, lapply(names(axes), function(axis) {
    curve <- episodic_validation_sensitivity_curve(result$outbreaks, axis, axes[[axis]])
    cbind(scenario = name, n_seeds_total = result$meta$n_seeds, curve, stringsAsFactors = FALSE)
  }))
}))
write_csv(curves, "sensitivity_curves.csv")

# The reconciliation ablation: the main replay read as clusters and as
# raw detections, and each detector alone at each level, unreconciled.
main_summary <- scenarios$main$summary
write_csv(
  stamp(main_summary[main_summary$group_type == "reconciliation", ], "main", scenarios$main),
  "reconciliation_ablation.csv"
)
write_csv(
  stamp(main_summary[main_summary$group_type == "detector_level_unreconciled", ], "main", scenarios$main),
  "unreconciled_by_detector_level.csv"
)

# EpiSODIC against every comparator, one row each. Each method's
# false-alarm rate is over its own unit watched, named in `unit_watched`.
comparator_names <- grep("^comparator_", names(scenarios), value = TRUE)
comparator_names <- comparator_names[!endsWith(comparator_names, "_control")]
unit_watched <- function(result) {
  method <- result$meta$method
  if (is.null(method)) {
    return("stream")
  }
  if (identical(method, "same_place")) {
    return("place")
  }
  if (identical(method, "scan")) {
    return("pathogen")
  }
  paste(result$meta$level, "series")
}
comparison <- do.call(rbind, lapply(c("main", comparator_names), function(name) {
  result <- scenarios[[name]]
  control <- scenarios[[paste0(name, "_control")]] %||%
    if (name == "main") scenarios$negative_control else NULL
  cbind(
    headline_row(name, result),
    method = result$meta$method %||% "episodic",
    level = result$meta$level %||% "lattice",
    unit_watched = unit_watched(result),
    control_alarms_per_1000_unit_weeks = if (is.null(control)) NA_real_ else headline(control, "alarms", "all clusters raised"),
    stringsAsFactors = FALSE
  )
}))
write_csv(comparison, "comparators.csv")

# Predictive value against seeding density, on the secondary seeds. The
# single density is `main` on those seeds.
density <- do.call(rbind, list(
  headline_row("density_half", scenarios$density_half),
  headline_row("main (single density)", main_secondary),
  headline_row("density_double", scenarios$density_double)
))
write_csv(density, "density.csv")

# Robustness: each baseline variant and the second region against `main`
# on the same seeds, which carry the same generated outbreaks.
robust <- do.call(rbind, c(
  list(headline_row("main (same seeds)", main_secondary)),
  lapply(c(names(robustness), "geography_metropolitan_control"), function(name) {
    headline_row(name, scenarios[[name]])
  })
))
write_csv(robust, "robustness.csv")

# What each detector actually adds. Which one fired first says who got
# there first, not what would be lost without it: two detectors may both
# find an outbreak, and the loser looks worthless until the winner is
# removed. This is that comparison, stated directly rather than left to
# be read out of two rows of summary.csv.
drop_one <- do.call(rbind, lapply(episodic_validation_detectors(), function(dropped) {
  scenario <- scenarios[[paste0("drop_", dropped)]]
  base_sensitivity <- headline(scenarios$main, "sensitivity", "all outbreaks")
  without_sensitivity <- headline(scenario, "sensitivity", "all outbreaks")
  by_setting <- vapply(
    sort(unique(scenarios$main$outbreaks$setting)),
    function(setting) {
      with_it <- scenarios$main$outbreaks
      without <- scenario$outbreaks
      sum(with_it$detected[with_it$setting == setting]) -
        sum(without$detected[without$setting == setting])
    },
    numeric(1)
  )
  data.frame(
    detector_removed = dropped,
    config_hash = scenario$meta$config_hash,
    sensitivity_with = base_sensitivity,
    sensitivity_without = without_sensitivity,
    sensitivity_lost = base_sensitivity - without_sensitivity,
    detected_with = headline(scenarios$main, "sensitivity", "all outbreaks", "numerator"),
    detected_without = headline(scenario, "sensitivity", "all outbreaks", "numerator"),
    outbreaks = headline(scenario, "sensitivity", "all outbreaks", "denominator"),
    # Rates are per 1,000 stream-weeks, and the two scenarios do not
    # watch the same number of streams: same_place and rare_trigger
    # create streams of their own, so removing one shrinks the
    # denominator as well as the numerator. The counts and their
    # denominators are here so that never has to be guessed at.
    false_alarms_per_1000_with = headline(scenarios$main, "false_alarms", "all clusters raised"),
    false_alarms_per_1000_without = headline(scenario, "false_alarms", "all clusters raised"),
    false_alarm_count_with = headline(scenarios$main, "false_alarms", "all clusters raised", "numerator"),
    false_alarm_count_without = headline(scenario, "false_alarms", "all clusters raised", "numerator"),
    stream_weeks_with = scenarios$main$meta$n_stream_weeks,
    stream_weeks_without = scenario$meta$n_stream_weeks,
    # Outbreaks no longer found, by setting, in seed-detections.
    detections_lost_by_setting = paste(
      names(by_setting)[by_setting != 0],
      by_setting[by_setting != 0],
      sep = "=",
      collapse = " "
    ),
    stringsAsFactors = FALSE
  )
}))
write_csv(drop_one, "drop_one.csv")

# The alarm burden, one row per scenario: what was watched, what
# Farrington's significance level promised, and the false alarms that
# were actually raised, per week of calendar time and per 1,000
# stream-weeks.
burden <- do.call(rbind, lapply(grep("^burden_", names(scenarios), value = TRUE), function(name) {
  result <- scenarios[[name]]
  data.frame(
    scenario = name,
    config_hash = result$meta$config_hash,
    n_seeds = result$meta$n_seeds,
    pathogens = 8 * result$meta$pathogen_copies,
    run_interval_days = result$meta$run_interval_days,
    reporting_delay_days = result$meta$reporting_delay_days,
    streams_per_run = stats::median(result$runs$n_streams),
    farrington_tests_per_run = headline(
      result, "farrington_tests", "stream-weeks tested per run", "median"
    ),
    farrington_nominal_false_alarms_per_run = headline(
      result, "farrington_nominal_false_alarms",
      "sum of the significance levels tested at", "median"
    ),
    false_alarms = headline(result, "false_alarms", "all clusters raised, per week watched", "numerator"),
    weeks_watched = headline(result, "false_alarms", "all clusters raised, per week watched", "denominator"),
    false_alarms_per_week = headline(result, "false_alarms", "all clusters raised, per week watched"),
    false_alarms_per_week_ci_low = headline(result, "false_alarms", "all clusters raised, per week watched", "ci_low"),
    false_alarms_per_week_ci_high = headline(result, "false_alarms", "all clusters raised, per week watched", "ci_high"),
    false_alarms_per_1000_stream_weeks = headline(result, "false_alarms", "all clusters raised"),
    stream_weeks = result$meta$n_stream_weeks,
    stringsAsFactors = FALSE
  )
}))
write_csv(burden, "alarm_burden.csv")

# The operating-point curve itself, one row per point.
curve <- do.call(rbind, lapply(names(sweep), function(name) {
  result <- sweep[[name]]
  data.frame(
    point = name,
    dimension = attr(result, "dimension"),
    label = attr(result, "label"),
    config_hash = result$meta$config_hash,
    n_seeds = result$meta$n_seeds,
    outbreaks_per_history = result$meta$outbreaks_per_history,
    sensitivity = headline(result, "sensitivity", "all outbreaks"),
    ppv = headline(result, "ppv", "all clusters raised"),
    false_alarms_per_1000_stream_weeks = headline(result, "false_alarms", "all clusters raised"),
    stream_weeks = result$meta$n_stream_weeks,
    median_delay_days = headline(
      result,
      "delay_from_first_case",
      "detected outbreaks that began inside the window"
    ),
    stringsAsFactors = FALSE
  )
}))
write_csv(curve, "operating_points.csv")

write_csv(
  data.frame(
    key = c(
      "package_version",
      "end_date",
      "seeds",
      "secondary_seeds",
      "generated_outbreaks_per_history",
      "density_half_single_double",
      "history_years",
      "evaluation_weeks",
      "sweep_seeds",
      "min_recall",
      "min_precision",
      "reference_outbreak_offsets",
      "generated_window",
      "run_dates",
      "stream_weeks_main",
      "workers",
      "quick_mode", "rehearsal",
      "generated_at",
      "elapsed_minutes"
    ),
    value = c(
      scenarios$main$meta$package_version,
      format(study$end_date),
      paste(study$seeds, collapse = " "),
      paste(study$secondary_seeds, collapse = " "),
      study$density[["single"]],
      paste(study$density, collapse = " "),
      study$history_years,
      study$evaluation_weeks,
      paste(study$sweep_seeds, collapse = " "),
      study$min_recall,
      study$min_precision,
      paste(names(offsets), offsets, sep = "=", collapse = " "),
      paste(format(scenarios$main$meta$generated_window), collapse = " to "),
      paste(range(format(scenarios$main$meta$run_dates)), collapse = " to "),
      scenarios$main$meta$n_stream_weeks,
      workers,
      quick, rehearsal,
      format(Sys.time()),
      round(as.numeric(Sys.time() - started, units = "mins"), 1)
    ),
    stringsAsFactors = FALSE
  ),
  "study_meta.csv"
)

# Outbreaks that were already over when the replay began have a delay
# that measures the replay's start date and nothing else. They are kept
# in the sensitivity figures and excluded from the timeliness ones; if
# any turn up, say so here rather than leaving it to be noticed in the
# CSV.
for (name in c("main", "reference_shapes")) {
  retrospective <- scenarios[[name]]$outbreaks[
    !scenarios[[name]]$outbreaks$fully_prospective,
  ]
  if (nrow(retrospective) > 0) {
    say(
      "NOTE: ", nrow(retrospective), " of ",
      nrow(scenarios[[name]]$outbreaks),
      " seeded outbreaks of '", name, "' began before the first run and are ",
      "excluded from the timeliness figures: ",
      paste(sort(unique(retrospective$outbreak_id)), collapse = ", ")
    )
  }
}

say("done. Results in ", results_dir)
print(scenarios$main)
