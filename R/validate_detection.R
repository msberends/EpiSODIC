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

#' Measure Detection Against Known Truth
#'
#' The dashboard's Performance screen measures this
#' instance against its own epidemiologists' verdicts. That is the right
#' operational metric and a circular one for a paper: it reports what the
#' board thought of what the system showed them, and an outbreak the
#' detectors miss never becomes a cluster for anyone to have an opinion
#' about, so sensitivity cannot be measured that way at all.
#'
#' This measures the detectors against outbreaks that are known to be
#' there because they were put there. It generates synthetic history with
#' [episodic_simulate_cases()], replays it week by week through
#' [episodic_run_cron()] against a throwaway database, and compares the
#' clusters that came out against the ground truth that went in.
#'
#' @section How a cluster is matched to an outbreak:
#'
#' On the cases themselves, in both directions, never on overlapping
#' dates. An endemic winter cluster spanning the same fortnight as a
#' seeded outbreak overlaps it perfectly in time and shares not one case
#' with it.
#'
#' - An **outbreak is detected** when some cluster's final membership
#'   holds at least `min_recall` of the outbreak's cases.
#' - A **cluster is a true positive** when at least `min_precision` of
#'   its own cases belong to one seeded outbreak. Anything else is a
#'   false alarm.
#'
#' Both thresholds are arguments because both are choices, and a result
#' that only holds at one particular pair of values is not a result.
#' Sweep them and see ([episodic_validate_rethreshold()] does it without
#' replaying anything; `data-raw/validation/` does it over a grid).
#'
#' @section Three delays, not one:
#'
#' The day something first appeared on the board that turned out to be
#' this outbreak (`delay_from_open`), the day what was on the board was
#' mostly this outbreak (`delay_from_first`), and the day it held most of
#' the whole outbreak, cases still to come included, are three different
#' claims. They can be days apart. All three are reported, because
#' picking one and calling it "the delay" would be choosing a number
#' rather than measuring one.
#'
#' @section Why it replays week by week:
#'
#' A single run over the whole history says nothing about timeliness: it
#' sees the outbreak's last case at the same moment as its first. So the
#' replay steps `run_date` forward one week at a time and hands each run
#' only the cases sampled on or before that date - what a laboratory
#' extract taken that day would actually have contained.
#'
#' Two consequences worth knowing before reading any number out of this.
#' Farrington needs `(farrington$b + 1) * 52` weeks of history and MEM
#' needs two seasons, so an evaluation window that starts before the
#' baseline requirement is met measures the warm-up rather than the
#' method: keep `history_years` at 4 or more if the statistical detectors
#' are meant to be running. And outbreaks begin inside the evaluation
#' window and, when that is long enough, at least four weeks before its
#' last run, so each is watched from its first case; one still going on at
#' the last run is judged on the cases sampled by then.
#'
#' @section Cost:
#'
#' Every run refits Farrington for every eligible stream, so the cost is
#' roughly (seeds x weeks) full detection runs. The defaults are
#' deliberately small - one seed, a short window, a single year of
#' history - so this returns in seconds and can be run from an example.
#' They are a demonstration of the machinery, not a study: at one year of
#' history the statistical detectors have no baseline to fit against and
#' report nothing, and one seed is one realisation. The study lives in
#' `data-raw/validation/`, is measured in minutes to hours, and is not
#' run by the test suite, by `R CMD check`, or by anything a user
#' installs.
#'
#' @section Running replicates in parallel:
#'
#' Seeds are independent replicates, each with its own database. With
#' `future.apply` installed they are mapped over whatever
#' `future::plan()` is set, so `future::plan("multicore", workers = 8)`
#' replays eight seeds at once. The result is identical to a sequential
#' run. The default plan is sequential. Under `pkgload::load_all()` use
#' a forking plan: workers that start a fresh R session would load an
#' installed EpiSODIC instead, and that is an error rather than a result.
#' Replicates measured separately combine with
#' [episodic_validate_combine()].
#'
#' @param seeds RNG seeds to replicate over. Seeds are the replicates:
#'   one realisation of a stochastic generator is an anecdote, so the
#'   summary reports medians and interquartile ranges across them.
#' @param end_date The last day of generated history, and the last run
#'   the replay makes. Defaults to today, which means two runs on
#'   different days are not comparable; pin it for anything whose numbers
#'   are going to be quoted.
#' @param history_years Years of endemic history before the evaluation
#'   window, for the detectors to build a baseline from.
#' @param evaluation_weeks Weekly runs to replay.
#' @param warmup_weeks Weekly runs made before the evaluation window and
#'   not scored. Surveillance runs continuously, and a replay that starts
#'   cold evaluates every detector's whole lookback in its first run,
#'   raising at once what would have been raised, and dealt with, over
#'   the weeks before. The default, 13 weeks, covers the longest lookback
#'   the shipped configuration uses (90 days). A cluster opened during
#'   the warm-up is not counted as an alarm
#'   (`episodic_validation_cluster_rows()`); no seeded outbreak begins in
#'   it. Weekly whatever `run_interval_days` is: the
#'   warm-up exists to bring the state up to date, not to be measured.
#'   The generated history is the same whatever the warm-up.
#' @param min_recall,min_precision The matching thresholds described
#'   above.
#' @param n_outbreaks How many outbreaks to seed in each history. 0
#'   generates history with nothing seeded in it, which is the negative
#'   control: every alarm raised on it is a false one. A seed has the same
#'   endemic history whatever the number, and the first outbreaks of a
#'   larger number are those of a smaller one.
#' @param detectors Which detectors to switch on, for a drop-one
#'   analysis. Any of `"farrington"`, `"mem"`, `"same_place"` and
#'   `"rare_trigger"`; the rest are switched off in the instance
#'   configuration this writes, so `config_hash` records which ran.
#' @param config Further instance configuration to write, as a nested
#'   list (e.g. `list(farrington = list(alpha = 0.01))`), merged over the
#'   shipped defaults and validated the same way an operator's file is.
#'   It may not set any detector's `enabled` key - that is what
#'   `detectors` is for, and two mechanisms for one setting is one too
#'   many.
#' @param pathogen_config Optional per-pathogen overrides: a data frame
#'   (or a path to a CSV) with a `pathogen` column and any subset of the
#'   columns from `inst/config/episodic_default_pathogen_config.csv`.
#'   Merged row-by-row over the shipped defaults the same way
#'   `EPISODIC_PATHOGEN_CONFIG` is.
#' @param pathogen_copies Passed to [episodic_simulate_cases()]: how
#'   many independent copies of the endemic pathogens to watch. Each copy
#'   inherits its original's per-pathogen configuration and `same_place`
#'   rule, so it is watched exactly as the original is. With
#'   `n_outbreaks = 0` this measures how the false-alarm burden grows
#'   with the number of pathogens an instance watches.
#' @param run_interval_days Days between runs: 7 (the default) replays
#'   one run a week, 1 replays a nightly schedule, on which the last
#'   complete week is tested again by every run until the next one
#'   completes.
#' @param reporting_delay_days The mean number of days from sampling until
#'   a result is in the laboratory's extract. Each case's delay is drawn
#'   from a Poisson distribution with this mean, independently of the
#'   cases themselves, and a run is handed only the cases whose result is
#'   in by its date. 0 (the default) hands every run every case sampled on
#'   or before it. With a delay and a nightly `run_interval_days`, a week
#'   is retested as its late results arrive, which is what this measures.
#' @param baseline,geography Passed to [episodic_simulate_cases()]: the
#'   background's departures from a seasonal Poisson process, and the
#'   synthetic region. A seed has the same outbreaks (pathogen, size and
#'   days) under every value of either.
#' @param quiet If `TRUE` (the default), the per-run progress
#'   [episodic_run_cron()] writes is suppressed; a replay is hundreds of
#'   lines of it. Warnings and errors are not suppressed.
#' @return An `episodic_validation` object: a list of
#'   \describe{
#'     \item{`outbreaks`}{One row per (seed, seeded outbreak): whether it
#'       was detected, by which cluster and which detector, how much of
#'       it that cluster held, how late (three ways - see below), and how
#'       much of it was still to come at that moment.}
#'     \item{`clusters`}{One row per (seed, cluster raised): its case-set
#'       precision, whether it counts as a true positive, its priority
#'       score, and which detectors fired on it.}
#'     \item{`runs`}{One row per (seed, run): streams watched, the
#'       stream-weeks they stand for, the hypotheses Farrington tested and
#'       the false alarms that implied, clusters raised, and how many of
#'       those survived lattice suppression.}
#'     \item{`detections`}{One row per (seed, run, raw detection): every
#'       detection every run reported, counted as an alarm of its own as
#'       it would be without reconciliation, lattice suppression or
#'       persistence across runs, with the seeded outbreak it is
#'       attributed to and whether it is a true alarm (at least
#'       `min_precision` of its cases from that outbreak). Detections do
#'       not depend on cluster state, so this unreconciled view comes
#'       from the same replay as the reconciled one.}
#'     \item{`stream_levels`}{Streams watched per (seed, run, lattice
#'       level), the denominator for rates per level.}
#'     \item{`overlap`}{Every (run, cluster, outbreak) that shared a
#'       case, which is the raw material both tables above are derived
#'       from.}
#'     \item{`truth`}{What was injected: the outbreak table and the
#'       case-level membership, per seed. Kept with the result so the
#'       matching thresholds can be varied afterwards
#'       ([episodic_validate_rethreshold()]) without replaying anything.}
#'     \item{`time_to_detection`}{The Kaplan-Meier curve of days to
#'       detection over the outbreaks that began inside the evaluation
#'       window, with the ones nothing found kept in as right-censored
#'       observations rather than dropped.}
#'     \item{`summary`}{The headline numbers, one row per metric and
#'       group.}
#'     \item{`meta`}{The package version, the resolved `config_hash`, the
#'       thresholds, the seeds, and the denominators every figure rests
#'       on.}
#'   }
#' @seealso [episodic_synthetic_ground_truth()] for what is being
#'   measured against, and [episodic_run_cron()] for the detection run
#'   this replays.
#' @examples
#' \donttest{
#' result <- episodic_validate_detection()
#' result$summary[result$summary$metric == "sensitivity", ]
#' }
#' @export
episodic_validate_detection <- function(seeds = 1,
                                        end_date = Sys.Date(),
                                        history_years = 1,
                                        evaluation_weeks = 4,
                                        warmup_weeks = 13,
                                        min_recall = 0.5,
                                        min_precision = 0.5,
                                        n_outbreaks = 6,
                                        detectors = episodic_validation_detectors(),
                                        config = NULL,
                                        pathogen_config = NULL,
                                        pathogen_copies = 1L,
                                        run_interval_days = 7L,
                                        reporting_delay_days = 0,
                                        baseline = list(),
                                        geography = "northern",
                                        quiet = TRUE) {
  seeds <- episodic_validation_check_seeds(seeds)
  baseline <- episodic_synthetic_baseline_options(baseline)
  geography <- episodic_synthetic_geography_name(geography)
  n_outbreaks <- episodic_simulation_whole_number(n_outbreaks, "n_outbreaks", at_least = 0)
  if (!is.numeric(pathogen_copies) || length(pathogen_copies) != 1 ||
    is.na(pathogen_copies) || pathogen_copies < 1 ||
    pathogen_copies != round(pathogen_copies)) {
    stop("`pathogen_copies` must be a single whole number of at least 1.", call. = FALSE)
  }
  if (!is.numeric(run_interval_days) || length(run_interval_days) != 1 ||
    is.na(run_interval_days) || !run_interval_days %in% 1:7) {
    stop("`run_interval_days` must be a whole number of days from 1 to 7.", call. = FALSE)
  }
  if (!is.numeric(reporting_delay_days) || length(reporting_delay_days) != 1 ||
    is.na(reporting_delay_days) || reporting_delay_days < 0 ||
    !is.finite(reporting_delay_days)) {
    stop("`reporting_delay_days` must be a single number of days, 0 or more.", call. = FALSE)
  }
  episodic_validation_check_threshold(min_recall, "min_recall")
  episodic_validation_check_threshold(min_precision, "min_precision")
  if (!is.numeric(evaluation_weeks) || length(evaluation_weeks) != 1 ||
    is.na(evaluation_weeks) || evaluation_weeks < 1) {
    stop("`evaluation_weeks` must be a single number of at least 1.", call. = FALSE)
  }
  episodic_validation_check_warmup(warmup_weeks)
  if (!is.numeric(history_years) || length(history_years) != 1 ||
    is.na(history_years) || history_years <= 0) {
    stop("`history_years` must be a single positive number of years.", call. = FALSE)
  }

  config_path <- episodic_validation_config_file(detectors, config)
  on.exit(unlink(dirname(config_path), recursive = TRUE), add = TRUE)
  resolved <- episodic_config_resolve(config_path)
  if (pathogen_copies > 1) {
    # The copies' same_place rules can only be read off the resolved
    # configuration, so the file is written twice.
    config <- episodic_validation_copy_settings(config, resolved, pathogen_copies)
    unlink(dirname(config_path), recursive = TRUE)
    config_path <- episodic_validation_config_file(detectors, config)
    resolved <- episodic_config_resolve(config_path)
    pathogen_config <- episodic_validation_copy_pathogen_config(
      pathogen_config,
      pathogen_copies
    )
  }
  config_hash <- episodic_config_hash(resolved)$hash
  region <- episodic_geography_config(resolved)

  pc_path <- episodic_validation_pathogen_config_file(pathogen_config)
  # Only the file written here from a data frame; a path the caller
  # passed is theirs.
  if (is.data.frame(pathogen_config)) {
    on.exit(unlink(pc_path), add = TRUE)
  }

  last_run <- episodic_validation_last_run_date(end_date)
  run_dates <- seq(
    last_run - 7 * (as.integer(evaluation_weeks) - 1L),
    last_run,
    by = as.integer(run_interval_days)
  )
  generate_from <- min(run_dates) - round(history_years * 365)
  onset_window <- episodic_validation_onset_window(run_dates)
  warmup_dates <- episodic_validation_warmup_dates(run_dates, warmup_weeks)
  if (length(warmup_dates) > 0 && min(warmup_dates) <= generate_from) {
    stop(
      "The warm-up runs start before the generated history does: lengthen ",
      "`history_years` or shorten `warmup_weeks`.",
      call. = FALSE
    )
  }

  replicates <- episodic_validation_lapply(seeds, function(seed) {
    episodic_validation_replicate(
      seed = seed,
      generate_from = generate_from,
      generate_to = last_run,
      run_dates = run_dates,
      warmup_dates = warmup_dates,
      n_outbreaks = n_outbreaks,
      onset_window = onset_window,
      config_path = config_path,
      pathogen_config_path = pc_path,
      min_recall = min_recall,
      min_precision = min_precision,
      quiet = quiet,
      pathogen_copies = pathogen_copies,
      run_interval_days = run_interval_days,
      reporting_delay_days = reporting_delay_days,
      baseline = baseline,
      geography = geography,
      region = region
    )
  })

  bind <- function(name) {
    parts <- lapply(replicates, function(r) r[[name]])
    out <- do.call(rbind, parts)
    rownames(out) <- NULL
    out
  }
  outbreak_rows <- bind("outbreaks")
  cluster_rows <- bind("clusters")
  run_rows <- bind("runs")
  detection_rows <- bind("detections")
  stream_levels <- bind("stream_levels")

  structure(
    list(
      outbreaks = outbreak_rows,
      clusters = cluster_rows,
      runs = run_rows,
      detections = detection_rows,
      stream_levels = stream_levels,
      overlap = bind("overlap"),
      truth = list(
        outbreaks = bind("truth_outbreaks"),
        cases = bind("truth_cases")
      ),
      time_to_detection = episodic_validation_km_from(outbreak_rows),
      summary = episodic_validation_summarise(
        outbreak_rows,
        cluster_rows,
        run_rows,
        detections = detection_rows,
        stream_levels = stream_levels
      ),
      meta = list(
        package_version = as.character(utils::packageVersion("EpiSODIC")),
        config_hash = config_hash,
        detectors = sort(detectors),
        seeds = seeds,
        n_seeds = length(seeds),
        run_dates = run_dates,
        n_runs = length(run_dates),
        warmup_weeks = as.integer(warmup_weeks),
        generated_from = generate_from,
        generated_to = last_run,
        history_years = history_years,
        min_recall = min_recall,
        min_precision = min_precision,
        outbreaks_per_history = n_outbreaks,
        onset_window = onset_window,
        pathogen_copies = pathogen_copies,
        run_interval_days = run_interval_days,
        reporting_delay_days = reporting_delay_days,
        baseline = baseline,
        geography = geography,
        n_stream_weeks = sum(run_rows$stream_weeks),
        generated_at = Sys.time()
      )
    ),
    class = "episodic_validation"
  )
}

#' @rdname episodic_validate_detection
#' @param x An `episodic_validation` object.
#' @param ... Ignored.
#' @export
print.episodic_validation <- function(x, ...) {
  meta <- x$meta
  cat("EpiSODIC detection validation\n")
  cat(
    "  EpiSODIC ", meta$package_version,
    ", config ", substr(meta$config_hash, 1, 12),
    ", detectors: ", paste(meta$detectors, collapse = ", "), "\n",
    sep = ""
  )
  cat(
    "  ", meta$n_seeds, " seed(s) x ", meta$n_runs, " weekly run(s), ",
    format(min(meta$run_dates)), " to ", format(max(meta$run_dates)),
    "\n",
    sep = ""
  )
  cat(
    "  ", nrow(x$outbreaks), " seeded outbreak(s), ",
    sum(x$clusters$counted), " cluster(s) raised, ",
    meta$n_stream_weeks, " stream-week(s)\n",
    sep = ""
  )
  cat(
    "  matching: recall >= ", meta$min_recall,
    ", precision >= ", meta$min_precision, "\n\n",
    sep = ""
  )
  headline <- x$summary[
    x$summary$group_type == "overall" &
      x$summary$metric %in% c(
        "sensitivity",
        "ppv",
        "false_alarms",
        "delay_from_first_case",
        "time_to_detection_km_median"
      ),
    c("metric", "group", "estimate", "ci_low", "ci_high", "unit")
  ]
  print(headline, row.names = FALSE, digits = 3)
  invisible(x)
}

#' The censored time-to-detection curve for a set of outbreak rows
#'
#' Over the outbreaks that began inside the evaluation window only: one
#' that was already over when the replay started was handed to the first
#' run whole, so its delay measures the replay's start date.
#' @param outbreaks Per-outbreak rows.
#' @return `episodic_validation_km()`'s data frame.
#' @keywords internal
#' @noRd
episodic_validation_km_from <- function(outbreaks) {
  prospective <- outbreaks[outbreaks$fully_prospective, , drop = FALSE]
  episodic_validation_km(
    ifelse(
      prospective$detected,
      prospective$delay_from_first,
      prospective$censor_days
    ),
    prospective$detected
  )
}

#' Make a replay's pathogen copies pathogens of its database's own
#'
#' A copy (`"Norovirus #2"`) is a pathogen that exists only in the replay,
#' so no name of it resolves, and a run holds its cases and refuses to
#' start. Each copy is added the way an admin adds a pathogen of an
#' instance's own, under an account of the throwaway database's own,
#' before the first run. It has no parent: the cases of a pathogen count
#' towards its parent too, so an original with its copies as children
#' would be watched on the cases of all of them, and the copies would not
#' be independent. A copy's settings come from
#' `episodic_validation_copy_settings()` and
#' `episodic_validation_copy_pathogen_config()`.
#'
#' @param db_path The replicate's database, not created yet.
#' @param copies `pathogen_copies`, at least 2.
#' @return Invisibly, the ids the copies received.
#' @keywords internal
#' @noRd
episodic_validation_register_copies <- function(db_path, copies) {
  con <- episodic_db_create(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  originals <- episodic_synthetic_pathogen_profiles()$pathogen
  user_id <- episodic_db_app_user_insert(
    con,
    username = "validation",
    full_name = "Validation replay",
    email = "validation@localhost",
    password_hash = "!",
    is_admin = TRUE
  )
  ids <- unlist(lapply(seq(2L, copies), function(j) {
    vapply(originals, function(original) {
      episodic_pathogen_custom_record(
        con,
        name = episodic_synthetic_copy_name(original, j),
        user_id = user_id,
        definition = paste0("An independent copy of ", original, ", generated for a validation replay")
      )
    }, character(1), USE.NAMES = FALSE)
  }))
  invisible(ids)
}

#' Every detector, as configuration section names
#' @keywords internal
#' @noRd
episodic_validation_detectors <- function() {
  episodic_detectors
}

#' One replicate: one seed, its own database, its own weekly replay
#'
#' Every replicate gets a throwaway SQLite database of its own from
#' `tempfile()` and removes it afterwards. It never touches a live
#' instance, and it deliberately does not go through `episodic_demo()`,
#' which creates a user account, sets four environment variables and
#' writes configuration files beside the database.
#' @keywords internal
#' @noRd
episodic_validation_replicate <- function(seed,
                                          generate_from,
                                          generate_to,
                                          run_dates,
                                          warmup_dates = as.Date(character(0)),
                                          n_outbreaks,
                                          onset_window,
                                          config_path,
                                          pathogen_config_path = NA,
                                          min_recall,
                                          min_precision,
                                          quiet,
                                          pathogen_copies = 1L,
                                          run_interval_days = 7L,
                                          reporting_delay_days = 0,
                                          baseline = list(),
                                          geography = "northern",
                                          region = episodic_geography_config(
                                            episodic_config_resolve(config_path)
                                          )) {
  cases <- episodic_validation_history(
    seed = seed,
    start_date = generate_from,
    end_date = generate_to,
    n_outbreaks = n_outbreaks,
    onset_window = onset_window,
    pathogen_copies = pathogen_copies,
    baseline = baseline,
    geography = geography
  )
  truth <- episodic_synthetic_ground_truth(cases)
  truth_cases <- merge(
    truth$cases,
    cases[, c("source_key", "sample_date")],
    by = "source_key"
  )

  db_path <- tempfile(pattern = "episodic-validation-", fileext = ".sqlite")
  on.exit(unlink(db_path), add = TRUE)
  if (pathogen_copies > 1) {
    episodic_validation_register_copies(db_path, pathogen_copies)
  }

  available <- as.Date(cases$sample_date) +
    episodic_validation_reporting_delays(nrow(cases), reporting_delay_days, seed)
  membership <- list()
  cluster_snapshots <- list()
  run_rows <- list()
  raw <- list()
  raw_membership <- list()
  levels <- list()

  for (run_date in as.list(c(warmup_dates, run_dates))) {
    extract <- cases[available <= run_date, , drop = FALSE]
    run <- function() {
      episodic_run_cron(
        cases = extract,
        db_path = db_path,
        episodic_config_path = config_path,
        pathogen_config_path = pathogen_config_path,
        run_date = run_date,
        host = "validation",
        account = "validation",
        backfill = FALSE
      )
    }
    run_id <- if (isTRUE(quiet)) suppressMessages(run()) else run()

    captured <- episodic_validation_capture(
      db_path,
      run_id,
      run_date,
      run_interval_days,
      region = region
    )
    membership[[length(membership) + 1]] <- captured$membership
    cluster_snapshots[[length(cluster_snapshots) + 1]] <- captured$clusters
    run_rows[[length(run_rows) + 1]] <- captured$run
    raw[[length(raw) + 1]] <- captured$detections
    raw_membership[[length(raw_membership) + 1]] <- captured$detection_membership
    levels[[length(levels) + 1]] <- captured$stream_levels
  }

  membership <- episodic_validation_rbind(
    membership,
    c("run_date", "cluster_id", "source_key")
  )
  snapshots <- episodic_validation_rbind(
    cluster_snapshots,
    c(
      "run_date",
      "cluster_id",
      "n_cases",
      "priority_score",
      "suppressed",
      "merged"
    )
  )
  runs <- do.call(rbind, run_rows)

  # Only the evaluation window is measured: the warm-up runs bring the
  # database up to date and are then set aside, their own runs, streams
  # and raw alarms with them. The clusters they opened stay on the board
  # and are judged in `episodic_validation_cluster_rows()`.
  scored <- function(x) x[as.Date(x$run_date) %in% run_dates, , drop = FALSE]
  runs <- scored(runs)
  membership <- scored(membership)
  overlap <- episodic_validation_mark_visible(
    episodic_validation_overlap(membership, truth_cases),
    snapshots
  )
  detections <- scored(episodic_validation_rbind(
    raw,
    names(episodic_validation_detections_empty())[1:6]
  ))
  raw_membership <- scored(episodic_validation_rbind(
    raw_membership,
    c("run_date", "cluster_id", "source_key")
  ))
  detections <- if (nrow(detections) == 0) {
    episodic_validation_detections_empty()
  } else {
    episodic_validation_detection_rows(
      detections,
      episodic_validation_overlap(raw_membership, truth_cases),
      min_precision = min_precision
    )
  }
  stream_levels <- scored(do.call(rbind, levels))
  clusters <- episodic_validation_cluster_rows(
    overlap[overlap$run_date == max(run_dates), , drop = FALSE],
    episodic_validation_cluster_table(db_path, snapshots),
    min_precision = min_precision,
    evaluation_start = min(run_dates)
  )
  outbreak_rows <- episodic_validation_outbreak_rows(
    overlap,
    truth$outbreaks,
    truth_cases,
    run_dates,
    min_recall = min_recall,
    min_precision = min_precision,
    clusters = clusters
  )
  outbreak_rows <- episodic_validation_outbreak_raw_alarms(outbreak_rows, detections)

  # How many clusters each run put in front of an epidemiologist, before
  # and after lattice suppression. Counted from first appearance rather
  # than from the run's own detections: a cluster is new to the board the
  # week it opens, and is not new again the week after.
  opened <- clusters$opened_run
  new_at <- function(d) !is.na(opened) & opened == d & clusters$counted
  runs$n_clusters_new <- vapply(
    runs$run_date,
    function(d) sum(new_at(d)),
    integer(1)
  )
  runs$n_clusters_new_visible <- vapply(
    runs$run_date,
    function(d) sum(new_at(d) & !clusters$suppressed),
    integer(1)
  )

  # rep() rather than plain assignment: a replicate that raised no
  # clusters at all - which is what a negative control usually is - has
  # zero-row frames here, and `frame$seed <- seed` refuses those.
  outbreak_rows$seed <- rep(seed, nrow(outbreak_rows))
  clusters$seed <- rep(seed, nrow(clusters))
  runs$seed <- rep(seed, nrow(runs))
  overlap$seed <- rep(seed, nrow(overlap))
  truth$outbreaks$seed <- rep(seed, nrow(truth$outbreaks))
  truth_cases$seed <- rep(seed, nrow(truth_cases))
  detections$seed <- rep(seed, nrow(detections))
  stream_levels$seed <- rep(seed, nrow(stream_levels))
  list(
    outbreaks = outbreak_rows,
    clusters = clusters,
    runs = runs,
    detections = detections,
    stream_levels = stream_levels,
    overlap = overlap,
    truth_outbreaks = truth$outbreaks,
    truth_cases = truth_cases
  )
}

#' The history one replicate is measured on
#'
#' At the volume of the synthetic region, and paired: a seed has the same
#' outbreaks and the same endemic cases for every method, and as far as
#' they can be under every variant of the baseline, the region and the
#' number of outbreaks. Without the `outbreak_id` column: no method may see
#' which cases belong to an outbreak.
#' @param seed,start_date,end_date,n_outbreaks,onset_window,pathogen_copies,baseline,geography
#'   As in [episodic_simulate_cases()].
#' @return Case data, carrying its ground truth.
#' @keywords internal
#' @noRd
episodic_validation_history <- function(seed,
                                        start_date,
                                        end_date,
                                        n_outbreaks,
                                        onset_window,
                                        pathogen_copies = 1L,
                                        baseline = list(),
                                        geography = "northern") {
  cases <- episodic_simulate_cases(
    n_rows = NULL,
    n_outbreaks = n_outbreaks,
    start_date = start_date,
    end_date = end_date,
    geography = geography,
    seed = seed,
    onset_window = onset_window,
    baseline = baseline,
    pathogen_copies = pathogen_copies,
    paired = TRUE
  )
  cases$outbreak_id <- NULL
  cases
}

#' Where outbreaks may begin in a replay
#'
#' Inside the evaluation window, and at least four weeks before its last
#' run, so every outbreak is watched from its first case and for long
#' enough to have a chance of being found. A window shorter than four
#' weeks puts every onset on the first run.
#' @param run_dates The replay's run dates.
#' @return Two `Date`s, as `episodic_simulate_cases()` takes them.
#' @keywords internal
#' @noRd
episodic_validation_onset_window <- function(run_dates) {
  first <- min(run_dates)
  last <- max(max(run_dates) - 28, first)
  c(first, last)
}

#' Days from sampling until each result is in the extract
#'
#' Drawn from a stream of its own, seeded from the replicate's seed, so
#' the cases are the same whatever the delay, and the generator's own
#' random stream and the caller's are left as they were.
#'
#' @param n The number of cases.
#' @param mean_days `reporting_delay_days`; 0 means none at all.
#' @param seed The replicate's seed.
#' @return An integer vector of `n` delays in days.
#' @keywords internal
#' @noRd
episodic_validation_reporting_delays <- function(n, mean_days, seed) {
  if (mean_days == 0) {
    return(integer(n))
  }
  previous_seed <- episodic_seed_snapshot()
  on.exit(episodic_seed_restore(previous_seed), add = TRUE)
  set.seed(seed + 104729L)
  stats::rpois(n, mean_days)
}

#' What one completed run leaves behind, read back
#' @keywords internal
#' @noRd
episodic_validation_capture <- function(db_path,
                                        run_id,
                                        run_date,
                                        run_interval_days = 7L,
                                        region = episodic_geography_config()) {
  con <- episodic_db_connect(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  run <- episodic_db_get_query(
    con,
    "SELECT run_id, status, n_streams, n_detections
       FROM episodic_detection_run WHERE run_id = ?",
    params = list(run_id)
  )
  if (nrow(run) != 1 || !run$status[1] %in% c("success", "partial")) {
    stop(
      "A validation replay run finished with status '",
      if (nrow(run) == 1) run$status[1] else "<no run row>",
      "' on ",
      format(run_date),
      ". The replay stops here rather than summarising a partial replay ",
      "as though it were a complete one.",
      call. = FALSE
    )
  }
  farrington <- episodic_db_get_query(
    con,
    "SELECT n_tests, n_detections, expected_false_alarms
       FROM episodic_detection_run_detector
      WHERE run_id = ? AND detector = 'farrington'",
    params = list(run_id)
  )
  # A replay with Farrington switched off tested nothing with it: NA,
  # not zero tests.
  if (nrow(farrington) == 0) {
    farrington <- data.frame(
      n_tests = NA_integer_,
      n_detections = NA_integer_,
      expected_false_alarms = NA_real_
    )
  }
  clusters <- episodic_db_get_query(
    con,
    "SELECT cluster_id, n_cases, priority_score, suppressed_by, merged_into
       FROM episodic_cluster WHERE origin = 'detected'"
  )
  membership <- episodic_db_get_query(
    con,
    "SELECT cc.cluster_id AS cluster_id, c.source_key AS source_key
       FROM episodic_cluster_case cc
       JOIN episodic_case c ON c.case_id = cc.case_id"
  )
  # This run's raw detections, each with the cases of its stream between
  # its own first and last day: the alarm it would have been on its own,
  # by the membership rule reconciliation itself links cases by.
  detections <- episodic_db_get_query(
    con,
    "SELECT d.detection_id, d.detector, d.stream_id, d.cluster_id,
            d.first_day, d.last_day, d.expected, d.params, s.level, s.pathogen
       FROM episodic_detection d
       JOIN episodic_stream s ON s.stream_id = d.stream_id
      WHERE d.run_id = ?",
    params = list(run_id)
  )
  detection_cases <- lapply(seq_len(nrow(detections)), function(i) {
    episodic_db_cases_for_stream_id(
      con,
      detections$stream_id[i],
      columns = "source_key",
      first_day = detections$first_day[i],
      last_day = detections$last_day[i],
      geography = region
    )$source_key
  })
  streams <- episodic_db_get_query(
    con,
    "SELECT level, COUNT(*) AS n_streams FROM episodic_stream GROUP BY level"
  )
  list(
    run = data.frame(
      run_date = run_date,
      run_id = run$run_id[1],
      n_streams = as.integer(run$n_streams[1]),
      # What this run's streams stand for in calendar time: a nightly run
      # watches each stream for a day of the week, not a whole week.
      stream_weeks = as.integer(run$n_streams[1]) * run_interval_days / 7,
      weeks = run_interval_days / 7,
      n_detections = as.integer(run$n_detections[1]),
      n_farrington_tests = as.integer(farrington$n_tests[1]),
      n_farrington_detections = as.integer(farrington$n_detections[1]),
      farrington_expected_false_alarms = as.numeric(
        farrington$expected_false_alarms[1]
      ),
      stringsAsFactors = FALSE
    ),
    clusters = episodic_validation_stamp(
      run_date,
      data.frame(
        cluster_id = clusters$cluster_id,
        n_cases = clusters$n_cases,
        priority_score = clusters$priority_score,
        suppressed = !is.na(clusters$suppressed_by),
        merged = !is.na(clusters$merged_into),
        stringsAsFactors = FALSE
      )
    ),
    membership = episodic_validation_stamp(
      run_date,
      data.frame(
        cluster_id = membership$cluster_id,
        source_key = membership$source_key,
        stringsAsFactors = FALSE
      )
    ),
    detections = data.frame(
      detection_id = as.integer(detections$detection_id),
      run_date = rep(as.Date(run_date), nrow(detections)),
      detector = as.character(detections$detector),
      level = as.character(detections$level),
      pathogen = as.character(detections$pathogen),
      n_cases = lengths(detection_cases),
      # What the detector itself said: its expectation over the window
      # and its parameters, and the cluster reconciliation filed it in.
      expected = as.numeric(detections$expected),
      params = as.character(detections$params),
      filed_in = as.integer(detections$cluster_id),
      stringsAsFactors = FALSE
    ),
    detection_membership = episodic_validation_stamp(
      run_date,
      data.frame(
        cluster_id = rep(as.integer(detections$detection_id), lengths(detection_cases)),
        source_key = as.character(unlist(detection_cases, use.names = FALSE)),
        stringsAsFactors = FALSE
      )
    ),
    stream_levels = data.frame(
      run_date = rep(as.Date(run_date), nrow(streams)),
      level = as.character(streams$level),
      n_streams = as.integer(streams$n_streams),
      stream_weeks = as.integer(streams$n_streams) * run_interval_days / 7,
      stringsAsFactors = FALSE
    )
  )
}

#' Put the run's date on every row of a snapshot, including none of them
#'
#' `data.frame(run_date = a_date, cluster_id = integer(0))` is an error
#' about differing numbers of rows, and a run that raised no clusters at
#' all is the ordinary state of a negative control rather than a
#' mistake.
#' @keywords internal
#' @noRd
episodic_validation_stamp <- function(run_date, frame) {
  frame$run_date <- rep(as.Date(run_date), nrow(frame))
  frame[, c("run_date", setdiff(names(frame), "run_date")), drop = FALSE]
}

#' Every cluster the replay raised, in its final state
#'
#' `opened_run` is the first run the cluster was seen in, not the first
#' run a detection was linked to it: a cluster is on the board from the
#' moment it exists.
#' @keywords internal
#' @noRd
episodic_validation_cluster_table <- function(db_path, snapshots) {
  con <- episodic_db_connect(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  clusters <- episodic_db_get_query(
    con,
    "SELECT c.cluster_id, c.n_cases, c.priority_score, c.detector_agreement,
            c.suppressed_by, c.merged_into, s.level, s.pathogen
       FROM episodic_cluster c
       JOIN episodic_stream s ON s.stream_id = c.stream_id
      WHERE c.origin = 'detected'"
  )
  detections <- episodic_db_get_query(
    con,
    "SELECT d.cluster_id, d.detector, r.run_date
       FROM episodic_detection d
       JOIN episodic_detection_run r ON r.run_id = d.run_id
      WHERE d.cluster_id IS NOT NULL"
  )
  first_detector <- rep(NA_character_, nrow(clusters))
  all_detectors <- rep(NA_character_, nrow(clusters))
  for (i in seq_len(nrow(clusters))) {
    mine <- detections[detections$cluster_id == clusters$cluster_id[i], ]
    if (nrow(mine) == 0) {
      next
    }
    earliest <- mine[mine$run_date == min(mine$run_date), ]
    first_detector[i] <- paste(sort(unique(earliest$detector)), collapse = "+")
    all_detectors[i] <- paste(sort(unique(mine$detector)), collapse = "+")
  }
  opened <- vapply(
    clusters$cluster_id,
    function(id) {
      seen <- snapshots$run_date[snapshots$cluster_id == id]
      if (length(seen) == 0) NA_real_ else as.numeric(min(seen))
    },
    numeric(1)
  )
  data.frame(
    cluster_id = clusters$cluster_id,
    level = clusters$level,
    pathogen = clusters$pathogen,
    n_cases = clusters$n_cases,
    priority_score = clusters$priority_score,
    detector_agreement = clusters$detector_agreement,
    suppressed = !is.na(clusters$suppressed_by),
    merged = !is.na(clusters$merged_into),
    opened_run = as.Date(opened, origin = "1970-01-01"),
    first_detector = first_detector,
    detectors = all_detectors,
    stringsAsFactors = FALSE
  )
}

#' `rbind()` a list of frames, with an empty one of the right shape
#'
#' `do.call(rbind, list())` is `NULL`, and a `NULL` here would travel a
#' long way before anything noticed it was not a table with no rows in
#' it.
#' @keywords internal
#' @noRd
episodic_validation_rbind <- function(parts, columns) {
  parts <- parts[vapply(parts, function(p) nrow(p) > 0, logical(1))]
  if (length(parts) == 0) {
    empty <- as.data.frame(
      stats::setNames(rep(list(logical(0)), length(columns)), columns)
    )
    return(empty)
  }
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}

#' The instance configuration one validation run is made under
#'
#' Written into a temporary directory of its own and removed afterwards,
#' so a harness run leaves nothing behind and cannot pick up an
#' operator's `EPISODIC_CONFIG` by accident: the path is handed to
#' [episodic_run_cron()] directly.
#'
#' It goes through `episodic_config_validate()` like any operator's file,
#' so a misspelled key in `config` stops the study before it has spent an
#' hour producing numbers under settings that were never in force.
#' @keywords internal
#' @noRd
episodic_validation_config_file <- function(detectors, config) {
  known <- episodic_validation_detectors()
  if (!is.character(detectors) || anyNA(detectors) || length(detectors) == 0) {
    stop(
      "`detectors` must name at least one of ",
      paste(known, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  unknown <- setdiff(detectors, known)
  if (length(unknown) > 0) {
    stop(
      "`detectors` names no such detector: ",
      paste(unknown, collapse = ", "),
      ". Known detectors are ",
      paste(known, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  if (!is.null(config) && !is.list(config)) {
    stop("`config` must be a nested list, or NULL.", call. = FALSE)
  }
  sets_enabled <- vapply(
    known,
    function(d) !is.null(config[[d]]) && "enabled" %in% names(config[[d]]),
    logical(1)
  )
  if (any(sets_enabled)) {
    stop(
      "`config` sets `",
      paste0(known[sets_enabled], ".enabled", collapse = "`, `"),
      "`. Switch detectors on and off with `detectors`, which is the one ",
      "place this harness reads them from.",
      call. = FALSE
    )
  }

  settings <- if (is.null(config)) list() else config
  for (detector in known) {
    settings[[detector]] <- c(
      settings[[detector]],
      list(enabled = detector %in% detectors)
    )
  }
  directory <- tempfile(pattern = "episodic-validation-config-")
  dir.create(directory)
  path <- file.path(directory, "episodic.yaml")
  writeLines(yaml::as.yaml(settings), path)
  path
}

#' Resolve the `pathogen_config` argument to a temp CSV path (or NA)
#'
#' @param pathogen_config `NULL` (no override), a data frame, or a path.
#' @return `NA` (no override) or the path to a temp CSV.
#' @keywords internal
#' @noRd
episodic_validation_pathogen_config_file <- function(pathogen_config) {
  if (is.null(pathogen_config)) {
    return(NA_character_)
  }
  if (is.character(pathogen_config) && length(pathogen_config) == 1) {
    if (!file.exists(pathogen_config)) {
      stop(
        "`pathogen_config` points at '",
        pathogen_config,
        "', which does not exist.",
        call. = FALSE
      )
    }
    return(pathogen_config)
  }
  if (is.data.frame(pathogen_config)) {
    if (!"pathogen" %in% names(pathogen_config)) {
      stop("`pathogen_config` must have a 'pathogen' column.", call. = FALSE)
    }
    path <- tempfile(
      pattern = "episodic-validation-pathogen-config-",
      fileext = ".csv"
    )
    utils::write.csv(pathogen_config, path, row.names = FALSE)
    return(path)
  }
  stop(
    "`pathogen_config` must be NULL, a data frame, or a path to a CSV.",
    call. = FALSE
  )
}

#' The `same_place` rules of the pathogen copies, added to `config`
#'
#' A copy is watched exactly as its original is, so an original with a
#' rule of its own passes it on.
#'
#' @param config The caller's configuration list, or `NULL`.
#' @param resolved The configuration resolved from it.
#' @param copies `pathogen_copies`.
#' @return `config`, with `same_place.overrides` for every copy of an
#'   overridden synthetic pathogen.
#' @keywords internal
#' @noRd
episodic_validation_copy_settings <- function(config, resolved, copies) {
  config <- if (is.null(config)) list() else config
  overrides <- resolved$same_place$overrides
  originals <- intersect(
    episodic_synthetic_pathogen_profiles()$pathogen,
    names(overrides)
  )
  for (pathogen in originals) {
    for (j in seq(2L, copies)) {
      name <- episodic_synthetic_copy_name(pathogen, j)
      config$same_place$overrides[[name]] <- overrides[[pathogen]]
    }
  }
  config
}

#' The per-pathogen configuration of the pathogen copies
#'
#' @param pathogen_config The caller's `pathogen_config`: `NULL`, a data
#'   frame or a path.
#' @param copies `pathogen_copies`.
#' @return A data frame: the whole resolved per-pathogen configuration
#'   (shipped defaults with the caller's rows over them), plus one row per
#'   copy of each synthetic pathogen, carrying its original's values.
#' @keywords internal
#' @noRd
episodic_validation_copy_pathogen_config <- function(pathogen_config, copies) {
  overlay_path <- episodic_validation_pathogen_config_file(pathogen_config)
  if (is.data.frame(pathogen_config)) {
    on.exit(unlink(overlay_path), add = TRUE)
  }
  resolved <- episodic_pathogen_config_resolve(overlay_path)
  originals <- resolved[
    resolved$pathogen %in% episodic_synthetic_pathogen_profiles()$pathogen, ,
    drop = FALSE
  ]
  copied <- lapply(seq(2L, copies), function(j) {
    copy <- originals
    copy$pathogen <- episodic_synthetic_copy_name(originals$pathogen, j)
    copy
  })
  out <- do.call(rbind, c(list(resolved), copied))
  rownames(out) <- NULL
  out
}

#' Refuse a warm-up that cannot mean anything
#' @keywords internal
#' @noRd
episodic_validation_check_warmup <- function(warmup_weeks) {
  if (!is.numeric(warmup_weeks) || length(warmup_weeks) != 1 ||
    is.na(warmup_weeks) || warmup_weeks < 0 ||
    warmup_weeks != round(warmup_weeks)) {
    stop("`warmup_weeks` must be a single whole number of weeks, 0 or more.", call. = FALSE)
  }
  invisible(warmup_weeks)
}

#' The warm-up runs before a replay's evaluation window
#'
#' Weekly, ending one week before the first evaluation run, so the run
#' after the last of them is the first one scored.
#' @param run_dates The evaluation runs.
#' @param warmup_weeks From `episodic_validation_check_warmup()`.
#' @return A sorted `Date` vector, empty for no warm-up.
#' @keywords internal
#' @noRd
episodic_validation_warmup_dates <- function(run_dates, warmup_weeks) {
  episodic_validation_check_warmup(warmup_weeks)
  if (warmup_weeks == 0) {
    return(as.Date(character(0)))
  }
  min(run_dates) - 7L * rev(seq_len(as.integer(warmup_weeks)))
}

#' The last run date of a replay: the end of the last complete week
#'
#' The statistical detectors test whole weeks, so a replay that stepped
#' to an arbitrary weekday would hand the last run a partial one. Which
#' week counts as complete is `episodic_last_complete_week_start()`'s
#' answer and not a second one taken here: two definitions of the same
#' boundary would put the replay's run dates a week away from the weeks
#' Farrington actually tested at them.
#' @keywords internal
#' @noRd
episodic_validation_last_run_date <- function(end_date) {
  end_date <- as.Date(end_date)
  if (length(end_date) != 1 || is.na(end_date)) {
    stop("`end_date` must be a single date.", call. = FALSE)
  }
  episodic_last_complete_week_start(end_date) + 6
}

#' @keywords internal
#' @noRd
episodic_validation_check_seeds <- function(seeds) {
  if (!is.numeric(seeds) || length(seeds) == 0 || anyNA(seeds)) {
    stop("`seeds` must be one or more RNG seeds, without NA.", call. = FALSE)
  }
  if (anyDuplicated(seeds) > 0) {
    stop(
      "`seeds` repeats ",
      paste(unique(seeds[duplicated(seeds)]), collapse = ", "),
      ". A repeated seed is the same realisation twice, which would ",
      "narrow every interval this reports without adding a replicate.",
      call. = FALSE
    )
  }
  as.numeric(seeds)
}

#' @keywords internal
#' @noRd
episodic_validation_check_threshold <- function(value, name) {
  if (!is.numeric(value) || length(value) != 1 || is.na(value) ||
    value <= 0 || value > 1) {
    stop(
      "`",
      name,
      "` must be a single share above 0 and at most 1.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}
