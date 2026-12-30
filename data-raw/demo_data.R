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

# Builds inst/demo/episodic_demo_data.rds, the synthetic data
# episodic_demo() runs on.
#
# Detection is stochastic in which streams it flags, so a draw is only
# kept if the demo built from it shows what a demo should: one open
# epidemic, the Influenza A season at region level, and a handful of open
# outbreaks, of which at least one has an end-of-outbreak probability.
# Candidate draws are tried seed by seed, each built into a full demo with
# episodic_demo() itself, and the first that passes is written.
#
# Run from the package root:
#   Rscript data-raw/demo_data.R
#
# Four years: the least on which MEM (`mem.min_climatology_years`, with
# the seasons it needs before the current one) fits Influenza A
# thresholds. Every further year is mostly more first-run Farrington,
# which is what the demo waits for. RSV is left out so that Influenza A
# is the one seasonal pathogen.

pkgload::load_all(quiet = TRUE)

run_date <- as.Date("2026-02-01") # a Sunday, in the influenza season
out_path <- file.path("inst", "demo", "episodic_demo_data.rds")
max_tries <- 20L

demo_draw <- function(seed) {
  pathogens <- setdiff(episodic_synthetic_pathogen_profiles()$pathogen, "RSV")
  history <- episodic_generator(
    n_rows = 8000L, n_outbreaks = 12L,
    start_date = run_date - 4 * 365, end_date = run_date,
    pathogens = pathogens, seed = seed
  )
  # Outbreaks that began in the ten weeks before `run_date`, so that the
  # dashboard has outbreaks open to assess; they come without background
  # cases of their own (`n_rows` is exactly their cases).
  window <- list(start_date = run_date - 70, end_date = run_date - 3)
  recent_outbreaks <- episodic_simulate_outbreaks(
    n_outbreaks = 5L, start_date = window$start_date, end_date = window$end_date,
    pathogens = pathogens, seed = seed + 1000L
  )
  recent <- episodic_generator(
    n_rows = sum(recent_outbreaks$n_cases), n_outbreaks = 5L,
    start_date = window$start_date, end_date = window$end_date,
    pathogens = pathogens, seed = seed + 1000L
  )
  # Both draws number their patients and samples from 1: the recent ones
  # are given keys of their own.
  recent$patient_key <- sub("^PT-", "PT-R", recent$patient_key)
  recent$source_key <- sub("^SIM-", "SIMR-", recent$source_key)
  recent$lab_number <- sub("^LABSIM-", "LABSIMR-", recent$lab_number)
  cases <- rbind(history, recent)
  cases$outbreak_id <- NULL # the answer, which no detector may see
  attr(cases, "episodic_ground_truth") <- NULL
  cases <- cases[order(cases$sample_date), , drop = FALSE]
  rownames(cases) <- NULL
  list(
    cases = cases,
    denominators = episodic_synthetic_denominators(
      start_date = run_date - 4 * 365, end_date = run_date, seed = seed
    ),
    run_date = run_date
  )
}

# What the app's rails show as open once the demo is built.
demo_open <- function(db_path) {
  con <- episodic_db_connect(db_path)
  on.exit(DBI::dbDisconnect(con))
  outbreaks <- episodic_app_open_clusters(con, lang = "en")
  epidemics <- episodic_app_open_epidemics(con, lang = "en")
  list(
    outbreaks = if (nrow(outbreaks) > 0) outbreaks[, c("pathogen", "level")] else
      data.frame(pathogen = character(0), level = character(0)),
    epidemics = if (nrow(epidemics) > 0) epidemics[, c("pathogen", "level")] else
      data.frame(pathogen = character(0), level = character(0))
  )
}

demo_outbreak_end <- function(db_path) {
  con <- episodic_db_connect(db_path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(
    con,
    "SELECT COUNT(*) n FROM episodic_cluster_forecast
      WHERE kind = 'outbreak_end' AND status = 'computed'
        AND run_id = (SELECT MAX(run_id) FROM episodic_detection_run)"
  )$n
}

dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
for (seed in seq_len(max_tries)) {
  draw <- demo_draw(seed)
  saveRDS(draw, out_path, compress = "xz")
  db_path <- tempfile(fileext = ".sqlite")
  suppressMessages(episodic_demo(db_path = db_path, launch = FALSE))
  open <- demo_open(db_path)
  epidemics <- open$epidemics
  outbreaks <- open$outbreaks
  n_end <- demo_outbreak_end(db_path)
  message(
    "seed ", seed, ": epidemics [",
    paste(paste(epidemics$pathogen, epidemics$level), collapse = "; "),
    "], ", nrow(outbreaks), " open outbreak(s) [",
    paste(sort(unique(outbreaks$pathogen)), collapse = ", "),
    "], ", n_end, " end-of-outbreak probability(ies)"
  )
  passes <- nrow(epidemics) == 1 &&
    startsWith(epidemics$pathogen, "Influenza A") &&
    epidemics$level == "pathogen_region" &&
    nrow(outbreaks) >= 4 &&
    n_end >= 1
  if (passes) {
    message("Kept seed ", seed, ": ", out_path, " (", file.size(out_path), " bytes)")
    break
  }
  if (seed == max_tries) {
    unlink(out_path)
    stop("No draw passed within ", max_tries, " seeds.")
  }
}
