#!/usr/bin/env Rscript

# A chance reference for figure 2: what a detector with no information
# scores, given as many alarms as EpiSODIC raised.
#
# For each seed of the main scenario, the same history is regenerated, and
# every alarm EpiSODIC left on its board after lattice suppression is
# replaced by a random one: the same lattice level and pathogen, a run week
# drawn at random from the 26, and a place drawn at random among the places
# at that level holding at least one case of that pathogen in the alarm's
# window. The alarm holds that place's cases of the pathogen over the 14
# days ending on the run date. It is matched by the study's strict rule: an
# outbreak is found by an alarm holding at least half of it and being at
# least half outbreak.
#
# Repeated `n_draws` times per seed. Writes chance_reference.csv beside the
# study's results.
#
# Usage:
#   Rscript chance_reference.R [results_dir] [n_draws]

suppressMessages(pkgload::load_all(
  file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "..", ".."),
  quiet = TRUE
))

args <- commandArgs(trailingOnly = TRUE)
script_dir <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
results_dir <- if (length(args) >= 1) path.expand(args[[1]]) else file.path(script_dir, "..", "validation", "results")
n_draws <- if (length(args) >= 2) as.integer(args[[2]]) else 20L
window_days <- 14L
# The share found is also reported over outbreaks of at least these many
# cases, the thresholds the figures and the results table can be drawn
# at (written as sensitivity_<k>plus).
size_thresholds <- c(3L, 5L)
workers <- as.integer(Sys.getenv("EPISODIC_VALIDATION_WORKERS", unset = "1"))

main <- readRDS(file.path(results_dir, "raw", "main.rds"))
meta <- main$meta
if (!identical(meta$min_recall, 0.5) || !identical(meta$min_precision, 0.5)) {
  stop("chance_reference.R assumes the study's thresholds of 0.5 and 0.5", call. = FALSE)
}
region <- episodic_geography_config(episodic_config_resolve(NA))
run_dates <- sort(as.Date(meta$run_dates))

board <- main$clusters[main$clusters$counted & !main$clusters$suppressed, , drop = FALSE]
if (!all(board$level %in% c("pathogen_ward", "pathogen_institution", "pathogen_region"))) {
  stop("EpiSODIC's board holds a level this reference does not place: ",
    paste(setdiff(unique(board$level), c("pathogen_ward", "pathogen_institution", "pathogen_region")), collapse = ", "),
    call. = FALSE
  )
}

place_of <- function(cases, level) {
  switch(level,
    # A ward is a hospital ward, as the study's comparators place cases
    # (`episodic_validation_place_key()`).
    pathogen_ward = ifelse(
      is.na(cases$institution_key) | is.na(cases$ward) | cases$institution_type != "hospital",
      NA_character_,
      paste(cases$institution_key, cases$ward, sep = "\r")
    ),
    pathogen_institution = cases$institution_key,
    pathogen_region = rep("region", nrow(cases))
  )
}

# A cluster carries its pathogen's formal name, and holds the cases of
# every pathogen that belongs to it (MRSA towards *S. aureus*). Generated
# cases carry the name a laboratory delivers. Returns, per pathogen of the
# board, the delivered names whose cases count towards it.
delivered_names <- function(delivered, on_board) {
  resolved <- episodic_pathogen_resolve(delivered)
  at <- match(episodic_pathogen_key(delivered), resolved$name_key)
  if (anyNA(at) || any(resolved$status[at] != "resolved")) {
    stop("a generated pathogen name does not resolve", call. = FALSE)
  }
  ancestry <- episodic_pathogen_ancestry()
  lapply(stats::setNames(nm = on_board), function(pathogen) {
    below <- ancestry$pathogen_id[ancestry$ancestor == pathogen]
    delivered[resolved$pathogen[at] == pathogen | resolved$pathogen_id[at] %in% below]
  })
}

one_seed <- function(seed) {
  cases <- episodic_synthetic_cases(
    start_date = meta$generated_from,
    end_date = meta$generated_to,
    seed = seed,
    outbreaks = meta$outbreaks_injected,
    outbreak_offsets = meta$outbreak_offsets,
    generated_outbreaks = meta$generated_outbreaks,
    generated_window = meta$generated_window,
    baseline = meta$baseline,
    geography = meta$geography
  )
  cases$sample_date <- as.Date(cases$sample_date)
  truth <- episodic_synthetic_ground_truth(cases)
  # Only the replay's windows can hold an alarm's cases.
  cases <- cases[cases$sample_date > min(run_dates) - window_days & cases$sample_date <= max(run_dates), , drop = FALSE]
  owner <- stats::setNames(truth$cases$outbreak_id, truth$cases$source_key)
  outbreak_size <- table(truth$cases$outbreak_id)
  mine <- board[board$seed == seed, , drop = FALSE]
  names_of <- delivered_names(unique(cases$pathogen), unique(mine$pathogen))
  places <- lapply(
    stats::setNames(nm = unique(mine$level)),
    function(level) place_of(cases, level)
  )
  set.seed(seed + 7919L)
  draws <- lapply(seq_len(n_draws), function(draw) {
    found <- character(0)
    reached <- character(0)
    true_alarms <- 0L
    for (i in seq_len(nrow(mine))) {
      level <- mine$level[i]
      of_pathogen <- cases$pathogen %in% names_of[[mine$pathogen[i]]]
      # The run weeks at which this level holds any case of the pathogen:
      # a detector raises nothing where there is nothing.
      candidates <- Filter(function(d) {
        any(
          of_pathogen & cases$sample_date > d - window_days &
            cases$sample_date <= d & !is.na(places[[level]])
        )
      }, as.list(run_dates))
      if (length(candidates) == 0) {
        stop("seed ", seed, ": no case of ", mine$pathogen[i], " at ", level,
          " in any run window, yet EpiSODIC raised an alarm there",
          call. = FALSE
        )
      }
      run_date <- candidates[[sample.int(length(candidates), 1)]]
      inside <- which(
        of_pathogen &
          cases$sample_date > run_date - window_days &
          cases$sample_date <= run_date &
          !is.na(places[[level]])
      )
      held <- unique(places[[level]][inside])
      place <- held[sample.int(length(held), 1)]
      members <- cases$source_key[inside[places[[level]][inside] == place]]
      ids <- owner[members]
      ids <- ids[!is.na(ids)]
      if (length(ids) == 0) next
      counts <- table(ids)
      best <- names(counts)[which.max(counts)]
      precision <- max(counts) / length(members)
      recall <- max(counts) / outbreak_size[[best]]
      # Real as the study judges a cluster (`episodic_validation_match()`):
      # at least half its cases excess from any seeded outbreaks, and
      # attributed to the one it holds most of.
      if (length(ids) / length(members) >= 0.5) {
        true_alarms <- true_alarms + 1L
        reached <- union(reached, best)
      }
      if (precision >= 0.5 && recall >= 0.5) found <- union(found, best)
    }
    row <- data.frame(
      seed = seed,
      draw = draw,
      alarms = nrow(mine),
      true_alarms = true_alarms,
      reached = length(reached),
      outbreaks = length(outbreak_size),
      found = length(found)
    )
    for (k in size_thresholds) {
      at_least <- names(outbreak_size)[outbreak_size >= k]
      row[[sprintf("outbreaks_%dplus", k)]] <- length(at_least)
      row[[sprintf("found_%dplus", k)]] <- length(intersect(found, at_least))
      # At a minimum size, a real alarm on a smaller outbreak is neither
      # reached nor false, as size_filter.R counts the study's clusters.
      row[[sprintf("reached_%dplus", k)]] <- length(intersect(reached, at_least))
    }
    row
  })
  message(format(Sys.time(), "%H:%M:%S"), " seed ", seed, " done")
  do.call(rbind, draws)
}

seeds <- sort(unique(main$outbreaks$seed))
if (nzchar(Sys.getenv("CHANCE_SEEDS"))) seeds <- as.integer(strsplit(Sys.getenv("CHANCE_SEEDS"), ",")[[1]])
rows <- if (workers > 1) {
  parallel::mclapply(seeds, one_seed, mc.cores = workers, mc.preschedule = FALSE)
} else {
  lapply(seeds, one_seed)
}
failed <- vapply(rows, inherits, logical(1), "try-error")
if (any(failed)) stop("chance reference failed for seed(s) ", paste(seeds[failed], collapse = ", "), call. = FALSE)
per_draw <- do.call(rbind, rows)

pooled <- do.call(rbind, lapply(split(per_draw, per_draw$draw), function(d) {
  sums <- colSums(d[, setdiff(names(d), c("seed", "draw")), drop = FALSE])
  data.frame(draw = d$draw[1], as.list(sums))
}))
ppv_once <- pooled$reached / (pooled$reached + pooled$alarms - pooled$true_alarms)
out <- data.frame(
  reference = "chance",
  window_days = window_days,
  n_draws = n_draws,
  alarms = pooled$alarms[1],
  outbreaks = pooled$outbreaks[1],
  sensitivity = mean(pooled$found / pooled$outbreaks),
  sensitivity_low = stats::quantile(pooled$found / pooled$outbreaks, 0.025, names = FALSE),
  sensitivity_high = stats::quantile(pooled$found / pooled$outbreaks, 0.975, names = FALSE),
  ppv = mean(pooled$true_alarms / pooled$alarms),
  ppv_low = stats::quantile(pooled$true_alarms / pooled$alarms, 0.025, names = FALSE),
  ppv_high = stats::quantile(pooled$true_alarms / pooled$alarms, 0.975, names = FALSE),
  # Each outbreak counted once, as the study's headline precision: the
  # outbreaks reached over those plus the false alarms beside them.
  ppv_once = mean(ppv_once),
  ppv_once_low = stats::quantile(ppv_once, 0.025, names = FALSE),
  ppv_once_high = stats::quantile(ppv_once, 0.975, names = FALSE)
)
for (k in size_thresholds) {
  share <- pooled[[sprintf("found_%dplus", k)]] / pooled[[sprintf("outbreaks_%dplus", k)]]
  out[[sprintf("outbreaks_%dplus", k)]] <- pooled[[sprintf("outbreaks_%dplus", k)]][1]
  out[[sprintf("sensitivity_%dplus", k)]] <- mean(share)
  out[[sprintf("sensitivity_%dplus_low", k)]] <- stats::quantile(share, 0.025, names = FALSE)
  out[[sprintf("sensitivity_%dplus_high", k)]] <- stats::quantile(share, 0.975, names = FALSE)
  reached_k <- pooled[[sprintf("reached_%dplus", k)]]
  precision_k <- reached_k / (reached_k + pooled$alarms - pooled$true_alarms)
  out[[sprintf("ppv_once_%dplus", k)]] <- mean(precision_k)
  out[[sprintf("ppv_once_%dplus_low", k)]] <- stats::quantile(precision_k, 0.025, names = FALSE)
  out[[sprintf("ppv_once_%dplus_high", k)]] <- stats::quantile(precision_k, 0.975, names = FALSE)
}
utils::write.csv(out, file.path(results_dir, "chance_reference.csv"), row.names = FALSE)
print(out)
