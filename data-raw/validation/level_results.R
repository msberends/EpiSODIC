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

# Two readings of the study that its scenarios do not hold, for the full
# table of table_results.R. Neither replays anything: both match clusters
# the study already raised (results/raw/) to the same outbreaks again, by
# the study's own rules.
#
# - A weekly-count method on all lattice levels at once: the clusters it
#   raised over the region, the areas, the institutions and the wards read
#   as one board, every one of them shown. An outbreak counts once, however
#   many levels raised it; every false alarm counts.
# - EpiSODIC at one lattice level: every cluster it raised there, whether
#   or not lattice suppression kept it off the board.
#
# `measured_levels` names the scenarios the study ran outside the region;
# a setting without all of them is not read over all levels.
#
# study_level_results() returns `entries`, `outbreaks` and `clusters`, in
# the columns table_results.R reads from the study's own files. It stops
# when matching the study's own clusters again does not give the study's
# own result.

study_level_results <- function(results_dir, comparator_settings, comparator_levels, measured_levels, workers = 6L) {
  raw <- function(scenario) {
    path <- file.path(results_dir, "raw", paste0(scenario, ".rds"))
    if (!file.exists(path)) stop("the full table needs the study's cached replicate ", path, call. = FALSE)
    readRDS(path)
  }
  every_alarm <- function(x) {
    x$overlap$visible <- rep(TRUE, nrow(x$overlap))
    x$clusters$suppressed <- rep(FALSE, nrow(x$clusters))
    x
  }
  at_level <- function(x, level) {
    x$clusters <- x$clusters[x$clusters$level == level, , drop = FALSE]
    key <- function(d) paste(d$seed, d$cluster_id)
    x$overlap <- x$overlap[key(x$overlap) %in% key(x$clusters), , drop = FALSE]
    x
  }
  # Cluster numbers restart in every result, so each result's are shifted
  # out of the way of the others'.
  combine <- function(parts, what) {
    step <- 1 + max(vapply(parts, function(p) max(0, p$clusters$cluster_id), numeric(1)))
    columns <- Reduce(intersect, lapply(parts, function(p) names(p[[what]])))
    do.call(rbind, lapply(seq_along(parts), function(i) {
      d <- parts[[i]][[what]][, columns, drop = FALSE]
      d$cluster_id <- d$cluster_id + (i - 1) * step
      d
    }))
  }
  match_again <- function(parts) {
    overlap <- combine(parts, "overlap")
    clusters <- combine(parts, "clusters")
    base <- parts[[1]]
    per_seed <- lapply(base$meta$seeds, function(seed) {
      mine <- function(d) d[d$seed == seed, , drop = FALSE]
      run_dates <- sort(unique(mine(base$runs)$run_date))
      seen <- mine(overlap)
      rows <- episodic_validation_cluster_rows(
        seen[seen$run_date == max(run_dates), , drop = FALSE], mine(clusters),
        min_precision = base$meta$min_precision, evaluation_start = min(run_dates)
      )
      found <- episodic_validation_outbreak_rows(
        seen, mine(base$truth$outbreaks), mine(base$truth$cases), run_dates,
        min_recall = base$meta$min_recall, min_precision = base$meta$min_precision, clusters = rows
      )
      found$seed <- rep(seed, nrow(found))
      list(outbreaks = found, clusters = rows)
    })
    list(
      outbreaks = do.call(rbind, lapply(per_seed, `[[`, "outbreaks")),
      clusters = do.call(rbind, lapply(per_seed, `[[`, "clusters"))
    )
  }
  reproduces <- function(x, scenario) {
    again <- match_again(list(x))
    same <- identical(again$outbreaks$detected, x$outbreaks$detected) &&
      identical(again$outbreaks$delay_from_first, x$outbreaks$delay_from_first) &&
      identical(sum(again$clusters$counted & !again$clusters$true_positive), sum(x$clusters$counted & !x$clusters$true_positive))
    if (!same) stop("matching the clusters of ", scenario, " again does not reproduce the study's result", call. = FALSE)
  }

  at <- function(x, level) sub("_region", paste0("_", level), x$scenario, fixed = TRUE)
  complete <- Filter(
    function(x) x$method %in% episodic_validation_series_methods() && all(vapply(comparator_levels, at, character(1), x = x) %in% measured_levels),
    comparator_settings
  )
  all_levels <- lapply(complete, function(x) {
    list(
      entry = data.frame(
        scenario = at(x, "all_levels"), strategy = x$strategy, setting = x$setting,
        default = x$default, level = "all", stringsAsFactors = FALSE
      ),
      measure = function() {
        region <- raw(x$scenario)
        reproduces(region, x$scenario)
        parts <- c(list(region), lapply(vapply(comparator_levels, at, character(1), x = x), raw))
        match_again(lapply(parts, every_alarm))
      }
    )
  })
  own_levels <- lapply(c("region", comparator_levels), function(level) {
    list(
      entry = data.frame(
        scenario = paste0("main_", level), strategy = "EpiSODIC", setting = "as shipped",
        default = TRUE, level = level, stringsAsFactors = FALSE
      ),
      measure = function() {
        main <- raw("main")
        if (level == "region") reproduces(main, "main")
        one <- at_level(every_alarm(main), paste0("pathogen_", level))
        if (nrow(one$clusters) > 0) {
          return(match_again(list(one)))
        }
        # No cluster at this level: no outbreak was found there, and none
        # was timed.
        none <- main$outbreaks
        none$detected <- none$detected_recall_only <- rep(FALSE, nrow(none))
        none$delay_from_first <- rep(NA_real_, nrow(none))
        list(outbreaks = none, clusters = main$clusters[0, , drop = FALSE])
      }
    )
  })
  readings <- c(unname(all_levels), own_levels)
  measured <- parallel::mclapply(readings, function(r) r$measure(), mc.cores = workers, mc.preschedule = FALSE)
  failed <- vapply(measured, inherits, logical(1), what = "try-error")
  if (any(failed)) stop(paste(unlist(measured[failed]), collapse = "\n"), call. = FALSE)

  labelled <- function(what, columns) {
    do.call(rbind, lapply(seq_along(readings), function(i) {
      d <- measured[[i]][[what]][, columns, drop = FALSE]
      cbind(scenario = rep(readings[[i]]$entry$scenario, nrow(d)), d, stringsAsFactors = FALSE)
    }))
  }
  outbreaks <- labelled("outbreaks", c(
    "outbreak_id", "n_cases", "first_day", "fully_prospective", "detected",
    "detected_recall_only", "delay_from_first", "censor_days", "seed"
  ))
  outbreaks$first_day <- format(outbreaks$first_day)
  list(
    entries = do.call(rbind, lapply(readings, `[[`, "entry")),
    outbreaks = outbreaks,
    clusters = labelled("clusters", c("seed", "counted", "suppressed", "true_positive", "outbreak_id"))
  )
}
