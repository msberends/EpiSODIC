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

# Precision at a minimum outbreak size, shared by table_results.R and
# data-raw/abstract_escmid_2027/figure2_precision.R.
#
# When the evaluation counts only outbreaks of at least `min_cases`
# cases, the filter applies to both parts of an F-score, not only to what
# is found: a real cluster attributed to a smaller outbreak is then
# neither an outbreak reached nor a false alarm, and leaves the precision
# altogether, as a season signal does. Clusters that are no outbreak stay
# false alarms whatever the threshold. At `min_cases = 2` (every
# generated outbreak) this reproduces the study's own precision with each
# outbreak counted once, and the caller checks that it does.
#
# Outbreak sizes come from the study's cached replicate of `main`
# (results/raw/main.rds), the only file holding each outbreak with its
# seed; every scenario replays the same generated outbreaks.

study_outbreak_sizes <- function(results_dir) {
  path <- file.path(results_dir, "raw", "main.rds")
  if (!file.exists(path)) {
    stop("precision at a minimum outbreak size needs the study's cached replicate ", path, call. = FALSE)
  }
  outbreaks <- readRDS(path)$outbreaks
  sizes <- unique(outbreaks[, c("seed", "outbreak_id", "n_cases")])
  if (anyDuplicated(sizes[, c("seed", "outbreak_id")])) stop("an outbreak has two sizes in main.rds", call. = FALSE)
  sizes
}

study_precision <- function(clusters, sizes, scenario, on_board, min_cases) {
  board <- clusters[clusters$scenario == scenario & clusters$counted, , drop = FALSE]
  # EpiSODIC as its board shows it, after lattice suppression; the
  # comparators have no lattice to suppress.
  if (on_board) board <- board[!board$suppressed, , drop = FALSE]
  if (nrow(board) == 0) stop("no counted cluster for ", scenario, call. = FALSE)
  real <- board[board$true_positive, , drop = FALSE]
  if (anyNA(real$outbreak_id)) stop("a real cluster of ", scenario, " carries no outbreak", call. = FALSE)
  key <- function(seed, id) paste(seed, id, sep = "\r")
  size <- sizes$n_cases[match(key(real$seed, real$outbreak_id), key(sizes$seed, sizes$outbreak_id))]
  if (anyNA(size)) stop("a real cluster of ", scenario, " is attributed to an outbreak main.rds does not hold", call. = FALSE)
  kept <- real[size >= min_cases, , drop = FALSE]
  reached <- nrow(unique(kept[, c("seed", "outbreak_id")]))
  false_alarms <- sum(!board$true_positive)
  total <- reached + false_alarms
  if (total == 0) {
    return(list(reached = 0L, false_alarms = 0L, estimate = NA_real_, ci_low = NA_real_, ci_high = NA_real_))
  }
  interval <- stats::binom.test(reached, total)$conf.int
  list(reached = reached, false_alarms = false_alarms, estimate = reached / total, ci_low = interval[1], ci_high = interval[2])
}
