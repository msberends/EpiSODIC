# Which methods and settings the figures draw.
#
# every_strategy(): EpiSODIC and every comparator at every setting, in the
# order of the results table. The coverage and recall figures draw all of
# them, so that no choice of ours decides what a reader sees.
#
# figure_strategies(): each comparator at the one of its settings that
# scores highest on F2 in the study drawn, over outbreaks of 3 or more
# cases, for the figures that cannot name every setting. That choice favours
# the comparators on F2, but it also leaves out their stricter settings,
# some of which are more precise than EpiSODIC. A figure that uses it says
# so, or names those settings too. Read from the table table_results.R
# writes, so that script runs first. In the order of their F2.
every_strategy <- function(settings_file) {
  settings <- new.env()
  sys.source(settings_file, envir = settings)
  rows <- settings$comparator_settings
  column <- function(name) unname(vapply(rows, `[[`, character(1), name))
  data.frame(
    scenario = c("main", column("scenario")),
    method = c("EpiSODIC", column("strategy")),
    label = c("EpiSODIC", paste0(column("strategy"), ", ", short_setting(column("setting")))),
    stringsAsFactors = FALSE
  )
}

figure_strategies <- function(results_dir, study_version) {
  path <- file.path(results_dir, sprintf("table_results_%s.csv", study_version))
  if (!file.exists(path)) stop("missing ", path, "; run table_results.R first", call. = FALSE)
  rows <- utils::read.csv(path, stringsAsFactors = FALSE)
  if (!identical(unique(rows$min_cases), 3L)) stop(path, " is not the main analysis (3 or more cases)", call. = FALSE)
  if (anyNA(rows$f2)) stop("a setting has no F2 in ", path, call. = FALSE)
  best <- do.call(rbind, lapply(split(rows, rows$strategy), function(x) x[which.max(x$f2), , drop = FALSE]))
  best <- best[order(-best$f2), ]
  own <- best$strategy == "EpiSODIC"
  best <- rbind(best[own, ], best[!own, ])
  data.frame(
    scenario = best$scenario,
    label = ifelse(best$scenario == "main", best$strategy, paste0(best$strategy, ", ", short_setting(best$setting))),
    stringsAsFactors = FALSE
  )
}

# A setting as the figures and the table write it.
short_setting <- function(setting) {
  sub(" standard deviations", " SD", sub("significance level ", "\u03b1 = ", setting))
}
