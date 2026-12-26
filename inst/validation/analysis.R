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

# External validation: read what the sites filed, and analyse it.
#
#   source(system.file("validation", "site.R", package = "EpiSODIC"))
#   source(system.file("validation", "analysis.R", package = "EpiSODIC"))
#   results <- ev_read_results(c("results_one", "results_two"))
#   ev_analyse(results)
#
# What is measured is precision: of what EpiSODIC showed, how much was an
# outbreak. An outbreak it missed is in no site's file, so sensitivity
# cannot be read from these results; it comes from the study on generated
# outbreaks.

# The folders of one or more sites as one set. Files of sites that did not
# run the same version, configuration and period are refused: they are not
# one validation.
ev_read_results <- function(dirs) {
  read <- function(dir, file) {
    utils::read.csv(file.path(dir, file), stringsAsFactors = FALSE, na.strings = "")
  }
  sites <- lapply(dirs, function(dir) {
    outbreaks <- read(dir, "outbreaks.csv")
    about <- read(dir, "about.csv")
    ev_check_results(outbreaks, about)
    list(outbreaks = outbreaks, about = stats::setNames(about$value, about$item))
  })
  about <- do.call(rbind, lapply(sites, function(s) as.data.frame(as.list(s$about), stringsAsFactors = FALSE)))
  if (anyDuplicated(about$site)) {
    stop("Two folders are of the same site: ", about$site[duplicated(about$site)][1], ".", call. = FALSE)
  }
  same <- c(
    "format", "episodic", "commit", "config_hash", "amr", "surveillance",
    "data_from", "first_run", "last_run", "warmup_weeks", "min_per_pathogen"
  )
  differ <- same[vapply(same, function(item) length(unique(about[[item]])) > 1, logical(1))]
  if (length(differ) > 0) {
    stop("The sites did not run the same validation; they differ in: ", paste(differ, collapse = ", "), ".", call. = FALSE)
  }
  list(outbreaks = do.call(rbind, lapply(sites, `[[`, "outbreaks")), about = about)
}

# The two verdicts that say there was an outbreak or epidemic.
ev_true_verdicts <- c("confirmed_epidemic", "possible_epidemic")

ev_row <- function(measure, group, x, n, estimate, interval) {
  data.frame(
    measure = measure, group = group, x = x, n = n,
    estimate = estimate, lower = interval[1], upper = interval[2],
    stringsAsFactors = FALSE
  )
}

ev_share <- function(measure, group, x, n) {
  ci <- ev_ns$episodic_clopper_pearson_ci(x, n)
  ev_row(measure, group, x, n, ci$estimate, c(ci$lower, ci$upper))
}

# Cohen's kappa of two raters' yes or no, with its 95% interval (Fleiss,
# Cohen and Everitt 1969, Psychol Bull 72(5):323-327, doi:10.1037/h0028106).
# NA where every verdict of both is the same: chance alone would then agree
# completely, and there is nothing to correct for.
ev_kappa <- function(a, b) {
  p <- table(factor(a, c(TRUE, FALSE)), factor(b, c(TRUE, FALSE))) / length(a)
  row <- rowSums(p)
  col <- colSums(p)
  agreed <- sum(diag(p))
  by_chance <- sum(row * col)
  if (length(a) == 0 || by_chance == 1) {
    return(c(NA_real_, NA_real_, NA_real_))
  }
  kappa <- (agreed - by_chance) / (1 - by_chance)
  on <- sum(diag(p) * (1 - (row + col) * (1 - kappa))^2)
  off <- (1 - kappa)^2 * sum((p * outer(col, row, `+`)^2)[row(p) != col(p)])
  variance <- (on + off - (kappa - by_chance * (1 - kappa))^2) / ((1 - by_chance)^2 * length(a))
  kappa + c(0, -1, 1) * stats::qnorm(0.975) * sqrt(max(0, variance))
}

# Every measure for one set of entries, over `n_runs` weekly runs.
ev_measures <- function(x, n_runs) {
  assessed <- x[!is.na(x$verdict_a) & x$verdict_a != "not_assessed", , drop = FALSE]
  true <- assessed$verdict_a %in% ev_true_verdicts
  undecided <- assessed$verdict_a == "cluster_not_yet"
  key <- paste(assessed$site, assessed$event)
  events_found <- length(unique(key[true]))
  n_false <- sum(!true)

  rows <- list(
    ev_share("assessed", "all shown", nrow(assessed), nrow(x)),
    # The main result. A real clustering without spread between the cases
    # is not an outbreak, so it counts against EpiSODIC.
    ev_share("precision", "all", sum(true), nrow(assessed)),
    ev_share("precision", "each event counted once", events_found, events_found + n_false),
    ev_share("precision", "without 'not yet an outbreak'", sum(true), sum(!undecided))
  )
  by <- function(measure, of) {
    lapply(sort(unique(of)), function(g) ev_share(measure, g, sum(true[of == g]), sum(of == g)))
  }
  rows <- c(
    rows,
    by("precision by kind", assessed$kind),
    by("precision by level", assessed$level),
    by("precision by pathogen group", assessed$pathogen_group),
    by("precision by pathogen", assessed$pathogen),
    lapply(c("farrington", "same_place", "cusum", "mem", "rare_trigger"), function(d) {
      ev_share("precision where raised by", d, sum(true[assessed[[d]]]), sum(assessed[[d]]))
    }),
    lapply(ev_verdicts, function(v) {
      ev_share("verdict", v, sum(assessed$verdict_a == v), nrow(assessed))
    })
  )
  # A rate over all runs needs a verdict on everything they showed: with
  # some entries not assessed it would be too low, so it is not available.
  rate <- ev_ns$episodic_poisson_ci(n_false, if (nrow(assessed) == nrow(x)) n_runs else 0)
  rows <- c(rows, list(ev_row(
    "false alarms per 100 weekly runs", "all", n_false, n_runs,
    100 * rate$estimate, 100 * c(rate$lower, rate$upper)
  )))
  middle <- function(measure, of) {
    q <- if (length(of) == 0) rep(NA_real_, 3) else stats::quantile(of, c(0.5, 0.25, 0.75), names = FALSE)
    ev_row(measure, "true outbreaks, median and quartiles", NA, length(of), q[1], q[2:3])
  }
  rows <- c(rows, list(
    middle("days from first case to detection", assessed$days_to_detection[true]),
    middle("cases when first shown", assessed$n_cases_first_shown[true]),
    middle("cases in all", assessed$n_cases[true]),
    middle("duration in days", assessed$duration_days[true]),
    ev_row(
      "priority score, area under the curve", "all", sum(true), nrow(assessed),
      if (any(true) && any(!true)) ev_ns$episodic_validation_auc(assessed$priority_score, true) else NA_real_,
      c(NA_real_, NA_real_)
    )
  ))

  both <- assessed[!is.na(assessed$verdict_b) & assessed$verdict_b != "not_assessed", , drop = FALSE]
  if (nrow(both) > 0) {
    a <- both$verdict_a %in% ev_true_verdicts
    b <- both$verdict_b %in% ev_true_verdicts
    kappa <- ev_kappa(a, b)
    rows <- c(rows, list(
      ev_share("precision by the second assessor", "assessed by both", sum(b), nrow(both)),
      ev_share("precision by the first assessor", "assessed by both", sum(a), nrow(both)),
      ev_share("agreement on outbreak or not", "assessed by both", sum(a == b), nrow(both)),
      ev_row("Cohen's kappa on outbreak or not", "assessed by both", NA, nrow(both), kappa[1], kappa[2:3])
    ))
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# Every measure per site, and over all sites together where there is more
# than one.
ev_analyse <- function(results) {
  runs <- stats::setNames(as.integer(results$about$n_runs), results$about$site)
  parts <- lapply(results$about$site, function(site) {
    mine <- results$outbreaks[results$outbreaks$site == site, , drop = FALSE]
    cbind(site = site, ev_measures(mine, runs[[site]]))
  })
  if (length(parts) > 1) {
    parts <- c(parts, list(cbind(site = "all sites", ev_measures(results$outbreaks, sum(runs)))))
  }
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}
