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

#' CUSUM detector
#'
#' A cumulative sum of the evidence that a stream's weekly counts have
#' risen to `shift` times what its own history leads one to expect.
#' Farrington judges each week on its own: an excess of one or two cases
#' a week, sustained over several weeks, never crosses its bound in any
#' single one of them, and that is the shape of most small outbreaks.
#' The cumulative sum adds those weeks up.
#'
#' The expected count of each week comes from the stream's own history
#' (`episodic_cusum_baseline()`), fitted on the weeks before the
#' `window_weeks` being summed so that the rise being tested is never
#' part of the baseline it is tested against. For a week with count
#' \eqn{y_t} and expectation \eqn{\mu_t}, the log-likelihood ratio of a
#' mean of \eqn{\kappa \mu_t} against one of \eqn{\mu_t} under a Poisson
#' model is \eqn{y_t \log \kappa - (\kappa - 1) \mu_t}; divided by the
#' baseline's overdispersion \eqn{\phi}, it is the quasi-likelihood
#' ratio. The statistic is \eqn{S_t = \max(0, S_{t-1} + \mathrm{LLR}_t)},
#' starting from zero at the first week of the window, and a week alarms
#' when \eqn{S_t \ge} `threshold`.
#'
#' With `cusum.restart_after_alarm`, an alarm lasts while the weeks add
#' to the evidence (\eqn{\mathrm{LLR}_t > 0}, a count above
#' \eqn{(\kappa - 1) \mu_t / \log \kappa}), and at the first week
#' after an alarm that does not, the statistic restarts from zero. After
#' an outbreak the statistic falls back slowly, by about \eqn{0.3 \mu_t}
#' a week at \eqn{\kappa = 2} when the count is what was expected, so
#' without a restart it stays above `threshold` for weeks that hold no
#' excess, and a later rise inherits the old one's start: its window
#' reaches back over the quiet weeks to the first outbreak, and
#' reconciliation files it in that outbreak's dossier. At region level,
#' where a week holds many background cases, either turns a dossier that
#' was the outbreak into one that is mostly not. Page's scheme signals a
#' change of level; the weeks it takes to return are not a second one,
#' and a rise after them is judged on its own.
#'
#' An alarm covers the weeks since the statistic last stood at zero:
#' that is where the evidence it holds began to accumulate, and the
#' cases of those weeks are the cases it is about. Reaching back further
#' would hand the dossier background cases the statistic never counted
#' as excess.
#'
#' An outbreak is more than expected for its time and its place, and a
#' stream's own history only says what to expect for its time. A winter
#' whose season runs stronger than usual raises every institution's
#' counts above what each one's history expects, and summed per
#' institution, that is one alarm per institution for one regional
#' season. So below the region, each week's expectation is at least the
#' stream's usual share of what the rest of the catchment holds that week
#' (`reference`, `cusum.space_adjust`, `episodic_cusum_space_expected()`):
#' a rise that keeps pace with the rest is expected, and what a stream has
#' over and above its share is not. The rest excludes the stream's own
#' cases, so an outbreak cannot explain itself away, and the share only
#' ever raises an expectation: a quiet catchment does not make a local
#' count more remarkable than its own history does.
#'
#' Unlike Farrington it has no eligibility gate. A sparse stream is
#' where it is needed most: a care home with no case in a year and four
#' in a fortnight is a rise no weekly test with a minimum count can see.
#' What it does need is enough history to estimate a baseline from
#' (`min_history_weeks`).
#'
#' @param cases_for_stream A data frame of a single stream's cases, with
#'   `sample_date`.
#' @param stream_id The stream these cases belong to.
#' @param config The resolved configuration; uses `config$cusum`.
#' @param run_date The date to treat as "today"; the most recent week
#'   evaluated is the last complete one on or before it.
#' @param n_weeks How many trailing weeks to report alarms for, ending
#'   with the most recent complete week, as for
#'   `episodic_detect_farrington()`.
#' @param reference The weekly counts of the stream's pathogen across the
#'   rest of the catchment, from `episodic_cusum_rest()` on the same
#'   `run_date`, or `NULL` for no space adjustment (the region itself,
#'   or `cusum.space_adjust` off).
#' @param excluded_windows The periods the baseline leaves out, as for
#'   `episodic_detect_farrington()`. The weeks being summed keep their
#'   real counts.
#' @return A data frame of detection records, one per alarmed week among
#'   the trailing `n_weeks`.
#' @references
#' Page ES (1954). "Continuous Inspection Schemes." *Biometrika*, 41(1/2),
#' 100-115. \doi{10.2307/2333009}
#'
#' Hoehle M, Paul M (2008). "Count data regression charts for the
#' monitoring of surveillance time series." *Computational Statistics &
#' Data Analysis*, 52(9), 4357-4368. \doi{10.1016/j.csda.2008.02.015}
#' @keywords internal
#' @noRd
episodic_detect_cusum <- function(cases_for_stream,
                                  stream_id,
                                  config,
                                  run_date = Sys.Date(),
                                  n_weeks = 1L,
                                  reference = NULL,
                                  excluded_windows = NULL) {
  empty <- episodic_detection_none()
  if (!episodic_detector_enabled(config, "cusum")) {
    return(empty)
  }
  dates <- episodic_as_date(cases_for_stream$sample_date)
  if (length(dates) == 0) {
    return(empty)
  }
  cc <- config$cusum
  weekly <- episodic_weekly_bins(dates, run_date)
  weekly$excluded <- episodic_baseline_excluded_weeks(
    weekly$week_start,
    excluded_windows
  )
  floor <- if (is.null(reference)) {
    NULL
  } else {
    episodic_cusum_space_expected(weekly, reference, cc)
  }
  fit <- episodic_cusum_fit(
    weekly$counts,
    cc,
    floor = floor,
    excluded = weekly$excluded
  )
  if (is.null(fit)) {
    return(empty)
  }

  last_idx <- length(weekly$counts)
  tested <- fit$index >= last_idx - max(1L, as.integer(n_weeks)) + 1L
  alarmed <- which(tested & fit$alarm)
  if (length(alarmed) == 0) {
    return(empty)
  }

  week_start <- weekly$week_start
  rows <- lapply(alarmed, function(i) {
    from <- fit$start[i]
    to <- fit$index[i]
    within <- fit$index >= from & fit$index <= to
    episodic_detection_record(
      stream_id = stream_id,
      detector = "cusum",
      first_day = as.character(week_start[from]),
      last_day = as.character(week_start[to] + 6),
      n_cases = sum(fit$observed[within]),
      expected = sum(fit$expected[within]),
      params = c(
        list(
          shift = cc$shift,
          threshold = cc$threshold,
          statistic = round(fit$statistic[i], 4),
          dispersion = round(fit$dispersion, 4),
          baseline = fit$baseline
        ),
        if (!is.null(floor)) list(space_weeks = fit$space_weeks)
      )
    )
  })
  do.call(rbind, rows)
}

#' The CUSUM over a stream's most recent weeks
#'
#' @param counts Weekly counts, oldest first, the last one the most recent
#'   complete week (`episodic_weekly_bins()`).
#' @param cc The `cusum` configuration section.
#' @param floor `NULL`, or one expectation per element of `counts` from
#'   the rest of the catchment (`episodic_cusum_space_expected()`); each
#'   summed week's expectation is the larger of the two.
#' @param excluded `NULL`, or one logical per element of `counts`: the
#'   weeks the baseline leaves out (`episodic_baseline_excluded_weeks()`).
#' @return `NULL` when the history is too short to estimate a baseline
#'   from, otherwise a list: `index` (positions in `counts` of the summed
#'   weeks), `observed`, `expected`, `statistic`, `alarm`, `start` (for
#'   each week, the position of the first week of the excess it holds),
#'   `dispersion`, `baseline` (which model the expectation came from) and
#'   `space_weeks` (how many summed weeks took their expectation from the
#'   rest of the catchment).
#' @keywords internal
#' @noRd
episodic_cusum_fit <- function(counts, cc, floor = NULL, excluded = NULL) {
  n <- length(counts)
  window <- as.integer(cc$window_weeks)
  n_baseline <- n - window
  if (n_baseline < cc$min_history_weeks) {
    return(NULL)
  }
  history <- counts[seq_len(n_baseline)]
  if (!is.null(excluded)) {
    history[excluded[seq_len(n_baseline)]] <- NA
  }
  # What an estimate rests on is the weeks the baseline has, not the span
  # they lie in.
  if (sum(!is.na(history)) < cc$min_history_weeks) {
    return(NULL)
  }
  baseline <- episodic_cusum_baseline(history, window, cc)
  index <- n_baseline + seq_len(window)
  observed <- counts[index]
  expected <- baseline$expected
  space_weeks <- 0L
  if (!is.null(floor)) {
    above <- !is.na(floor[index]) & floor[index] > expected
    expected[above] <- floor[index][above]
    space_weeks <- sum(above)
  }
  kappa <- cc$shift
  llr <- (observed * log(kappa) - (kappa - 1) * expected) / baseline$dispersion

  statistic <- numeric(window)
  start <- integer(window)
  alarm <- logical(window)
  restart <- isTRUE(cc$restart_after_alarm)
  s <- 0
  from <- index[1]
  for (k in seq_len(window)) {
    if (restart && k > 1 && alarm[k - 1] && llr[k] <= 0) {
      s <- 0
    }
    if (s <= 0) {
      from <- index[k]
    }
    s <- max(0, s + llr[k])
    statistic[k] <- s
    start[k] <- from
    alarm[k] <- s >= cc$threshold && observed[k] > 0 && (!restart || llr[k] > 0)
  }
  list(
    index = index,
    observed = observed,
    expected = expected,
    statistic = statistic,
    alarm = alarm,
    start = start,
    dispersion = baseline$dispersion,
    baseline = baseline$model,
    space_weeks = space_weeks
  )
}

#' A stream's expected weekly counts, from its own history
#'
#' A quasi-Poisson regression on the baseline weeks, with `harmonics`
#' annual harmonics once there are two years of them to estimate a season
#' from (one harmonic is a sinusoid, which sits below a sharp winter peak
#' and reads every ordinary season as excess at its height; a second
#' lets the season be narrower than half the year),
#' and a linear trend once there are three, kept only where it is
#' significant at 0.05 and does not predict more than the largest count
#' the baseline holds: Farrington's rule, for the same reason, since an
#' extrapolated trend left unchecked expects whatever it is extrapolated
#' to. Past outbreaks in the
#' baseline would raise the expectation the present is judged against,
#' so the fit is repeated once with the weeks whose Anscombe residual
#' exceeds `reweight_threshold` down-weighted, as Farrington's method
#' does (Noufaily et al. 2013).
#'
#' A baseline too sparse for a regression, fewer than `min_model_cases`
#' cases, gets a constant expectation instead: its mean, with half a
#' case added so that a stream with no case in its whole baseline
#' expects a small number rather than exactly none. That is a choice,
#' and it is recorded with every detection (`baseline = "mean"`).
#'
#' @param history The baseline weeks' counts, oldest first, `NA` for a
#'   week left out of the baseline. The model is fitted on the others, at
#'   their own place in time; how many years there are to estimate a
#'   season and a trend from is the span they lie in.
#' @param horizon How many weeks after the baseline to predict.
#' @param cc The `cusum` configuration section.
#' @return A list: `expected` (`horizon` values), `dispersion` (at least
#'   1) and `model` (`"mean"` or `"regression"`).
#' @keywords internal
#' @noRd
episodic_cusum_baseline <- function(history, horizon, cc) {
  n <- length(history)
  at <- which(!is.na(history))
  history <- history[at]
  n_weeks <- length(at)
  constant <- function() {
    list(
      expected = rep((sum(history) + 0.5) / n_weeks, horizon),
      dispersion = 1,
      model = "mean"
    )
  }
  if (sum(history) < cc$min_model_cases) {
    return(constant())
  }
  t <- seq_len(n + horizon)
  terms <- data.frame(t = t)
  formula <- "y ~ 1"
  if (n >= 104) {
    for (k in seq_len(cc$harmonics)) {
      terms[[paste0("s", k)]] <- sin(2 * pi * k * t / 52)
      terms[[paste0("c", k)]] <- cos(2 * pi * k * t / 52)
      formula <- paste0(formula, " + s", k, " + c", k)
    }
  }
  past <- terms[at, , drop = FALSE]
  past$y <- history
  future <- terms[n + seq_len(horizon), , drop = FALSE]

  fit_once <- function(formula, weights) {
    stats::glm(
      stats::as.formula(formula),
      family = stats::quasipoisson(),
      data = past,
      weights = weights
    )
  }
  # A regression that does not converge, or fits a rate of zero, is not
  # an estimate of anything: the constant expectation stands in for it,
  # and the detection says which one it rests on.
  fit <- tryCatch(
    {
      model <- fit_once(formula, rep(1, n_weeks))
      if (n >= 156) {
        trended <- fit_once(paste(formula, "+ t"), rep(1, n_weeks))
        p_trend <- stats::coef(summary(trended))["t", 4]
        reach <- stats::predict(trended, newdata = future, type = "response")
        if (is.finite(p_trend) && p_trend < 0.05 && max(reach) <= max(history)) {
          formula <- paste(formula, "+ t")
          model <- trended
        }
      }
      mu <- stats::fitted(model)
      anscombe <- 1.5 * (history^(2 / 3) - mu^(2 / 3)) / mu^(1 / 6)
      phi <- max(1, sum(stats::residuals(model, type = "pearson")^2) / max(1, n_weeks - length(stats::coef(model))))
      anscombe <- anscombe / sqrt(phi)
      weights <- ifelse(anscombe > cc$reweight_threshold, anscombe^-2, 1)
      weights <- weights * n_weeks / sum(weights)
      model <- fit_once(formula, weights)
      if (!model$converged) {
        stop("not converged")
      }
      model
    },
    warning = function(w) NULL,
    error = function(e) NULL
  )
  if (is.null(fit)) {
    return(constant())
  }
  expected <- as.numeric(stats::predict(fit, newdata = future, type = "response"))
  if (any(!is.finite(expected))) {
    return(constant())
  }
  pearson <- stats::residuals(fit, type = "pearson")
  dispersion <- max(1, sum(pearson^2) / max(1, n_weeks - length(stats::coef(fit))))
  list(expected = expected, dispersion = dispersion, model = "regression")
}

#' The catchment's weekly counts less one stream's own
#'
#' @param catchment `episodic_weekly_bins()` of the pathogen's cases
#'   across the whole catchment.
#' @param own_dates The stream's own sample dates, all of them: those
#'   in weeks its baseline leaves out are still the stream's, and not the
#'   rest's.
#' @param run_date The run date both are binned on.
#' @return Weekly bins of the rest, on the catchment's weeks.
#' @keywords internal
#' @noRd
episodic_cusum_rest <- function(catchment, own_dates, run_date) {
  own <- episodic_weekly_bins(own_dates, run_date)
  if (length(own$counts) == 0) {
    return(catchment)
  }
  at <- match(own$week_start, catchment$week_start)
  if (anyNA(at)) {
    stop(
      "episodic_cusum_rest(): the stream has cases in weeks its catchment ",
      "has none in, so the two were not drawn from one case set",
      call. = FALSE
    )
  }
  rest <- catchment$counts
  rest[at] <- rest[at] - own$counts
  if (any(rest < 0)) {
    stop(
      "episodic_cusum_rest(): the stream holds more cases in a week than ",
      "its whole catchment",
      call. = FALSE
    )
  }
  list(week_start = catchment$week_start, counts = rest)
}

#' What a stream's share of the rest of the catchment leads one to expect
#'
#' The stream's share is its cases over the rest's in the weeks before
#' the summed ones, the same history its own baseline is fitted on, with
#' half a case added to both so that a stream with none in its history
#' is not expected to stay at none. Each summed week's expectation is
#' that share of what the rest actually holds that week. Conditioning on
#' the rest's own counts follows any season shape exactly, as the
#' space-time permutation scan does, rather than relying on a fitted
#' seasonal curve per institution.
#'
#' A week the stream's baseline leaves out is left out of both sides of
#' the share: the rest's cases of that week, set against none of the
#' stream's, would make the stream's share smaller than it is.
#'
#' @param weekly The stream's `episodic_weekly_bins()`, with `excluded`
#'   where weeks are left out of its baseline.
#' @param rest `episodic_cusum_rest()`, on the same run date.
#' @param cc The `cusum` configuration section.
#' @return One expectation per week of `weekly`, `NA` outside the summed
#'   weeks.
#' @keywords internal
#' @noRd
episodic_cusum_space_expected <- function(weekly, rest, cc) {
  n <- length(weekly$counts)
  out <- rep(NA_real_, n)
  if (n == 0 || length(rest$counts) == 0) {
    return(out)
  }
  at <- match(weekly$week_start, rest$week_start)
  if (anyNA(at)) {
    stop(
      "episodic_cusum_space_expected(): the rest of the catchment does not ",
      "cover the stream's weeks, so the two were not binned on one run date",
      call. = FALSE
    )
  }
  window <- min(cc$window_weeks, n)
  history <- seq_len(n - window)
  if (!is.null(weekly$excluded)) {
    history <- history[!weekly$excluded[history]]
  }
  summed <- (n - window + 1L):n
  share <- (sum(weekly$counts[history]) + 0.5) / (sum(rest$counts[at[history]]) + 0.5)
  out[summed] <- share * rest$counts[at[summed]]
  out
}
