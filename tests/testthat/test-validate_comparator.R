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

# The naive rules, and the replay that measures them the same way.

cases_at <- function(place, dates, pathogen = "Norovirus", type = "hospital") {
  data.frame(
    source_key = sprintf("%s-%d", place, seq_along(dates)),
    pathogen = pathogen,
    institution_key = place,
    institution_type = type,
    ward = if (identical(type, "hospital")) "B4" else NA_character_,
    sample_date = as.Date(dates),
    stringsAsFactors = FALSE
  )
}

params <- list(
  n_cases = 3,
  k_days = 7,
  case_free_days = 14,
  baseline_weeks = 4,
  sd_multiplier = 2
)

test_that("the same-place rule fires on N cases within K days and not otherwise", {
  tight <- cases_at("H1", c("2025-03-01", "2025-03-03", "2025-03-05"))
  tight$place_key <- episodic_validation_place_key(tight)
  fired <- episodic_validation_rule_same_place(
    tight,
    as.Date("2025-03-06"),
    params
  )
  expect_equal(nrow(fired), 3)
  expect_equal(length(unique(fired$alarm_key)), 1)

  spread <- cases_at("H1", c("2025-03-01", "2025-03-10", "2025-03-19"))
  spread$place_key <- episodic_validation_place_key(spread)
  expect_equal(
    nrow(episodic_validation_rule_same_place(
      spread,
      as.Date("2025-03-20"),
      params
    )),
    0
  )
})

test_that("a quiet gap ends one alarm and starts the next", {
  cases <- cases_at("H1", c(
    "2025-03-01", "2025-03-02", "2025-03-03",
    "2025-04-01", "2025-04-02", "2025-04-03"
  ))
  cases$place_key <- episodic_validation_place_key(cases)
  fired <- episodic_validation_rule_same_place(
    cases,
    as.Date("2025-04-04"),
    params
  )
  expect_equal(length(unique(fired$alarm_key)), 2)
  expect_equal(nrow(fired), 6)
})

test_that("a place is a ward in a hospital and the institution elsewhere", {
  hospital <- cases_at("H1", rep("2025-03-01", 2))
  home <- cases_at("L1", rep("2025-03-01", 2), type = "ltc_institution")
  expect_false(
    identical(
      episodic_validation_place_key(hospital)[1],
      episodic_validation_place_key(home)[1]
    )
  )
  expect_true(grepl("B4", episodic_validation_place_key(hospital)[1]))
})

series_params <- list(
  baseline_weeks = 4,
  sd_multiplier = 2,
  alpha = NA_real_,
  cusum_k = 1.04,
  cusum_h = 2.26
)

engine_cases <- function(cases) {
  cases$pc <- rep("9711", nrow(cases))
  cases$place_key <- episodic_validation_place_key(cases)
  cases
}

region <- list(region_code = "REGION", area_code_prefix = "AREA-", area_pc_characters = 2L)

test_that("the Shewhart rule fires on a week above its own control limit", {
  quiet <- seq(as.Date("2025-01-06"), as.Date("2025-03-24"), by = 7)
  baseline <- cases_at("H1", quiet)
  spike <- cases_at("H2", rep(as.Date("2025-03-31"), 12))
  cases <- engine_cases(rbind(baseline, spike))
  cases$source_key <- sprintf("K%d", seq_len(nrow(cases)))
  params <- c(series_params, level = "region")

  engine <- episodic_validation_series_engine(
    cases, "shewhart", params, as.Date(c("2025-03-30", "2025-04-06")), region
  )
  fired <- engine$alarms_at(as.Date("2025-04-06"))
  expect_gt(nrow(fired), 0)
  expect_equal(length(unique(fired$alarm_key)), 1)
  # The quiet weeks before the spike are not an alarm.
  expect_equal(nrow(engine$alarms_at(as.Date("2025-03-30"))), 0)
})

test_that("a weekly-count method needs its baseline before it says anything", {
  counts <- matrix(c(0, 0, 9), nrow = 1)
  alarm <- episodic_validation_series_alarms(counts, "shewhart", series_params, 1L)
  expect_false(any(alarm))
})

test_that("the Shewhart rule over a count matrix is the textbook control limit", {
  set.seed(11)
  counts <- matrix(stats::rpois(5 * 40, 2), nrow = 5)
  counts[2, 30] <- 15
  alarm <- episodic_validation_series_alarms(counts, "shewhart", series_params, 1L)
  for (s in seq_len(5)) {
    for (w in 5:40) {
      ref <- counts[s, (w - 4):(w - 1)]
      expect_identical(alarm[s, w], counts[s, w] > mean(ref) + 2 * stats::sd(ref))
    }
  }
  expect_true(alarm[2, 30])
})

test_that("EARS C1, C2 and C3 alarm where surveillance::earsC() does", {
  set.seed(3)
  n_weeks <- 60
  counts <- matrix(stats::rpois(4 * n_weeks, c(0.5, 2, 6, 15)), nrow = 4)
  counts[3, 50:52] <- counts[3, 50:52] + c(8, 12, 15)
  for (method in c("C1", "C2", "C3")) {
    alpha <- if (method == "C3") 0.025 else 0.001
    ours <- episodic_validation_series_alarms(
      counts,
      paste0("ears_", tolower(method)),
      utils::modifyList(series_params, list(alpha = alpha)),
      1L
    )
    first <- switch(method,
      C1 = 8,
      C2 = 10,
      C3 = 12
    )
    for (s in seq_len(4)) {
      sts <- surveillance::sts(observed = counts[s, ], frequency = 52)
      theirs <- surveillance::earsC(sts, control = list(method = method, alpha = alpha))
      reference <- as.logical(surveillance::alarms(theirs)[, 1])
      reference[is.na(reference)] <- FALSE
      expect_identical(ours[s, first:n_weeks], reference, info = paste(method, s))
    }
  }
})

test_that("the CUSUM alarms where surveillance::cusum() does, and not on a series with no reference mean", {
  set.seed(5)
  reference_weeks <- 20
  n_weeks <- 40
  counts <- matrix(stats::rpois(3 * n_weeks, c(1, 3, 0)), nrow = 3)
  counts[3, seq_len(reference_weeks)] <- 0
  counts[2, 30:33] <- counts[2, 30:33] + 6
  counts[3, 30] <- 4
  params <- c(series_params[c("sd_multiplier", "alpha", "cusum_k", "cusum_h")], baseline_weeks = reference_weeks)
  ours <- episodic_validation_series_alarms(counts, "cusum", params, reference_weeks + 1L)
  for (s in 1:2) {
    disprog <- surveillance::create.disProg(
      week = seq_len(n_weeks),
      observed = counts[s, ],
      state = rep(0, n_weeks)
    )
    theirs <- surveillance::algo.cusum(
      disprog,
      control = list(range = (reference_weeks + 1):n_weeks, k = 1.04, h = 2.26, trans = "standard")
    )
    expect_identical(ours[s, (reference_weeks + 1):n_weeks], as.logical(theirs$alarm), info = s)
    expect_false(any(ours[s, seq_len(reference_weeks)]))
  }
  # No case in the reference weeks: no mean to standardise against, so
  # not tested, rather than alarming for ever on an infinite statistic.
  expect_false(any(ours[3, ]))
})

test_that("a weekly-count method watches one series per place at its level", {
  cases <- engine_cases(rbind(
    cases_at("H1", rep(as.Date("2025-03-31"), 3)),
    cases_at("L1", rep(as.Date("2025-03-31"), 2), type = "ltc_institution")
  ))
  ward <- episodic_validation_series_key(cases, "ward", region)
  expect_equal(sum(!is.na(ward)), 3)
  expect_length(unique(episodic_validation_series_key(cases, "institution", region)), 2)
  expect_length(unique(episodic_validation_series_key(cases, "region", region)), 1)
  expect_equal(unique(episodic_validation_series_key(cases, "area", region)), "Norovirus\rAREA-97")
  expect_error(episodic_validate_comparator(method = "same_place", level = "ward"), "level")
  expect_error(episodic_validate_comparator(method = "shewhart", level = "street"), "level")
})

test_that("the scan reads the last week as the week just completed", {
  skip_if_not_installed("scanstatistics")
  set.seed(8)
  weeks <- seq(as.Date("2025-01-06"), by = 7, length.out = 26)
  background <- do.call(rbind, lapply(sprintf("L%02d", 1:30), function(place) {
    cases_at(place, sample(weeks, 3, replace = TRUE), type = "ltc_institution")
  }))
  burst <- cases_at("L07", rep(max(weeks) + 2, 9), type = "ltc_institution")
  cases <- engine_cases(rbind(background, burst))
  cases$source_key <- sprintf("K%d", seq_len(nrow(cases)))
  alarms <- withr::with_seed(1, episodic_validation_rule_scan(
    cases,
    max(weeks) + 6,
    list(scan_weeks = 26, scan_mcsim = 999, alpha = 0.01)
  ))
  expect_gt(nrow(alarms), 0)
  held <- cases[cases$source_key %in% alarms$source_key, ]
  # The burst is the last nine rows bound, and every one of its cases is
  # held; nothing is held from anywhere else.
  burst_keys <- utils::tail(cases$source_key, nrow(burst))
  expect_true(all(burst_keys %in% held$source_key))
  expect_true(all(held$institution_key == "L07"))
})

test_that("a comparator is reported in the same shape as a real replay", {
  skip_on_cran()
  result <- episodic_validate_comparator(
    method = "same_place",
    end_date = as.Date("2026-06-28"),
    history_years = 0.6,
    evaluation_weeks = 2
  )

  expect_s3_class(result, "episodic_validation")
  expect_named(
    result,
    c(
      "outbreaks",
      "clusters",
      "runs",
      "detections",
      "stream_levels",
      "overlap",
      "truth",
      "time_to_detection",
      "summary",
      "meta"
    )
  )
  expect_equal(nrow(result$outbreaks), 6)
  expect_equal(result$meta$method, "same_place")
  # A rule this simple ranks nothing, so its triage has no score to
  # judge - NA rather than a score of zero it never gave.
  expect_true(all(is.na(result$clusters$priority_score)))
  expect_gt(result$meta$n_stream_weeks, 0)
})

test_that("the Shewhart comparator finds the diffuse wave the rules cannot", {
  skip_on_cran()
  result <- episodic_validate_comparator(
    method = "shewhart",
    end_date = as.Date("2026-06-28"),
    history_years = 2,
    evaluation_weeks = 2
  )
  detected <- result$outbreaks$outbreak_id[result$outbreaks$detected]
  expect_true("WAVE" %in% detected)
})

test_that("a scan with too few replicates to reach alpha is refused", {
  skip_if_not_installed("scanstatistics")
  expect_error(
    episodic_validate_comparator("scan", seeds = 1, scan_mcsim = 19),
    "could never alarm"
  )
})

test_that("a comparator records only the parameters its method reads", {
  run <- function(seeds, ...) {
    episodic_validate_comparator(
      "shewhart",
      seeds = seeds,
      end_date = as.Date("2026-06-28"),
      history_years = 1.2,
      evaluation_weeks = 2,
      ...
    )
  }
  default <- run(1)
  expect_setequal(names(default$meta$parameters), c("level", "baseline_weeks", "sd_multiplier"))
  # Another method's setting is not part of this method's design, so the
  # two replicates combine.
  other <- run(2, scan_mcsim = 4999)
  expect_identical(other$meta$parameters, default$meta$parameters)
  expect_no_error(episodic_validate_combine(default, other))
  expect_error(episodic_validation_comparator_parameters("nonsense"), "Unknown")
})

test_that("the Farrington comparator is surveillance's improved Farrington, week by week", {
  set.seed(11)
  weeks <- 52 * 4 + 20
  counts <- rbind(
    stats::rpois(weeks, 4 + 2 * sin(2 * pi * seq_len(weeks) / 52)),
    rep(0, weeks)
  )
  counts[1, weeks - 3] <- 30
  params <- list(farrington_b = 3, alpha = 0.05)
  first <- weeks - 10L
  alarm <- episodic_validation_series_alarms(counts, "farrington", params, first)

  direct <- surveillance::farringtonFlexible(
    surveillance::sts(observed = matrix(counts[1, ], ncol = 1), frequency = 52),
    control = list(
      range = seq(first, weeks), b = 3L, w = 3L, noPeriods = 10L,
      reweight = TRUE, weightsThreshold = 2.58, pastWeeksNotIncluded = 26L,
      trend = TRUE, pThresholdTrend = 1, limit54 = c(5L, 4L),
      powertrans = "2/3", thresholdMethod = "nbPlugin", alpha = 0.05,
      glmWarnings = FALSE
    )
  )
  expect_equal(alarm[1, seq(first, weeks)], as.logical(surveillance::alarms(direct)[, 1]))
  expect_true(alarm[1, weeks - 3])
  # Weeks before the first tested, and a series with no case, never alarm.
  expect_false(any(alarm[1, seq_len(first - 1)]))
  expect_false(any(alarm[2, ]))
})

test_that("the Farrington comparator replays like the other weekly-count methods", {
  skip_on_cran()
  result <- episodic_validate_comparator(
    method = "farrington",
    end_date = as.Date("2026-06-28"),
    history_years = 4,
    evaluation_weeks = 2,
    outbreaks = FALSE,
    generated_outbreaks = 2
  )
  expect_s3_class(result, "episodic_validation")
  expect_equal(result$meta$method, "farrington")
  expect_equal(result$meta$level, "region")
  expect_equal(result$meta$parameters$farrington_b, 3)
})
