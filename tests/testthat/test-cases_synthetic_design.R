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
# The study design behind the validation: outbreaks drawn from a model
# that knows no detector, baselines that break what the detectors assume,
# and a second region. Each claim the documentation makes about them is
# checked here.

design_window <- list(
  start_date = as.Date("2024-01-01"),
  end_date = as.Date("2025-06-29")
)

generate <- function(...) {
  do.call(episodic_synthetic_cases, c(design_window, list(...)))
}

generated_cases <- function(cases) {
  truth <- episodic_synthetic_ground_truth(cases)
  ids <- truth$outbreaks$outbreak_id[truth$outbreaks$design == "generated"]
  keys <- truth$cases$source_key[truth$cases$outbreak_id %in% ids]
  out <- cases[cases$source_key %in% keys, ]
  out$outbreak_id <- truth$cases$outbreak_id[match(out$source_key, truth$cases$source_key)]
  out[order(out$outbreak_id, out$patient_key), c(
    "outbreak_id", "patient_key", "sample_date", "pathogen",
    "institution_key", "ward"
  )]
}

test_that("generated outbreaks are accounted for in the truth, case by case", {
  cases <- generate(seed = 3, outbreaks = FALSE, generated_outbreaks = 8)
  truth <- episodic_synthetic_ground_truth(cases)
  expect_equal(truth$outbreaks$outbreak_id, sprintf("G%03d", 1:8))
  expect_setequal(
    truth$cases$source_key,
    cases$source_key[startsWith(cases$patient_key, "PT-GEN-")]
  )
  expect_true(all(truth$outbreaks$design == "generated"))
  expect_true(all(is.na(truth$outbreaks$expected_channel)))
  expect_true(all(is.na(truth$outbreaks$expected_level)))
  expect_false(any(truth$outbreaks$functional_check))
})

test_that("generated outbreaks span the ranges the model documents", {
  cases <- generate(seed = 5, outbreaks = FALSE, generated_outbreaks = 12)
  ob <- episodic_synthetic_ground_truth(cases)$outbreaks
  expect_true(all(ob$n_cases >= 2 & ob$n_cases <= 60))
  expect_true(all(ob$duration_days >= 1 & ob$duration_days <= 85))
  expect_true(all(ob$n_places >= 1 & ob$n_places <= pmin(ob$n_cases, 20)))
  expect_true(all(ob$n_institutions <= ob$n_places))
  expect_true(all(ob$pathogen %in% episodic_synthetic_pathogen_profiles()$pathogen))
  expect_true(all(ob$setting %in% c("hospital", "ltc", "community", "mixed")))
  # Every generated outbreak stands on an endemic baseline, so its excess
  # is a finite ratio, and its own places see a smaller share of that
  # baseline than the catchment does.
  expect_true(all(is.finite(ob$excess_catchment) & ob$excess_catchment > 0))
  expect_true(all(ob$excess_local > ob$excess_catchment))
})

test_that("generated outbreaks draw only the pathogens of their setting", {
  cases <- generate(seed = 6, outbreaks = FALSE, generated_outbreaks = 60)
  truth <- episodic_synthetic_ground_truth(cases)
  ob <- truth$outbreaks
  by_setting <- episodic_synthetic_setting_pathogens()
  community <- ob$setting == "community"
  healthcare <- ob$setting %in% c("hospital", "ltc", "mixed")
  expect_true(all(ob$pathogen[community] %in% by_setting$community))
  expect_true(all(ob$pathogen[healthcare] %in% by_setting$hospital))
})

test_that("a healthcare outbreak stays in one institution unless a transfer carries it to one more", {
  cases <- generate(seed = 7, outbreaks = FALSE, generated_outbreaks = 80)
  truth <- episodic_synthetic_ground_truth(cases)
  ob <- truth$outbreaks
  rows <- cases[match(truth$cases$source_key, cases$source_key), ]
  rows$outbreak_id <- truth$cases$outbreak_id
  healthcare <- ob$outbreak_id[ob$setting != "community"]
  for (id in healthcare) {
    mine <- rows[rows$outbreak_id == id, ]
    expect_lte(length(unique(mine$institution_key)), 2)
    expect_false(any(mine$institution_type == "gp_municipality"))
    # A care home's residents live at its own postcode.
    ltc <- mine[mine$institution_type == "ltc_institution", ]
    for (key in unique(ltc$institution_key)) {
      expect_length(unique(ltc$pc[ltc$institution_key == key]), 1)
    }
  }
  # Spread over wards and institutions comes with size: outbreaks of 2 to
  # 4 cases mostly sit on one ward or in one care home.
  small <- ob[ob$setting != "community" & ob$n_cases <= 4, ]
  expect_gt(mean(small$n_places == 1), 0.6)
})

test_that("a local community outbreak keeps to one province, a dispersed one may not", {
  cases <- generate(seed = 8, outbreaks = FALSE, generated_outbreaks = 120)
  truth <- episodic_synthetic_ground_truth(cases)
  rows <- cases[match(truth$cases$source_key, cases$source_key), ]
  rows$outbreak_id <- truth$cases$outbreak_id
  community <- truth$outbreaks$outbreak_id[truth$outbreaks$setting == "community"]
  provinces <- vapply(community, function(id) {
    length(unique(substr(rows$pc[rows$outbreak_id == id], 1, 1)))
  }, integer(1))
  # Most are local (one province); about one in five is dispersed.
  expect_gt(mean(provinces == 1), 0.6)
  expect_true(any(provinces > 1))
})

test_that("the metropolitan region, with one province, generates outbreaks too", {
  cases <- generate(seed = 2, outbreaks = FALSE, generated_outbreaks = 20, geography = "metropolitan")
  ob <- episodic_synthetic_ground_truth(cases)$outbreaks
  expect_equal(nrow(ob), 20)
})

test_that("a denser history adds outbreaks to the sparser one rather than redrawing it", {
  six <- generated_cases(generate(seed = 2, outbreaks = FALSE, generated_outbreaks = 6))
  twelve <- generated_cases(generate(seed = 2, outbreaks = FALSE, generated_outbreaks = 12))
  first_six <- twelve[twelve$outbreak_id %in% sprintf("G%03d", 1:6), ]
  rownames(first_six) <- NULL
  rownames(six) <- NULL
  expect_equal(first_six, six)
})

test_that("baseline options and reference outbreaks leave the generated outbreaks as they were", {
  plain <- generated_cases(generate(seed = 4, outbreaks = FALSE, generated_outbreaks = 6))
  varied <- generated_cases(generate(
    seed = 4, outbreaks = FALSE, generated_outbreaks = 6,
    baseline = list(overdispersion = 1, trend = 0.2, holidays = TRUE)
  ))
  rownames(plain) <- NULL
  rownames(varied) <- NULL
  expect_equal(varied, plain)
})

test_that("outbreaks of one pathogen may overlap, and every outbreak asked for is placed", {
  # Sixty outbreaks in ten days: many share a pathogen and weeks, as in a
  # norovirus January, and none is dropped or moved to keep them apart.
  cases <- generate(
    seed = 1, outbreaks = FALSE, generated_outbreaks = 60,
    generated_window = as.Date(c("2025-05-01", "2025-05-10"))
  )
  ob <- episodic_synthetic_ground_truth(cases)$outbreaks
  expect_equal(nrow(ob), 60)
  overlapping <- vapply(seq_len(nrow(ob)), function(i) {
    others <- ob[ob$pathogen == ob$pathogen[i] & ob$outbreak_id != ob$outbreak_id[i], ]
    any(others$first_day <= ob$last_day[i] & others$last_day >= ob$first_day[i])
  }, logical(1))
  expect_true(any(overlapping))
  # Each case still belongs to exactly one outbreak.
  truth <- episodic_synthetic_ground_truth(cases)$cases
  expect_false(anyDuplicated(truth$source_key) > 0)
})

test_that("a generated window outside the history, or out of order, is refused", {
  expect_error(
    generate(generated_outbreaks = 1, generated_window = as.Date(c("2025-06-01", "2025-05-01"))),
    "generated_window"
  )
  expect_error(
    generate(generated_outbreaks = 1, generated_window = as.Date(c("2023-06-01", "2025-05-01"))),
    "inside the window"
  )
  expect_error(generate(generated_outbreaks = -1), "generated_outbreaks")
})

test_that("the default baseline is the one an empty options list asks for", {
  expect_identical(generate(seed = 8), generate(seed = 8, baseline = list()))
})

test_that("each baseline option departs from the plain baseline the way it says", {
  daily <- function(cases, pathogen = "Norovirus") {
    days <- seq(design_window$start_date, design_window$end_date, by = "day")
    as.numeric(table(factor(cases$sample_date[cases$pathogen == pathogen], levels = format(days))))
  }
  plain <- generate(seed = 9, outbreaks = FALSE)
  over <- generate(seed = 9, outbreaks = FALSE, baseline = list(overdispersion = 0.5))
  dispersion <- function(x) stats::var(x) / mean(x)
  expect_gt(dispersion(daily(over)), 1.5 * dispersion(daily(plain)))

  trend <- generate(seed = 9, outbreaks = FALSE, baseline = list(trend = 1))
  late <- as.Date(trend$sample_date) > as.Date("2025-01-01")
  plain_late <- as.Date(plain$sample_date) > as.Date("2025-01-01")
  expect_gt(sum(late) / sum(!late), 1.5 * sum(plain_late) / sum(!plain_late))

  holiday_days <- function(cases) {
    md <- format(as.Date(cases$sample_date), "%m-%d")
    sum(md >= "12-24" | md <= "01-01")
  }
  holidays <- generate(seed = 9, outbreaks = FALSE, baseline = list(holidays = TRUE))
  expect_lt(holiday_days(holidays), 0.7 * holiday_days(plain))

  # A second winter wave keeps the season's mean and moves part of it
  # later: the mean expected count is unchanged, the share after the
  # first peak larger.
  profile <- episodic_synthetic_pathogen_profiles()
  flu <- profile[profile$pathogen == "Influenza A", ]
  days <- seq(as.Date("2020-07-01"), as.Date("2030-06-30"), by = "day")
  set.seed(1)
  unimodal <- episodic_synthetic_seasonal_mean(days, flu)
  set.seed(1)
  double <- episodic_synthetic_seasonal_mean(days, flu, season = "double")
  expect_equal(mean(double), mean(unimodal), tolerance = 0.02)
  spring <- as.integer(format(days, "%m")) %in% 3:4
  expect_gt(sum(double[spring]), 1.3 * sum(unimodal[spring]))
})

test_that("a misspelt or invalid baseline option is refused, not ignored", {
  expect_error(generate(baseline = list(overdisperson = 2)), "no option called 'overdisperson'")
  expect_error(generate(baseline = list(overdispersion = 0)), "overdispersion")
  expect_error(generate(baseline = list(trend = -1)), "trend")
  expect_error(generate(baseline = list(holidays = NA)), "holidays")
  expect_error(generate(baseline = list(season = "triple")), "season")
  expect_error(generate(baseline = list(2)), "named list")
})

test_that("the two regions differ in structure, and an unknown one is refused", {
  northern <- generate(seed = 1)
  metropolitan <- generate(seed = 1, geography = "metropolitan")
  hospitals <- function(cases) length(unique(cases$institution_key[cases$institution_type == "hospital"]))
  areas <- function(cases) length(unique(substr(cases$pc, 1, 2)))
  expect_equal(hospitals(northern), 8)
  expect_equal(hospitals(metropolitan), 3)
  expect_lte(areas(metropolitan), 10)
  expect_gt(areas(northern), 2 * areas(metropolitan))
  # The city dominates the community cases in one region and not the other.
  top_share <- function(cases) {
    gp <- cases$institution_key[cases$institution_type == "gp_municipality"]
    max(table(gp)) / length(gp)
  }
  expect_gt(top_share(metropolitan), 0.35)
  expect_lt(top_share(northern), 0.1)
  expect_error(generate(geography = "nowhere"), "geography")
  # Every reference outbreak still finds its place in the second region.
  ids <- episodic_synthetic_ground_truth(metropolitan)$outbreaks$outbreak_id
  expect_setequal(ids, episodic_synthetic_outbreak_catalogue()$outbreak_id)
})

test_that("an outbreak of an organism with no baseline has no excess, and only RARE is a functional check", {
  truth <- episodic_synthetic_ground_truth(generate(seed = 1))$outbreaks
  rare <- truth[truth$outbreak_id == "RARE", ]
  expect_true(is.na(rare$excess_catchment))
  expect_true(is.na(rare$excess_local))
  expect_equal(truth$outbreak_id[truth$functional_check], "RARE")
  expect_true(all(truth$design == "reference"))
})
