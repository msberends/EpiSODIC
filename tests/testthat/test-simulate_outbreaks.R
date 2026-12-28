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
# Simulated cases and outbreaks: the shape of what is returned, that it
# follows the published figures it is drawn from, and that nothing but
# `outbreak_id` gives an outbreak's cases away.

period <- list(start_date = as.Date("2024-01-01"), end_date = as.Date("2025-12-31"))

simulate <- function(...) {
  arguments <- utils::modifyList(c(period, list(n_rows = 600, n_outbreaks = 6, seed = 1)), list(...))
  do.call(episodic_simulate_cases, arguments)
}

simulate_outbreaks <- function(...) {
  do.call(episodic_simulate_outbreaks, utils::modifyList(c(period, list(seed = 1)), list(...)))
}

test_that("a simulation has the rows, outbreaks and columns asked for", {
  cases <- simulate()
  expect_equal(nrow(cases), 600)
  expect_setequal(
    names(cases),
    c(setdiff(episodic_case_columns, episodic_case_columns_optional), "outbreak_id")
  )
  expect_equal(sort(unique(stats::na.omit(cases$outbreak_id))), sprintf("OB%03d", 1:6))
  expect_s3_class(cases$sample_date, "Date")
  expect_false(is.unsorted(cases$sample_date))
  expect_true(all(cases$sample_date >= period$start_date & cases$sample_date <= period$end_date))
  expect_equal(anyDuplicated(cases$source_key), 0)
})

test_that("the ground truth agrees with the outbreak_id column", {
  cases <- simulate()
  truth <- episodic_synthetic_ground_truth(cases)
  counted <- table(cases$outbreak_id)
  expect_equal(truth$outbreaks$n_cases, as.vector(counted[truth$outbreaks$outbreak_id]))
  expect_equal(truth$outbreaks$n_patients, truth$outbreaks$n_cases)
  expect_true(all(is.finite(truth$outbreaks$excess_local)))
})

test_that("EpiSODIC takes the cases without the answer, and refuses them with it", {
  cases <- simulate()
  expect_error(episodic_check_cases(cases, stop_on_problem = TRUE), "outbreak_id")
  cases$outbreak_id <- NULL
  expect_silent(episodic_check_cases(cases, stop_on_problem = TRUE))
  expect_false(is.null(episodic_synthetic_ground_truth(cases)))
})

test_that("a seed gives the same data and leaves the session's stream alone", {
  expect_identical(simulate(), simulate())
  expect_false(identical(simulate(), simulate(seed = 2)))
  set.seed(9)
  expected <- stats::runif(1)
  set.seed(9)
  simulate()
  simulate_outbreaks(n_outbreaks = 3)
  expect_identical(stats::runif(1), expected)
})

test_that("without a seed the session's own stream decides", {
  set.seed(5)
  first <- do.call(episodic_simulate_outbreaks, c(period, list(n_outbreaks = 4)))
  second <- do.call(episodic_simulate_outbreaks, c(period, list(n_outbreaks = 4)))
  set.seed(5)
  again <- do.call(episodic_simulate_outbreaks, c(period, list(n_outbreaks = 4)))
  expect_identical(first, again)
  expect_false(identical(first, second))
})

test_that("one seed gives the same outbreaks whatever the rows, and in both functions", {
  few <- episodic_synthetic_ground_truth(simulate(n_rows = 400))$outbreaks
  many <- episodic_synthetic_ground_truth(simulate(n_rows = 1200))$outbreaks
  alone <- simulate_outbreaks(n_outbreaks = 6)
  same <- c("outbreak_id", "pathogen", "first_day", "last_day", "n_cases", "n_places", "duration_days")
  expect_equal(few[same], many[same])
  expect_equal(few[same], alone[same])
})

test_that("outbreaks are sized and last as their parameters say", {
  parameters <- episodic_simulation_parameters()
  outbreaks <- simulate_outbreaks(n_outbreaks = 4000)
  for (i in seq_len(nrow(parameters))) {
    p <- parameters[i, ]
    mine <- outbreaks[outbreaks$pathogen == p$pathogen & outbreaks$setting == p$setting, ]
    where <- paste(p$setting, p$pathogen)
    expect_gt(nrow(mine), 100)
    expect_true(all(mine$n_patients >= 2), label = where)
    expect_true(all(mine$n_patients <= p$size_max | is.na(p$size_max)), label = where)
    # Within a third of the source's median, or one whole patient or day.
    size <- stats::median(mine$n_patients)
    expect_lte(abs(size - p$size_median), max(1, p$size_median / 3), label = paste(where, "size"))
    # Where duration grows with size, the median is that of the median size.
    if (p$duration_size_slope == 0) {
      days <- stats::median(mine$duration_days - 1)
      expect_lte(abs(days - p$duration_median), max(1, p$duration_median / 3), label = paste(where, "duration"))
    }
  }
  mrsa <- outbreaks[outbreaks$pathogen == "MRSA", ]
  expect_gt(stats::cor(log(mrsa$n_patients), log(mrsa$duration_days), method = "spearman"), 0.2)
})

test_that("outbreaks come in the season of their pathogen", {
  outbreaks <- simulate_outbreaks(n_outbreaks = 400, pathogens = "Influenza A")
  month <- as.integer(format(outbreaks$first_day, "%m"))
  expect_lt(mean(month %in% 6:9), 0.1)
  expect_gt(mean(month %in% c(12, 1:3)), 0.6)
})

test_that("an outbreak falls wholly within the period, however short", {
  short <- episodic_simulate_outbreaks(
    n_outbreaks = 200, start_date = as.Date("2025-03-01"), end_date = as.Date("2025-03-14"),
    seed = 3
  )
  expect_true(all(short$first_day >= as.Date("2025-03-01")))
  expect_true(all(short$last_day <= as.Date("2025-03-14")))
  one_day <- episodic_simulate_cases(
    n_rows = 60, n_outbreaks = 1, start_date = as.Date("2025-03-01"),
    end_date = as.Date("2025-03-01"), pathogens = "MRSA", seed = 1
  )
  expect_equal(nrow(one_day), 60)
  expect_equal(unique(one_day$sample_date), as.Date("2025-03-01"))
})

test_that("nothing but outbreak_id says which cases are an outbreak's", {
  cases <- simulate(n_rows = 3000, n_outbreaks = 60)
  inside <- !is.na(cases$outbreak_id)
  expect_true(all(grepl("^PT-[0-9]{7}$", cases$patient_key)))
  # Numbers in random order: an outbreak's do not run together.
  number <- as.integer(substr(cases$patient_key, 4, 10))
  expect_lt(abs(stats::cor(number, inside)), 0.1)
  # Ages by kind of institution are drawn alike.
  for (type in c("hospital", "ltc_institution", "gp_municipality")) {
    here <- cases$institution_type == type
    expect_lt(abs(mean(cases$age[here & inside]) - mean(cases$age[here & !inside])), 8)
  }
  # A care home's residents live at its postcode, outbreak or not.
  ltc <- cases[cases$institution_type == "ltc_institution", ]
  expect_true(all(tapply(ltc$pc, ltc$institution_key, function(pc) length(unique(pc))) == 1))
  # Within a day the outbreak's rows are not gathered at the end.
  expect_lt(abs(stats::cor(ave(seq_along(inside), cases$sample_date, FUN = function(i) rank(i) / length(i)), inside)), 0.1)
})

test_that("patients recur in the background, at the same place", {
  cases <- simulate(n_rows = 2000)
  background <- cases[is.na(cases$outbreak_id), ]
  again <- duplicated(background$patient_key)
  expect_gt(mean(again), 0.08)
  expect_lt(mean(again), 0.25)
  first <- match(background$patient_key, background$patient_key)
  expect_equal(background$institution_key, background$institution_key[first])
  expect_equal(background$age, background$age[first])
})

test_that("confirming fewer patients keeps some of the same cases, and always one", {
  all <- simulate_outbreaks(n_outbreaks = 80)
  some <- simulate_outbreaks(n_outbreaks = 80, confirmed = 0.1)
  expect_equal(all$n_cases, all$n_patients)
  expect_equal(some$n_patients, all$n_patients)
  expect_true(all(some$n_cases >= 1 & some$n_cases <= some$n_patients))
  expect_lt(sum(some$n_cases), sum(all$n_cases) / 4)
  one <- simulate_outbreaks(n_outbreaks = 80, confirmed = c(Norovirus = 0.1))
  norovirus <- one$pathogen == "Norovirus"
  expect_equal(one$n_cases[!norovirus], one$n_patients[!norovirus])
  expect_lt(sum(one$n_cases[norovirus]), sum(one$n_patients[norovirus]) / 2)
})

test_that("pathogens and settings can be chosen", {
  cases <- simulate(pathogens = c("MRSA", "Norovirus"))
  expect_setequal(unique(cases$pathogen), c("MRSA", "Norovirus"))
  outbreaks <- simulate_outbreaks(n_outbreaks = 40, settings = "community")
  expect_equal(unique(outbreaks$setting), "community")
  expect_true(all(outbreaks$pathogen %in% c("Salmonella", "Campylobacter", "Giardia lamblia", "Norovirus")))
  expect_equal(nrow(simulate(geography = "metropolitan")), 600)
})

test_that("a background without outbreaks, and no outbreaks at all, keep their shape", {
  cases <- simulate(n_outbreaks = 0)
  expect_equal(nrow(cases), 600)
  expect_true(all(is.na(cases$outbreak_id)))
  expect_equal(nrow(episodic_synthetic_ground_truth(cases)$outbreaks), 0)
  none <- simulate_outbreaks(n_outbreaks = 0)
  expect_equal(nrow(none), 0)
  expect_identical(names(none), names(simulate_outbreaks(n_outbreaks = 1)))
  expect_s3_class(none$first_day, "Date")
})

test_that("changed parameters change the outbreaks", {
  parameters <- episodic_simulation_parameters()
  size <- c("size_q25", "size_median", "size_q75")
  parameters[size] <- 4 * parameters[size]
  parameters$size_max <- NA
  larger <- simulate_outbreaks(n_outbreaks = 100, parameters = parameters)
  expect_gt(stats::median(larger$n_patients), 2 * stats::median(simulate_outbreaks(n_outbreaks = 100)$n_patients))
})

test_that("every parameter has a source, and says how it was had", {
  parameters <- episodic_simulation_parameters()
  basis <- c("reported", "derived", "assumed")
  expect_true(all(parameters$size_basis %in% basis & parameters$duration_basis %in% basis))
  expect_true(all(grepl("^[A-Z][a-z]+ [0-9]{4}$", c(parameters$size_source, parameters$duration_source))))
  explained <- parameters$size_basis != "reported" | parameters$duration_basis != "reported"
  expect_false(anyNA(parameters$note[explained]))
})

test_that("a request that cannot be met is refused, saying why", {
  expect_error(simulate(n_rows = 5, n_outbreaks = 10), "more than `n_rows`")
  expect_error(simulate(n_rows = 10.5), "`n_rows` must be a single whole number")
  expect_error(simulate(n_outbreaks = -1), "at least 0")
  expect_error(simulate(pathogens = "Measles"), "not \"Measles\"")
  expect_error(simulate(settings = "prison"), "not \"prison\"")
  expect_error(simulate(pathogens = "Salmonella", settings = "hospital"), "No outbreaks of Salmonella")
  expect_error(simulate(confirmed = 0), "above 0")
  expect_error(simulate(confirmed = c(Measles = 0.5)), "named by pathogen")
  expect_error(simulate(start_date = as.Date("2026-01-01")), "not after")
  parameters <- episodic_simulation_parameters()
  expect_error(simulate(parameters = parameters[-3]), "no column size_q25")
  parameters$size_q25 <- 100
  expect_error(simulate(parameters = parameters), "ascending order")
  # Of the options for a study.
  window <- as.Date(c("2025-06-01", "2025-05-01"))
  expect_error(simulate(onset_window = window), "in order")
  expect_error(simulate(onset_window = as.Date(c("2023-06-01", "2025-05-01"))), "within the period")
  expect_error(simulate(outbreaks_per_month = 1), "not both")
  expect_error(simulate_outbreaks(outbreaks_per_month = c(Measles = 1)), "not \"Measles\"")
  expect_error(simulate_outbreaks(outbreaks_per_month = -1), "0 or more")
  expect_error(simulate(pathogen_copies = 2), "`n_rows = NULL`")
  expect_error(do.call(episodic_simulate_cases, c(period, list(paired = TRUE))), "needs a `seed`")
  expect_error(simulate(geography = "nowhere"), "geography")
  expect_error(simulate(baseline = list(overdisperson = 2)), "no option called 'overdisperson'")
  expect_error(simulate(baseline = list(overdispersion = 0)), "overdispersion")
  expect_error(simulate(baseline = list(trend = -1)), "trend")
  expect_error(simulate(baseline = list(holidays = NA)), "holidays")
  expect_error(simulate(baseline = list(season = "triple")), "season")
  expect_error(simulate(baseline = list(2)), "named list")
})

test_that("EpiSODIC runs on simulated cases", {
  path <- tempfile(fileext = ".sqlite")
  on.exit(unlink(path))
  cases <- episodic_simulate_cases(
    n_rows = 200, n_outbreaks = 2, seed = 1,
    start_date = as.Date("2025-01-01"), end_date = as.Date("2025-03-30")
  )
  cases$outbreak_id <- NULL
  episodic_run_cron(cases, db_path = path, run_date = as.Date("2025-03-30"))
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  expect_equal(episodic_db_latest_run(con)$status, "success")
  # What it leaves out are repeat positives, which it counts once per
  # patient episode, and nothing else.
  stored <- DBI::dbGetQuery(con, "SELECT source_key FROM episodic_case")$source_key
  left_out <- !cases$source_key %in% stored
  expect_true(all(duplicated(cases$patient_key)[left_out]))
  expect_lt(mean(left_out), 0.15)
})

# The options a validation study needs: the region's own volume, onsets in
# a window, and a random stream for each part.

study <- function(...) {
  arguments <- utils::modifyList(
    c(period, list(
      n_rows = NULL, n_outbreaks = 6, seed = 4, paired = TRUE,
      onset_window = as.Date(c("2025-06-01", "2025-11-30"))
    )),
    list(...),
    keep.null = TRUE
  )
  do.call(episodic_simulate_cases, arguments)
}
what_and_when <- function(cases, n = 6) {
  outbreaks <- episodic_synthetic_ground_truth(cases)$outbreaks
  utils::head(outbreaks[c("outbreak_id", "pathogen", "n_cases", "first_day", "last_day")], n)
}
# The background, without what numbers it among the outbreaks' cases.
background <- function(cases) {
  rows <- cases[is.na(cases$outbreak_id) & !grepl("#", cases$pathogen), c(
    "sample_date", "pathogen", "institution_key", "ward", "pc", "sex", "age"
  )]
  rows <- rows[do.call(order, rows), ]
  data.frame(lapply(rows, as.vector))
}

test_that("the defaults draw what they drew before the options existed", {
  # Written down from the generator without them.
  outbreaks <- simulate_outbreaks(n_outbreaks = 6)
  expect_equal(outbreaks$pathogen, c("Influenza A", "Norovirus", "Giardia lamblia", "Norovirus", "RSV", "Influenza A"))
  expect_equal(outbreaks$n_patients, c(8L, 6L, 3L, 15L, 4L, 15L))
  expect_equal(format(outbreaks$first_day), c("2024-04-21", "2024-03-03", "2025-01-18", "2025-01-05", "2025-10-27", "2024-02-09"))
  cases <- simulate()
  expect_equal(utils::head(cases$pathogen, 6), c("Campylobacter", "Norovirus", "RSV", "MRSA", "Influenza A", "Clostridioides difficile"))
  expect_equal(utils::head(cases$institution_key, 6), c("LTC-03", "GP-30", "LTC-14", "HOSP-01", "HOSP-06", "GP-01"))
  expect_equal(utils::head(cases$patient_key, 3), c("PT-0000371", "PT-0000284", "PT-0000218"))
  # And saying so changes nothing.
  expect_identical(
    simulate(baseline = list(), pathogen_copies = 1, paired = FALSE),
    cases
  )
})

test_that("a seed has the same outbreaks whatever is around them", {
  plain <- study()
  expected <- what_and_when(plain)
  expect_equal(nrow(expected), 6)
  variants <- list(
    list(baseline = list(overdispersion = 2)),
    list(baseline = list(trend = 0.1)),
    list(baseline = list(holidays = TRUE)),
    list(baseline = list(season = "double")),
    list(pathogen_copies = 2),
    list(geography = "metropolitan"),
    list(n_outbreaks = 12)
  )
  for (variant in variants) {
    cases <- do.call(study, variant)
    expect_equal(what_and_when(cases), expected, info = names(variant))
    expect_false(identical(cases$pc, plain$pc), info = names(variant))
  }
  # At the very same places too, where the region is the same.
  own <- function(cases) {
    rows <- cases[!is.na(cases$outbreak_id), c("outbreak_id", "sample_date", "institution_key", "ward", "pc", "age")]
    data.frame(lapply(rows[do.call(order, rows), ], as.vector))
  }
  expect_equal(own(study(baseline = list(overdispersion = 2))), own(plain))
})

test_that("a seed has the same background whatever the outbreaks and copies", {
  plain <- background(study())
  expect_equal(background(study(n_outbreaks = 0)), plain)
  copies <- study(pathogen_copies = 3)
  expect_equal(background(copies), plain)
  names_of <- episodic_synthetic_pathogen_profiles()$pathogen
  expect_setequal(
    unique(copies$pathogen),
    c(names_of, episodic_synthetic_copy_name(rep(names_of, 2), rep(2:3, each = 8)))
  )
  expect_true(all(is.na(copies$outbreak_id[grepl("#", copies$pathogen)])))
})

test_that("without `n_rows` the background has the region's own volume", {
  days <- as.numeric(diff(as.Date(unlist(period)))) + 1
  expected <- sum(episodic_synthetic_pathogen_profiles()$mean_daily) * days
  drawn <- vapply(1:8, function(seed) nrow(study(n_outbreaks = 0, seed = seed)), integer(1))
  expect_equal(mean(drawn), expected, tolerance = 0.08)
})

test_that("within an onset window outbreaks begin in season, and may still be going on", {
  outbreaks <- episodic_simulate_outbreaks(
    n_outbreaks = 600, start_date = period$start_date, end_date = period$end_date,
    onset_window = as.Date(c("2025-06-01", "2025-12-03")), seed = 2
  )
  expect_true(all(outbreaks$first_day >= as.Date("2025-06-01") & outbreaks$first_day <= as.Date("2025-12-03")))
  expect_true(all(outbreaks$last_day <= period$end_date))
  expect_true(all(outbreaks$n_cases >= 2))
  # Some have cases still to come; most are complete.
  cut <- outbreaks$n_cases < outbreaks$n_patients
  expect_gt(sum(cut), 0)
  expect_lt(mean(cut), 0.3)
  # A quarter of the window's days hold about half of the influenza.
  influenza <- outbreaks$first_day[outbreaks$pathogen == "Influenza A"]
  expect_gt(mean(influenza >= as.Date("2025-10-15")), 0.38)
})

test_that("outbreaks can be asked for as a rate, over all pathogens or for one", {
  many <- simulate_outbreaks(outbreaks_per_month = 10)
  expect_equal(nrow(many), 240, tolerance = 0.25)
  one <- simulate_outbreaks(outbreaks_per_month = c("Clostridioides difficile" = 4))
  expect_equal(unique(one$pathogen), "Clostridioides difficile")
  expect_equal(nrow(one), 96, tolerance = 0.35)
  expect_equal(nrow(simulate_outbreaks(outbreaks_per_month = 0)), 0)
})

test_that("each baseline option departs from the plain background the way it says", {
  plain <- study(n_outbreaks = 0)
  over <- study(n_outbreaks = 0, baseline = list(overdispersion = 0.5))
  dispersion <- function(cases) {
    days <- seq(period$start_date, period$end_date, by = "day")
    daily <- table(factor(format(cases$sample_date[cases$pathogen == "Norovirus"]), levels = format(days)))
    stats::var(as.vector(daily)) / mean(daily)
  }
  expect_gt(dispersion(over), 1.4 * dispersion(plain))

  trend <- study(n_outbreaks = 0, baseline = list(trend = 1))
  late <- function(cases) mean(cases$sample_date >= as.Date("2025-01-01"))
  expect_gt(late(trend), late(plain) + 0.1)

  holiday_days <- function(cases) {
    md <- format(cases$sample_date, "%m-%d")
    sum(md >= "12-24" | md <= "01-01")
  }
  expect_lt(holiday_days(study(n_outbreaks = 0, baseline = list(holidays = TRUE))), 0.7 * holiday_days(plain))

  # A second winter wave keeps the season's mean and moves part of it later.
  flu <- episodic_synthetic_pathogen_profiles()
  flu <- flu[flu$pathogen == "Influenza A", ]
  days <- seq(as.Date("2020-07-01"), as.Date("2030-06-30"), by = "day")
  set.seed(1)
  unimodal <- episodic_synthetic_seasonal_mean(days, flu)
  set.seed(1)
  double <- episodic_synthetic_seasonal_mean(days, flu, season = "double")
  expect_equal(mean(double), mean(unimodal), tolerance = 0.02)
  spring <- as.integer(format(days, "%m")) %in% 3:4
  expect_gt(sum(double[spring]), 1.3 * sum(unimodal[spring]))
})

test_that("the two regions differ in structure", {
  northern <- study()
  metropolitan <- study(geography = "metropolitan")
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
})

# Where outbreaks happen, and what the ground truth says of them.

test_that("every outbreak's row in the ground truth describes its own cases, and no other", {
  cases <- simulate(n_rows = 3000, n_outbreaks = 40)
  truth <- episodic_synthetic_ground_truth(cases)
  expect_setequal(truth$cases$source_key, cases$source_key[!is.na(cases$outbreak_id)])
  expect_equal(anyDuplicated(truth$cases$source_key), 0)
  for (i in seq_len(nrow(truth$outbreaks))) {
    row <- truth$outbreaks[i, ]
    mine <- cases[cases$outbreak_id %in% row$outbreak_id, ]
    expect_equal(row$n_cases, nrow(mine))
    expect_equal(row$first_day, min(mine$sample_date))
    expect_equal(row$last_day, max(mine$sample_date))
    expect_equal(row$pathogen, unique(mine$pathogen))
    # Named only when it was at one institution.
    where <- unique(mine$institution_key)
    expect_equal(row$institution_key, if (length(where) == 1) where else NA_character_)
  }
  # Its own places see a smaller share of the background than the region.
  expect_true(all(truth$outbreaks$excess_local > truth$outbreaks$excess_catchment))
})

test_that("a healthcare outbreak stays at one institution unless a transfer carries it to one more", {
  outbreaks <- simulate_outbreaks(n_outbreaks = 300, settings = c("hospital", "ltc"))
  expect_true(all(outbreaks$n_institutions <= 2))
  expect_true(any(outbreaks$n_institutions == 2))
  # Spread over wards and institutions comes with size.
  expect_gt(mean(outbreaks$n_places[outbreaks$n_patients <= 4] == 1), 0.6)
})

test_that("most community outbreaks keep to one province, and some do not", {
  cases <- simulate(n_rows = 6000, n_outbreaks = 100, settings = "community")
  inside <- cases[!is.na(cases$outbreak_id), ]
  provinces <- tapply(substr(inside$pc, 1, 1), inside$outbreak_id, function(x) length(unique(x)))
  expect_gt(mean(provinces == 1), 0.6)
  expect_true(any(provinces > 1))
})

test_that("data without a ground truth is refused, not guessed at", {
  expect_error(episodic_synthetic_ground_truth(data.frame(source_key = "x")), "carries no ground truth")
})
