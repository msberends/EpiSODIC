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

test_that("episodic_synthetic_denominators() produces a valid denominator source", {
  denom <- episodic_synthetic_denominators(
    start_date = as.Date("2024-01-01"),
    end_date = as.Date("2024-12-31"),
    seed = 3
  )
  expect_true(all(
    c("pathogen", "sample_date", "care_line", "area_code", "n_tests") %in%
      names(denom)
  ))
  expect_gt(nrow(denom), 0)
  expect_true(all(denom$n_tests >= 0))
})

test_that("an epidemic-shaped season concentrates its year in a short winter wave, a sinusoid does not", {
  profiles <- episodic_synthetic_pathogen_profiles()
  dates <- seq(as.Date("2020-01-01"), as.Date("2024-12-31"), by = "day")
  set.seed(3)
  flu <- episodic_synthetic_seasonal_mean(dates, profiles[profiles$pathogen == "Influenza A", ])
  noro <- episodic_synthetic_seasonal_mean(dates, profiles[profiles$pathogen == "Norovirus", ])

  expect_length(flu, length(dates))
  expect_true(all(flu > 0))
  # The random peak heights average out over years to the profile's mean.
  expect_equal(mean(flu), 0.20, tolerance = 0.25)
  expect_equal(mean(noro), 0.47, tolerance = 0.05)

  # Share of each year in its busiest eight weeks: what MEM's
  # seasonality test measures, and what a sinusoid cannot reach.
  peak_share <- function(x) {
    years <- format(dates, "%Y")
    mean(vapply(split(x, years), function(y) {
      weekly <- colSums(matrix(y[seq_len(364)], nrow = 7))
      max(stats::filter(c(weekly, weekly[1:7]), rep(1, 8), sides = 1), na.rm = TRUE) / sum(weekly)
    }, numeric(1)))
  }
  expect_gt(peak_share(flu), 0.40)
  expect_lt(peak_share(noro), 0.40)

  bad <- profiles[1, ]
  bad$shape <- "triangle"
  expect_error(episodic_synthetic_seasonal_mean(dates, bad), "Unknown synthetic season shape")
})

test_that("the denominators hand the caller's random stream back", {
  set.seed(99)
  expected <- runif(3)
  set.seed(99)
  invisible(episodic_synthetic_denominators(
    start_date = as.Date("2025-01-01"), end_date = as.Date("2025-01-31"), seed = 7
  ))
  expect_equal(runif(3), expected)
})
