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

# Simulated cases as a laboratory would deliver them: at the volume of the
# synthetic region, without the column that says which belong to an
# outbreak. What was put in them is still in their ground truth.
episodic_test_cases <- function(start_date, end_date, seed = 1, n_outbreaks = 4, ...) {
  cases <- episodic_simulate_cases(
    n_rows = NULL, n_outbreaks = n_outbreaks,
    start_date = start_date, end_date = end_date, seed = seed, ...
  )
  cases$outbreak_id <- NULL
  cases
}
