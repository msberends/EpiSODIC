# The strategies the abstract figures compare, fixed before the results
# were read: EpiSODIC; the Improved Farrington method catchment-wide, the
# comparator to beat (data-raw/validation/HANDOVER.md, section 0.3); the
# established space-time scan; the other weekly-count methods
# catchment-wide as they are usually run (Shewhart, EARS C1, CUSUM); and
# the naive same-place rule at both settings. Every method at
# every lattice level is in comparators.csv, so a level chosen here does
# not hide another.
strategies <- data.frame(
  scenario = c(
    "main",
    "comparator_farrington_region",
    "comparator_scan",
    "comparator_ears_c1_region",
    "comparator_cusum_region",
    "comparator_shewhart_region",
    "comparator_same_place_14",
    "comparator_same_place_7"
  ),
  label = c(
    "EpiSODIC",
    "Improved Farrington",
    "Space-time scan",
    "EARS C1",
    "CUSUM",
    "Shewhart",
    "Same-place, 3 in 14 days",
    "Same-place, 3 in 7 days"
  ),
  stringsAsFactors = FALSE
)
