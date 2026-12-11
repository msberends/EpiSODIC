# Re-Match a Validation Result at Different Thresholds

`min_recall` and `min_precision` are choices, and a result that only
holds at one particular pair of them is not a result. This applies a
different pair to a replay that has already been run, so a sweep costs
arithmetic rather than another few hours of detection.

## Usage

``` r
episodic_validate_rethreshold(
  result,
  min_recall = result$meta$min_recall,
  min_precision = result$meta$min_precision
)
```

## Arguments

- result:

  An `episodic_validation` object, from
  [`episodic_validate_detection()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_detection.md)
  or
  [`episodic_validate_comparator()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_comparator.md).

- min_recall, min_precision:

  The thresholds to apply instead.

## Value

An `episodic_validation` object of the same shape, with
`meta$min_recall` and `meta$min_precision` updated and
`meta$rethresholded_from` recording what it was re-matched from.

## Details

It re-derives everything the thresholds touch and nothing else: which
outbreaks count as detected, when, how badly they fragmented, and which
clusters count as true positives. The clusters that were raised, the
runs that raised them and the cases they held are what they were - those
are measurements, and no threshold changes them.

## See also

[`episodic_validate_detection()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_detection.md)

## Examples

``` r
# \donttest{
result <- episodic_validate_detection()
strict <- episodic_validate_rethreshold(result, min_recall = 0.8)
strict$summary[strict$summary$metric == "sensitivity", ]
#>         metric                  group_type
#> 1  sensitivity                     overall
#> 2  sensitivity                     overall
#> 3  sensitivity                     overall
#> 4  sensitivity              outbreak_shape
#> 5  sensitivity              outbreak_shape
#> 6  sensitivity              outbreak_shape
#> 7  sensitivity              outbreak_shape
#> 8  sensitivity              outbreak_shape
#> 9  sensitivity              outbreak_shape
#> 10 sensitivity              design_channel
#> 11 sensitivity              design_channel
#> 12 sensitivity              design_channel
#> 63 sensitivity              reconciliation
#> 64 sensitivity detector_level_unreconciled
#> 66 sensitivity detector_level_unreconciled
#> 68 sensitivity detector_level_unreconciled
#> 70 sensitivity detector_level_unreconciled
#>                                                  group n_seeds    median
#> 1                                        all outbreaks       1 1.0000000
#> 2                           all outbreaks, recall only       1 1.0000000
#> 3               all outbreaks except functional checks       1 1.0000000
#> 4                                                  LTC       1        NA
#> 5                                                 PROP       1        NA
#> 6                                                   PS       1        NA
#> 7                                                 RARE       1        NA
#> 8                                                 WARD       1        NA
#> 9                                                 WAVE       1        NA
#> 10                                          farrington       1        NA
#> 11                                        rare_trigger       1        NA
#> 12                                          same_place       1 1.0000000
#> 63 without reconciliation: at least one true raw alarm       1 1.0000000
#> 64                              cusum: pathogen_region       1 0.1666667
#> 66                  rare_trigger: pathogen_institution       1 0.1666667
#> 68                    same_place: pathogen_institution       1 0.3333333
#> 70                           same_place: pathogen_ward       1 0.3333333
#>          q25       q75 numerator denominator  estimate      ci_low   ci_high
#> 1  1.0000000 1.0000000         6           6 1.0000000 0.540741874 1.0000000
#> 2  1.0000000 1.0000000         6           6 1.0000000 0.540741874 1.0000000
#> 3  1.0000000 1.0000000         5           5 1.0000000 0.478176250 1.0000000
#> 4         NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 5         NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 6         NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 7         NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 8         NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 9         NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 10        NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 11        NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 12 1.0000000 1.0000000         4           4 1.0000000 0.397635364 1.0000000
#> 63 1.0000000 1.0000000         6           6 1.0000000 0.540741874 1.0000000
#> 64 0.1666667 0.1666667         1           6 0.1666667 0.004210745 0.6412346
#> 66 0.1666667 0.1666667         1           6 0.1666667 0.004210745 0.6412346
#> 68 0.3333333 0.3333333         2           6 0.3333333 0.043271868 0.7772219
#> 70 0.3333333 0.3333333         2           6 0.3333333 0.043271868 0.7772219
#>           interval       unit
#> 1  clopper-pearson proportion
#> 2  clopper-pearson proportion
#> 3  clopper-pearson proportion
#> 4  clopper-pearson proportion
#> 5  clopper-pearson proportion
#> 6  clopper-pearson proportion
#> 7  clopper-pearson proportion
#> 8  clopper-pearson proportion
#> 9  clopper-pearson proportion
#> 10 clopper-pearson proportion
#> 11 clopper-pearson proportion
#> 12 clopper-pearson proportion
#> 63 clopper-pearson proportion
#> 64 clopper-pearson proportion
#> 66 clopper-pearson proportion
#> 68 clopper-pearson proportion
#> 70 clopper-pearson proportion
# }
```
