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
#> 62 sensitivity              reconciliation
#> 63 sensitivity detector_level_unreconciled
#> 65 sensitivity detector_level_unreconciled
#> 67 sensitivity detector_level_unreconciled
#> 69 sensitivity detector_level_unreconciled
#>                                                  group n_seeds    median
#> 1                                        all outbreaks       1 0.8333333
#> 2                           all outbreaks, recall only       1 0.8333333
#> 3               all outbreaks except functional checks       1 0.8000000
#> 4                                                  LTC       1        NA
#> 5                                                 PROP       1        NA
#> 6                                                   PS       1        NA
#> 7                                                 RARE       1        NA
#> 8                                                 WARD       1        NA
#> 9                                                 WAVE       1        NA
#> 10                                          farrington       1        NA
#> 11                                        rare_trigger       1        NA
#> 12                                          same_place       1 1.0000000
#> 62 without reconciliation: at least one true raw alarm       1 1.0000000
#> 63                              cusum: pathogen_region       1 0.3333333
#> 65                  rare_trigger: pathogen_institution       1 0.1666667
#> 67                    same_place: pathogen_institution       1 0.3333333
#> 69                           same_place: pathogen_ward       1 0.3333333
#>          q25       q75 numerator denominator  estimate      ci_low   ci_high
#> 1  0.8333333 0.8333333         5           6 0.8333333 0.358765421 0.9957893
#> 2  0.8333333 0.8333333         5           6 0.8333333 0.358765421 0.9957893
#> 3  0.8000000 0.8000000         4           5 0.8000000 0.283582064 0.9949492
#> 4         NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 5         NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 6         NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 7         NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 8         NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 9         NA        NA         0           1 0.0000000 0.000000000 0.9750000
#> 10        NA        NA         0           1 0.0000000 0.000000000 0.9750000
#> 11        NA        NA         1           1 1.0000000 0.025000000 1.0000000
#> 12 1.0000000 1.0000000         4           4 1.0000000 0.397635364 1.0000000
#> 62 1.0000000 1.0000000         6           6 1.0000000 0.540741874 1.0000000
#> 63 0.3333333 0.3333333         2           6 0.3333333 0.043271868 0.7772219
#> 65 0.1666667 0.1666667         1           6 0.1666667 0.004210745 0.6412346
#> 67 0.3333333 0.3333333         2           6 0.3333333 0.043271868 0.7772219
#> 69 0.3333333 0.3333333         2           6 0.3333333 0.043271868 0.7772219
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
#> 62 clopper-pearson proportion
#> 63 clopper-pearson proportion
#> 65 clopper-pearson proportion
#> 67 clopper-pearson proportion
#> 69 clopper-pearson proportion
# }
```
