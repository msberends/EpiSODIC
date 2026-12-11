# Measure Other Detection Methods Against the Same Known Truth

A sensitivity of 0.8 and one false alarm per two thousand stream-weeks
mean very little on their own. They mean a great deal next to what
established methods get on the same data. This runs such a method over
exactly the same generated history, week by week, and reports it through
the same matching and the same metrics as
[`episodic_validate_detection()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_detection.md),
so the two sit in one table.

## Usage

``` r
episodic_validate_comparator(
  method = c("same_place", "shewhart", "ears_c1", "ears_c2", "ears_c3", "cusum",
    "farrington", "scan"),
  level = NULL,
  seeds = 1,
  end_date = Sys.Date(),
  history_years = 1,
  evaluation_weeks = 4,
  warmup_weeks = 13,
  min_recall = 0.5,
  min_precision = 0.5,
  outbreaks = TRUE,
  outbreak_offsets = NULL,
  generated_outbreaks = 0L,
  baseline = list(),
  geography = "northern",
  n_cases = 3,
  k_days = 7,
  case_free_days = 14,
  baseline_weeks = 52,
  sd_multiplier = 2,
  alpha = NULL,
  cusum_k = 1.04,
  cusum_h = 2.26,
  farrington_b = 3,
  scan_weeks = 52,
  scan_mcsim = 999,
  quiet = TRUE
)
```

## Arguments

- method:

  Which method to run.

- level:

  The lattice level a weekly-count method watches: `"region"`, `"area"`,
  `"institution"` or `"ward"`. `NULL` (the default) is `"region"` for
  those; `"same_place"` and `"scan"` have a spatial unit of their own
  and take no level.

- seeds:

  RNG seeds to replicate over. Seeds are the replicates: one realisation
  of a stochastic generator is an anecdote, so the summary reports
  medians and interquartile ranges across them.

- end_date:

  The last day of generated history, and the last run the replay makes.
  Defaults to today, which means two runs on different days are not
  comparable; pin it for anything whose numbers are going to be quoted.

- history_years:

  Years of endemic history before the evaluation window, for the
  detectors to build a baseline from.

- evaluation_weeks:

  Weekly runs to replay.

- warmup_weeks:

  Weekly runs made before the evaluation window and not scored.
  Surveillance runs continuously, and a replay that starts cold
  evaluates every detector's whole lookback in its first run, raising at
  once what would have been raised, and dealt with, over the weeks
  before. The default, 13 weeks, covers the longest lookback the shipped
  configuration uses (90 days). A cluster opened during the warm-up is
  not counted as an alarm (`episodic_validation_cluster_rows()`); no
  seeded or generated outbreak begins in it. Weekly whatever
  `run_interval_days` is: the warm-up exists to bring the state up to
  date, not to be measured. The generated history is the same whatever
  the warm-up.

- min_recall, min_precision:

  The matching thresholds described above.

- outbreaks, outbreak_offsets:

  Passed to
  [`episodic_synthetic_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_cases.md).
  `outbreaks = FALSE` generates history with nothing seeded in it, which
  is the negative control: every alarm raised on it is a false one.

- generated_outbreaks, baseline, geography:

  Passed to
  [`episodic_synthetic_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_cases.md):
  how many outbreaks to draw from the generative model that encodes no
  detector's trigger condition, the baseline's departures from a
  seasonal Poisson process, and the synthetic region. Generated
  outbreaks begin inside the evaluation window and at least four weeks
  before its last run.

- n_cases, k_days, case_free_days:

  The `"same_place"` rule's parameters: how many cases, within how many
  days, and how long a quiet gap ends one alarm and starts the next.

- baseline_weeks, sd_multiplier:

  The `"shewhart"` rule's parameters; `baseline_weeks` is also the
  `"cusum"` reference period.

- alpha:

  The significance level of `"ears_*"`, `"farrington"` and `"scan"`,
  `NULL` for each method's default.

- cusum_k, cusum_h:

  The `"cusum"` reference value and decision boundary, `surveillance`'s
  defaults.

- farrington_b:

  Years of history the `"farrington"` method's baseline reaches back.
  Noufaily and colleagues used five; the default of three fits inside a
  four-year generated history with the warm-up before the evaluation
  window.

- scan_weeks, scan_mcsim:

  The `"scan"` window and number of Monte Carlo replicates. The smallest
  p-value `scan_mcsim` replicates can give is 1 / (`scan_mcsim` + 1), so
  it must leave room below `alpha`.

- quiet:

  If `TRUE` (the default), the per-run progress
  [`episodic_run_cron()`](https://msberends.github.io/EpiSODIC/reference/episodic_run_cron.md)
  writes is suppressed; a replay is hundreds of lines of it. Warnings
  and errors are not suppressed.

## Value

An `episodic_validation` object, in the same shape
[`episodic_validate_detection()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_detection.md)
returns, with `meta$method` and `meta$level` naming the method and
`meta$config_hash` absent - a method outside EpiSODIC has no
configuration to hash.

## Methods

- `"same_place"`:

  Any `n_cases` cases of one pathogen at one place within `k_days`. A
  place is a ward inside a hospital and the institution itself
  everywhere else, which is what `episodic_detect_same_place()` watches.
  Cases at one place more than `case_free_days` apart belong to separate
  alarms.

- `"shewhart"`:

  A control limit on weekly counts: the count in the week just completed
  against the mean plus `sd_multiplier` standard deviations of the
  `baseline_weeks` weeks before it.

- `"ears_c1"`, `"ears_c2"`, `"ears_c3"`:

  The CDC's Early Aberration Reporting System on weekly counts, as
  [`surveillance::earsC()`](https://rdrr.io/pkg/surveillance/man/earsC.html)
  computes it: a baseline of the seven weeks before the week tested
  (C1), or the seven before a two-week guard band (C2), and C3 summing
  the C2 statistics of the week tested and the two before it. `alpha` is
  the one-sided level, by default `surveillance`'s own: 0.001 for C1 and
  C2, 0.025 for C3.

- `"cusum"`:

  A cumulative sum of standardised weekly counts, as
  [`surveillance::cusum()`](https://rdrr.io/pkg/surveillance/man/wrap.algo.html)
  computes it with its default `"standard"` transformation: the
  reference mean is the mean of the `baseline_weeks` weeks before the
  replay's first run (the first warm-up run, if there is a warm-up), the
  sum runs from that week with reference value `cusum_k`, and the method
  alarms while it is at or above `cusum_h`. A series with no case in its
  reference weeks has no Poisson mean to standardise against and is not
  tested.

- `"farrington"`:

  The improved Farrington method (Noufaily and colleagues, 2013) as
  [`surveillance::farringtonFlexible()`](https://rdrr.io/pkg/surveillance/man/farringtonFlexible.html)
  computes it, with the settings that paper recommends and the package's
  own example of it uses: ten seasonal periods per year, a window of
  `w = 3` weeks either side of the week in each of the `farrington_b`
  years before, the 26 most recent weeks left out of the fit,
  reweighting of past outbreaks above 2.58, the trend always kept, and a
  negative binomial threshold (`"nbPlugin"`) at level `alpha` (by
  default 0.05). No alarm with fewer than five cases in the last four
  weeks, the method's own rule. EpiSODIC's Farrington detector adds an
  eligibility gate and an effect-size floor to the original method; this
  is the method without either, as it is published and commonly run. A
  week with fewer than `farrington_b` years and `w` weeks of history
  before it, or a series the model cannot be fitted to, is not tested.

- `"scan"`:

  The prospective space-time permutation scan statistic (Kulldorff and
  colleagues, 2005), the established method for a geographic lattice, as
  [`scanstatistics::scan_permutation()`](https://rdrr.io/pkg/scanstatistics/man/scan_permutation.html)
  computes it. Each run scans each pathogen's last `scan_weeks` weeks
  for the most likely cluster ending in the week just completed, over
  zones of the lattice's own nesting: every place on its own, and every
  hospital's wards together, since the synthetic region has no
  coordinates. It alarms when the cluster's Monte Carlo p-value, its
  rank among `scan_mcsim` permuted replicates, is at most `alpha` (by
  default 1/52: a recurrence interval of one year per pathogen tested
  weekly). The Monte Carlo p-value is exact for any data; the Gumbel
  approximation, which resolves smaller p-values from fewer replicates,
  cannot be fitted when the replicates' scores are degenerate, as they
  are for a pathogen with few cases. At the default 999 replicates (as
  in SaTScan) the p-value moves in steps of 0.001, fine enough for an
  `alpha` of 1/52. Needs the `scanstatistics` package.

The weekly-count methods watch one series per pathogen at the lattice
level `level` names: the whole catchment (`"region"`, the default), each
postcode area (`"area"`), each institution (`"institution"`) or each
hospital ward (`"ward"`). A method run only catchment-wide would lose to
the lattice merely by watching one series per pathogen, so each can be
run at every level. Consecutive alarming weeks of one series are one
alarm, not one each.

None of them reconciles, scores, suppresses or ages anything: an alarm,
once raised, stays on the board holding the cases it held, which is what
a cluster does. Each run's own alarms are also kept as raw detections,
so they can be read the way EpiSODIC's unreconciled detections are.
Their false-alarm denominator is their own - places, series or pathogens
watched - and not EpiSODIC's stream count, so read `denominator` before
comparing two rates.

## See also

[`episodic_validate_detection()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_detection.md)

## Examples

``` r
# \donttest{
naive <- episodic_validate_comparator()
naive$summary[naive$summary$metric == "sensitivity", ]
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
#> 52 sensitivity              reconciliation
#> 53 sensitivity detector_level_unreconciled
#>                                                  group n_seeds    median
#> 1                                        all outbreaks       1 0.3333333
#> 2                           all outbreaks, recall only       1 0.3333333
#> 3               all outbreaks except functional checks       1 0.4000000
#> 4                                                  LTC       1        NA
#> 5                                                 PROP       1        NA
#> 6                                                   PS       1        NA
#> 7                                                 RARE       1        NA
#> 8                                                 WARD       1        NA
#> 9                                                 WAVE       1        NA
#> 10                                          farrington       1        NA
#> 11                                        rare_trigger       1        NA
#> 12                                          same_place       1 0.5000000
#> 52 without reconciliation: at least one true raw alarm       1 0.5000000
#> 53                                   same_place: place       1 0.5000000
#>          q25       q75 numerator denominator  estimate     ci_low   ci_high
#> 1  0.3333333 0.3333333         2           6 0.3333333 0.04327187 0.7772219
#> 2  0.3333333 0.3333333         2           6 0.3333333 0.04327187 0.7772219
#> 3  0.4000000 0.4000000         2           5 0.4000000 0.05274495 0.8533672
#> 4         NA        NA         1           1 1.0000000 0.02500000 1.0000000
#> 5         NA        NA         0           1 0.0000000 0.00000000 0.9750000
#> 6         NA        NA         1           1 1.0000000 0.02500000 1.0000000
#> 7         NA        NA         0           1 0.0000000 0.00000000 0.9750000
#> 8         NA        NA         0           1 0.0000000 0.00000000 0.9750000
#> 9         NA        NA         0           1 0.0000000 0.00000000 0.9750000
#> 10        NA        NA         0           1 0.0000000 0.00000000 0.9750000
#> 11        NA        NA         0           1 0.0000000 0.00000000 0.9750000
#> 12 0.5000000 0.5000000         2           4 0.5000000 0.06758599 0.9324140
#> 52 0.5000000 0.5000000         3           6 0.5000000 0.11811725 0.8818828
#> 53 0.5000000 0.5000000         3           6 0.5000000 0.11811725 0.8818828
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
#> 52 clopper-pearson proportion
#> 53 clopper-pearson proportion
# }
```
