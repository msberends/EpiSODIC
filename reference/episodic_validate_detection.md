# Measure Detection Against Known Truth

The dashboard's Performance screen measures this instance against its
own epidemiologists' verdicts. That is the right operational metric and
a circular one for a paper: it reports what the board thought of what
the system showed them, and an outbreak the detectors miss never becomes
a cluster for anyone to have an opinion about, so sensitivity cannot be
measured that way at all.

## Usage

``` r
episodic_validate_detection(
  seeds = 1,
  end_date = Sys.Date(),
  history_years = 1,
  evaluation_weeks = 4,
  warmup_weeks = 13,
  min_recall = 0.5,
  min_precision = 0.5,
  outbreaks = TRUE,
  outbreak_offsets = NULL,
  detectors = episodic_validation_detectors(),
  config = NULL,
  pathogen_config = NULL,
  pathogen_copies = 1L,
  run_interval_days = 7L,
  reporting_delay_days = 0,
  generated_outbreaks = 0L,
  baseline = list(),
  geography = "northern",
  quiet = TRUE
)

# S3 method for class 'episodic_validation'
print(x, ...)
```

## Arguments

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

- detectors:

  Which detectors to switch on, for a drop-one analysis. Any of
  `"farrington"`, `"mem"`, `"same_place"` and `"rare_trigger"`; the rest
  are switched off in the instance configuration this writes, so
  `config_hash` records which ran.

- config:

  Further instance configuration to write, as a nested list (e.g.
  `list(farrington = list(alpha = 0.01))`), merged over the shipped
  defaults and validated the same way an operator's file is. It may not
  set any detector's `enabled` key - that is what `detectors` is for,
  and two mechanisms for one setting is one too many.

- pathogen_config:

  Optional per-pathogen overrides: a data frame (or a path to a CSV)
  with a `pathogen` column and any subset of the columns from
  `inst/config/episodic_default_pathogen_config.csv`. Merged row-by-row
  over the shipped defaults the same way `EPISODIC_PATHOGEN_CONFIG` is.

- pathogen_copies:

  Passed to
  [`episodic_synthetic_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_cases.md):
  how many independent copies of the endemic pathogens to watch. Each
  copy inherits its original's per-pathogen configuration and
  `same_place` rule, so it is watched exactly as the original is. With
  `outbreaks = FALSE` this measures how the false-alarm burden grows
  with the number of pathogens an instance watches.

- run_interval_days:

  Days between runs: 7 (the default) replays one run a week, 1 replays a
  nightly schedule, on which the last complete week is tested again by
  every run until the next one completes.

- reporting_delay_days:

  The mean number of days from sampling until a result is in the
  laboratory's extract. Each case's delay is drawn from a Poisson
  distribution with this mean, independently of the cases themselves,
  and a run is handed only the cases whose result is in by its date. 0
  (the default) hands every run every case sampled on or before it. With
  a delay and a nightly `run_interval_days`, a week is retested as its
  late results arrive, which is what this measures.

- generated_outbreaks, baseline, geography:

  Passed to
  [`episodic_synthetic_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_cases.md):
  how many outbreaks to draw from the generative model that encodes no
  detector's trigger condition, the baseline's departures from a
  seasonal Poisson process, and the synthetic region. Generated
  outbreaks begin inside the evaluation window and at least four weeks
  before its last run.

- quiet:

  If `TRUE` (the default), the per-run progress
  [`episodic_run_cron()`](https://msberends.github.io/EpiSODIC/reference/episodic_run_cron.md)
  writes is suppressed; a replay is hundreds of lines of it. Warnings
  and errors are not suppressed.

- x:

  An `episodic_validation` object.

- ...:

  Ignored.

## Value

An `episodic_validation` object: a list of

- `outbreaks`:

  One row per (seed, seeded outbreak): whether it was detected, by which
  cluster and which detector, how much of it that cluster held, how late
  (three ways - see below), and how much of it was still to come at that
  moment.

- `clusters`:

  One row per (seed, cluster raised): its case-set precision, whether it
  counts as a true positive, its priority score, and which detectors
  fired on it.

- `runs`:

  One row per (seed, run): streams watched, the stream-weeks they stand
  for, the hypotheses Farrington tested and the false alarms that
  implied, clusters raised, and how many of those survived lattice
  suppression.

- `detections`:

  One row per (seed, run, raw detection): every detection every run
  reported, counted as an alarm of its own as it would be without
  reconciliation, lattice suppression or persistence across runs, with
  the seeded outbreak it is attributed to and whether it is a true alarm
  (at least `min_precision` of its cases from that outbreak). Detections
  do not depend on cluster state, so this unreconciled view comes from
  the same replay as the reconciled one.

- `stream_levels`:

  Streams watched per (seed, run, lattice level), the denominator for
  rates per level.

- `overlap`:

  Every (run, cluster, outbreak) that shared a case, which is the raw
  material both tables above are derived from.

- `truth`:

  What was injected: the outbreak table and the case-level membership,
  per seed. Kept with the result so the matching thresholds can be
  varied afterwards
  ([`episodic_validate_rethreshold()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_rethreshold.md))
  without replaying anything.

- `time_to_detection`:

  The Kaplan-Meier curve of days to detection over the outbreaks that
  began inside the evaluation window, with the ones nothing found kept
  in as right-censored observations rather than dropped.

- `summary`:

  The headline numbers, one row per metric and group.

- `meta`:

  The package version, the resolved `config_hash`, the thresholds, the
  seeds, and the denominators every figure rests on.

## Details

This measures the detectors against outbreaks that are known to be there
because they were put there. It generates synthetic history with
[`episodic_synthetic_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_cases.md),
replays it week by week through
[`episodic_run_cron()`](https://msberends.github.io/EpiSODIC/reference/episodic_run_cron.md)
against a throwaway database, and compares the clusters that came out
against the ground truth that went in.

## How a cluster is matched to an outbreak

On the cases themselves, in both directions, never on overlapping dates.
An endemic winter cluster spanning the same fortnight as a seeded
outbreak overlaps it perfectly in time and shares not one case with it.

- An **outbreak is detected** when some cluster's final membership holds
  at least `min_recall` of the outbreak's cases.

- A **cluster is a true positive** when at least `min_precision` of its
  own cases belong to one seeded outbreak. Anything else is a false
  alarm.

Both thresholds are arguments because both are choices, and a result
that only holds at one particular pair of values is not a result. Sweep
them and see
([`episodic_validate_rethreshold()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_rethreshold.md)
does it without replaying anything; `data-raw/validation/` does it over
a grid).

## Three delays, not one

The day something first appeared on the board that turned out to be this
outbreak (`delay_from_open`), the day what was on the board was mostly
this outbreak (`delay_from_first`), and the day it held most of the
whole outbreak, cases still to come included, are three different
claims. They can be days apart. All three are reported, because picking
one and calling it "the delay" would be choosing a number rather than
measuring one.

## Why it replays week by week

A single run over the whole history says nothing about timeliness: it
sees the outbreak's last case at the same moment as its first. So the
replay steps `run_date` forward one week at a time and hands each run
only the cases sampled on or before that date - what a laboratory
extract taken that day would actually have contained.

Two consequences worth knowing before reading any number out of this.
Farrington needs `(farrington$b + 1) * 52` weeks of history and MEM
needs two seasons, so an evaluation window that starts before the
baseline requirement is met measures the warm-up rather than the method:
keep `history_years` at 4 or more if the statistical detectors are meant
to be running. And all six seeded outbreaks are anchored to the end of
the generated window unless `outbreak_offsets` disperses them, so a
prospective evaluation wants them dispersed.

## Cost

Every run refits Farrington for every eligible stream, so the cost is
roughly (seeds x weeks) full detection runs. The defaults are
deliberately small - one seed, a short window, a single year of
history - so this returns in seconds and can be run from an example.
They are a demonstration of the machinery, not a study: at one year of
history the statistical detectors have no baseline to fit against and
report nothing, and one seed is one realisation. The study lives in
`data-raw/validation/`, is measured in minutes to hours, and is not run
by the test suite, by `R CMD check`, or by anything a user installs.

## Running replicates in parallel

Seeds are independent replicates, each with its own database. With
`future.apply` installed they are mapped over whatever
[`future::plan()`](https://future.futureverse.org/reference/plan.html)
is set, so `future::plan("multicore", workers = 8)` replays eight seeds
at once. The result is identical to a sequential run. The default plan
is sequential. Under
[`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html)
use a forking plan: workers that start a fresh R session would load an
installed EpiSODIC instead, and that is an error rather than a result.
Replicates measured separately combine with
[`episodic_validate_combine()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_combine.md).

## See also

[`episodic_synthetic_ground_truth()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_ground_truth.md)
for what is being measured against, and
[`episodic_run_cron()`](https://msberends.github.io/EpiSODIC/reference/episodic_run_cron.md)
for the detection run this replays.

## Examples

``` r
# \donttest{
result <- episodic_validate_detection()
result$summary[result$summary$metric == "sensitivity", ]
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
