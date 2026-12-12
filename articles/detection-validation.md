# Measuring detection against known truth

The dashboard’s Performance screen reports how your board’s own verdicts
fell out: of the clusters EpiSODIC put in front of them, how many were
judged real, and how long each took to assess. That is the right
question to ask of a running instance, and the wrong one to answer a
different question with. It is circular - it reports what the board
thought of what the system showed them - and sensitivity cannot be got
out of it at all, because an outbreak the detectors miss never becomes a
cluster for anybody to have an opinion about.

[`episodic_validate_detection()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_detection.md)
answers the other question. It measures the detectors against outbreaks
that are known to be there because they were put there.

## What it does

``` r

library(EpiSODIC)

result <- episodic_validate_detection()
result
```

Four things happen inside that call.

**It generates history.**
[`episodic_synthetic_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_cases.md)
produces years of endemic laboratory data for a fictional region and
injects outbreaks into it. By default these are six reference shapes,
each written for a different detection channel: a single case of an
always-notable pathogen, a three-case ward cluster, a nursing-home
outbreak, a tight point source, a propagated outbreak over four
generations, and a regional wave deliberately spread so thin that no
single place ever sees enough of it for a rule to notice. With
`generated_outbreaks` it instead draws outbreaks from a generative model
that encodes no detector’s trigger condition (see below).

**It replays that history one week at a time.** Each run gets only the
cases sampled on or before its own date - what a laboratory extract
taken that day would actually have contained. A single run over the
whole history would see an outbreak’s last case at the same moment as
its first, which says nothing at all about timeliness.

**It matches on case sets, in both directions.** Not on overlapping
dates: an endemic winter cluster spans the same fortnight as a seeded
outbreak and shares not one case with it.

**It reports what it found**, with the denominators and the intervals
that belong to each number.

## The ground truth is data

``` r

cases <- episodic_synthetic_cases(
  start_date = as.Date("2025-01-01"), end_date = as.Date("2025-12-31")
)
truth <- episodic_synthetic_ground_truth(cases)

truth$outbreaks[, c("outbreak_id", "pathogen", "n_cases", "first_day")]
head(truth$cases)
```

Every injected case also carries a `PT-OUTBREAK-*` patient key, and it
is tempting to recover membership by matching on it. Do not. That
couples whatever is doing the matching to a naming convention nobody has
undertaken to keep, and it fails quietly - as a smaller set of outbreak
cases, not as an error - the first time the convention changes.

## Outbreaks that were not written for a detector

Six shapes each built for one detector measure, in part, their own
design: a rule that alarms on any single case of an organism will detect
the single case of it it was handed. So the generator can also draw
outbreaks whose every parameter comes from a distribution that knows
nothing of any detector: 2 to 60 cases over 3 to 84 days, at 1 to 20
places in hospital, long-term care or the community, of any endemic
pathogen, with an epidemic curve of random shape. The ranges run
deliberately below and well past every rule’s threshold, and the ground
truth describes each outbreak along each of those axes, plus its excess
over the endemic cases expected over the same days, so sensitivity can
be read as a curve rather than a ceiling:

``` r

seeded <- episodic_validate_detection(
  outbreaks = FALSE, generated_outbreaks = 6
)
size <- cut(seeded$outbreaks$n_cases, c(2, 3, 5, 10, 20, 61), right = FALSE)
tapply(seeded$outbreaks$detected, size, mean)
```

The reference shapes remain as reference points, reported shape by
shape. The single meningococcal case is a functional check of
`rare_trigger`, not a sensitivity estimate, and the summary gives every
pooled sensitivity without it as well
(`"all outbreaks except functional checks"`).

## What the synthetic data shares with the detectors

Stated, because a detector measured on data built the way it expects
measures partly that. The default baseline draws Poisson counts around a
season that repeats smoothly from year to year, which is close to
Farrington’s quasi-Poisson comparison with the same weeks of earlier
years, and gives influenza and RSV one winter wave a year, which is the
single epidemic per season the Moving Epidemic Method fits. `baseline`
breaks those assumptions one at a time: overdispersed counts, a yearly
trend, holiday dips, and a second winter wave; `reporting_delay_days`
holds results back from the extract. And `geography = "metropolitan"`
generates a second region of a different structure (three large
hospitals, forty-five care homes, twelve municipalities dominated by one
city, about ten postcode areas instead of thirty), so a result measured
in one region can be checked in another rather than assumed to carry
over.

## The two matching rules

An **outbreak is detected** when some cluster’s final membership holds
at least `min_recall` of its cases and at least `min_precision` of that
cluster’s own cases belong to it. A **cluster is a true positive** when
at least `min_precision` of *its own* cases are excess: cases of seeded
outbreaks, whichever. Outbreaks of one pathogen may overlap in time, as
two care homes have norovirus in the same January weeks, and an area or
a region whose cases are mostly two or three of them is a correct signal
at its own level: in the dashboard, two outbreaks and one epidemic,
linked. Finding each of those outbreaks still takes a cluster that is
mostly that one. Both default to 0.5 and both are on case sets, never on
overlapping dates. A dossier that is one part outbreak to five parts
background is a false alarm, and the same dossier cannot also be the
detection of that outbreak: counting it so would be flattering rather
than measuring. The answer on recall alone is kept beside it
(`detected_recall_only`, and the summary group
`"all outbreaks, recall only"`), to be quoted next to the headline and
never instead of it. Wherever a result is quoted, the rule it was
matched by is quoted with it.

An outbreak is whatever is more than expected for its time and place.
MEM is not an outbreak detector: it says when a season has started,
which is expected. A cluster raised by MEM alone is therefore a **season
signal**, counted in a group of its own (`"season_signals"`) and neither
a false alarm nor a detection of an outbreak; a cluster an outbreak
detector also raised is judged like any other.

Both are choices, and a result that only holds at one particular pair of
values is not a result.
[`episodic_validate_rethreshold()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_rethreshold.md)
re-matches a replay that has already been run, so sweeping them costs
arithmetic rather than another few hours of detection:

``` r

strict <- episodic_validate_rethreshold(
  result,
  min_recall = 0.8, min_precision = 0.8
)
strict$summary[strict$summary$metric == "sensitivity", ]
```

## What it reports, and how to read it

`result$summary` is one row per (metric, group). Proportions -
sensitivity, PPV - carry a numerator, a denominator and an exact
binomial (Clopper-Pearson) interval, chosen over the Wilson interval
because its coverage is at least nominal at every proportion: these are
numbers read as evidence by people who did not run the study, and an
interval that cannot overstate precision is worth its width. False
alarms are a **rate** per 1,000 stream-weeks, with the stream-weeks
stated in `denominator` and an exact Poisson interval: a count of false
alarms without its denominator is uninterpretable, and here the
denominator is large and moves with the configuration.

False alarms per 1,000 stream-weeks are the burden measure to quote. PPV
depends on how many true outbreaks a history holds, which the generator
sets, so it does not transfer to a laboratory with a different outbreak
frequency; it is reported only beside the seeding density that produced
it (`result$meta$outbreaks_per_history`).

Percentages are printed at the precision their denominator supports: a
proportion out of `n` moves in steps of 100 / `n` percentage points, so
a whole percentage needs `n` of at least 20 and one decimal at least
200. At that precision an exact upper bound of 99.98 per cent prints as
100, which is rounding, not a claim of perfect sensitivity.

``` r

result$summary[result$summary$metric == "false_alarms", ]
result$meta$n_stream_weeks
```

Two conventions run through all of it.

**A metric with no denominator is `NA`, never 0.** A history with
nothing injected has no sensitivity; that is not a sensitivity of zero,
and averaging it as one would be a mistake.

**An outbreak nothing found is censored, not dropped.** A median delay
computed over the outbreaks that were detected is biased downward, and
the bias is worst exactly where the method is weakest, because the
shapes it misses are the slow ones. So the summary carries a
Kaplan-Meier median that keeps the misses in as right-censored
observations, and the share never detected beside the plain median.
Quote them together, or quote the censored one; never the plain median
alone.

``` r

result$time_to_detection
result$summary[result$summary$metric == "time_to_detection_km_median", ]
```

`time_to_detection` is that curve: `time` in days, `survival` the share
still undetected, and `n_risk` falling as outbreaks are found and as the
ones that never were drop out of the risk set.

## Comparators, and a control

Sensitivity and false-alarm figures mean little in isolation.
[`episodic_validate_comparator()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_comparator.md)
runs other methods over exactly the same data, through exactly the same
metrics: a naive same-place rule, a Shewhart control limit, the CDC’s
EARS C1 to C3, a CUSUM and the improved Farrington method (Noufaily and
colleagues, 2013) as `surveillance` computes them, and the prospective
space-time permutation scan statistic (`scanstatistics`). Each replay is
preceded by 13 weekly warm-up runs (`warmup_weeks`) that are not scored,
so no method is charged for starting cold. The weekly-count methods run
at any lattice level, so none loses merely by watching one series per
pathogen:

``` r

naive <- episodic_validate_comparator(method = "same_place")
ears_by_ward <- episodic_validate_comparator(method = "ears_c1", level = "ward")
scan <- episodic_validate_comparator(method = "scan")
```

The scan’s zones are the lattice’s own nesting - each place, and each
hospital’s wards together - because the synthetic region has no
coordinates. That is a stated limitation of the comparison: a scan with
true geographic zones would search a different set of candidate
clusters.

And a negative control - the same endemic history with nothing seeded in
it - is the only clean specificity measurement available, because on
seeded data every “false” alarm might be a real cluster the generator
produced by chance:

``` r

control <- episodic_validate_detection(outbreaks = FALSE)
control$summary[control$summary$metric == "alarms", ]
```

## Which detector earns its place

Which detector fired first answers “who got there first”, not “what does
each channel add”: two detectors may both find an outbreak, and the
loser looks worthless until you remove the winner. So the question is
asked by removing them, one at a time:

``` r

without_mem <- episodic_validate_detection(
  detectors = c("farrington", "same_place", "rare_trigger")
)
```

`config$<detector>$enabled` is what that sets, and it is part of
`config_hash`, so two runs over the same data with different detectors
switched on can never come out looking identical.

## What reconciliation adds

Reconciliation is the part of EpiSODIC an aberration detector on its own
lacks: it turns every run’s detections, on every stream of the lattice,
into one persistent cluster per outbreak. The comparison that supports
“one outbreak, one cluster” is the same replay with it and without it.
Detections do not depend on cluster state, so every result keeps every
run’s raw detections (`result$detections`) and reads the replay both
ways at no extra cost:

``` r

result$summary[result$summary$group_type == "reconciliation", ]
```

Without reconciliation, every raw detection of every run is an alarm:
alarms per seeded outbreak and false alarms per run show what
reconciliation, lattice suppression and persistence across runs take off
the board. The same table, grouped by detector and lattice level
(`"detector_level_unreconciled"`), is each detector alone, before the
lattice and reconciliation have done anything with its output - Improved
Farrington per level among them.

## What the study found

The study of version 0.28.0 (`config_hash` 0e7407be44) replays 34
generated histories over 884 weekly runs, for EpiSODIC and for every
comparator alike. Its main analysis is over the 185 outbreaks of 3 or
more cases; the outbreaks of 2 cases are reported in the study’s
supplementary table (`table_results_2plus_<version>`). The strategies
below were fixed before its results were read; every method at every
lattice level is in the study’s `comparators.csv`.

EpiSODIC found 164 of the 185 outbreaks (88.6%, 95% CI 83.2% to 92.8%),
more than each of the seven comparators (paired exact test on the same
outbreaks, Holm-adjusted, p \< 0.001 against the closest), and the most
on recall alone as well (167). It did so at a precision of 83% (77% to
88%) and 4.0 false alarms per 100 weekly runs: 35 over 884 runs, about 2
a year for the whole region, every pathogen and every place watched
included. Improved Farrington at region, the comparator to beat, found
128 (69.2%), at a precision of 40% and 23.3 false alarms per 100 runs.

Overall, the highest F2, which weighs finding an outbreak twice as
heavily as precision because a missed outbreak costs infection
prevention more than a false alarm, is EpiSODIC’s (0.87, against 0.67
for the next). Weighed equally (F1) the highest is EpiSODIC’s (0.86),
and with precision weighed twice as heavily (F0.5), that of Same-place,
3 in 7 days (0.839, against EpiSODIC’s 0.837).

Where a comparator leads on a single measure, that lead has its price in
outbreaks found. Same-place, 3 in 7 days has the highest precision (97%,
against EpiSODIC’s 83%, p \< 0.001) and the fewest false alarms (0.6 per
100 runs, against EpiSODIC’s 4.0), so what it raises is nearly always
real; but Same-place, 3 in 7 days misses 45% of the outbreaks, against
EpiSODIC’s 11%, and finds 63 fewer of them. Against every statistical
method, EpiSODIC’s precision is at least 1.7 times as high and its false
alarms at most 28% of theirs.

On time, the Kaplan-Meier median from the first case to detection is 7
days for EpiSODIC, the same as for Improved Farrington and Space-time
scan, and shorter than for Shewhart, Same-place, 3 in 14 days and
Same-place, 3 in 7 days. Within 14 days of the first case EpiSODIC had
found 81% of the outbreaks, more than any comparator; the difference in
time to detection is significant against every comparator (log-rank,
Holm-adjusted) except Space-time scan (p = 0.148), whose 72% within 14
days is the closest.

| Strategy | Watches | Found | Recall only | Precision | False alarms per 100 runs | F2 | F1 | F0.5 | Median days to detection |
|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|
| EpiSODIC | All levels, ward to region | 164 (88.6%) | 167 | 83% | 4.0 | 0.87 | 0.86 | 0.84 | 7 |
| Space-time scan | Places and their wards | 137 (74.1%) | 138 | 48% | 19.3 | 0.67 | 0.58 | 0.52 | 7 |
| Same-place, 3 in 14 days | Each place | 108 (58.4%) | 108 | 90% | 2.0 | 0.63 | 0.71 | 0.81 | 9 |
| Improved Farrington | Region | 128 (69.2%) | 146 | 40% | 23.3 | 0.60 | 0.51 | 0.43 | 7 |
| Same-place, 3 in 7 days | Each place | 101 (54.6%) | 101 | 97% | 0.6 | 0.60 | 0.70 | 0.84 | 9 |
| Shewhart | Region | 108 (58.4%) | 123 | 31% | 29.8 | 0.50 | 0.41 | 0.35 | 8 |
| EARS C1 | Region | 80 (43.2%) | 85 | 38% | 20.1 | 0.42 | 0.40 | 0.39 | not reached |
| CUSUM | Region | 57 (30.8%) | 161 | 33% | 14.3 | 0.31 | 0.32 | 0.33 | not reached |

Three rules carry these numbers, and each has an alternative reported
beside it rather than in its place.

- **Matching.** An outbreak is found when one cluster holds at least
  half of it and is itself at least half that outbreak. On recall alone
  (at least half of the outbreak, whatever else the cluster holds) the
  count is higher for most strategies, and is the column beside it in
  the table.
- **Timing.** An outbreak is detected at the first run at which any
  cluster on the board, as it stood that day, met the matching rule.
  From the first case, that took a median of 6 days for EpiSODIC’s
  detected outbreaks; timed by the matched cluster’s own opening
  instead, 7.2 days. The Kaplan-Meier median in the table keeps the
  outbreaks never found in, as censored.
- **Precision.** Each outbreak is counted once: the outbreaks reached
  over those plus the false alarms, so a strategy is not rewarded for
  raising one outbreak as several dossiers. Counted per cluster,
  EpiSODIC’s precision is 91%. A cluster raised by MEM alone is a season
  signal, neither a detection nor a false alarm, and MEM’s season does
  not hold back Farrington or CUSUM in the shipped configuration
  (`mem.in_season_expectation: none`).

## What this does not measure

Everything above is measured on synthetic data. The generated outbreaks
encode no detector’s trigger, but the generator and the detectors were
still developed side by side, and the default background is cleaner than
any real laboratory feed: no changes in testing policy, no coding
changes, and every result in the extract on the day it was sampled. The
alternative baselines break one assumption at a time, never all of them
together as a real feed does. Two synthetic regions are not every
region: a result that holds in both says it does not depend on one
region’s structure, not that it holds in a real catchment. A good result
here shows that the machinery works as intended; it does not show how
EpiSODIC performs in a real catchment.

A retrospective evaluation against documented outbreaks in real
laboratory data, measuring sensitivity, timeliness and false alarms the
same way, has not yet been done.

The board’s own verdicts (the Performance screen) do not fill this gap.
They measure PPV only, only over clusters someone assessed, and never
sensitivity
([`vignette("tuning-detection")`](https://msberends.github.io/EpiSODIC/articles/tuning-detection.md),
“Against your own board’s verdicts”).

## Where the real numbers live

The defaults above are deliberately small - one seed, a short window, a
single year of history - so that this returns in seconds and can be run
from an example. They are a demonstration of the machinery and not a
study: at one year of history the statistical detectors have no baseline
to fit against, and one seed is one realisation.

The study itself is `data-raw/validation/run_study.R`: thirty-four seeds
of six generated outbreaks by twenty-six weekly runs, four years of
history, the reference shapes, a negative control, a drop-one analysis
for each of the five detectors, the reconciliation ablation, every
comparator at every lattice level, seeding density at half and double,
the alternative baselines, the second region, and an operating-point
sweep. It takes hours on one core and minutes over many (it runs every
replicate in a pool of forked workers), it writes its results to
`data-raw/validation/results/` as CSV with the package version and
`config_hash` on every row, and it ships with nothing but the few
numbers quoted above (`data-raw/validation/headline.R` writes them to
`vignettes/validation_headline.csv`) - `data-raw/` is in
`.Rbuildignore`, so none of it is in the built package, none of it runs
under `R CMD check`, and none of it is reachable from an installed
EpiSODIC.

If a number it produces is unflattering, that is a finding. Tuning the
shipped defaults until it looks better and then quoting it would be
fitting the evaluation to the answer.
