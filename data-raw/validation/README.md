# Detection validation study

**For the methods, the results and the limitations, read
[`HANDOVER.md`](HANDOVER.md).** This file is only how to run it.

`episodic_app_performance()` measures an instance against its own
epidemiologists' verdicts on the clusters it showed them. That is a good
operational metric and a circular one for a paper, and sensitivity is
structurally unmeasurable that way: an outbreak the detectors miss never
becomes a cluster for anyone to have an opinion about.

This directory measures the detectors against outbreaks that are known to
be there because `episodic_simulate_cases()` put them there, and reports
what it found in a form a methods reviewer will recognise.

## Running it

From the root of an up-to-date clone, on any machine with R:

```bash
EPISODIC_VALIDATION_WORKERS=15 Rscript data-raw/validation/run_study.R
```

It first names every package that is missing, all at once, and stops if
the study needs one of them. It logs to the terminal and to
`results/run_study.log`, whose last line says that it finished or why it
stopped. Started again after an interruption, the same command goes on
where it stopped.

Every replicate, one seed of one scenario, generates its own history and
replays it against a throwaway database of its own, so the replicates of
the whole study run in one pool of forked workers, longest first. One
worker per core by default; set `EPISODIC_VALIDATION_WORKERS` to use
fewer, or `1` to run sequentially. A replicate at study size peaks at
about 0.6 GB, so allow roughly 0.6 GB per worker. The results are
identical to a sequential run: each replicate seeds itself and touches
nothing another one uses.

After any change to detection the study runs on newly generated outbreaks,
from seeds no version was measured or developed on, against every
comparator at every setting in `comparator_settings.R`. `study_seeds.csv`
holds the seeds spent, and `run_study.R` refuses to start on seeds spent
on other code: move its `first_seed`.

There is no baseline version. The results of a study stand on their own,
against the comparators on the same histories, and are never compared
with those of an earlier version.

Three constants near the top of `run_study.R` set the size of the study:

| Constant | Histories | Scenarios |
|---|---|---|
| `n_histories` | 68 (to be confirmed before the study), seeds 103 to 170 | the main design, the negative control, each drop-one scenario, and every comparator with its own control |
| `n_secondary` | the first 10 of these | the other baselines, the reporting delay, the second region, and the seeding densities |
| `n_curve` | the first 5 of these | the operating points and the alarm burden |

A history holds six outbreaks. Its wall clock is the total work divided
over the workers, and never less than the slowest replicate, which is the
eight-fold pathogen burden; `HANDOVER.md`, section 0.9, has the latest
estimate.

The workers are forks of the session that ran `pkgload::load_all()`,
which is what gives each of them the code being measured. A plan that
starts fresh R sessions would load an installed EpiSODIC instead, and is
refused.

Every comparator is run at several settings, from lenient to strict,
listed with their grounds in `comparator_settings.R`; the results table
shows all of them, whatever they score. Reporting one setting would make
a comparator look weak, or strong, for a reason that has nothing to do
with the method. The weekly-count comparators (Improved Farrington,
Shewhart, EARS C1 to C3, CUSUM) are also run at every lattice level, at
the same settings.
`table_results.R 3 full` writes those results, and each of these methods
over all levels at once, to the full table for the supplementary
material. The space-time permutation scan
needs the `scanstatistics` package from CRAN.

Each replicate is cached under `results/raw/units/<scenario>/` as soon
as it finishes, and each scenario, combined from its replicates with
`episodic_validate_combine()`, under `results/raw/`. Both are reused if
already there, so an interrupted run loses only the replicates that were
running. `results/raw/cache.txt` names the code and the kind of run
(study, rehearsal or smoke test) the cache came from, and a cache of
another is refused, never read. To empty it and start over:

```bash
EPISODIC_VALIDATION_FRESH=true Rscript data-raw/validation/run_study.R
```

The committed CSVs must always be reproducible by a fresh run, and a
fresh run is what settles any disagreement.

Before a study, rehearse it: `EPISODIC_VALIDATION_REHEARSAL=true` runs
every scenario at the size of the study on one or two development
histories, and spends no study seeds. Then run the table, headline and
figure scripts on what it wrote. A fault in a late scenario or in a
script that reads the results then shows in minutes. It overwrites the
results folder, so run it in a git worktree of its own.

For a smoke test of a few minutes that exercises every scenario at a fraction
of the size:

```bash
EPISODIC_VALIDATION_QUICK=true Rscript data-raw/validation/run_study.R
```

Nothing here ships. `data-raw/` is in `.Rbuildignore`, so none of it is in
the built package, none of it runs under `R CMD check`, and none of it is
reachable from an installed EpiSODIC. The exported entry point,
`episodic_validate_detection()`, returns in seconds at its own defaults,
and those defaults are what the examples and the test suite use.

Each replicate creates its own throwaway SQLite database with
`tempfile()`, writes its own instance configuration into a temporary
directory, and removes both afterwards. It never runs against a live
instance, and it deliberately does not go through `episodic_demo()`.

## What it writes

Files named `*_0.30.0.old.*`, and the folder `raw_0.30.0.old/`, are the
0.30.0 study on the earlier generator (`episodic_synthetic_cases()`,
seeds 69 to 102). They are kept as history, and no script reads them:
to redraw a table or figure of that study, check out commit `99a49860`.
`raw_0.30.0.old/` must keep its own name, since `run_study.R` takes any
result it finds in `raw/` as its own.

Into `results/`. The CSVs are committed, and so is the full result
object of every scenario in `results/raw/`, which the results table, the
figures and the chance reference read. The per-replicate cache in
`results/raw/units/` is not committed; the whole of `results/raw/`,
cache included, is attached to the GitHub release of each study version.

| File | One row per |
|---|---|
| `summary.csv` | (scenario, metric, group) - the headline numbers |
| `comparators.csv` | strategy - EpiSODIC and every comparator at every setting and lattice level, side by side |
| `sensitivity_curves.csv` | (scenario, design axis, bin) - sensitivity along size, duration, spread and excess |
| `reconciliation_ablation.csv` | metric - alarms per outbreak and false alarms per run, with and without reconciliation |
| `unreconciled_by_detector_level.csv` | (detector, level) - each detector alone, unreconciled |
| `density.csv` | seeding density - predictive value beside the density that produced it |
| `robustness.csv` | baseline or region variant, against `main` on the same seeds |
| `outbreaks.csv` | (scenario, seed, seeded outbreak) |
| `clusters.csv.gz` | (scenario, seed, cluster raised); compressed, since it outgrows what GitHub accepts |
| `runs.csv` | (scenario, seed, weekly run) |
| `drop_one.csv` | detector removed - sensitivity lost, false alarms saved |
| `time_to_detection_km.csv` | (scenario, event time) on the Kaplan-Meier curve |
| `priority_score_calibration.csv` | score bin |
| `threshold_sensitivity.csv` | (min_recall, min_precision, metric, group) |
| `operating_points.csv` | detection-threshold setting |
| `study_meta.csv` | study parameter |

Every row carries the package version and the resolved `config_hash` that
produced it, so a number in the paper can be traced back to the
configuration it came from, and the seeds, runs and stream-weeks behind
it, so a rate is never read without its denominator in the same file.

## Reading the numbers

**Sensitivity** and **PPV** are proportions: `numerator`, `denominator`,
`estimate` and an exact binomial (Clopper-Pearson) interval. **False
alarms** are a rate per 1,000 stream-weeks, with the stream-weeks stated
in `denominator` and an exact Poisson interval; a count of false alarms without its denominator is
uninterpretable, and the denominator here (streams x runs) is large and
moves with the configuration. `median`, `q25` and `q75` describe the
spread across seeds, which are the replicates.

**Timeliness** is reported three ways, on purpose. The median delay over
detected outbreaks is in `summary.csv` and must never be quoted on its
own: it is computed over exactly the outbreaks the method found, so it is
biased downward, and worst where the method is weakest. Quote it with the
share never detected beside it, or quote the Kaplan-Meier median, which
keeps the misses in as censored observations.

**A metric with no denominator reports `NA`, never 0.** A negative
control has no outbreaks to find, so its sensitivity is `NA`; that is not
a sensitivity of zero, and averaging it as one would be a mistake the
tables are built to prevent.

**PPV depends on the seeding density**, which the design sets: six
outbreaks per history in `main`. Every row carries
`outbreaks_per_history`, and `density.csv` shows PPV at half and double
it. Quote PPV with the density beside it; sensitivity and false alarms
per 1,000 stream-weeks transfer to another outbreak frequency, PPV does
not.

**Precision of what is printed.** The CSVs hold full precision. Whatever
renders a percentage prints the decimals its denominator supports
(`episodic_validation_percent_digits()`): whole percentages from 20,
one decimal from 200, two from 2,000. At 400 outbreaks a pooled
proportion carries one decimal; a per-bin proportion
usually does not.

## What is deliberately not here

No threshold was tuned to make a number look better. If the sensitivity
for a given shape is poor, the study reports it. The operating-point
sweep is a curve for the paper, not a proposal to move the shipped
defaults in `inst/config/episodic_default_config.yaml`; changing those is
a separate discussion with the maintainer, and doing it in the same
breath as the evaluation would be fitting the evaluation to the answer.

## Known restrictions

Two, stated rather than papered over.

**Warm-up.** Farrington needs `(farrington$b + 1) * 52` weeks of history
and MEM needs two seasons. The study generates four years before the
evaluation window opens, so the statistical detectors are fitting by the
first run. A shorter history measures the warm-up instead of the method.

**Where the outbreaks sit.** An outbreak begins inside the evaluation
window, up to four weeks before its last run, on a day drawn from its
pathogen's season. One that is still going on at the last run has its
later cases left out, and counts at the size it had reached: long
outbreaks, most often of MRSA, are therefore measured on their first
part. Of 20,000 outbreaks on development seeds 8% were cut this way.
