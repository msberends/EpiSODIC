# EpiSODIC: Epidemiological Signal Observation, Detection, Identification, and Classification

[![R-CMD-check](https://github.com/msberends/EpiSODIC/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/msberends/EpiSODIC/actions/workflows/R-CMD-check.yaml)

EpiSODIC is an R package that detects aberrations in laboratory-confirmed infections, reconciles them into persistent outbreaks and epidemics, and gives epidemiologists a dashboard to assess each one. **What it does and how to use it is on the website: <https://msberends.github.io/EpiSODIC/>.**

This page is for reviewers and anyone who wants to check the work: how the repository is laid out, where the synthetic outbreak generator is, and how to reproduce the detection validation study exactly.

## How the repository is laid out

| Path | Holds |
|---|---|
| `R/` | The package source. Detectors: `detect_farrington.R`, `detect_same_place.R`, `detect_rare_trigger.R`, `detect_mem.R`, `detect_cusum.R`. The geographic lattice (`lattice_*.R`), reconciliation and suppression, the database layer (`db_*.R`), the dashboard (`app_*.R`), reports, notifications, import and export, plugins. The synthetic data generator is `cases_synthetic.R`; the validation replay is `validate_detection.R`, the comparators `validate_comparator.R` |
| `inst/config/` | The shipped configuration, pathogen configuration and colour palette |
| `inst/sql/` | The database schema |
| `inst/app/`, `inst/i18n/`, `inst/mail/`, `inst/report/` | The dashboard's assets, its languages, email and outbreak report templates |
| `tests/testthat/` | The test suite; `test-cases_synthetic_design.R` checks the generator's documented properties |
| `vignettes/` | The documentation published on the website; `detection-validation.Rmd` describes the validation |
| `data-raw/validation/` | The detection validation study (below) |
| `data-raw/abstract_escmid_2027/` | The study's figures, the chance reference, and the strategies compared (`strategies.R`) |
| `data-raw/literature/` | Openly licensed source data cited by the study, with the scripts that summarise it |
| `data-raw/verification/` | Checks the package cannot make of itself in the test suite |

Nothing under `data-raw/` is part of the installed package: to run any of it, clone the repository.

### The validation study, file by file

| File | What it is |
|---|---|
| `data-raw/validation/run_study.R` | Runs the whole study: every scenario, every seed, every comparator |
| `data-raw/validation/README.md` | How to run it, every scenario, and every output file |
| `data-raw/validation/HANDOVER.md` | Methods, decisions, results and limitations, round by round |
| `data-raw/validation/outbreak_realism_literature.md` | The literature the outbreak generator is based on, source by source |
| `data-raw/validation/results/*.csv` | The study's results, as committed for the version in `study_meta.csv` |
| `data-raw/validation/table_results.R` | The results table (`results/table_results_<version>.*`: CSV, HTML, Word, PNG) |
| `data-raw/validation/size_filter.R` | Restricting the evaluation to a minimum outbreak size, shared by the table and the figures |
| `data-raw/abstract_escmid_2027/figure2_precision.R` | Figure 2: outbreaks found against precision, with F2 contours |
| `data-raw/abstract_escmid_2027/figure3_coverage.R` | Figure 3: outbreaks found by size, and false alarms per run |
| `data-raw/abstract_escmid_2027/figure_recall.R` | Outbreaks found, strict and on recall only |
| `data-raw/abstract_escmid_2027/chance_reference.R` | The chance reference: as many alarms as EpiSODIC, at random places and weeks |

The main analysis is over outbreaks of 3 or more cases; every script takes a minimum outbreak size, and size 2 gives the supplementary versions over every generated outbreak.

## The outbreak generator

The study measures detection on synthetic case histories with outbreaks of known size, place and time, drawn by `episodic_synthetic_cases()` (`R/cases_synthetic.R`). Its generative model encodes no detector's trigger condition. Where an outbreak happens and how far it spreads, over wards, institutions and municipalities, follows published outbreak reports by setting, transmission route and size. Every parameter is documented with the model itself (`episodic_synthetic_generated_outbreaks()` in `R/cases_synthetic.R`), and the evidence for each in `data-raw/validation/outbreak_realism_literature.md`. One seed always gives the same history.

## Reproducing the study

Every version of the study is tagged in this repository; version 0.28.0 is tag `v0.28.0`. Clone the repository and check out the tag:

```bash
git clone https://github.com/msberends/EpiSODIC.git
cd EpiSODIC
git checkout v0.28.0
```

### One history of the study

Version 0.28.0 used seeds 1 to 34, six generated outbreaks per history, four years of history before a 26-week evaluation window, and a last weekly run on 28 June 2026 (all recorded in `data-raw/validation/results/study_meta.csv`). From the repository root, the history of any one seed is:

```r
pkgload::load_all()                      # or library(EpiSODIC), installed from the same tag

last_run <- as.Date("2026-06-28")
first_run <- last_run - 7 * 25           # 26 weekly runs
cases <- episodic_synthetic_cases(
  start_date = first_run - 4 * 365,      # four years of history
  end_date = last_run,
  seed = 1,                              # the study used 1 to 34
  outbreaks = FALSE,                     # no hand-written reference outbreaks
  generated_outbreaks = 6,
  generated_window = c(first_run, last_run - 28)
)

# What every method is measured against: each outbreak, and each case
# that belongs to one.
truth <- episodic_synthetic_ground_truth(cases)
truth$outbreaks
```

For each of the 34 seeds this gives exactly the outbreaks the study evaluated, and the cases are the input to every method alike, EpiSODIC and comparators.

### The whole study

From the repository root:

```bash
EPISODIC_VALIDATION_FRESH=true EPISODIC_VALIDATION_WORKERS=8 Rscript data-raw/validation/run_study.R
Rscript data-raw/abstract_escmid_2027/chance_reference.R data-raw/validation/results 50
Rscript data-raw/validation/table_results.R        # outbreaks of 3 or more cases
Rscript data-raw/validation/table_results.R 2      # every outbreak (supplementary)
Rscript data-raw/abstract_escmid_2027/figure2_precision.R
Rscript data-raw/abstract_escmid_2027/figure3_coverage.R
Rscript data-raw/abstract_escmid_2027/figure_recall.R
```

`EPISODIC_VALIDATION_WORKERS` sets the number of parallel workers; the results do not depend on it. With 15 workers the study takes about three and a half hours. It writes the full result of every scenario to `data-raw/validation/results/raw/`, which the table, the figures and the chance reference read. Those files are committed, so the table and figures can be made again without running the study; the whole folder, with each seed's result separately, is also attached to the [GitHub release](https://github.com/msberends/EpiSODIC/releases) of each study version. The table's PNG needs the `webshot2` package and Chrome or Chromium. Version 0.28.0 was run on R 4.6.2.

## Licence

GPL-2.
