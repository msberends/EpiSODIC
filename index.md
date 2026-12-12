# EpiSODIC: Epidemiological Signal Observation, Detection, Identification, and Classification

[![R-CMD-check](https://github.com/msberends/EpiSODIC/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/msberends/EpiSODIC/actions/workflows/R-CMD-check.yaml)

> \[!WARNING\] **Under very intensive development.** EpiSODIC has not
> been released and is not yet ready for use. Its functions, database
> schema, configuration and output can change substantially from one
> version to the next. While already fully functional, please use it
> only for testing until a first release is announced.

**An early warning system for infectious disease outbreaks, built to run
in any laboratory, in any country.**

![A cluster dossier: case stats, status trajectory, an automatically
generated plain-language interpretation, the epidemic curve, and the
classification panel](reference/figures/main_screen.png)  
*A cluster dossier - case stats, status trajectory, an automatically
generated interpretation of the evidence, the epidemic curve, and the
classification panel, alongside the rail of open clusters.*

Statistical methods for spotting an unusual rise in infections are not
new. The Farrington algorithm and its successors have run at national
public health institutes since the early 1990s, and R has long had a
solid reference implementation in the `surveillance` package. What has
been missing is not a better method, but a system that actually runs
one, day after day, in an ordinary laboratory: one that signals at ward
level as readily as across a whole region, records each assessment an
epidemiologist or surveillance scientist makes, and runs reliably while
giving everyone involved a clear picture.

**EpiSODIC is that system.** It takes a stream of laboratory-confirmed
infections and carries it all the way from statistical detection through
reconciliation into persistent clusters, structured epidemiologist
assessment with a full audit trail, to an outbreak report ready for
clinical colleagues, fully automated and running on a schedule of your
choosing.

### It Detects

Combines the Improved Farrington method with rule-based detectors for
pathogens too rare for a statistical baseline, and the Moving Epidemic
Method for seasonal ones such as influenza and RSV, applied
automatically across every ward, institution, and region in your data.

### It Reconciles

Recognises the same signal across repeated runs and across geographic
levels, so one outbreak stays one dossier, not a pile of restatements.

### It Assesses

Gives epidemiologists a dossier per cluster with an automatically
generated interpretation of the evidence, and records every judgement
made on it, kept as a full, immutable audit trail.

### It Reports

Turns a confirmed cluster into an outbreak report for clinical
microbiologists and infection prevention practitioners, rendered in the
language your colleagues read, with every new version showing what
changed since the last one. A cluster can also be put on a recurring
schedule - every N days, to a list of addresses - so colleagues without
a dashboard account still get their update automatically.

### It Notifies

Pushes new clusters to your team the moment they arise, by email,
Microsoft Teams, Slack, or even an ntfy server.

### It Adapts

Works against any laboratory information system, any coding system, any
administrative geography. Nothing about how it interprets your data is
hardcoded.

An instance needs R, a database (SQLite, MariaDB or MySQL) and a regular
case extract from your laboratory information system;
[`vignette("deployment")`](https://msberends.github.io/EpiSODIC/articles/deployment.md)
describes the steps. Case data is stored only on infrastructure you
control, and leaves it only through channels you configure yourself,
such as notifications and exports to other instances. The dashboard and
its outbreak reports are available in English, (Modern Standard) Arabic,
Dutch, French, German, Hindi, Mandarin Chinese, and Spanish.

This software is free and open-source under the GNU GPL-2, and all of
its code is open to anyone who wants or needs to assess it.

![The Pathogen screen: weekly numbers of cases, reproduction number,
with geographic and demographic
distribution](reference/figures/pathogen_screen.png)  
*The Pathogen screen - weekly numbers of cases, reproduction number,
with geographic and demographic distribution.*

![The Archive screen: previously detected
clusters](reference/figures/archive_screen.png)  
*The Archive screen - previously detected clusters.*

## Installation

``` r

# install.packages("remotes")
remotes::install_github("msberends/EpiSODIC")
```

## See it work, right now

No data, no credentials, no configuration - one call runs the whole
system against bundled synthetic data:

``` r

EpiSODIC::episodic_demo()
```

This creates a temporary database, runs one detection cycle, provisions
a demo epidemiologist account (printed to the console), and opens the
app. Pass `launch = FALSE` to skip opening the app and just get a
populated database path back, e.g. for scripting.

## What has and has not been measured

- **Detection performance** has been measured on synthetic data with
  known, generated outbreaks: outbreaks found, precision, timeliness and
  false alarms, with a negative control and established comparators
  including the Improved Farrington method and the space-time scan
  statistic. The latest study’s numbers, and the rules behind them, are
  in [Measuring detection against known
  truth](https://msberends.github.io/EpiSODIC/articles/detection-validation.html).
  It has not yet been evaluated retrospectively against documented
  outbreaks in real laboratory data.
- **Testing intensity** is not corrected for. Farrington takes a
  patient-day offset at institution level where activity data is
  supplied; every other detection counts cases, so a rise in testing can
  raise a signal. Repeat samples within one episode are deduplicated
  before detection, and test counts, if supplied, are shown on the
  dossier as an aid to judgement but never enter detection ([Detection
  and
  reconciliation](https://msberends.github.io/EpiSODIC/articles/detection-reconciliation.html)).
- **Multiplicity** is not controlled. Each stream is tested at its own
  significance level; suppression removes restatements of one signal
  across geographic levels, not independent false alarms. The expected
  number of alarms grows with the number of pathogens and places
  watched.
- **The board’s verdicts** yield a positive predictive value per
  detector and pathogen on the Performance screen, but only over
  clusters someone assessed. Clusters that close unassessed carry no
  verdict, and missed outbreaks never appear at all.

## Documentation

Everything past “what is this and how do I try it” lives in the
package’s vignettes, so it stays organised by topic instead of one long
page:

| Read this… | …for |
|----|----|
| [Overview](https://msberends.github.io/EpiSODIC/articles/overview.html) | What EpiSODIC does: the Clusters and Pathogen screens’ two altitudes, and the Performance, Archive, Streams, Activity and Info screens around them. |
| [Getting your data in](https://msberends.github.io/EpiSODIC/articles/data-format.html) | The case data requirements - every column, what’s optional, [`episodic_check_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_check_cases.md)/[`episodic_check_denominators()`](https://msberends.github.io/EpiSODIC/reference/episodic_check_denominators.md)/[`episodic_check_institution_activity()`](https://msberends.github.io/EpiSODIC/reference/episodic_check_institution_activity.md) to check your extract before anything runs, and [`episodic_add_manual_cluster()`](https://msberends.github.io/EpiSODIC/reference/episodic_add_manual_cluster.md) for clusters detected by another system entirely. |
| [Deployment](https://msberends.github.io/EpiSODIC/articles/deployment.html) | Standing up a real instance: scheduling, accounts, the database backend, custom report templates. |
| [Environment variables](https://msberends.github.io/EpiSODIC/articles/environment-variables.html) | The full `EPISODIC_*` reference table. |
| [Detection and reconciliation](https://msberends.github.io/EpiSODIC/articles/detection-reconciliation.html) | How a laboratory result becomes a dossier: the five detectors, denominators, reconciliation, and suppression. |
| [Measuring detection against known truth](https://msberends.github.io/EpiSODIC/articles/detection-validation.html) | How detection is validated against synthetic outbreaks, and what that does not measure. |
| [FAQ](https://msberends.github.io/EpiSODIC/articles/faq.html) | Answers to the questions that come up most often when getting started. |

Building the package locally (or browsing offline) works the same way:
`vignette(package = "EpiSODIC")` lists all of them, and
[`vignette("data-format", package = "EpiSODIC")`](https://msberends.github.io/EpiSODIC/articles/data-format.md)
(etc.) opens one.

## Where to find what

| Path | Holds |
|----|----|
| `R/` | The package: detectors (`detect_*.R`), the lattice and reconciliation, the database layer, the dashboard (`app_*.R`), reports, notifications, import and export, plugins, and the synthetic data generator (`cases_synthetic.R`) |
| `inst/config/` | The shipped configuration, pathogen configuration and colour palette, which an operator’s own files overlay |
| `inst/sql/` | The database schema |
| `inst/app/`, `inst/i18n/`, `inst/mail/`, `inst/report/` | The dashboard’s assets, its eight languages, email and outbreak report templates |
| `tests/testthat/` | The test suite |
| `vignettes/` | The documentation published on this website |
| `data-raw/validation/` | The detection validation study: `run_study.R` runs it, `results/` holds its output, `HANDOVER.md` its methods, results and limitations, `outbreak_realism_literature.md` the literature the outbreak generator is based on |
| `data-raw/abstract_escmid_2027/` | The figures of the study, and the chance reference |
| `data-raw/literature/` | Openly licensed source data cited by the study, with the scripts that summarise it |
| `data-raw/verification/` | Checks the package cannot make of itself in the test suite |

Nothing under `data-raw/` is part of the installed package: to run any
of it, clone the repository.

## Reproducing the validation study

The study measures detection on synthetic case histories with outbreaks
of known size, place and time. The outbreaks are drawn by
[`episodic_synthetic_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_cases.md),
from a generative model that encodes no detector’s trigger condition and
whose spread over wards, institutions and municipalities follows
published outbreak reports
(`data-raw/validation/outbreak_realism_literature.md`; every parameter
is documented with the generator in `R/cases_synthetic.R`). One seed
always gives the same history, so every history in the study can be
regenerated exactly.

### One history of the study

Version 0.28.0 of the study used seeds 1 to 34, six generated outbreaks
per history, four years of history before a 26-week evaluation window,
and a last run on 28 June 2026 (all recorded in
`data-raw/validation/results/study_meta.csv`). The history of any one
seed is:

``` r

library(EpiSODIC)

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

# What the detectors are measured against: every outbreak, and every
# case that belongs to one.
truth <- episodic_synthetic_ground_truth(cases)
truth$outbreaks
```

For each of the 34 seeds this gives exactly the outbreaks the study
evaluated. The cases themselves are the input to every method alike,
EpiSODIC and comparators.

### The whole study

At the commit of the version reported (`git checkout v0.28.0`), from the
root of the repository:

``` bash
EPISODIC_VALIDATION_FRESH=true EPISODIC_VALIDATION_WORKERS=8 Rscript data-raw/validation/run_study.R
Rscript data-raw/abstract_escmid_2027/chance_reference.R data-raw/validation/results 50
Rscript data-raw/validation/table_results.R        # outbreaks of 3 or more cases
Rscript data-raw/validation/table_results.R 2      # every outbreak (supplementary)
Rscript data-raw/abstract_escmid_2027/figure2_precision.R
```

`EPISODIC_VALIDATION_WORKERS` sets the number of parallel workers; the
results do not depend on it. With 15 workers the study takes about three
and a half hours. `data-raw/validation/README.md` describes every
scenario and output file. Version 0.28.0 was run on R 4.6.2.

## Licence

GPL-2.
