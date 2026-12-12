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
been missing is twofold. First, a system that actually runs such a
method, day after day, in an ordinary laboratory: one that signals at
ward level as readily as across a whole region, records each assessment
an epidemiologist or surveillance scientist makes, and runs reliably
while giving everyone involved a clear picture. Second, a detector that
is better than each of those methods on its own: one that finds more
outbreaks without burying the people who assess them in false alarms.

**EpiSODIC is both.** It is the best overall outbreak detector of every
established method it has been measured against: in a validation study
with known outbreaks, it found significantly more of them than the
improved Farrington method, the space-time scan statistic and five other
methods, with a fraction of their false alarms ([How well it
detects](#how-well-it-detects)). It takes a stream of
laboratory-confirmed infections and carries it all the way from
statistical detection through reconciliation into persistent clusters,
structured epidemiologist assessment with a full audit trail, to an
outbreak report ready for clinical colleagues, fully automated and
running on a schedule of your choosing.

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

## How well it detects

EpiSODIC was measured against seven established detection methods in a
validation study with known, generated outbreaks: 34 simulated four-year
laboratory histories of a region, 185 outbreaks of three or more cases,
and every method run on the same data and scored by the same rules. It
found more outbreaks than any of them, with the best overall balance
between finding outbreaks and raising false alarms:

| Method | Outbreaks found | Precision | False alarms per 100 weekly runs | Overall (F2) |
|----|----|----|----|----|
| **EpiSODIC** | **88.6%** | 83% | 4.0 | **0.87** |
| Space-time scan statistic | 74.1% | 48% | 19.3 | 0.67 |
| Same-place rule, 3 cases in 14 days | 58.4% | 90% | 2.0 | 0.63 |
| Improved Farrington | 69.2% | 40% | 23.3 | 0.60 |
| Same-place rule, 3 cases in 7 days | 54.6% | **97%** | **0.6** | 0.60 |
| Shewhart | 58.4% | 31% | 29.8 | 0.50 |
| EARS C1 | 43.2% | 38% | 20.1 | 0.42 |
| CUSUM | 30.8% | 33% | 14.3 | 0.31 |

- **Outbreaks found.** EpiSODIC found significantly more outbreaks than
  every other method (paired exact test, Holm-adjusted, p \< 0.001
  against each), and also the most when a detection is credited on
  recall alone.
- **Precision and false alarms.** Both same-place rules are more precise
  and raise fewer false alarms, so what they flag is nearly always real.
  They miss 42% and 45% of the outbreaks, against EpiSODIC’s 11%, and so
  find 56 and 63 fewer of them. Against every statistical method,
  EpiSODIC’s precision is 1.7 to 2.6 times as high and its false alarms
  at most 28% of theirs. Its 35 false alarms over 884 weekly runs come
  to about two a year for the whole region, every pathogen and every
  place watched included.
- **Overall.** F2 weighs a found outbreak twice as heavily as precision,
  as a missed outbreak costs infection prevention more than a false
  alarm. EpiSODIC scores 0.87 on it, against 0.67 for the next method,
  and also leads when both weigh equally (F1: 0.86 against 0.71). Only
  with precision weighed twice as heavily (F0.5) does the stricter
  same-place rule draw level (0.839 against EpiSODIC’s 0.837), and that
  rule finds barely half the outbreaks.
- **Speed.** The median time from the first case to detection is 7 days,
  the same as for Improved Farrington and the space-time scan, and
  shorter than for the same-place rules (9 days) and Shewhart (8 days).
  Within 14 days of the first case EpiSODIC had found 81% of the
  outbreaks, more than any other method. The difference in time to
  detection is significant against every method except the space-time
  scan (72% within 14 days, log-rank p = 0.15).
- **The smallest outbreaks.** The table counts outbreaks of three or
  more cases. Over all 204 generated outbreaks, those of two cases
  included, EpiSODIC still found the most (80.9%, against 70.6% for the
  space-time scan, p = 0.002).
- **Synthetic data.** Every outbreak in the study is generated and
  therefore known, which is the only setting in which the outbreaks a
  method misses can be counted at all. A retrospective evaluation
  against documented outbreaks in real laboratory data has not yet been
  done.

The study design, every rule behind these numbers, and what they do not
measure, are in [Measuring detection against known
truth](https://msberends.github.io/EpiSODIC/articles/detection-validation.html).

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

## Licence

GPL-2.
