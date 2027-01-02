# EpiSODIC: Epidemiological Signal Observation, Detection, Identification, and Classification

[![R-CMD-check](https://github.com/msberends/EpiSODIC/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/msberends/EpiSODIC/actions/workflows/R-CMD-check.yaml)

> [!WARNING]
> **Under very intensive development.** EpiSODIC has not been released and is not yet ready for use. Its functions, database schema, configuration and output can change substantially from one version to the next. While already fully functional, please use it only for testing until a first release is announced.

**An early warning system for infectious disease outbreaks, built to run in any laboratory, in any country.**

EpiSODIC is three things:

1. **An outbreak generator**, built on 27 published sources: 22 scientific studies and 5 publications by public health agencies such as <a href="https://www.ecdc.europa.eu/en" target="_blank" rel="noopener">ECDC</a>, <a href="https://www.rivm.nl/en" target="_blank" rel="noopener">RIVM</a> and <a href="https://www.gov.uk/government/organisations/uk-health-security-agency" target="_blank" rel="noopener">UKHSA</a>. It returns laboratory cases in which every outbreak is known, to test detection methods, train models and teach, without any patient data.
2. **An outbreak detector**, with the highest F1 and F2 score of all methods measured. No method with a workable number of false alarms finds more outbreaks.
3. **An app for daily use**, in which assessors, typically infectious disease epidemiologists, assess every outbreak and epidemic. Each assessment is recorded in a permanent audit trail.

The **EpiSODIC Generator** and the **EpiSODIC Detector** are functions that work on their own. The **EpiSODIC App** runs on the Detector, and its demo on the Generator.

<!--
Screenshots below live in man/figures/. The PNGs are left out of the
package tarball (.Rbuildignore); the website builds from the source.
-->
<p align="center">
  <img src="man/figures/outbreaks_screen.png" alt="An outbreak dossier: its headline, key figures and epidemic curve, between the rail of open outbreaks and the assessment pane" width="800">
  <br>
  <em>An outbreak dossier: an automatically generated headline, the key figures and the epidemic curve, between the rail of open outbreaks and the assessment pane.</em>
</p>

```r
# install.packages("remotes")
remotes::install_github("msberends/EpiSODIC")
library(EpiSODIC)

cases <- episodic_generator(n_rows = 4000, n_outbreaks = 40)  # 1. simulate
outbreaks <- episodic_detector(cases)                         # 2. detect
episodic_demo()                                               # 3. assess
```

EpiSODIC is, and will always remain, free and open-source under the GNU GPL-2.

<h2 id="the-episodic-generator"><img src="man/figures/episodic_generator.svg" alt="The EpiSODIC Generator" style="height: 130px;"></h2>

One call returns a data frame of cases, and says of each which outbreak it belongs to. The size, duration, season and spread of an outbreak follow its pathogen and setting, after registries, surveillance reports, genomic studies and a database of 1,430 published hospital outbreaks. Where no source gives a figure, the choice made is stated as such. No outbreak is written with a detector in mind.

[Simulating outbreaks](https://msberends.github.io/EpiSODIC/articles/outbreak-simulation.html) shows how to use it and where it agrees with other sources and where it does not. The sources are listed in [What the generated outbreaks are based on](https://msberends.github.io/EpiSODIC/articles/detection-validation.html#what-the-generated-outbreaks-are-based-on) and at [`episodic_generator_parameters()`](https://msberends.github.io/EpiSODIC/reference/episodic_generator_parameters.html).

<h2 id="the-episodic-detector"><img src="man/figures/episodic_detector.svg" alt="The EpiSODIC Detector" style="height: 130px;"></h2>

A data frame of cases goes in, and a data frame of outbreaks and epidemics comes out; a date, a pathogen and a place are enough. It combines five detectors (Improved Farrington, a same-place rule, a trigger for rare pathogens, the Moving Epidemic Method and CUSUM) over every ward, institution, area, province and the region as a whole. An event that shows in several weeks or at several levels is one outbreak, not many.

[Detecting without the app](https://msberends.github.io/EpiSODIC/articles/detecting-without-the-app.html) shows how to use it on your own data.

### How well it detects

EpiSODIC and eight other methods ran on the same 68 simulated four-year histories of a region, with 355 outbreaks of three or more cases, scored by the same rules. The other methods ran at 30 settings in all, from lenient to strict; EpiSODIC ran as it ships.

The table shows each method at its best F2, and every setting more precise than EpiSODIC. F2 weighs finding an outbreak twice as heavily as precision, since a missed outbreak costs more than a false alarm; F1 weighs both equally. The best value of each column is in bold.

| Method | Outbreaks found | Precision | False alarms per 100 weekly runs | F2 | F1 |
|---|---|---|---|---|---|
| EpiSODIC | **83.1%** | 78% | 5.0 | **0.82** | **0.80** |
| Same-place rule, 3 cases in 28 days | 67.9% | 72% | 6.8 | 0.69 | 0.70 |
| Same-place rule, 3 cases in 14 days | 63.9% | 90% | 1.9 | 0.68 | 0.75 |
| Space-time scan statistic, significance level 0.01 | 65.6% | 63% | 9.0 | 0.65 | 0.64 |
| Same-place rule, 3 cases in 7 days | 59.4% | 97% | 0.5 | 0.64 | 0.74 |
| Space-time scan statistic, significance level 0.001 | 56.6% | 91% | 1.3 | 0.61 | 0.70 |
| Same-place rule, 4 cases in 14 days | 53.5% | **100%** | **0.0** | 0.59 | 0.70 |
| Improved Farrington, significance level 0.01 | 45.6% | 53% | 9.4 | 0.47 | 0.49 |
| Shewhart, 2.5 standard deviations | 44.2% | 36% | 19.2 | 0.42 | 0.40 |
| Improved Farrington, significance level 0.001 | 36.6% | 80% | 2.1 | 0.41 | 0.50 |
| EARS C2, significance level 0.001 | 39.4% | 32% | 20.9 | 0.38 | 0.35 |
| EARS C1, significance level 0.01 | 40.3% | 21% | 39.0 | 0.34 | 0.28 |
| CUSUM, k = 1.04, h = 2.26 | 22.0% | 28% | 14.3 | 0.23 | 0.25 |
| EARS C3, significance level 0.05 | 12.4% | 15% | 31.6 | 0.13 | 0.14 |

- **Outbreaks found.** EpiSODIC found significantly more outbreaks than each of the 30 settings (p < 0.001 each). The most any of them found is 71.3%, at a precision of 26%.
- **False alarms.** EpiSODIC raised 5.0 per 100 weekly runs: about 3 a year for the whole region. Five strict settings are more precise, four of them significantly. They miss 36% to 63% of the outbreaks, EpiSODIC 17%.
- **Speed.** The median time from the first case to detection is 7 days. None of the 30 settings is faster, and the three that are as fast raise 30 to 62 false alarms per 100 weekly runs, 6 to 12 times as many as EpiSODIC.
- **Small outbreaks.** EpiSODIC found 91% of the outbreaks of five or more cases, but 31 of the 65 of three or four cases. Four other settings found more of those, up to 53, with 7 to 62 false alarms per 100 weekly runs.
- **Watching every level.** In the table, the methods that count cases per week watch the region as a whole. When they also watch every area, institution and ward, the best balance is that of Improved Farrington at significance level 0.001: 62.3% found, precision 71%, F2 0.64. Some other settings then find about as many outbreaks as EpiSODIC (up to 88.5%, no significant difference), and sooner (a median of 3 to 5 days), but at least 98% of their alarms are false.

All results, the rules behind them and their limits are in [Measuring detection against known truth](https://msberends.github.io/EpiSODIC/articles/detection-validation.html).

### Limits

- **Real data.** Only in simulated data are all outbreaks known. A validation on real laboratory data has not yet been done.
- **Testing intensity.** Detection counts cases, so a rise in testing can raise a signal. Only Farrington corrects for patient days, at institutions that supply them.
- **Multiplicity.** Every pathogen at every place is tested on its own, so the number of false alarms grows with the number watched.

<h2 id="the-episodic-app"><img src="man/figures/episodic_app.svg" alt="The EpiSODIC App" style="height: 130px;"></h2>

The App runs detection on a schedule and puts every outbreak and epidemic before the people who assess them.

- **Assess.** Each outbreak has a dossier with an automatically written interpretation. Every classification is stored with its author, time and rationale, and is never overwritten.
- **Report.** An assessed outbreak becomes a report for clinical microbiologists and infection prevention, in their own language, on request or on a schedule.
- **Notify.** New outbreaks reach your team by email, Microsoft Teams, Slack or ntfy.
- **Adapt.** It works with any laboratory information system, coding system and geography, and in English, Arabic, Dutch, French, German, Hindi, Mandarin Chinese and Spanish.

An instance needs R, a database (SQLite, MariaDB or MySQL) and a regular case extract. Case data stay on infrastructure you control, and leave it only through channels you set up yourself. [Deployment](https://msberends.github.io/EpiSODIC/articles/deployment.html) describes the steps; `episodic_demo()` shows the app with simulated data, without any setup.

<p align="center">
  <img src="man/figures/epidemics_screen.png" alt="The Epidemics screen: an epidemic dossier with its intensity, key figures and the weekly case curve with the MEM intensity bands" width="800">
  <br>
  <em>The Epidemics screen: where an epidemic stands, its weekly cases against the MEM intensity bands, and the season declaration beside the classification.</em>
</p>
<p align="center">
  <img src="man/figures/pathogens_screen.png" alt="The Pathogens screen: one pathogen over a season, with its headline, key figures and the weekly cases against the MEM thresholds" width="800">
  <br>
  <em>The Pathogens screen: one pathogen across the whole catchment over a season or any other period.</em>
</p>
<p align="center">
  <img src="man/figures/institutions_screen.png" alt="The Institutions screen: one hospital with its open outbreaks and every outbreak there on a timeline per pathogen" width="800">
  <br>
  <em>The Institutions screen: every outbreak in one hospital or practice, and how it compares with others of its type.</em>
</p>

## Documentation

| Read this... | ...for |
|---|---|
| [Overview](https://msberends.github.io/EpiSODIC/articles/overview.html) | The EpiSODIC App, screen by screen. |
| [Detecting without the app](https://msberends.github.io/EpiSODIC/articles/detecting-without-the-app.html) | The EpiSODIC Detector on a data frame of your own cases. |
| [Simulating outbreaks](https://msberends.github.io/EpiSODIC/articles/outbreak-simulation.html) | The EpiSODIC Generator: cases with known outbreaks. |
| [Measuring detection against known truth](https://msberends.github.io/EpiSODIC/articles/detection-validation.html) | How detection was validated, the results, and what they do not measure. |
| [Detection and reconciliation](https://msberends.github.io/EpiSODIC/articles/detection-reconciliation.html) | How a laboratory result becomes an outbreak: detectors, reconciliation and suppression. |
| [Getting your data in](https://msberends.github.io/EpiSODIC/articles/data-format.html) | Every column of the case data, and how to check your extract. |
| [Deployment](https://msberends.github.io/EpiSODIC/articles/deployment.html) | Running an instance: scheduling, accounts, database, report templates. |
| [Validating EpiSODIC at a site](https://msberends.github.io/EpiSODIC/articles/external-validation.html) | The guideline for a laboratory that validates EpiSODIC on its own data. |
| [Frequently asked questions](https://msberends.github.io/EpiSODIC/articles/faq.html) | What comes up most often when getting started. |

In R, `vignette(package = "EpiSODIC")` lists all of them.

## Licence

GPL-2.
