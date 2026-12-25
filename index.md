# EpiSODIC: Epidemiological Signal Observation, Detection, Identification, and Classification

[![R-CMD-check](https://github.com/msberends/EpiSODIC/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/msberends/EpiSODIC/actions/workflows/R-CMD-check.yaml)

> [!WARNING]
> **Under very intensive development.** EpiSODIC has not been released and is not yet ready for use. Its functions, database schema, configuration and output can change substantially from one version to the next. While already fully functional, please use it only for testing until a first release is announced.

**An early warning system for infectious disease outbreaks, built to run in any laboratory, in any country.**

<!--
Screenshots below live in man/figures/ (ships with the package, so
they also render on the CRAN page), regenerated against episodic_demo().
-->
<p align="center">
  <img src="man/figures/main_screen.png" alt="A cluster dossier: case stats, status trajectory, an automatically generated plain-language interpretation, the epidemic curve, and the classification panel" width="800">
  <br>
  <em>A cluster dossier - case stats, status trajectory, an automatically generated interpretation of the evidence, the epidemic curve, and the classification panel, alongside the rail of open clusters.</em>
</p>

Statistical methods for spotting an unusual rise in infections are not new: the Farrington algorithm and its successors have run at national public health institutes since the early 1990s, and R has a solid reference implementation in the `surveillance` package. Two things have been missing:

- **A system that runs such a method every day in an ordinary laboratory**, signalling at ward level as readily as across a region, recording every assessment, and giving everyone involved a clear picture.
- **A detector that is better than each of those methods on its own**, finding more outbreaks without burying the people who assess them in false alarms.

**EpiSODIC is both.** In a validation study with known outbreaks, it found significantly more of them than the improved Farrington method, the space-time scan statistic and five other methods, with a fraction of their false alarms ([How well it detects](#how-well-it-detects)). It carries laboratory-confirmed infections from detection, through reconciliation and assessment with a full audit trail, to an outbreak report, fully automated and on a schedule of your choosing.

### It Detects
Combines the Improved Farrington method with rule-based detectors for rare pathogens and the Moving Epidemic Method for seasonal ones such as influenza and RSV, across every ward, institution and region in your data.

### It Reconciles
Recognises the same signal across repeated runs and geographic levels, so one outbreak stays one dossier. Pathogen names are reconciled too: however a laboratory writes them, naming them is near-fully automated through the [AMR package](https://amr-for-r.org), and the few names left over wait for one decision by an admin.

### It Assesses
Gives epidemiologists a dossier per cluster with an automatically generated interpretation of the evidence, and keeps every judgement made on it in an immutable audit trail.

### It Reports
Turns a confirmed cluster into an outbreak report for clinical microbiologists and infection prevention practitioners, in their own language, showing what changed since the previous version. Reports can also be sent on a schedule, to colleagues without a dashboard account.

### It Notifies
Sends new clusters to your team as they arise, by email, Microsoft Teams, Slack or ntfy.

### It Adapts
Works with any laboratory information system, coding system and administrative geography. Nothing about how it reads your data is hardcoded.

An instance needs R, a database (SQLite, MariaDB or MySQL) and a regular case extract from your laboratory information system; `vignette("deployment")` describes the steps. Case data is stored only on infrastructure you control, and leaves it only through channels you configure yourself, such as notifications and exports to other instances. The dashboard and its outbreak reports are available in English, (Modern Standard) Arabic, Dutch, French, German, Hindi, Mandarin Chinese, and Spanish.

This software is free and open-source under the GNU GPL-2, and all of its code is open to anyone who wants or needs to assess it.

## How well it detects

EpiSODIC was measured against seven established detection methods in a validation study with known, generated outbreaks: 34 simulated four-year laboratory histories of a region, 185 outbreaks of three or more cases, and every method run on the same data and scored by the same rules. It found more outbreaks than any of them, with the best overall balance between finding outbreaks and raising false alarms:

| Method | Outbreaks found | Precision | False alarms per 100 weekly runs | Overall (F2) |
|---|---|---|---|---|
| **EpiSODIC** | **88.6%** | 83% | 4.0 | **0.87** |
| Space-time scan statistic | 74.1% | 48% | 19.3 | 0.67 |
| Same-place rule, 3 cases in 14 days | 58.4% | 90% | 2.0 | 0.63 |
| Improved Farrington | 69.2% | 40% | 23.3 | 0.60 |
| Same-place rule, 3 cases in 7 days | 54.6% | **97%** | **0.6** | 0.60 |
| Shewhart | 58.4% | 31% | 29.8 | 0.50 |
| EARS C1 | 43.2% | 38% | 20.1 | 0.42 |
| CUSUM | 30.8% | 33% | 14.3 | 0.31 |

- **Outbreaks found.** EpiSODIC found significantly more outbreaks than every other method (paired exact test, Holm-adjusted, p < 0.001 against each), and also the most when a detection is credited on recall alone.
- **Precision and false alarms.** Both same-place rules are more precise and raise fewer false alarms, so what they flag is nearly always real. They miss 42% and 45% of the outbreaks, against EpiSODIC's 11%, and so find 56 and 63 fewer of them. Against every statistical method, EpiSODIC's precision is 1.7 to 2.6 times as high and its false alarms at most 28% of theirs. Its 35 false alarms over 884 weekly runs come to about two a year for the whole region, every pathogen and every place watched included.
- **Overall.** F2 weighs a found outbreak twice as heavily as precision, as a missed outbreak costs infection prevention more than a false alarm. EpiSODIC scores 0.87 on it, against 0.67 for the next method, and also leads when both weigh equally (F1: 0.86 against 0.71). Only with precision weighed twice as heavily (F0.5) does the stricter same-place rule draw level (0.839 against EpiSODIC's 0.837), and that rule finds barely half the outbreaks.
- **Speed.** The median time from the first case to detection is 7 days, the same as for Improved Farrington and the space-time scan, and shorter than for the same-place rules (9 days) and Shewhart (8 days). Within 14 days of the first case EpiSODIC had found 81% of the outbreaks, more than any other method. The difference in time to detection is significant against every method except the space-time scan (72% within 14 days, log-rank p = 0.15).
- **The smallest outbreaks.** The table counts outbreaks of three or more cases. Over all 204 generated outbreaks, those of two cases included, EpiSODIC still found the most (80.9%, against 70.6% for the space-time scan, p = 0.002).
- **One version.** The study measured version 0.28.0. Detection has changed since (version 0.30.0 ships the settings of the improved Farrington method for its own Farrington detector, where 0.28.0 used the original ones), and the study has not been repeated on it yet.
- **Synthetic data.** Every outbreak in the study is generated and therefore known, which is the only setting in which the outbreaks a method misses can be counted at all. A retrospective evaluation against documented outbreaks in real laboratory data has not yet been done.

The study design, every rule behind these numbers, and what they do not measure, are in [Measuring detection against known truth](https://msberends.github.io/EpiSODIC/articles/detection-validation.html).

### The outbreaks it was measured on

The study's outbreaks come from a literature-informed generator: it encodes no detector's trigger condition, and it places and spreads each outbreak as published outbreaks spread, drawn from 20 sources: national registries of hospital, long-term care and food-related outbreaks in the Netherlands, England, Scotland and the United States, a database of 1,430 published hospital outbreaks, genomic surveillance within hospitals and across regions, and case definitions for community clusters. A hospital or care-home outbreak stays at one institution, begins on one ward and spans more as it grows, and reaches another institution only by patient transfer; a community outbreak is a point source in one area, or dispersed over the region as clusters found by typing are. No source gives the rates of that spread as a distribution, so they are modelling choices; size and duration are drawn to run past every method's threshold rather than from a reported distribution. Each element of the generator against its sources, and where the two differ, is in [What the generated outbreaks are based on](https://msberends.github.io/EpiSODIC/articles/detection-validation.html#what-the-generated-outbreaks-are-based-on).

<details>
<summary>References for the outbreak generator</summary>

1. ARHAI Scotland. Annual Report 2024, chapter Incidents and outbreaks. NHS National Services Scotland; 2025.
2. Calderwood LE, Wikswo ME, Mattison CP, et al. Norovirus outbreaks in long-term care facilities in the United States, 2009-2018: a decade of surveillance. *Clin Infect Dis* 2022;74(1):113-9. doi:10.1093/cid/ciab808
3. European Centre for Disease Prevention and Control. Legionnaires' disease outbreak investigation toolbox. ECDC. https://legionnaires.ecdc.europa.eu/
4. European Food Safety Authority, European Centre for Disease Prevention and Control. The European Union One Health 2024 Zoonoses Report. *EFSA J* 2025;23(12):e9759. doi:10.2903/j.efsa.2025.9759
5. Engelen DLHH, Murk JL, Weterings VATC, et al. Regional VRE surveillance using routine centralised, multicentre whole genome sequencing. *PLoS One* 2026;21(6):e0334734. doi:10.1371/journal.pone.0334734
6. Friesema IHM, et al. Registratie voedselgerelateerde uitbraken in Nederland, 2023. RIVM-rapport 2024-0098. Bilthoven: RIVM; 2024.
7. Harris JP, Adams NL, Lopman BA, Allen DJ, Adak GK. The development of web-based surveillance provides new insights into the burden of norovirus outbreaks in hospitals in England. *Epidemiol Infect* 2014;142(8):1590-8. doi:10.1017/S0950268813002896
8. Huang SS, Yokoe DS, Stelling J, et al. Automated detection of infectious disease outbreaks in hospitals: a retrospective cohort study. *PLoS Med* 2010;7(2):e1000238. doi:10.1371/journal.pmed.1000238
9. Hurford A, Lin AL, Wu J. Determinants of the final size and case rate of nosocomial outbreaks. *PLoS One* 2015;10(9):e0138216. doi:10.1371/journal.pone.0138216
10. Merrick R, McKerr C, Song J, et al. Transferring inpatients between wards drives large nosocomial COVID-19 outbreaks, Wales, 2020-22: a matched case-control study using routine and enhanced surveillance data. *J Hosp Infect* 2024;145:1-10. doi:10.1016/j.jhin.2023.11.014
11. Mook P, Gardiner D, Verlander NQ, et al. Operational burden of implementing *Salmonella* Enteritidis and Typhimurium cluster detection using whole genome sequencing surveillance data in England: a retrospective assessment. *Epidemiol Infect* 2018;146(11):1452-60. doi:10.1017/S0950268818001589
12. Pijnacker R, van den Beld M, van der Zwaluw K, et al. Comparing multiple locus variable-number tandem repeat analyses with whole-genome sequencing as typing method for *Salmonella* Enteritidis surveillance in the Netherlands, January 2019 to March 2020. *Microbiol Spectr* 2022;10(5):e0137522. doi:10.1128/spectrum.01375-22
13. Rounds JM, Taylor AJ, Eikmeier D, et al. Prospective *Salmonella* Enteritidis surveillance and outbreak detection using whole genome sequencing, Minnesota 2015-2017. *Epidemiol Infect* 2020;148:e254. doi:10.1017/S0950268820001272
14. Snitkin ES, Won S, Pirani A, et al. Integrated genomic and interfacility patient-transfer data reveal the transmission pathways of multidrug-resistant *Klebsiella pneumoniae* in a regional outbreak. *Sci Transl Med* 2017;9(417):eaan0093. doi:10.1126/scitranslmed.aan0093
15. Sundermann AJ, Miller JK, Marsh JW, et al. Automated data mining of the electronic health record for investigation of healthcare-associated outbreaks. *Infect Control Hosp Epidemiol* 2019;40(3):314-9. doi:10.1017/ice.2018.343
16. Sundermann AJ, Chen J, Kumar P, et al. Whole-genome sequencing surveillance and machine learning of the electronic health record for enhanced healthcare outbreak detection. *Clin Infect Dis* 2022;75(3):476-82. doi:10.1093/cid/ciab946
17. UK Health Security Agency. Legionnaires' disease: case definitions. UKHSA. https://www.gov.uk/government/publications/legionnaires-disease-clinical-case-definitions/legionnaires-disease-case-definitions
18. Wan T, McNamara S, Brennan B, Pirani A, et al. Genomic inference of sites of transmission during regional spread of blaNDM *Klebsiella pneumoniae* in Michigan. *Nat Commun* 2026;17:4154. doi:10.1038/s41467-026-70839-9
19. Weterings V, Zhou K, Rossen JW, et al. An outbreak of colistin-resistant *Klebsiella pneumoniae* carbapenemase-producing *Klebsiella pneumoniae* in the Netherlands (July to December 2013), with inter-institutional spread. *Eur J Clin Microbiol Infect Dis* 2015;34(8):1647-55. doi:10.1007/s10096-015-2401-2
20. Woudt SHS, Schoffelen AF, Frakking FNJ, et al. Description of a nationwide structure for monitoring nosocomial outbreaks of (highly resistant) microorganisms in the Netherlands: characteristics of outbreaks in 2012-2021. *Antimicrob Resist Infect Control* 2023;12:143. doi:10.1186/s13756-023-01350-9

</details>

<p align="center">
  <img src="man/figures/pathogen_screen.png" alt="The Pathogen screen: weekly numbers of cases, reproduction number, with geographic and demographic distribution" width="800">
  <br>
  <em>The Pathogen screen - weekly numbers of cases, reproduction number, with geographic and demographic distribution.</em>
</p>
<p align="center">
  <img src="man/figures/archive_screen.png" alt="The Archive screen: previously detected clusters" width="800">
  <br>
  <em>The Archive screen - previously detected clusters.</em>
</p>

## Installation

```r
# install.packages("remotes")
remotes::install_github("msberends/EpiSODIC")
```

## See it work, right now

No data, no credentials, no configuration - one call runs the whole system against bundled synthetic data:

```r
EpiSODIC::episodic_demo()
```

This creates a temporary database, runs one detection cycle, provisions a demo epidemiologist account (printed to the console), and opens the app. Pass `launch = FALSE` to skip opening the app and just get a populated database path back, e.g. for scripting.

## Simulate outbreaks

EpiSODIC's outbreak generator can be used on its own. One call returns a data frame of laboratory cases in which every outbreak is known, sized, spread and timed after published outbreak surveillance, to test a detection method, train a model or teach with, without any patient data:

```r
cases <- EpiSODIC::episodic_simulate_cases(n_rows = 2000, n_outbreaks = 10)
outbreaks <- EpiSODIC::episodic_simulate_outbreaks(n_outbreaks = 100)
```

[Simulating outbreaks](https://msberends.github.io/EpiSODIC/articles/outbreak-simulation.html) describes what they are based on, and what is assumed.

## What has and has not been measured

- **Detection performance** has been measured on synthetic data with known, generated outbreaks: outbreaks found, precision, timeliness and false alarms, with a negative control and established comparators including the Improved Farrington method and the space-time scan statistic. The latest study's numbers, and the rules behind them, are in [Measuring detection against known truth](https://msberends.github.io/EpiSODIC/articles/detection-validation.html). It has not yet been evaluated retrospectively against documented outbreaks in real laboratory data.
- **Testing intensity** is not corrected for. Farrington takes a patient-day offset at institution level where activity data is supplied; every other detection counts cases, so a rise in testing can raise a signal. Repeat samples within one episode are deduplicated before detection, and test counts, if supplied, are shown on the dossier as an aid to judgement but never enter detection ([Detection and reconciliation](https://msberends.github.io/EpiSODIC/articles/detection-reconciliation.html)).
- **Multiplicity** is not controlled. Each stream is tested at its own significance level; suppression removes restatements of one signal across geographic levels, not independent false alarms. The expected number of alarms grows with the number of pathogens and places watched.
- **The board's verdicts** yield a positive predictive value per detector and pathogen on the Performance screen, but only over clusters someone assessed. Clusters that close unassessed carry no verdict, and missed outbreaks never appear at all.

## Documentation

Everything past "what is this and how do I try it" lives in the package's vignettes, so it stays organised by topic instead of one long page:

| Read this... | ...for |
|---|---|
| [Overview](https://msberends.github.io/EpiSODIC/articles/overview.html) | What EpiSODIC does: the Clusters and Pathogen screens' two altitudes, and the Performance, Archive, Streams, Activity and Info screens around them. |
| [Getting your data in](https://msberends.github.io/EpiSODIC/articles/data-format.html) | The case data requirements - every column, what's optional, `episodic_check_cases()`/`episodic_check_denominators()`/`episodic_check_institution_activity()` to check your extract before anything runs, and `episodic_add_manual_cluster()` for clusters detected by another system entirely. |
| [Deployment](https://msberends.github.io/EpiSODIC/articles/deployment.html) | Standing up a real instance: scheduling, accounts, the database backend, custom report templates. |
| [Environment variables](https://msberends.github.io/EpiSODIC/articles/environment-variables.html) | The full `EPISODIC_*` reference table. |
| [Detection and reconciliation](https://msberends.github.io/EpiSODIC/articles/detection-reconciliation.html) | How a laboratory result becomes a dossier: the five detectors, denominators, reconciliation, and suppression. |
| [Measuring detection against known truth](https://msberends.github.io/EpiSODIC/articles/detection-validation.html) | How detection is validated against synthetic outbreaks, and what that does not measure. |
| [Simulating outbreaks](https://msberends.github.io/EpiSODIC/articles/outbreak-simulation.html) | Laboratory cases with known outbreaks as one data frame, for testing methods, training models and teaching. |
| [FAQ](https://msberends.github.io/EpiSODIC/articles/faq.html) | Answers to the questions that come up most often when getting started. |

Building the package locally (or browsing offline) works the same way: `vignette(package = "EpiSODIC")` lists all of them, and `vignette("data-format", package = "EpiSODIC")` (etc.) opens one.

## Licence

GPL-2.
