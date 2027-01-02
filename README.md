# EpiSODIC: Epidemiological Signal Observation, Detection, Identification, and Classification

[![R-CMD-check](https://github.com/msberends/EpiSODIC/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/msberends/EpiSODIC/actions/workflows/R-CMD-check.yaml)

EpiSODIC is an R package that provides three things:

1. **An outbreak generator**, built on 27 published sources: 22 scientific studies and 5 publications by public health agencies such as [ECDC](https://www.ecdc.europa.eu/en), [RIVM](https://www.rivm.nl/en) and [UKHSA](https://www.gov.uk/government/organisations/uk-health-security-agency): `episodic_generator()`
2. **An outbreak detector**, with the highest F1 and F2 score of all methods measured: `episodic_detector()`
3. **An app for daily use**, in which assessors, typically infectious disease epidemiologists, assess every outbreak and epidemic, with a permanent audit trail: `episodic_app()`

These are the **EpiSODIC Generator**, the **EpiSODIC Detector** and the **EpiSODIC App**. EpiSODIC is, and will always remain, free and open-source under the GNU GPL-2.

**How to use them is on the website: <https://msberends.github.io/EpiSODIC/>.**

This page is for reviewers and anyone who wants to check the work: how the repository is laid out, what the generator is based on, and how to reproduce the validation study exactly.

## How the repository is laid out

| Path | Holds |
|---|---|
| `R/` | The package source. Detectors: `detect_farrington.R`, `detect_same_place.R`, `detect_rare_trigger.R`, `detect_mem.R`, `detect_cusum.R`. The geographic lattice (`lattice_*.R`), reconciliation and suppression, the database layer (`db_*.R`), the dashboard (`app_*.R`), reports, notifications, import and export, plugins. The EpiSODIC Detector as one function is `detect.R`. The EpiSODIC Generator is `simulate_outbreaks.R`, the region it simulates `cases_synthetic.R`; the validation replay is `validate_detection.R`, the comparators `validate_comparator.R` |
| `inst/config/` | The shipped configuration, pathogen configuration and colour palette |
| `inst/sql/` | The database schema |
| `inst/app/`, `inst/i18n/`, `inst/mail/`, `inst/report/` | The dashboard's assets, its languages, email and outbreak report templates |
| `inst/validation/` | The scripts and the pathogen list for the external validation at a site; `vignettes/external-validation.Rmd` is the guideline |
| `tests/testthat/` | The test suite; `test-simulate_outbreaks.R` checks the generator's documented properties |
| `vignettes/` | The documentation published on the website; `detection-validation.Rmd` describes the validation |
| `data-raw/validation/` | The detection validation study (below) |
| `data-raw/external_validation/` | A rehearsal of the external validation with two made-up sites, checked against the known answer |
| `data-raw/outbreak_parameters.R` | The size and duration of outbreaks by setting and pathogen, derived from their sources |
| `data-raw/abstract_escmid_2027/` | The study's figures, the chance reference, the strategies compared (`strategies.R`), and the results of the EpiSODIC Generator (`generator_results.md`) |
| `data-raw/literature/` | Openly licensed source data cited by the study, with the scripts that summarise it |
| `data-raw/verification/` | Checks the package cannot make of itself in the test suite |

Nothing under `data-raw/` is part of the installed package: to run any of it, clone the repository.

### The validation study, file by file

| File | What it is |
|---|---|
| `data-raw/validation/run_study.R` | Runs the whole study: every scenario, every seed, every comparator |
| `data-raw/validation/comparator_settings.R` | The settings every comparator is measured at, and the grounds for each |
| `data-raw/validation/README.md` | How to run it, every scenario, and every output file |
| `data-raw/validation/HANDOVER.md` | Methods, decisions, results and limitations, round by round |
| `data-raw/validation/outbreak_realism_literature.md` | The literature the EpiSODIC Generator is based on, source by source |
| `data-raw/validation/results/*.csv` | The study's results. Those named `*_0.30.0.old.*` are of an earlier study, on a former generator, and are kept as history |
| `data-raw/validation/table_results.R` | The results table (`results/table_results_<version>.*`: CSV, HTML, Word, PNG) |
| `data-raw/validation/size_filter.R` | Restricting the evaluation to a minimum outbreak size, shared by the table and the figures |
| `data-raw/abstract_escmid_2027/figure2_precision.R` | Figure 2: outbreaks found against precision, with F2 contours |
| `data-raw/abstract_escmid_2027/figure3_coverage.R` | Figure 3: outbreaks found by size, and false alarms per run |
| `data-raw/abstract_escmid_2027/figure_recall.R` | Outbreaks found, strict and on recall only |
| `data-raw/abstract_escmid_2027/chance_reference.R` | The chance reference: as many alarms as EpiSODIC, at random places and weeks |

The main analysis is over outbreaks of 3 or more cases; every script takes a minimum outbreak size, and size 2 gives the supplementary versions over every generated outbreak.

## The EpiSODIC Generator

The study measures detection on simulated case histories with outbreaks of known size, place and time, drawn by `episodic_generator()` (`R/simulate_outbreaks.R`), the package's only outbreak generator. Its generative model encodes no detector's trigger condition, and it is literature-informed. The size and duration of an outbreak follow its setting and pathogen, from outbreak surveillance; `episodic_generator_parameters()` gives the source of every figure and marks the assumed ones. An outbreak begins in its pathogen's season. Where it happens and how far it spreads, over wards, institutions and municipalities, follows 20 published sources on how outbreaks are reported to spread: national registries and surveillance systems of hospital, long-term care and food-related outbreaks, a database of 1,430 published hospital outbreaks, genomic surveillance within single hospitals and across regions, and case definitions for community clusters. A healthcare-associated outbreak stays at one institution, begins on one ward and spans more as it grows, and reaches another institution only by patient transfer; a community outbreak is a point source in one area, or dispersed over the region as clusters found by typing are. No source gives the rates of that spread as a distribution, so those rates are modelling choices, stated as such.

Every parameter is documented with the function (`?episodic_generator`). Each element of the model against its sources is in [What the generated outbreaks are based on](https://msberends.github.io/EpiSODIC/articles/detection-validation.html#what-the-generated-outbreaks-are-based-on); what was extracted from each source, and what was not, in `data-raw/validation/outbreak_realism_literature.md`. One seed always gives the same history.

The EpiSODIC Generator serves other purposes as well, such as testing another method, training a model or teaching:

```r
cases <- episodic_generator(n_rows = 2000, n_outbreaks = 10, seed = 1)
```

[Simulating outbreaks](https://msberends.github.io/EpiSODIC/articles/outbreak-simulation.html) describes this, and [`generator_results.md`](data-raw/abstract_escmid_2027/generator_results.md) sets what it returns against outbreak surveillance.

### References for the EpiSODIC Generator

How outbreaks spread:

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

Size and duration, besides numbers 2, 7, 9 and 20 above:

21. Cheng HY, Chen WC, Chou YJ, Huang ASE, Huang WT. Containing influenza outbreaks with antiviral use in long-term care facilities in Taiwan, 2008-2014. *Influenza Other Respir Viruses* 2018;12(2):287-92. doi:10.1111/irv.12536
22. Conners EE, Miller AD, Balachandran N, Robinson BM, Benedict KM. Giardiasis outbreaks - United States, 2012-2017. *MMWR Morb Mortal Wkly Rep* 2021;70(9):304-7. doi:10.15585/mmwr.mm7009a2
23. Djuretic T, Wall PG, Brazier JS. *Clostridium difficile*: an update on its epidemiology and role in hospital outbreaks in England and Wales. *J Hosp Infect* 1999;41(3):213-8. doi:10.1016/s0195-6701(99)90018-x
24. Lopman BA, Adak GK, Reacher MH, Brown DWG. Two epidemiologic patterns of norovirus outbreaks: surveillance in England and Wales, 1992-2000. *Emerg Infect Dis* 2003;9(1):71-7. doi:10.3201/eid0901.020175
25. Marus JR, Magee MJ, Manikonda K, Nichols MC. Outbreaks of *Salmonella enterica* infections linked to animal contact: demographic and outbreak characteristics and comparison to foodborne outbreaks - United States, 2009-2014. *Zoonoses Public Health* 2019;66(4):370-6. doi:10.1111/zph.12569
26. Paphitis K, Achonu C, Callery S, et al. Beyond flu: trends in respiratory infection outbreaks in Ontario healthcare settings from 2007 to 2017, and implications for non-influenza outbreak management. *Can Commun Dis Rep* 2021;47(5/6):269-75. doi:10.14745/ccdr.v47i56a04
27. Wikswo ME, Roberts V, Marsh Z, et al. Enteric illness outbreaks reported through the National Outbreak Reporting System - United States, 2009-2019. Clin Infect Dis 2022;74(11):1906-13. doi:10.1093/cid/ciab771

## Reproducing the study

Every version of the study is tagged in this repository; version 0.30.0 is tag `v0.30.0`. Clone the repository and check out the tag:

```bash
git clone https://github.com/msberends/EpiSODIC.git
cd EpiSODIC
git checkout v0.30.0
```

### One history of the study

The study of version 0.30.0 uses six outbreaks per history, four years of history before a 26-week evaluation window, and a last weekly run on 28 June 2026. Its seeds start at 103 (`data-raw/validation/study_seeds.csv` holds every range used). From the repository root, the history of any one seed is:

```r
pkgload::load_all()                      # or library(EpiSODIC), installed from the same tag

last_run <- as.Date("2026-06-28")
first_run <- last_run - 7 * 25           # 26 weekly runs
cases <- episodic_generator(
  n_rows = NULL,                         # the volume of the synthetic region
  n_outbreaks = 6,
  start_date = first_run - 4 * 365,      # four years of history
  end_date = last_run,
  onset_window = c(first_run, last_run - 28),
  paired = TRUE,                         # outbreaks and background drawn apart
  seed = 103
)

# What every method is measured against: each outbreak, and by
# `outbreak_id` each case that belongs to one.
episodic_generator_outbreaks(cases)
```

For each seed this gives exactly the outbreaks the study evaluates, and the cases, without their `outbreak_id`, are the input to every method alike, EpiSODIC and comparators.

### The whole study

From the repository root:

```bash
EPISODIC_VALIDATION_WORKERS=8 Rscript data-raw/validation/run_study.R
Rscript data-raw/abstract_escmid_2027/chance_reference.R data-raw/validation/results 50
Rscript data-raw/validation/table_results.R        # outbreaks of 3 or more cases
Rscript data-raw/validation/table_results.R 2      # every outbreak (supplementary)
Rscript data-raw/validation/table_results.R 3 full # every setting and lattice level (supplementary)
Rscript data-raw/abstract_escmid_2027/figure2_precision.R
Rscript data-raw/abstract_escmid_2027/figure3_coverage.R
Rscript data-raw/abstract_escmid_2027/figure_recall.R
Rscript data-raw/abstract_escmid_2027/figure_board.R
```

`EPISODIC_VALIDATION_WORKERS` sets the number of parallel workers; the results do not depend on it. It names every missing package before it starts, and started again after an interruption it goes on where it stopped. It writes the full result of every scenario to `data-raw/validation/results/raw/`, which the table, the figures and the chance reference read. Those files are committed, so the table and figures can be made again without running the study; the whole folder, with each seed's result separately, is also attached to the [GitHub release](https://github.com/msberends/EpiSODIC/releases) of each study version. The table's PNG needs the `webshot2` package and Chrome or Chromium. Version 0.30.0 was run on R 4.6.2.

## Licence

GPL-2.
