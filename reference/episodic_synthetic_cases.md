# Generate Synthetic Outbreak Data

Produces several years of laboratory surveillance data for a fictional
northern-Netherlands region - eight hospitals, twenty long-term care
institutions and the region's municipalities - and injects six outbreaks
for the detectors to find. This is what powers
[`episodic_demo()`](https://msberends.github.io/EpiSODIC/reference/episodic_demo.md)
and the package's test suite, and it doubles as a worked example of the
shape your own data should have (see
[episodic_case_data](https://msberends.github.io/EpiSODIC/reference/episodic_case_data.md)).

## Usage

``` r
episodic_synthetic_cases(
  start_date = end_date - 5 * 365,
  end_date = Sys.Date(),
  seed = 1,
  outbreaks = TRUE,
  outbreak_offsets = NULL,
  pathogen_copies = 1L,
  generated_outbreaks = 0L,
  generated_window = NULL,
  baseline = list(),
  geography = "northern"
)
```

## Arguments

- start_date:

  First sample date to generate. Defaults to five years before
  `end_date` - Farrington needs four of them before it will compare
  anything against anything.

- end_date:

  Last sample date to generate. Defaults to today, so a demo built from
  this always shows current surveillance rather than whatever year the
  package was released in.

- seed:

  RNG seed, for reproducible demo data.

- outbreaks:

  Which outbreaks to inject: `TRUE` for all six (the default), `FALSE`
  for none, or a character vector of outbreak identifiers (`"RARE"`,
  `"WARD"`, `"LTC"`, `"PS"`, `"PROP"`, `"WAVE"`). A history with none
  injected is what a negative control needs: every alarm raised on it is
  a false one, which is the only clean way to measure an alarm rate.
  Each outbreak draws from the random stream whether or not it is kept,
  so a given seed always produces the same cases for a given outbreak
  regardless of which others were asked for.

- outbreak_offsets:

  Days to move outbreaks further back from `end_date`. All six are
  anchored to `end_date`, so by default they sit in the last few months
  of whatever window is generated - fine for a demo, wrong for a
  prospective evaluation, which needs them dispersed across the window
  instead. Either a single number applied to all of them, or a named
  vector giving days per outbreak identifier (any not named stays at 0).
  `NULL`, the default, leaves every outbreak anchored to `end_date`.

- pathogen_copies:

  How many independent copies of the eight endemic pathogens to
  generate, `1` for the eight alone. Copy `j` of a pathogen is named
  `"<pathogen> #j"` and drawn with the same seasonal profile, but
  independently, and no outbreak is seeded in it. This is for measuring
  how the false-alarm burden grows as an instance watches more
  pathogens: the cases of the first copy, and the outbreaks, are
  identical whatever the number of copies.

- generated_outbreaks:

  How many outbreaks to draw from a generative model that encodes no
  detector's trigger condition, on top of any of the six reference
  outbreaks: 2 to 60 cases, over 3 to 84 days, in a hospital, a
  long-term care facility or the community, of a pathogen that causes
  outbreaks in that setting, spread over wards, institutions and
  municipalities as published outbreaks spread (see the section on the
  evidence below). Their identifiers are `"G001"`, `"G002"` and so on,
  and the ground truth describes each by its size, duration, spread and
  excess over its baseline, so detection can be measured along each of
  those. Drawn from a random stream of their own, so for one seed the
  first `k` of them are the same whatever is asked for beyond them and
  whatever the baseline options. 0 (the default) for none.

- generated_window:

  The first and last day a generated outbreak may begin on, as two dates
  inside the window generated. `NULL` (the default) is the last half
  year less its final fortnight.

- baseline:

  Departures from the plain seasonal Poisson baseline, as a named list:
  `overdispersion` (a negative binomial size, `NULL` for Poisson),
  `trend` (relative change per year), `holidays` (fewer cases over a
  stylised Christmas and summer) and `season` (`"unimodal"`, or
  `"double"` for a second winter wave). The default, an empty list, is
  the baseline described above.

- geography:

  The synthetic region: `"northern"` (the default), modelled on the
  northern Netherlands, or `"metropolitan"`, one city and its hinterland
  with three large hospitals, forty-five long-term care institutions,
  twelve municipalities dominated by one, and about ten postcode areas
  instead of thirty.

## Value

A data frame satisfying
[`episodic_check_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_check_cases.md),
carrying the ground truth of what was injected as an attribute - see
[`episodic_synthetic_ground_truth()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_ground_truth.md).

## What it puts in

A seasonal Poisson baseline for eight endemic pathogens, deliberately
thin per place: a demo whose baseline keeps tripping the rule-based
detectors by coincidence buries the outbreaks it is meant to
demonstrate. Influenza A and RSV come in short winter waves of varying
size and timing, as they do in life, so the Moving Epidemic Method has
seasons to fit its thresholds and intensity bands to; the others rise
and fall gently through the year. Patients recur - roughly one case in
six is a repeat positive from a patient already in the data - so
deduplication and episode grouping have something to do.

On top of that, six outbreaks, sized from a single case to a regional
wave, each shaped for a different detector:

|  |  |  |
|----|----|----|
| **Outbreak** | **Shape** | **Found by** |
| Invasive meningococcal disease | one case | `rare_trigger` |
| Ward cluster | 3 cases, one ward, 12 days | `same_place` |
| Nursing home outbreak | 8 cases, one institution, 9 days | `same_place` |
| Point source | 14 cases, one ward, days apart | `same_place` |
| Propagated | 15 cases, four generations, 90 days | `same_place`, Rt |
| Regional wave | 144 cases, diffuse, 6 rising weeks | Farrington, MEM |

The regional wave is deliberately spread one case to a place: no
institution sees enough of it for a rule-based detector to notice, and
only the statistical baseline comparison finds it. That contrast - a
diffuse signal no amount of local vigilance would catch - is half the
reason the statistical detectors exist.

Outbreaks are anchored to `end_date` and clipped to the window you ask
for, so a short window returns a partial one rather than cases outside
the range you asked for.

## What it shares with what the detectors assume

Stated, because a detector measured on data built the way it expects
measures partly that. The default baseline draws Poisson counts around a
season that repeats smoothly from year to year, which is close to
Farrington's quasi-Poisson comparison with the same weeks of earlier
years, and gives the epidemic-shaped pathogens one winter wave a year,
which is the single epidemic per season the Moving Epidemic Method fits.
Its places are independent of one another and report every case at once.
The six reference outbreaks were each written for one detector, as the
table above says.

`baseline` breaks those assumptions one at a time (overdispersed counts,
a trend, holiday dips, a second winter wave), reporting delay is
simulated by
[`episodic_validate_detection()`](https://msberends.github.io/EpiSODIC/reference/episodic_validate_detection.md),
and `generated_outbreaks` draws outbreaks from a model that knows no
detector, with sizes and spreads running from well below every rule's
threshold to well above it.

## What was injected, as data

The result carries its own ground truth: which outbreaks were injected,
where and when each of them ran, and exactly which cases belong to
which. Read it with
[`episodic_synthetic_ground_truth()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_ground_truth.md).
Injected cases also carry a `PT-OUTBREAK-*` patient key, but that is a
convenience for a human reading a line list and not an interface:
anything measuring detection against what was injected takes the ground
truth, never a pattern match on a key.

## The evidence behind generated outbreaks

Where a generated outbreak happens and how far it spreads follows
published outbreak reports (see References): a healthcare-associated
outbreak stays at one institution, as registries and surveillance
systems report them, begins on one ward and spans more wards as it
grows, as genomic surveillance in hospitals finds, and reaches another
institution only by patient transfer, which grows likelier with size; a
community outbreak is a point source in one area, or, in one of five,
dispersed over the region, as laboratory-confirmed clusters found by
typing are. The rates of that spread are modelling choices, because no
source gives them as a distribution; size and duration are drawn to run
past every detector's threshold, not from a reported distribution.
[`vignette("detection-validation")`](https://msberends.github.io/EpiSODIC/articles/detection-validation.md)
gives each element of the model against its sources, and where the model
and the sources differ.

## References

ARHAI Scotland. Annual Report 2024, chapter Incidents and outbreaks. NHS
National Services Scotland; 2025.

Calderwood LE, Wikswo ME, Mattison CP, et al. Norovirus outbreaks in
long-term care facilities in the United States, 2009-2018: a decade of
surveillance. Clin Infect Dis 2022;74(1):113-9.
[doi:10.1093/cid/ciab808](https://doi.org/10.1093/cid/ciab808)

European Centre for Disease Prevention and Control. Legionnaires'
disease outbreak investigation toolbox. ECDC.
<https://legionnaires.ecdc.europa.eu/>

European Food Safety Authority, European Centre for Disease Prevention
and Control. The European Union One Health 2024 Zoonoses Report. EFSA J
2025;23(12):e9759.
[doi:10.2903/j.efsa.2025.9759](https://doi.org/10.2903/j.efsa.2025.9759)

Engelen DLHH, Murk JL, Weterings VATC, et al. Regional VRE surveillance
using routine centralised, multicentre whole genome sequencing. PLoS One
2026;21(6):e0334734.
[doi:10.1371/journal.pone.0334734](https://doi.org/10.1371/journal.pone.0334734)

Friesema IHM, et al. Registratie voedselgerelateerde uitbraken in
Nederland, 2023. RIVM-rapport 2024-0098. Bilthoven: RIVM; 2024.

Harris JP, Adams NL, Lopman BA, Allen DJ, Adak GK. The development of
web-based surveillance provides new insights into the burden of
norovirus outbreaks in hospitals in England. Epidemiol Infect
2014;142(8):1590-8.
[doi:10.1017/S0950268813002896](https://doi.org/10.1017/S0950268813002896)

Huang SS, Yokoe DS, Stelling J, et al. Automated detection of infectious
disease outbreaks in hospitals: a retrospective cohort study. PLoS Med
2010;7(2):e1000238.
[doi:10.1371/journal.pmed.1000238](https://doi.org/10.1371/journal.pmed.1000238)

Hurford A, Lin AL, Wu J. Determinants of the final size and case rate of
nosocomial outbreaks. PLoS One 2015;10(9):e0138216.
[doi:10.1371/journal.pone.0138216](https://doi.org/10.1371/journal.pone.0138216)

Merrick R, McKerr C, Song J, et al. Transferring inpatients between
wards drives large nosocomial COVID-19 outbreaks, Wales, 2020-22: a
matched case-control study using routine and enhanced surveillance data.
J Hosp Infect 2024;145:1-10.
[doi:10.1016/j.jhin.2023.11.014](https://doi.org/10.1016/j.jhin.2023.11.014)

Mook P, Gardiner D, Verlander NQ, et al. Operational burden of
implementing Salmonella Enteritidis and Typhimurium cluster detection
using whole genome sequencing surveillance data in England: a
retrospective assessment. Epidemiol Infect 2018;146(11):1452-60.
[doi:10.1017/S0950268818001589](https://doi.org/10.1017/S0950268818001589)

Pijnacker R, van den Beld M, van der Zwaluw K, et al. Comparing multiple
locus variable-number tandem repeat analyses with whole-genome
sequencing as typing method for Salmonella Enteritidis surveillance in
the Netherlands, January 2019 to March 2020. Microbiol Spectr
2022;10(5):e0137522.
[doi:10.1128/spectrum.01375-22](https://doi.org/10.1128/spectrum.01375-22)

Rounds JM, Taylor AJ, Eikmeier D, et al. Prospective Salmonella
Enteritidis surveillance and outbreak detection using whole genome
sequencing, Minnesota 2015-2017. Epidemiol Infect 2020;148:e254.
[doi:10.1017/S0950268820001272](https://doi.org/10.1017/S0950268820001272)

Snitkin ES, Won S, Pirani A, et al. Integrated genomic and interfacility
patient-transfer data reveal the transmission pathways of
multidrug-resistant Klebsiella pneumoniae in a regional outbreak. Sci
Transl Med 2017;9(417):eaan0093.
[doi:10.1126/scitranslmed.aan0093](https://doi.org/10.1126/scitranslmed.aan0093)

Sundermann AJ, Miller JK, Marsh JW, et al. Automated data mining of the
electronic health record for investigation of healthcare-associated
outbreaks. Infect Control Hosp Epidemiol 2019;40(3):314-9.
[doi:10.1017/ice.2018.343](https://doi.org/10.1017/ice.2018.343)

Sundermann AJ, Chen J, Kumar P, et al. Whole-genome sequencing
surveillance and machine learning of the electronic health record for
enhanced healthcare outbreak detection. Clin Infect Dis
2022;75(3):476-82.
[doi:10.1093/cid/ciab946](https://doi.org/10.1093/cid/ciab946)

UK Health Security Agency. Legionnaires' disease: case definitions.
UKHSA.
<https://www.gov.uk/government/publications/legionnaires-disease-clinical-case-definitions/legionnaires-disease-case-definitions>

Wan T, McNamara S, Brennan B, Pirani A, et al. Genomic inference of
sites of transmission during regional spread of blaNDM Klebsiella
pneumoniae in Michigan. Nat Commun 2026;17:4154.
[doi:10.1038/s41467-026-70839-9](https://doi.org/10.1038/s41467-026-70839-9)

Weterings V, Zhou K, Rossen JW, et al. An outbreak of colistin-resistant
Klebsiella pneumoniae carbapenemase-producing Klebsiella pneumoniae in
the Netherlands (July to December 2013), with inter-institutional
spread. Eur J Clin Microbiol Infect Dis 2015;34(8):1647-55.
[doi:10.1007/s10096-015-2401-2](https://doi.org/10.1007/s10096-015-2401-2)

Woudt SHS, Schoffelen AF, Frakking FNJ, et al. Description of a
nationwide structure for monitoring nosocomial outbreaks of (highly
resistant) microorganisms in the Netherlands: characteristics of
outbreaks in 2012-2021. Antimicrob Resist Infect Control 2023;12:143.
[doi:10.1186/s13756-023-01350-9](https://doi.org/10.1186/s13756-023-01350-9)

## See also

[`episodic_synthetic_ground_truth()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_ground_truth.md)
for what was injected,
[`episodic_check_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_check_cases.md)
to see what the requirements make of it, and
[`episodic_synthetic_cases_calibration()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_cases_calibration.md)
for many more clusters than a demo wants, to tune a configuration
against.

## Examples

``` r
cases <- episodic_synthetic_cases(
  start_date = as.Date("2025-01-01"), end_date = as.Date("2025-03-31")
)
nrow(cases)
#> [1] 421
head(cases)
#>                          patient_key sample_date receipt_date
#> 1                PT-Norovirus-000044  2025-01-01   2025-01-01
#> 2              PT-Influenza.A-000019  2025-01-01   2025-01-01
#> 3              PT-Influenza.A-000183  2025-01-01   2025-01-01
#> 4                      PT-RSV-000009  2025-01-01   2025-01-01
#> 5 PT-Clostridioides.difficile-000062  2025-01-01   2025-01-01
#> 6                PT-Norovirus-000098  2025-01-03   2025-01-03
#>                   pathogen care_line institution_key institution_display_name
#> 1                Norovirus    second         HOSP-07               Hospital G
#> 2              Influenza A    second         HOSP-01               Hospital A
#> 3              Influenza A     first           GP-15         De Fryske Marren
#> 4                      RSV     first          LTC-17           Zorgcentrum 17
#> 5 Clostridioides difficile     first           GP-14          Súdwest-Fryslân
#> 6                Norovirus    second         HOSP-05               Hospital E
#>   institution_type     municipality              ward        specialism   pc
#> 1         hospital             <NA> Internal Medicine Internal Medicine 7384
#> 2         hospital             <NA>         Neurology         Neurology 8870
#> 3  gp_municipality De Fryske Marren              <NA>              <NA> 8732
#> 4  ltc_institution             <NA>              <NA>              <NA> 9553
#> 5  gp_municipality  Súdwest-Fryslân              <NA>              <NA> 8741
#> 6         hospital             <NA>           Surgery           Surgery 8615
#>   sex age   source_key      lab_number
#> 1   F  33 SYN-00000001 LABSYN-00000001
#> 2   M  47 SYN-00000060 LABSYN-00000060
#> 3   F  38 SYN-00000061 LABSYN-00000061
#> 4   F  16 SYN-00000188 LABSYN-00000188
#> 5   M  56 SYN-00000208 LABSYN-00000208
#> 6   F  42 SYN-00000002 LABSYN-00000002
```
