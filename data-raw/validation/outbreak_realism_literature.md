# How real outbreaks are sized and spread: literature for the generator

Working notes for the representativeness appendix of the validation
study, and the evidence the generator's outbreak model is to be built
on. Started 12 December 2026, for 0.28.0.

## Why this exists

The 0.27.1 study's generator (`episodic_synthetic_generated_outbreaks()`
in `R/cases_synthetic.R`) draws an outbreak's number of places
log-uniformly between 1 and 20, capped at its number of cases,
independently of its size and its pathogen, and draws nursing-home and
community places by weight from the whole region, without neighbourhood.
As a result 40 of the 47 outbreaks under 5 cases, and 116 of all 204
outbreaks, span more than one place or institution. In infection
prevention practice small outbreaks scattered over several institutions
are exceptional, and pathogen-dependent: five MRSA cases over two to four
institutions do not call for action, three Legionella cases over three
institutions do. The generator's spread is therefore to be rebuilt on
published evidence, which this file collects.

The same study showed that every generated outbreak is in excess of the
true expected background at its own places (alpha 0.05, 0.01 and 0.001
alike), so the labelling as such follows the WHO definition; the defect
is the spread. Decided criterion for the rerun: an outbreak is in excess
when background plus its cases exceeds the one-sided Poisson upper
quantile of the true expected background over its own span, alpha 0.05
primary, 0.01 and 0.001 as sensitivity analyses.

## Sources and what they give

Status per source: **extracted** (numbers taken from the full text or
data), **abstract only**, or **to read**.

### Hospital outbreaks: size and duration by pathogen

**Hurford A, Lin AL, Wu J. Determinants of the final size and case rate
of nosocomial outbreaks. PLOS ONE 2015;10(9):e0138216.
doi:10.1371/journal.pone.0138216.** Extracted, from the article's own
data (S1 Dataset, CC BY 4.0, in `data-raw/literature/hurford_2015/`;
summary by `data-raw/literature/hurford_2015_summary.R`). 1,430 published
hospital outbreaks from the Worldwide Database for Nosocomial Outbreaks,
1956 to 2011, with a patient count.

| Pathogen | Outbreaks | Patients, median [IQR] | Under 3 | Under 5 | Duration, days, median [IQR] |
|---|---|---|---|---|---|
| All | 1,430 | 15 [7-31] | 2% | 11% | 153 [61-365] |
| Acinetobacter | 168 | 17 [9-38] | 1% | 4% | 186 [92-365] |
| C. difficile | 50 | 37 [16-73] | 0% | 2% | 151 [92-289] |
| E. coli | 38 | 16 [8-25] | 5% | 16% | 31 [31-152] |
| Enterobacter | 62 | 13 [7-23] | 0% | 11% | 120 [61-244] |
| Enterococci | 116 | 18 [10-34] | 1% | 7% | 153 [92-372] |
| Hepatitis B | 85 | 9 [6-26] | 7% | 19% | 214 [92-396] |
| Hepatitis C | 85 | 9 [4-19] | 7% | 26% | 242 [92-488] |
| Klebsiella | 79 | 15 [8-36] | 0% | 4% | 181 [92-350] |
| Legionella | 55 | 8 [4-16] | 7% | 33% | 120 [61-365] |
| P. aeruginosa | 144 | 11 [6-26] | 3% | 12% | 151 [62-321] |
| Salmonella | 77 | 25 [11-43] | 1% | 6% | 61 [31-212] |
| Serratia | 116 | 17 [9-33] | 0% | 6% | 153 [90-304] |
| S. aureus (incl. MRSA) | 268 | 15 [8-38] | 1% | 7% | 184 [90-396] |
| Streptococcus | 87 | 9 [5-15] | 3% | 24% | 61 [31-152] |

Limits: these are published outbreaks. Whether publication selects on
size is not known from these data and is not assumed here; the shares
under 3 and 5 cases are reported as found. Durations are recorded at month resolution. The number of
wards or institutions per outbreak is not recorded; the paper states that
the type of institution was not analysed.

**Woudt SHS, Schoffelen AF, Frakking FNJ, et al. Description of a
nationwide structure for monitoring nosocomial outbreaks of (highly
resistant) microorganisms in the Netherlands: characteristics of
outbreaks in 2012-2021. Antimicrob Resist Infect Control 2023;12:143.
doi:10.1186/s13756-023-01350-9.** Extracted (Results and Tables 2-3, read
verbatim; the remainder of the article not yet read). The Dutch SO-ZI/AMR
registry: 463 outbreaks, 353 in 95 hospitals and 110 in 80 long-term
care facilities. Notification on professional judgement when an outbreak
threatens continuity of care or transmission continues despite control
measures; no minimum number of patients; molecular confirmation not
required. Patients per outbreak, median (range), Table 3, where reported
(186 of 353 hospital outbreaks):

| Microorganism | Hospital | n | Long-term care | n |
|---|---|---|---|---|
| S. aureus (MRSA not separated) | 3 (1-18) | 48 | 4 (1-42) | 35 |
| E. faecium (VRE) | 9 (2-483) | 64 | - | 0 |
| ESBL Enterobacterales | 14 (4-27) | 16 | 4 (4-4) | 1 |
| CPE | 2 (2-6) | 3 | 4 (2-6) | 2 |
| Other Enterobacterales | 6 (4-31) | 8 | 6 (4-8) | 2 |
| Acinetobacter | 5 (0-12) | 4 | - | 0 |
| P. aeruginosa | 5 (2-50) | 10 | - | 0 |
| C. difficile | 8 (5-151) | 9 | - | 0 |
| Norovirus | 9 (2-74) | 14 | - | 0 |
| SARS-CoV-2 | 15 (0-34) | 10 | 16 (11-20) | 2 |

Durations (Table 3) are months from notification to closure, medians
1.0 to 2.5 months in hospitals; they measure the registry's handling, not
the span of cases. The number of wards per outbreak, and outbreaks
spanning or spreading to other institutions, are not reported; only ICU
involvement is (for example P. aeruginosa 85%, E. faecium 38%, S. aureus
19%, none for viral outbreaks).

What it adds: per-microorganism sizes from a national registry, which
differ by microorganism (hospital medians from 2 for CPE and 3 for
S. aureus to 9 for E. faecium and norovirus and 14 for ESBL). Its
S. aureus median (3) is lower than in the published series of Hurford et
al. (15); the reasons are not known from these data (period, setting,
notification criteria, the 53% of hospital outbreaks with a reported
size) and are not assumed. Each notification is one institution's
outbreak.

**Hansen S, et al. (with Gastmeier P and Vonberg RP) on unit closure
during nosocomial outbreaks, PMC7132518; full citation to verify.**
Abstract only: 194 of 1,561 published outbreaks led to some unit
closure, median 14 days.

**How outbreaks can contribute to prevention of nosocomial infection:
analysis of 1,022 outbreaks (Gastmeier P, Hansen S, et al.; author order
to verify). Infect Control Hosp Epidemiol 2005;26(4):357-61.
doi:10.1086/502552.** Abstract only: sources of outbreaks (patients 25.7%,
equipment 11.9%, environment 11.6%, staff 10.9%, unclear 28.3%). Full
text to read for ward information.

**Harris JP, Adams NL, Lopman BA, Allen DJ, Adak GK. The development of
web-based surveillance provides new insights into the burden of
norovirus outbreaks in hospitals in England. Epidemiol Infect
2014;142(8):1590-8. doi:10.1017/S0950268813002896.** Extracted (Methods,
Results, Tables 1-2, read verbatim). The Hospital Norovirus Outbreak
Reporting System (HNORS), England, January 2009 to December 2011: 3,980
outbreaks (69% laboratory-confirmed). Outbreak: two or more cases in a
ward or bay; over when no new case for more than 7 days. Patients per
outbreak median 9 (IQR 6-14, range 0-110); staff median 2 (IQR 0-4);
duration median 6 days (IQR 4-10, range 1-59); ward or bay closure
median 8 days. The unit of report is the ward: an outbreak affecting
several units was reported as one report per unit, so the number of
wards per outbreak is not reported, and outbreaks across hospitals are
not reported. For comparison, the preceding national surveillance
(GSURV, 1992-2008, 1,817 outbreaks): median 15 people (IQR 9-24, range
2-719), duration median 8 days (IQR 5-13).

**ARHAI Scotland. 2024 Annual Report (NHS National Services Scotland,
published 14 October 2025), chapter Incidents and outbreaks, pp. 43-45.**
Extracted (text of the full report). 173 healthcare infection incidents
and outbreaks reported in 2024, excluding those where COVID-19,
influenza, RSV or norovirus was the sole pathogen; 149 with one or more
confirmed patient cases, of which 52 involved a single patient (reported
as incidents); 24 with no patient case. Sizes per outbreak and wards per
outbreak are not reported in the text (organism shares are given in a
figure not extracted). Two incidents spanned several boards, both linked
to contaminated products and led by UKHSA: Ralstonia pickettii in saline
(one Scottish case) and Burkholderia cenocepacia in carbomer eye
products (12 cases from 6 health boards).

### Long-term care: norovirus

**Calderwood LE, Wikswo ME, Mattison CP, et al. Norovirus outbreaks in
long-term care facilities in the United States, 2009-2018: a decade of
surveillance. Clin Infect Dis 2022;74(1):113-9. doi:10.1093/cid/ciab808.**
Extracted (Table 2). 13,092 outbreaks, 416,284 cases. Outbreak defined
as 2 or more cases with a common exposure. Cases per outbreak median 25
(IQR 13-41); duration first to last onset median 10 days (IQR 6-16);
attack rate residents 29.0% (16.4-44.6), staff 10.9% (4.0-22.0); 90.4%
person-to-person. Facilities are not identified, so spread between
facilities is not reported; the unit of report is one facility.

### Community: Legionella

**UK Health Security Agency. Legionnaires' disease: case definitions.**
A community cluster is two or more cases linked by a common setting, or
living, working or visiting within 6 km of each other, with onsets in a
2 to 10 day exposure window. Read from the guidance page. Supports
point-source outbreaks that are scattered over places but coherent in
space.

**ECDC Legionnaires' disease outbreak investigation toolbox.** A cluster
is cases possibly linked in space and time; the time window is set by the
outbreak control team (days for a focused release, weeks to months for a
broad community area). No fixed radius.

### Foodborne outbreaks

**EFSA and ECDC. The European Union One Health 2024 Zoonoses Report.
EFSA J 2025. doi:10.2903/j.efsa.2025.9759.** Abstract only: 6,558
foodborne outbreaks, 62,481 cases in 2024 (mean 9.5 per outbreak, our
arithmetic); Salmonella, norovirus and Campylobacter most common. The
household versus general outbreak split and sizes are in the full report,
to read.

**Friesema IHM, et al. Registratie voedselgerelateerde uitbraken in
Nederland, 2023. RIVM-rapport 2024-0098.** Extracted (Tables 3.1, 3.2,
3.4, 3.5, B.2). A food-related outbreak is two or more people ill after
the same food. 911 outbreaks with 3,500 ill in 2023, mean 3.8 per
outbreak (2018-2023: 3.4 to 4.2; NVWA registrations 2003-2023: 3.4 to
10.0). Size (Table 3.2): 2-4 ill 757 (83.1%), 5-9 111 (12.2%), 10-14 23
(2.5%), 15-19 8 (0.9%), 20-24 3 (0.3%), 25-34 5 (0.5%), 35 or more 4
(0.4%); the share with 2-4 ill was 86% in 2021 and 83% in 2022. A
pathogen was identified in 32 of 911 outbreaks (3.5%; Table 3.4):
Salmonella 14 outbreaks with 235 ill, norovirus 7 with 178, Campylobacter
7 with 34, STEC 1 with 15, rotavirus 1 with 7, two pathogens 2 with 34.
Place of preparation (Table 3.5): restaurant 70.8%, cafeteria or
take-away 12.2%, home 7.1%, shop or factory 5.2%, catering 1.1%
(four of the 20 outbreaks with 15 or more ill). Geographic spread of the
ill is not reported.

What it adds for a laboratory-based system: most registered food-related
outbreaks are small and from one point of preparation, and in 96.5% no
pathogen was identified, so they would not appear in laboratory data at
all. Those that do (Salmonella, Campylobacter, STEC) are fewer and
larger in this registration.

### Laboratory-confirmed community clusters (whole-genome sequencing)

**Prospective Salmonella Enteritidis surveillance and outbreak detection
using whole genome sequencing, Minnesota 2015-2017 (PMC7689598; full
citation to verify).** Abstract only: median cluster size 2 cases for
WGS-defined clusters against 4 for PFGE-defined ones; WGS clusters
lasted a median 27 days less.

**Comparing MLVA with WGS as typing method for Salmonella Enteritidis
surveillance in the Netherlands, January 2019 to March 2020
(PMC9603844; full citation to verify).** Abstract only: WGS clusters
median 3 isolates (range 2-39).

**England, Public Health England (Epidemiol Infect 2018, operational
burden of WGS cluster detection for S. Enteritidis and Typhimurium; full
citation to verify).** Abstract only: clusters classed by geographic
reach as local, regional (one PHE centre area, several health protection
teams) or national (several centre areas).

What these add: laboratory-confirmed foodborne clusters defined by WGS
are small (medians 2 and 3), are sought across the whole surveillance
area, and have their geographic reach recorded as a property (local,
regional, national). How reach is distributed by size is not in the
abstracts; to extract.

### Spread between institutions

No source found yet that reports how often outbreaks involve more than
one institution, by size or pathogen. What exists is case reports (for
example, a Dutch KPC-producing K. pneumoniae outbreak in 2013 spreading
from a hospital to one nursing home through a patient transfer, with four
further transmissions) and patient-transfer network models of MRSA,
C. difficile and CPE (Sewell et al. 2019; Huang et al. 2010), which
quantify contribution to prevalence rather than outbreak spread.

## Findings so far

1. Hospital and long-term care outbreaks are reported per institution.
   No registry or review found reports multi-institution spread as an
   outbreak characteristic; where it occurs it is through patient
   transfer and is reported as individual events.
2. Outbreak sizes differ by microorganism and between sources
   (SO-ZI/AMR S. aureus median 3 in hospitals; Hurford et al., published
   outbreaks, median 15 overall and 11% under 5 cases). Why the sources
   differ is not known and is not assumed. Which source the generator's
   sizes follow, per pathogen, is a choice to be stated and justified in
   the appendix, with the other reported beside it.
3. Point-source community outbreaks (Legionella, foodborne) may involve
   several places, but within a coherent area (Legionella: 6 km).
4. Durations: norovirus in long-term care about 10 days (first to last
   onset), in English hospital wards 6 days; healthcare-associated
   bacterial outbreaks months.
5. Norovirus in hospitals is recorded per ward (HNORS): median 9
   patients. Spread over several wards is not measured there, because
   each affected unit is reported separately.
6. Outbreaks crossing health boards in Scotland in 2024 were the two
   linked to contaminated products: a source of small outbreaks that
   are scattered by nature, alongside Legionella and foodborne point
   sources.
7. Registered food-related outbreaks in the Netherlands are mostly 2-4
   ill (83%), from one place of preparation, and rarely have an
   identified pathogen (3.5%).

## Still to find

- The number of wards per hospital outbreak (Gastmeier 2005 full text;
  outbreak series reporting single-ward versus multi-ward).
- How often hospital or long-term care outbreaks reach a second
  institution, by pathogen.
- Foodborne outbreaks in laboratory data: sizes and geographic spread of
  laboratory-confirmed Salmonella, Campylobacter and STEC clusters (e.g.
  WGS-defined clusters), where the ill live rather than where they ate.
- The ARHAI Scotland organism figure (p. 44) and earlier ARHAI reports
  for sizes; German state reports (e.g. NRW, nosocomial outbreaks under
  section 6(3) IfSG) for size per pathogen.
- Community respiratory clusters (RSV, influenza): whether a cluster of
  this kind is an outbreak in this sense at all, or seasonal activity
  that MEM handles.
- Size distributions from a Dutch or European registry with per-outbreak
  data, if any is public.
