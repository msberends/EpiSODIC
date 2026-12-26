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

**Unit closure during nosocomial outbreaks, J Hosp Infect
2007;65(4):348-53, PMC7132518 (authors not confirmed; listed here
earlier as Hansen S, Gastmeier P, Vonberg RP et al.).** Abstract only: 194 of 1,561 published outbreaks led to some unit
closure, median 14 days.

**Gastmeier P, Stamm-Balderjahn S, Hansen S, Nitzschke-Tiemann F,
Zuschneid I, Groneberg K, Rüden H. How outbreaks can contribute to
prevention of nosocomial infection: analysis of 1,022 outbreaks. Infect
Control Hosp Epidemiol 2005;26(4):357-61. doi:10.1086/502552.** Abstract
only: published outbreaks 1966 to 2002; sources of outbreaks (patients
25.7%, equipment 11.9%, environment 11.6%, staff 10.9%, not identified
37%); mode of transmission unclear in 28.3%. Full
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
EFSA J 2025;23(12):e9759. doi:10.2903/j.efsa.2025.9759.** Abstract only: 6,558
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

**Rounds JM, Taylor AJ, Eikmeier D, et al. Prospective Salmonella Enteritidis surveillance and
outbreak detection using whole genome sequencing, Minnesota 2015-2017.
Epidemiol Infect 2020;148:e254. doi:10.1017/S0950268820001272.
PMC7689598.** Abstract only: median cluster size 2 cases for
WGS-defined clusters against 4 for PFGE-defined ones; WGS clusters
lasted a median 27 days less.

**Pijnacker R, van den Beld M, van der Zwaluw K, et al. Comparing multiple locus variable-number tandem
repeat analyses with whole-genome sequencing as typing method for
Salmonella Enteritidis surveillance in the Netherlands, January 2019 to
March 2020. Microbiol Spectr 2022;10(5):e0137522.
doi:10.1128/spectrum.01375-22. PMC9603844.** Abstract only: WGS clusters
median 3 isolates (range 2-39).

**Mook P, Gardiner D, Verlander NQ, et al. Operational burden of implementing Salmonella
Enteritidis and Typhimurium cluster detection using whole genome
sequencing surveillance data in England: a retrospective assessment.
Epidemiol Infect 2018;146(11):1452-60. doi:10.1017/S0950268818001589.** Abstract only: clusters classed by geographic
reach as local, regional (one PHE centre area, several health protection
teams) or national (several centre areas).

What these add: laboratory-confirmed foodborne clusters defined by WGS
are small (medians 2 and 3), are sought across the whole surveillance
area, and have their geographic reach recorded as a property (local,
regional, national). How reach is distributed by size is not in the
abstracts; to extract.

### Spread over wards and institutions

**Engelen DLHH, Murk JL, Weterings VATC, Schmitt H, Diederen BMW, van
Arkel ALE, Verweij JJ, van den Bijllaardt W, Tjhie JHT, Stohr JJJM.
Regional VRE surveillance using routine centralised, multicentre whole
genome sequencing. PLoS One 2026;21(6):e0334734.
doi:10.1371/journal.pone.0334734.** Extracted (Methods, Results, Table 2,
read verbatim; supplementary tables not read). Five hospitals in
North-Brabant and Zeeland (1.7 million people), January 2022 to August
2023: 57 patients with newly detected VREfm, 38 in three genomic
clusters (20 or fewer allelic differences). Probable intrahospital
transmission: same hospital and ward within one month; probable
interhospital: clonal isolates in two hospitals with intrahospital
transmission in both. Intrahospital transmission in 37 of 38 clustered
cases, interhospital in 3 of 38. The clusters:

| Cluster | Patients | Hospitals | Wards |
|---|---|---|---|
| C1 | 26 | 3 | six wards in hospital C (19 patients); neurology wards in hospitals A and B |
| C2 | 6 | 1 | one (geriatrics) |
| C3 | 6 | 1 | not reported |

C1 ran from February to November 2022. The article's per-hospital counts
for C1 do not add up to 26 (19 + 7 + 2), which it does not explain.

**Huang SS, Yokoe DS, Stelling J, Placzek H, Kulldorff M, Kleinman K,
O'Brien TF, Calderwood MS, Vostok J, Dunn J, Platt R. Automated detection
of infectious disease outbreaks in hospitals: a retrospective cohort
study. PLoS Med 2010;7(2):e1000238. doi:10.1371/journal.pmed.1000238.**
Extracted (Abstract, Methods, Results, read verbatim; Tables 2-4 are
images, not read). One 750-bed hospital, Boston, 2002-2006, a
space-time permutation scan over all organisms: 59 clusters of 2 to 27
patients (median 4, mean 6). Located by antimicrobial resistance profile
41%, ward 29%, service 13%, hospital-wide 17%; "71% of clusters were
identified by spatial characteristics other than traditional ward-based
location, including groups of wards and services that shared patients".
The number of wards per cluster is not reported. Infection control had
identified 3 of the 59.

**Sundermann AJ, Chen J, Kumar P, et al. Whole-genome sequencing
surveillance and machine learning of the electronic health record for
enhanced healthcare outbreak detection. Clin Infect Dis
2022;75(3):476-82. doi:10.1093/cid/ciab946.** Extracted in part (Abstract,
Table 2, read verbatim; the remainder not read). One hospital (UPMC
Presbyterian), November 2016 to November 2018: 2,752 patient isolates,
99 genomic clusters with 297 patients (mean 3.0, our arithmetic), range
2 to 14. Units per cluster are not reported. Rows of Table 2 include
clusters involving an embedded 32-bed chronic care facility with
frequent transfers (11 clusters, 38 patients, 2 to 9 per cluster) and
clusters on an ICU (12 clusters, 57 patients, 2 to 14). A follow-up
preprint (medRxiv, doi:10.1101/2024.09.19.24313985; not read, access
refused) reports 172 outbreaks with 476 patients (range 2-16) in
2021-2023, per a search summary.

**Sundermann AJ, Miller JK, Marsh JW, et al. Automated data mining of the
electronic health record for investigation of healthcare-associated
outbreaks. Infect Control Hosp Epidemiol 2019;40(3):314-9.
doi:10.1017/ice.2018.343.** Extracted (Table 1). Nine investigated
outbreaks at one hospital, 2011-2016, 13 genomic clusters of 2 to 28
patients (sizes 2, 2, 2, 2, 2, 3, 3, 4, 5, 7, 8, 9, 28). Routes: shared
endoscopes or procedures (ERCP, bronchoscopes, gastroscope) in 7
clusters, which link patients across units by the device rather than by
the ward; a unit (ICUs, floors) in 6.

**Forde BM, et al. Clinical implementation of routine whole-genome
sequencing for hospital infection control of multi-drug resistant
pathogens. Clin Infect Dis 2023;76(3):e1277-84. doi:10.1093/cid/ciac726.** Abstract only (full text refused):
three tertiary hospitals in Brisbane, April 2017 to July 2021, 2,660
isolates (CPE 293, ESBL 1,309, MRSA 620, VRE 433); 33% of isolates in 76
clusters, of which 43 were contained to the three hospitals.

**Merrick R, McKerr C, Song J, Donnelly K, Gerrard R, Morgan M,
Williams C, Craine N. Transferring inpatients between wards drives large
nosocomial COVID-19 outbreaks, Wales, 2020-22: a matched case-control
study using routine and enhanced surveillance data. J Hosp Infect
2024;145:1-10. doi:10.1016/j.jhin.2023.11.014. PMID 38081454.** Abstract only: three acute hospitals, 170 outbreaks
(median 5 cases, IQR 2-9); wards with 35 or more inter-ward transfers in
the preceding fortnight were more likely to have a large outbreak
(adjusted OR 9.08, 95% CI 2.5-33).

**Patient-transfer networks between institutions.** Case reports and
models: a Dutch KPC-producing K. pneumoniae outbreak in 2013 spreading
from a hospital to one nursing home through a transfer, with four
further transmissions (Weterings V, Zhou K, Rossen JW, et al. Eur J Clin
Microbiol Infect Dis 2015;34(8):1647-55. doi:10.1007/s10096-015-2401-2;
the earlier note gave PMC6907261, which is not confirmed to be this
article); transfer-network models of MRSA,
C. difficile and CPE (Sewell et al. 2019; Huang et al. 2010) quantify
contribution to prevalence rather than outbreak spread; a regional
CR K. pneumoniae outbreak (Chicago region, 2008) in which genomic and
transfer data together traced inter-facility spread, with a nursing
home as an early bridge (Snitkin ES, Won S, Pirani A, et al. Integrated genomic and
interfacility patient-transfer data reveal the transmission pathways of
multidrug-resistant Klebsiella pneumoniae in a regional outbreak. Sci
Transl Med 2017;9(417):eaan0093. doi:10.1126/scitranslmed.aan0093; the
"small subset of transfers" given here earlier is not confirmed for
this article); and NDM K. pneumoniae in Michigan, 72 patients exposed
to 47 facilities, a source facility inferred for 66 of 70 non-index
cases, 35 by intra-facility and 31 by inter-facility transmission per
the preprint (Wan T, McNamara S, Brennan B, Pirani A, et al. Genomic
inference of sites of transmission during regional spread of blaNDM
Klebsiella pneumoniae in Michigan. Nat Commun 2026;17:4154.
doi:10.1038/s41467-026-70839-9; the "64 independent transmissions"
given here earlier is not confirmed).

## Sizes and durations for `episodic_simulate_outbreaks()` (0.30.0)

Read on 25 December 2026 for `data-raw/outbreak_parameters.R`, which
derives the table the package ships. The validation study's generator
uses none of these.

**Paphitis K, Achonu C, Callery S, et al. Can Commun Dis Rep
2021;47(5/6):269-75. doi:10.14745/ccdr.v47i56a04.** Extracted (full text,
Tables 1-3). Confirmed respiratory outbreaks in Ontario hospitals and
long-term care or retirement homes, September 2007 to August 2017: 9,870.
Two cases within 48 hours with a link, one of them laboratory-confirmed,
or three without confirmation. Patients and residents only. Duration is
from first to last onset.

| | Outbreaks | Cases | Attack rate, %, median [IQR] | Days, median [IQR] |
|---|---|---|---|---|
| Influenza, hospital | 401 | 2,296 | 16 [10-24] | 5 [3-8] |
| Influenza, long-term care | 2,900 | 41,125 | 15 [9-24] | 8 [5-12] |
| RSV, hospital | 70 | 415 | 18 [11-28] | 10 [5-16] |
| RSV, long-term care | 560 | 7,628 | 17 [11-27] | 11.5 [6-18] |

Cases per outbreak are not reported; the mean follows from the counts.

**Cheng HY, Chen WC, Chou YJ, Huang ASE, Huang WT. Influenza Other Respir
Viruses 2018;12(2):287-92. doi:10.1111/irv.12536.** Extracted. 102
influenza outbreaks in long-term care in Taiwan, 2008 to 2014: median 12
patients (range 3-75), median 8 days (range 0-26).

**Wikswo ME, Roberts V, Marsh Z, et al. Clin Infect Dis
2022;74(11):1906-13. doi:10.1093/cid/ciab771.** Extracted (Table 3).
38,395 enteric outbreaks reported in the United States, 2009 to 2019,
etiology confirmed or suspected, every mode of transmission. Illnesses
per outbreak, median [IQR]: *Salmonella* 7 [3-17] (2,449 outbreaks),
*Campylobacter* 4 [2-7] (634), norovirus 22 [11-41] (22,820). Duration is
not reported. 82% of norovirus outbreaks (18,824) were in November to
April.

**Marus JR, Magee MJ, Manikonda K, Nichols MC. Zoonoses Public Health
2019;66(4):370-6. doi:10.1111/zph.12569.** Extracted (Table 2). Foodborne
*Salmonella* outbreaks with a laboratory-confirmed etiology, United
States, 2009 to 2014: median 14 [7-30] estimated primary ill (385
outbreaks), 9 [3-27] days (363). Outbreaks through animal contact lasted
a median of 99 days.

**Conners EE, Miller AD, Balachandran N, Robinson BM, Benedict KM. MMWR
2021;70(9):304-7. doi:10.15585/mmwr.mm7009a2.** Extracted. 111 giardiasis
outbreaks with 760 primary cases, United States, 2012 to 2017. Neither a
median size nor a duration is reported.

**Lopman BA, Adak GK, Reacher MH, Brown DWG. Emerg Infect Dis
2003;9(1):71-7. doi:10.3201/eid0901.020175.** Extracted (Tables, text).
1,877 laboratory-confirmed norovirus outbreaks in England and Wales, 1992
to 2000: median 21 persons affected (range 2-1,200), of whom a median of
2 (range 1-36) laboratory-confirmed; median 8 days. Geometric means with
confidence intervals per setting are pooled for the community. Medians
for hospitals 17 persons and 8 days, for residential facilities 23 and 9.

**Djuretic T, Wall PG, Brazier JS. J Hosp Infect 1999;41(3):213-8.
doi:10.1016/s0195-6701(99)90018-x.** Abstract only. 109 hospital outbreaks
of *C. difficile* in England and Wales with 1,625 people affected, median
11 days.

**McGeoch L, Stoker K, Rome M, et al. Epidemiol Infect 2026;154:e99.
doi:10.1017/S0950268826101770.** Partly read. RSV outbreaks in English
care homes, winter 2024/25: of 350 residents with an acute respiratory
infection in the homes that completed the questionnaire, 112 (32%) were
confirmed RSV cases.

**Murti M, Whelan M, Friedman L, et al. Can Commun Dis Rep
2018;44(9):201-5. doi:10.14745/ccdr.v44i09a03.** Abstract only. 256
influenza outbreaks with 1,586 patients in Ontario hospitals, 2012 to
2016. From the same system as Paphitis 2021 and within its period, so no
independent check on it.

Not found: the size or duration of *C. difficile* outbreaks in long-term
care, and the duration of *Campylobacter* and *Giardia* outbreaks. The
table marks these as assumed.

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
8. Genomic surveillance in single hospitals finds many small
   transmission clusters (UPMC: 99 clusters, 2 to 14 patients, mean 3.0;
   Boston: median 4). Clusters may link patients across wards through
   shared patients or services (Boston: 71% not located by a single
   ward) or through devices (UPMC: endoscopes in 7 of 13 investigated
   clusters).
9. In the one regional genomic study found (five Dutch hospitals, VRE),
   the two clusters of 6 patients each stayed in one hospital (one on a
   single ward, the other's ward not reported); the cluster of 26 spread
   over six wards and three hospitals; interhospital transmission was
   found in 3 of 38 clustered cases.

## Still to find

- A quantified distribution of wards per hospital outbreak by size: not
  found in any source so far; the Boston and UPMC studies come closest
  without reporting it. Candidates: the Engelen supplementary tables,
  the Queensland statewide genomic programme, Gastmeier 2005 full text.
- How often an outbreak reaches a second institution, by pathogen:
  one regional genomic study (Engelen 2026) and case reports only.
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
