# Results of the outbreak generator

What `episodic_simulate_outbreaks()` and `episodic_simulate_cases()`
return, set against what outbreak surveillance reports. EpiSODIC 0.30.0,
25 December 2026. Every number below comes from `generator_results.R` and
the three CSV files it writes:

```bash
Rscript data-raw/abstract_escmid_2027/generator_results.R
```

2,000 outbreaks were simulated for each of the 14 combinations of setting
and pathogen, 28,000 in all, over a ten-year period.

**This is not the generator of the validation study.** The study
(0.28.0) used `episodic_synthetic_cases(generated_outbreaks = )`, whose
output is unchanged and whose results stand as published. See "Two
generators" below.

## Main findings

1. **It returns what it is given.** The generated median lies within 15%
   of the source's for all 14 sizes and all 14 durations
   (`figure_generator_0.30.0.png`, `generator_results_0.30.0.csv`). The
   largest relative differences are a single patient or day: *Salmonella* 6
   patients against 7, *C. difficile* in long-term care 7 against 8.
   This shows that the generator does what it says. It is no evidence
   that the outbreaks are realistic, because these are the figures it
   draws from.
2. **It agrees with several figures it was not given, and not with
   others** (next section). That comparison is the one that says
   something about realism.
3. **Outbreaks come in season.** 93% of influenza A and 87% of RSV
   outbreaks began in November to April, and 3% and 5% in June to
   September.
4. **Only size, duration, setting, pathogen and season rest on
   evidence**, and not all of it equally: of the 28 figures, 11 are
   reported by their source, 12 are derived from what the source gives,
   and 5 are assumed because no source was found.

## Against sources it does not draw from

| Setting, pathogen | Measure | Generated | Source | |
|---|---|---|---|---|
| Long-term care, norovirus | median patients | 24 | 23 | Lopman 2003 |
| Long-term care, norovirus | median days | 10 | 9 | Lopman 2003 |
| Long-term care, influenza | mean patients | 14.7 | 14.2 | Paphitis 2021 |
| Long-term care, influenza | median days | 8 | 8 | Cheng 2018 |
| Hospital, *C. difficile* | mean patients | 15.4 | 14.9 | Djuretic 1999 |
| Hospital, norovirus | median days | 6 | 8 | Lopman 2003 |
| Hospital, norovirus | median patients | 9 | 17 | Lopman 2003 |
| Community, *Salmonella* | median patients | 6 | 14 | Marus 2019 |
| Hospital, MRSA | median patients | 3 | 15 | Hurford 2015 |
| Hospital, *C. difficile* | median patients | 8 | 37 | Hurford 2015 |
| Hospital, *C. difficile* | median days | 11 | 151 | Hurford 2015 |

- The first five agree closely, across countries and decades.
- Hospital norovirus is smaller here. The 17 of Lopman 2003 counts all
  persons affected per outbreak, from 1992 to 2000; the 9 of Harris 2014,
  which the generator uses, counts patients per ward or bay, from 2009 to
  2011.
- *Salmonella*: the 14 of Marus 2019 is over foodborne outbreaks with a
  laboratory-confirmed aetiology; the 7 of Wikswo 2022, which the
  generator uses, is over every reported outbreak, suspected ones and
  all routes included.
- The last three are the difference between surveillance and published
  outbreaks. Published outbreaks are several times larger and longer.
  The generator follows surveillance by rule
  (`data-raw/outbreak_parameters.R`), and a reader who thinks published
  outbreaks the better reference can pass their figures as `parameters`.

Season has one figure to compare with: 82% of norovirus outbreaks in the
United States occurred in November to April (18,824 of 22,820; Wikswo
2022), against 66% generated. The generated norovirus season is too flat.
It follows the endemic season of the package's synthetic region, which
was not fitted to data.

## Two generators

| | `episodic_simulate_*()` | `episodic_synthetic_cases(generated_outbreaks = )` |
|---|---|---|
| Purpose | Data that resemble outbreak surveillance | Sensitivity along size and duration, in the validation study |
| Size | By setting and pathogen, from surveillance | 2 to 60, log-uniform, whatever the pathogen |
| Duration | By setting and pathogen, from surveillance | 3 to 84 days, log-uniform, whatever the pathogen |
| Onset | In the pathogen's season | Uniform |
| Spread over wards, institutions, municipalities | The same model, following published reports | The same model |
| Ages, keys, order of rows | Alike for background and outbreaks | Outbreak cases recognisable by their patient key |
| Encodes a detector's trigger | No | No |

Over 1,000 outbreaks of the study's generator the consequences are
visible: a median of 8 to 13 cases for every pathogen; 35% to 37% of
influenza A and RSV outbreaks beginning in June to September; and 26 of
145 MRSA outbreaks with 20 or more cases within 14 days, against 0 of
4,000 here. None of this is a fault in the study, which needs outbreaks
spread evenly over sizes and durations to measure sensitivity along them.
It does mean that a sensitivity pooled over the study's outbreaks is a
sensitivity over that design, not over the outbreaks a laboratory meets.

## What it does not show

- **Patients are not laboratory-confirmed cases.** The sources count
  patients, most of whom are never tested. In England and Wales a median
  of 21 people were affected in a norovirus outbreak and 2 were
  laboratory-confirmed (Lopman 2003); in English care homes 112 of 350
  patients in RSV outbreaks were (McGeoch 2026). By default every patient
  is a row in the data, so an outbreak is more visible than it would be
  in a laboratory that confirms fewer. `confirmed` sets the share. What
  it should be depends on testing practice, and no default other than 1
  was chosen.
- **Assumed figures**: size and duration of *C. difficile* outbreaks in
  long-term care (as in hospitals), duration of MRSA outbreaks in
  long-term care (as in hospitals), and duration of *Campylobacter* and
  *Giardia* outbreaks (as foodborne *Salmonella*; for *Giardia* probably
  too short, given its longer incubation).
- **Thin evidence**: hospital *C. difficile* sizes rest on 9 outbreaks,
  and its duration on an abstract. MRSA figures are of all *S. aureus*.
- **Modelling choices without a source**: the share of outbreaks per
  setting (4 : 3 : 3), equal weights for the pathogens in a setting, the
  rates of spread over wards and institutions, and size and duration
  being independent for every pathogen but MRSA.
- **No detector was run on these outbreaks.** Nothing here says how well
  EpiSODIC or any other method detects them.

## Open

Which generator the next run of the validation study uses, and with what
share of patients confirmed, must be decided before that run and not
after its results.

## References

Those the generator draws from are listed at
`?episodic_simulation_parameters`. What was read of each source, and what
was not, is in `data-raw/validation/outbreak_realism_literature.md`.
