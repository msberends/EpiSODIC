# Detection validation: what was measured, how, and what came out

A handover of the detection validation performed on EpiSODIC, written to
be read by someone who was not there and who intends to disagree with it.
It records the design, the parameters, the results, and the things that
are wrong with it.

Everything here is reproducible from this repository. Nothing in it was
tuned after seeing a result.

> [!WARNING]
> **This document describes the study run against EpiSODIC 0.17.0 in
> September 2026, and has not been rewritten for the studies that
> replaced it.** Every number in it is superseded by the CSVs in
> `results/`, and from 0.26.0 the design is superseded as well (issues
> #98, #90, #91):
>
> - The headline is measured on outbreaks drawn from a generative model
>   that encodes no detector's trigger condition, six per history over
>   34 seeds (204 outbreaks), and sensitivity is reported as curves over
>   size, duration, spread and excess. The six reference shapes this
>   document describes are now a scenario of their own, and RARE is a
>   functional check, not part of any pooled sensitivity.
> - False alarms are per 1,000 stream-weeks, PPV is quoted beside the
>   seeding density that produced it, and proportions carry exact
>   binomial (Clopper-Pearson) intervals rather than Wilson intervals.
> - Reconciliation is ablated from the same replay, each detector is
>   reported alone per lattice level, and the comparators include EARS
>   C1 to C3, CUSUM and a space-time permutation scan at every level.
> - Alternative baselines and a second synthetic region test what the
>   generator shares with the detectors.
>
> `data-raw/validation/README.md` describes the current design and
> `vignette("detection-validation")` the harness. Section 5 (what is
> wrong with this) and section 7 (what was deliberately not done) are
> partly answered by the redesign; sections 3 and 4 are a record of one
> superseded run.

---

## 0. Where the work stands, and how to pick it up (December 2026)

This section is the pickup point for the next session. It is written so
that steps 4 to 6 below can be done by someone who was not there.

### 0.1 The goal

EpiSODIC is to become the reference method for laboratory-based outbreak
detection: ahead of every established comparator on **outbreaks found and
precision at once**, and a filing and audit system with everything an
infection-control epidemiologist needs. A result below the top is a
reason to go back to the design, never to present it more kindly: the
metrics stay honest, and an unflattering number is reported.

### 0.2 The definitions every number rests on

- **An outbreak** is anything more than expected for its time and place.
  MEM is not an outbreak detector: it says when a season has started,
  which is expected, and a cluster raised by MEM alone is a season signal,
  neither a detection nor a false alarm.
- **Found (strict)**: some cluster's final membership holds at least half
  the outbreak and is itself at least half that outbreak. Recall-only is
  reported beside it, never instead of it.
- **A cluster is real** when at least half its cases are excess from any
  seeded outbreaks. Outbreaks of one pathogen may overlap in time, and an
  area or region made of two concurrent outbreaks is a correct signal at
  its own level: two outbreaks and one epidemic, linked
  (`episodic_cluster_link`), which only EpiSODIC files that way.
- **Precision** is per outbreak on the visible board ("each outbreak
  counted once"): outbreaks reached over outbreaks reached plus false
  alarms, unaffected by repeat dossiers. Per-cluster PPV is beside it.
- **Detection time** is the first run at which a dossier on the board was
  mostly the outbreak and held half of it as it stood that day: any
  cluster visible that day (read from per-run snapshots, so a cluster
  already suppressed or merged does not count), same thresholds, only for
  outbreaks that are found, applied to every comparator alike. The
  matched cluster's own timing is reported beside it
  (`detected_run_matched`, `delay_from_first_case_matched_cluster`).
- **Warm-up**: 13 weekly runs before the evaluation window are run and
  not scored (`warmup_weeks`), for EpiSODIC and comparators alike.

### 0.3 Development protocol

- Tune only on development seeds 1001 to 1034 with
  `data-raw/validation/develop.R`; never on the study seeds 1 to 34.
  Variants are named in its `variants` list; any field of a variant other
  than `comparator` is passed to `episodic_validate_detection()` or
  `episodic_validate_comparator()`, so `config`, `baseline` and
  `geography` all work.
- Run it detached, for example:
  `EPISODIC_VALIDATION_WORKERS=14 EPISODIC_DEVELOP_SEEDS=1001:1034
  EPISODIC_DEVELOP_VARIANTS=shipped,ref_farrington_region setsid nohup
  Rscript data-raw/validation/develop.R > logs/develop.log 2>&1 < /dev/null & disown`.
  About 20 minutes per 34 EpiSODIC replicates on 14 workers.
- Everything runs parallelised on 14 or 15 of the server's 16 cores, never
  on one: `EPISODIC_VALIDATION_WORKERS=14` for `develop.R`,
  `run_study.R` and any direct replay (give it several seeds), and the
  test suite with `TESTTHAT_PARALLEL=true TESTTHAT_CPUS=14`. One parallel
  job at a time; queue the next rather than sharing the cores.
- Replicates are cached under a digest of `R/`, `inst/config` and
  `inst/sql` (comparators under a digest of the harness and generator
  only), and results are appended to `develop/summary.csv`. Never edit
  package files while a run is in flight: workers read them.
- Improved Farrington at region level (`ref_farrington_region`) is the
  comparator to beat. It finds the most outbreaks of the comparators and
  is the fastest.

### 0.4 What changed in this round, and what it measured

On seeds 1001 to 1034 (204 generated outbreaks), PR #100:

| Change | Found (strict) | Per-outbreak PPV, visible | False alarms per run | Median delay (days) |
|---|---|---|---|---|
| 0.27.0 at the start of the round | 142 under the old scoring | 0.667 | 0.083 | 10 |
| New scoring, overlap generator, warm-up, multi-child rule | 126 | 0.734 | 0.055 | 10 |
| CUSUM restart after an alarm (`cusum.restart_after_alarm: true`) | 129 | 0.737 | 0.057 | 9 |
| Timing from the first dossier (a measurement change) | 129 | 0.737 | 0.057 | 8 |
| Improved Farrington, region (comparator) | 120 | 0.401 | 0.222 | 7 |
| Shewhart, region (comparator) | 112 | 0.324 | 0.302 | 8 |
| Scan statistic (comparator) | 91 | 0.437 | 0.188 | 13 |

Tried and rejected: lowering the effect-size floor to 1 case above the
bound (one outbreak more for 0.06 to 0.08 of per-outbreak PPV), removing
it (0.555 PPV), and CUSUM alarming only on rising weeks without a restart
(no effect on clusters: the sum never reaches zero at a low-count regional
stream, so a later rise inherited the earlier outbreak's window).

Where EpiSODIC still trailed at this point: outbreaks spread over three
or more institutions (43 of 80 against Farrington's 52), median delay (8
days against 7), and small hospital outbreaks of fewer than five cases.
Of the visible false alarms, about 16 are influenza A or RSV at province
or region (an early or strong season; the generator varies season height,
sdlog 0.35, and peak, sd 14 days) and about 20 are other pathogens at
region, at roughly the rate a CUSUM threshold of 4 implies (Poisson
noise). The regional threshold is deliberately left alone: raising it
costs exactly the dispersed outbreaks where EpiSODIC trails.

### 0.5 The plan

**1. Choose defaults by rules fixed before the results** (the run
`develop_v7`, variants `shipped`, `farrington_improved`, `season_high`,
`season_very_high`, `farrington_improved_season_high`). Written down
before any of its results was read:

- A variant becomes the shipped default only if it finds at least as many
  outbreaks (strict) as `shipped` and loses no more than 0.01 of
  per-outbreak visible PPV; among those, the most outbreaks found, then
  the highest PPV, then the shortest median delay.
- The in-season gate's cost on influenza A and RSV outbreaks found is
  reported whatever it is, beside its gain in false alarms.
- `farrington_improved` is EpiSODIC's own Farrington with the improved
  method (Noufaily and colleagues, 2013: `noPeriods = 10`,
  `thresholdMethod = "nbPlugin"`, `pThresholdTrend = 1`), `b = 2` because
  EpiSODIC needs `(b + 1) * 52` weeks and four generated years with warm-up
  do not hold `b = 3`. The in-season gate is `mem.in_season_expectation`:
  while MEM finds a stream's season under way, Farrington and CUSUM do not
  alarm on a week below that intensity band of the stream's own past
  seasons; nothing is held back where the bands cannot be computed.

**2. Robustness on development seeds.** The chosen configuration and every
comparator under each stress baseline (`overdispersion = 2`,
`trend = 0.1`, `holidays = TRUE`, `season = "double"`, the last being the
real test of the in-season gate) and under `geography = "metropolitan"`.
A lead that holds only on the clean baseline is reported as such, not
claimed.

**3. One diagnostic round on the remaining gap** (dispersed outbreaks;
small hospital outbreaks), and then stop: past that point changes fit the
development seeds rather than improve detection.

**4. Freeze, then measure once.** For the next session:

- Commit and push the frozen configuration; record the commit, the
  package version and `config_hash` here.
- Run `Rscript data-raw/validation/run_study.R` detached (several hours;
  `EPISODIC_VALIDATION_FRESH=true`, because the cache knows nothing of
  the code). It includes the Improved Farrington comparator at every
  level automatically (`episodic_validation_series_methods()`).
- No change of code or configuration after its results have been seen.
  Anything found then is a limitation in the paper or work for the next
  version, recorded here.

**5. Then the results material.**

- Figures from the study run, in `data-raw/abstract_escmid_2027/` (scripts
  read `data-raw/validation/results/`; output names carry the study
  version): figure 2 (precision against a chance reference) and figure 3
  (coverage), redrawn. Figure 3 as drawn for 0.26.0 is stale (drawn before
  the strict rule) and invites a misreading of cluster counts; redraw it
  around outbreaks found and false alarms per run against the comparators.
- A simple recall figure: share of outbreaks found, EpiSODIC against each
  comparator, strict with recall-only beside it. No script exists yet (the
  earlier draft was not kept); write `figure_recall.R` beside the others.
- The numbers in `README.md`, the abstract and
  `vignette("detection-validation")`, all read from the study CSVs, none
  typed in.
- A methods paragraph on the three rules a reviewer will ask about: the
  strict matching rule, timing from the first visible dossier, and the
  season as the expectation (if the gate is shipped), each with the
  alternative reported beside it.

**6. Then the other half of the goal.** A review of the dossier, the
audit trail and the reports from an infection-control epidemiologist's
daily work, to find what is still missing. Done so far in this round: a
dossier breaks multi-institution cases down by institution, and names
concurrent outbreaks of the same pathogen elsewhere (widened by the
incubation period), in its header and its related panel.

### 0.6 Status

| Step | Status |
|---|---|
| 1 | Decided: shipped unchanged (see below) |
| 2 | Done: three weaknesses found (see below) |
| 3 | Done: 3a shipped (size-aware same-place rule), 3b rejected; trend and dispersed outbreaks recorded as known limitations |
| 4 | Done: study run on 0.27.1, 11 December 2026 (see below) |
| 5 | Done: figures redrawn and added (figure 2 faceted over all, 3+ and 5+ cases), F2 as the overall measure, results table with tests against EpiSODIC (`table_results.R`), vignette quotes the study (`headline.R`) with the methods paragraph |
| 6 | Not started; moved to the next pull request, for 0.28.0 |

**Step 1, first run (code digest `4ba81453ec`): void for the gate.** Both
gate variants came out identical to `shipped` to the last digit. An
instrumented replay showed why: MEM judged the week before the one
Farrington and CUSUM judge on a Sunday run (`episodic_mem_evaluation_week()`
took the week before this Monday; the others use
`episodic_last_complete_week_start()`), so the gate's same-week condition
never held. That is a bug in the product as well (MEM's season start
reached the board a week late on Sunday runs) and is fixed. The same
replay showed the intensity bands of this generator's regional series to
be low against its weekly counts (high 8.7 against in-season weeks of 11
to 13 for one seed), so a `season_medium` variant was added before the
re-run. No result of the gate had been seen: it had never acted. The
decision rules above apply unchanged to the re-run, which repeats every
step-1 variant, because the MEM fix changes `shipped` too.

**Step 1, decided on the re-run (code digest `769d5d1dbc`, seeds 1001 to
1034, 204 outbreaks).** By the rules fixed beforehand (at least as many
found as `shipped`, at most 0.01 of per-outbreak visible PPV lost), no
variant qualifies, and the shipped configuration stays: original
Farrington, `mem.in_season_expectation: none`. (The Farrington settings
were changed in 0.30.0 by decision, against this outcome: section 0.8.)

| Variant | Found | Per-outbreak PPV, visible | Visible false alarms | Influenza A and RSV found (of 49) | Verdict |
|---|---|---|---|---|---|
| `shipped` (with the MEM week fix) | 130 | 0.746 | 48 | 26 | reference |
| `farrington_improved` | 131 | 0.732 | 52 | 26 | fails: PPV 0.014 lower |
| `season_medium` | 129 | 0.745 | 48 | 25 | fails: one fewer found |
| `season_high` | 127 | 0.771 | 41 | 24 | fails: three fewer found |
| `season_very_high` | 127 | 0.784 | 38 | 24 | fails: three fewer found |
| `farrington_improved_season_high` | 128 | 0.751 | 44 | 24 | fails: two fewer found |

The gate does what it was meant to (at "high", 8 fewer influenza and RSV
false alarms, PPV +0.025) at the price of 2 influenza/RSV outbreaks and 1
other, and the rules put outbreaks found first. The improved Farrington
finds one more outbreak at the price of four more false alarms. The MEM
week fix alone moved `shipped` from 129 found and 0.737 to 130 and 0.746.
Both options stay in the package, documented, at the shipped values.

**Step 2, robustness (code digest `769d5d1dbc`, seeds 1001 to 1034, 204
outbreaks under every stress).** Shipped and four comparators, each under
five stresses. Found / per-outbreak PPV, visible / visible false alarms per run:

| Stress | EpiSODIC | Farrington, region | Shewhart, region | Scan | Same place, 7 days |
|---|---|---|---|---|---|
| none | 130 / 0.746 / 0.054 | 120 / 0.401 / 0.222 | 112 / 0.324 / 0.302 | 91 / 0.437 / 0.188 | 52 / 0.937 / 0.009 |
| overdispersed | 131 / 0.713 / 0.063 | 119 / 0.361 / 0.262 | 115 / 0.337 / 0.292 | 91 / 0.450 / 0.180 | 52 / 0.952 / 0.007 |
| trend | 122 / 0.554 / 0.121 | 111 / 0.342 / 0.274 | 98 / 0.286 / 0.319 | 95 / 0.464 / 0.176 | 52 / 0.869 / 0.020 |
| holidays | 126 / 0.702 / 0.064 | 128 / 0.413 / 0.226 | 120 / 0.329 / 0.311 | 93 / 0.413 / 0.206 | 52 / 0.952 / 0.007 |
| double season | 131 / 0.751 / 0.052 | 119 / 0.396 / 0.227 | 122 / 0.333 / 0.308 | 94 / 0.405 / 0.209 | 52 / 0.952 / 0.007 |
| metropolitan | 137 / 0.423 / 0.234 | 134 / 0.399 / 0.247 | 121 / 0.332 / 0.317 | 86 / 0.444 / 0.187 | 60 / 0.570 / 0.114 |

EpiSODIC holds its lead under overdispersion and a double season. Three
weaknesses, in order of size:

- Metropolitan geography: false alarms per run rise from 0.054 to 0.234 and PPV falls to 0.423, below the scan (0.444); the lead in outbreaks found shrinks to 3 over Farrington.
- A yearly trend: 8 fewer found, PPV 0.554, false alarms more than double; still ahead of every comparator, but the drop is the largest of any detector bar Shewhart.
- Holidays: Farrington at region finds 2 more (128 against 126).

These feed step 3, which now has the metropolitan false alarms first, the
trend second, and the dispersed outbreaks third.

The full test suite passed in parallel on 14 cores before the run (25,978
pass, 0 fail, 2 warnings and 5 skips that predate this work).

**Step 3a, the size-aware same-place rule (code digest `b0c656ebbf`,
seeds 1001 to 1034).** The metropolitan false alarms were 159 of 207 from
the same-place rule at institution level: a fixed 3 cases in 14 days is
the ordinary background at a 1,150-bed hospital without ward data or a
general practice serving half a city. `same_place.expected` (method
`catchment_share`) also requires a window to exceed the place's own
expectation, its share of the pathogen's cases elsewhere over the past
year (ending 28 days before the window) applied to the cases elsewhere in
the window, at the upper `1 - alpha` Poisson quantile. Found / PPV
(each outbreak once, visible) / false alarms:

| Setting | Fixed rule | `catchment_share`, alpha 0.01 | `catchment_share`, alpha 0.001 |
|---|---|---|---|
| northern | 130 / 0.746 / 48 | 130 / 0.749 / 47 | 130 / 0.758 / 44 |
| metropolitan | 137 / 0.423 / 207 | 137 / 0.537 / 131 | 137 / 0.614 / 95 |
| trend | 122 / 0.554 / 107 | 122 / 0.561 / 104 | 122 / 0.576 / 98 |

No outbreak lost or gained in any setting; delays unchanged. Shipped:
`catchment_share` at alpha 0.001 (it passes the step-1 rules on the
northern setting and is the better of the two everywhere). No lower alpha
was tried: two values were set beforehand, and going further would be
tuning on these seeds. Metropolitan still has 41 same-place-only false
alarms and its PPV (0.614) now leads every comparator (scan 0.444).
Remaining in step 3: the trend stress, then the dispersed outbreaks.

**Step 3b, Farrington needs CUSUM at region (code digest `57672b3c87`,
fresh development seeds 1035 to 1068).** On seeds 1001 to 1034 a
regional cluster raised by Farrington without CUSUM had been false 18
times out of 18 across the northern, trend and metropolitan settings. As
the pattern was found by looking at those seeds, it was judged on fresh
ones, by the same rules (no outbreak lost in any setting, precision
gained). `farrington.require_cusum_levels: [pathogen_region]` holds back
a regional Farrington alarm unless CUSUM alarms over the same weeks in
the same run. Found / PPV (each outbreak once, visible) / false alarms:

| Setting | Shipped | Farrington needs CUSUM at region |
|---|---|---|
| northern | 121 / 0.740 / 47 | 119 / 0.751 / 44 |
| trend | 118 / 0.542 / 115 | 115 / 0.567 / 103 |
| metropolitan | 117 / 0.647 / 72 | 117 / 0.647 / 72 |

Rejected: it loses 2 outbreaks in the northern setting (community
Salmonella, 6 cases; community norovirus, 7) and 3 under the trend. The
18-of-18 pattern did not hold on fresh seeds, which is what the check was
for. The option stays in the package, documented, shipped empty.

The same replicates answer whether a provisional tier (open on Farrington
at once, close if CUSUM does not confirm) would pay: of the real regional
clusters both detectors raised, Farrington was first alone in 3 of 42
(northern), 6 of 46 (trend) and 4 of 50 (metropolitan); in the rest
CUSUM was first or they fired in the same run. Not pursued.

Voting on detector patterns in general (two detectors required) was
estimated on the cached replicates of seeds 1001 to 1034 and halves what
is found (130 to 61 in the northern setting): the detectors mostly find
different outbreaks, and at region only CUSUM, Farrington and MEM can
fire at all. Not pursued.

The generator produces no province (L4) streams: across the development
replicates there is not one L4 detection from any detector, so no rule at
L4 can be judged with it. Giving the generator a province layer is an
open question.

**Known limitations left after step 3.** Under a 10% yearly trend,
false alarms roughly double, mostly regional clusters CUSUM and Farrington
raise together. The probable cause, not confirmed by an instrumented run:
both keep a trend only if its prediction stays at or below the largest
count in the reference data (Farrington's rule; `noExtrapolation` in
`surveillance`, copied in `episodic_cusum_baseline()`), so in a series
that grows every year the trend is dropped exactly when a season exceeds
every earlier one. EpiSODIC still leads every comparator under the trend.
Dispersed outbreaks (EpiSODIC 43 against Farrington's 52 on seeds 1001 to
1034) were not diagnosed further.

The fresh seeds also show step 3a holding out of sample: `shipped`, with
the size-aware same-place rule, reaches 0.647 in the metropolitan
setting on seeds 1035 to 1068, against 0.614 on seeds 1001 to 1034 and
0.423 before the rule. Auto-closing a Farrington dossier after N days
without CUSUM was considered with the provisional tier and falls with it:
it would close the outbreaks only Farrington finds.

Step 3 is closed. Step 4 starts from the commit that carries this
section.

**Step 4, the freeze.** Code and configuration are frozen at commit
`e5d19d71cc`, released as 0.27.1 (the bump from 0.27.0 changes only
`DESCRIPTION` and `NEWS.md`, outside the code digest). The resolved `config_hash` of the
shipped defaults is `0e7407be444c0febc06b9ae4cd789ed4f6a92c6d`, and
`episodic_validate_detection()` with its default detectors resolves to
the same hash. Each scenario's own hash is written beside its numbers in
`data-raw/validation/results/`. The study was started on 11 December
2026 with `EPISODIC_VALIDATION_FRESH=true` and
`EPISODIC_VALIDATION_WORKERS=14`, log in `logs/study_0270.log`. From
here on, nothing in `R/`, `inst/config` or `inst/sql` changes before
its results are read and recorded.

The run finished the same evening in 253 minutes, all 1,442 replicates
over 59 scenarios, exit status 0. The chance reference
(`data-raw/abstract_escmid_2027/chance_reference.R`, 50 draws) was
regenerated from it. The results in `data-raw/validation/results/` are
the 0.27.1 study results.

**Step 5, the overall measure.** The study's figures and its results
table rank strategies by F2, which weighs finding an outbreak twice as
heavily as precision: in infection prevention a missed outbreak costs
patients, a false alarm costs the team an assessment. F2 was chosen
after the results were read, so F1 and F0.5 are always reported beside
it; EpiSODIC ranks first under all three (all 204 outbreaks: F2 0.64,
F1 0.69, F0.5 0.74; the runner-up under F2 is Improved Farrington at
0.54, under F0.5 the 3-in-7-days same-place rule at 0.64). The results
table is `data-raw/validation/table_results.R`.

Never edit `develop.R` while it runs either: Rscript reads a script
expression by expression, and an edit mid-run broke the summary step of
the first run (the replicates were intact and were summarised again).

### 0.7 The 0.28.0 round: small outbreaks, and a generator that spread them wrongly (from 12 December 2026)

Branch `v0.28.0-small-clusters`. This round started as an attempt to
close EpiSODIC's one weak result in the 0.27.1 study and found a defect
in the validation itself.

**The weak result.** Outbreaks under 5 cases: EpiSODIC found 4 of 47
(0 of 13 with 2 cases, 4 of 34 with 3-4), against 15 of 47 for the
space-time scan and 12 for Improved Farrington. Every other measure
leads or ties the best comparator.

**First idea, rejected as it stood: the comparator scan for small
clusters at L1 to L3.** An estimate from the study files (EpiSODIC's
visible board plus the scan's clusters of fewer than 5 cases below L4;
final cluster sizes, no reconciliation) gives 136 found (66.7%) but
precision 0.41 and F2 0.59, against 0.64: 181 of the scan's 183 false
alarms are clusters of fewer than 5 cases, so the scan's small-outbreak
gain comes with almost all its noise.

**Design principle agreed for any detector limited to small or local
clusters:** it goes silent on a cluster once another detector has taken
that cluster over, never merely when the cluster reaches a size or a
level; otherwise a growing cluster that no other detector has confirmed
yet drifts towards closure at the worst moment. The cluster keeps its
identity (stream, `O-` number) whichever detector carries it.

**Candidate detector, on hold:** a cross-over of Farrington and the
space-time scan, an expectation-based scan (Neill, Moore, Sabhnani and
Daniel, KDD 2005, doi:10.1145/1081870.1081897; local copy
`data-raw/literature/neill_2005_kdd.pdf`, not in git, unread): zones of
neighbouring places tested against each place's own expected count, for
which `same_place.expected` (`catchment_share`) is already the baseline.
Improved Farrington itself does not work at L1 to L3: those streams are
almost all zero weeks. Whether this detector is needed at all is decided
only after the rerun below.

**Ground truth must follow the outbreak definition** (more than
expected, adjusted for time and space; the WHO definition). Decided
criterion: an outbreak is *in excess* when background plus its cases
exceeds the one-sided Poisson upper quantile of the true expected
background (known to the generator, unknown to every detector, so not a
copy of any detector's rule) over the outbreak's own span; alpha 0.05
primary, 0.01 and 0.001 as sensitivity analyses; results reported over
all outbreaks and over those in excess, for every method alike. Checked
on 0.27.1 with the generator's `excess_local` and `excess_catchment`:
at the outbreak's own places all 204 are in excess at every alpha; at
the whole region 201, 178 and 148. The right bound (the smallest ward,
institution or area holding the outbreak) needs area membership the
study files do not hold. So the labelling was not the problem.

**The defect: the generator's spread.** `episodic_synthetic_generated_outbreaks()`
draws an outbreak's number of places log-uniformly between 1 and 20,
capped at its cases, independently of size and pathogen, and draws
nursing-home and community places by weight from the whole region with
no neighbourhood (hospital outbreaks start in one hospital, then spill
to others). Result: 40 of the 47 outbreaks under 5 cases and 116 of all
204 span more than one place or institution, including 8 scattered MRSA
and 6 scattered C. difficile clusters under 5 cases. In practice small
scattered outbreaks are exceptional and pathogen-dependent (five MRSA
cases over two to four institutions call for no action, three
Legionella cases over three institutions do). EpiSODIC found 0 of the 40
scattered small outbreaks and 4 of the 7 at one place; 8 of the scan's
15 small hits were scattered ones. The small-outbreak gap of 0.27.1 is
therefore largely a technical error of the validation, found by the
maintainer while working on the detector.

**The generator is rebuilt on published evidence,** collected in
`data-raw/validation/outbreak_realism_literature.md`, which is also the
basis of the study's representativeness appendix (how seeds are set,
how cases and outbreaks are generated, every parameter with its source).
Findings so far: outbreaks are reported per institution in every
registry and review found (Dutch SO-ZI/AMR, 463 outbreaks; Worldwide
Database for Nosocomial Outbreaks, 1,430; US nursing-home norovirus,
13,092), with spread to another institution reported only as individual
transfer events; outbreak sizes differ by microorganism and between
sources (SO-ZI/AMR: S. aureus median 3 patients in hospitals, 4 in
long-term care; published series: median 15, 11% under 5 cases), for
reasons these data do not show and that are not assumed;
point-source community outbreaks may span several places within a
coherent area (Legionella: within 6 km, onsets within 2 to 10 days).

**Plan for this round:**

1. Finish the literature (wards per hospital outbreak; how often an
   outbreak reaches a second institution, by pathogen; household versus
   general foodborne outbreak sizes; whether community RSV and
   influenza clusters are outbreaks or seasonal activity for MEM; any
   public registry with per-outbreak data).
2. Rebuild the generator's outbreak model from it, fixed before any
   detection is run on it: spread by transmission route (healthcare-
   associated pathogens within one institution, ward first, a linked
   institution only through transfer and rarely; point-source pathogens
   possibly scattered within a coherent area), spread growing with size,
   scattered small outbreaks as a class of their own for the pathogens
   where they matter, and sizes per pathogen from a stated source,
   the choice justified in the appendix.
3. Build the excess label into the generator's ground truth, at the
   smallest ward, institution or area holding each outbreak.
4. Rerun the full study (seeds 1 to 34, fresh), every method on the new
   ground truth, all outbreaks and outbreaks in excess side by side.
5. Only then decide whether a small-cluster detector is needed, judged on
   fresh development seeds by rules fixed beforehand, with a one-seed
   smoke test of every variant first.
6. Carried over from the 0.27.1 round: the review of the dossier, the
   audit trail and the reports from an epidemiologist's daily work.

| Step | Status |
|---|---|
| 1 | Done for this round (12 December 2026): sources in `outbreak_realism_literature.md`; wards and institutions per outbreak are not quantified by any source found, so those rates are modelling choices |
| 2 | Done: commit `6f867cc`, version 0.28.0 (see below) |
| 3 | Criterion decided; the label at the smallest unit holding each outbreak is not built yet |
| 4 | Done: study run 12 December 2026, results below |
| 5 | Not started |
| 6 | Not started |

**Step 2, the generator as built** (`episodic_synthetic_generated_outbreaks()`,
documented in full there). Unchanged: setting shares (hospital 40%,
long-term care 30%, community 30%), size (2 to 60, log-uniform),
duration (3 to 84 days, log-uniform), epidemic curve, onset. Changed:

- Pathogen by setting (`episodic_synthetic_setting_pathogens()`):
  MRSA, C. difficile, norovirus, influenza A and RSV in hospitals and
  long-term care; Salmonella, Campylobacter, Giardia and norovirus in the
  community; equally likely within a setting.
- Hospital: one hospital by weight, starting on one ward and reaching
  `1 + Poisson((cases - 1) / 8)` wards (at most 19).
- Transfer: with probability `min(0.5, (cases - 1) / 50)` one other
  institution (hospital or care home, equal chance) receives 10 to 35%
  of the cases (at least one), on one ward.
- Long-term care: one care home by weight; residents live at its
  postcode.
- Community: 80% local (home municipality by weight, `1 +
  Poisson((cases - 1) / 6)` municipalities, at most 20, all in its
  province, patients living in that province); 20% dispersed over the
  region.

The ward and transfer rates, the 80/20 split and the equal weights
within a setting are modelling choices, stated as such for the
appendix. A check of 200 outbreaks (seed 1): of outbreaks of 2 to 4
cases, 45 of 53 at one institution; healthcare outbreaks at most two
institutions. The baseline (endemic cases) is unchanged, including its
random patient postcodes for care-home residents: a known inconsistency
with the outbreak model, left because changing the baseline changes the
noise every detector is measured against.

**Step 4, the run.** `logs/run_0280.sh`, started detached 12 December
2026 02:16 at commit `6f867cc`: the full test suite (15 cores), a quick
smoke run of the study (`EPISODIC_VALIDATION_QUICK`), the full study
(fresh, 15 workers), the chance reference (50 draws), then
`headline.R`, `table_results.R` and every figure. Each step stops the
chain on failure; statuses in `logs/run_0280.log`.

### 0.8 The 0.30.0 round: Improved Farrington becomes the default (25 December 2026)

**The decision, and what it overrides.** From 0.30.0 the shipped
Farrington detector runs with the settings of the improved method
(`noPeriods: 10`, `thresholdMethod: nbPlugin`, `pThresholdTrend: 1`).
This is the maintainer's decision, not an outcome of the study. The
package's `DESCRIPTION`, website and `CLAUDE.md` already named the
improved method as EpiSODIC's, while the configuration ran the original
one. The decision overrides the outcome of step 1 (section 0.6), by whose
rule the improved settings failed: one more outbreak found (131 against
130 of 204), but 0.014 of per-outbreak visible PPV lost where 0.01 was
allowed, and 52 visible false alarms against 48. That comparison stands
as reported.

**What stays different from the comparator.** `b: 2`, where the
comparator uses 3 reference years: EpiSODIC needs `(b + 1) * 52` weeks,
and four generated years with warm-up do not hold more.

**Three defects fixed in the same version,** all of which can move
detection results:

- A confirmed epidemic was zero cases in the Farrington and CUSUM
  baselines, and is now missing from them. The replay confirms no
  epidemic, so the study cannot show the effect.
- The rare-pathogen trigger opened a stream of its own beside the
  institution's, because the care line was part of the stream key.
- A cluster without postcodes was ranked as if it were not concentrated
  at all. This changes the order of the board, not what is on it.

**Results.** Every number in `results/`, the vignette and the website is
of 0.30.0 (`config_hash` `c4e3d9a846`), from the second study of
26 December 2026, on seeds 69 to 102: see "The study of the final code" at
the end of this section. The first, on seeds 35 to 68, is of earlier code;
its files are in the git history up to commit `8f48a275`. The tables and
figures of 0.28.0 stay beside them, by version.

**The 0.30.0 study: rules, written before it runs (25 December 2026).**
The maintainer has decided to run the study on 0.30.0 at once, without a
comparison with 0.28.0 on development seeds first.

- `table_results.R` and `strategies.R` are those of 0.28.0, unchanged, and `run_study.R` differs in its seeds only: the same generator, comparators, matching rules, robustness scenarios and main analysis (outbreaks of 3 or more cases; every outbreak as supplement).
- The histories are new: study seeds 35 to 68 (robustness 35 to 44, sweeps and alarm burden 35 to 39), against all seven comparators.
- F2 is the overall measure, with F1 and F0.5 beside it.
- The outbreaks come from `episodic_synthetic_cases()`, as in 0.28.0, not from `episodic_generator()`.
- The result stands whatever it is. If it is worse than that of 0.28.0, it is reported as such, and nothing is tuned on the study seeds.
- It runs on another machine than 0.28.0 did (Apple M4, R 4.6.2 on both). Histories of 0.28.0 are replayed there first, with the code of tag `v0.28.0`, to confirm that the machine gives the published results. Done for seeds 1 to 4, for EpiSODIC and the space-time scan: identical.

**A run on the seeds of 0.28.0, stopped.** The study was first started on
seeds 1 to 34, the histories of 0.28.0, against the study's standing rule:
a new study on newly generated outbreaks after every change. It was
stopped before any comparator had run. `run_study.R` now refuses seeds
spent on other code (`study_seeds.csv`). The study of the final 0.30.0
runs on seeds 35 to 68, of which no result exists yet, once the
Farrington settings are settled on development seeds. What the stopped run
gave, on the same 185 outbreaks of 3 or more cases:

| | 0.28.0 | 0.30.0 |
|---|---|---|
| Outbreaks found | 164 | 164, the same ones |
| Outbreaks of 5 or more cases found, of 150 | 142 | 142 |
| False alarms in 884 runs | 35 | 39 |
| F2, F1, F0.5 | 0.874, 0.855, 0.837 | 0.870, 0.846, 0.824 |
| False alarms without the Farrington detector | 31 | 31 |

It used commit `22c10070`, in which the pathogen copies of the alarm-burden
scenarios (`burden_pathogens_x2`, `_x4`, `_x8`) also counted towards their
originals, so those three scenarios are not valid.

The four extra false alarms therefore come from the Farrington detector,
and from its settings: with the settings of 0.28.0 put back, the code of
0.30.0 gives the clusters of 0.28.0 in all four histories concerned.

**Farrington settings, screened on weekly counts** (seeds 1001 to 1034,
region level, 26 weeks per pathogen and history, no outbreaks: 7,072
weeks; intervals bootstrapped over histories).

- Improved against regular, 2 reference years: +14 alarm weeks (95% interval -5 to 34) with 4 years of history and -10 (-30 to 11) with 7. No systematic difference.
- Within the improved method the seasonal term adds alarms (+52, 35 to 69) and the negative binomial threshold removes them (-41, -53 to -29).
- More reference years do not help: against 2 years, 5 give -1 (-25 to 24) and 3 give +57 (25 to 90), the latter unexplained.
- The significance level does: 0.025 instead of 0.05 removes 95 of 202 alarm weeks (75 to 116, 5 reference years).

**Farrington settings, full replays: rules, written before they run.**
EpiSODIC alone, seeds 1001 to 1034, 4 years of history: `farrington_original`
(the settings of 0.28.0, the reference), `shipped`, `farrington_alpha_025`,
`farrington_alpha_010`, `farr_needs_cusum` and, for information only,
`without_farrington`. Improved Farrington stays the method, by the
maintainer's decision. Outbreaks of 3 or more cases, visible clusters. A
candidate must at least match the reference on F2, F1, F0.5 and the share
found of outbreaks of 5 or more cases; of those that do, the highest F2 is
taken, and it must hold again on seeds 1035 to 1068.
`farrington_alpha_0375` was added at the maintainer's suggestion while the
replays ran, before any result was read.

Result on seeds 1001 to 1034, 190 outbreaks of 3 or more cases, 884 runs.
Every variant finds the same 173 outbreaks (91.1%), 149 of the 154 of 5 or
more cases and 24 of the 36 of 3 or 4:

| Variant | False alarms | Precision | F2 | F1 | F0.5 |
|---|---|---|---|---|---|
| `farrington_original` (0.28.0) | 37 | 82.5% | 0.892 | 0.865 | 0.840 |
| `shipped` (0.05) | 40 | 81.3% | 0.889 | 0.859 | 0.831 |
| `farrington_alpha_0375` | 38 | 82.1% | 0.891 | 0.863 | 0.837 |
| `farrington_alpha_025` | 37 | 82.5% | 0.892 | 0.865 | 0.840 |
| `farrington_alpha_010` | 36 | 82.9% | 0.893 | 0.868 | 0.844 |
| `farr_needs_cusum` | 36 | 82.9% | 0.893 | 0.868 | 0.844 |
| `without_farrington` | 36 | 82.9% | 0.893 | 0.868 | 0.844 |

The Farrington detector finds no outbreak here that the other detectors
miss, and makes at most 3 of the 173 detections earlier, by about a week.
Two candidates tie on F2. The rule did not foresee a tie. It is decided
for the level of 0.01, before seeds 1035 to 1068 are run: under
`farr_needs_cusum` Farrington can never raise anything of its own at the
region, and its clusters and delays are those of `without_farrington`.

Check on seeds 1035 to 1068, 187 outbreaks of 3 or more cases, 884 runs.
Again every variant finds the same outbreaks: 168 (89.8%), 141 of the 148
of 5 or more cases and 27 of the 39 of 3 or 4:

| Variant | False alarms | Precision | F2 | F1 | F0.5 |
|---|---|---|---|---|---|
| `farrington_original` (0.28.0) | 39 | 81.4% | 0.880 | 0.854 | 0.830 |
| `farrington_alpha_025` | 41 | 80.7% | 0.878 | 0.850 | 0.823 |
| `farrington_alpha_010` | 38 | 81.8% | 0.881 | 0.856 | 0.833 |

`farrington_alpha_010` holds and is the shipped setting: Improved
Farrington at a significance level of 0.01. The differences between the
variants are one to four false alarms in 884 runs, so the choice matters
little to the result. The sweep of `run_study.R` moves with the default,
to 0.001 and 0.05 around it.

**Turnaround of the study.** Decided on 25 December 2026, in this order:

1. Done: the main scenario and the comparators run first, so the main result can be read before the supporting scenarios finish.
2. Done, before the study: a weekly run no longer parses, de-duplicates and looks up again what it has parsed, de-duplicated and looked up before. A simulated week takes 28% less work, and a replay 2.2 instead of 3.0 minutes. Eight complete replays (seeds 1001 to 1008) give identical runs, detections and clusters before and after.

The study took 2 hours and 48 minutes with 8 workers, and its main result
was complete after 55 minutes.

**The first 0.30.0 study: results, replaced by the study of the final code (26 December 2026).** Seeds 35 to 68, commit
`48da9642`, 191 outbreaks of 3 or more cases, 884 weekly runs. Beside
0.28.0, which was measured on other histories:

| | 0.28.0 | 95% interval | 0.30.0 | 95% interval |
|---|---|---|---|---|
| Outbreaks found | 88.6% (164 of 185) | 83.2 to 92.8 | 90.1% (172 of 191) | 84.9 to 93.9 |
| Of 5 or more cases | 94.7% (142 of 150) | 89.8 to 97.7 | 92.0% (150 of 163) | 86.7 to 95.7 |
| Precision | 82.6% | 76.6 to 87.6 | 81.2% | 75.4 to 86.2 |
| False alarms per 100 runs | 4.0 (35) | 2.8 to 5.5 | 4.6 (41) | 3.3 to 6.3 |
| F2 | 0.874 | 0.841 to 0.905 | 0.881 | 0.850 to 0.911 |
| F1 | 0.855 | 0.822 to 0.889 | 0.854 | 0.828 to 0.879 |

Every measure lies within the interval of 0.28.0, so 0.30.0 passes. No
difference between the versions is larger than chance explains (F2 +0.008,
-0.037 to 0.052).

- Against the seven comparators EpiSODIC leads on outbreaks found, on F2 (0.881 against 0.665 for the space-time scan) and on F1 (0.854 against 0.716 for the same-place rule of 3 in 14 days).
- Time to detection differs significantly from each of the seven, but narrowly from the space-time scan (p = 0.041, adjusted over seven comparators). Adjusted over all 30 settings it no longer does: see "The comparators at several settings" below.
- EpiSODIC's own Farrington detector adds nothing measurable: without it the same number of outbreaks is found (172), with the same number of false alarms (41).
- The Farrington comparator runs at a significance level of 0.05, EpiSODIC's own detector at 0.01. On development seeds 1001 to 1034 the comparator does better at 0.01 (109 of 190 found, 70 false alarms, F2 0.584) than at 0.05 (115 found, 202 false alarms, F2 0.540), against F2 0.893 for EpiSODIC on the same histories. The difference in level does not explain the lead.
- Region with a rising trend: precision 66%, the lowest of the alternative baselines, as in 0.28.0 (68%). Metropolitan region: 46 of 53 found, against 48 of 53.

**The overall measures: F2 and F1, no longer F0.5 (26 December 2026).**
Decided by the maintainer. F2 is the main measure, as finding an outbreak
matters more to infection prevention than avoiding a false alarm. F1 is
reported beside it, as the customary measure for prediction models. F0.5
weighs precision above finding outbreaks, which no one would want of
outbreak detection, and few readers know it, so it is dropped from the
table, the figures and the texts from 0.30.0 on. It was the one overall
measure on which EpiSODIC did not lead in this study: the same-place rule
of 3 cases in 7 days scored 0.842 against 0.828. That rule's lead on
precision and on false alarms stays in the table and in the text. The
files of 0.28.0 and earlier are left as they were published.

**The comparators at several settings (26 December 2026).** So that no
comparison rests on one chosen setting, every comparator is measured at
several, all of them in the results table, whatever they score. The
settings and their grounds are in `comparator_settings.R`, committed
before their results on the study's histories were read. The default
settings had been read by then, and Improved Farrington at 0.01 had been
seen on development histories. For 0.30.0 they were added to the finished
study, on the same histories (seeds 35 to 68): EpiSODIC's code and
configuration were not touched, so its own results are unchanged. The 21
added settings took 16 minutes with 7 workers. Every row of the earlier
scenarios is identical before and after. `study_meta.csv` keeps the time
and duration of the study itself, with those of the addition in rows of
their own.

What the 30 settings showed in that first study, over 191 outbreaks of 3 or more cases:

- EpiSODIC still finds the most outbreaks (90.1%), against at most 73.8% (space-time scan at 0.05), p < 0.001 against every setting. The weekly-count methods watch the region here.
- Over all lattice levels at once, every alarm counted, that no longer holds: Shewhart finds 179 of 191 (93.7%, p = 0.29) with 22,594 false alarms and EARS C2 171 (89.5%, p = 1) with 16,440, both at a precision of about 1% and both significantly faster. Improved Farrington reaches 157 (82.2%) at a precision of 36%, F2 0.655. EpiSODIC keeps the highest F2 and F1. These rows are in `table_results_full_0.30.0.old.*`, matched again from the stored clusters by `level_results.R`; only the default settings were measured outside the region.
- It still has the highest F2 (0.881) and F1 (0.854), but the next is closer than at the defaults: F2 0.692 (space-time scan at 0.01) instead of 0.665, and F1 0.740 (space-time scan at 0.001) instead of 0.716.
- Five settings are more precise, with fewer false alarms: the same-place rule of 4 in 14 days (100%, none in 884 runs), 3 in 7 (97%) and 3 in 14 (89%), the space-time scan at 0.001 (90%) and Improved Farrington at 0.001 (87%). They find 49.2% to 62.8% of the outbreaks. Of the five, the last three do not differ significantly from EpiSODIC in precision, nor do Improved Farrington at 0.005 and the same-place rule of 3 in 28 days.
- Time to detection no longer differs significantly from the space-time scan at 1/52 (p = 0.082) and at 0.05 (p = 0.22), since the adjustment is now over 30 comparisons instead of 7. The scan at 0.05 and EARS C1 at 0.05 have a median of 6 days, EpiSODIC 7, at 12 times as many false alarms.
- Of the 28 outbreaks of 3 or 4 cases EpiSODIC finds 22, the same-place rule of 2 in 14 days 27.
- Improved Farrington at EpiSODIC's own level of 0.01 scores F2 0.630, against 0.621 at 0.05. The difference in level does not explain the lead.

**One MRSA outbreak shown under two names, corrected after this study.** Since 0.29.0 a case of
MRSA also counts towards *Staphylococcus aureus*, and suppression is to
leave one of the two clusters on the board. In this study 16 of the 22
MRSA outbreaks reached stand on the board under both names, mostly with
the same cases, place and week. `episodic_suppress_lattice()` weighs each
pathogen's own levels first; a cluster that has taken another behind it
there can no longer be filed behind a cluster of the pathogen below. This
was seen directly in replays of seeds 52, 60 and 64, and the other 13
outbreaks fit it. Outbreaks found and precision are not affected, since
each outbreak counts once; the number of clusters per outbreak is (2.20).
It is corrected in `R/reconcile_suppress_names.R`. That changes what the
board shows, as does the marker column with the episode rule that came
with it, so 0.30.0 is measured again, on seeds 69 to 102. The results
above, on seeds 35 to 68, are of the code before both and are replaced.

**`chance_reference.R`** looked for generated cases under the cluster's
pathogen name. Clusters carry the formal name since 0.29.0, so it stopped
on every history. It now resolves the names, and gives the published
reference of 0.28.0 again to the last digit.

**The study of the final code (26 December 2026).** Seeds 69 to 102, code
digest `66fe7e9295`, 186 outbreaks of 3 or more cases, 884 weekly runs,
9 workers. It was interrupted after 116 of its 3,584 replicates and resumed
from them with the same code; the other 3,468 took 3 hours and 56 minutes,
which is the `elapsed_minutes` of `study_meta.csv`. Every weekly-count
comparator now also ran at every setting on every lattice level.

| | 0.28.0 (95% interval) | 0.30.0, first study | 0.30.0, final code (95% interval) |
|---|---|---|---|
| Outbreaks found | 88.6% (83.2 to 92.8) | 90.1% | 89.8% (84.5 to 93.7), 167 of 186 |
| Of 5 or more cases | 94.7% (89.8 to 97.7) | 92.0% | 93.2% (87.9 to 96.7), 138 of 148 |
| Precision | 82.6% (76.6 to 87.6) | 81.2% | 78.8% (72.8 to 84.0) |
| False alarms per 100 runs | 4.0 (2.8 to 5.5) | 4.6 | 5.2 (3.8 to 6.9), 46 |
| F2 | 0.874 (0.841 to 0.905) | 0.881 | 0.874 (0.841 to 0.904) |
| F1 | 0.855 (0.822 to 0.889) | 0.854 | 0.839 (0.805 to 0.873) |

Every measure lies within the interval of 0.28.0, so 0.30.0 passes. Against
0.28.0 the difference in F2 is 0.000 (-0.045 to 0.045), in precision -0.038
(-0.105 to 0.029; p = 0.39) and in false alarms p = 0.27. Precision was
lower than that of 0.28.0 in both studies of 0.30.0, though neither
difference is larger than chance explains. Each version was measured on
histories of its own, so the comparison cannot tell a small loss from
none.

- EpiSODIC finds the most outbreaks of the 31 rows of the main table, p <= 0.002 against each; the next is the space-time scan at 0.05 (146, 78.5%, precision 24%). It has the highest F2 (0.874, next 0.728 for the scan at 0.01) and F1 (0.839, next 0.738 for the same-place rule of 3 in 14 days).
- The same five settings as before are more precise, with fewer false alarms. They find 49.5% to 63.4% of the outbreaks.
- Small outbreaks are its weak side. Of 38 outbreaks of 3 or 4 cases it finds 29, the same-place rule of 3 in 28 days 36 with 63 false alarms, and that of 2 in 14 days all 38 with 517. Of 18 outbreaks of 2 cases it finds 1, the last rule 15. Over all 204 outbreaks it finds 82.4%, no longer significantly more than the space-time scan at 0.05 (76.0%, p = 0.09).
- No setting in the main table has a shorter median time to detection than its 7 days; seven have the same. Over the whole period the space-time scan at 0.05, 1/52 and 0.01 and the same-place rule of 2 in 14 days do not differ significantly.
- Over all levels at once Shewhart (89.2% to 92.5%) and EARS C2 (84.4% to 91.9%) find about as many outbreaks and are faster (median 3 days), with 16,906 to 23,027 false alarms and a precision of about 1%. Improved Farrington at 0.001 over all levels is the best of these on F2 (0.707; 69.9% found, precision 74%), and better than over the region alone (0.538).
- EpiSODIC's own Farrington detector again adds nothing measurable: without it 167 outbreaks are found, with 44 false alarms instead of 46. Without the same-place detector 124 are found, without CUSUM 141 (and 16 false alarms). Without MEM and without the rare-pathogen trigger 167.
- Baseline and region variants, 10 histories each: precision is lowest in the metropolitan region (67%), with overdispersed counts (70%) and with a rising trend (73%), against 82% on the same seeds of the main design.

**One MRSA outbreak in 25 still stands under two names.** Of the 25 MRSA
outbreaks reached, 1 stands on the board as MRSA and as *S. aureus*,
against 16 of 22 before the correction. It is outbreak G006 of seed 73,
four cases in one nursing home, and a replay of that history shows why.
The regional CUSUM counted 20 *S. aureus* cases over 13 weeks where 7 were
expected, a rise of 13 made of cases all over the region. The regional
cluster holds only the four cases of the nursing home.
`episodic_suppression_basis()` measures those four against the rise of the
whole region (31%, where 70% is required), so nothing explains the
cluster. For the same reason the regional MRSA cluster is not filed behind
that of the institution. A rise limited to what the cluster itself can
hold, as `episodic_suppression_still_stands()` already reckons, would
settle it. That changes what the board shows and so needs a study of its
own; it is left for the next change to detection. (Built on 28 December
2026, between names only: section 0.9.0b.)

**A season declaration can hide a confirmed epidemic from the baseline.**
Found on 27 December 2026 while rebuilding the Epidemics screen; left for
the next change to detection. A season declaration (`season_started`,
`season_not_yet`, `season_ended`) is stored as a verdict in
`episodic_assessment_event`, as a classification is.
`episodic_baseline_excluded_windows_many()` takes the latest non-missing
verdict per cluster and leaves a period out of Farrington's baseline only
when that verdict is `confirmed_epidemic`. A declaration recorded after a
classification of confirmed epidemic is therefore read as the epidemic's
verdict, and its weeks return to the baseline of later runs, which raises
the threshold the next season is measured against. The redesigned
assessment pane records the declaration before the classification when
both are chosen at once, so that case is safe; a declaration recorded on
its own later is not. A replay records no verdicts, so no number in this
round depends on it. The fix is to ignore declarations when the latest
verdict is read. It changes which weeks Farrington leaves out on an
instance with assessments, and so needs a study of its own, together with
the change to suppression above. (Built on 28 December 2026: section
0.9.0b.)

---

### 0.10 The 0.30.0 study, and detection without the app (29 December 2026)

The study of 0.9 ran on commit `047708f1` (seeds 103 to 170, code digest
`8ee8a5a03f`, configuration hash `c4e3d9a846`) and is committed in
`results/`: 121 scenarios, 6,950 replicates. Its tables and figures are
`*_0.30.0.*`; it stands on its own.

Added after it: `R/detect.R`, with `episodic_detector()`, which replays
`episodic_cron()` week by week in a database of its own. No file that
detects was changed, so the study stands, though the code digest, which
covers all of `R/`, is another. On development seeds 1011, 1012 and 1013
(four years of history, 13 and 8 weekly runs) its clusters, the cases in
them and every detection were identical to those of the study's replay.

Known since: `episodic_cluster.n_cases` can be lower than the number of
cases filed under a cluster of an area or higher, because it is recomputed
over the places that carry the excess in the latest week, while cases
accumulate. All that is shown counts the filed cases: the screens, reports,
emails and plugins through `episodic_app_filed_cases()`, and
`episodic_detector()` and the scripts of the external validation by
themselves. The stored number is left alone: correcting it changes when a
closed cluster reopens, so it is a change to detection. The replay of
development seed 1012 is identical before and after.

### 0.11 MRSA and VRE at 365 days, without a rerun (1 January 2027)

Issue #105: MRSA and VRE go from an episode of 180 days to 365, like the
carbapenemase producers, after how long carriage lasts (sources in
`source_ref` of the pathogen configuration). Not for life: EpiSODIC looks for
spread, and a carrier positive again after a year is counted again. This is a
change to detection, so the code digest `8ee8a5a03f` no longer matches, but
the study of 0.10 stands and was not rerun. Its tables and figures are left
as they are.

Why it stands: the episode length only decides for two positives of one
patient 180 to 364 days apart, and only for the MRSA family; comparators never
deduplicate by patient. At commit `047708f1` every detection scenario (28, 626
replicates) was replayed with only the MRSA family's cases (reporting delays
drawn over the full history, as the study draws them). At 180 days this
reproduced the stored MRSA-family outbreaks, clusters and detections exactly;
the reverse, `main` without the MRSA family, reproduced the other pathogens'
results exactly (360 outbreaks, 1,054 clusters, 9,313 detections). At 365
days every scenario's outbreaks found, precision and false alarms stay within
the study's own 95% intervals, at most one outbreak and three false alarms
apart. `main`: 295 of 355 found at both, false alarms 88 to 91, F2 0.820 to
0.819, F1 0.804 to 0.802, time to detection unchanged. The five-seed sweeps
lose one MRSA outbreak (seed 106, OB006), about 0.03 of their F2. Scripts and
report are outside the repository, in `~/claude-rc/episodic-mdro-proof/`.

### 0.9 One generator: the study moves to `episodic_generator()` (decided and built 28 December 2026)

#### 0.9.0 What was built, and what is left

Sections 0.9.1 to 0.9.7 are the plan as it was written before the work,
with the line numbers of commit `e798fa24`. This section says what came
of it. No study seed was used and no detection code or shipped
configuration was changed.

**The generator.** `episodic_generator()` is the only one. With its
defaults it returns for a seed exactly what it did before (outputs of
eight calls hashed before and after). New, all optional:

- `n_rows = NULL`: the region's own volume, a Poisson or negative
  binomial count per pathogen per day, about two cases a day in all.
- `baseline` and `pathogen_copies`, as the old generator had them.
- `onset_window`: outbreaks begin within it, weighted by the pathogen's
  season.
- `outbreaks_per_month`: a rate instead of a number, over all pathogens
  or per pathogen. It replaces `episodic_synthetic_cases_calibration()`.
- `paired`: the outbreaks and each part of the background on random
  streams of their own. One seed then has the same outbreaks (pathogen,
  size, days) under every baseline, copy count and geography, the same
  background whatever the number of outbreaks, and with 3 outbreaks the
  first 3 of its 6.

**The harness.** `episodic_validate_detection()` and
`episodic_validate_comparator()` take `n_outbreaks` (6; 0 is the negative
control) in place of `outbreaks`, `outbreak_offsets` and
`generated_outbreaks`. Both draw their histories from
`episodic_validation_history()`, so every method sees the same.

**Where it differs from the plan, or fills it in.**

1. *Separate random streams are asked for with `paired`.* The default
   had to stay as it was, and draws from one stream.
2. *Every outbreak ends before the data do*, decided by the maintainer on
   28 December 2026: the study does not measure on outbreaks that are
   still running at the last run. The length of an outbreak is drawn up
   to what the window leaves room for (176 days), and its first day so
   that it ends in time. Two consequences, from 20,000 outbreaks on
   development seeds. The longest outbreaks are not in the study: 3.5%,
   and 19% of those of MRSA, would have lasted longer. And 29% of the
   outbreaks begin in the first four weeks of the window (33% of MRSA),
   where an even spread would give 19%. The rehearsal below ran before
   this change, with outbreaks that could outlast the data.
3. *No result by setting.* The maintainer's rule that no table is split
   by setting also removed the setting rows of `sensitivity_curves.csv`
   and the setting columns of `drop_one.csv`. `outbreaks.csv` still holds
   the setting of every outbreak.
4. *Rows per outbreak shape* and the functional checks are gone from the
   validation summary: they existed for the scripted outbreaks.
5. *The ground truth keeps five columns that now have one value*
   (`expected_channel`, `expected_level`, `design`, `functional_check`
   and `label`), because the default output had to stay the same to the
   byte. They can go when that no longer matters.
6. *The last size bin is open* (20 or more cases): the new generator has
   no upper limit of 60.
7. *The background differs in detail from the old one*: ages follow the
   kind of institution, and care-home residents live at its postcode, as
   in the outbreaks.
8. *The scripts keep "development seeds" also for `generator_results.R`*
   (1001 to 1014), so its numbers moved slightly.

**The study script.**

- Seeds 103 to 170: `n_histories <- 68L` near the top of `run_study.R`,
  confirmed by the maintainer on 28 December 2026, before the study. The
  main design, the negative
  control, the drop-one scenarios, and all comparators with their
  controls use all of them.
- `n_secondary <- 10L`: the other baselines, the reporting delay, the
  second region and the seeding densities use the first 10.
- `n_curve <- 5L`: the operating points and the alarm burden use the
  first 5.
- At its start it names every missing package at once and stops. It logs
  to `results/run_study.log`, resumes from its cache, and refuses a cache
  of other code or of a rehearsal.
- `clusters.csv` is written as `clusters.csv.gz`; the scripts that read
  it follow.

**On the server.** From a clone on this branch:

```bash
git pull
EPISODIC_VALIDATION_WORKERS=15 nohup Rscript data-raw/validation/run_study.R &
tail -f data-raw/validation/results/run_study.log
```

Or on a computing cluster with Slurm, which has more cores:
`data-raw/validation/run_study_slurm.sh`, whose first lines give the
commands. It asks for one node with 64 cores, and has not been tried on
a cluster yet: submit its `rehearsal`, in a clone of its own, first. Run
the whole study on one machine.

After an interruption, give the same command again. When the log ends
with `done. Results in ...`:

```bash
Rscript data-raw/abstract_escmid_2027/chance_reference.R data-raw/validation/results 50
Rscript data-raw/validation/table_results.R
Rscript data-raw/validation/table_results.R 3 full
Rscript data-raw/validation/table_results.R 2
Rscript data-raw/validation/headline.R
Rscript data-raw/abstract_escmid_2027/figure2_precision.R
Rscript data-raw/abstract_escmid_2027/figure3_coverage.R
Rscript data-raw/abstract_escmid_2027/figure_recall.R
Rscript data-raw/abstract_escmid_2027/figure_board.R
```

**Running time.** The rehearsal (28 December, 221 replicates of 121
scenarios on development seeds 1001 and 1002, 8 workers on an Apple M4
that was also in other use) took 69 minutes and ran to the end. Each
scenario's mean time per replicate, times its number of histories in the
study, adds up to about 181 hours of one core: 94 for the comparators
(6,324 replicates, most of the time in the Improved Farrington per
institution and ward), 58 for the main design, control and drop-one
(476), 13 for the secondary scenarios (90) and 16 for the curves (60).
Divided over 15 workers that is about 12 hours at the speed of that
machine. The server was not measured: up to a day would not be a
surprise. The slowest replicate, eight copies of the pathogens, took 48
minutes, below which no number of workers brings the study.

After it, every table, headline and figure script ran on its output. Two
first stopped on a comparator that had raised no alarm at all (EARS C3
per ward, on two histories): its precision is now NA in the tables, as
everywhere else, and figure 2 leaves it out and says so.

**Decided by the maintainer on 28 December 2026, before the study.** 68
histories; every patient is a confirmed case (`confirmed` stays at 1);
and point 2 above. Nothing about the generator is left open.

**Texts that still quote the old study**, left as they were, to be filled
from the new one:

- `index.md`: the opening claim, the results table, the notes under it.
- `NEWS.md`, 0.30.0: "The published validation results are those of this
  version".
- `vignettes/detection-validation.Rmd`, "What the study found", which is
  filled from `vignettes/validation_headline.csv` and
  `validation_headline_all_levels.csv` (written by `headline.R`). Its
  sentences are guarded by a `stopifnot()`: if the new study does not
  bear them out, the vignette stops, and the text has to be rewritten,
  not the guard.
- `README.md`: the list of results files (`*_0.30.0.old.*`).
- `data-raw/validation/outbreak_realism_literature.md`: describes the
  study of 0.27.1, as history.
- The description of pull request 104: its study results, and the
  statement that the study's generator is unchanged.

Decided by the maintainer on 28 December 2026, in a session working on
the dashboard (branch `app-performance`, commit `e798fa24`). That
branch is for the user interface, so the work was deferred to this
section and nothing below has been built. Everything a session needs
to start is here; the line numbers are those of commit `e798fa24`.

**Why.** The study has always generated its histories with
`episodic_synthetic_cases()`. Its spread over wards, institutions and
municipalities follows published outbreak studies, but it draws an
outbreak's size log-uniformly from 2 to 60 cases and its duration
log-uniformly from 3 to 84 days, whatever the pathogen and setting
(`episodic_synthetic_generated_outbreaks()`, `R/cases_synthetic.R`
l. 1961 to 2041). `episodic_generator()` (`R/simulate_outbreaks.R`)
uses the same spread model and draws size and duration per setting and
pathogen from surveillance studies (`inst/extdata/outbreak_parameters.csv`,
`episodic_generator_parameters()`). The manuscript describes the
generator as drawing "sizes, durations and spread by setting and
pathogen" from the literature: that is the second, not the one every
result was measured with. The 0.28.0 study (seeds 1 to 34) and both
0.30.0 runs (seeds 35 to 68 and 69 to 102, `study_seeds.csv`) were on
`episodic_synthetic_cases()`; section 0.8 states it.

#### 0.9.0b Changes to detection before the study (28 December 2026)

The maintainer decided that every change to detection still open goes in
before the one study of 0.30.0. Built in commit `fd6be61a`, each with a
test:

1. *Settings reach what lies within a listed pathogen.* A pathogen in the
   case data that the pathogen configuration or `same_place.overrides` does
   not name takes the settings of the nearest one it lies within that is
   named: species, complex, genus, or the catalogue's `parent`
   (`episodic_pathogen_within()`). Family and order are left out. The
   rare-trigger list is not taken over.
2. *One outbreak under two names.* Between names, a cluster's rise is at
   most the cases it holds itself. Between levels the rise is measured as
   before: a regional cluster can hold one hospital's cases while the rest
   of the region rises too, and must not be filed behind that hospital
   (`test-reconcile_suppress.R`, "a diffuse regional rise").
3. *Season declarations.* They no longer count as the latest
   classification, in `episodic_baseline_excluded_windows_many()` and in
   the run's cool-down check. A declaration alone still keeps a cluster
   from closing by itself, as before.
4. *MEM and the effect-size floor.* MEM is not held to it. Where MEM and an
   outbreak detector flag the same stream and their merged signal does not
   clear the floor, the epidemic opens on MEM's detection alone.
5. *One season is one epidemic* (commit `3dc771d5` and the one after it). Without the floor, a
   count that dipped below MEM's threshold and crossed it again opened a
   second or third epidemic in the same season. The crossing is now
   linked to the epidemic the season already has
   (`episodic_reconcile_find_season()`), and nothing else about that
   epidemic changes. Do not extend it: two earlier versions did, the
   first always and the second only where no outbreak detector had
   signalled in it, and lost 2 of 86 and 1 of 285 outbreaks, which
   drowned in the cases of the weeks between.

**Considered and not built.** A same-place or rare-pathogen detection that
clears the floor by itself does not open a cluster when it is merged with
a weaker Farrington or CUSUM one. Letting it open one changed nothing: on
68 development histories every entry was the same with and without. The
rule set beforehand (F2 up, with the interval of the paired difference
above zero, and precision not down) was not met.

**Measured on development seeds, EpiSODIC alone, outbreaks of 3 or more
cases.** Not study results, and not to be quoted.

| | Histories | Found | False alarms | Precision | F2 |
|---|---|---|---|---|---|
| Before the four changes | 1001 to 1034 | 137 of 175 | 50 | 73.8% | 0.774 |
| With them | 1001 to 1034 | 137 of 175 | 47 | 74.9% | 0.776 |
| With them | 1001 to 1068 | 282 of 346 | 78 | 78.7% | 0.809 |
| The 43 in which a season signal that opened again took up a real outbreak: without one epidemic per season | 43 | 182 of 221 | 48 | 79.5% | 0.818 |
| The same: with it | 43 | 182 of 221 | 48 | 79.5% | 0.818 |

In those 43 histories the seasons (RSV, influenza A and norovirus, 129 in
all) with two or more epidemics on the board fell from 61 to 22. In the 22
an outbreak detector cleared the floor later in the season and opened an
epidemic of its own, as it should. Seasons without any MEM entry on the
board rose from 9 to 15: their epidemic is suppressed behind an
institution's outbreak, and the later crossings no longer show beside it.

#### 0.9.1 The decisions

1. **One generator in the package.** `episodic_generator()` (with
   `episodic_simulate_outbreaks()`) is the only one.
   `episodic_synthetic_cases()` is removed, with everything that serves
   only it. The demo already uses the new one (`episodic_demo_cases()`,
   `R/demo.R`, commit `e798fa24`).
2. **The validation study is run again on it, for 0.30.0**, before the
   external validation at the two sites: a full study on seeds no
   version was measured or developed on, against all seven comparators.
   Every number and figure of the manuscript is derived again from it.
3. **What the study needs from the generator goes in as optional
   arguments** of `episodic_generator()`, with defaults that leave
   its present behaviour unchanged (see 0.9.3).
4. **Recall by size, reported separately for 3 to 4 cases and for 5 or
   more** in the manuscript. `table_results.R` already breaks outbreaks
   down at these boundaries (`size_bins`, l. 126: 2, 3 to 4, 5 or more).
5. **No rare-pathogen scenario in the generator.** One case is never an
   outbreak. The rare-pathogen trigger exists to show one case of a
   curated organism (*N. meningitidis*, Ebola virus, West Nile virus
   and the like); a case that is there is found, so there is nothing
   to measure. Several cases are detected by the trend detectors. The
   trigger stays as it is.
6. **The 0.28.0 baseline lapses, and no new baseline is set.** The rule
   that a new version must fall within EpiSODIC's 0.28.0 intervals
   assumed the same generator, and does not apply to a study on another.
   The maintainer's words: "No new baseline". As read here: the new
   study's results stand on their own, and EpiSODIC is compared with
   the seven comparators on the same histories, as before. Confirm with
   the maintainer before writing this into the repository's `CLAUDE.md`
   or the validation README.

#### 0.9.1a The open points, answered (28 December 2026)

The maintainer answered the open points of this section the same day.
These answers override anything below that says "ask" or "the
maintainer's choice".

1. **Baseline.** Confirmed: no baseline. The new results stand on their
   own, compared with the seven comparators on the same histories.
   Write this into the repository's `CLAUDE.md` and the validation
   README in place of the 0.28.0 interval rule.
2. **`reference_shapes` goes, and nothing takes its place.** Decided by
   the maintainer later the same day, over an earlier wish for results
   by setting and by pathogen: no table is split by hospital ward,
   long-term care or community. The tables and figures keep the
   structure of the 0.30.0 study: the results table with every
   comparator at its settings, sorted by the detector's name; the full
   table over all levels for the supplementary material; and the board
   figure, figure 2 and figure 3.
3. **`episodic_synthetic_cases_calibration()` is replaced** by an option
   of the single generator (a history to tune a configuration against),
   and removed.
4. **Onset is weighted by the pathogen's season** inside the evaluation
   window, as `episodic_generator()` does now.
5. **Many outbreaks.** The intervals narrow as more outbreaks are
   included, the 5-or-more group's in particular. Size the number of
   histories for a narrow interval in that group, and state the number
   in the protocol before the run. Of 10,000 outbreaks drawn with
   `episodic_simulate_outbreaks()` (seeds 1001 to 1010), 16% have 2
   patients, 20% 3 to 4 and 64% 5 or more; in the old study 9%, 19% and
   73% of 204. At six outbreaks per history and 94% found, the exact
   interval of the 5-or-more group is about 9 percentage points wide
   with 34 histories, 6 with 68, 5 with 102 and 4 with 136. The old
   study took 236 minutes with 34 histories and 9 workers. More
   histories, not a higher density: precision depends on the density.
6. **The three realism gaps are reported** as limitations, not corrected
   before the study.
7. **File names.** Done on 28 December: every file of the 0.30.0 study
   on the old generator is `*_0.30.0.old.*`, its scenario results are in
   `results/raw_0.30.0.old/`, and its figures are named likewise. The
   files of `generator_results.R` keep their name, as they describe
   `episodic_simulate_outbreaks()`. The new study's results take the
   plain `_0.30.0` names.
8. **Size of `clusters.csv`.** It is 66 MB for 34 histories, and GitHub
   refuses a file above 100 MB. With more histories it has to be written
   compressed, or left out of git and attached to the release.

**Where.** The dashboard work is in `v0.30.0-improved-farrington-default`.
The generator is rebuilt there first: 0.9.3, 0.9.4 and 0.9.6, up to and
including a quick run of the study script on development seeds. The
study itself is a separate step, after the maintainer has agreed to the
number of histories.

#### 0.9.2 The two generators as they are

| | `episodic_synthetic_cases()` (to go) | `episodic_generator()` (stays) |
|---|---|---|
| File | `R/cases_synthetic.R` l. 277 | `R/simulate_outbreaks.R` l. 155 |
| Arguments | `start_date`, `end_date`, `seed`, `outbreaks`, `outbreak_offsets`, `pathogen_copies`, `generated_outbreaks`, `generated_window`, `baseline`, `geography` | `n_rows`, `n_outbreaks`, `start_date`, `end_date`, `pathogens`, `settings`, `confirmed`, `geography`, `parameters`, `seed` |
| Background volume | Absolute: each pathogen's daily mean from `episodic_synthetic_pathogen_profiles()` and its season, drawn by `episodic_synthetic_baseline_cases()` (l. 965). The number of rows follows from the period. | Fixed total: `n_rows` minus the outbreak cases, spread over the days and pathogens by their season curves (`episodic_simulation_background_cases()`, l. 682); the expected count per day is `curves * n_background / sum(curves)`. |
| Baseline variants | `baseline = list(overdispersion, trend, holidays, season)` (`episodic_synthetic_baseline_options()`, l. 1086; `episodic_synthetic_baseline_multiplier()`, l. 1150) | None |
| Copies of pathogens | `pathogen_copies` (`episodic_synthetic_pathogen_copies()`, l. 779), background only, drawn after everything else | None |
| Scripted outbreaks | `outbreaks`: six shapes, `RARE`, `WARD`, `LTC`, `PS`, `PROP`, `WAVE` (`episodic_synthetic_outbreak_catalogue()`, l. 1184, one function each at l. 1636 to 1818), anchored to `end_date`, moved back by `outbreak_offsets` | None |
| Generated outbreaks | `generated_outbreaks` per history. Setting hospital/LTC/community at 0.4/0.3/0.3; pathogen evenly from `episodic_synthetic_setting_pathogens()`; size and duration log-uniform 2 to 60 and 3 to 84; onset uniform in `generated_window` (default the last 182 to 14 days, `episodic_synthetic_generated_window()`, l. 1842); days within the outbreak `onset + floor(duration * rbeta(n, a, b))` with `a, b ~ U(1, 3)` | `n_outbreaks`. Setting by `episodic_simulation_setting_weights` (0.4/0.3/0.3, l. 418), shared evenly over that setting's pathogens in `parameters`; size a truncated log-normal fitted to the quartiles (`episodic_simulation_fit_size()`, cut at 1.5 and `size_max + 0.5`, so at least 2 patients); duration log-normal from the quartiles, shifted by `duration_size_slope * log(n / size_median)`; onset over the whole period, weighted by the pathogen's season curve; same Beta placement of days; `confirmed` thins the cases, keeping at least one |
| Spread | `episodic_synthetic_generated_spread()` (l. 2098) | the same function |
| Random streams | Generated outbreaks on a stream of their own, `set.seed(seed + 7919)`, so one seed gives the same outbreaks whatever the baseline options and copies: the robustness scenarios are paired on this | One stream: outbreaks are drawn first, then the background, then the shuffle and the keys |
| Keys | `SYN-`, `LABSYN-`; outbreak ids `G001` and the six names | `SIM-`, `LABSIM-`, patients `PT-`; outbreak ids `OB001` |
| Ground truth | `attr(cases, "episodic_ground_truth")` from `episodic_synthetic_truth()` (l. 1430); `outbreak_id` column dropped | the same attribute and function, plus `n_patients`; the `outbreak_id` column is kept as the last column |

Shared internals that stay (used by the new generator): 
`episodic_synthetic_pathogen_profiles`, `_geography`, `_geography_name`,
`_seasonal_mean`, `_places`, `_provinces`, `_generated_spread`,
`_case_rows`, `_ltc_pc`, `_ward_draw`, `_truth`, `_truth_single`,
`_truth_empty`, `_truth_setting`, `_truth_excess`, and the geography
helpers `_institutions`, `_municipalities`, `_wards`, `_specialism`,
`_pc_pool`, `_geographies`, `_week_end`. `episodic_synthetic_ground_truth()`
only reads the attribute and works on either output. No code outside
`R/cases_synthetic.R` matches on the old keys or outbreak ids (checked
with `git grep`; the committed raw results do, which is history).

#### 0.9.3 What the single generator needs, as optional arguments

Each with a default that keeps today's output of `episodic_generator()`
for the same seed, so the demo and its tests do not change.

- **Background at the profiles' own volume.** The study's false alarms
  per stream-week and its PPV depend on the background's volume, which
  in every earlier study came from the pathogen profiles, not from a
  row count. Suggested: `n_rows = NULL` meaning the profiles' absolute
  daily means over the period (port of `episodic_synthetic_baseline_cases()`).
- **`baseline`**: overdispersion, trend, holidays, double season, as
  now (the robustness scenarios `baseline_overdispersed`,
  `baseline_trend`, `baseline_holidays`, `baseline_double_season`,
  `run_study.R` l. 332 to 335).
- **`pathogen_copies`**: independent background copies of the endemic
  pathogens, for the alarm-burden scenarios (`run_study.R` l. 122 and
  381 to 384).
- **An onset window** (as `generated_window`): the study puts every
  outbreak's onset in the 26-week evaluation window after 4 years of
  history (`run_study.R` l. 112 and 113). Inside the window the new
  generator weights onset by the pathogen's season; the old one drew it
  evenly. Which of the two the study uses is a design choice for the
  maintainer: the seasonal weighting is more realistic and puts more of
  the seasonal pathogens' outbreaks in winter, on a higher background.
- **Separate random streams** for the outbreaks and the background, so
  that one seed gives the same outbreaks under every baseline variant,
  copy count and geography: the robustness scenarios are paired
  contrasts and depend on it (comment at `run_study.R` l. 98 to 102).
  With `n_rows` the outbreak draws come first, so this holds already for
  the background; it must hold for every new option.
- **`geography`** exists already (northern, metropolitan).

Not needed: the six scripted outbreaks (decision 5 for `RARE`; the
others served only the `reference_shapes` scenario, below).

#### 0.9.4 The study script

- `run_study.R` l. 209 to 270: a probe history from
  `episodic_synthetic_cases()` computes `outbreak_offsets` to spread the
  six scripted outbreaks over the window. Goes.
- l. 297: `declare("reference_shapes", ...)`, and l. 1021, which reports
  it beside `main`. With the scripted shapes gone this scenario goes.
  It was never the basis of a pooled figure. Ask the maintainer whether
  any shape-by-shape result is wanted in its place before removing it.
- l. 287 (`main`), l. 323 (densities), l. 332 to 345 (robustness and the
  metropolitan control), l. 381 to 384 (copies), and the negative control
  (`outbreaks = FALSE` with no generated outbreaks): all pass
  `episodic_synthetic_cases()` arguments through
  `episodic_validate_detection()` (`R/validate_detection.R` l. 551) and
  `episodic_validate_comparator()` (`R/validate_comparator.R` l. 413).
  Both functions take the generator's arguments by name and must be
  changed to call `episodic_generator()` with the new ones; their
  Rd pages (`man/episodic_validate_detection.Rd`,
  `man/episodic_validate_comparator.Rd`) describe the old ones.
- Density: `c(half = 3, single = 6, double = 12)` outbreaks per history
  (l. 108). With realistic sizes most outbreaks are small. Before the
  study, compute from `episodic_generator_parameters()` the expected
  share of outbreaks of 5 or more cases, and from it the number of
  histories or the density that gives the 5-or-more group a usable
  interval (decision 4). How many is the maintainer's choice.
- `table_results.R`, `strategies.R`, `headline.R`, `level_results.R`,
  `size_filter.R`: read the results, not the generator; check them for
  assumptions about the old outbreak ids or the `reference_shapes`
  scenario (`table_results.R` reads both `main` and `reference_shapes`).

#### 0.9.5 Version discipline for the new study

- Detection code and shipped configuration are not changed; record the
  code hash at the start, as before.
- Pipeline checks on development seeds only (1001 and up), EpiSODIC
  alone; nothing is tuned.
- Spent: seeds 1 to 102 (`study_seeds.csv`). The next unused is 103.
  The seed check in `run_study.R` is never worked around.
- Every comparator at every setting of `comparator_settings.R` (eight
  methods, 30 settings), on the same histories.
- **Everything under `R/` is final before the study starts**, the
  dashboard included. The code hash covers all of it, and the version
  the sites install is the version the study measured.
- **File names.** See 0.9.1a, point 7: the old results are set aside,
  the new ones take the plain `_0.30.0` names.
- Known gaps of the new generator, which will now affect the headline
  (`vignette("outbreak-simulation")`, "Sources that were not used";
  `data-raw/abstract_escmid_2027/generator_results.md`): norovirus
  outbreaks in hospitals a median of 9 patients against 17 reported
  (Lopman 2003); *Salmonella* 6 against 14 (Marus 2019); 66% of
  norovirus outbreaks beginning November to April, against 82% (Wikswo
  2022). Whether any is corrected before the study is the maintainer's
  decision. A correction is a change to `outbreak_parameters.csv` or the
  season curves, made and documented before any study seed is used.

#### 0.9.6 Everything else that uses `episodic_synthetic_cases()`

At commit `e798fa24` (`git grep -c`):

- **Exports**: `NAMESPACE` l. 50 and 51 (`episodic_synthetic_cases`,
  `episodic_synthetic_cases_calibration`); `_pkgdown.yml` l. 92 and 93.
  `episodic_synthetic_cases_calibration()` (l. 2204) builds its own
  history from the old internals for tuning a configuration; it is old
  generation too. Ask the maintainer whether it goes or becomes an
  option of the single generator. Keep `episodic_synthetic_denominators()`
  and `episodic_synthetic_institution_activity()` (they draw on the
  shared geography) and `episodic_synthetic_ground_truth()`.
- **Roxygen examples and text**: `R/run_cron.R` l. 307 and 1147,
  `R/cases_check.R` l. 78, `R/import_export_export.R` l. 489,
  `R/cases.R` l. 41, `R/cases_load.R` l. 41, `R/denominators.R` l. 524,
  `R/institution_activity.R` l. 482 and 493, `R/simulate_outbreaks.R`
  (six mentions, including the "Two generators" paragraph).
- **Vignettes and front matter**: `vignettes/detection-validation.Rmd`
  l. 29 and 40 (describes the old design: rewrite with the new
  study); `vignettes/outbreak-simulation.Rmd`, section "Two generators"
  (goes); `README.md` l. 50 and 106; the repository `CLAUDE.md`
  (one mention); `data-raw/validation/README.md` (one).
- **Scripts**: `data-raw/run_test.R` l. 30 and 53;
  `data-raw/abstract_escmid_2027/chance_reference.R` l. 86 and
  `generator_results.R` l. 117 (the latter compares the generated
  outbreaks with the literature and should compare the single
  generator's).
- **Tests** (uses per file): `test-cases_synthetic.R` 18,
  `test-cases_synthetic_truth.R` 16, `test-run_cron.R` 15,
  `test-run_throughput.R` 4, and one each in `test-stale_data.R`,
  `test-shipping_readiness.R`, `test-schema_auto_migrate.R`,
  `test-reconcile.R`, `test-plugin_lifecycle.R`, `test-notify.R`,
  `test-mariadb_live.R`, `test-institution_activity.R`,
  `test-geo_data.R`, `test-forecast_epidemic_outlook.R`,
  `test-cases_synthetic_design.R`, `test-baseline_feedback.R`. Many
  assert on what the detectors find in the six scripted outbreaks
  (a ward cluster, a long-term-care outbreak, the regional wave), so
  they are rewritten, not switched: against the new generator with a
  fixed seed and its ground truth, or against small hand-built case
  frames where a test needs one exact shape. The tests of the old
  generator itself are replaced by tests of the new options (each
  option's default leaves the output unchanged for a given seed; the
  outbreaks are identical across baseline variants for a given seed).
  Run only the affected files; ask before a full run.
- **NEWS**: older entries name `episodic_synthetic_cases()` and stay as
  history; add one under 0.30.0 for the removal and the new study.
- Leave `data-raw/validation.old_0.17.0/` as it is.

#### 0.9.7 For the manuscript

`notes/argument.md` M2.2 ("size and duration designed log-uniform to
span thresholds"), `notes/knowledge/outbreak_generator.md`,
`notes/knowledge/validation_design.md`,
`notes/knowledge/validation_results.md` and `notes/numbers.md` describe
the old design and its numbers. All are rewritten from the new study's
results, never patched.

## 1. The question, and why the obvious answer is circular

EpiSODIC's dashboard has a Performance screen. It computes positive
predictive value and timeliness from the epidemiologists' own verdicts on
the clusters the system showed them. As an operational metric that is
sound: it says whether the board found the dossiers worth opening.

As evidence for a claim about a detection system it is circular, and in
one respect it is not merely weak but structurally incapable. **Sensitivity
cannot be measured that way at all.** An outbreak the detectors miss never
becomes a cluster, so it never reaches an epidemiologist, so it never
enters the denominator. A system that detected one outbreak in ten and was
right about that one would report a perfect record.

So the question this work answers is a different one: *how does EpiSODIC
perform against outbreaks that are known to be present because they were
deliberately put there?*

---

## 2. Design

### 2.1 The data, and its ground truth

`episodic_synthetic_cases()` generates laboratory surveillance data for a
fictional region: 8 hospitals (6 to 24 wards each), 20 long-term care
institutions and 36 municipalities, 64 reporting units in all. On top of a
seasonal Poisson baseline for 8 endemic pathogens it injects six
outbreaks, each shaped for a different detection channel:

| Id | Pathogen | Shape |
|---|---|---|
| `RARE` | *Neisseria meningitidis* | 1 case |
| `WARD` | *Clostridioides difficile* | 3 cases, one ward, 11 days |
| `LTC` | Norovirus | 8 cases, one nursing home |
| `PS` | Norovirus | 14 cases, one ward, tightly bunched |
| `PROP` | *Bordetella pertussis* | 15 cases, 4 generations, 20-day serial interval |
| `WAVE` | Influenza A | ~144 cases, 6 rising weeks, spread one case to a place |

The generator **returns what it injected**: one row per outbreak
(identity, pathogen, place, first/peak/last day, size) and the case-level
membership, keyed on `source_key`, read back with
`episodic_synthetic_ground_truth()`.

This matters more than it looks. Injected cases also carry a recognisable
`PT-OUTBREAK-*` patient key, and recovering membership by matching on that
string would have been easier. It would also have coupled the measurement
to a naming convention nobody has undertaken to keep, and it would have
failed *silently* - as a smaller set of outbreak cases, not as an error -
the first time the convention changed. Nothing in the harness matches on
patient keys.

### 2.2 A prospective replay, not a retrospective pass

A single detection run over the whole history sees an outbreak's last case
at the same instant as its first, so it can say nothing about timeliness.

The harness therefore steps `run_date` forward one week at a time and
hands each run **only the cases with `sample_date <= run_date`** - what a
laboratory extract taken that day would actually have contained. Each run
is a full `episodic_cron()`: detection, reconciliation, priority
scoring, lattice suppression. Clusters persist between runs exactly as
they do in production.

Each replicate builds its own throwaway SQLite database with `tempfile()`,
writes its own instance configuration into a temporary directory, and
removes both afterwards. No replicate touches a live instance, and none
goes through `episodic_demo()`.

### 2.3 How a cluster is matched to an outbreak

On the cases themselves, in both directions. Never on overlapping dates:
an endemic winter cluster spans the same fortnight as a seeded outbreak
and shares not one case with it.

- An **outbreak is detected** when some cluster's final membership holds at
  least `min_recall` of its cases.
- A **cluster is a true positive** when at least `min_precision` of *its
  own* cases are excess, from whichever seeded outbreaks: an area or
  region made of two concurrent outbreaks is a correct signal at its own
  level. Finding an outbreak still takes a cluster that is mostly that
  one. Anything else is a false
  alarm - including a cluster holding every case of an outbreak and forty
  endemic ones besides, because a dossier that is one part outbreak to
  five parts background is not a dossier about the outbreak.

Both thresholds default to 0.5 and both are swept (§4.6). A cluster merged
into another is not counted at all: it was never a dossier anyone was
shown.

### 2.4 Three delays, because there are three claims

Reporting one number as "the detection delay" would be choosing rather
than measuring. All three are reported:

- **`delay_from_open`** - to the run that first raised the cluster that
  turned out to be this outbreak, whatever it held then. The most
  generous.
- **`delay_from_first`** - to the first run at which that cluster held
  `min_recall` of the outbreak *as it stood that day*. The operational
  answer: the day a dossier existed that was mostly this outbreak.
- **`captured_run`** - to the first run at which it held `min_recall` of
  the whole outbreak, cases still to come included. Partly a measure of
  how fast the outbreak grew.

Delay from the outbreak's **third** case is reported as well, since onset
is not observable in practice and three cases is roughly when a human
starts wondering.

### 2.5 Four conventions that do the heavy lifting

1. **A metric with no denominator is `NA`, never 0.** A history with
   nothing injected has no sensitivity; that is not a sensitivity of zero,
   and averaging it as one would be a straightforward error.
2. **An outbreak nothing found is right-censored, not dropped.** A median
   delay computed over the outbreaks that *were* detected is biased
   downward, and the bias is worst exactly where the method is weakest,
   because the shapes it misses are the slow ones. A Kaplan-Meier estimate
   over all outbreaks that began inside the window, censoring the misses at
   the time they were watched for, is reported alongside the plain median
   and the share never detected. Never quote the plain median alone.
3. **Seeds are the replicates.** One realisation of a stochastic generator
   is an anecdote. Every figure is summarised as a median and
   interquartile range across seeds, *and* pooled with an interval:
   Wilson for proportions, exact Poisson for rates.
4. **Rates carry their denominator.** False alarms are reported per
   stream-week, with the stream-week count stated on the same row. A count
   of false alarms without its denominator is uninterpretable, and the
   denominator here is large and moves with the configuration.

---

## 3. What was run

| | |
|---|---|
| Package version | 0.17.0 |
| Evaluation window | 26 weekly runs, 2026-01-04 to 2026-06-28 |
| History before the window | 4 years |
| Seeds | 20 (5 for the operating-point sweep) |
| Matching thresholds | `min_recall` 0.5, `min_precision` 0.5 |
| Detector settings | the shipped defaults, unmodified |

Four years of history is not arbitrary. Farrington needs
`(farrington$b + 1) x 52` weeks before it will fit at all (`b = 2`, so 156
weeks), and MEM needs two full seasons. An evaluation window opening
before that measures the warm-up rather than the method.

Eleven scenarios:

| Scenario | What it is for |
|---|---|
| `main` | The shipped configuration, all four detectors |
| `negative_control` | The same history with nothing injected |
| `drop_farrington`, `drop_mem`, `drop_same_place`, `drop_rare_trigger` | What each detector adds |
| `comparator_same_place_7`, `comparator_same_place_14` | A naive N-cases-at-one-place rule |
| `comparator_shewhart` | A 2-SD control limit on weekly regional counts |
| `comparator_same_place_14_control`, `comparator_shewhart_control` | Those rules on a clean history |
| `sweep_*` (6 points) | Sensitivity against false alarms as thresholds move |

The naive same-place rule is run at **both** three-in-seven days (the
obvious trivial rule) and three-in-fourteen (what EpiSODIC's own
`same_place` is configured for). Reporting only the tighter setting would
have made the comparator look weak for a reason that has nothing to do
with it being naive.

Detectors are switched off through `config$<detector>$enabled`, which is
part of `config_hash`, so two runs with different detectors active cannot
be confused for one another in the record.

### Where the outbreaks sit

All six are anchored to the end of the generated window by default, which
would place every one of them in the last eight weeks of a twenty-six week
evaluation. The study disperses them with `outbreak_offsets`, computed
from each outbreak's own span so that all six *begin* inside the window,
and the script reports any that did not.

---

## 4. Results

Numbers are in `results/`. Every row carries the package version, the
resolved `config_hash`, and the seeds, runs and stream-weeks behind it.

### 4.1 Detection performance

20 seeds x 26 weekly runs, 468,710 stream-weeks, config `9b97cc3f4a58`,
EpiSODIC 0.17.0. Proportions carry Wilson intervals, rates exact Poisson
intervals.

| | value | 95% CI |
|---|---|---|
| **Sensitivity** | 119/120 = **0.992** | 0.954-0.999 |
| **PPV** | 156/199 = **0.784** | 0.722-0.835 |
| **PPV after lattice suppression** | 156/199 = 0.784 | 0.722-0.835 |
| **False alarms** | 43/468,710 = **9.2 x 10<sup>-5</sup> per stream-week** | 6.6-12.4 x 10<sup>-5</sup> |
| **All alarms** | 199/468,710 = 4.2 x 10<sup>-4</sup> per stream-week | 3.7-4.9 x 10<sup>-4</sup> |
| Never detected | 1/120 = 0.008 | 0.001-0.046 |

Per outbreak shape, over 20 seeds each:

| Shape | Detected | | Design channel | Detected |
|---|---|---|---|---|
| `RARE` | 20/20 | | `rare_trigger` | 20/20 |
| `WARD` | 20/20 | | `farrington` | 20/20 |
| `LTC` | 20/20 | | `same_place` | 79/80 |
| `PS` | 20/20 | | | |
| `PROP` | **19/20** | | | |
| `WAVE` | 20/20 | | | |

PPV by the detector that first raised the cluster:

| First detector | PPV | |
|---|---|---|
| `rare_trigger` | 20/20 = 1.000 | |
| `farrington` | 50/53 = 0.943 | 0.846-0.981 |
| `same_place` | 84/110 = 0.764 | 0.676-0.833 |
| `farrington+mem` | 2/3 = 0.667 | 0.208-0.939 |
| **`mem` alone** | **0/13 = 0.000** | **0-0.228** |

Case-level agreement is not marginal. The median cluster was **0.983**
outbreak cases by its own composition, and the median outbreak was
captured at **recall 1.00** by its best-matching cluster.
**Fragmentation was 1** for every detected outbreak: none was split
across dossiers.

### 4.2 Timeliness

Medians with interquartile range across seeds, over the 119 detected
outbreaks that began inside the evaluation window.

| | median | IQR |
|---|---|---|
| Delay from the outbreak's first case | **6 days** | 5.5-6 |
| Delay from the run that first raised the cluster | 6 days | 5.5-6 |
| Delay from the outbreak's third case | **5 days** | 3-6 |
| Kaplan-Meier median, misses censored | **5 days** | 119 events of 120 |
| Cases still to come at the moment of detection | **0.130** | 0.071-0.223 |
| Detected before the outbreak's own peak | 30/119 = **0.252** | 0.183-0.337 |

The Kaplan-Meier median and the plain median agree here because almost
everything was detected. They would not agree on a method that missed
more, which is why both are reported.

### 4.3 Alarm burden and specificity

| | |
|---|---|
| Streams watched per run | median **903** (IQR 893-907) |
| New clusters per run | median **0** (IQR 0-0), 199 over 520 run-weeks |
| Negative control alarm rate | 32/466,037 = **6.9 x 10<sup>-5</sup> per stream-week** |

The negative control is the same endemic history with nothing seeded in
it, so every alarm on it is false by construction. It produced **32 alarms
across 20 seeds and 26 weeks** - about 1.6 dossiers per six-month replay
across nine hundred streams. On the seeded data the false-alarm rate is
9.2 x 10<sup>-5</sup>, statistically indistinguishable from the control's
6.9 x 10<sup>-5</sup>, which is what you would expect if the seeded
outbreaks are not themselves generating spurious neighbours.

Lattice suppression removed nothing (§5.3).

### 4.4 What each detector contributes

| Removed | Sensitivity | Lost | False alarms | Shapes it alone found |
|---|---|---|---|---|
| `same_place` | 0.592 | **0.400** | 43 -> 17 | WARD 20/20, PROP 19/20, LTC 9/20 |
| `rare_trigger` | 0.825 | 0.167 | 43 -> 43 | RARE 20/20 |
| `farrington` | 0.942 | 0.050 | 43 -> 42 | WAVE 6/20 |
| `mem` | 0.992 | **0.000** | 43 -> 29 | none |

Which detector got there first, per shape, over 20 seeds:

| Shape | First detector |
|---|---|
| `RARE` | `rare_trigger` 20/20 |
| `WARD` | `same_place` 20/20 |
| `PROP` | `same_place` 19/19 |
| `LTC` | `same_place` 15/20, `farrington` 5/20 |
| `PS` | `same_place` 18/20, `farrington` 2/20 |
| `WAVE` | `farrington` 18/20, `farrington+mem` 2/20 |

Two things are worth stating plainly.

**Farrington's contribution looks small and is not.** Removing it costs
only 0.05 sensitivity, because `same_place` picks up most shapes anyway.
But it is the only detector that finds the regional wave - the diffuse
signal deliberately spread one case to a place so that no local rule can
see it - and it does so with the highest PPV of any channel (0.943).
A drop-one figure understates a detector that covers a shape nothing else
covers.

**MEM contributes nothing here, and it is not because it is idle.** MEM
fired on 29 of the 199 clusters. Thirteen were raised by MEM alone, and
**all thirteen are false alarms** - every one region-level, every one RSV
or Influenza A, across 8 of the 20 seeds. The other 16 are
`farrington+mem`, all Influenza A, 14 of them the seeded wave that
Farrington found too.

MEM is doing exactly what MEM is for: detecting the onset of the epidemic
season in seasonal respiratory viruses, on four years of history that
contains precisely that.

**That 0/13 is partly an artefact of the ground truth, and must not be
read as damning.** The generator injects six outbreaks and none of them is
"the influenza season started", so a seasonal onset can never be scored a
true positive - there is nothing in the truth table for it to match, and
it is counted a false alarm by construction. The measurement says *MEM's
output does not correspond to any seeded outbreak*, which is true and is
not the same statement as *MEM's output is worthless*. Measuring MEM
fairly would require the seasonal onset to be a labelled ground-truth
event, which it is not (§5.3, and issue #46).

Nor is MEM redundant with Farrington, which the drop-one figure might be
taken to imply. Farrington compares the current week against the same
calendar weeks of previous years, so it is *designed to be blind to
expected seasonality*: a normal winter rise is what its baseline predicts,
and it does not fire. Farrington answers "is this more than the season
would predict?"; MEM answers "has the season started?". The study shows
the difference empirically - on all 13 MEM-only clusters, Farrington was
silent. Nothing else in the system produces that signal.

What survives the caveat is narrower and still real: under an assessment
queue whose unit is "a possible outbreak to investigate", MEM contributes
about one dossier per seasonal pathogen per year that is not one, and an
epidemiologist opening it would classify it `expected_variation`. Whether
a seasonal onset should be a cluster at all, or a distinct class of signal
with its own place in the app, is issue #50. It is deliberately left open
rather than settled by moving a threshold.

### 4.5 Does the priority score rank the real ones first?

| | median | IQR |
|---|---|---|
| **AUC, true positives against false alarms** | **0.866** | 0.792-0.961 |
| Priority score, true positives (n = 156) | 58.0 | 57.3-59.3 |
| Priority score, false alarms (n = 43) | 47.3 | 43.0-50.3 |

The score does rank real outbreaks above false alarms, with an AUC
around 0.87 and a median separation of roughly eleven points. The
calibration by score band is in `priority_score_calibration.csv`; with 199
clusters in five bands it is thin, and should be read as indicative.

### 4.6 Robustness to the matching thresholds

The headline does not depend on the pair chosen. `min_precision` cannot
affect sensitivity and `min_recall` cannot affect PPV, and the table shows
exactly that, which is also a check that the two rules are independent as
intended.

Sensitivity, by `min_recall` (rows):

| | 0.2 | 0.35 | 0.5 | 0.65 | 0.8 |
|---|---|---|---|---|---|
| **0.2** | 1.000 | 1.000 | 1.000 | 1.000 | 1.000 |
| **0.35** | 1.000 | 1.000 | 1.000 | 1.000 | 1.000 |
| **0.5** | 0.992 | 0.992 | 0.992 | 0.992 | 0.992 |
| **0.65** | 0.992 | 0.992 | 0.992 | 0.992 | 0.992 |
| **0.8** | 0.958 | 0.958 | 0.958 | 0.958 | 0.958 |

PPV, by `min_precision` (columns): 0.844, 0.784, 0.784, 0.754, 0.688.

Over the whole grid sensitivity moves between 0.958 and 1.000, and PPV
between 0.688 and 0.844. Nothing here rests on the 0.5/0.5 default.

### 4.7 Against a rule anyone could write in an afternoon

Same generated data, same replay, same metrics.

| | sensitivity | PPV | alarms per unit-week | denominator |
|---|---|---|---|---|
| **EpiSODIC** | **0.992** | **0.784** | 4.2 x 10<sup>-4</sup> | 468,710 stream-weeks |
| Naive same-place, 3 in 14 days | 0.667 | 0.433 | 3.9 x 10<sup>-4</sup> | 501,009 place-weeks |
| Naive same-place, 3 in 7 days | 0.500 | 0.604 | 2.0 x 10<sup>-4</sup> | 501,009 place-weeks |
| 2-SD Shewhart on weekly regional counts | 0.625 | 0.451 | 6.3 x 10<sup>-2</sup> | 4,697 pathogen-weeks |

**Read the denominators before comparing the rates.** They are not the
same unit: EpiSODIC watches the lattice, the same-place rule watches
places, and Shewhart watches one series per pathogen. Only the sensitivity
and PPV columns are directly comparable.

The naive same-place rule is run at three-in-fourteen days, which is what
EpiSODIC's own `same_place` is configured for, as well as at the tighter
three-in-seven. At the matched setting it reaches 0.667 sensitivity at
0.433 PPV; EpiSODIC reaches 0.992 at 0.784 on the same data. The margin is
therefore not an artefact of giving the comparator a harsher parameter.

On a clean history both comparators alarm as well: the same-place rule at
2.0 x 10<sup>-4</sup> per place-week, Shewhart at 4.1 x 10<sup>-2</sup> per
pathogen-week.

### 4.8 The operating-point curve

Five seeds per point, otherwise the main configuration. **This is a curve
for the paper, not a proposal to move the shipped defaults.**

| Setting | Sensitivity | PPV | False alarms per stream-week | Median delay |
|---|---|---|---|---|
| **shipped** (alpha 0.05, 3 in 14) | 1.000 | 0.760 | 1.0 x 10<sup>-4</sup> | 6 days |
| farrington alpha 0.01 | 1.000 | 0.714 | 1.2 x 10<sup>-4</sup> | 8.5 days |
| farrington alpha 0.10 | 1.000 | 0.717 | 1.3 x 10<sup>-4</sup> | 6 days |
| same_place 2 in 14 | 1.000 | 0.534 | 6.9 x 10<sup>-4</sup> | 6 days |
| same_place 4 in 14 | 0.967 | **0.867** | **5.1 x 10<sup>-5</sup>** | 5.5 days |
| same_place 3 in 7 | 0.900 | 0.848 | 6.0 x 10<sup>-5</sup> | 5 days |

Loosening `same_place` to two cases costs a great deal of PPV and gains no
sensitivity. Tightening it to four raises PPV to 0.867 and halves the
false-alarm rate for 0.033 of sensitivity. Whether that is a trade worth
making is a decision for the maintainer, taken deliberately and
separately; it is recorded here because the sweep found it, not because
this work is recommending it.

### 4.9 Reproducibility

The study was run twice from a cleared cache with the same seeds, and the
main scenario came out identical to the case: 119/120, 156/199, 43 false
alarms of 468,710 stream-weeks, median delay 6 days, same `config_hash`.
The seeds fully determine the result.

---

## 5. What is wrong with this

The section a critical reviewer should read first.

### 5.1 It is synthetic data, and one generator

Every result is conditional on `episodic_synthetic_cases()` being a fair
model of laboratory surveillance data, which it is not claimed to be. The
baseline is a seasonal Poisson process with no reporting-delay structure
beyond a short receipt lag, no outbreaks other than the six injected, no
data-quality faults, no changes in testing policy, and no correlation
between places. Real surveillance data has all of these, and each one
would be expected to *raise* the false-alarm rate.

The figures here are therefore an upper bound on performance and a lower
bound on alarm burden. They are useful for comparing detectors against
each other on identical data, and for the drop-one and comparator
contrasts, which are internally controlled. They are not a prediction of
what a laboratory will see.

### 5.2 Six outbreaks, one shape each

Sensitivity per shape rests on twenty Bernoulli trials, one per seed, and
its interval is correspondingly wide. The six shapes were chosen to
exercise different channels rather than to sample the space of real
outbreaks, and there is exactly one instance of each per replicate.

### 5.3 The generator cannot exercise lattice suppression

Fragmentation was 1 for every detected outbreak, so no outbreak ever
surfaced as a redundant parent and child at once, so lattice suppression
never fired and PPV before and after it is identical. That mechanism is
therefore **untested by this study**, and its absence from the results
should not be read as evidence that it works. It is a gap in the
generator, and it is recorded on issue #46.

### 5.4 The ground truth contains only outbreaks

The six injected events are all outbreaks in the ordinary sense: a rise
above what is expected, at a place or across a region. The truth table
contains no *seasonal epidemic onset*, even though the generator produces
seasonal baselines for eight pathogens across four years and an
epidemiologist would certainly call the start of the influenza season a
reportable moment.

Any detector whose job is to identify that moment is therefore scored
against a ground truth that does not contain it, and every signal it
raises is a false alarm by definition. This is exactly what happened to
MEM (§4.4), and it is why that result is presented with a caveat rather
than as a verdict. The same caution applies to any future detector aimed
at something the generator does not label.

### 5.5 The matching rule is a choice

`min_recall` and `min_precision` at 0.5 are defensible and arbitrary. The
threshold sweep (§4.6) exists so that a reader can see how much the
headline moves; it moves, and the direction is what you would expect.
Anyone quoting a single number should quote the threshold with it.

### 5.6 The version measured is the version this harness fixed

Building the harness uncovered defects that were fixed before the study
ran. The most consequential: the geography was resolved from two places
inside one run, so every geographic stream matched no case, so **Farrington
and MEM produced nothing at all** at the area, province and region levels.
Before that fix the study found zero Farrington detections across
twenty-six weeks and nine hundred streams.

These results therefore describe EpiSODIC 0.17.0 and **do not describe any
earlier version**. Anyone comparing against an older deployment is
comparing against different software. The defects and their fixes are in
`NEWS.md` and in pull request #49.

### 5.7 Detection is not assessment

The harness measures which clusters were raised, not what an
epidemiologist did with them. The priority-score discrimination in §4.5 is
the closest it comes to the triage question, and it measures the score's
ranking against ground truth rather than against a human's judgement.

---

## 6. Reproducing it

```bash
Rscript data-raw/validation/run_study.R
```

About three hours. Each scenario's full result is cached under
`results/raw/` and reused if present, so an interrupted run resumes; the
cache knows nothing about the code that produced it, so
`EPISODIC_VALIDATION_FRESH=true` ignores it, and a fresh run is what
settles any disagreement. `EPISODIC_VALIDATION_QUICK=true` exercises every
scenario at a fraction of the size in about five minutes, and says out
loud that the window is too short to disperse the outbreaks and so
measures no timeliness at all.

`data-raw/` is in `.Rbuildignore`: none of this ships in the built
package, none of it runs under `R CMD check`, and none of it is reachable
from an installed EpiSODIC. The exported entry point,
`episodic_validate_detection()`, returns in seconds at its own defaults,
which is what the examples and the test suite use.

The matching and metric functions are pure functions over data frames and
are tested without running a single detection, in
`tests/testthat/test-validate_match.R` and `test-validate_metrics.R`.

---

## 7. What was deliberately not done

**No threshold was tuned.** No value in
`inst/config/episodic_default_config.yaml` was changed in the course of
this work. The operating-point sweep is a curve for the paper, not a
proposal to move the shipped defaults. If the sweep suggests a better
operating point, that is a separate decision made deliberately and
afterwards; making it in the same breath as the evaluation would be
fitting the evaluation to the answer.

**No unflattering result was dropped.** The ones in §4 that reflect badly
on the system are there because they are what came out.


**Step 4, results (0.28.0, seeds 1 to 34, 204 outbreaks, 884 runs).**
The chain finished 05:57; every step exited 0 (tests 26,159 passed, 0
failed). Spread in the study's outbreaks: of 54 outbreaks under 5 cases,
50 at one institution and 4 at two.

| Strategy | Found | Precision | FA per 100 runs | F2 | F1 | F0.5 |
|---|---|---|---|---|---|---|
| EpiSODIC | 165 (80.9%) | 82.7% | 4.0 | 0.81 | 0.82 | 0.82 |
| Space-time scan | 144 (70.6%) | 49.4% | 19.3 | 0.65 | 0.58 | 0.53 |
| Same-place, 3 in 14 days | 109 (53.4%) | 90.3% | 2.0 | 0.58 | 0.67 | 0.79 |
| Improved Farrington, region | 129 (63.2%) | 39.9% | 23.3 | 0.57 | 0.49 | 0.43 |
| Same-place, 3 in 7 days | 101 (49.5%) | 96.9% | 0.6 | 0.55 | 0.66 | 0.81 |
| Shewhart, region | 112 (54.9%) | 32.0% | 29.8 | 0.48 | 0.40 | 0.35 |
| EARS C1, region | 82 (40.2%) | 38.2% | 20.1 | 0.40 | 0.39 | 0.39 |
| CUSUM, region | 58 (28.4%) | 33.3% | 14.3 | 0.29 | 0.31 | 0.32 |

By size, EpiSODIC found 1 of 19 outbreaks of 2 cases, 22 of 35 of 3 to
4, and 142 of 150 of 5 or more; the scan found 7, 24 and 113. F2 per
figure 2 facet, EpiSODIC: 0.81 (all 204), 0.87 (185 of 3+), 0.91 (150
of 5+). EpiSODIC differs from every comparator in outbreaks found
(Holm-adjusted McNemar p <= 0.002); in time to detection not from the
scan (p 0.26), from all others p <= 0.035. Same-place rules have higher
precision (p 0.038 and < 0.001) and fewer false alarms than EpiSODIC.

Open from this: outbreaks of 2 cases (16 of 19 at one place) are found
by EpiSODIC once; same-place needs 3 cases by definition. Whether a
2-case outbreak is in excess at its own place, under the decided
criterion, is not yet computed for this run (step 3).

**Decided 12 December 2026: the main analysis is over outbreaks of 3 or
more cases (185 of 204); outbreaks of 2 cases go to the supplementary
material.** Two cases are where an investigation starts, not a confirmed
outbreak. `table_results.R` and `figure2_precision.R` default to this;
`table_results.R 2` and `figure2_precision.R "" "" "" 2,3,5` give the
supplementary versions. Two-case outbreaks are 19 of 204 (9.3%) in the
study, against 23 of 1,430 (1.6%) in the Hurford outbreak database.

**Reproducibility.** `README.md`, the GitHub front page, is for
reviewers: where everything is and how to regenerate any history of the
study with `episodic_synthetic_cases()`, or the whole study, from tag
`v0.28.0`. `index.md` is the website's home page, for users;
checked: the generated outbreaks of all 34 seeds are identical to those
in `results/raw/main.rds`.
