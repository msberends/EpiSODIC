# Design note: one outbreak, one dossier

Status: proposal, not implemented. Measured on development seeds 1001 to
1034, EpiSODIC 0.27.0 (code digest 4b0c1d3c18), 204 generated outbreaks.

## The problem, measured

The visible board holds 421 clusters: 348 real, 73 false alarms. The 348
real clusters reach 146 distinct outbreaks, so 202 of them (48% of the
board) repeat an outbreak that is already on it. 78 outbreaks appear more
than once.

What the repeats are, per outbreak with more than one visible cluster:

| Shape | Outbreaks |
|---|---|
| A regional cluster beside 1 to 7 institution or ward clusters | 42 |
| 2 to 7 institution clusters, no coarse cluster visible | 25 |
| 2 or 3 ward clusters, or wards beside an institution | 11 |

Two things follow.

1. In 42 of the 78, the coarse cluster that should be the one dossier
   already exists, and since 0.27.1 it holds only the places carrying the
   excess. What keeps the institution clusters beside it is the
   suppression rule: a parent files children behind itself only along
   ward to institution and area to province to region, never institution
   to region, on the ground that a hospital's patients live in many areas
   and that an institution outbreak inside a diffuse regional rise is the
   more actionable signal. Localisation removes the second ground: the
   regional cluster is no longer diffuse, it is these institutions.
2. In the ward cases, the parent institution was there, but one ward held
   enough of its rise to suppress it (child dominance), and the sibling
   ward was left standing beside it.

## What this will and will not change

- Per-outbreak precision (outbreaks reached over outbreaks reached plus
  false alarms) does not change: it counts every outbreak once already.
  Only fewer false alarms or more outbreaks reached move it.
- Per-cluster precision falls, honestly: fewer real clusters over the
  same false alarms. On these seeds roughly from 83% towards 75%.
- Strict sensitivity gains little: only 4 undetected outbreaks are held,
  jointly, by clusters that are each mostly that outbreak.
- The board shortens by up to about 200 entries over 884 runs, and a
  multi-site outbreak gets one dossier listing its places. This is the
  gain: workload and readability for the epidemiologist, not the
  headline numbers.

## Proposal A: a parent absorbs several children (no schema change)

One rule, applied before child dominance:

> When two or more children each lie mostly inside one parent
> (`episodic_suppression_containment()`), at distinct places, and
> together account for at least `child_dominance_threshold` of the
> parent's rise, the parent absorbs all of them, and no single child
> suppresses the parent.

- It covers ward to institution as it stands, and extends to institution
  to area, province and region only when the parent was localised: its
  cases are then exactly those at its excess places, so containment is by
  place, not by approximation. An unlocalised coarse cluster (no place
  stood out) keeps the present rule, because then the regional view is
  the diffuse one and the institution signal is the actionable one.
- One child alone keeps the present behaviour: it suppresses the parent
  if it dominates, otherwise both stay.
- Everything else stays: nothing discarded, `suppressed_by` one step, an
  assessed cluster is never suppressed, recomputed every run.
- The dossier already lists the clusters a cluster suppressed. It gains a
  line naming the places ("MRSA, 4 institutions: A, B, C, D") from the
  absorbed children.
- To check before building: that notifications for new clusters skip an
  absorbed child, and that the priority score is the parent's.

Effect on the 42 plus the ward cases: one dossier each. Validation needs no
change: suppressed clusters already leave the visible board.

## Proposal B: concurrent siblings without a parent (schema change)

25 outbreaks appear as 2 to 7 institution clusters with no coarse
cluster at all (or only a suppressed one). Nothing can absorb them.

Options:

1. Leave them separate. Conservative: two care homes with norovirus in
   the same week in January are usually two outbreaks, and EpiSODIC
   would be claiming a link it cannot see.
2. Link them as "concurrent, same pathogen, same area or region" in a
   new table (`episodic_cluster_relation`, migration 19), never
   suppressing either. The dossier says "3 concurrent clusters of
   Salmonella in region North" and links them. The queue can fold them
   into one row with parts. This is information an epidemiologist wants,
   and it states only what is observed (same pathogen, same time, nearby),
   not that they are one outbreak.

For validation, option 2 needs a decision on scoring: a folded row scored
as one board item on the union of its parts' cases is consistent with
how a dossier is scored now, but it can mix two outbreaks, and it would
then be scored as whichever holds most of its cases.

Recommendation: A first, measured on the development seeds; B as option
2 afterwards, as a separate change, since it needs a migration and a
queue change and its benefit is presentational.

## What moves the headline precision instead

Of the 73 visible false alarms, 53 are regional and 53 hold no generated
case at all. Regional clusters raised by CUSUM, alone or with Farrington
or MEM, make up most of them. Per-outbreak precision on these seeds is
146 / 219 = 66.7%; same-place, 3 in 7 days, is 71.7%. Cutting about 17
regional false alarms (to 56 or fewer) would put EpiSODIC above it. That
needs its own diagnosis: whether these are season onsets that CUSUM's
baseline does not expect, rises at the edge of the evaluation window, or
genuine background excess in the generator (which, by the outbreak
definition, would be detections the ground truth does not label).
