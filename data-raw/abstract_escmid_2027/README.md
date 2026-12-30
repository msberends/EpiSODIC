# ESCMID Global 2027 abstract: figures

The three figures submitted with the abstract, and the scripts that make
them. Everything here is reproducible from the repository: nothing was
drawn by hand, and no number was typed in.

Run from this directory, with no arguments:

```bash
Rscript figure1_dossier.R
Rscript figure2_detection_burden.R
Rscript figure3_coverage.R
Rscript figure_recall.R
Rscript figure_found_by_size.R
Rscript figure_board.R
```

`figure2_precision.R` needs `chance_reference.csv` beside the results;
`chance_reference.R` writes it from the study's `results/raw/main.rds`
(run it from the package root with 50 draws, as the figures quote).

Each resolves its inputs relative to its own location, so the directory
moves as one piece. Each takes an input path and an output path as
optional arguments.

| Figure | Script | Source |
|---|---|---|
| `figure1_dossier_0.25.0.png` | `figure1_dossier.R` | `man/figures/main_screen.png` |
| `figure2_detection_burden_0.25.0.png` | `figure2_detection_burden.R` (before 0.26.0) | the 0.25.0 study |
| `figure3_coverage_0.25.0.png` | `figure3_coverage.R` (before 0.26.0) | the 0.25.0 study |
| `figure2_detection_burden_0.26.0.png` | `figure2_detection_burden.R` | `data-raw/validation/results/` |
| `figure3_coverage_0.26.0.png` | `figure3_coverage.R` (before 0.27.1) | the 0.26.0 study |
| `figure2_precision_0.26.0.png` | `figure2_precision.R` (before 0.27.1) | the 0.26.0 study |
| `figure2_precision_0.27.1.png` (F2; facets all, 3+ and 5+ cases) | `figure2_precision.R` | `data-raw/validation/results/` |
| `figure2_precision_f1_0.27.1.png` | `figure2_precision.R "" "" 1` | `data-raw/validation/results/` |
| `figure2_precision_f0.5_0.27.1.png` | `figure2_precision.R "" "" 0.5` | `data-raw/validation/results/` |
| `figure3_coverage_0.27.1.png` | `figure3_coverage.R` | `data-raw/validation/results/` |
| `figure_recall_0.27.1.png` | `figure_recall.R` | `data-raw/validation/results/` |
| `figure_overall_0.27.1.png` | `figure_overall.R` (before 0.28.0; retired, figure 2 takes its place) | the 0.27.1 study |
| `figure_board_0.27.1.png` | `figure_board.R` | `data-raw/validation/results/` |

The version in each file name is the package version of the validation
study that produced the numbers, read from `results/study_meta.csv`, not
the version of the package when the figure was drawn; the scripts name
their output from it, so a figure drawn from a later study never
overwrites an earlier one. The 0.25.0 figures are kept as submitted:
20 seeds of the six reference shapes (120 outbreaks), 460,534
stream-weeks.

The 0.26.0 figures are measured on generated outbreaks (issue #98): 34
seeds of six outbreaks each, 204 in all, drawn from a model that encodes
no detector's trigger, over 26 weekly runs and 776,677 stream-weeks.
They are not comparable with the 0.25.0 figures. The six reference
shapes were each written for one detector, and EpiSODIC found every one
of them; generated outbreaks run from two cases to sixty, many below
every rule's threshold, and EpiSODIC finds 108 of the 204. The
strategies compared are fixed in `strategies.R`, chosen before the
results were read; every method at every lattice level is in
`comparators.csv`.

The 0.27.1 figures differ from the 0.26.0 ones in three ways, each
following the study's definitions (`data-raw/validation/HANDOVER.md`,
section 0.2). Precision counts each outbreak once (outbreaks reached
over those plus false alarms), for every method and for the chance
reference, which now judges an alarm real on its excess from any seeded
outbreak, as the study does. Improved Farrington at region is among the
named strategies: it was named the comparator to beat before the study
ran (section 0.3). Figure 3 boxes the best cell of each column in panel A,
and panel B shows false alarms per weekly run, sorted on precision and
drawn alike for every strategy, beside precision and the share found,
not cluster counts, which rewarded raising one outbreak as several
dossiers. Two figures are new: the recall figure (the share found,
strict; the share on recall only is quoted in the text) and the overall
figure (outbreaks found against precision, every strategy, with F2
contours and false alarms per run as colour). Figure 2 takes beta as a third argument. The default is 2: a missed
outbreak costs infection prevention more than a false alarm, so finding
weighs twice as heavily as precision. F2 was chosen after the results
were seen; the F1 and F0.5 versions are drawn beside it, and EpiSODIC
ranks first under all three. The board and overall figures order by F2. The board figure draws
every event of the study as one square: the 204 outbreaks above a line,
filled when found, and every false alarm below it, per strategy, ordered
by F2.

## Colours

`episodic_palette.R` reads `inst/config/episodic_default_style.yaml` at
render time rather than carrying a copy, so a figure cannot drift from
the dashboard, the reports and the emails it illustrates. EpiSODIC is
drawn in the brand primary and every comparator in the palette's own
neutrals, darkest for the strongest comparator: one saturated colour on
a plot means one thing, and a reader who knows the dashboard recognises
it.

## Intervals and precision

Proportions carry exact binomial (Clopper-Pearson) intervals, as
`summary.csv` now stores them (issue #90). Percentages are printed at
the precision their denominator supports: whole percentages from 20,
one decimal from 200. The figures print counts (`108/204`) where they
can, and whole percentages for predictive value.

## Not in the abstract

`figure2_detection_burden.R` also computes the sensitivity-against-alarm
-burden operating point, and the study holds a six-point threshold sweep
(`operating_points.csv`), a priority-score calibration curve and the
drop-one detector ablation. None of it fitted in three figures.
| `figure2_precision_0.28.0.png` (F2; facets 3+ and 5+ cases, the main analysis) | `figure2_precision.R` | `data-raw/validation/results/` |
| `figure2_precision_f1_0.28.0.png`, `figure2_precision_f0.5_0.28.0.png` | `figure2_precision.R "" "" 1` and `"" "" 0.5` | `data-raw/validation/results/` |
| `figure2_precision_2_3_5_0.28.0.png` (supplementary: every outbreak) | `figure2_precision.R "" "" "" 2,3,5` | `data-raw/validation/results/` |
| `figure3_coverage_0.28.0.png` (outbreaks of 3+ cases) | `figure3_coverage.R` | `data-raw/validation/results/` |
| `figure3_coverage_2plus_0.28.0.png` (supplementary) | `figure3_coverage.R "" "" 2` | `data-raw/validation/results/` |
| `figure_recall_0.28.0.png` (3+ cases, found and recall only) | `figure_recall.R` | `data-raw/validation/results/` |
| `figure_recall_strict_0.28.0.png` (3+ cases, found only) | `figure_recall.R "" "" "" false` | `data-raw/validation/results/` |
| `figure_recall_2plus_0.28.0.png` (supplementary) | `figure_recall.R "" "" 2` | `data-raw/validation/results/` |
| `figure_board_0.28.0.png` (every outbreak) | `figure_board.R` | `data-raw/validation/results/` |

From 0.28.0 the main analysis is over outbreaks of 3 or more cases;
outbreaks of 2 cases are in the supplementary versions.

The figures of the 0.30.0 study (`*_0.30.0.png`, seeds 103 to 170) differ in
five ways. Those named `*_0.30.0.old.png` are of an earlier study, on a
former generator, and are kept as history. F0.5 is no longer drawn: F2 is
the main measure and F1 is reported beside it. Every comparator is
measured at several settings (`data-raw/validation/comparator_settings.R`),
each a point in figure 2 and a row in figure 3 and the recall figure.
Where not every setting can be named (figure 2 and the board figure),
`strategies.R` takes each comparator's best setting on F2 in the study
drawn, and figure 2 also names every setting better than EpiSODIC on
either axis, since the best on F2 leaves out the stricter, more precise
ones. EpiSODIC differs from the other methods in
colour only, not in size or weight. The board figure counts the outbreaks
of 3 or more cases, as the results table does; every outbreak is in
the supplementary version (`figure_board.R "" "" 2`). `data-raw/validation/results/`
holds the results of the latest study only; those of 0.28.0 are in tag
`v0.28.0`.

`figure_found_by_size_0.30.0.png` (`figure_found_by_size.R`) is for the
manuscript, not the abstract: the share of outbreaks found by the number
of cases in the outbreak, one panel per comparator, with the percentages
at 5 cases. These are read off smoothed lines, at 5 cases, and are not
the shares for 5 or more cases in the results table.

## Results of the EpiSODIC Generator

[`generator_results.md`](generator_results.md) sets what
`episodic_simulate_outbreaks()` returns against what outbreak
surveillance reports. `generator_results.R` writes its numbers
(`generator_results_0.30.0.csv`, `generator_comparison_0.30.0.csv`,
`generator_season_0.30.0.csv`) and `figure_generator_0.30.0.png`. Here
the version is that of the package that generated the outbreaks; no
validation study is involved. Not in the abstract.
