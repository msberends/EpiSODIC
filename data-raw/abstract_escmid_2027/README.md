# ESCMID Global 2027 abstract: figures

The three figures submitted with the abstract, and the scripts that make
them. Everything here is reproducible from the repository: nothing was
drawn by hand, and no number was typed in.

Run from this directory, with no arguments:

```bash
Rscript figure1_dossier.R
Rscript figure2_detection_burden.R
Rscript figure3_coverage.R
```

Each resolves its inputs relative to its own location, so the directory
moves as one piece. Each takes an input path and an output path as
optional arguments.

| Figure | Script | Source |
|---|---|---|
| `figure1_dossier_0.25.0.png` | `figure1_dossier.R` | `man/figures/main_screen.png` |
| `figure2_detection_burden_0.25.0.png` | `figure2_detection_burden.R` (before 0.26.0) | the 0.25.0 study |
| `figure3_coverage_0.25.0.png` | `figure3_coverage.R` (before 0.26.0) | the 0.25.0 study |
| `figure2_detection_burden_0.26.0.png` | `figure2_detection_burden.R` | `data-raw/validation/results/` |
| `figure3_coverage_0.26.0.png` | `figure3_coverage.R` | `data-raw/validation/results/` |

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
