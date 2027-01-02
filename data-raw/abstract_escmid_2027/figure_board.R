#!/usr/bin/env Rscript

# ===================================================================== #
#  This open-source project is publicly available at:                   #
#  https://github.com/msberends/EpiSODIC                                #
#                                                                       #
#  Licensed as GPL-v2.0.                                                #
#                                                                       #
#  Developed at the University Medical Center Groningen, and non-profit #
#  organisation Certe Medical Diagnostics & Advice, in the Netherlands. #
#                                                                       #
#  This R package is free software; you can freely use and distribute   #
#  it for both personal and commercial purposes under the terms of the  #
#  GNU General Public License version 2.0 (GNU GPL-2), as published by  #
#  the Free Software Foundation.                                        #
#                                                                       #
#  We created this package for both routine data analysis and academic  #
#  research and it was publicly released in the hope that it will be    #
#  useful, but it comes WITHOUT ANY WARRANTY OR LIABILITY.              #
# ===================================================================== #

# The board figure: every event of the study, drawn as itself, for a
# reader who is a medical scientist but not a surveillance specialist.
# The text is plain language; the technical definitions are in the
# caption.
#
# Each strategy is one column of squares. Above the line, the generated
# outbreaks of 3 or more cases, as in the results table (min_cases): filled when the strategy found it, outlined when
# it missed it. Below the line, one square for every false alarm it put
# on the board over the same weekly runs. Nothing is a rate and nothing
# is rounded: the reader counts what an epidemiologist would have seen.
# EpiSODIC as its board shows it, after lattice suppression; the
# comparators raise no lattice, so their board is every cluster.
# Each comparator at its best setting on F2 (strategies.R), ordered by F2: the share
# found and precision (each outbreak counted once), finding weighed
# twice as heavily, because a missed outbreak costs infection prevention
# more than a false alarm does.
#
# Usage:
#   Rscript figure_board.R [results_dir] [output_png] [min_cases]
#
# min_cases (default 3) is the smallest outbreak counted; 2 draws every
# generated outbreak, in a file named _2plus.

suppressPackageStartupMessages({
  library(ggplot2)
})
script_dir <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
source(file.path(script_dir, "episodic_palette.R"))
style <- episodic_style(file.path(script_dir, "..", "..", "inst", "config", "episodic_default_style.yaml"))

args <- commandArgs(trailingOnly = TRUE)
results_dir <- if (length(args) >= 1 && nzchar(args[[1]])) path.expand(args[[1]]) else file.path(script_dir, "..", "validation", "results")
min_cases <- if (length(args) >= 3 && nzchar(args[[3]])) suppressWarnings(as.integer(args[[3]])) else 3L
if (length(min_cases) != 1 || is.na(min_cases) || min_cases < 2) stop("min_cases must be a whole number of at least 2", call. = FALSE)
tag <- if (min_cases != 3) sprintf("_%dplus", min_cases) else ""

read_required <- function(file) {
  path <- file.path(results_dir, file)
  if (!file.exists(path)) stop("missing results file: ", path, call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE)
}

meta <- read_required("study_meta.csv")
study_version <- meta$value[meta$key == "package_version"]
out_png <- if (length(args) >= 2 && nzchar(args[[2]])) {
  path.expand(args[[2]])
} else {
  file.path(script_dir, sprintf("figure_board%s_%s.png", tag, study_version))
}
source(file.path(script_dir, "strategies.R"))
strategies <- figure_strategies(results_dir, study_version)
summary_df <- read_required("summary.csv")
source(file.path(script_dir, "..", "validation", "size_filter.R"))
outbreaks <- read_required("outbreaks.csv")
clusters <- read_required("clusters.csv.gz")
sizes <- study_outbreak_sizes(results_dir)

overall <- function(scenario, metric, group) {
  row <- summary_df[
    summary_df$scenario == scenario & summary_df$group_type == "overall" &
      summary_df$metric == metric & summary_df$group == group, ,
    drop = FALSE
  ]
  if (nrow(row) != 1) stop("summary.csv holds no single row for ", scenario, " / ", metric, " / ", group, call. = FALSE)
  row
}

tally <- do.call(rbind, lapply(seq_len(nrow(strategies)), function(i) {
  scenario <- strategies$scenario[[i]]
  on_board <- scenario == "main"
  found <- overall(scenario, "sensitivity", "all outbreaks")
  precision <- overall(
    scenario, "ppv",
    if (on_board) "each outbreak counted once, after lattice suppression" else "each outbreak counted once"
  )
  false_alarms <- overall(
    scenario, "false_alarms",
    if (on_board) "clusters left after lattice suppression" else "all clusters raised"
  )
  rows <- summary_df[summary_df$scenario == scenario, , drop = FALSE]
  # Counted here over the outbreaks drawn, and first over every outbreak,
  # which must give the study's own numbers.
  every <- outbreaks[outbreaks$scenario == scenario, , drop = FALSE]
  all_sizes <- study_precision(clusters, sizes, scenario, on_board, 2L)
  if (nrow(every) != found$denominator || sum(every$detected) != found$numerator ||
    all_sizes$false_alarms != false_alarms$numerator || !isTRUE(all.equal(all_sizes$estimate, precision$estimate))) {
    stop("the outbreaks and clusters of ", scenario, " do not reproduce the study's summary", call. = FALSE)
  }
  mine <- every[every$n_cases >= min_cases, , drop = FALSE]
  counted <- study_precision(clusters, sizes, scenario, on_board, min_cases)
  share <- mean(mine$detected)
  data.frame(
    strategy = strategies$label[[i]],
    outbreaks = nrow(mine),
    found = sum(mine$detected),
    false_alarms = counted$false_alarms,
    precision = counted$estimate,
    f2 = 5 * share * counted$estimate / (4 * counted$estimate + share),
    runs = unique(rows$n_runs * rows$n_seeds_total),
    stringsAsFactors = FALSE
  )
}))
if (length(unique(tally$outbreaks)) != 1) stop("strategies were not measured on the same outbreaks", call. = FALSE)
if (length(unique(tally$runs)) != 1) stop("strategies were not replayed over the same runs", call. = FALSE)
if (anyNA(tally$f2)) stop("a strategy has no F2", call. = FALSE)
tally <- tally[order(-tally$f2), ]

# Each column is `width` squares wide; outbreaks fill upwards from the
# line, false alarms downwards, row by row. The width grows with the root
# of the number of outbreaks, so that the figure keeps its proportions, and
# its labels their room, whatever the number of histories.
width <- max(12, round(12 * sqrt(tally$outbreaks[1] / 186)))
gap <- round(width * 5 / 12)
cells <- do.call(rbind, lapply(seq_len(nrow(tally)), function(i) {
  t <- tally[i, ]
  x0 <- (i - 1) * (width + gap)
  k <- seq_len(t$outbreaks) - 1
  up <- data.frame(
    strategy = t$strategy,
    x = x0 + k %% width,
    y = 0.5 + k %/% width,
    kind = ifelse(k < t$found, "Outbreak found", "Outbreak missed")
  )
  down <- if (t$false_alarms > 0) {
    j <- seq_len(t$false_alarms) - 1
    data.frame(strategy = t$strategy, x = x0 + j %% width, y = -1.5 - j %/% width, kind = "False alarm")
  } else {
    NULL
  }
  rbind(up, down)
}))
cells$kind <- factor(cells$kind, levels = c("Outbreak found", "Outbreak missed", "False alarm"))

centres <- (seq_len(nrow(tally)) - 1) * (width + gap) + (width - 1) / 2
top <- max(cells$y) + 1.6
bottom <- min(cells$y) - 1.6
heads <- data.frame(
  x = centres,
  y = top,
  # Long names break after their comma, so neighbouring headings keep apart.
  label = sub(", ", ",\n", tally$strategy, fixed = TRUE)
)
feet <- data.frame(
  x = centres,
  y = -1.5 - ceiling(tally$false_alarms / width) - 0.6,
  label = sprintf(
    "%d of %d found\n%d false alarms\n%.0f%% of signals real",
    tally$found, tally$outbreaks, tally$false_alarms, 100 * tally$precision
  )
)

seeds <- unique(summary_df$n_seeds_total[summary_df$scenario == "main"])
if (length(seeds) != 1) stop("cannot resolve the number of seeds", call. = FALSE)
weeks <- as.integer(meta$value[meta$key == "evaluation_weeks"])
if (length(weeks) != 1 || is.na(weeks) || seeds * weeks != tally$runs[1]) {
  stop("the weekly runs do not add up to seeds times evaluation weeks", call. = FALSE)
}
found_fill <- style$primary_bright
alarm_fill <- style$danger
figure <- ggplot(cells, aes(x = x, y = y)) +
  annotate("segment",
    x = -1.5, xend = max(cells$x) + 1.5, y = -0.5, yend = -0.5,
    colour = style$ink, linewidth = 0.6
  ) +
  annotate("text",
    x = -2, y = 0.5 + tally$outbreaks[1] / width / 2, label = sprintf("The %d real outbreaks", tally$outbreaks[1]),
    angle = 90, colour = style$muted, size = 3.4, vjust = 0
  ) +
  annotate("text",
    x = -2, y = -1.5 - 6, label = "Alarms that were no outbreak",
    angle = 90, colour = style$muted, size = 3.4, vjust = 0, hjust = 1
  ) +
  geom_tile(aes(fill = kind, colour = kind), width = 0.78, height = 0.78, linewidth = 0.35) +
  geom_text(data = heads, aes(label = label), colour = style$ink, size = 3.1, vjust = 0, lineheight = 0.9) +
  geom_text(data = feet, aes(label = label), colour = style$muted, size = 2.7, vjust = 1, lineheight = 0.95) +
  scale_fill_manual(
    labels = c(`Outbreak found` = "Outbreak found", `Outbreak missed` = "Outbreak missed", `False alarm` = "False alarm: no outbreak there"),
    values = c(`Outbreak found` = found_fill, `Outbreak missed` = style$surface, `False alarm` = alarm_fill),
    name = NULL
  ) +
  scale_colour_manual(
    labels = c(`Outbreak found` = "Outbreak found", `Outbreak missed` = "Outbreak missed", `False alarm` = "False alarm: no outbreak there"),
    values = c(`Outbreak found` = found_fill, `Outbreak missed` = style$faint, `False alarm` = alarm_fill),
    name = NULL
  ) +
  coord_fixed(clip = "off") +
  scale_y_continuous(expand = expansion(add = c(6, 4))) +
  scale_x_continuous(expand = expansion(add = c(4, 1))) +
  labs(
    title = "What each method would have shown the infection-prevention team",
    subtitle = sprintf(
      paste0(
        "Every square is one event in %d weekly checks of simulated laboratory data: %d weeks in each of %d simulated regions.\n",
        "Above the line: the %d outbreaks%s that really happened, filled in when the method found them.\n",
        "Below the line: every alarm the method raised where there was no outbreak. Best overall balance on the left."
      ),
      tally$runs[1], weeks, seeds, tally$outbreaks[1], if (min_cases > 2) sprintf(" of %d or more cases", min_cases) else ""
    ),
    caption = sprintf(
      paste0(
        "%d replicates of %d weekly runs. Found: one cluster holds at least half of the outbreak and is itself at least half outbreak. ",
        "Signals real: outbreaks reached over outbreaks reached plus false alarms,\n",
        "each outbreak counted once. EpiSODIC as its board shows it, after lattice suppression; each other method at its best setting on F2, those on weekly counts over the region;\nstricter settings of some raise fewer false alarms and find fewer outbreaks. ",
        "Order: F2 of the share found and the share of signals real, finding weighed twice as heavily,\nbecause a missed outbreak costs infection prevention more than a false alarm:\n%s."
      ),
      seeds, weeks, paste(sprintf("%s %.2f", sub(",.*$", "", tally$strategy), tally$f2), collapse = "; ")
    )
  ) +
  theme_void(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", colour = style$ink, size = 14, margin = margin(b = 4)),
    plot.subtitle = element_text(colour = style$muted, size = 9.5, lineheight = 1.1, margin = margin(b = 8)),
    plot.caption = element_text(colour = style$muted, size = 6.5, hjust = 0, lineheight = 1.1, margin = margin(t = 6)),
    plot.caption.position = "plot",
    plot.title.position = "plot",
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(colour = style$ink, size = 9),
    plot.background = element_rect(fill = style$surface, colour = NA),
    plot.margin = margin(14, 14, 14, 14)
  )

ggsave(out_png, figure, width = 12, height = 6.6, dpi = 300, bg = style$surface)
message("wrote ", out_png)
print(tally, row.names = FALSE)
