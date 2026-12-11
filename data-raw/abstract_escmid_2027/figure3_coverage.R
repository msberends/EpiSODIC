#!/usr/bin/env Rscript

# Figure 3 for the ESCMID Global 2027 abstract.
#
# Panel A: which generated outbreaks each strategy finds, by outbreak
#          size, from two cases (below every rule's threshold) to sixty.
# Panel B: the false alarms one weekly run puts in front of an
#          epidemiologist, beside the outbreaks found and the precision
#          with each outbreak counted once.
#
# Usage:
#   Rscript figure3_coverage.R [results_dir] [output_png]

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
})
script_dir <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
source(file.path(script_dir, "episodic_palette.R"))
style <- episodic_style(file.path(script_dir, "..", "..", "inst", "config", "episodic_default_style.yaml"))

args <- commandArgs(trailingOnly = TRUE)
results_dir <- if (length(args) >= 1) path.expand(args[[1]]) else file.path(script_dir, "..", "validation", "results")

read_required <- function(file) {
  path <- file.path(results_dir, file)
  if (!file.exists(path)) stop("missing results file: ", path, call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE)
}

# Named after the package version of the study that produced the numbers,
# so a figure drawn from a later study never overwrites an earlier one.
meta <- read_required("study_meta.csv")
study_version <- meta$value[meta$key == "package_version"]
out_png <- if (length(args) >= 2) {
  path.expand(args[[2]])
} else {
  file.path(script_dir, sprintf("figure3_coverage_%s.png", study_version))
}
source(file.path(script_dir, "strategies.R"))

outbreaks <- read_required("outbreaks.csv")
summary_df <- read_required("summary.csv")

missing <- setdiff(strategies$scenario, outbreaks$scenario)
if (length(missing)) stop("results hold no scenario called: ", paste(missing, collapse = ", "), call. = FALSE)

# Columns are outbreak sizes, from the smallest the generator draws to
# the largest, so the row reads from below every rule's threshold to well
# past it, and the total closes the row. Functional checks are not in the
# generated design, but are excluded by name should one appear.
size_breaks <- c(2, 3, 5, 10, 20, 61)
size_labels <- c("2 cases", "3-4 cases", "5-9 cases", "10-19 cases", "20-60 cases")

d <- outbreaks[outbreaks$scenario %in% strategies$scenario, ]
d <- d[!(as.logical(d$functional_check) %in% TRUE), ]
d$detected <- as.logical(d$detected)
d$size <- cut(d$n_cases, size_breaks, labels = size_labels, right = FALSE)
if (anyNA(d$size)) stop("an outbreak size falls outside the bins", call. = FALSE)

outbreaks_total <- sum(d$scenario == "main")
seeds_total <- length(unique(d$seed[d$scenario == "main"]))
total_label <- sprintf("All sizes\n%d outbreaks", outbreaks_total)

coverage <- do.call(rbind, lapply(seq_len(nrow(strategies)), function(i) {
  rows_i <- d[d$scenario == strategies$scenario[[i]], ]
  if (nrow(rows_i) != outbreaks_total) {
    stop("strategies were not measured on the same outbreaks", call. = FALSE)
  }
  do.call(rbind, lapply(c(size_labels, total_label), function(bin) {
    rows <- if (bin == total_label) rows_i else rows_i[rows_i$size == bin, ]
    data.frame(
      strategy = strategies$label[[i]],
      type = bin,
      found = sum(rows$detected),
      total = nrow(rows),
      share = if (nrow(rows) == 0) NA_real_ else sum(rows$detected) / nrow(rows),
      stringsAsFactors = FALSE
    )
  }))
}))

coverage$strategy <- factor(coverage$strategy, levels = rev(strategies$label))
coverage$type <- factor(coverage$type, levels = c(size_labels, " ", total_label))
coverage$shown <- sprintf("%d/%d", coverage$found, coverage$total)

# What each strategy costs, per weekly run: the false alarms on its board
# (EpiSODIC's after lattice suppression, as the epidemiologist sees it;
# the comparators raise no lattice), beside the outbreaks it found and
# its precision with each outbreak counted once. Cluster counts are not
# drawn: a strategy that files one outbreak as several dossiers would
# read as doing more work, not as noisier. The run count is the study's
# own, not assumed.
runs <- unique(summary_df$n_runs[summary_df$scenario == "main"]) *
  unique(summary_df$n_seeds_total[summary_df$scenario == "main"])
if (length(runs) != 1 || !is.finite(runs)) stop("cannot resolve the number of runs", call. = FALSE)

one_overall <- function(scenario, metric, group) {
  row <- summary_df[
    summary_df$scenario == scenario & summary_df$group_type == "overall" &
      summary_df$metric == metric & summary_df$group == group, ,
    drop = FALSE
  ]
  if (nrow(row) != 1) stop("summary.csv holds no single row for ", scenario, " / ", metric, " / ", group, call. = FALSE)
  row
}

workload <- do.call(rbind, lapply(seq_len(nrow(strategies)), function(i) {
  scenario <- strategies$scenario[[i]]
  board <- if (scenario == "main") "clusters left after lattice suppression" else "all clusters raised"
  precision_group <- if (scenario == "main") {
    "each outbreak counted once, after lattice suppression"
  } else {
    "each outbreak counted once"
  }
  false_alarms <- one_overall(scenario, "false_alarms", board)
  precision <- one_overall(scenario, "ppv", precision_group)
  found <- one_overall(scenario, "sensitivity", "all outbreaks")
  if (unique(summary_df$n_runs[summary_df$scenario == scenario]) *
    unique(summary_df$n_seeds_total[summary_df$scenario == scenario]) != runs) {
    stop(scenario, " was not replayed over the same runs as EpiSODIC", call. = FALSE)
  }
  data.frame(
    strategy = strategies$label[[i]],
    per_run = false_alarms$numerator / runs,
    found = found$numerator,
    outbreaks = found$denominator,
    precision = precision$estimate,
    stringsAsFactors = FALSE
  )
}))
# Ordered by precision, best first, so the panel states which strategy
# puts the fewest false alarms beside each outbreak it reaches, whichever
# that is.
workload$strategy <- factor(workload$strategy, levels = workload$strategy[order(workload$precision)])

# The deepest fill is softened until ink reads on it, so every count in
# panel A is written in the same colour.
blue <- episodic_colour_readable(style$primary, style$ink, min_ratio = 4.5)

# The best cell of each column of panel A, ties included.
best <- do.call(rbind, lapply(split(coverage, coverage$type, drop = TRUE), function(d) {
  d[!is.na(d$share) & d$share == max(d$share, na.rm = TRUE), , drop = FALSE]
}))

base <- episodic_theme(style) +
  theme(axis.text.y = element_text(size = 9.5, lineheight = 0.95, hjust = 1, colour = style$muted))

emphasise <- function(levels) {
  ifelse(levels == "EpiSODIC", "bold", "plain")
}

panel_a <- ggplot(coverage, aes(x = type, y = strategy, fill = share)) +
  geom_tile(colour = style$surface, linewidth = 2) +
  geom_tile(data = best, fill = NA, colour = style$ink, linewidth = 0.9, width = 0.94, height = 0.86) +
  geom_text(aes(label = shown), colour = style$ink, size = 3.2, fontface = "bold") +
  scale_fill_gradient(low = style$primary_tint, high = blue, limits = c(0, 1), na.value = style$bg_subtle) +
  scale_x_discrete(position = "top", expand = c(0, 0), drop = FALSE) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title = "Which outbreaks each strategy finds, by size",
    subtitle = sprintf(
      "Generated outbreaks detected, %d seeds; the best of each column boxed.\nMatched on case sets, recall and precision each at least %s",
      seeds_total, meta$value[meta$key == "min_recall"]
    ),
    x = NULL, y = NULL
  ) +
  base +
  theme(
    panel.grid.major = element_blank(),
    axis.ticks = element_blank(),
    axis.text.x.top = element_text(size = 8.2, lineheight = 0.95, vjust = 0),
    axis.text.y = element_text(face = emphasise(levels(coverage$strategy)))
  )

panel_b <- ggplot(workload, aes(x = per_run, y = strategy)) +
  geom_col(fill = style$muted, width = 0.62) +
  geom_text(
    aes(label = sprintf(
      "%.2f  (%.0f%% precision, %.0f%% of outbreaks found)",
      per_run, 100 * precision, 100 * found / outbreaks
    )),
    hjust = -0.06, size = 3.1, colour = style$ink
  ) +
  scale_x_continuous(expand = expansion(mult = c(0, 1.45))) +
  labs(
    title = "False alarms per weekly run, by precision",
    subtitle = sprintf(
      "False alarms on the board per run, across %d runs; sorted on precision,\nwhich counts each outbreak once",
      runs
    ),
    x = "False alarms per weekly run", y = NULL
  ) +
  base +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(colour = style$border, linewidth = 0.3)
  )

figure <- (panel_a / panel_b) +
  plot_layout(heights = c(1.15, 1)) +
  plot_annotation(tag_levels = "A")

ragg::agg_png(out_png, width = 1000, height = 1000, units = "px", res = 140, background = style$surface)
print(figure)
invisible(dev.off())

cat(sprintf(
  "wrote %s (1000 x 1000 px) from package version %s, %d runs\n",
  out_png, study_version, runs
))
print(coverage[, c("strategy", "type", "shown")], row.names = FALSE)
