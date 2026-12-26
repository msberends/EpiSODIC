#!/usr/bin/env Rscript

# Figure 3 for the ESCMID Global 2027 abstract.
#
# Panel A: which generated outbreaks each strategy finds, by outbreak
#          size, from two cases (below every rule's threshold) to sixty.
# Panel B: the false alarms one weekly run puts in front of an
#          epidemiologist, with the precision, each outbreak counted once.
#
# Usage:
#   Rscript figure3_coverage.R [results_dir] [output_png] [min_cases]
#
# min_cases (default 3) counts only outbreaks of at least that many
# cases, in both panels: the main analysis is over outbreaks of 3 or more
# cases, and 2 (every generated outbreak) is the supplementary version,
# named figure3_coverage_2plus_<version>.png. In panel B a real cluster
# attributed to a smaller outbreak is then neither reached nor false
# (data-raw/validation/size_filter.R); false alarms do not change. Pass ""
# to keep a default.
#
# Every comparator at every setting, in the order of the results table and
# in both panels alike.

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
})
script_dir <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
source(file.path(script_dir, "episodic_palette.R"))
style <- episodic_style(file.path(script_dir, "..", "..", "inst", "config", "episodic_default_style.yaml"))

args <- commandArgs(trailingOnly = TRUE)
results_dir <- if (length(args) >= 1 && nzchar(args[[1]])) path.expand(args[[1]]) else file.path(script_dir, "..", "validation", "results")
min_cases <- if (length(args) >= 3 && nzchar(args[[3]])) suppressWarnings(as.integer(args[[3]])) else 3L

read_required <- function(file) {
  path <- file.path(results_dir, file)
  if (!file.exists(path)) stop("missing results file: ", path, call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE)
}

# Named after the package version of the study that produced the numbers,
# so a figure drawn from a later study never overwrites an earlier one.
meta <- read_required("study_meta.csv")
study_version <- meta$value[meta$key == "package_version"]
tag <- if (min_cases != 3) sprintf("_%dplus", min_cases) else ""
out_png <- if (length(args) >= 2 && nzchar(args[[2]])) {
  path.expand(args[[2]])
} else {
  file.path(script_dir, sprintf("figure3_coverage%s_%s.png", tag, study_version))
}
source(file.path(script_dir, "strategies.R"))
strategies <- every_strategy(file.path(script_dir, "..", "validation", "comparator_settings.R"))
source(file.path(script_dir, "..", "validation", "size_filter.R"))
clusters <- read_required("clusters.csv")
sizes <- study_outbreak_sizes(results_dir)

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
if (length(min_cases) != 1 || is.na(min_cases) || !min_cases %in% head(size_breaks, -1)) {
  stop("min_cases must be one of the size boundaries: ", paste(head(size_breaks, -1), collapse = ", "), call. = FALSE)
}
kept_bins <- head(size_breaks, -1) >= min_cases
size_labels <- size_labels[kept_bins]
size_breaks <- size_breaks[c(kept_bins, TRUE)]

d <- outbreaks[outbreaks$scenario %in% strategies$scenario, ]
d <- d[!(as.logical(d$functional_check) %in% TRUE), ]
d$detected <- as.logical(d$detected)
d <- d[d$n_cases >= min_cases, ]
d$size <- cut(d$n_cases, size_breaks, labels = size_labels, right = FALSE)
if (anyNA(d$size)) stop("an outbreak size falls outside the bins", call. = FALSE)

outbreaks_total <- sum(d$scenario == "main")
seeds_total <- length(unique(d$seed[d$scenario == "main"]))
total_label <- if (min_cases == 2) {
  sprintf("All sizes\n%d outbreaks", outbreaks_total)
} else {
  sprintf("%d+ cases\n%d outbreaks", min_cases, outbreaks_total)
}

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
  # At the study's own threshold of 2, the precision helper must agree
  # with the study; above it, it is what the figure draws.
  precision <- study_precision(clusters, sizes, scenario, on_board = scenario == "main", min_cases = min_cases)
  at_two <- study_precision(clusters, sizes, scenario, on_board = scenario == "main", min_cases = 2L)
  if (!isTRUE(all.equal(at_two$estimate, one_overall(scenario, "ppv", precision_group)$estimate))) {
    stop("precision for ", scenario, " does not reproduce the study's", call. = FALSE)
  }
  mine <- d[d$scenario == scenario, ]
  if (unique(summary_df$n_runs[summary_df$scenario == scenario]) *
    unique(summary_df$n_seeds_total[summary_df$scenario == scenario]) != runs) {
    stop(scenario, " was not replayed over the same runs as EpiSODIC", call. = FALSE)
  }
  data.frame(
    strategy = strategies$label[[i]],
    per_run = false_alarms$numerator / runs,
    found = sum(mine$detected),
    outbreaks = nrow(mine),
    precision = precision$estimate,
    stringsAsFactors = FALSE
  )
}))
workload$strategy <- factor(workload$strategy, levels = rev(strategies$label))

# The rows of one method stand together, with a gap to the next.
method_of <- function(strategy) {
  factor(strategies$method[match(as.character(strategy), strategies$label)], levels = unique(strategies$method))
}
coverage$method <- method_of(coverage$strategy)
workload$method <- method_of(workload$strategy)
by_method <- facet_grid(rows = vars(method), scales = "free_y", space = "free_y")
no_strips <- theme(strip.text = element_blank(), panel.spacing.y = unit(5, "pt"))

# The deepest fill is softened until ink reads on it, so every count in
# panel A is written in the same colour.
blue <- episodic_colour_readable(style$primary, style$ink, min_ratio = 4.5)

# The best cell of each column of panel A, ties included.
best <- do.call(rbind, lapply(split(coverage, coverage$type, drop = TRUE), function(d) {
  d[!is.na(d$share) & d$share == max(d$share, na.rm = TRUE), , drop = FALSE]
}))

base <- episodic_theme(style) +
  theme(axis.text.y = element_text(size = 9.5, lineheight = 0.95, hjust = 1, colour = style$muted))

# EpiSODIC in the brand colour, alike in every other way.
blue_text <- episodic_colour_readable(style$primary, style$surface, min_ratio = 4.5)
# The axis labels are drawn as text, so that one of them can be coloured
# within a facet.
row_labels <- data.frame(strategy = factor(strategies$label, levels = rev(strategies$label)), method = method_of(strategies$label))
row_labels$colour <- ifelse(row_labels$strategy == "EpiSODIC", blue_text, style$muted)

panel_a <- ggplot(coverage, aes(x = type, y = strategy, fill = share)) +
  geom_tile(colour = style$surface, linewidth = 1) +
  geom_tile(data = best, fill = NA, colour = style$ink, linewidth = 0.7, width = 0.95, height = 0.84) +
  geom_text(aes(label = shown), colour = style$ink, size = 2.7) +
  geom_text(data = row_labels, aes(x = 0.42, y = strategy, label = strategy, colour = colour), hjust = 1, size = 3, inherit.aes = FALSE) +
  scale_colour_identity() +
  coord_cartesian(clip = "off") +
  by_method +
  scale_fill_gradient(low = style$primary_tint, high = blue, limits = c(0, 1), na.value = style$bg_subtle) +
  scale_x_discrete(position = "top", expand = c(0, 0), drop = FALSE) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title = "Which outbreaks each strategy finds, by size",
    subtitle = sprintf(
      "Generated outbreaks%s detected, %d seeds; the best of each\ncolumn boxed. Matched on case sets, recall and precision each at least %s",
      if (min_cases == 2) "" else sprintf(" of %d or more cases", min_cases),
      seeds_total, meta$value[meta$key == "min_recall"]
    ),
    x = NULL, y = NULL
  ) +
  base +
  theme(
    panel.grid.major = element_blank(),
    axis.ticks = element_blank(),
    axis.text.x.top = element_text(size = 8.2, lineheight = 0.95, vjust = 0),
    axis.text.y = element_blank(),
    plot.margin = margin(5, 5, 5, 175)
  ) +
  no_strips

panel_b <- ggplot(workload, aes(x = per_run, y = strategy)) +
  geom_col(aes(fill = strategy == "EpiSODIC"), width = 0.62) +
  scale_fill_manual(values = c(`FALSE` = style$muted, `TRUE` = style$primary), guide = "none") +
  geom_text(
    aes(label = sprintf(
      "%.2f  (precision %.0f%%)",
      per_run, 100 * precision
    )),
    hjust = -0.06, size = 2.7, colour = style$ink
  ) +
  by_method +
  scale_x_continuous(expand = expansion(mult = c(0, 0.55))) +
  # Half a row on either side, as the tiles of panel A take, so that the
  # rows of both panels are level.
  scale_y_discrete(expand = expansion(add = 0.5)) +
  labs(
    title = "False alarms per weekly run",
    subtitle = sprintf(
      "False alarms on the board per run, across %d runs, with\nthe precision, which counts each outbreak once",
      runs
    ),
    x = "False alarms per weekly run", y = NULL
  ) +
  base +
  theme(
    axis.text.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(colour = style$border, linewidth = 0.3)
  ) +
  no_strips

figure <- (panel_a | panel_b) +
  plot_layout(widths = c(1.25, 1)) +
  plot_annotation(tag_levels = "A")

ragg::agg_png(out_png, width = 2400, height = 1900, units = "px", res = 220, background = style$surface)
print(figure)
invisible(dev.off())

cat(sprintf(
  "wrote %s (2400 x 1900 px) from package version %s, %d runs\n",
  out_png, study_version, runs
))
print(coverage[, c("strategy", "type", "shown")], row.names = FALSE)
