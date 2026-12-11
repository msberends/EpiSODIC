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

# The overall figure for the ESCMID Global 2027 abstract: every strategy
# on the two measures at once, outbreaks found against precision, over
# all 204 generated outbreaks, with the false alarms each puts on the
# board per weekly run as colour. Contours are the F2 score, which weighs
# finding an outbreak twice as heavily as precision, because a missed
# outbreak costs infection prevention more than a false alarm; each
# named strategy carries its own F2, so the overall best is read off the
# figure rather than asserted. Strategies are those fixed in
# strategies.R; every other method and lattice level in comparators.csv
# is drawn as a small unlabelled point, so no level is hidden.
#
# Usage:
#   Rscript figure_overall.R [results_dir] [output_png]

suppressPackageStartupMessages({
  library(ggplot2)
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
  file.path(script_dir, sprintf("figure_overall_%s.png", study_version))
}
source(file.path(script_dir, "strategies.R"))
comparators <- read_required("comparators.csv")
summary_df <- read_required("summary.csv")

main_row <- function(metric, group) {
  row <- summary_df[
    summary_df$scenario == "main" & summary_df$group_type == "overall" &
      summary_df$metric == metric & summary_df$group == group, ,
    drop = FALSE
  ]
  if (nrow(row) != 1) stop("summary.csv holds no single main row for ", metric, " / ", group, call. = FALSE)
  row
}

runs <- unique(summary_df$n_runs[summary_df$scenario == "main"]) *
  unique(summary_df$n_seeds_total[summary_df$scenario == "main"])
if (length(runs) != 1 || !is.finite(runs)) stop("cannot resolve the number of runs", call. = FALSE)

# Precision counts each outbreak once. EpiSODIC as its board shows it,
# after lattice suppression; the comparators raise no lattice, so their
# board is every cluster they raise.
methods <- comparators
methods$precision <- methods$ppv_once
methods$precision_low <- methods$ppv_once_ci_low
methods$precision_high <- methods$ppv_once_ci_high
methods$false_alarms_run <- methods$false_alarms_per_run
main <- methods$scenario == "main"
visible_ppv <- main_row("ppv", "each outbreak counted once, after lattice suppression")
visible_fa <- main_row("false_alarms", "clusters left after lattice suppression")
methods$precision[main] <- visible_ppv$estimate
methods$precision_low[main] <- visible_ppv$ci_low
methods$precision_high[main] <- visible_ppv$ci_high
methods$false_alarms_run[main] <- visible_fa$numerator / runs

# A strategy that finds nothing, or reaches nothing, has no F2: a score of
# zero would read as a measurement. It is left without one.
methods$f2 <- ifelse(
  methods$sensitivity + methods$precision > 0,
  5 * methods$sensitivity * methods$precision / (4 * methods$precision + methods$sensitivity),
  NA_real_
)
missing <- setdiff(strategies$scenario, methods$scenario)
if (length(missing)) stop("comparators.csv holds no scenario called: ", paste(missing, collapse = ", "), call. = FALSE)
named <- methods[match(strategies$scenario, methods$scenario), ]
named$label <- strategies$label
if (anyNA(named$f2)) stop("a named strategy has no F2", call. = FALSE)
others <- methods[!methods$scenario %in% strategies$scenario, ]
outbreaks <- unique(methods$sensitivity_outbreaks)
if (length(outbreaks) != 1) stop("methods were not measured on the same outbreaks", call. = FALSE)

contours <- do.call(rbind, lapply(c(0.25, 0.375, 0.5, 0.625, 0.75), function(f) {
  r <- seq(0.01, 1, length.out = 400)
  p <- f * r / (5 * r - 4 * f)
  keep <- p > 0 & p <= 1
  data.frame(f = f, sensitivity = r[keep], precision = p[keep])
}))
contour_labels <- do.call(rbind, lapply(split(contours, contours$f), function(d) d[which.min(abs(d$sensitivity - 0.97)), ]))
contour_mark <- episodic_colour_readable(style$warning, style$surface, min_ratio = 3)
contour_text <- episodic_colour_readable(style$warning, style$surface, min_ratio = 4.5)
pct <- function(x) paste0(round(x * 100), "%")
best <- named$label[which.max(named$f2)]

figure <- ggplot(mapping = aes(x = sensitivity, y = precision)) +
  geom_line(data = contours, aes(group = f), colour = contour_mark, linetype = "22", linewidth = 0.5) +
  geom_text(
    data = contour_labels, aes(label = sprintf("F2 = %s", format(f, drop0trailing = TRUE))),
    colour = contour_text, size = 2.7, hjust = 1, vjust = -0.9
  ) +
  geom_point(data = others, colour = style$faint, size = 1.5, alpha = 0.7) +
  geom_errorbar(data = named, aes(ymin = precision_low, ymax = precision_high), colour = style$faint, width = 0, linewidth = 0.4) +
  geom_errorbar(
    data = named, aes(xmin = sensitivity_ci_low, xmax = sensitivity_ci_high),
    colour = style$faint, width = 0, linewidth = 0.4, orientation = "y"
  ) +
  geom_point(data = named, aes(fill = false_alarms_run), shape = 21, colour = style$ink, size = 4, stroke = 0.6) +
  ggrepel::geom_text_repel(
    data = named, aes(label = sprintf("%s\nF2 %.2f", label, f2), fontface = ifelse(label == best, "bold", "plain")),
    colour = style$ink, size = 2.9, lineheight = 0.9,
    min.segment.length = 0.2, segment.colour = style$faint, segment.size = 0.3,
    box.padding = 0.6, seed = 3
  ) +
  scale_fill_gradient(
    low = style$surface, high = style$danger, trans = "log10",
    name = "False alarms\nper weekly run",
    labels = function(x) format(x, drop0trailing = TRUE, scientific = FALSE)
  ) +
  scale_x_continuous(labels = pct, limits = c(0, 1), expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(labels = pct, limits = c(0, 1), expand = expansion(mult = c(0.01, 0.02))) +
  labs(
    title = "Outbreaks found against precision, every strategy",
    subtitle = sprintf(
      paste0(
        "%d generated outbreaks, %d weekly runs; 95%% exact intervals. Found: a cluster holding at least half of the\n",
        "outbreak and being at least half outbreak. Precision counts each outbreak once. Contours: F2, finding\n",
        "weighed twice as heavily as precision, as a missed outbreak costs infection prevention more than a false\n",
        "alarm; highest F2 in bold. Small points: every other method and lattice level."
      ),
      outbreaks, runs
    ),
    x = "Outbreaks found",
    y = "Precision (each outbreak counted once)"
  ) +
  episodic_theme(style) +
  theme(
    plot.title.position = "plot",
    legend.position = "right",
    legend.title = element_text(size = 8.5, colour = style$muted),
    legend.text = element_text(size = 8, colour = style$muted)
  )

ggsave(out_png, figure, width = 9, height = 7, dpi = 300, bg = style$surface)
message("wrote ", out_png)
named <- named[order(-named$f2), ]
print(data.frame(
  strategy = named$label, found = round(named$sensitivity, 3), precision = round(named$precision, 3),
  f2 = round(named$f2, 3), false_alarms_per_run = round(named$false_alarms_run, 3)
), row.names = FALSE)
