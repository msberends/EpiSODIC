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

# The recall figure for the ESCMID Global 2027 abstract: the share of
# generated outbreaks each strategy finds. Strict, the study's headline
# rule (a cluster holding at least half of the outbreak and being at
# least half outbreak), with recall only beside it (at least half of the
# outbreak, whatever else the cluster holds), never instead of it.
# Strategies are those fixed in strategies.R before the results were
# read; every method at every lattice level is in comparators.csv.
#
# Usage:
#   Rscript figure_recall.R [results_dir] [output_png]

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
  file.path(script_dir, sprintf("figure_recall_%s.png", study_version))
}
source(file.path(script_dir, "strategies.R"))
summary_df <- read_required("summary.csv")

rules <- c(
  "all outbreaks" = "Strict: recall and precision each at least 0.5",
  "all outbreaks, recall only" = "Recall only: at least half of the outbreak"
)
recall <- do.call(rbind, lapply(seq_len(nrow(strategies)), function(i) {
  do.call(rbind, lapply(names(rules), function(group) {
    row <- summary_df[
      summary_df$scenario == strategies$scenario[[i]] & summary_df$group_type == "overall" &
        summary_df$metric == "sensitivity" & summary_df$group == group, ,
      drop = FALSE
    ]
    if (nrow(row) != 1) {
      stop("summary.csv holds no single sensitivity row for ", strategies$scenario[[i]], " / ", group, call. = FALSE)
    }
    data.frame(
      strategy = strategies$label[[i]],
      rule = rules[[group]],
      found = row$numerator,
      outbreaks = row$denominator,
      estimate = row$estimate,
      ci_low = row$ci_low,
      ci_high = row$ci_high,
      stringsAsFactors = FALSE
    )
  }))
}))
if (length(unique(recall$outbreaks)) != 1) stop("strategies were not measured on the same outbreaks", call. = FALSE)
seeds_total <- unique(summary_df$n_seeds_total[summary_df$scenario == "main"])

# Ordered by the strict share found, so the reader sees the ranking the
# headline rule gives; recall only is drawn beside it on the same row.
strict <- recall[recall$rule == rules[[1]], ]
recall$strategy <- factor(recall$strategy, levels = strict$strategy[order(strict$estimate)])
recall$rule <- factor(recall$rule, levels = rules)
recall$colour <- ifelse(recall$strategy == "EpiSODIC", style$primary, style$ink)
dodge <- position_dodge(width = 0.55)
pct <- function(x) paste0(round(x * 100), "%")

figure <- ggplot(recall, aes(x = estimate, y = strategy, group = rule)) +
  geom_errorbar(
    aes(xmin = ci_low, xmax = ci_high, colour = colour),
    width = 0, linewidth = 0.5, orientation = "y", position = dodge
  ) +
  geom_point(aes(colour = colour, shape = rule), fill = style$surface, size = 2.8, stroke = 1, position = dodge) +
  geom_text(
    aes(x = ci_high, label = sprintf("%d/%d", found, outbreaks)),
    hjust = -0.2, size = 2.9, colour = style$muted, position = dodge
  ) +
  scale_colour_identity() +
  scale_shape_manual(values = stats::setNames(c(16, 21), rules), name = NULL) +
  scale_x_continuous(labels = pct, limits = c(0, 1), expand = expansion(mult = c(0.01, 0.02))) +
  labs(
    title = "Share of generated outbreaks each strategy finds",
    subtitle = sprintf(
      "%d outbreaks over %d seeds; 95%% exact intervals. Strict is the headline rule;\nrecall only is drawn beside it, never instead of it.",
      recall$outbreaks[1], seeds_total
    ),
    x = "Outbreaks found", y = NULL
  ) +
  episodic_theme(style) +
  theme(
    plot.title.position = "plot",
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(size = 8.5),
    axis.text.y = element_text(colour = style$ink, size = 9.5),
    panel.grid.major.y = element_blank()
  )

ggsave(out_png, figure, width = 7.5, height = 5, dpi = 300, bg = style$surface)
message("wrote ", out_png)
print(recall[, c("strategy", "rule", "found", "outbreaks")], row.names = FALSE)
