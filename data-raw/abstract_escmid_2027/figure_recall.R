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

# The recall figure: the share of generated outbreaks each strategy
# finds, by the study's headline rule (a cluster holding at least half of
# the outbreak and being at least half outbreak, filled point with its
# 95% exact interval), and on recall alone (a cluster holding at least
# half of the outbreak, whatever else it holds, open point). The distance
# between the two is how much of what a strategy reaches it reaches only
# inside a much larger cluster.
# Strategies are those fixed in strategies.R before the results were
# read; every method at every lattice level is in comparators.csv.
#
# Usage:
#   Rscript figure_recall.R [results_dir] [output_png] [min_cases] [recall_only]
#
# min_cases (default 3) counts only outbreaks of at least that many
# cases: the main analysis is over outbreaks of 3 or more cases, and 2
# (every generated outbreak) is the supplementary version, named
# figure_recall_2plus_<version>.png. recall_only (default true) draws
# the open points; false draws the headline rule alone, named
# figure_recall_strict_<version>.png. Pass "" to keep a default.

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
show_recall_only <- if (length(args) >= 4 && nzchar(args[[4]])) as.logical(args[[4]]) else TRUE
if (is.na(show_recall_only)) stop("recall_only must be true or false", call. = FALSE)

read_required <- function(file) {
  path <- file.path(results_dir, file)
  if (!file.exists(path)) stop("missing results file: ", path, call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE)
}

# Named after the package version of the study that produced the numbers,
# so a figure drawn from a later study never overwrites an earlier one.
meta <- read_required("study_meta.csv")
study_version <- meta$value[meta$key == "package_version"]
tag <- paste0(
  if (min_cases != 3) sprintf("_%dplus", min_cases) else "",
  if (!show_recall_only) "_strict" else ""
)
out_png <- if (length(args) >= 2 && nzchar(args[[2]])) {
  path.expand(args[[2]])
} else {
  file.path(script_dir, sprintf("figure_recall%s_%s.png", tag, study_version))
}
source(file.path(script_dir, "strategies.R"))
outbreaks <- read_required("outbreaks.csv")

missing <- setdiff(strategies$scenario, outbreaks$scenario)
if (length(missing)) stop("results hold no scenario called: ", paste(missing, collapse = ", "), call. = FALSE)
d <- outbreaks[outbreaks$scenario %in% strategies$scenario, ]
d <- d[!(as.logical(d$functional_check) %in% TRUE) & d$n_cases >= min_cases, ]
for (column in c("detected", "detected_recall_only")) {
  d[[column]] <- as.logical(d[[column]])
  if (anyNA(d[[column]])) stop("outbreaks.csv holds an outbreak without ", column, call. = FALSE)
}
seeds_total <- length(unique(d$seed[d$scenario == "main"]))

recall <- do.call(rbind, lapply(seq_len(nrow(strategies)), function(i) {
  rows <- d[d$scenario == strategies$scenario[[i]], ]
  if (nrow(rows) == 0) stop("no outbreak of ", min_cases, "+ cases for ", strategies$scenario[[i]], call. = FALSE)
  strict <- stats::binom.test(sum(rows$detected), nrow(rows))$conf.int
  data.frame(
    strategy = strategies$label[[i]],
    found = sum(rows$detected),
    found_recall_only = sum(rows$detected_recall_only),
    outbreaks = nrow(rows),
    estimate = mean(rows$detected),
    recall_only = mean(rows$detected_recall_only),
    ci_low = strict[1],
    ci_high = strict[2],
    stringsAsFactors = FALSE
  )
}))
if (length(unique(recall$outbreaks)) != 1) stop("strategies were not measured on the same outbreaks", call. = FALSE)

# Ordered by the share found, best at the top.
recall$strategy <- factor(recall$strategy, levels = recall$strategy[order(recall$estimate)])
recall$colour <- ifelse(recall$strategy == "EpiSODIC", style$primary, style$ink)
pct <- function(x) paste0(round(x * 100), "%")
outbreaks_label <- if (min_cases == 2) {
  sprintf("%d generated outbreaks", recall$outbreaks[1])
} else {
  sprintf("%d generated outbreaks of %d or more cases", recall$outbreaks[1], min_cases)
}

recall$shown <- if (show_recall_only) {
  sprintf("%d/%d (%d)", recall$found, recall$outbreaks, recall$found_recall_only)
} else {
  sprintf("%d/%d", recall$found, recall$outbreaks)
}
column_header <- if (show_recall_only) "Found (recall only)" else "Found"
subtitle <- if (show_recall_only) {
  sprintf(
    paste0(
      "%s over %d seeds.\n",
      "Filled: found, a cluster holding at least half of the outbreak and being at least half\n",
      "outbreak, with its 95%% exact interval. Open: recall only, a cluster holding at least\n",
      "half of the outbreak, whatever else it holds."
    ),
    outbreaks_label, seeds_total
  )
} else {
  sprintf(
    paste0(
      "%s over %d seeds. Found: a cluster holding at least half\n",
      "of the outbreak and being at least half outbreak; 95%% exact intervals."
    ),
    outbreaks_label, seeds_total
  )
}

# The counts stand in a column of their own beyond 100%, so no label can
# run into a point or off the panel.
figure <- ggplot(recall, aes(y = strategy)) +
  geom_errorbar(
    aes(xmin = ci_low, xmax = ci_high, colour = colour),
    width = 0, linewidth = 0.5, orientation = "y"
  )
if (show_recall_only) {
  figure <- figure +
    geom_point(aes(x = recall_only, colour = colour), shape = 21, fill = style$surface, size = 2.6, stroke = 0.8)
}
figure <- figure +
  geom_point(aes(x = estimate, colour = colour), size = 2.8) +
  geom_text(aes(x = 1.05, label = shown), hjust = 0, size = 2.9, colour = style$muted) +
  annotate(
    "text",
    x = 1.05, y = nrow(recall) + 0.7, label = column_header,
    hjust = 0, size = 2.9, colour = style$muted, fontface = "bold"
  ) +
  scale_colour_identity() +
  scale_x_continuous(labels = pct, limits = c(0, 1.3), breaks = seq(0, 1, 0.25), expand = expansion(mult = c(0.01, 0))) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.1))) +
  labs(title = "Share of generated outbreaks each strategy finds", subtitle = subtitle, x = "Outbreaks found", y = NULL) +
  episodic_theme(style) +
  theme(
    plot.title.position = "plot",
    axis.text.y = element_text(colour = style$ink, size = 9.5),
    panel.grid.major.y = element_blank()
  )

ggsave(out_png, figure, width = 7.5, height = 4.4, dpi = 300, bg = style$surface)
message("wrote ", out_png)
print(recall[, c("strategy", "found", "found_recall_only", "outbreaks")], row.names = FALSE)
