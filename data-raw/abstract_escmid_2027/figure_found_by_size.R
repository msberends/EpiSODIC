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

# The share of generated outbreaks found among those of at least N cases,
# for every N: one panel per comparator, with EpiSODIC beside it. The
# comparator's best setting (highest F2 in the main analysis) is drawn in
# full, its other settings faintly.
#
# Found is the study's headline rule: one cluster holds at least half of
# the outbreak and is itself at least half that outbreak. Precision is
# not drawn, since a false alarm has no outbreak size.
#
# Each point is the share the results table gives for "N+ cases", with
# its exact (Clopper-Pearson) 95% interval, so the figure and the table
# show the same percentages.
#
# Usage:
#   Rscript figure_found_by_size.R [results_dir] [output_png] [at_cases]
#
# at_cases (default 5) is the N at which the percentages are written.
# Pass "" to keep a default.

suppressPackageStartupMessages(library(ggplot2))
script_dir <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
suppressPackageStartupMessages(pkgload::load_all(file.path(script_dir, "..", ".."), quiet = TRUE))
source(file.path(script_dir, "episodic_palette.R"))
source(file.path(script_dir, "strategies.R"))
style <- episodic_style(file.path(script_dir, "..", "..", "inst", "config", "episodic_default_style.yaml"))
accent <- episodic_colour_readable(style$primary_bright, "#FFFFFF", min_ratio = 4.5)

# Of 30 or more cases there are 43 outbreaks; beyond that the intervals
# say little.
largest <- 30L

args <- commandArgs(trailingOnly = TRUE)
results_dir <- if (length(args) >= 1 && nzchar(args[[1]])) path.expand(args[[1]]) else file.path(script_dir, "..", "validation", "results")
at_cases <- if (length(args) >= 3 && nzchar(args[[3]])) suppressWarnings(as.integer(args[[3]])) else 5L
if (is.na(at_cases) || at_cases < 2 || at_cases > largest) stop("at_cases must be a whole number from 2 to ", largest, call. = FALSE)
read_required <- function(file) {
  path <- file.path(results_dir, file)
  if (!file.exists(path)) stop("missing results file: ", path, call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE)
}
meta <- read_required("study_meta.csv")
study_version <- meta$value[meta$key == "package_version"]
out_png <- if (length(args) >= 2 && nzchar(args[[2]])) path.expand(args[[2]]) else file.path(script_dir, sprintf("figure_found_by_size_%s.png", study_version))

strategies <- every_strategy(file.path(script_dir, "..", "validation", "comparator_settings.R"))
best <- figure_strategies(results_dir, study_version)
outbreaks <- read_required("outbreaks.csv")
absent <- setdiff(strategies$scenario, outbreaks$scenario)
if (length(absent)) stop("results hold no scenario called: ", paste(absent, collapse = ", "), call. = FALSE)
outbreaks <- outbreaks[outbreaks$scenario %in% strategies$scenario, ]
outbreaks$detected <- as.logical(outbreaks$detected)
if (anyNA(outbreaks$detected)) stop("outbreaks.csv holds an outbreak without detected", call. = FALSE)
present <- table(outbreaks$scenario)
if (length(unique(present)) != 1) stop("strategies were not measured on the same outbreaks", call. = FALSE)

curves <- do.call(rbind, lapply(seq_len(nrow(strategies)), function(i) {
  d <- outbreaks[outbreaks$scenario == strategies$scenario[[i]], ]
  do.call(rbind, lapply(2:largest, function(n) {
    detected <- d$detected[d$n_cases >= n]
    interval <- stats::binom.test(sum(detected), length(detected))$conf.int
    data.frame(
      scenario = strategies$scenario[[i]], method = strategies$method[[i]], label = strategies$label[[i]],
      cases = n, found = mean(detected), low = interval[1], high = interval[2],
      n_found = sum(detected), n_outbreaks = length(detected), stringsAsFactors = FALSE
    )
  }))
}))

# One panel per comparator, in the order of its best F2, headed by the
# method and that setting.
others <- best[best$scenario != "main", ]
others$method <- strategies$method[match(others$scenario, strategies$scenario)]
heading <- sub(", ", "\n", others$label, fixed = TRUE)
panel <- function(method) factor(heading[match(method, others$method)], levels = heading)
comparators <- curves[curves$scenario != "main", ]
comparators$panel <- panel(comparators$method)
shown <- comparators[comparators$scenario %in% others$scenario, ]
faint <- comparators[!comparators$scenario %in% others$scenario, ]
own <- do.call(rbind, lapply(others$method, function(m) cbind(curves[curves$scenario == "main", ], panel = panel(m))))

pct <- function(x, digits = 0) sprintf("%.*f%%", digits, 100 * x)
# One decimal from 200 outbreaks, as the table prints them.
digits <- if (curves$n_outbreaks[curves$cases == at_cases][1] >= 200) 1 else 0
marks <- rbind(
  transform(own[own$cases == at_cases, ], colour = accent),
  transform(shown[shown$cases == at_cases, ], colour = style$ink)
)
marks$label_y <- marks$found + ifelse(marks$scenario == "main", 0.075, -0.115)

figure <- ggplot(shown, aes(cases, found)) +
  geom_vline(xintercept = at_cases, colour = style$faint, linewidth = 0.4, linetype = "22") +
  geom_ribbon(aes(ymin = low, ymax = high), fill = style$ink, alpha = 0.12) +
  geom_ribbon(data = own, aes(ymin = low, ymax = high), fill = accent, alpha = 0.18) +
  geom_line(data = faint, aes(group = scenario), colour = style$faint, linewidth = 0.3, alpha = 0.7) +
  geom_line(colour = style$ink, linewidth = 0.9) +
  geom_line(data = own, colour = accent, linewidth = 1.2) +
  geom_point(data = marks[nrow(marks):1, ], aes(colour = colour), size = 2) +
  geom_label(
    data = marks, aes(y = label_y, label = pct(found, digits), colour = colour),
    fontface = "bold", size = 3.6, linewidth = 0, fill = style$surface, label.padding = unit(0.06, "lines")
  ) +
  facet_wrap(~panel, ncol = 4, axes = "all_x") +
  scale_colour_identity() +
  scale_x_log10(breaks = c(2, 3, 5, 10, 20, 30), labels = function(x) paste0(x, "+")) +
  scale_y_continuous(breaks = seq(0, 1, 0.25), labels = pct, limits = c(-0.09, 1.08), expand = c(0, 0)) +
  labs(
    title = "Outbreaks found, by minimum number of cases in the outbreak",
    subtitle = sprintf(
      paste0(
        "Blue: EpiSODIC. Black: the comparator at its best setting (highest F2). Bands: 95%% CI. Grey: its other settings.\n",
        "Percentages: of the %d outbreaks of %d or more cases, out of %d generated outbreaks in all."
      ),
      curves$n_outbreaks[curves$cases == at_cases][1], at_cases, present[["main"]]
    ),
    x = "Outbreaks of at least this many cases (log scale)", y = "Outbreaks found"
  ) +
  episodic_theme(style, 12) +
  theme(
    plot.title.position = "plot",
    strip.text = element_text(hjust = 0, colour = style$ink, face = "bold", size = 10),
    panel.spacing = unit(1.1, "lines")
  )

ggsave(out_png, figure, width = 11, height = 6.6, dpi = 300, bg = style$surface)
message("wrote ", out_png)
at <- curves[curves$cases == at_cases, c("label", "found", "low", "high", "n_found", "n_outbreaks")]
print(at[order(-at$found), ], row.names = FALSE)
