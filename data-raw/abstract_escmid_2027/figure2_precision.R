#!/usr/bin/env Rscript

# Figure 2 for the ESCMID Global 2027 abstract: precision.
#
# Panel A: precision against sensitivity on outbreaks of min_cases (five) or
#          more, one point per method and lattice level in
#          comparators.csv, with F-beta contours (F2 by default) and a
#          chance reference; each named method carries its own score.
#          EpiSODIC as its board shows it, after lattice suppression;
#          every comparator as it raises its alarms, since none has a
#          lattice to suppress on. Precision counts each outbreak once
#          (outbreaks reached over those plus false alarms) and is over
#          all alarms: an alarm has no outbreak size until it is matched.
# Panel B: false alarms per outbreak of min_cases or more cases found, the
#          noise an epidemiologist reads through for each one.
#
# Five, the default, is a bin boundary of the study's own size curves. Methods shown by
# name: the strategies fixed in strategies.R before the results were
# read, and every configuration that finds at least as many outbreaks of
# min_cases or more as EpiSODIC, whichever it is. Every other
# configuration is drawn unlabelled in panel A, so no level is hidden.
#
# Needs chance_reference.csv beside the results (chance_reference.R).
#
# Usage:
#   Rscript figure2_precision.R [results_dir] [output_png] [beta] [min_cases]
#
# min_cases (default 5) is the smallest outbreak counted on the
# sensitivity axis; the chance reference must have been drawn at it
# (chance_reference.R's size_thresholds). A value other than 5 is named
# in the file. The threshold applies to both axes: on precision, a real
# cluster attributed to a smaller outbreak counts as neither reached nor
# false (data-raw/validation/size_filter.R).
#
# beta weighs sensitivity beta times as heavily as precision: 2 (the
# default) favours finding outbreaks, which matters more to infection
# prevention than a false alarm; 1 weighs them equally, 0.5 favours
# precision. Pass "" for the first two arguments
# to keep their defaults; a beta other than 2 is named in the file.

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
})
script_dir <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
source(file.path(script_dir, "episodic_palette.R"))
style <- episodic_style(file.path(script_dir, "..", "..", "inst", "config", "episodic_default_style.yaml"))

args <- commandArgs(trailingOnly = TRUE)
results_dir <- if (length(args) >= 1 && nzchar(args[[1]])) path.expand(args[[1]]) else file.path(script_dir, "..", "validation", "results")

read_required <- function(file) {
  path <- file.path(results_dir, file)
  if (!file.exists(path)) stop("missing results file: ", path, call. = FALSE)
  utils::read.csv(path, stringsAsFactors = FALSE)
}

meta <- read_required("study_meta.csv")
study_version <- meta$value[meta$key == "package_version"]
f_beta <- if (length(args) >= 3) suppressWarnings(as.numeric(args[[3]])) else 2
if (length(f_beta) != 1 || is.na(f_beta) || f_beta <= 0) stop("beta must be a positive number", call. = FALSE)
beta_name <- format(f_beta, drop0trailing = TRUE)
cut_cases <- if (length(args) >= 4) suppressWarnings(as.integer(args[[4]])) else 5L
if (length(cut_cases) != 1 || is.na(cut_cases) || cut_cases < 2) stop("min_cases must be a whole number of at least 2", call. = FALSE)
suffix <- paste0(
  if (f_beta != 2) sprintf("_f%s", beta_name) else "",
  if (cut_cases != 5L) sprintf("_%dplus", cut_cases) else ""
)
out_png <- if (length(args) >= 2 && nzchar(args[[2]])) {
  path.expand(args[[2]])
} else {
  file.path(script_dir, sprintf("figure2_precision%s_%s.png", suffix, study_version))
}
source(file.path(script_dir, "strategies.R"))

comparators <- read_required("comparators.csv")
summary_df <- read_required("summary.csv")
outbreaks_df <- read_required("outbreaks.csv")
chance <- read_required("chance_reference.csv")
clusters_df <- read_required("clusters.csv")
source(file.path(script_dir, "..", "validation", "size_filter.R"))
sizes <- study_outbreak_sizes(results_dir)
precision_columns <- if (cut_cases == 2) {
  c("ppv_once", "ppv_once_low", "ppv_once_high")
} else {
  sprintf(c("ppv_once_%dplus", "ppv_once_%dplus_low", "ppv_once_%dplus_high"), cut_cases)
}
if (!all(precision_columns %in% names(chance))) {
  stop("chance_reference.csv carries no precision at ", cut_cases, "+ cases; re-run chance_reference.R", call. = FALSE)
}
chance$ppv <- chance[[precision_columns[1]]]
chance$ppv_low <- chance[[precision_columns[2]]]
chance$ppv_high <- chance[[precision_columns[3]]]
chance_columns <- sprintf(c("sensitivity_%dplus", "sensitivity_%dplus_low", "sensitivity_%dplus_high"), cut_cases)
if (!all(chance_columns %in% names(chance))) {
  stop("chance_reference.csv carries no share found at ", cut_cases, "+ cases; add it to chance_reference.R's size_thresholds", call. = FALSE)
}
chance$sensitivity_large <- chance[[chance_columns[1]]]
chance$sensitivity_large_low <- chance[[chance_columns[2]]]
chance$sensitivity_large_high <- chance[[chance_columns[3]]]

one_row <- function(metric, group) {
  row <- summary_df[
    summary_df$scenario == "main" & summary_df$group_type == "overall" &
      summary_df$metric == metric & summary_df$group == group, ,
    drop = FALSE
  ]
  if (nrow(row) != 1) stop("summary.csv holds no single main row for ", metric, " / ", group, call. = FALSE)
  row
}

# EpiSODIC as its board shows it: the clusters left after lattice
# suppression. Precision is the study's headline measure, each outbreak
# counted once: the outbreaks reached over those plus the false alarms,
# so no method gains by raising one outbreak as several clusters. The
# comparators have no lattice to suppress, so their board is every
# cluster they raise.
visible_ppv <- one_row("ppv", "each outbreak counted once, after lattice suppression")
visible_fa <- one_row("false_alarms", "clusters left after lattice suppression")

methods <- comparators
method_names <- c(
  farrington = "Improved Farrington",
  shewhart = "Shewhart", ears_c1 = "EARS C1", ears_c2 = "EARS C2", ears_c3 = "EARS C3",
  cusum = "CUSUM", scan = "Space-time scan", same_place = "Same-place"
)
unnamed <- setdiff(methods$method[methods$scenario != "main"], names(method_names))
if (length(unnamed)) {
  stop("comparators.csv holds a method this figure has no name for: ", paste(unnamed, collapse = ", "), call. = FALSE)
}
methods$name <- ifelse(
  methods$scenario == "main",
  "EpiSODIC",
  paste0(
    method_names[methods$method],
    ifelse(
      methods$method == "same_place",
      ifelse(grepl("_7$", methods$scenario), ", 3 in 7 days", ", 3 in 14 days"),
      ifelse(methods$method == "scan", "", paste0(", ", methods$level))
    )
  )
)
main <- methods$scenario == "main"
# Precision at the same minimum size as the sensitivity axis. Without a
# threshold it must reproduce the study's own figure for every method.
for (i in seq_len(nrow(methods))) {
  on_board <- methods$scenario[i] == "main"
  every <- study_precision(clusters_df, sizes, methods$scenario[i], on_board, 2L)
  study <- if (on_board) visible_ppv$estimate else methods$ppv_once[i]
  if (!isTRUE(all.equal(every$estimate, study))) {
    stop("size_filter.R does not reproduce the study's precision for ", methods$scenario[i], call. = FALSE)
  }
  at_cut <- study_precision(clusters_df, sizes, methods$scenario[i], on_board, cut_cases)
  methods$ppv[i] <- at_cut$estimate
  methods$ppv_ci_low[i] <- at_cut$ci_low
  methods$ppv_ci_high[i] <- at_cut$ci_high
}
methods$false_alarms[main] <- visible_fa$numerator

# Sensitivity on outbreaks of min_cases or more, with exact intervals.
large <- outbreaks_df[outbreaks_df$n_cases >= cut_cases, ]
by_scenario <- split(large, large$scenario)
for (i in seq_len(nrow(methods))) {
  d <- by_scenario[[methods$scenario[i]]]
  if (is.null(d) || nrow(d) == 0) stop("outbreaks.csv holds no outbreak of ", cut_cases, "+ cases for ", methods$scenario[i], call. = FALSE)
  ci <- stats::binom.test(sum(d$detected), nrow(d))$conf.int
  methods$sensitivity[i] <- mean(d$detected)
  methods$sensitivity_ci_low[i] <- ci[1]
  methods$sensitivity_ci_high[i] <- ci[2]
  methods$found[i] <- sum(d$detected)
}
n_large <- nrow(by_scenario[["main"]])
episodic_sens <- methods$sensitivity[main]
methods$role <- ifelse(
  main, "EpiSODIC",
  ifelse(methods$scenario %in% strategies$scenario | methods$sensitivity >= episodic_sens, "named", "other")
)
others <- methods[methods$role == "other", ]
named <- methods[methods$role == "named", ]
ours <- methods[methods$role == "EpiSODIC", ]

blue <- style$primary
mark <- function(colour) episodic_colour_readable(colour, style$surface, min_ratio = 3)
pct <- function(x) paste0(round(x * 100), "%")
base <- episodic_theme(style) +
  # Titles start at the plot's own left edge, beside its panel tag.
  theme(plot.title.position = "plot", plot.caption.position = "plot")

# The contours are where a method would have to sit to match a given
# F-beta: beta below 1 favours precision, above 1 sensitivity.
f_score <- function(sensitivity, ppv) {
  (1 + f_beta^2) * ppv * sensitivity / (f_beta^2 * ppv + sensitivity)
}
named$label <- sprintf("%s\nF%s %.2f", named$name, beta_name, f_score(named$sensitivity, named$ppv))
ours$label <- sprintf("%s\nF%s %.2f", ours$name, beta_name, f_score(ours$sensitivity, ours$ppv))
contours <- do.call(rbind, lapply(c(0.25, 0.375, 0.5, 0.625, 0.75), function(f) {
  r <- seq(0.01, 1, length.out = 400)
  p <- f * r / ((1 + f_beta^2) * r - f_beta^2 * f)
  keep <- p > 0 & p <= 1
  data.frame(f = f, sensitivity = r[keep], ppv = p[keep])
}))
contour_labels <- do.call(rbind, lapply(split(contours, contours$f), function(d) d[which.min(abs(d$sensitivity - 0.9)), ]))
contour_mark <- mark(style$warning)
contour_text <- episodic_colour_readable(style$warning, style$surface, min_ratio = 4.5)
chance_mark <- mark(style$danger)

panel_a <- ggplot(mapping = aes(x = sensitivity, y = ppv)) +
  geom_line(data = contours, aes(group = f), colour = contour_mark, linetype = "22", linewidth = 0.6) +
  geom_text(
    data = contour_labels, aes(label = sprintf("F%s = %s", beta_name, format(f, drop0trailing = TRUE))),
    colour = contour_text, size = 2.7, hjust = 0, vjust = -0.4
  ) +
  geom_point(data = others, colour = style$muted, size = 1.7, alpha = 0.6) +
  geom_errorbar(data = named, aes(ymin = ppv_ci_low, ymax = ppv_ci_high), colour = style$muted, width = 0, linewidth = 0.4) +
  geom_errorbar(data = named, aes(xmin = sensitivity_ci_low, xmax = sensitivity_ci_high), colour = style$muted, width = 0, linewidth = 0.4, orientation = "y") +
  geom_point(data = named, colour = style$ink, size = 2.4) +
  ggrepel::geom_text_repel(
    data = named, aes(label = label), colour = style$ink, size = 2.8, lineheight = 0.9,
    min.segment.length = 0.3, segment.colour = style$faint, segment.size = 0.3,
    box.padding = 0.4, seed = 2
  ) +
  geom_errorbar(data = chance, aes(x = sensitivity_large, ymin = ppv_low, ymax = ppv_high), inherit.aes = FALSE, colour = chance_mark, width = 0, linewidth = 0.6) +
  geom_errorbar(data = chance, aes(y = ppv, xmin = sensitivity_large_low, xmax = sensitivity_large_high), inherit.aes = FALSE, colour = chance_mark, width = 0, linewidth = 0.6, orientation = "y") +
  geom_point(data = chance, aes(x = sensitivity_large, y = ppv), inherit.aes = FALSE, colour = chance_mark, size = 3.4) +
  geom_text(
    data = chance, aes(x = sensitivity_large, y = ppv, label = sprintf("Chance: %s found, %s precision", pct(sensitivity_large), pct(ppv))),
    inherit.aes = FALSE, colour = style$ink, size = 2.9, hjust = -0.08, vjust = -0.9
  ) +
  geom_errorbar(data = ours, aes(ymin = ppv_ci_low, ymax = ppv_ci_high), colour = blue, width = 0, linewidth = 0.8) +
  geom_errorbar(data = ours, aes(xmin = sensitivity_ci_low, xmax = sensitivity_ci_high), colour = blue, width = 0, linewidth = 0.8, orientation = "y") +
  geom_point(data = ours, colour = blue, size = 4) +
  geom_text(data = ours, aes(label = label), colour = style$ink, fontface = "bold", size = 3.6, hjust = -0.15, vjust = -0.3, lineheight = 0.9) +
  scale_x_continuous(labels = pct, limits = c(0, 1), expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(labels = pct, limits = c(0, 1), expand = expansion(mult = c(0.01, 0.02))) +
  labs(
    title = sprintf("Outbreaks of %d+ cases found, against precision", cut_cases),
    subtitle = sprintf(
      paste0(
        "One point per method and lattice level; small points unlabelled. 95%% exact intervals.\n",
        "%d of %d seeded outbreaks over %s seeds have %d cases or more. Found: a cluster holding at least\n",
        "half of the outbreak and being at least half outbreak. Precision: outbreaks reached over outbreaks\n",
        "reached plus false alarms, each outbreak counted once, over outbreaks of %d+ cases.\n",
        "EpiSODIC as its board shows it."
      ),
      n_large, ours$sensitivity_outbreaks, ours$n_seeds, cut_cases, cut_cases
    ),
    x = sprintf("Sensitivity (outbreaks of %d+ cases found)", cut_cases),
    y = "Precision (each outbreak counted once)",
    caption = sprintf(
      paste0(
        "Contours: F%s, which weighs sensitivity %s times as heavily as precision%s.\n",
        "Chance: as many alarms as EpiSODIC at the same levels and pathogens, each at a random place and week (%d draws; 95%% of draws)."
      ),
      beta_name, beta_name,
      if (f_beta > 1) "; a missed outbreak costs infection prevention more than a false alarm" else "",
      chance$n_draws
    )
  ) +
  base +
  theme(plot.caption = element_text(colour = style$muted, size = 7.5, hjust = 0))

shown <- methods[methods$role != "other", ]
shown$noise_per_found <- shown$false_alarms / shown$found
# A log axis has no place for zero false alarms, nor for a method that
# found nothing; either is a real result this panel cannot draw, so it
# stops rather than drop the point.
if (any(shown$false_alarms == 0 | shown$found == 0)) {
  stop("a named method has no false alarms or found nothing; panel B cannot draw it on a log scale", call. = FALSE)
}
shown <- shown[order(shown$noise_per_found), ]
shown$name <- factor(shown$name, levels = rev(shown$name))
shown$fill <- ifelse(shown$role == "EpiSODIC", blue, style$ink)
shown$label <- sprintf(
  "%s  (%d found)",
  ifelse(
    shown$noise_per_found < 10,
    formatC(shown$noise_per_found, format = "f", digits = 2),
    formatC(shown$noise_per_found, format = "f", digits = 0)
  ),
  shown$found
)

panel_b <- ggplot(shown, aes(y = name, x = noise_per_found)) +
  geom_vline(xintercept = 1, colour = style$muted, linewidth = 0.5, linetype = "22") +
  geom_point(aes(colour = fill), size = 3.4) +
  geom_text(aes(label = label), colour = style$muted, size = 2.8, hjust = -0.15) +
  scale_colour_identity() +
  scale_x_log10(
    limits = c(min(0.3, min(shown$noise_per_found) * 0.7), max(shown$noise_per_found) * 12),
    breaks = c(0.03, 0.1, 0.3, 1, 3, 10, 30, 100, 300),
    labels = function(x) format(x, drop0trailing = TRUE, scientific = FALSE)
  ) +
  labs(
    title = "False alarms per outbreak found",
    subtitle = sprintf(
      "Clusters that were no outbreak, divided by the outbreaks of %d+ cases found.\nLog scale; the dashed line marks one false alarm per outbreak found.",
      cut_cases
    ),
    x = "False alarms per outbreak found (log scale)",
    y = NULL
  ) +
  base +
  theme(
    panel.grid.major.y = element_line(colour = style$border, linewidth = 0.2, linetype = "dotted"),
    axis.text.y = element_text(colour = style$ink, size = 8.5)
  )

figure <- (panel_a | panel_b) +
  plot_layout(widths = c(1.15, 1)) +
  plot_annotation(tag_levels = "A", theme = theme(plot.background = element_rect(fill = style$surface, colour = NA)))
scores <- rbind(ours, named)
scores$f <- f_score(scores$sensitivity, scores$ppv)
print(scores[order(-scores$f), c("name", "sensitivity", "ppv", "f")], row.names = FALSE)
ggsave(out_png, figure, width = 13, height = 6.2, dpi = 300, bg = style$surface)
message("wrote ", out_png)
