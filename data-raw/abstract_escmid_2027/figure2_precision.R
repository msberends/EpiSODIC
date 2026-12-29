#!/usr/bin/env Rscript

# Figure 2 for the ESCMID Global 2027 abstract: precision against
# sensitivity, in three facets: every generated outbreak, outbreaks of 3
# or more cases, and of 5 or more.
#
# Each facet: one point per method, setting and lattice level in comparators.csv,
# with F-beta contours (F2 by default) and a chance reference; each named
# method carries its own score. EpiSODIC as its board shows it, after
# lattice suppression; every comparator as it raises its alarms, since
# none has a lattice to suppress on. Precision counts each outbreak once
# (outbreaks reached over those plus false alarms).
#
# A facet's minimum size applies to both axes: smaller outbreaks are not
# counted as found or missed, and a real cluster attributed to one counts
# as neither reached nor false (data-raw/validation/size_filter.R).
# Clusters that were no outbreak are false alarms in every facet.
# Without a threshold the precision reproduces the study's own, which
# the script checks.
#
# Methods shown by name: each at its best setting on F2 (strategies.R), and
# every setting that is at least as good as EpiSODIC on either axis of that
# facet. Every other setting, and every other lattice level, is drawn
# unlabelled, so none is hidden.
#
# Needs chance_reference.csv beside the results (chance_reference.R),
# drawn at each threshold above 2 (its size_thresholds).
#
# Usage:
#   Rscript figure2_precision.R [results_dir] [output_png] [beta] [min_cases]
#
# beta weighs sensitivity beta times as heavily as precision: 2 (the
# default) favours finding outbreaks, which matters more to infection
# prevention than a false alarm; 1 weighs them equally. A beta other
# than 2 is named in the file. min_cases is a
# comma-separated list of facet thresholds, default 3,5: the main
# analysis is over outbreaks of 3 or more cases, and 2,3,5 adds every
# generated outbreak for the supplementary material. Another list is
# named in the file. Pass "" for any argument to keep its default.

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
f_beta <- if (length(args) >= 3 && nzchar(args[[3]])) suppressWarnings(as.numeric(args[[3]])) else 2
if (length(f_beta) != 1 || is.na(f_beta) || f_beta <= 0) stop("beta must be a positive number", call. = FALSE)
beta_name <- format(f_beta, drop0trailing = TRUE)
thresholds <- if (length(args) >= 4 && nzchar(args[[4]])) {
  suppressWarnings(as.integer(strsplit(args[[4]], ",", fixed = TRUE)[[1]]))
} else {
  c(3L, 5L)
}
if (length(thresholds) == 0 || anyNA(thresholds) || any(thresholds < 2) || anyDuplicated(thresholds)) {
  stop("min_cases must be distinct whole numbers of at least 2, separated by commas", call. = FALSE)
}
suffix <- paste0(
  if (f_beta != 2) sprintf("_f%s", beta_name) else "",
  if (!identical(thresholds, c(3L, 5L))) sprintf("_%s", paste(thresholds, collapse = "_")) else ""
)
out_png <- if (length(args) >= 2 && nzchar(args[[2]])) {
  path.expand(args[[2]])
} else {
  file.path(script_dir, sprintf("figure2_precision%s_%s.png", suffix, study_version))
}
source(file.path(script_dir, "strategies.R"))
strategies <- figure_strategies(results_dir, study_version)
source(file.path(script_dir, "..", "validation", "size_filter.R"))

comparators <- read_required("comparators.csv")
summary_df <- read_required("summary.csv")
outbreaks_df <- read_required("outbreaks.csv")
chance_all <- read_required("chance_reference.csv")
clusters_df <- read_required("clusters.csv.gz")
sizes <- study_outbreak_sizes(results_dir)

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
# suppression. The comparators have no lattice to suppress, so their
# board is every cluster they raise.
visible_ppv <- one_row("ppv", "each outbreak counted once, after lattice suppression")

# Each configuration by its method and setting (comparator_settings.R), or
# its method and lattice level.
source(file.path(script_dir, "..", "validation", "comparator_settings.R"))
methods_named <- vapply(comparator_settings, `[[`, character(1), "strategy")
names(methods_named) <- vapply(comparator_settings, `[[`, character(1), "method")
comparators$name <- vapply(seq_len(nrow(comparators)), function(i) {
  scenario <- comparators$scenario[i]
  if (scenario == "main") {
    return("EpiSODIC")
  }
  if (scenario %in% names(comparator_settings)) {
    return(with(comparator_settings[[scenario]], paste0(strategy, ", ", short_setting(setting))))
  }
  if (!comparators$method[i] %in% names(methods_named)) stop("no name for ", scenario, call. = FALSE)
  paste0(methods_named[[comparators$method[i]]], ", ", comparators$level[i])
}, character(1))

# The contours are where a method would have to sit to match a given
# F-beta: beta below 1 favours precision, above 1 sensitivity.
f_score <- function(sensitivity, ppv) {
  (1 + f_beta^2) * ppv * sensitivity / (f_beta^2 * ppv + sensitivity)
}

# Every method at one minimum outbreak size, and the chance reference
# drawn at the same size.
facet_data <- function(cut_cases) {
  methods <- comparators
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

    d <- outbreaks_df[outbreaks_df$scenario == methods$scenario[i] & outbreaks_df$n_cases >= cut_cases, , drop = FALSE]
    if (nrow(d) == 0) stop("outbreaks.csv holds no outbreak of ", cut_cases, "+ cases for ", methods$scenario[i], call. = FALSE)
    ci <- stats::binom.test(sum(d$detected), nrow(d))$conf.int
    methods$sensitivity[i] <- mean(d$detected)
    methods$sensitivity_ci_low[i] <- ci[1]
    methods$sensitivity_ci_high[i] <- ci[2]
    methods$outbreaks[i] <- nrow(d)
  }
  if (length(unique(methods$outbreaks)) != 1) stop("methods were measured on different outbreaks", call. = FALSE)
  # A method that raised no alarm has no precision, and so no place here.
  silent <- is.na(methods$ppv)
  if (any(silent)) message("Not drawn, no alarm raised: ", paste(methods$name[silent], collapse = "; "))
  methods <- methods[!silent, , drop = FALSE]
  main <- methods$scenario == "main"
  methods$role <- ifelse(
    main, "EpiSODIC",
    ifelse(
      methods$scenario %in% strategies$scenario | methods$sensitivity >= methods$sensitivity[main] |
        (methods$scenario %in% names(comparator_settings) & methods$ppv >= methods$ppv[main]),
      "named", "other"
    )
  )
  methods$f <- f_score(methods$sensitivity, methods$ppv)
  methods$label <- sprintf("%s\nF%s %.2f", methods$name, beta_name, methods$f)

  column <- function(base, part = "") {
    name <- if (cut_cases == 2) paste0(base, part) else sprintf("%s_%dplus%s", base, cut_cases, part)
    if (!name %in% names(chance_all)) {
      stop("chance_reference.csv carries no ", name, "; add ", cut_cases, " to chance_reference.R's size_thresholds", call. = FALSE)
    }
    chance_all[[name]]
  }
  chance <- data.frame(
    sensitivity = column("sensitivity"),
    sensitivity_low = column("sensitivity", "_low"),
    sensitivity_high = column("sensitivity", "_high"),
    ppv = column("ppv_once"),
    ppv_low = column("ppv_once", "_low"),
    ppv_high = column("ppv_once", "_high")
  )
  facet <- if (cut_cases == 2) {
    sprintf("All %d outbreaks", methods$outbreaks[1])
  } else {
    sprintf("%d outbreaks of %d+ cases", methods$outbreaks[1], cut_cases)
  }
  methods$facet <- facet
  chance$facet <- facet
  list(methods = methods, chance = chance)
}
facets <- lapply(thresholds, facet_data)
methods <- do.call(rbind, lapply(facets, `[[`, "methods"))
chance <- do.call(rbind, lapply(facets, `[[`, "chance"))
facet_levels <- unique(methods$facet)
methods$facet <- factor(methods$facet, levels = facet_levels)
chance$facet <- factor(chance$facet, levels = facet_levels)
others <- methods[methods$role == "other", ]
named <- methods[methods$role == "named", ]
ours <- methods[methods$role == "EpiSODIC", ]
# Its label goes to the left of the point when the point is near the
# right edge, where a label to its right would run out of the panel.
ours$label_hjust <- ifelse(ours$sensitivity > 0.9, 1.15, -0.15)

blue <- style$primary_bright
blue_text <- episodic_colour_readable(blue, style$surface, min_ratio = 4.5)
mark <- function(colour) episodic_colour_readable(colour, style$surface, min_ratio = 3)
pct <- function(x) paste0(round(x * 100), "%")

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

figure <- ggplot(mapping = aes(x = sensitivity, y = ppv)) +
  geom_line(data = contours, aes(group = f), colour = contour_mark, linetype = "22", linewidth = 0.5) +
  geom_text(
    data = contour_labels, aes(label = sprintf("F%s = %s", beta_name, format(f, drop0trailing = TRUE))),
    colour = contour_text, size = 2.4, hjust = 0, vjust = -0.4
  ) +
  geom_point(data = others, colour = style$muted, size = 1.4, alpha = 0.6) +
  geom_errorbar(data = named, aes(ymin = ppv_ci_low, ymax = ppv_ci_high), colour = style$muted, width = 0, linewidth = 0.35) +
  geom_errorbar(data = named, aes(xmin = sensitivity_ci_low, xmax = sensitivity_ci_high), colour = style$muted, width = 0, linewidth = 0.35, orientation = "y") +
  geom_point(data = named, colour = style$ink, size = 2) +
  ggrepel::geom_text_repel(
    data = named, aes(label = label), colour = style$ink, size = 2.4, lineheight = 0.85,
    min.segment.length = 0.2, segment.colour = style$faint, segment.size = 0.3,
    box.padding = 0.35, max.overlaps = Inf, seed = 2
  ) +
  geom_errorbar(data = chance, aes(x = sensitivity, ymin = ppv_low, ymax = ppv_high), colour = chance_mark, width = 0, linewidth = 0.35) +
  geom_errorbar(data = chance, aes(y = ppv, xmin = sensitivity_low, xmax = sensitivity_high), colour = chance_mark, width = 0, linewidth = 0.35, orientation = "y") +
  geom_point(data = chance, colour = chance_mark, size = 2) +
  geom_text(
    data = chance, aes(label = sprintf("Chance: %s found,\n%s precision", pct(sensitivity), pct(ppv))),
    colour = style$ink, size = 2.4, hjust = -0.1, vjust = -0.35, lineheight = 0.85
  ) +
  # EpiSODIC differs from the other named methods in colour only.
  geom_errorbar(data = ours, aes(ymin = ppv_ci_low, ymax = ppv_ci_high), colour = blue, width = 0, linewidth = 0.35) +
  geom_errorbar(data = ours, aes(xmin = sensitivity_ci_low, xmax = sensitivity_ci_high), colour = blue, width = 0, linewidth = 0.35, orientation = "y") +
  geom_point(data = ours, colour = blue, size = 2) +
  geom_text(data = ours, aes(label = label, hjust = label_hjust), colour = blue_text, size = 2.4, vjust = -0.3, lineheight = 0.85) +
  facet_wrap(~facet, nrow = 1) +
  scale_x_continuous(labels = pct, limits = c(0, 1), expand = expansion(mult = c(0.01, 0.03))) +
  scale_y_continuous(labels = pct, limits = c(0, 1), expand = expansion(mult = c(0.01, 0.02))) +
  labs(
    title = "Outbreaks found against precision, by minimum outbreak size",
    subtitle = sprintf(
      paste0(
        "One point per method, setting and lattice level. Labelled: each method at its best setting on F2, and every setting better than EpiSODIC on either axis; 95%% exact intervals.\n",
        "%s seeded outbreaks over %s simulated regions. Found: a cluster holding at least half of the outbreak and being at least half outbreak. ",
        "Precision: outbreaks reached over outbreaks\nreached plus false alarms, each outbreak counted once. ",
        "In each facet smaller outbreaks are left out of both axes: not counted as found or missed, and an alarm on one counts as neither\n",
        "reached nor false. EpiSODIC as its board shows it, after lattice suppression."
      ),
      nrow(outbreaks_df[outbreaks_df$scenario == "main", ]), ours$n_seeds[1]
    ),
    x = "Sensitivity (outbreaks found)",
    y = "Precision (each outbreak counted once)",
    caption = sprintf(
      paste0(
        "Contours: F%s, which weighs sensitivity %s times as heavily as precision%s.\n",
        "Chance: as many alarms as EpiSODIC at the same levels and pathogens, each at a random place and week (%d draws; 95%% of draws)."
      ),
      beta_name, beta_name,
      if (f_beta > 1) "; a missed outbreak costs infection prevention more than a false alarm" else "",
      chance_all$n_draws
    )
  ) +
  episodic_theme(style) +
  theme(
    plot.title.position = "plot", plot.caption.position = "plot",
    plot.caption = element_text(colour = style$muted, size = 7.5, hjust = 0),
    strip.text = element_text(colour = style$ink, face = "bold", size = 10.5, hjust = 0),
    panel.spacing.x = unit(1.4, "lines")
  )

scores <- methods[methods$role != "other", ]
print(scores[order(scores$facet, -scores$f), c("facet", "name", "sensitivity", "ppv", "f")], row.names = FALSE)
ggsave(out_png, figure, width = 16, height = 6.6, dpi = 300, bg = style$surface)
message("wrote ", out_png)
