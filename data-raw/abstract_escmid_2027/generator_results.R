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

# What the outbreak generator returns, against what outbreak surveillance
# reports: the numbers and the figure of generator_results.md.
#
#   Rscript data-raw/abstract_escmid_2027/generator_results.R [per_pair] [seed]
#
# `per_pair` (default 2000) outbreaks are simulated for each of the 14
# combinations of setting and pathogen, over ten years so that no long
# outbreak is cut short by the period. Runs in under a minute. Writes, in
# this directory and named after the package version:
#
#   generator_results_<version>.csv      size and duration per combination,
#                                        generated and from the source
#   generator_comparison_<version>.csv   against sources the generator does
#                                        not draw from
#   generator_season_<version>.csv       when outbreaks begin
#   figure_generator_<version>.png       the first of these, drawn

suppressPackageStartupMessages(library(ggplot2))
script_dir <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
source(file.path(script_dir, "episodic_palette.R"))
style <- episodic_style(file.path(script_dir, "..", "..", "inst", "config", "episodic_default_style.yaml"))
args <- commandArgs(trailingOnly = TRUE)
per_pair <- if (length(args) >= 1) as.integer(args[[1]]) else 2000L
seed <- if (length(args) >= 2) as.integer(args[[2]]) else 1L
version <- as.character(utils::packageVersion("EpiSODIC"))
out <- function(name, extension) file.path(script_dir, sprintf("%s_%s.%s", name, version, extension))

period <- list(start_date = as.Date("2016-01-01"), end_date = as.Date("2025-12-31"))
parameters <- episodic_simulation_parameters()
simulated <- do.call(rbind, lapply(seq_len(nrow(parameters)), function(i) {
  do.call(episodic_simulate_outbreaks, c(period, list(
    n_outbreaks = per_pair, pathogens = parameters$pathogen[i],
    settings = parameters$setting[i], seed = seed + i
  )))
}))
# Sources count the days from the first case to the last.
simulated$days <- simulated$duration_days - 1

quartiles <- function(x) stats::quantile(x, c(0.25, 0.5, 0.75), names = FALSE)
results <- do.call(rbind, lapply(seq_len(nrow(parameters)), function(i) {
  p <- parameters[i, ]
  mine <- simulated[simulated$pathogen == p$pathogen & simulated$setting == p$setting, ]
  one <- function(measure, values, source_q, source, basis) {
    q <- quartiles(values)
    data.frame(
      setting = p$setting, pathogen = p$pathogen, measure = measure, n = nrow(mine),
      generated_q25 = q[1], generated_median = q[2], generated_q75 = q[3],
      source_q25 = source_q[[1]], source_median = source_q[[2]], source_q75 = source_q[[3]],
      source = source, basis = basis
    )
  }
  rbind(
    one("patients", mine$n_patients, p[c("size_q25", "size_median", "size_q75")], p$size_source, p$size_basis),
    one("days", mine$days, p[c("duration_q25", "duration_median", "duration_q75")], p$duration_source, p$duration_basis)
  )
}))
utils::write.csv(results, out("generator_results", "csv"), row.names = FALSE)

# Sources read for the generator but not drawn from, so what follows is a
# comparison with something it was not told.
other <- function(setting, pathogen, measure, statistic, value, source, about = "") {
  mine <- simulated[simulated$pathogen == pathogen & simulated$setting == setting, ]
  x <- if (measure == "patients") mine$n_patients else mine$days
  data.frame(
    setting = setting, pathogen = pathogen, measure = measure, statistic = statistic,
    generated = round(if (statistic == "mean") mean(x) else stats::median(x), 1),
    source_value = value, source = source, about = about
  )
}
comparison <- rbind(
  other("hospital", "Norovirus", "patients", "median", 17, "Lopman 2003", "persons affected; 1992-2000"),
  other("hospital", "Norovirus", "days", "median", 8, "Lopman 2003", "1992-2000"),
  other("ltc", "Norovirus", "patients", "median", 23, "Lopman 2003", "persons affected; 1992-2000"),
  other("ltc", "Norovirus", "days", "median", 9, "Lopman 2003", "1992-2000"),
  other("ltc", "Influenza A", "patients", "mean", round(41125 / 2900, 1), "Paphitis 2021", "influenza A and B"),
  other("ltc", "Influenza A", "days", "median", 8, "Cheng 2018", "influenza A and B"),
  other("community", "Salmonella", "patients", "median", 14, "Marus 2019", "foodborne, laboratory-confirmed aetiology"),
  other("hospital", "MRSA", "patients", "median", 15, "Hurford 2015", "published outbreaks, all S. aureus"),
  other("hospital", "Clostridioides difficile", "patients", "mean", round(1625 / 109, 1), "Djuretic 1999", "people affected; 1992-1996"),
  other("hospital", "Clostridioides difficile", "patients", "median", 37, "Hurford 2015", "published outbreaks"),
  other("hospital", "Clostridioides difficile", "days", "median", 151, "Hurford 2015", "published outbreaks")
)
utils::write.csv(comparison, out("generator_comparison", "csv"), row.names = FALSE)

month <- as.integer(format(simulated$first_day, "%m"))
winter <- function(rows, months) round(100 * mean(month[rows] %in% months), 1)
season <- do.call(rbind, lapply(unique(simulated$pathogen), function(pathogen) {
  rows <- simulated$pathogen == pathogen
  data.frame(
    pathogen = pathogen, n = sum(rows),
    november_to_april = winter(rows, c(11, 12, 1:4)),
    june_to_september = winter(rows, 6:9)
  )
}))

# The validation study's generator, for the same two questions.
study <- do.call(rbind, lapply(1:10, function(s) {
  cases <- episodic_synthetic_cases(
    start_date = as.Date("2024-07-01"), end_date = as.Date("2025-09-30"), seed = s,
    outbreaks = FALSE, generated_outbreaks = 100,
    generated_window = as.Date(c("2024-07-01", "2025-06-30"))
  )
  episodic_synthetic_ground_truth(cases)$outbreaks
}))
study_month <- as.integer(format(study$first_day, "%m"))
season <- rbind(
  cbind(generator = "episodic_simulate_outbreaks()", season),
  do.call(rbind, lapply(unique(simulated$pathogen), function(pathogen) {
    rows <- study$pathogen == pathogen
    data.frame(
      generator = "validation study", pathogen = pathogen, n = sum(rows),
      november_to_april = round(100 * mean(study_month[rows] %in% c(11, 12, 1:4)), 1),
      june_to_september = round(100 * mean(study_month[rows] %in% 6:9), 1)
    )
  }))
)
utils::write.csv(season, out("generator_season", "csv"), row.names = FALSE)

cat("\nLargest difference of medians, generated over source:\n")
ratio <- results$generated_median / results$source_median
print(cbind(results[c("setting", "pathogen", "measure", "generated_median", "source_median")], ratio = round(ratio, 2))[order(-abs(log(ratio))), ][1:6, ], row.names = FALSE)
print(comparison, row.names = FALSE)
print(season, row.names = FALSE)
study$days <- study$duration_days - 1
cat("\nValidation study's generator, medians [quartiles] over", nrow(study), "outbreaks:\n")
print(stats::aggregate(cbind(n_cases, days) ~ pathogen, study, function(v) paste(quartiles(v), collapse = " / ")), row.names = FALSE)
mrsa <- study$pathogen == "MRSA"
new_mrsa <- simulated$pathogen == "MRSA"
cat("\nMRSA outbreaks of 20 or more patients within 14 days: study", sum(study$n_cases[mrsa] >= 20 & study$duration_days[mrsa] <= 14), "of", sum(mrsa),
  "; simulated", sum(simulated$n_patients[new_mrsa] >= 20 & simulated$duration_days[new_mrsa] <= 14), "of", sum(new_mrsa), "\n")

# The figure.
names_setting <- c(hospital = "Hospital", ltc = "Long-term care", community = "Community")
short <- c("Clostridioides difficile" = "C. difficile", "Giardia lamblia" = "Giardia")
label <- function(pathogen) ifelse(pathogen %in% names(short), short[pathogen], pathogen)
drawn <- function(prefix, what) {
  data.frame(
    setting = factor(names_setting[results$setting], names_setting),
    pathogen = label(results$pathogen),
    measure = factor(ifelse(results$measure == "patients", "Patients per outbreak", "Days from first to last case"),
      levels = c("Patients per outbreak", "Days from first to last case")
    ),
    what = what, basis = results$basis,
    low = results[[paste0(prefix, "_q25")]], middle = results[[paste0(prefix, "_median")]],
    high = results[[paste0(prefix, "_q75")]]
  )
}
both <- rbind(drawn("generated", "Generated"), drawn("source", "Source"))
both$pathogen <- factor(both$pathogen, rev(sort(unique(both$pathogen))))
both$fill <- ifelse(both$what == "Source" & both$basis == "assumed", "assumed", "sourced")
dodge <- position_dodge(width = 0.6)
plot <- ggplot(both, aes(middle, pathogen, colour = what, group = what)) +
  geom_linerange(aes(xmin = low, xmax = high), position = dodge, linewidth = 0.8) +
  geom_point(aes(shape = fill), position = dodge, size = 2.4, fill = style$surface) +
  scale_x_log10(breaks = c(2, 5, 10, 20, 50, 100)) +
  scale_y_discrete(labels = function(x) {
    species <- x %in% c("C. difficile", "Campylobacter", "Giardia", "Salmonella")
    parse(text = sprintf(ifelse(species, "italic(\"%s\")", "\"%s\""), x))
  }) +
  scale_colour_manual(NULL, values = c(Generated = style$primary, Source = style$ink)) +
  scale_shape_manual(NULL,
    values = c(sourced = 19, assumed = 21),
    labels = c(sourced = "Reported or derived", assumed = "Assumed, no source found")
  ) +
  facet_grid(setting ~ measure, scales = "free", space = "free_y") +
  labs(
    x = "Median and interquartile range (logarithmic scale)", y = NULL,
    title = "Simulated outbreaks against the surveillance figures they are drawn from",
    subtitle = sprintf("EpiSODIC %s, %s outbreaks per row", version, format(per_pair, big.mark = ","))
  ) +
  episodic_theme(style) +
  theme(legend.position = "bottom", strip.text = element_text(colour = style$ink, face = "bold"))
ggsave(out("figure_generator", "png"), plot, width = 9, height = 6.5, dpi = 200)
