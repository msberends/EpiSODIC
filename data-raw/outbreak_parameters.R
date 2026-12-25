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

# The size and duration of outbreaks by setting and pathogen, for
# episodic_simulate_outbreaks() and episodic_simulate_cases(). Writes
# inst/extdata/outbreak_parameters.csv. Run from the package root:
#
#   Rscript data-raw/outbreak_parameters.R
#
# The sources are read out in data-raw/validation/outbreak_realism_literature.md.
# One rule decides between sources: a surveillance system or registry
# before a series of published outbreaks, because the first takes in
# outbreaks as they are notified and the second as they are written up.
#
# `*_basis` says how each figure was had:
#   reported  the source gives the median and interquartile range
#   derived   computed below from what the source does give (a mean, a
#             range, a confidence interval of a geometric mean)
#   assumed   no source found; taken from another row, named in the note
#
# Sizes and durations are taken to be lognormal, as the England and Wales
# norovirus series found its own to be after a log transformation (Lopman
# 2003). Durations are days from the first case to the last.

z75 <- stats::qnorm(0.75)
quartiles <- function(median, sdlog) median * exp(c(-1, 0, 1) * z75 * sdlog)

# Spread from an interquartile range.
sdlog_iqr <- function(q25, q75) log(q75 / q25) / (2 * z75)

# Spread from a range: the expected extremes of `n` standard normal
# draws lie `2 * e` apart.
sdlog_range <- function(min, max, n) {
  e <- stats::integrate(
    function(x) x * n * stats::dnorm(x) * stats::pnorm(x)^(n - 1), -10, 10
  )$value
  log(max / min) / (2 * e)
}

# The median of a lognormal with this mean and spread.
median_of_mean <- function(mean, sdlog) mean * exp(-sdlog^2 / 2)

# Several groups pooled, each with a geometric mean and its 95% interval.
pool_geometric <- function(gm, low, high, n) {
  within <- (log(high / low) / (2 * stats::qnorm(0.975)))^2 * n
  centre <- sum(n * log(gm)) / sum(n)
  between <- sum(n * (log(gm) - centre)^2) / sum(n)
  list(median = exp(centre), sdlog = sqrt(sum(n * within) / sum(n) + between), n = sum(n))
}

# Hurford 2015: days from size, over published S. aureus outbreaks of two
# or more patients with a duration.
hurford <- new.env()
local(
  {
    lines <- readLines("data-raw/literature/hurford_2015_summary.R")
    eval(parse(text = lines[seq_len(grep("^quartiles <- function", lines) - 1)]))
  },
  envir = hurford
)
staph <- subset(hurford$outbreaks, pathogen == "StaphA" & cases >= 2 & !is.na(days) & days > 0)
staph_fit <- stats::lm(log(days) ~ log(cases), data = staph)
staph_slope <- unname(stats::coef(staph_fit)[2])
staph_days <- function(size) {
  quartiles(exp(unname(stats::coef(staph_fit)[1]) + staph_slope * log(size)), summary(staph_fit)$sigma)
}
cdiff_days <- subset(hurford$outbreaks, pathogen == "Cdiff" & !is.na(days) & days > 0)$days

row <- function(setting, pathogen,
                size, size_max, size_n, size_source, size_basis,
                duration, duration_n, duration_source, duration_basis,
                duration_size_slope = 0, note = "") {
  data.frame(
    setting = setting, pathogen = pathogen,
    size_q25 = size[1], size_median = size[2], size_q75 = size[3], size_max = size_max,
    size_n = size_n, size_source = size_source, size_basis = size_basis,
    duration_q25 = duration[1], duration_median = duration[2], duration_q75 = duration[3],
    duration_size_slope = duration_size_slope,
    duration_n = duration_n, duration_source = duration_source, duration_basis = duration_basis,
    note = note
  )
}

# Ontario (Paphitis 2021) gives cases and outbreaks per pathogen and
# setting, so a mean size, and the interquartile range of the attack
# rate, whose spread stands in for that of the size.
ontario <- function(cases, outbreaks, attack_q25, attack_q75) {
  s <- sdlog_iqr(attack_q25, attack_q75)
  quartiles(median_of_mean(cases / outbreaks, s), s)
}
ontario_note <- "Size from the mean, with the spread of the attack rate"

# England and Wales 1992-2000 (Lopman 2003, Table 3): schools, food
# outlets, hotels and other settings outside health care.
community_size <- pool_geometric(
  gm = c(24.9, 23.4, 26.5, 24.5), low = c(20.5, 19.8, 23.0, 20.2),
  high = c(30.3, 27.6, 30.6, 29.7), n = c(73, 104, 147, 74)
)
community_days <- pool_geometric(
  gm = c(8.1, 3.3, 4.3, 4.3), low = c(6.8, 2.8, 3.6, 3.6),
  high = c(9.7, 3.8, 5.1, 5.1), n = c(63, 94, 133, 69)
)

mrsa_hospital <- quartiles(3, sdlog_range(1, 18, 48))
mrsa_ltc <- quartiles(4, sdlog_range(1, 42, 35))
cdiff <- quartiles(8, sdlog_range(5, 151, 9))
cdiff_duration <- quartiles(
  11, sdlog_iqr(stats::quantile(cdiff_days, 0.25), stats::quantile(cdiff_days, 0.75))
)
campylobacter <- c(2, 4, 7)
giardia_sdlog <- sdlog_iqr(campylobacter[1], campylobacter[3])
salmonella_days <- c(3, 9, 27)

parameters <- rbind(
  row(
    "hospital", "MRSA",
    mrsa_hospital, 18, 48, "Woudt 2023", "derived",
    staph_days(mrsa_hospital[2]), nrow(staph), "Hurford 2015", "derived",
    staph_slope,
    "S. aureus, MRSA not separated; spread of size from the range; duration from published outbreaks, given size"
  ),
  row(
    "hospital", "Clostridioides difficile",
    cdiff, 151, 9, "Woudt 2023", "derived",
    cdiff_duration, 109, "Djuretic 1999", "derived",
    note = "Spread of size from the range of 9 outbreaks; spread of duration from Hurford 2015"
  ),
  row(
    "hospital", "Norovirus",
    c(6, 9, 14), 110, 3980, "Harris 2014", "reported",
    c(4, 6, 10), 3980, "Harris 2014", "reported",
    note = "Per ward or bay"
  ),
  row(
    "hospital", "Influenza A",
    ontario(2296, 401, 10, 24), NA, 401, "Paphitis 2021", "derived",
    c(3, 5, 8), 401, "Paphitis 2021", "reported",
    note = paste0(ontario_note, "; influenza A and B together")
  ),
  row(
    "hospital", "RSV",
    ontario(415, 70, 11, 28), NA, 70, "Paphitis 2021", "derived",
    c(5, 10, 16), 70, "Paphitis 2021", "reported",
    note = ontario_note
  ),
  row(
    "ltc", "MRSA",
    mrsa_ltc, 42, 35, "Woudt 2023", "derived",
    staph_days(mrsa_ltc[2]), nrow(staph), "Hurford 2015", "assumed",
    staph_slope,
    "S. aureus, MRSA not separated; spread of size from the range; duration as in hospitals"
  ),
  row(
    "ltc", "Clostridioides difficile",
    cdiff, 151, NA, "Woudt 2023", "assumed",
    cdiff_duration, NA, "Djuretic 1999", "assumed",
    note = "No source for long-term care; as in hospitals"
  ),
  row(
    "ltc", "Norovirus",
    c(13, 25, 41), NA, 13092, "Calderwood 2022", "reported",
    c(6, 10, 16), 13092, "Calderwood 2022", "reported"
  ),
  row(
    "ltc", "Influenza A",
    quartiles(12, sdlog_range(3, 75, 102)), 75, 102, "Cheng 2018", "derived",
    c(5, 8, 12), 2900, "Paphitis 2021", "reported",
    note = "Spread of size from the range; influenza A and B together"
  ),
  row(
    "ltc", "RSV",
    ontario(7628, 560, 11, 27), NA, 560, "Paphitis 2021", "derived",
    c(6, 11.5, 18), 560, "Paphitis 2021", "reported",
    note = ontario_note
  ),
  row(
    "community", "Salmonella",
    c(3, 7, 17), NA, 2449, "Wikswo 2022", "reported",
    salmonella_days, 363, "Marus 2019", "reported",
    note = "Duration of foodborne outbreaks"
  ),
  row(
    "community", "Campylobacter",
    campylobacter, NA, 634, "Wikswo 2022", "reported",
    salmonella_days, NA, "Marus 2019", "assumed",
    note = "No source for duration; as foodborne Salmonella"
  ),
  row(
    "community", "Giardia lamblia",
    quartiles(median_of_mean(760 / 111, giardia_sdlog), giardia_sdlog), NA, 111, "Conners 2021", "derived",
    salmonella_days, NA, "Marus 2019", "assumed",
    note = "Size from the mean, with the spread of Campylobacter; no source for duration, as foodborne Salmonella, probably too short given the longer incubation"
  ),
  row(
    "community", "Norovirus",
    quartiles(community_size$median, community_size$sdlog), 1200, community_size$n, "Lopman 2003", "derived",
    quartiles(community_days$median, community_days$sdlog), community_days$n, "Lopman 2003", "derived",
    note = "Schools, food outlets, hotels and other settings pooled from their geometric means"
  )
)
numbers <- vapply(parameters, is.numeric, logical(1))
parameters[numbers] <- lapply(parameters[numbers], round, digits = 2)
utils::write.csv(parameters, "inst/extdata/outbreak_parameters.csv", row.names = FALSE, na = "")
print(parameters[, c(
  "setting", "pathogen", "size_q25", "size_median", "size_q75", "size_max",
  "duration_q25", "duration_median", "duration_q75", "duration_size_slope"
)])
