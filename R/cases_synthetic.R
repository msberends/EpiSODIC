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

#' Take, and put back, the session's random stream
#'
#' `set.seed()` is global and permanent: a generator that calls it leaves
#' the session's random stream wherever its own last draw happened to
#' end, so every `sample()`, `rnorm()` or bootstrap the caller runs
#' afterwards is silently a continuation of ours. Reproducibility is the
#' reason to seed at all and is untouched by this - the seed is still set
#' exactly as before, and everything generated inside the call is
#' identical - but what the caller had going is handed back on the way
#' out, including on the error path.
#'
#' Snapshot before `set.seed()`, restore from `on.exit()`:
#'
#' ```
#' previous_seed <- episodic_seed_snapshot()
#' on.exit(episodic_seed_restore(previous_seed), add = TRUE)
#' set.seed(seed)
#' ```
#'
#' @param previous The value `episodic_seed_snapshot()` returned -
#'   `NULL` when no stream had been started at all, in which case
#'   restoring means removing the one this call left behind.
#' @return `episodic_seed_snapshot()` returns the stored seed or `NULL`;
#'   `episodic_seed_restore()` returns invisible `NULL`.
#' @keywords internal
#' @noRd
episodic_seed_snapshot <- function() {
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    get(".Random.seed", envir = globalenv(), inherits = FALSE)
  } else {
    NULL
  }
}

#' @keywords internal
#' @noRd
episodic_seed_restore <- function(previous) {
  if (is.null(previous)) {
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  } else {
    assign(".Random.seed", previous, envir = globalenv())
  }
  invisible(NULL)
}

#' The fictional region: who reports, and how much of the total they see
#'
#' `weight` is the share of baseline cases a place draws, before
#' seasonality: hospitals and the larger municipalities see more than a
#' nursing home does. It is also what keeps the baseline thin enough per
#' place that coincidence alone does not fire `same_place`: a baseline
#' any thicker produces hundreds of three-case clusters and buries the
#' outbreaks.
#' @keywords internal
#' @noRd
episodic_synthetic_institutions <- function() {
  hospitals <- data.frame(
    institution_key = sprintf("HOSP-%02d", 1:8),
    institution_display_name = paste("Hospital", LETTERS[1:8]),
    institution_type = "hospital",
    care_line = "second",
    municipality = NA_character_,
    n_beds = c(850, 620, 410, 380, 300, 260, 240, 200),
    # A ward per 35 beds or so: without it, the biggest hospital's cases
    # would pile onto the same ten wards as the smallest one's and start
    # tripping `same_place` by coincidence.
    n_wards = round(c(850, 620, 410, 380, 300, 260, 240, 200) / 35),
    weight = 60 * c(850, 620, 410, 380, 300, 260, 240, 200) / 3260,
    is_monitored = TRUE,
    stringsAsFactors = FALSE
  )
  ltc <- data.frame(
    institution_key = sprintf("LTC-%02d", 1:20),
    institution_display_name = paste("Care Home", 1:20),
    institution_type = "ltc_institution",
    care_line = "first",
    municipality = NA_character_,
    n_beds = sample(40:180, 20),
    n_wards = NA_integer_,
    weight = 10 / 20,
    is_monitored = FALSE,
    stringsAsFactors = FALSE
  )
  municipalities <- episodic_synthetic_municipalities()
  gp <- data.frame(
    institution_key = sprintf("GP-%02d", seq_along(municipalities)),
    institution_display_name = municipalities,
    institution_type = "gp_municipality",
    care_line = "first",
    municipality = municipalities,
    n_beds = NA_integer_,
    n_wards = NA_integer_,
    # A gentle spread rather than a true population one: the largest
    # municipality drawing a hundred times what the smallest does would
    # make that one municipality its own noise source.
    weight = 30 *
      rep(c(1.5, 1.0, 0.6), length.out = length(municipalities)) /
      (37.2 * length(municipalities) / 36),
    is_monitored = FALSE,
    stringsAsFactors = FALSE
  )
  rbind(hospitals, ltc, gp)
}

#' @keywords internal
#' @noRd
episodic_synthetic_municipalities <- function() {
  c(
    # Groningen
    "Groningen",
    "Eemsdelta",
    "Het Hogeland",
    "Westerkwartier",
    "Midden-Groningen",
    "Oldambt",
    "Veendam",
    "Stadskanaal",
    "Pekela",
    "Westerwolde",
    # Fryslan
    "Leeuwarden",
    "Smallingerland",
    "Heerenveen",
    "S\u00fadwest-Frysl\u00e2n",
    "De Fryske Marren",
    "Achtkarspelen",
    "Tytsjerksteradiel",
    "Noardeast-Frysl\u00e2n",
    "Dantumadiel",
    "Waadhoeke",
    "Harlingen",
    "Opsterland",
    "Weststellingwerf",
    "Ooststellingwerf",
    # Drenthe
    "Assen",
    "Emmen",
    "Hoogeveen",
    "Meppel",
    "Coevorden",
    "Borger-Odoorn",
    "Aa en Hunze",
    "Noordenveld",
    "Tynaarlo",
    "Westerveld",
    "De Wolden",
    "Midden-Drenthe"
  )
}

#' @keywords internal
#' @noRd
episodic_synthetic_wards <- function(n = NULL) {
  wards <- c(
    "Internal Medicine",
    "Surgery",
    "Pulmonology",
    "Geriatrics",
    "ICU",
    "Cardiology",
    "Neurology",
    "Oncology",
    "Urology",
    "Rehabilitation",
    "Orthopaedics",
    "ENT",
    "Gynaecology",
    "Paediatrics",
    "Neonatology",
    "Nephrology",
    "Gastroenterology",
    "Rheumatology",
    "Dermatology",
    "Haematology",
    "Vascular Surgery",
    "Neurosurgery",
    "Trauma Surgery",
    "Psychiatry",
    "Obstetrics"
  )
  if (is.null(n)) {
    return(wards)
  }
  wards[seq_len(min(n, length(wards)))]
}

#' @keywords internal
#' @noRd
episodic_synthetic_specialism <- function(ward) {
  lookup <- c(
    "Internal Medicine" = "Internal Medicine",
    "Surgery" = "Surgery",
    "Pulmonology" = "Pulmonology",
    "Geriatrics" = "Clinical Geriatrics",
    "ICU" = "Intensive Care",
    "Cardiology" = "Cardiology",
    "Neurology" = "Neurology",
    "Oncology" = "Internal Medicine",
    "Urology" = "Urology",
    "Rehabilitation" = "Rehabilitation Medicine",
    "Orthopaedics" = "Orthopaedics",
    "ENT" = "Ear, Nose and Throat",
    "Gynaecology" = "Gynaecology",
    "Paediatrics" = "Paediatrics",
    "Neonatology" = "Paediatrics",
    "Nephrology" = "Internal Medicine",
    "Gastroenterology" = "Gastroenterology and Hepatology",
    "Rheumatology" = "Rheumatology",
    "Dermatology" = "Dermatology",
    "Haematology" = "Internal Medicine",
    "Vascular Surgery" = "Surgery",
    "Neurosurgery" = "Neurosurgery",
    "Trauma Surgery" = "Surgery",
    "Psychiatry" = "Psychiatry",
    "Obstetrics" = "Obstetrics"
  )
  out <- unname(lookup[ward])
  out[is.na(ward)] <- NA_character_
  out
}

#' @keywords internal
#' @noRd
episodic_synthetic_pc_pool <- function() {
  c(
    paste0("9", sprintf("%03d", sample(0:999, 40))), # Groningen province
    paste0("8", sprintf("%03d", sample(0:999, 40))), # Fryslan
    paste0("7", sprintf("%03d", sample(100:999, 30)))
  ) # Drenthe
}

#' The synthetic regions a history can be generated for
#' @keywords internal
#' @noRd
episodic_synthetic_geographies <- function() {
  c("northern", "metropolitan")
}

#' Check a `geography` argument
#' @keywords internal
#' @noRd
episodic_synthetic_geography_name <- function(geography) {
  known <- episodic_synthetic_geographies()
  if (!is.character(geography) || length(geography) != 1 || is.na(geography) ||
    !geography %in% known) {
    stop(
      "`geography` must be one of ",
      paste0("\"", known, "\"", collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  geography
}

#' Who reports, and from which postcodes, in one synthetic region
#'
#' Two regions that differ in structure, so that a result measured in one
#' can be checked in the other rather than assumed to carry over.
#'
#' `"northern"` is modelled on the northern Netherlands: eight hospitals
#' of 200 to 850 beds, twenty long-term care institutions, 36
#' municipalities of broadly similar size, and postcodes spread over three
#' leading digits, so about thirty postcode areas.
#'
#' `"metropolitan"` is one city and its hinterland: three large hospitals
#' (more wards each, fewer hospitals), forty-five long-term care
#' institutions, twelve municipalities of which the city draws as many
#' first-line cases as the other eleven together, and postcodes under a
#' single leading digit, so about ten postcode areas, each larger.
#' @return A list of `institutions` and `pc_pool`.
#' @keywords internal
#' @noRd
episodic_synthetic_geography <- function(geography = "northern") {
  if (identical(geography, "northern")) {
    # In this order: the institutions draw from the random stream first.
    institutions <- episodic_synthetic_institutions()
    return(list(institutions = institutions, pc_pool = episodic_synthetic_pc_pool()))
  }
  beds <- c(1150, 820, 560)
  hospitals <- data.frame(
    institution_key = sprintf("HOSP-%02d", seq_along(beds)),
    institution_display_name = paste("Hospital", LETTERS[seq_along(beds)]),
    institution_type = "hospital",
    care_line = "second",
    municipality = NA_character_,
    n_beds = beds,
    # The ward names run out at 25, so the largest hospital has 25.
    n_wards = pmin(round(beds / 35), length(episodic_synthetic_wards())),
    weight = 60 * beds / sum(beds),
    is_monitored = TRUE,
    stringsAsFactors = FALSE
  )
  ltc <- data.frame(
    institution_key = sprintf("LTC-%02d", 1:45),
    institution_display_name = paste("Care home", 1:45),
    institution_type = "ltc_institution",
    care_line = "first",
    municipality = NA_character_,
    n_beds = sample(30:140, 45, replace = TRUE),
    n_wards = NA_integer_,
    weight = 10 / 45,
    is_monitored = FALSE,
    stringsAsFactors = FALSE
  )
  municipalities <- sprintf("Municipality %02d", 1:12)
  share <- c(11, rep(1, 11))
  gp <- data.frame(
    institution_key = sprintf("GP-%02d", seq_along(municipalities)),
    institution_display_name = municipalities,
    institution_type = "gp_municipality",
    care_line = "first",
    municipality = municipalities,
    n_beds = NA_integer_,
    n_wards = NA_integer_,
    weight = 30 * share / sum(share),
    is_monitored = FALSE,
    stringsAsFactors = FALSE
  )
  list(
    institutions = rbind(hospitals, ltc, gp),
    pc_pool = paste0("1", sprintf("%03d", sample(0:999, 110)))
  )
}

#' The endemic baseline: eight pathogens, each with its own season
#'
#' `mean_daily` is the region-wide baseline mean before seasonality, and
#' is deliberately modest: spread over a hundred-odd reporting places, it
#' leaves each one far below what the rule-based detectors trigger on, so
#' clusters come from the outbreaks simulated rather than from coincidence.
#' `phase_day` is the day-of-year of peak incidence.
#'
#' Two shapes of season (`shape`). A `"sinusoid"` rises and falls
#' gently all year, by `amplitude` around the mean: the shape of a
#' pathogen with a preference for one half of the year. An `"epidemic"`
#' is what influenza and RSV actually do - a short, sharp winter wave on
#' a low sporadic background - drawn as a von Mises bump of
#' `concentration` on a `background` share of the mean, with each
#' season's peak moved and scaled at random (`peak_shift_sd` days,
#' `peak_height_sdlog`) so that no two seasons are the same size or fall
#' in the same week. A sinusoid of any amplitude concentrates too little
#' of a year in its peak weeks to be a season in MEM's sense
#' (`episodic_mem_seasonality()`), so the respiratory viruses the Moving
#' Epidemic Method was built for are the epidemic ones here. Their
#' means are lower than a sinusoid's would be for the same reason the
#' others are modest: a wave packs a year into a few weeks, and at a
#' higher mean its peak alone trips `same_place` at wards, practices and
#' care homes by coincidence.
#'
#' `pathogen` values match
#' `inst/config/episodic_default_pathogen_config.csv` exactly, as raw lab-provided strings.
#' @keywords internal
#' @noRd
episodic_synthetic_pathogen_profiles <- function() {
  data.frame(
    pathogen = c(
      "Norovirus",
      "Influenza A",
      "Campylobacter",
      "Salmonella",
      "RSV",
      "Clostridioides difficile",
      "MRSA",
      "Giardia lamblia"
    ),
    mean_daily = c(0.47, 0.20, 0.38, 0.17, 0.20, 0.21, 0.07, 0.09),
    shape = c(
      "sinusoid", "epidemic", "sinusoid", "sinusoid",
      "epidemic", "sinusoid", "sinusoid", "sinusoid"
    ),
    amplitude = c(0.5, NA, 0.4, 0.3, NA, 0.1, 0.05, 0.1),
    concentration = c(NA, 3, NA, NA, 3, NA, NA, NA),
    background = c(NA, 0.08, NA, NA, 0.10, NA, NA, NA),
    peak_shift_sd = c(NA, 14, NA, NA, 10, NA, NA, NA),
    peak_height_sdlog = c(NA, 0.35, NA, NA, 0.25, NA, NA, NA),
    phase_day = c(15, 30, 200, 210, 350, 180, 180, 200), # ~mid-Jan, end Jan, mid-Jul etc.
    stringsAsFactors = FALSE
  )
}

#' The name of copy `j` of a pathogen
#' @keywords internal
#' @noRd
episodic_synthetic_copy_name <- function(pathogen, j) {
  paste0(pathogen, " #", j)
}

#' The expected daily count of one pathogen, before Poisson noise
#'
#' @param dates The days to generate, a `Date` vector.
#' @param profile One row of `episodic_synthetic_pathogen_profiles()`.
#' @return A numeric vector the length of `dates`, averaging
#'   `profile$mean_daily` over a year (an epidemic profile's random peak
#'   heights make any one year larger or smaller than that).
#' @keywords internal
#' @noRd
episodic_synthetic_seasonal_mean <- function(dates, profile, season = "unimodal") {
  if (identical(profile$shape, "sinusoid")) {
    doy <- as.integer(format(dates, "%j"))
    return(profile$mean_daily *
      (1 + profile$amplitude * cos(2 * pi * (doy - profile$phase_day) / 365.25)))
  }
  if (!identical(profile$shape, "epidemic")) {
    stop("Unknown synthetic season shape: ", profile$shape, call. = FALSE)
  }
  # One peak per year the window touches, plus one either side, so every
  # day lies within half a year of exactly one peak.
  years <- seq(
    as.integer(format(min(dates), "%Y")) - 1L,
    as.integer(format(max(dates), "%Y")) + 1L
  )
  peaks <- as.Date(sprintf("%d-01-01", years)) + (profile$phase_day - 1L) +
    round(stats::rnorm(length(years), sd = profile$peak_shift_sd))
  heights <- stats::rlnorm(
    length(years),
    meanlog = -profile$peak_height_sdlog^2 / 2,
    sdlog = profile$peak_height_sdlog
  )
  kappa <- profile$concentration
  # Normalised to a mean of one over a whole cycle: exp(kappa) / I0(kappa)
  # is the von Mises density at its peak relative to its mean.
  bump <- function(peak, height) {
    offset <- as.numeric(dates - peak)
    near <- abs(offset) <= 365.25 / 2
    out <- numeric(length(dates))
    out[near] <- height *
      exp(kappa * (cos(2 * pi * offset[near] / 365.25) - 1)) *
      exp(kappa) / besselI(kappa, 0)
    out
  }
  wave <- numeric(length(dates))
  for (i in seq_along(peaks)) {
    wave <- wave + bump(peaks[i], heights[i])
  }
  if (identical(season, "double")) {
    # A second wave eight weeks after each first one, at half its
    # height, with the year's total rescaled so the mean is unchanged.
    # No further random draws: the first waves are those of the unimodal
    # season of the same seed.
    for (i in seq_along(peaks)) {
      wave <- wave + bump(peaks[i] + 56, heights[i] / 2)
    }
    wave <- wave / 1.5
  }
  profile$mean_daily * (profile$background + (1 - profile$background) * wave)
}

#' One case row, however it was generated
#'
#' The background and the outbreaks are both made here, so they have the
#' same fourteen columns in the same order and bind as they are.
#'
#' @param patient_key,sample_date,pathogen,pc,sex,age Per-case values.
#' @param institution A data frame of institution rows, one per case (or a
#'   single row, recycled).
#' @param ward Ward per case, `NA` outside hospitals.
#' @return A data frame
#' @keywords internal
#' @noRd
episodic_synthetic_case_rows <- function(patient_key,
                                         sample_date,
                                         pathogen,
                                         institution,
                                         ward,
                                         pc,
                                         sex,
                                         age) {
  sample_date <- as.Date(sample_date)
  n <- length(sample_date)
  data.frame(
    patient_key = patient_key,
    sample_date = as.character(sample_date),
    receipt_date = as.character(
      sample_date +
        sample(0:3, n, replace = TRUE, prob = c(0.6, 0.25, 0.1, 0.05))
    ),
    pathogen = pathogen,
    care_line = institution$care_line,
    institution_key = institution$institution_key,
    institution_display_name = institution$institution_display_name,
    institution_type = institution$institution_type,
    municipality = institution$municipality,
    ward = ward,
    specialism = episodic_synthetic_specialism(ward),
    pc = pc,
    sex = sex,
    age = age,
    stringsAsFactors = FALSE
  )
}

#' The end of the last complete week
#'
#' Surveillance reads its own weeks: a partial current week is a real
#' phenomenon, but it is a poor thing to demonstrate a detector on, since
#' what the statistical detectors test is exactly one week - the run's
#' current one - and how much of it exists depends on which day you
#' happened to run the demo.
#'
#' @param today The date to work back from.
#' @return The `Date` of the most recent Sunday before `today`.
#' @keywords internal
#' @noRd
episodic_synthetic_week_end <- function(today = Sys.Date()) {
  today - as.integer(format(today, "%u"))
}

#' A ward for each case, from the wards its own hospital has
#'
#' Non-hospital rows get `NA`: long-term care, out-of-hours services and
#' general practice have no wards in the schema, and `same_place` watches
#' the institution for them instead.
#' @keywords internal
#' @noRd
episodic_synthetic_ward_draw <- function(institution) {
  n_wards <- institution$n_wards
  is_hospital <- institution$institution_type == "hospital" & !is.na(n_wards)
  ward <- rep(NA_character_, nrow(institution))
  if (!any(is_hospital)) {
    return(ward)
  }
  wards <- episodic_synthetic_wards()
  drawn <- ceiling(stats::runif(sum(is_hospital)) * n_wards[is_hospital])
  ward[is_hospital] <- wards[pmin(pmax(drawn, 1L), length(wards))]
  ward
}

#' The baseline's departures from a plain seasonal Poisson process
#'
#' The default baseline shares its structure with what the statistical
#' detectors model: Poisson counts around a smooth season that repeats
#' every year, which is close to what Farrington's quasi-Poisson model
#' and MEM's single-wave season assume. A result on it alone says how the
#' detectors do on data built the way they expect. Each option here
#' breaks one of those assumptions, so a study can measure what that
#' costs.
#'
#' @param options A named list, any of:
#'   \describe{
#'     \item{`overdispersion`}{`NULL` (the default) for Poisson counts, or
#'       the size parameter of a negative binomial with the same mean:
#'       the smaller, the more overdispersed (variance mean + mean^2 /
#'       size).}
#'     \item{`trend`}{Relative change in every pathogen's mean per year,
#'       0 (the default) for none: 0.1 is ten per cent more each year,
#'       compounded, as when testing grows.}
#'     \item{`holidays`}{`TRUE` to draw fewer cases over holidays, when
#'       fewer samples are taken: 40 per cent of the usual over
#'       24 December to 1 January, 80 per cent over the four summer
#'       weeks of ISO weeks 30 to 33. A stylised calendar, not any one
#'       country's. `FALSE` (the default) for none.}
#'     \item{`season`}{`"unimodal"` (the default), one winter wave a
#'       year for the epidemic-shaped pathogens; `"double"`, a second
#'       wave of half the height eight weeks after the first, which is
#'       not the single wave a season is in MEM's model.}
#'   }
#' @return The options, complete and checked.
#' @keywords internal
#' @noRd
episodic_synthetic_baseline_options <- function(options = list()) {
  defaults <- list(overdispersion = NULL, trend = 0, holidays = FALSE, season = "unimodal")
  if (is.null(options)) {
    options <- list()
  }
  if (!is.list(options) || (length(options) > 0 && is.null(names(options)))) {
    stop(
      "`baseline` must be a named list of baseline options (",
      paste(names(defaults), collapse = ", "),
      "), or an empty list for the default baseline.",
      call. = FALSE
    )
  }
  unknown <- setdiff(names(options), names(defaults))
  if (length(unknown) > 0) {
    stop(
      "`baseline` has no option called ",
      paste0("'", unknown, "'", collapse = ", "),
      ". Known options are ",
      paste(names(defaults), collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  out <- defaults
  for (key in names(options)) {
    out[key] <- list(options[[key]])
  }
  k <- out$overdispersion
  if (!is.null(k) && (!is.numeric(k) || length(k) != 1 || is.na(k) ||
    !is.finite(k) || k <= 0)) {
    stop(
      "`baseline$overdispersion` must be NULL (Poisson) or a single ",
      "positive negative binomial size.",
      call. = FALSE
    )
  }
  if (!is.numeric(out$trend) || length(out$trend) != 1 || is.na(out$trend) ||
    !is.finite(out$trend) || out$trend <= -1) {
    stop(
      "`baseline$trend` must be a single relative change per year, ",
      "above -1.",
      call. = FALSE
    )
  }
  if (!is.logical(out$holidays) || length(out$holidays) != 1 || is.na(out$holidays)) {
    stop("`baseline$holidays` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.character(out$season) || length(out$season) != 1 ||
    !out$season %in% c("unimodal", "double")) {
    stop("`baseline$season` must be \"unimodal\" or \"double\".", call. = FALSE)
  }
  out
}

#' What the baseline options multiply every pathogen's mean by, per day
#'
#' The trend is anchored to the first day generated, so a longer history
#' is a longer climb to the same final years rather than the same climb.
#' @param dates The days generated.
#' @param options From `episodic_synthetic_baseline_options()`.
#' @return A numeric vector the length of `dates`.
#' @keywords internal
#' @noRd
episodic_synthetic_baseline_multiplier <- function(dates, options) {
  multiplier <- rep(1, length(dates))
  if (length(dates) == 0) {
    return(multiplier)
  }
  if (options$trend != 0) {
    years <- as.numeric(dates - min(dates)) / 365.25
    multiplier <- multiplier * (1 + options$trend)^years
  }
  if (isTRUE(options$holidays)) {
    month_day <- format(dates, "%m-%d")
    christmas <- month_day >= "12-24" | month_day <= "01-01"
    week <- as.integer(format(dates, "%V"))
    summer <- week >= 30 & week <= 33
    multiplier[christmas] <- multiplier[christmas] * 0.4
    multiplier[summer] <- multiplier[summer] * 0.8
  }
  multiplier
}

#' The EpiSODIC Generator: The Outbreaks in Generated Cases
#'
#' [episodic_generator()] returns cases, one row each. This returns the
#' outbreaks among them, one row each: what a detection method should have
#' found.
#'
#' They are kept with the cases, so they are still there once the
#' `outbreak_id` column, which no detection method may see, has been
#' removed.
#'
#' @param cases A data frame from [episodic_generator()].
#' @return A data frame with one row per outbreak, none without outbreaks:
#'   \describe{
#'     \item{`outbreak_id`, `pathogen`}{As in the cases.}
#'     \item{`setting`}{`"hospital"`, `"ltc"` or `"community"`, or
#'       `"mixed"` with cases in more than one of them.}
#'     \item{`institution_key`, `ward`}{Where it was, `NA` when it was not
#'       confined to one.}
#'     \item{`first_day`, `peak_day`, `last_day`, `duration_days`}{When it
#'       was, by sample date.}
#'     \item{`n_patients`, `n_cases`}{Its patients, and those of them with
#'       a laboratory-confirmed result.}
#'     \item{`n_institutions`, `n_places`}{Over how many institutions, and
#'       places within them, it spread.}
#'     \item{`excess_catchment`, `excess_local`}{Its cases divided by the
#'       background cases expected over the same days, in the whole region
#'       and at its own places.}
#'   }
#' @seealso [episodic_generator()], [episodic_validate_detection()]
#' @examples
#' cases <- episodic_generator(n_rows = 500, n_outbreaks = 5, seed = 1)
#' episodic_generator_outbreaks(cases)
#' @export
episodic_generator_outbreaks <- function(cases) {
  outbreaks <- episodic_synthetic_ground_truth(cases)$outbreaks
  outbreaks[c(
    "outbreak_id", "pathogen", "setting", "institution_key", "ward",
    "first_day", "peak_day", "last_day", "duration_days",
    "n_patients", "n_cases", "n_institutions", "n_places",
    "excess_catchment", "excess_local"
  )]
}

#' The outbreaks in generated cases, and the cases that belong to them
#'
#' What detection is measured against. Kept as an attribute of the data.
#' @param cases A data frame from `episodic_generator()`.
#' @return A list of two data frames, with zero rows when nothing was
#'   injected: `outbreaks`, one row each, and `cases`, the `outbreak_id` and
#'   `source_key` of each injected case, the key by which it is found in
#'   `episodic_case` once a run has loaded it.
#' @keywords internal
#' @noRd
episodic_synthetic_ground_truth <- function(cases) {
  truth <- attr(cases, "episodic_ground_truth", exact = TRUE)
  if (is.null(truth)) {
    stop(
      "This data carries no ground truth. It has to come from ",
      "episodic_generator(), and the attribute has to survive ",
      "whatever happened to it since - subsetting rows keeps it, but ",
      "selecting columns, dplyr verbs and most round trips through a file ",
      "do not.",
      call. = FALSE
    )
  }
  truth
}

#' Describe the injected outbreaks present in a generated case set
#'
#' Built from the cases in the data, never from what was drawn for the
#' outbreak, so an outbreak of which not every patient was confirmed is
#' described by the part that is actually there.
#' @param cases The assembled case data, still carrying its
#'   `outbreak_id` column and with `source_key` already assigned.
#' @param daily_mean,dates,institutions As in
#'   `episodic_synthetic_truth_excess()`.
#' @return The list `episodic_synthetic_ground_truth()` returns.
#' @keywords internal
#' @noRd
episodic_synthetic_truth <- function(cases,
                                     daily_mean = NULL,
                                     dates = NULL,
                                     institutions = NULL) {
  injected <- cases[!is.na(cases$outbreak_id), , drop = FALSE]
  rows <- lapply(sort(unique(injected$outbreak_id)), function(id) {
    part <- injected[injected$outbreak_id == id, , drop = FALSE]
    if (length(unique(part$pathogen)) != 1) {
      stop(
        "Injected outbreak '",
        id,
        "' spans more than one pathogen (",
        paste(sort(unique(part$pathogen)), collapse = ", "),
        "), which no generator here is meant to produce.",
        call. = FALSE
      )
    }
    days <- as.Date(part$sample_date)
    per_day <- table(days)
    excess <- episodic_synthetic_truth_excess(part, daily_mean, dates, institutions)
    data.frame(
      outbreak_id = id,
      label = "Generated outbreak",
      pathogen = part$pathogen[1],
      institution_key = episodic_synthetic_truth_single(part$institution_key),
      ward = episodic_synthetic_truth_single(part$ward),
      first_day = min(days),
      peak_day = as.Date(names(per_day)[which.max(per_day)]),
      last_day = max(days),
      n_cases = nrow(part),
      expected_channel = NA_character_,
      expected_level = NA_character_,
      design = "generated",
      functional_check = FALSE,
      setting = episodic_synthetic_truth_setting(part$institution_type),
      n_places = length(unique(paste(
        part$institution_key,
        ifelse(is.na(part$ward), "", part$ward),
        sep = "\r"
      ))),
      n_institutions = length(unique(part$institution_key)),
      duration_days = as.numeric(max(days) - min(days)) + 1,
      excess_catchment = excess[["catchment"]],
      excess_local = excess[["local"]],
      stringsAsFactors = FALSE
    )
  })
  outbreaks <- if (length(rows) == 0) {
    episodic_synthetic_truth_empty()
  } else {
    do.call(rbind, rows)
  }
  rownames(outbreaks) <- NULL
  list(
    outbreaks = outbreaks,
    cases = data.frame(
      outbreak_id = injected$outbreak_id,
      source_key = injected$source_key,
      stringsAsFactors = FALSE,
      row.names = NULL
    )
  )
}

#' The one value a column holds, or `NA` when it holds several
#'
#' An outbreak confined to one ward has a ward; one that reached several
#' has none. `NA` there says "this
#' outbreak was not at one place", which is a different statement from
#' any particular place, and the difference matters to anything matching
#' clusters against it.
#' @keywords internal
#' @noRd
episodic_synthetic_truth_single <- function(x) {
  values <- unique(x)
  if (length(values) == 1) as.character(values) else NA_character_
}

#' A zero-row ground-truth table with the columns a full one has
#'
#' Returned when nothing was injected. Nothing injected is a real state -
#' it is what a negative control is - so it gets an empty table of the
#' right shape rather than `NULL`, and every caller can bind and subset
#' it without a special case.
#' @keywords internal
#' @noRd
episodic_synthetic_truth_empty <- function() {
  data.frame(
    outbreak_id = character(0),
    label = character(0),
    pathogen = character(0),
    institution_key = character(0),
    ward = character(0),
    first_day = as.Date(character(0)),
    peak_day = as.Date(character(0)),
    last_day = as.Date(character(0)),
    n_cases = integer(0),
    expected_channel = character(0),
    expected_level = character(0),
    design = character(0),
    functional_check = logical(0),
    setting = character(0),
    n_places = integer(0),
    n_institutions = integer(0),
    duration_days = numeric(0),
    excess_catchment = numeric(0),
    excess_local = numeric(0),
    stringsAsFactors = FALSE
  )
}

#' Where an outbreak happened, as one word
#' @param type The `institution_type` of each of its cases.
#' @return `"hospital"`, `"ltc"`, `"community"`, or `"mixed"` for an
#'   outbreak spanning more than one kind of place.
#' @keywords internal
#' @noRd
episodic_synthetic_truth_setting <- function(type) {
  mapped <- unique(c(
    hospital = "hospital",
    ltc_institution = "ltc",
    gp_municipality = "community"
  )[type])
  if (length(mapped) == 1 && !is.na(mapped)) mapped else "mixed"
}

#' An outbreak's size relative to the baseline it stands on
#'
#' Two ratios of the outbreak's cases to the endemic cases expected over
#' the same days: across the whole catchment, which is what a
#' region-level statistical detector compares against, and at the
#' outbreak's own places, which is what a local rule sees. Expected
#' counts are the means the baseline was drawn around, not a count of the
#' cases it happened to draw.
#'
#' @param part The outbreak's cases.
#' @param daily_mean,dates The baseline's means per day per pathogen, and
#'   the days they are for.
#' @param institutions The region's institutions, for each place's share
#'   of the baseline: an institution's share of the weights, divided over
#'   its wards for a ward.
#' @return A list of `catchment` and `local`. Both `NA` for a pathogen
#'   with no endemic baseline, or when the means were not supplied: an
#'   outbreak of an organism that is never otherwise seen has no excess
#'   over anything, which is not an excess of zero or of infinity.
#' @keywords internal
#' @noRd
episodic_synthetic_truth_excess <- function(part, daily_mean, dates, institutions) {
  none <- list(catchment = NA_real_, local = NA_real_)
  mean_daily <- if (is.null(daily_mean)) NULL else daily_mean[[part$pathogen[1]]]
  if (is.null(mean_daily) || is.null(dates) || is.null(institutions)) {
    return(none)
  }
  days <- as.Date(part$sample_date)
  span <- seq(min(days), max(days), by = "day")
  expected <- sum(mean_daily[match(span, dates)], na.rm = TRUE)
  if (!is.finite(expected) || expected <= 0) {
    return(none)
  }
  share <- institutions$weight / sum(institutions$weight)
  names(share) <- institutions$institution_key
  n_wards <- institutions$n_wards
  names(n_wards) <- institutions$institution_key
  where <- unique(data.frame(
    institution_key = part$institution_key,
    ward = part$ward,
    stringsAsFactors = FALSE
  ))
  place_share <- share[where$institution_key] /
    ifelse(is.na(where$ward), 1, n_wards[where$institution_key])
  local_expected <- expected * sum(place_share)
  list(
    catchment = nrow(part) / expected,
    local = if (is.finite(local_expected) && local_expected > 0) {
      nrow(part) / local_expected
    } else {
      NA_real_
    }
  )
}

#' Every place the region has, one row each
#'
#' What `same_place` treats as a place: a ward inside a hospital, the
#' institution itself everywhere else.
#' @keywords internal
#' @noRd
episodic_synthetic_places <- function(institutions) {
  hospitals <- institutions[institutions$institution_type == "hospital", ]
  per_hospital <- lapply(seq_len(nrow(hospitals)), function(i) {
    wards <- episodic_synthetic_wards(hospitals$n_wards[i])
    place <- hospitals[rep(i, length(wards)), ]
    place$ward <- wards
    place
  })
  others <- institutions[institutions$institution_type != "hospital", ]
  others$ward <- NA_character_
  rbind(do.call(rbind, per_hospital), others)
}

#' The provinces of a synthetic region: which municipalities, which
#' postcodes
#'
#' The northern region's municipalities are listed by province
#' (Groningen, Fryslan, Drenthe) and its postcodes start with 9, 8 and 7
#' in the same order. Any other region is one province holding every
#' municipality and postcode.
#' @param institutions,pc_pool The region.
#' @return A list of provinces, each a list of `municipalities`
#'   (institution keys of general practices) and `pc` (postcodes).
#' @keywords internal
#' @noRd
episodic_synthetic_provinces <- function(institutions, pc_pool) {
  gp <- institutions[institutions$institution_type == "gp_municipality", , drop = FALSE]
  northern <- episodic_synthetic_municipalities()
  if (nrow(gp) == length(northern) && identical(gp$municipality, northern)) {
    groups <- list(
      list(index = 1:10, first = "9"),
      list(index = 11:24, first = "8"),
      list(index = 25:36, first = "7")
    )
    provinces <- lapply(groups, function(g) {
      list(
        municipalities = gp$institution_key[g$index],
        pc = pc_pool[substr(pc_pool, 1, 1) == g$first]
      )
    })
  } else {
    provinces <- list(list(municipalities = gp$institution_key, pc = pc_pool))
  }
  if (any(vapply(provinces, function(p) length(p$municipalities) == 0 || length(p$pc) == 0, logical(1)))) {
    stop("A province of the synthetic region has no municipality or no postcode.", call. = FALSE)
  }
  provinces
}

#' Where each case of one generated outbreak happens
#'
#' Follows how outbreaks are reported to spread, by transmission route and
#' size; no part of it encodes a detector's trigger condition. The full
#' references are at `episodic_generator()`, the element-by-element
#' table in `vignette("detection-validation")`, and what was extracted
#' from each source in `data-raw/validation/outbreak_realism_literature.md`.
#'
#' \describe{
#'   \item{Hospital or long-term care}{One institution, drawn by weight.
#'     In a hospital the outbreak begins on one ward and reaches
#'     `1 + Poisson((cases - 1) / 8)` wards of that hospital in all (at
#'     most 19), so a small outbreak stays on one ward and a large one
#'     spans several. With probability `min(0.5, (cases - 1) / 50)` a
#'     patient transfer carries it to one other institution, a hospital or
#'     a care home with equal chance, which receives 10 to 35 per cent of
#'     its cases (at least one) on one ward. One institution: Woudt 2023,
#'     Harris 2014, Calderwood 2022, ARHAI Scotland 2025. Wards: Huang
#'     2010, Sundermann 2019 and 2022, Merrick 2024, Engelen 2026.
#'     Transfer: Engelen 2026, Weterings 2015, Snitkin 2017, Wan 2026.}
#'   \item{Community}{A point source. In 80 per cent of outbreaks local: a
#'     home municipality drawn by weight, and
#'     `1 + Poisson((cases - 1) / 6)` municipalities in all (at most 20)
#'     from the same province, the patients living in that province. In 20
#'     per cent dispersed, as a contaminated product or a foodborne
#'     cluster found by typing is: municipalities and patients from
#'     anywhere in the region. Local: UKHSA and ECDC Legionella
#'     definitions, Friesema 2024. Dispersed: Rounds 2020, Pijnacker 2022,
#'     Mook 2018, ARHAI Scotland 2025.}
#'   \item{Residence}{A care home's residents live at its own postcode;
#'     hospital patients anywhere in the region, which is the hospital's
#'     catchment.}
#' }
#'
#' The ward and transfer rates and the share of dispersed community
#' outbreaks are modelling choices: no source found quantifies them as
#' distributions. They follow what the sources report qualitatively.
#'
#' @param places `episodic_synthetic_places()`.
#' @param provinces `episodic_synthetic_provinces()`.
#' @param pc_pool The region's postcodes.
#' @param setting `"hospital"`, `"ltc"` or `"community"`.
#' @param n_cases The outbreak's size.
#' @return `n_cases` rows of `places`, each with the case's `pc`.
#' @keywords internal
#' @noRd
episodic_synthetic_generated_spread <- function(places, provinces, pc_pool, setting, n_cases) {
  draw_one <- function(pool) pool[sample.int(length(pool), 1)]
  draw_weighted <- function(rows) rows[sample.int(length(rows), 1, prob = places$weight[rows])]
  institution_rows <- function(type) which(places$institution_type == type & !duplicated(places$institution_key))
  wards_of <- function(key) which(places$institution_key == key)

  if (identical(setting, "community")) {
    gp_rows <- institution_rows("gp_municipality")
    dispersed <- stats::runif(1) < 0.2
    n_places <- min(n_cases, 20L, 1L + stats::rpois(1, (n_cases - 1) / 6))
    if (dispersed) {
      pool <- gp_rows
      pc <- pc_pool
    } else {
      home <- draw_weighted(gp_rows)
      province <- provinces[[which(vapply(
        provinces, function(p) places$institution_key[home] %in% p$municipalities, logical(1)
      ))]]
      pool <- gp_rows[places$institution_key[gp_rows] %in% province$municipalities]
      pc <- province$pc
    }
    take <- min(n_places, length(pool))
    chosen <- pool[sample.int(length(pool), take, prob = places$weight[pool])]
    assigned <- c(seq_len(take), sample.int(take, n_cases - take, replace = TRUE))
    at <- places[chosen[assigned], , drop = FALSE]
    at$pc <- pc[sample.int(length(pc), n_cases, replace = TRUE)]
    return(at)
  }

  type <- if (identical(setting, "hospital")) "hospital" else "ltc_institution"
  home_row <- draw_weighted(institution_rows(type))
  home <- places$institution_key[home_row]
  spill <- stats::runif(1) < min(0.5, (n_cases - 1) / 50)
  n_spill <- if (spill) max(1L, round(n_cases * stats::runif(1, 0.10, 0.35))) else 0L
  n_home <- n_cases - n_spill
  if (identical(type, "hospital")) {
    own <- wards_of(home)
    n_wards <- min(n_home, length(own), 19L, 1L + stats::rpois(1, (n_home - 1) / 8))
    used <- own[sample.int(length(own), n_wards)]
    assigned <- c(seq_len(n_wards), sample.int(n_wards, n_home - n_wards, replace = TRUE))
    at <- places[used[assigned], , drop = FALSE]
  } else {
    at <- places[rep(home_row, n_home), , drop = FALSE]
  }
  if (n_spill > 0) {
    target_type <- if (stats::runif(1) < 0.5) "hospital" else "ltc_institution"
    targets <- institution_rows(target_type)
    targets <- targets[places$institution_key[targets] != home]
    target <- places$institution_key[draw_weighted(targets)]
    ward <- wards_of(target)
    ward <- ward[sample.int(length(ward), 1)]
    at <- rbind(at, places[rep(ward, n_spill), , drop = FALSE])
  }
  is_ltc <- at$institution_type == "ltc_institution"
  at$pc <- pc_pool[sample.int(length(pc_pool), n_cases, replace = TRUE)]
  at$pc[is_ltc] <- episodic_synthetic_ltc_pc(at$institution_key[is_ltc], places, pc_pool)
  at
}

#' The postcode a care home's residents live at
#'
#' One per care home, fixed by its position in the region, not drawn.
#' @param key Institution keys of care homes.
#' @param places `episodic_synthetic_places()`.
#' @param pc_pool The region's postcodes.
#' @return A postcode per key.
#' @keywords internal
#' @noRd
episodic_synthetic_ltc_pc <- function(key, places, pc_pool) {
  ltc_keys <- unique(places$institution_key[places$institution_type == "ltc_institution"])
  pc_pool[(match(key, ltc_keys) - 1L) %% length(pc_pool) + 1L]
}
