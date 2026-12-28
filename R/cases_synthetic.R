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

#' Generate Synthetic Outbreak Data
#'
#' Produces several years of laboratory surveillance data for a fictional
#' northern-Netherlands region - eight hospitals, twenty long-term care
#' institutions and the region's municipalities - and injects six
#' outbreaks for the detectors to find. This is the generator of the
#' validation study (`vignette("detection-validation")`), kept for it and
#' the package's test suite. For synthetic data otherwise, use
#' [episodic_simulate_cases()], whose outbreaks are sized, timed and
#' spread after published outbreak studies; [episodic_demo()] does.
#'
#' @section What it puts in:
#'
#' A seasonal Poisson baseline for eight endemic pathogens, deliberately
#' thin per place: a demo whose baseline keeps tripping the rule-based
#' detectors by coincidence buries the outbreaks it is meant to
#' demonstrate. Influenza A and RSV come in short winter waves of varying
#' size and timing, as they do in life, so the Moving Epidemic Method has
#' seasons to fit its thresholds and intensity bands to; the others rise
#' and fall gently through the year. Patients recur - roughly one case in six is a repeat
#' positive from a patient already in the data - so deduplication and
#' episode grouping have something to do.
#'
#' On top of that, six outbreaks, sized from a single case to a regional
#' wave, each shaped for a different detector:
#'
#' \tabular{lll}{
#'   \strong{Outbreak} \tab \strong{Shape} \tab \strong{Found by} \cr
#'   Invasive meningococcal disease \tab one case \tab `rare_trigger` \cr
#'   Ward cluster \tab 3 cases, one ward, 12 days \tab `same_place` \cr
#'   Nursing home outbreak \tab 8 cases, one institution, 9 days \tab `same_place` \cr
#'   Point source \tab 14 cases, one ward, days apart \tab `same_place` \cr
#'   Propagated \tab 15 cases, four generations, 90 days \tab `same_place`, Rt \cr
#'   Regional wave \tab 144 cases, diffuse, 6 rising weeks \tab Farrington, MEM \cr
#' }
#'
#' The regional wave is deliberately spread one case to a place: no
#' institution sees enough of it for a rule-based detector to notice, and
#' only the statistical baseline comparison finds it. That contrast - a
#' diffuse signal no amount of local vigilance would catch - is half the
#' reason the statistical detectors exist.
#'
#' Outbreaks are anchored to `end_date` and clipped to the window you ask
#' for, so a short window returns a partial one rather than cases outside
#' the range you asked for.
#'
#' @section What it shares with what the detectors assume:
#'
#' Stated, because a detector measured on data built the way it expects
#' measures partly that. The default baseline draws Poisson counts around
#' a season that repeats smoothly from year to year, which is close to
#' Farrington's quasi-Poisson comparison with the same weeks of earlier
#' years, and gives the epidemic-shaped pathogens one winter wave a year,
#' which is the single epidemic per season the Moving Epidemic Method
#' fits. Its places are independent of one another and report every case
#' at once. The six reference outbreaks were each written for one
#' detector, as the table above says.
#'
#' `baseline` breaks those assumptions one at a time (overdispersed
#' counts, a trend, holiday dips, a second winter wave), reporting delay
#' is simulated by [episodic_validate_detection()], and
#' `generated_outbreaks` draws outbreaks from a model that knows no
#' detector, with sizes and spreads running from well below every rule's
#' threshold to well above it.
#'
#' @section What was injected, as data:
#'
#' The result carries its own ground truth: which outbreaks were injected,
#' where and when each of them ran, and exactly which cases belong to
#' which. Read it with [episodic_synthetic_ground_truth()]. Injected cases
#' also carry a `PT-OUTBREAK-*` patient key, but that is a convenience for
#' a human reading a line list and not an interface: anything measuring
#' detection against what was injected takes the ground truth, never a
#' pattern match on a key.
#'
#' @section The evidence behind generated outbreaks:
#'
#' Where a generated outbreak happens and how far it spreads follows
#' published outbreak reports (see References): a healthcare-associated
#' outbreak stays at one institution, as registries and surveillance
#' systems report them, begins on one ward and spans more wards as it
#' grows, as genomic surveillance in hospitals finds, and reaches another
#' institution only by patient transfer, which grows likelier with size;
#' a community outbreak is a point source in one area, or, in one of five,
#' dispersed over the region, as laboratory-confirmed clusters found by
#' typing are. The rates of that spread are modelling choices, because no
#' source gives them as a distribution; size and duration are drawn to run
#' past every detector's threshold, not from a reported distribution.
#' `vignette("detection-validation")` gives each element of the model
#' against its sources, and where the model and the sources differ.
#'
#' @references
#' ARHAI Scotland. Annual Report 2024, chapter Incidents and outbreaks.
#' NHS National Services Scotland; 2025.
#'
#' Calderwood LE, Wikswo ME, Mattison CP, et al. Norovirus outbreaks in
#' long-term care facilities in the United States, 2009-2018: a decade of
#' surveillance. Clin Infect Dis 2022;74(1):113-9.
#' \doi{10.1093/cid/ciab808}
#'
#' European Centre for Disease Prevention and Control. Legionnaires'
#' disease outbreak investigation toolbox. ECDC. \url{https://legionnaires.ecdc.europa.eu/}
#'
#' European Food Safety Authority, European Centre for Disease Prevention
#' and Control. The European Union One Health 2024 Zoonoses Report. EFSA J
#' 2025;23(12):e9759. \doi{10.2903/j.efsa.2025.9759}
#'
#' Engelen DLHH, Murk JL, Weterings VATC, et al. Regional VRE surveillance
#' using routine centralised, multicentre whole genome sequencing. PLoS One
#' 2026;21(6):e0334734. \doi{10.1371/journal.pone.0334734}
#'
#' Friesema IHM, et al. Registratie voedselgerelateerde uitbraken in
#' Nederland, 2023. RIVM-rapport 2024-0098. Bilthoven: RIVM; 2024.
#'
#' Harris JP, Adams NL, Lopman BA, Allen DJ, Adak GK. The development of
#' web-based surveillance provides new insights into the burden of
#' norovirus outbreaks in hospitals in England. Epidemiol Infect
#' 2014;142(8):1590-8. \doi{10.1017/S0950268813002896}
#'
#' Huang SS, Yokoe DS, Stelling J, et al. Automated detection of
#' infectious disease outbreaks in hospitals: a retrospective cohort study.
#' PLoS Med 2010;7(2):e1000238. \doi{10.1371/journal.pmed.1000238}
#'
#' Hurford A, Lin AL, Wu J. Determinants of the final size and case rate
#' of nosocomial outbreaks. PLoS One 2015;10(9):e0138216.
#' \doi{10.1371/journal.pone.0138216}
#'
#' Merrick R, McKerr C, Song J, et al. Transferring inpatients between
#' wards drives large nosocomial COVID-19 outbreaks, Wales, 2020-22: a
#' matched case-control study using routine and enhanced surveillance
#' data. J Hosp Infect 2024;145:1-10.
#' \doi{10.1016/j.jhin.2023.11.014}
#'
#' Mook P, Gardiner D, Verlander NQ, et al. Operational burden of implementing Salmonella
#' Enteritidis and Typhimurium cluster detection using whole genome
#' sequencing surveillance data in England: a retrospective assessment.
#' Epidemiol Infect 2018;146(11):1452-60.
#' \doi{10.1017/S0950268818001589}
#'
#' Pijnacker R, van den Beld M, van der Zwaluw K, et al. Comparing multiple locus variable-number tandem
#' repeat analyses with whole-genome sequencing as typing method for
#' Salmonella Enteritidis surveillance in the Netherlands, January 2019 to
#' March 2020. Microbiol Spectr 2022;10(5):e0137522.
#' \doi{10.1128/spectrum.01375-22}
#'
#' Rounds JM, Taylor AJ, Eikmeier D, et al. Prospective Salmonella Enteritidis surveillance and
#' outbreak detection using whole genome sequencing, Minnesota 2015-2017.
#' Epidemiol Infect 2020;148:e254. \doi{10.1017/S0950268820001272}
#'
#' Snitkin ES, Won S, Pirani A, et al. Integrated genomic and interfacility patient-transfer
#' data reveal the transmission pathways of multidrug-resistant Klebsiella
#' pneumoniae in a regional outbreak. Sci Transl Med 2017;9(417):eaan0093.
#' \doi{10.1126/scitranslmed.aan0093}
#'
#' Sundermann AJ, Miller JK, Marsh JW, et al. Automated data mining of the
#' electronic health record for investigation of healthcare-associated
#' outbreaks. Infect Control Hosp Epidemiol 2019;40(3):314-9.
#' \doi{10.1017/ice.2018.343}
#'
#' Sundermann AJ, Chen J, Kumar P, et al. Whole-genome sequencing
#' surveillance and machine learning of the electronic health record for
#' enhanced healthcare outbreak detection. Clin Infect Dis
#' 2022;75(3):476-82. \doi{10.1093/cid/ciab946}
#'
#' UK Health Security Agency. Legionnaires' disease: case definitions.
#' UKHSA. \url{https://www.gov.uk/government/publications/legionnaires-disease-clinical-case-definitions/legionnaires-disease-case-definitions}
#'
#' Wan T, McNamara S, Brennan B, Pirani A, et al. Genomic inference of
#' sites of transmission during regional spread of blaNDM Klebsiella
#' pneumoniae in Michigan. Nat Commun 2026;17:4154.
#' \doi{10.1038/s41467-026-70839-9}
#'
#' Weterings V, Zhou K, Rossen JW, et al. An outbreak of colistin-resistant
#' Klebsiella pneumoniae carbapenemase-producing Klebsiella pneumoniae in
#' the Netherlands (July to December 2013), with inter-institutional
#' spread. Eur J Clin Microbiol Infect Dis 2015;34(8):1647-55.
#' \doi{10.1007/s10096-015-2401-2}
#'
#' Woudt SHS, Schoffelen AF, Frakking FNJ, et al. Description of a
#' nationwide structure for monitoring nosocomial outbreaks of (highly
#' resistant) microorganisms in the Netherlands: characteristics of
#' outbreaks in 2012-2021. Antimicrob Resist Infect Control 2023;12:143.
#' \doi{10.1186/s13756-023-01350-9}
#'
#' @param end_date Last sample date to generate. Defaults to today, so a
#'   demo built from this always shows current surveillance rather than
#'   whatever year the package was released in.
#' @param start_date First sample date to generate. Defaults to five years
#'   before `end_date` - Farrington needs four of them before it will
#'   compare anything against anything.
#' @param seed RNG seed, for reproducible demo data.
#' @param outbreaks Which outbreaks to inject: `TRUE` for all six (the
#'   default), `FALSE` for none, or a character vector of outbreak
#'   identifiers (`"RARE"`, `"WARD"`, `"LTC"`, `"PS"`, `"PROP"`,
#'   `"WAVE"`). A history with none injected is what a negative control
#'   needs: every alarm raised on it is a false one, which is the only
#'   clean way to measure an alarm rate. Each outbreak draws from the
#'   random stream whether or not it is kept, so a given seed always
#'   produces the same cases for a given outbreak regardless of which
#'   others were asked for.
#' @param outbreak_offsets Days to move outbreaks further back from
#'   `end_date`. All six are anchored to `end_date`, so by default they
#'   sit in the last few months of whatever window is generated - fine
#'   for a demo, wrong for a prospective evaluation, which needs them
#'   dispersed across the window instead. Either a single number applied
#'   to all of them, or a named vector giving days per outbreak
#'   identifier (any not named stays at 0). `NULL`, the default, leaves
#'   every outbreak anchored to `end_date`.
#' @param pathogen_copies How many independent copies of the eight
#'   endemic pathogens to generate, `1` for the eight alone. Copy `j` of a
#'   pathogen is named `"<pathogen> #j"` and drawn with the same seasonal
#'   profile, but independently, and no outbreak is seeded in it. This is
#'   for measuring how the false-alarm burden grows as an instance watches
#'   more pathogens: the cases of the first copy, and the outbreaks, are
#'   identical whatever the number of copies.
#' @param generated_outbreaks How many outbreaks to draw from a generative
#'   model that encodes no detector's trigger condition, on top of any of
#'   the six reference outbreaks: 2 to 60 cases, over 3 to 84 days, in a
#'   hospital, a long-term care facility or the community, of a pathogen
#'   that causes outbreaks in that setting, spread over wards,
#'   institutions and municipalities as published outbreaks spread (see
#'   the section on the evidence below). Their identifiers are `"G001"`, `"G002"` and so on,
#'   and the ground truth describes each by its size, duration, spread and
#'   excess over its baseline, so detection can be measured along each of
#'   those. Drawn from a random stream of their own, so for one seed the
#'   first `k` of them are the same whatever is asked for beyond them and
#'   whatever the baseline options. 0 (the default) for none.
#' @param generated_window The first and last day a generated outbreak may
#'   begin on, as two dates inside the window generated. `NULL` (the
#'   default) is the last half year less its final fortnight.
#' @param baseline Departures from the plain seasonal Poisson baseline, as
#'   a named list: `overdispersion` (a negative binomial size, `NULL` for
#'   Poisson), `trend` (relative change per year), `holidays` (fewer cases
#'   over a stylised Christmas and summer) and `season` (`"unimodal"`, or
#'   `"double"` for a second winter wave). The default, an empty list, is
#'   the baseline described above.
#' @param geography The synthetic region: `"northern"` (the default),
#'   modelled on the northern Netherlands, or `"metropolitan"`, one city
#'   and its hinterland with three large hospitals, forty-five long-term
#'   care institutions, twelve municipalities dominated by one, and about
#'   ten postcode areas instead of thirty.
#' @return A data frame satisfying [episodic_check_cases()], carrying the
#'   ground truth of what was injected as an attribute - see
#'   [episodic_synthetic_ground_truth()].
#' @seealso [episodic_simulate_cases()] for cases with outbreaks as
#'   surveillance reports them, in one data frame,
#'   [episodic_synthetic_ground_truth()] for what was injected,
#'   [episodic_check_cases()] to see what the requirements make of it,
#'   and [episodic_synthetic_cases_calibration()] for many more clusters
#'   than a demo wants, to tune a configuration against.
#' @examples
#' cases <- episodic_synthetic_cases(
#'   start_date = as.Date("2025-01-01"), end_date = as.Date("2025-03-31")
#' )
#' nrow(cases)
#' head(cases)
#' @export
episodic_synthetic_cases <- function(start_date = end_date - 5 * 365,
                                     end_date = Sys.Date(),
                                     seed = 1,
                                     outbreaks = TRUE,
                                     outbreak_offsets = NULL,
                                     pathogen_copies = 1L,
                                     generated_outbreaks = 0L,
                                     generated_window = NULL,
                                     baseline = list(),
                                     geography = "northern") {
  if (!is.numeric(pathogen_copies) || length(pathogen_copies) != 1 ||
    is.na(pathogen_copies) || pathogen_copies < 1 ||
    pathogen_copies != round(pathogen_copies)) {
    stop("`pathogen_copies` must be a single whole number of at least 1.", call. = FALSE)
  }
  if (!is.numeric(generated_outbreaks) || length(generated_outbreaks) != 1 ||
    is.na(generated_outbreaks) || generated_outbreaks < 0 ||
    generated_outbreaks != round(generated_outbreaks)) {
    stop("`generated_outbreaks` must be a single whole number, 0 or more.", call. = FALSE)
  }
  baseline <- episodic_synthetic_baseline_options(baseline)
  geography <- episodic_synthetic_geography_name(geography)
  generated_window <- episodic_synthetic_generated_window(
    generated_window,
    start_date,
    end_date
  )
  previous_seed <- episodic_seed_snapshot()
  on.exit(episodic_seed_restore(previous_seed), add = TRUE)
  set.seed(seed)

  region <- episodic_synthetic_geography(geography)
  institutions <- region$institutions
  pc_pool <- region$pc_pool
  pathogens <- episodic_synthetic_pathogen_profiles()

  dates <- seq(start_date, end_date, by = "day")

  endemic <- episodic_synthetic_baseline_cases(
    dates,
    institutions,
    pc_pool,
    pathogens,
    options = baseline
  )
  daily_mean <- attr(endemic, "daily_mean", exact = TRUE)
  attr(endemic, "daily_mean") <- NULL
  # rep(), not a bare NA: assigning a length-1 value to a zero-row data
  # frame is an error, and a window short enough to draw no baseline case
  # at all is a real thing to ask for.
  endemic$outbreak_id <- rep(NA_character_, nrow(endemic))
  injected <- episodic_synthetic_outbreaks(
    institutions,
    pc_pool,
    start_date,
    end_date,
    which = outbreaks,
    offsets = outbreak_offsets
  )

  cases <- rbind(endemic, injected)
  # Drawn after everything else, so the first copy and the outbreaks are
  # the same cases whatever the number of copies.
  if (pathogen_copies > 1) {
    copies <- episodic_synthetic_baseline_cases(
      dates,
      institutions,
      pc_pool,
      episodic_synthetic_pathogen_copies(pathogens, pathogen_copies),
      options = baseline
    )
    attr(copies, "daily_mean") <- NULL
    copies$outbreak_id <- rep(NA_character_, nrow(copies))
    cases <- rbind(cases, copies)
  }
  # From a random stream of their own, seeded from `seed`: one seed gives
  # the same generated outbreaks whatever the baseline options and however
  # many copies are watched, so a baseline variant is measured on the
  # outbreaks the plain baseline was measured on.
  if (generated_outbreaks > 0) {
    generated <- episodic_synthetic_generated_outbreaks(
      n = generated_outbreaks,
      seed = seed,
      institutions = institutions,
      pc_pool = pc_pool,
      pathogens = pathogens,
      window = generated_window,
      start_date = start_date,
      end_date = end_date
    )
    cases <- rbind(cases, generated)
  }
  cases$source_key <- sprintf("SYN-%08d", seq_len(nrow(cases)))
  cases$lab_number <- sprintf("LABSYN-%08d", seq_len(nrow(cases)))

  cases <- cases[order(cases$sample_date), ]
  rownames(cases) <- NULL

  truth <- episodic_synthetic_truth(
    cases,
    daily_mean = daily_mean,
    dates = dates,
    institutions = institutions
  )
  cases$outbreak_id <- NULL

  cases <- episodic_validate_cases(cases)
  attr(cases, "episodic_ground_truth") <- truth
  invisible(cases)
}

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
#' six real ones.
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
    institution_display_name = paste("Zorgcentrum", 1:20),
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
#' the clusters in the demo are the injected ones rather than coincidence.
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

#' Copies 2 to `n` of the endemic pathogen profiles, renamed
#'
#' @param pathogens `episodic_synthetic_pathogen_profiles()`.
#' @param n The number of copies, the original included.
#' @return The profiles of copies 2 to `n`, with `pathogen` renamed by
#'   `episodic_synthetic_copy_name()`.
#' @keywords internal
#' @noRd
episodic_synthetic_pathogen_copies <- function(pathogens, n) {
  copies <- lapply(seq(2L, n), function(j) {
    copy <- pathogens
    copy$pathogen <- episodic_synthetic_copy_name(pathogens$pathogen, j)
    copy
  })
  do.call(rbind, copies)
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
#' Every generator here - baseline, each outbreak, the calibration volume -
#' produces the same fourteen columns in the same order, so they rbind
#' without anyone having to keep six copies of the column list in step.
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

#' Patient keys that repeat, because patients do
#'
#' Drawn from a pool three times the number of cases, which leaves about
#' one case in six a repeat positive from a patient already in the data.
#' Without that, every positive is its own patient, deduplication has
#' nothing to collapse, and a demo shows none of it.
#' @keywords internal
#' @noRd
episodic_synthetic_patient_keys <- function(pathogen, n) {
  sprintf(
    "PT-%s-%06d",
    make.names(pathogen),
    sample.int(max(3L * n, 10L), n, replace = TRUE)
  )
}

#' The endemic background every detector is measured against
#'
#' @param options From `episodic_synthetic_baseline_options()`. The
#'   defaults draw the Poisson baseline described at
#'   [episodic_synthetic_cases()], and are the only setting under which
#'   that baseline shares no structure beyond a Poisson count and a
#'   season with what Farrington and MEM model.
#' @return The cases, carrying as attribute `daily_mean` a named list of
#'   the expected count per day of each pathogen, the mean its counts
#'   were drawn around. That is what an outbreak's excess over its
#'   baseline is measured against.
#' @keywords internal
#' @noRd
episodic_synthetic_baseline_cases <- function(dates,
                                              institutions,
                                              pc_pool,
                                              pathogens,
                                              options = episodic_synthetic_baseline_options()) {
  rows <- list()
  daily_mean <- list()
  multiplier <- episodic_synthetic_baseline_multiplier(dates, options)
  for (i in seq_len(nrow(pathogens))) {
    org <- pathogens[i, ]
    seasonal_mean <- episodic_synthetic_seasonal_mean(dates, org, season = options$season)
    lambda <- pmax(seasonal_mean * multiplier, 0.01)
    daily_mean[[org$pathogen]] <- lambda
    n_per_day <- if (is.null(options$overdispersion)) {
      stats::rpois(length(dates), lambda = lambda)
    } else {
      stats::rnbinom(length(dates), size = options$overdispersion, mu = lambda)
    }
    n_total <- sum(n_per_day)
    if (n_total == 0) {
      next
    }
    case_dates <- rep(dates, times = n_per_day)
    inst <- institutions[
      sample(
        seq_len(nrow(institutions)),
        n_total,
        replace = TRUE,
        prob = institutions$weight
      ),
    ]
    ward <- episodic_synthetic_ward_draw(inst)
    frame <- episodic_synthetic_case_rows(
      patient_key = episodic_synthetic_patient_keys(org$pathogen, n_total),
      sample_date = case_dates,
      pathogen = org$pathogen,
      institution = inst,
      ward = ward,
      pc = sample(pc_pool, n_total, replace = TRUE),
      sex = sample(c("M", "F"), n_total, replace = TRUE),
      age = pmin(
        pmax(round(stats::rnorm(n_total, mean = 45, sd = 25)), 0),
        100
      )
    )
    # A patient who turns up twice turns up in the same place, is the same
    # sex and much the same age both times. Copying the first occurrence
    # is cruder than modelling it and produces data that reads right.
    first <- match(frame$patient_key, frame$patient_key)
    for (column in c(
      "care_line",
      "institution_key",
      "institution_display_name",
      "institution_type",
      "municipality",
      "ward",
      "specialism",
      "pc",
      "sex",
      "age"
    )) {
      frame[[column]] <- frame[[column]][first]
    }
    rows[[length(rows) + 1]] <- frame
  }
  out <- if (length(rows) == 0) {
    # Every pathogen drew zero cases - a one-day window, or a negative
    # control over a very short one. `do.call(rbind, list())` is `NULL`,
    # and a `NULL` baseline turns the caller's `baseline$outbreak_id <-`
    # into a list rather than a data frame, which then fails somewhere
    # else entirely. An empty case set is a real answer; it gets a
    # zero-row frame of the right shape.
    episodic_synthetic_case_rows(
      patient_key = character(0),
      sample_date = as.Date(character(0)),
      pathogen = character(0),
      institution = institutions[0, , drop = FALSE],
      ward = character(0),
      pc = character(0),
      sex = character(0),
      age = integer(0)
    )
  } else {
    do.call(rbind, rows)
  }
  attr(out, "daily_mean") <- daily_mean
  out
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

#' What each of the six injected outbreaks is, and what it is for
#'
#' One row per outbreak, and the single place the identifiers, the
#' generator behind each of them and the channel each shape was built to
#' exercise are written down. `episodic_synthetic_outbreaks()` deals from
#' it, `episodic_synthetic_truth()` labels from it, and nothing else in
#' the package needs to know the six exist.
#'
#' `expected_channel` and `expected_level` are the design intent recorded
#' by the generator that produces each shape, not a prediction: which
#' detector actually fires first, and at which lattice level, is a
#' measurement, and `episodic_validate_detection()` makes it.
#' @keywords internal
#' @noRd
episodic_synthetic_outbreak_catalogue <- function() {
  data.frame(
    outbreak_id = c("RARE", "WARD", "LTC", "PS", "PROP", "WAVE"),
    label = c(
      "Invasive meningococcal disease",
      "Ward cluster",
      "Nursing home outbreak",
      "Point source",
      "Propagated",
      "Regional wave"
    ),
    expected_channel = c(
      "rare_trigger",
      "same_place",
      "same_place",
      "same_place",
      "same_place",
      "farrington"
    ),
    expected_level = c(
      "pathogen_ward",
      "pathogen_ward",
      "pathogen_institution",
      "pathogen_ward",
      "pathogen_institution",
      "pathogen_region"
    ),
    # A single case of an organism a rule alarms on at a single case is
    # found by definition: a functional check of that rule, not a
    # sensitivity estimate, and kept out of pooled proportions.
    functional_check = c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )
}

#' Which outbreaks an `outbreaks =` argument asks for
#'
#' Always returned in catalogue order, so the generators run in the same
#' order whatever was asked for.
#' @keywords internal
#' @noRd
episodic_synthetic_outbreak_ids <- function(which) {
  known <- episodic_synthetic_outbreak_catalogue()$outbreak_id
  if (isTRUE(which)) {
    return(known)
  }
  if (isFALSE(which)) {
    return(character(0))
  }
  if (!is.character(which) || anyNA(which)) {
    stop(
      "`outbreaks` must be TRUE (inject all of them), FALSE (inject none) ",
      "or a character vector naming outbreaks to inject (",
      paste(known, collapse = ", "),
      ").",
      call. = FALSE
    )
  }
  unknown <- setdiff(which, known)
  if (length(unknown) > 0) {
    stop(
      "`outbreaks` names no such outbreak: ",
      paste(unknown, collapse = ", "),
      ". Known outbreaks are ",
      paste(known, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  known[known %in% which]
}

#' Days back from `end_date` to anchor each outbreak at
#'
#' @return A named numeric vector, one element per element of `ids`.
#' @keywords internal
#' @noRd
episodic_synthetic_outbreak_offsets_resolve <- function(offsets, ids) {
  resolved <- stats::setNames(rep(0, length(ids)), ids)
  if (is.null(offsets)) {
    return(resolved)
  }
  if (!is.numeric(offsets) || anyNA(offsets) || length(offsets) == 0) {
    stop(
      "`outbreak_offsets` must be a numeric vector of days without NA, or ",
      "NULL to anchor every outbreak to `end_date`.",
      call. = FALSE
    )
  }
  if (any(offsets < 0)) {
    stop(
      "`outbreak_offsets` are days back from `end_date`, so they cannot be ",
      "negative: no outbreak can be injected after the last day generated.",
      call. = FALSE
    )
  }
  if (is.null(names(offsets))) {
    if (length(offsets) != 1) {
      stop(
        "An unnamed `outbreak_offsets` is one number applied to every ",
        "outbreak, so it must be length 1. Name its elements (",
        paste(episodic_synthetic_outbreak_catalogue()$outbreak_id, collapse = ", "),
        ") to set an offset per outbreak.",
        call. = FALSE
      )
    }
    resolved[] <- offsets
    return(resolved)
  }
  known <- episodic_synthetic_outbreak_catalogue()$outbreak_id
  unknown <- setdiff(names(offsets), known)
  if (length(unknown) > 0) {
    stop(
      "`outbreak_offsets` names no such outbreak: ",
      paste(unknown, collapse = ", "),
      ". Known outbreaks are ",
      paste(known, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  named <- intersect(names(offsets), ids)
  resolved[named] <- offsets[named]
  resolved
}

#' The injected outbreaks, clipped to the window asked for
#'
#' Anchored to `end_date` (less each outbreak's own offset) so a demo
#' opens on recent signal, and filtered to `[start_date, end_date]`
#' afterwards: a generator asked for January must not return December.
#'
#' Every generator is called whether or not its outbreak was asked for,
#' and the unwanted ones are dropped afterwards. That costs a handful of
#' random draws and buys the property a validation harness needs: one
#' seed produces one set of cases per outbreak, and asking for fewer
#' outbreaks does not silently reshape the ones that remain.
#' @keywords internal
#' @noRd
episodic_synthetic_outbreaks <- function(institutions,
                                         pc_pool,
                                         start_date,
                                         end_date,
                                         which = TRUE,
                                         offsets = NULL) {
  ids <- episodic_synthetic_outbreak_ids(which)
  offsets <- episodic_synthetic_outbreak_offsets_resolve(offsets, ids)
  generators <- list(
    RARE = episodic_synthetic_outbreak_rare_case,
    WARD = episodic_synthetic_outbreak_ward_cluster,
    LTC = episodic_synthetic_outbreak_ltc,
    PS = episodic_synthetic_outbreak_point_source,
    PROP = episodic_synthetic_outbreak_propagated,
    WAVE = episodic_synthetic_outbreak_regional_wave
  )
  parts <- list()
  for (id in names(generators)) {
    anchor <- if (id %in% ids) end_date - offsets[[id]] else end_date
    part <- generators[[id]](institutions, pc_pool, anchor)
    if (!(id %in% ids) || is.null(part) || nrow(part) == 0) {
      next
    }
    part$outbreak_id <- id
    parts[[length(parts) + 1]] <- part
  }
  if (length(parts) == 0) {
    return(NULL)
  }
  out <- do.call(rbind, parts)
  in_window <- as.Date(out$sample_date) >= start_date &
    as.Date(out$sample_date) <= end_date
  out <- out[in_window, ]
  if (nrow(out) == 0) NULL else out
}

#' Read Back What Was Injected Into Synthetic Data
#'
#' [episodic_synthetic_cases()] injects outbreaks into an otherwise
#' endemic history. This reads back exactly what it injected: one row per
#' outbreak saying where and when it ran and how large it was, and the
#' case-level membership that goes with it. It is what makes a detection
#' result measurable against known truth rather than against an
#' epidemiologist's verdict on it - see [episodic_validate_detection()].
#'
#' Injected cases also carry a recognisable `PT-OUTBREAK-*` patient key,
#' and it is tempting to recover membership by matching on it. Do not:
#' that couples whatever does the matching to a naming convention nobody
#' has undertaken to keep, and it fails silently, as a smaller set of
#' outbreak cases rather than an error, the first time the convention
#' changes.
#'
#' @param cases A data frame from [episodic_synthetic_cases()].
#' @return A list of two data frames:
#'   \describe{
#'     \item{`outbreaks`}{One row per injected outbreak: `outbreak_id`,
#'       `label`, `pathogen`, `institution_key` and `ward` (both `NA`
#'       where the outbreak was not confined to one), `first_day`,
#'       `peak_day`, `last_day`, `n_cases`, the `expected_channel` and
#'       `expected_level` a reference shape was designed to exercise (`NA`
#'       for a generated outbreak, which was designed for none), `design`
#'       (`"reference"` or `"generated"`), `functional_check` (`TRUE` for
#'       an outbreak a rule finds by definition, such as one case of an
#'       organism alarmed on at one case), `setting` (`"hospital"`,
#'       `"ltc"`, `"community"` or `"mixed"`), `n_places`,
#'       `n_institutions`, `duration_days`, and `excess_catchment` and
#'       `excess_local`: its cases over the endemic cases expected over the
#'       same days across the catchment and at its own places, `NA` for a
#'       pathogen with no endemic baseline.}
#'     \item{`cases`}{One row per injected case: `outbreak_id` and the
#'       `source_key` it carries in the case data, which is what joins it
#'       to `episodic_case` once a run has loaded it.}
#'   }
#'   Both are empty (zero rows, same columns) when nothing was injected.
#' @seealso [episodic_synthetic_cases()], [episodic_validate_detection()]
#' @examples
#' cases <- episodic_synthetic_cases(
#'   start_date = as.Date("2025-01-01"), end_date = as.Date("2025-03-31")
#' )
#' truth <- episodic_synthetic_ground_truth(cases)
#' truth$outbreaks[, c("outbreak_id", "pathogen", "n_cases")]
#' @export
episodic_synthetic_ground_truth <- function(cases) {
  truth <- attr(cases, "episodic_ground_truth", exact = TRUE)
  if (is.null(truth)) {
    stop(
      "This data carries no ground truth. It has to come from ",
      "episodic_synthetic_cases(), and the attribute has to survive ",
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
#' Built from the cases that survived clipping to the requested window,
#' never from what the generators were asked for, so a partially clipped
#' outbreak is described by the part that is actually there.
#' @param cases The assembled case data, still carrying its
#'   `outbreak_id` column and with `source_key` already assigned.
#' @return The list `episodic_synthetic_ground_truth()` returns.
#' @keywords internal
#' @noRd
episodic_synthetic_truth <- function(cases,
                                     daily_mean = NULL,
                                     dates = NULL,
                                     institutions = NULL) {
  catalogue <- episodic_synthetic_outbreak_catalogue()
  injected <- cases[!is.na(cases$outbreak_id), , drop = FALSE]
  present <- unique(injected$outbreak_id)
  ids <- c(
    catalogue$outbreak_id[catalogue$outbreak_id %in% present],
    sort(setdiff(present, catalogue$outbreak_id))
  )
  rows <- lapply(ids, function(id) {
    part <- injected[injected$outbreak_id == id, , drop = FALSE]
    reference <- id %in% catalogue$outbreak_id
    meta <- if (reference) {
      catalogue[catalogue$outbreak_id == id, ]
    } else {
      data.frame(
        label = "Generated outbreak",
        expected_channel = NA_character_,
        expected_level = NA_character_,
        functional_check = FALSE,
        stringsAsFactors = FALSE
      )
    }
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
      label = meta$label,
      pathogen = part$pathogen[1],
      institution_key = episodic_synthetic_truth_single(part$institution_key),
      ward = episodic_synthetic_truth_single(part$ward),
      first_day = min(days),
      peak_day = as.Date(names(per_day)[which.max(per_day)]),
      last_day = max(days),
      n_cases = nrow(part),
      expected_channel = meta$expected_channel,
      expected_level = meta$expected_level,
      design = if (reference) "reference" else "generated",
      functional_check = meta$functional_check,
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
#' An outbreak confined to one ward has a ward; the regional wave, spread
#' across every place in the region, has none. `NA` there says "this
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

#' One case of an always-notable pathogen: the `rare_trigger` channel
#'
#' Invasive meningococcal disease has no meaningful baseline to compare a
#' case against - one is a public health event on its own - and it is the
#' smallest thing the board will ever be asked to look at.
#' @keywords internal
#' @noRd
episodic_synthetic_outbreak_rare_case <- function(institutions,
                                                  pc_pool,
                                                  end_date) {
  hospital <- institutions[institutions$institution_type == "hospital", ][2, ]
  episodic_synthetic_case_rows(
    patient_key = "PT-OUTBREAK-RARE-001",
    sample_date = end_date - 12,
    pathogen = "Neisseria meningitidis",
    institution = hospital,
    ward = "Neurologie",
    pc = sample(pc_pool, 1),
    sex = "M",
    age = 17L
  )
}

#' Three cases on one ward: exactly what `same_place` is set to notice
#' @keywords internal
#' @noRd
episodic_synthetic_outbreak_ward_cluster <- function(institutions,
                                                     pc_pool,
                                                     end_date,
                                                     n_cases = 3) {
  hospital <- institutions[institutions$institution_type == "hospital", ][3, ]
  case_dates <- end_date - 75 + c(0, 5, 11)[seq_len(n_cases)]
  episodic_synthetic_case_rows(
    patient_key = sprintf("PT-OUTBREAK-WARD-%03d", seq_len(n_cases)),
    sample_date = case_dates,
    pathogen = "Clostridioides difficile",
    institution = hospital,
    ward = "Chirurgie",
    pc = sample(pc_pool, n_cases, replace = TRUE),
    sex = sample(c("M", "F"), n_cases, replace = TRUE),
    age = pmin(pmax(round(stats::rnorm(n_cases, mean = 74, sd = 9)), 55), 98)
  )
}

#' A nursing home norovirus outbreak: one institution, one fortnight
#'
#' Long-term care has no wards in the schema, so `same_place` watches the
#' institution - which is the transmission unit there anyway.
#' @keywords internal
#' @noRd
episodic_synthetic_outbreak_ltc <- function(institutions,
                                            pc_pool,
                                            end_date,
                                            n_cases = 8) {
  home <- institutions[institutions$institution_type == "ltc_institution", ][
    3,
  ]
  case_dates <- end_date - 33 + round(stats::rgamma(n_cases, 3, rate = 0.9))
  episodic_synthetic_case_rows(
    patient_key = sprintf("PT-OUTBREAK-LTC-%03d", seq_len(n_cases)),
    sample_date = case_dates,
    pathogen = "Norovirus",
    institution = home,
    ward = NA_character_,
    pc = sample(pc_pool, n_cases, replace = TRUE),
    sex = sample(c("M", "F"), n_cases, replace = TRUE),
    age = pmin(pmax(round(stats::rnorm(n_cases, mean = 84, sd = 7)), 65), 101)
  )
}

#' A point-source outbreak: one ward, tightly bunched in time
#' @keywords internal
#' @noRd
episodic_synthetic_outbreak_point_source <- function(institutions,
                                                     pc_pool,
                                                     end_date,
                                                     n_cases = 14) {
  hospital <- institutions[institutions$institution_type == "hospital", ][1, ]
  exposure_date <- end_date - 40
  # norovirus incubation is 0.5-3 days; all cases cluster within a few days
  case_dates <- exposure_date +
    round(stats::rgamma(n_cases, shape = 4, rate = 2.5))
  episodic_synthetic_case_rows(
    patient_key = sprintf("PT-OUTBREAK-PS-%03d", seq_len(n_cases)),
    sample_date = case_dates,
    pathogen = "Norovirus",
    institution = hospital,
    ward = "Pulmonology",
    pc = sample(pc_pool, n_cases, replace = TRUE),
    sex = sample(c("M", "F"), n_cases, replace = TRUE),
    age = pmin(pmax(round(stats::rnorm(n_cases, mean = 78, sd = 8)), 60), 100)
  )
}

#' A propagated outbreak: community spread in generation-interval waves
#' @keywords internal
#' @noRd
episodic_synthetic_outbreak_propagated <- function(institutions,
                                                   pc_pool,
                                                   end_date,
                                                   n_generations = 4,
                                                   cases_per_generation = c(2, 4, 6, 3)) {
  municipality <- institutions[
    institutions$institution_type == "gp_municipality",
  ][1, ]
  epi_pc <- sample(pc_pool, 1)
  serial_interval <- 20 # Bordetella pertussis-like, days
  # Far enough back that the last generation still lands inside the
  # window: an outbreak whose tail is clipped off is a different shape
  # from the one this is meant to demonstrate.
  first_date <- end_date - (n_generations + 1.5) * serial_interval

  rows <- list()
  gen_start <- first_date
  for (g in seq_len(n_generations)) {
    n <- cases_per_generation[g]
    # Capped at two serial intervals: a case further out than that
    # belongs to the next generation, not a long tail of this one.
    case_dates <- gen_start +
      pmin(
        round(stats::rgamma(n, shape = 2, rate = 2 / serial_interval)),
        2 * serial_interval
      )
    rows[[g]] <- episodic_synthetic_case_rows(
      patient_key = sprintf("PT-OUTBREAK-PROP-G%d-%03d", g, seq_len(n)),
      sample_date = case_dates,
      pathogen = "Bordetella pertussis",
      institution = municipality,
      ward = NA_character_,
      pc = epi_pc,
      sex = sample(c("M", "F"), n, replace = TRUE),
      age = pmin(pmax(round(stats::rnorm(n, mean = 8, sd = 4)), 0), 18)
    )
    gen_start <- gen_start + serial_interval
  }
  do.call(rbind, rows)
}

#' A regional wave: too diffuse for any rule, obvious to a baseline model
#'
#' Six weeks of out-of-proportion influenza A spread across the whole
#' region, and deliberately spread thin: each place sees one case in a
#' week, so no institution and no ward ever reaches `same_place`'s
#' threshold. Only the statistical comparison against the same weeks of
#' previous years finds it - which is the point of having one.
#' @keywords internal
#' @noRd
episodic_synthetic_outbreak_regional_wave <- function(institutions,
                                                      pc_pool,
                                                      end_date,
                                                      cases_per_week = c(10, 15, 21, 27, 33, 38)) {
  places <- episodic_synthetic_places(institutions)
  # A random tour of every place in the region, dealt out week by week:
  # walking it means a place is revisited only after the whole tour, weeks
  # later, so no place ever accumulates enough of the wave for a
  # rule-based detector to see it. That is the property being demonstrated.
  tour <- sample(nrow(places))
  n_weeks <- length(cases_per_week)
  rows <- list()
  dealt <- 0L
  for (w in seq_len(n_weeks)) {
    # Ending on end_date, and rising into it: `episodic_detect_farrington()`
    # tests the run's current week and no other, so a wave that has already
    # peaked and subsided is one no statistical detector here will report.
    week_start <- end_date - 7 * (n_weeks - w) - 6
    n <- min(cases_per_week[w], nrow(places))
    idx <- tour[(dealt + seq_len(n) - 1L) %% nrow(places) + 1L]
    dealt <- dealt + n
    place <- places[idx, ]
    rows[[w]] <- episodic_synthetic_case_rows(
      patient_key = sprintf("PT-OUTBREAK-WAVE-W%d-%03d", w, seq_len(n)),
      sample_date = week_start + sample(0:6, n, replace = TRUE),
      pathogen = "Influenza A",
      institution = place,
      ward = place$ward,
      pc = sample(pc_pool, n, replace = TRUE),
      sex = sample(c("M", "F"), n, replace = TRUE),
      age = pmin(pmax(round(stats::rnorm(n, mean = 42, sd = 26)), 0), 100)
    )
  }
  do.call(rbind, rows)
}

#' Every place the region has, one row each
#'
#' What `same_place` treats as a place: a ward inside a hospital, the
#' institution itself everywhere else. Used to spread the regional wave
#' thinly enough that no single place sees a cluster of it.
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

#' Where generated outbreaks may begin, checked
#'
#' @param window `NULL`, or two dates: the first and last day a generated
#'   outbreak may begin on.
#' @param start_date,end_date The window generated.
#' @return Two `Date`s. `NULL` resolves to the last half year of the
#'   window less its final fortnight, so an outbreak beginning on the
#'   last allowed day still has two weeks of cases inside it.
#' @keywords internal
#' @noRd
episodic_synthetic_generated_window <- function(window, start_date, end_date) {
  if (is.null(window)) {
    window <- c(max(start_date, end_date - 182), end_date - 14)
    if (window[2] < window[1]) {
      window[2] <- window[1]
    }
    return(as.Date(window))
  }
  window <- tryCatch(as.Date(window), error = function(e) as.Date(NA))
  if (length(window) != 2 || anyNA(window) || window[1] > window[2]) {
    stop(
      "`generated_window` must be two dates, the first and last day a ",
      "generated outbreak may begin on, in order.",
      call. = FALSE
    )
  }
  if (window[1] < start_date || window[2] > end_date) {
    stop(
      "`generated_window` must lie inside the window generated (",
      format(start_date), " to ", format(end_date), ").",
      call. = FALSE
    )
  }
  window
}

#' Outbreaks drawn from a generative model that knows no detector
#'
#' The six reference shapes were each written for one detection channel,
#' so a study that measures detection on them measures, in part, its own
#' design. These are not. No parameter encodes a detector's trigger
#' condition, and size and duration run deliberately below and well past
#' every rule's threshold. Where an outbreak happens and how far it
#' spreads follow how outbreaks are reported to spread, by transmission
#' route and size. Each element below names its sources (full references
#' under `episodic_synthetic_cases()`, the element-by-element table in
#' `vignette("detection-validation")`, the extraction notes in
#' `data-raw/validation/outbreak_realism_literature.md`).
#'
#' \describe{
#'   \item{Setting}{Hospital (40 per cent), long-term care (30) or
#'     community (30).}
#'   \item{Pathogen}{One of the endemic pathogens that causes outbreaks
#'     in that setting (`episodic_synthetic_setting_pathogens()`), each
#'     equally likely: in hospitals and long-term care MRSA,
#'     C. difficile, norovirus, influenza A and RSV; in the community
#'     Salmonella, Campylobacter, Giardia and norovirus. Hurford 2015,
#'     Woudt 2023, Harris 2014, Calderwood 2022, EFSA and ECDC 2025,
#'     Friesema 2024; influenza A, RSV and Giardia are not covered by
#'     these sources.}
#'   \item{Size}{2 to 60 cases, log-uniform. Not from a reported
#'     distribution: 2-case outbreaks are more common here than among
#'     published hospital outbreaks (Hurford 2015).}
#'   \item{Duration}{The span the cases are drawn over: 3 to 84 days,
#'     log-uniform. Not from a reported distribution: shorter than
#'     published healthcare-associated bacterial outbreaks (Hurford 2015),
#'     longer than norovirus outbreaks (Harris 2014, Calderwood 2022).}
#'   \item{Spread in a hospital or long-term care}{One institution,
#'     drawn by weight. In a hospital the outbreak begins on one ward
#'     and reaches `1 + Poisson((cases - 1) / 8)` wards of that hospital
#'     in all (at most 19), so a small outbreak stays on one ward and a large one
#'     spans several. With probability `min(0.5, (cases - 1) / 50)` a
#'     patient transfer carries it to one other institution, a hospital
#'     or a care home with equal chance, which receives 10 to 35 per cent
#'     of its cases (at least one) on one ward. One institution: Woudt
#'     2023, Harris 2014, Calderwood 2022, ARHAI Scotland 2025. Wards:
#'     Huang 2010, Sundermann 2019 and 2022, Merrick 2024, Engelen 2026.
#'     Transfer: Engelen 2026, Weterings 2015, Snitkin 2017, Wan 2026.}
#'   \item{Spread in the community}{A point source. In 80 per cent of
#'     outbreaks local: a home municipality drawn by weight, and
#'     `1 + Poisson((cases - 1) / 6)` municipalities in all (at most 20)
#'     from the same province, the patients living in that province. In 20 per cent
#'     dispersed, as a contaminated product or a foodborne cluster found
#'     by typing is: municipalities and patients from anywhere in the
#'     region. Local: UKHSA and ECDC Legionella definitions, Friesema
#'     2024. Dispersed: Rounds 2020, Pijnacker 2022, Mook 2018, ARHAI
#'     Scotland 2025.}
#'   \item{Patients' residence}{A care home's residents live at its own
#'     postcode; hospital patients anywhere in the region, which is the
#'     hospital's catchment.}
#'   \item{Epidemic curve}{Case days drawn from a beta distribution over
#'     the duration, both shape parameters uniform on 1 to 3, so a curve
#'     may rise early, late, or be flat.}
#'   \item{Onset}{Uniform over `window`.}
#' }
#'
#' The ward and transfer rates, the share of dispersed community
#' outbreaks and the weights within each setting are modelling choices:
#' no source found quantifies them as distributions. They follow what the
#' sources report qualitatively: healthcare-associated outbreaks are
#' reported per institution, small clusters stay on one ward, spread over
#' wards and institutions comes with larger outbreaks and goes by patient
#' transfer, and the small outbreaks that are scattered are point-source
#' ones.
#'
#' Outbreaks of one pathogen may overlap in time, with each other and
#' with a reference outbreak, as two care homes have norovirus in the
#' same January weeks: nothing keeps them apart but chance. A cluster
#' holding several of them is then a real signal at its own level (an
#' area or a region with more than expected), and the matching judges it
#' so (`episodic_validation_cluster_rows()`), while each outbreak still
#' counts as found only by a cluster that is mostly that outbreak.
#'
#' Drawn in sequence from one random stream seeded from `seed`, so the
#' first `k` outbreaks of a history with `n > k` are exactly the outbreaks
#' of the history with `k`: a density variant adds outbreaks to the
#' single-density history rather than drawing a different one.
#'
#' @param n The number of outbreaks.
#' @param seed The history's seed.
#' @param institutions,pc_pool The region.
#' @param pathogens `episodic_synthetic_pathogen_profiles()`.
#' @param window From `episodic_synthetic_generated_window()`.
#' @param start_date,end_date The window generated; cases outside it are
#'   clipped.
#' @return Case rows with an `outbreak_id` column (`"G001"`, ...), or
#'   `NULL` when every case was clipped.
#' @keywords internal
#' @noRd
episodic_synthetic_generated_outbreaks <- function(n,
                                                   seed,
                                                   institutions,
                                                   pc_pool,
                                                   pathogens,
                                                   window,
                                                   start_date,
                                                   end_date) {
  previous_seed <- episodic_seed_snapshot()
  on.exit(episodic_seed_restore(previous_seed), add = TRUE)
  set.seed(seed + 7919L)

  places <- episodic_synthetic_places(institutions)
  provinces <- episodic_synthetic_provinces(institutions, pc_pool)
  by_setting <- episodic_synthetic_setting_pathogens()
  unknown <- setdiff(unlist(by_setting), pathogens$pathogen)
  if (length(unknown) > 0) {
    stop(
      "The setting pathogens name pathogens without an endemic profile: ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  window_days <- as.numeric(window[2] - window[1])
  rows <- list()
  for (i in seq_len(n)) {
    setting <- c("hospital", "ltc", "community")[
      sample.int(3, 1, prob = c(0.4, 0.3, 0.3))
    ]
    n_cases <- round(exp(stats::runif(1, log(2), log(60))))
    duration <- round(exp(stats::runif(1, log(3), log(84))))
    onset <- window[1] + floor(stats::runif(1) * (window_days + 1))
    candidates <- by_setting[[setting]]
    pathogen <- candidates[sample.int(length(candidates), 1)]
    at <- episodic_synthetic_generated_spread(places, provinces, pc_pool, setting, n_cases)
    shape <- stats::runif(2, 1, 3)
    days <- onset + floor(duration * stats::rbeta(n_cases, shape[1], shape[2]))
    age_mean <- switch(setting,
      hospital = 65,
      ltc = 84,
      community = 40
    )
    age_sd <- switch(setting,
      hospital = 20,
      ltc = 7,
      community = 25
    )
    frame <- episodic_synthetic_case_rows(
      patient_key = sprintf("PT-GEN-%03d-%03d", i, seq_len(n_cases)),
      sample_date = days,
      pathogen = pathogen,
      institution = at,
      ward = at$ward,
      pc = at$pc,
      sex = sample(c("M", "F"), n_cases, replace = TRUE),
      age = pmin(pmax(round(stats::rnorm(n_cases, age_mean, age_sd)), 0), 101)
    )
    frame$outbreak_id <- sprintf("G%03d", i)
    rows[[i]] <- frame
  }
  if (length(rows) == 0) {
    return(NULL)
  }
  out <- do.call(rbind, rows)
  dates <- as.Date(out$sample_date)
  out <- out[dates >= start_date & dates <= end_date, , drop = FALSE]
  if (nrow(out) == 0) NULL else out
}

#' The pathogens that cause outbreaks in each setting
#'
#' Hospitals and long-term care: the healthcare-associated organisms and
#' the viruses reported in national outbreak registries (SO-ZI/AMR,
#' HNORS, US norovirus surveillance in long-term care). The community:
#' foodborne and waterborne point sources (food-related outbreak
#' registration) and norovirus. Pathogens absent from the endemic
#' profiles (Legionella, for one) are not drawn, as no baseline exists
#' for them to stand on.
#' @return A named list of pathogen vectors: `hospital`, `ltc`,
#'   `community`.
#' @keywords internal
#' @noRd
episodic_synthetic_setting_pathogens <- function() {
  healthcare <- c("MRSA", "Clostridioides difficile", "Norovirus", "Influenza A", "RSV")
  list(
    hospital = healthcare,
    ltc = healthcare,
    community = c("Salmonella", "Campylobacter", "Giardia lamblia", "Norovirus")
  )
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

#' Generate Synthetic Data at Tunable Cluster Volume
#'
#' [episodic_synthetic_cases()] injects six outbreaks in total - enough to
#' show every detector working, and few enough that a demo dashboard reads
#' like a real morning's work. That is the wrong shape for tuning a
#' configuration against (e.g. deciding how many dossiers your board can
#' realistically review per month). This function fills that gap: on top
#' of the same baseline and the same six outbreaks, it adds many
#' independent case clusters for one chosen pathogen, at a rate you
#' control, so you can see how detection volume responds as you adjust
#' `n_bumps_per_month` or your own configuration. Every case it adds
#' carries a `PT-VOL-*` patient key so it is always identifiable as
#' synthetic tuning data, never mistaken for anything else.
#'
#' @param start_date,end_date The window to generate over; defaults as in
#'   [episodic_synthetic_cases()].
#' @param pathogen Which pathogen to generate the extra clusters for.
#'   Defaults to *Clostridioides difficile*, a plausible example of an
#'   endemic pathogen that produces frequent clusters at a busy institution.
#' @param n_bumps_per_month Average number of independent case clusters
#'   generated per calendar month. Raise or lower this to see how detection
#'   volume responds.
#' @param seed RNG seed, for reproducible runs.
#' @return A data frame satisfying [episodic_check_cases()],
#'   including everything [episodic_synthetic_cases()] produces
#'   (background baseline, the six demo outbreaks) plus the extra volume.
#' @examples
#' cases <- episodic_synthetic_cases_calibration(
#'   start_date = as.Date("2025-01-01"), end_date = as.Date("2025-06-30"),
#'   n_bumps_per_month = 4
#' )
#' sum(startsWith(cases$patient_key, "PT-VOL-"))
#' @export
episodic_synthetic_cases_calibration <- function(start_date = end_date - 5 * 365,
                                                 end_date = Sys.Date(),
                                                 pathogen = "Clostridioides difficile",
                                                 n_bumps_per_month = 3,
                                                 seed = 1) {
  previous_seed <- episodic_seed_snapshot()
  on.exit(episodic_seed_restore(previous_seed), add = TRUE)
  set.seed(seed)

  institutions <- episodic_synthetic_institutions()
  pc_pool <- episodic_synthetic_pc_pool()
  pathogens <- episodic_synthetic_pathogen_profiles()
  dates <- seq(start_date, end_date, by = "day")

  baseline <- episodic_synthetic_baseline_cases(
    dates,
    institutions,
    pc_pool,
    pathogens
  )
  injected <- episodic_synthetic_outbreaks(
    institutions,
    pc_pool,
    start_date,
    end_date
  )
  volume <- episodic_synthetic_outbreak_volume(
    institutions,
    pc_pool,
    start_date,
    end_date,
    pathogen = pathogen,
    n_bumps_per_month = n_bumps_per_month
  )

  # No ground truth is attached here, deliberately. The extra bumps are
  # real seeded case clusters that nothing labels, so a ground-truth
  # table covering only the six injected outbreaks would have a
  # validation harness count every bump it found as a false alarm. Tune a
  # configuration with this; measure detection with
  # episodic_synthetic_cases().
  if (!is.null(injected)) {
    injected$outbreak_id <- NULL
  }
  cases <- rbind(baseline, injected, volume)
  cases$source_key <- sprintf("SYN-%08d", seq_len(nrow(cases)))
  cases$lab_number <- sprintf("LABSYN-%08d", seq_len(nrow(cases)))

  cases <- cases[order(cases$sample_date), ]
  rownames(cases) <- NULL

  episodic_validate_cases(cases)
}

#' Inject many independent same-place case bumps for one pathogen
#'
#' The volume generator behind [episodic_synthetic_cases_calibration()].
#' Each bump is shaped like the `same_place` detector's own trigger
#' condition (several cases at one institution within a short window) so
#' it reliably becomes its own cluster on reconciliation, rather than
#' relying on Farrington to notice an elevated baseline.
#'
#' @param institutions From `episodic_synthetic_institutions()`.
#' @param pc_pool From `episodic_synthetic_pc_pool()`.
#' @param start_date,end_date The window to spread bumps across.
#' @param pathogen The pathogen name to stamp every generated case with.
#' @param n_bumps_per_month Average bumps per calendar month
#'   (`stats::rpois()`).
#' @param cases_per_bump A `c(min, max)` range; the actual count per bump
#'   is drawn uniformly from it.
#' @return A data frame in the same shape as this file's other
#'   generators, or `NULL` if no bumps were generated at all (possible,
#'   not likely, with a very short window or low `n_bumps_per_month`).
#' @keywords internal
#' @noRd
episodic_synthetic_outbreak_volume <- function(institutions,
                                               pc_pool,
                                               start_date,
                                               end_date,
                                               pathogen = "Clostridioides difficile",
                                               n_bumps_per_month = 3,
                                               cases_per_bump = c(3, 9)) {
  eligible <- institutions[
    institutions$institution_type %in% c("ltc_institution", "hospital"),
  ]
  months <- seq(as.Date(format(start_date, "%Y-%m-01")), end_date, by = "month")

  rows <- list()
  bump_id <- 0L
  for (m in months) {
    month_start <- as.Date(m, origin = "1970-01-01")
    n_bumps <- stats::rpois(1, n_bumps_per_month)
    for (b in seq_len(n_bumps)) {
      inst <- eligible[sample(nrow(eligible), 1), ]
      n_cases <- sample(cases_per_bump[1]:cases_per_bump[2], 1)
      onset_offsets <- round(stats::rgamma(n_cases, shape = 3, rate = 1.5))
      case_dates <- month_start + sample(0:27, 1) + onset_offsets
      case_dates <- case_dates[
        case_dates >= start_date & case_dates <= end_date
      ]
      n_cases <- length(case_dates)
      if (n_cases == 0) {
        next
      }

      bump_id <- bump_id + 1L
      rows[[length(rows) + 1]] <- episodic_synthetic_case_rows(
        patient_key = sprintf("PT-VOL-%04d-%03d", bump_id, seq_len(n_cases)),
        sample_date = case_dates,
        pathogen = pathogen,
        institution = inst,
        ward = if (identical(inst$institution_type, "hospital")) {
          sample(episodic_synthetic_wards(), n_cases, replace = TRUE)
        } else {
          NA_character_
        },
        pc = sample(pc_pool, n_cases, replace = TRUE),
        sex = sample(c("M", "F"), n_cases, replace = TRUE),
        age = pmin(
          pmax(round(stats::rnorm(n_cases, mean = 75, sd = 12)), 40),
          100
        )
      )
    }
  }
  if (length(rows) == 0) {
    return(NULL)
  }
  do.call(rbind, rows)
}
