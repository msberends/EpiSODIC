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
#' Simulate Laboratory Cases with Outbreaks in Them
#'
#' Returns one data frame of laboratory-confirmed cases, one row per case,
#' with a known number of outbreaks hidden in an endemic background. The
#' column `outbreak_id` says which outbreak a case belongs to, and is `NA`
#' for the background. Use it to test or compare methods for outbreak
#' detection, to train or evaluate a model, to teach, or to try a report
#' on, without any patient data.
#'
#' [episodic_simulate_outbreaks()] returns the outbreaks alone, one row
#' per outbreak.
#'
#' @section What an outbreak is based on:
#'
#' Where an outbreak happens and how it spreads over wards, institutions
#' and municipalities follows published outbreak reports (see References):
#' a healthcare-associated outbreak stays at one institution, begins on one
#' ward and spans more wards as it grows, and reaches another institution
#' only by patient transfer, which grows likelier with size; a community
#' outbreak is a point source in one area, or, in one of five, dispersed
#' over the region. The rates of that spread are modelling choices, because
#' no source gives them as a distribution, and no part of the model encodes
#' the trigger condition of a detector; `vignette("detection-validation")`
#' gives each element against its sources. Its size and duration follow surveillance
#' figures for its own pathogen and setting, and
#' [episodic_simulation_parameters()] gives each figure with its source,
#' and says which are reported, derived or assumed. It begins on a day
#' drawn from the season of its own pathogen, so influenza outbreaks come
#' in winter.
#'
#' Modelling choices, for which no source gives a distribution: hospital,
#' long-term care and community outbreaks are drawn 4 : 3 : 3, the
#' pathogens within a setting are equally likely, size and duration are
#' lognormal, and duration depends on size for MRSA only.
#' `vignette("outbreak-simulation")` describes the model and compares what
#' it generates with the sources.
#'
#' @section What the cases are:
#'
#' The background and the outbreaks are drawn alike in every column but
#' `outbreak_id`: age follows the kind of institution, care-home residents
#' live at the postcode of their home, and patient keys, sample numbers
#' and the order of the rows carry no trace of who belongs to an outbreak.
#' About one background case in six is a repeat positive of a patient
#' already in the data.
#'
#' `n_rows` sets how busy the laboratory is, not how long the period is:
#' the background is whatever the outbreaks leave of `n_rows`, spread over
#' the period by each pathogen's season.
#'
#' `n_rows = NULL` draws the background at the volume of the synthetic
#' region instead, about 1.8 cases a day over the eight pathogens, as
#' counts per day around each pathogen's season.
#'
#' An outbreak falls wholly within the period, so a period shorter than a
#' year holds fewer of the long outbreaks MRSA causes. With an
#' `onset_window` it may still be going on at the end of the period, as
#' outbreaks are at the moment a laboratory looks: it then has the cases
#' sampled so far, at least two.
#'
#' @section What it shares with what the detectors assume:
#'
#' A detector measured on data built the way it expects measures partly
#' that. The background is a Poisson process around a season that repeats
#' smoothly from year to year, which is close to Farrington's quasi-Poisson
#' comparison with the same weeks of earlier years, and gives influenza A
#' and RSV one winter wave a year, which is the single epidemic per season
#' the Moving Epidemic Method fits. Places are independent of one another
#' and report every case at once. `baseline` breaks those assumptions one
#' at a time, and [episodic_validate_detection()] simulates reporting
#' delay.
#'
#' @param n_rows Number of rows, that is cases, to return, or `NULL` for
#'   the volume of the synthetic region itself.
#' @param n_outbreaks Number of outbreaks among them; 0 for a background
#'   without any, on which every alarm is a false one.
#' @param start_date,end_date First and last sample date. Two years up to
#'   today by default.
#' @param pathogens Pathogens to include, in the background and the
#'   outbreaks: `NULL` (the default) for all eight, or some of those named
#'   in [episodic_simulation_parameters()].
#' @param settings Where outbreaks may begin: any of `"hospital"`, `"ltc"`
#'   (long-term care) and `"community"`; `NULL` (the default) for all
#'   three. The background always covers the whole region.
#' @param confirmed Share of an outbreak's patients who have a
#'   laboratory-confirmed result, and so a row in the data: one number, or
#'   a vector named by pathogen (any not named stays at 1). The default, 1,
#'   gives every patient a row. The sources count patients, and
#'   laboratories confirm fewer: in norovirus outbreaks in England and
#'   Wales a median of 21 people were affected and 2 confirmed (Lopman
#'   2003), and in care-home outbreaks of RSV in England 112 of 350
#'   patients were confirmed (McGeoch 2026). Every outbreak keeps at least
#'   one case.
#' @param geography The synthetic region: `"northern"` (the default),
#'   modelled on the northern Netherlands, with eight hospitals, twenty
#'   long-term care institutions and thirty-six municipalities, or
#'   `"metropolitan"`, one city and its hinterland with three large
#'   hospitals, forty-five long-term care institutions, twelve
#'   municipalities dominated by one, and about ten postcode areas instead
#'   of thirty.
#' @param parameters The size and duration of outbreaks by setting and
#'   pathogen, as [episodic_simulation_parameters()] returns them. Change
#'   its quartiles to simulate outbreaks of other sizes or durations.
#' @param seed A whole number for the same data every time. `NULL` (the
#'   default) draws from the session's own random stream. One seed gives
#'   the same outbreaks whatever `n_rows` is, and in both functions.
#' @param onset_window The first and last day an outbreak may begin on, as
#'   two dates within the period; the season of its pathogen decides on
#'   which of them it does. `NULL` (the default) for the whole period.
#' @param outbreaks_per_month How many outbreaks to expect in a month,
#'   instead of a fixed `n_outbreaks`: one number over all pathogens, or a
#'   vector named by pathogen, for those alone. The number drawn follows a
#'   Poisson distribution. High rates give many clusters to tune a
#'   configuration on.
#' @param baseline Departures of the background from a plain seasonal
#'   Poisson process, as a named list: `overdispersion` (a negative
#'   binomial size, `NULL` for Poisson), `trend` (relative change per
#'   year), `holidays` (`TRUE` for fewer cases over a stylised Christmas
#'   and summer) and `season` (`"unimodal"`, or `"double"` for a second
#'   winter wave). The default, an empty list, has none.
#' @param pathogen_copies How many independent copies of the background to
#'   draw, 1 (the default) for the pathogens alone. Copy `j` of a pathogen
#'   is named `"<pathogen> #j"`, has the same season and no outbreaks. This
#'   is for measuring how false alarms grow with the number of pathogens
#'   watched. Needs `n_rows = NULL`.
#' @param paired `TRUE` to draw the outbreaks and each part of the
#'   background from random streams of their own, all from `seed`. One seed
#'   then gives the same outbreaks (pathogen, size and days) whatever
#'   `baseline`, `pathogen_copies` and `geography` are, the same background
#'   whatever the number of outbreaks, and, of two numbers of outbreaks,
#'   the smaller as the first of the larger, so that simulations differing
#'   in one of these can be compared in pairs. `FALSE` (the default) draws
#'   everything from one stream.
#' @return `episodic_simulate_cases()`: a data frame of `n_rows` rows
#'   ordered by sample date, with the columns of [episodic_case_data] and
#'   `outbreak_id`. [episodic_synthetic_ground_truth()] reads its
#'   outbreaks, including their excess over the background. Without
#'   `outbreak_id`, the answer no detector may see, it satisfies
#'   [episodic_check_cases()], so EpiSODIC itself can run on it:
#'   `cases$outbreak_id <- NULL`.
#'
#'   `episodic_simulate_outbreaks()`: a data frame of `n_outbreaks` rows:
#'   \describe{
#'     \item{`outbreak_id`}{`"OB001"` and so on.}
#'     \item{`pathogen`, `setting`}{What it was, and where it began.}
#'     \item{`first_day`, `last_day`, `duration_days`}{The sample dates of
#'       its first and last case, and the days from one to the other with
#'       both counted.}
#'     \item{`n_patients`, `n_cases`}{Patients in the outbreak, and those
#'       of them with a laboratory-confirmed result (see `confirmed`).}
#'     \item{`n_institutions`, `n_places`}{Institutions with a case, and
#'       places with one, where each ward of a hospital is a place.}
#'     \item{`institution_key`, `ward`}{The institution and ward, `NA`
#'       when there were several.}
#'   }
#' @references
#' The sources of size and duration are at
#' [episodic_simulation_parameters()]. Those of spread and confirmation:
#'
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
#' Lopman BA, Adak GK, Reacher MH, Brown DWG. Two epidemiologic patterns
#' of norovirus outbreaks: surveillance in England and Wales, 1992-2000.
#' Emerg Infect Dis 2003;9(1):71-7. \doi{10.3201/eid0901.020175}
#'
#' McGeoch L, Stoker K, Rome M, et al. What is the burden of respiratory
#' syncytial virus outbreaks in care homes? An enhanced surveillance study
#' in England, winter 2024/25. Epidemiol Infect 2026;154:e99.
#' \doi{10.1017/S0950268826101770}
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
#' @seealso [episodic_simulation_parameters()], [episodic_synthetic_ground_truth()],
#'   [episodic_validate_detection()]
#' @examples
#' cases <- episodic_simulate_cases(n_rows = 500, n_outbreaks = 5, seed = 1)
#' head(cases)
#'
#' # Which cases belong to an outbreak
#' table(cases$outbreak_id, useNA = "ifany")
#'
#' # Outbreaks only, one row each
#' episodic_simulate_outbreaks(n_outbreaks = 5, seed = 1)
#'
#' # Norovirus in care homes, a third of the patients confirmed
#' episodic_simulate_outbreaks(
#'   n_outbreaks = 5, pathogens = "Norovirus", settings = "ltc",
#'   confirmed = 1 / 3, seed = 1
#' )
#' @export
episodic_simulate_cases <- function(n_rows = 2000,
                                    n_outbreaks = 10,
                                    start_date = end_date - 729,
                                    end_date = Sys.Date(),
                                    pathogens = NULL,
                                    settings = NULL,
                                    confirmed = 1,
                                    geography = "northern",
                                    parameters = episodic_simulation_parameters(),
                                    seed = NULL,
                                    onset_window = NULL,
                                    outbreaks_per_month = NULL,
                                    baseline = list(),
                                    pathogen_copies = 1,
                                    paired = FALSE) {
  if (!is.null(n_rows)) {
    n_rows <- episodic_simulation_whole_number(n_rows, "n_rows", at_least = 1)
  }
  if (!is.null(outbreaks_per_month) && !missing(n_outbreaks)) {
    stop("Give `n_outbreaks` or `outbreaks_per_month`, not both.", call. = FALSE)
  }
  n_outbreaks <- episodic_simulation_whole_number(n_outbreaks, "n_outbreaks", at_least = 0)
  pathogen_copies <- episodic_simulation_whole_number(pathogen_copies, "pathogen_copies", at_least = 1)
  if (pathogen_copies > 1 && !is.null(n_rows)) {
    stop(
      "`pathogen_copies` adds cases at the pathogens' own volume, so it needs `n_rows = NULL`.",
      call. = FALSE
    )
  }
  if (!is.null(seed)) {
    seed <- episodic_simulation_whole_number(seed, "seed")
    previous_seed <- episodic_seed_snapshot()
    on.exit(episodic_seed_restore(previous_seed), add = TRUE)
    set.seed(seed)
  }
  design <- episodic_simulation_design(
    start_date, end_date, pathogens, settings, confirmed, geography, parameters,
    onset_window = onset_window, outbreaks_per_month = outbreaks_per_month,
    baseline = baseline, draw = episodic_simulation_streams(seed, paired)
  )
  outbreaks <- episodic_simulation_outbreak_cases(n_outbreaks, design)
  n_background <- NULL
  if (!is.null(n_rows)) {
    n_background <- n_rows - nrow(outbreaks)
    if (n_background < 0) {
      stop(
        "The ", length(unique(outbreaks$outbreak_id)), " outbreaks drawn hold ", nrow(outbreaks),
        " cases, more than `n_rows` (", n_rows, "). Ask for more rows or ",
        "fewer outbreaks.",
        call. = FALSE
      )
    }
  }
  background <- design$draw(
    "background",
    episodic_simulation_background_cases(n_background, design$expected, design)
  )
  if (pathogen_copies > 1) {
    copies <- design$draw("copies", lapply(seq(2L, pathogen_copies), function(j) {
      episodic_simulation_background_cases(
        NULL, episodic_simulation_copy_curves(design, j), design
      )
    }))
    background <- do.call(rbind, c(list(background), copies))
  }
  n_patients <- outbreaks$n_patients[!duplicated(outbreaks$outbreak_id)]
  outbreaks$n_patients <- NULL
  outbreaks$began_in <- NULL

  cases <- rbind(background, outbreaks)
  # Shuffled before it is ordered by date, and every key drawn or numbered
  # afterwards, so that neither says which cases came from an outbreak.
  cases <- design$draw("keys", {
    cases <- cases[sample.int(nrow(cases)), , drop = FALSE]
    cases <- cases[order(cases$sample_date), , drop = FALSE]
    rownames(cases) <- NULL
    patients <- unique(cases$patient_key)
    number <- sample.int(length(patients))
    cases$patient_key <- sprintf("PT-%07d", number[match(cases$patient_key, patients)])
    cases
  })
  cases$source_key <- sprintf("SIM-%08d", seq_len(nrow(cases)))
  cases$lab_number <- sprintf("LABSIM-%08d", seq_len(nrow(cases)))

  # The background's expected count per day, which is what an outbreak's
  # excess is measured against: the pathogens' own means, or those at the
  # rate `n_rows` asked for.
  rate <- if (is.null(n_background)) 1 else n_background / sum(design$expected)
  truth <- episodic_synthetic_truth(
    cases,
    daily_mean = as.list(as.data.frame(design$expected * rate)),
    dates = design$dates,
    institutions = design$institutions
  )
  truth$outbreaks$n_patients <- n_patients

  cases$sample_date <- as.Date(cases$sample_date)
  cases$receipt_date <- as.Date(cases$receipt_date)
  cases <- cases[c(
    "source_key", "lab_number",
    setdiff(names(cases), c("source_key", "lab_number", "outbreak_id")),
    "outbreak_id"
  )]
  episodic_validate_cases(cases[setdiff(names(cases), "outbreak_id")])
  attr(cases, "episodic_ground_truth") <- truth
  cases
}

#' @rdname episodic_simulate_cases
#' @export
episodic_simulate_outbreaks <- function(n_outbreaks = 100,
                                        start_date = end_date - 729,
                                        end_date = Sys.Date(),
                                        pathogens = NULL,
                                        settings = NULL,
                                        confirmed = 1,
                                        geography = "northern",
                                        parameters = episodic_simulation_parameters(),
                                        seed = NULL,
                                        onset_window = NULL,
                                        outbreaks_per_month = NULL,
                                        paired = FALSE) {
  if (!is.null(outbreaks_per_month) && !missing(n_outbreaks)) {
    stop("Give `n_outbreaks` or `outbreaks_per_month`, not both.", call. = FALSE)
  }
  n_outbreaks <- episodic_simulation_whole_number(n_outbreaks, "n_outbreaks", at_least = 0)
  if (!is.null(seed)) {
    seed <- episodic_simulation_whole_number(seed, "seed")
    previous_seed <- episodic_seed_snapshot()
    on.exit(episodic_seed_restore(previous_seed), add = TRUE)
    set.seed(seed)
  }
  design <- episodic_simulation_design(
    start_date, end_date, pathogens, settings, confirmed, geography, parameters,
    onset_window = onset_window, outbreaks_per_month = outbreaks_per_month,
    draw = episodic_simulation_streams(seed, paired)
  )
  cases <- episodic_simulation_outbreak_cases(n_outbreaks, design)
  days <- as.Date(cases$sample_date)
  rows <- split(seq_len(nrow(cases)), cases$outbreak_id)
  first <- vapply(rows, function(i) i[1], integer(1), USE.NAMES = FALSE)
  each <- function(f, type) vapply(rows, f, type, USE.NAMES = FALSE)
  first_day <- as.Date(each(function(i) as.numeric(min(days[i])), numeric(1)), origin = "1970-01-01")
  last_day <- as.Date(each(function(i) as.numeric(max(days[i])), numeric(1)), origin = "1970-01-01")
  place <- paste(cases$institution_key, cases$ward, sep = "\r")
  data.frame(
    outbreak_id = cases$outbreak_id[first],
    pathogen = cases$pathogen[first],
    setting = cases$began_in[first],
    first_day = first_day,
    last_day = last_day,
    duration_days = as.numeric(last_day - first_day) + 1,
    n_patients = cases$n_patients[first],
    n_cases = as.integer(lengths(rows, use.names = FALSE)),
    n_institutions = each(function(i) length(unique(cases$institution_key[i])), integer(1)),
    n_places = each(function(i) length(unique(place[i])), integer(1)),
    institution_key = each(function(i) episodic_synthetic_truth_single(cases$institution_key[i]), character(1)),
    ward = each(function(i) episodic_synthetic_truth_single(cases$ward[i]), character(1)),
    stringsAsFactors = FALSE
  )
}

#' Sizes and Durations of Outbreaks, with Their Sources
#'
#' The figures [episodic_simulate_cases()] and
#' [episodic_simulate_outbreaks()] draw outbreaks from: for every setting
#' and pathogen, the quartiles of the number of patients and of the days
#' from the first case to the last, and the source of each.
#'
#' A surveillance system or registry was taken before a series of
#' published outbreaks, because the first takes in outbreaks as they are
#' notified and the second as they are written up, and the two differ:
#' *S. aureus* outbreaks in hospitals have a median of 3 patients in the
#' Dutch registry (Woudt 2023) and of 15 in published outbreaks (Hurford
#' 2015), and *C. difficile* outbreaks lasted a median of 11 days in
#' surveillance in England and Wales (Djuretic 1999) and of 151 in
#' published outbreaks.
#'
#' To simulate outbreaks of other sizes or durations, change the quartiles
#' and pass the table on as `parameters`.
#'
#' @return A data frame with one row per setting and pathogen:
#'   \describe{
#'     \item{`setting`, `pathogen`}{Where the outbreak begins, and what it
#'       is of.}
#'     \item{`size_q25`, `size_median`, `size_q75`, `size_max`}{Patients
#'       per outbreak: the quartiles, and the largest reported (`NA` where
#'       the source gives none, and then no limit applies). Every outbreak
#'       has at least 2.}
#'     \item{`duration_q25`, `duration_median`, `duration_q75`}{Days from
#'       the first case to the last, for an outbreak of the median size.}
#'     \item{`duration_size_slope`}{How duration grows with size: the
#'       slope of its logarithm on that of size, 0 where the two are drawn
#'       independently.}
#'     \item{`size_n`, `duration_n`}{Outbreaks the figure is based on.}
#'     \item{`size_source`, `duration_source`}{The source, see References.}
#'     \item{`size_basis`, `duration_basis`}{`"reported"` when the source
#'       gives the median and quartiles, `"derived"` when they were
#'       computed from what it does give (a mean, a range, a confidence
#'       interval), and `"assumed"` when no source was found and another
#'       row's figure is used.}
#'     \item{`note`}{How a derived or assumed figure was had.}
#'   }
#' @references
#' Calderwood LE, Wikswo ME, Mattison CP, et al. Norovirus outbreaks in
#' long-term care facilities in the United States, 2009-2018: a decade of
#' surveillance. Clin Infect Dis 2022;74(1):113-9.
#' \doi{10.1093/cid/ciab808}
#'
#' Cheng HY, Chen WC, Chou YJ, Huang ASE, Huang WT. Containing influenza
#' outbreaks with antiviral use in long-term care facilities in Taiwan,
#' 2008-2014. Influenza Other Respir Viruses 2018;12(2):287-92.
#' \doi{10.1111/irv.12536}
#'
#' Conners EE, Miller AD, Balachandran N, Robinson BM, Benedict KM.
#' Giardiasis outbreaks - United States, 2012-2017. MMWR Morb Mortal Wkly
#' Rep 2021;70(9):304-7. \doi{10.15585/mmwr.mm7009a2}
#'
#' Djuretic T, Wall PG, Brazier JS. Clostridium difficile: an update on
#' its epidemiology and role in hospital outbreaks in England and Wales.
#' J Hosp Infect 1999;41(3):213-8. \doi{10.1016/s0195-6701(99)90018-x}
#'
#' Harris JP, Adams NL, Lopman BA, Allen DJ, Adak GK. The development of
#' web-based surveillance provides new insights into the burden of
#' norovirus outbreaks in hospitals in England. Epidemiol Infect
#' 2014;142(8):1590-8. \doi{10.1017/S0950268813002896}
#'
#' Hurford A, Lin AL, Wu J. Determinants of the final size and case rate
#' of nosocomial outbreaks. PLoS One 2015;10(9):e0138216.
#' \doi{10.1371/journal.pone.0138216}
#'
#' Lopman BA, Adak GK, Reacher MH, Brown DWG. Two epidemiologic patterns
#' of norovirus outbreaks: surveillance in England and Wales, 1992-2000.
#' Emerg Infect Dis 2003;9(1):71-7. \doi{10.3201/eid0901.020175}
#'
#' Marus JR, Magee MJ, Manikonda K, Nichols MC. Outbreaks of Salmonella
#' enterica infections linked to animal contact: demographic and outbreak
#' characteristics and comparison to foodborne outbreaks - United States,
#' 2009-2014. Zoonoses Public Health 2019;66(4):370-6.
#' \doi{10.1111/zph.12569}
#'
#' Paphitis K, Achonu C, Callery S, et al. Beyond flu: trends in
#' respiratory infection outbreaks in Ontario healthcare settings from
#' 2007 to 2017, and implications for non-influenza outbreak management.
#' Can Commun Dis Rep 2021;47(5/6):269-75. \doi{10.14745/ccdr.v47i56a04}
#'
#' Wikswo ME, Roberts V, Marsh Z, et al. Enteric illness outbreaks
#' reported through the National Outbreak Reporting System - United
#' States, 2009-2019. Clin Infect Dis 2022;74(11):1906-13.
#' \doi{10.1093/cid/ciab771}
#'
#' Woudt SHS, Schoffelen AF, Frakking FNJ, et al. Description of a
#' nationwide structure for monitoring nosocomial outbreaks of (highly
#' resistant) microorganisms in the Netherlands: characteristics of
#' outbreaks in 2012-2021. Antimicrob Resist Infect Control 2023;12:143.
#' \doi{10.1186/s13756-023-01350-9}
#' @seealso [episodic_simulate_cases()]
#' @examples
#' parameters <- episodic_simulation_parameters()
#' parameters[, c("setting", "pathogen", "size_median", "size_source", "size_basis")]
#'
#' # Hospital norovirus outbreaks twice as large
#' larger <- parameters$setting == "hospital" & parameters$pathogen == "Norovirus"
#' size <- c("size_q25", "size_median", "size_q75")
#' parameters[larger, size] <- 2 * parameters[larger, size]
#' episodic_simulate_outbreaks(
#'   n_outbreaks = 5, pathogens = "Norovirus", settings = "hospital",
#'   parameters = parameters, seed = 1
#' )
#' @export
episodic_simulation_parameters <- function() {
  path <- system.file("extdata", "outbreak_parameters.csv", package = "EpiSODIC")
  if (!nzchar(path)) {
    stop(
      "The outbreak parameters file outbreak_parameters.csv is missing from ",
      "this installation of EpiSODIC; reinstall the package.",
      call. = FALSE
    )
  }
  utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "")
}

#' A single whole number, or an error naming the argument
#' @param x The value.
#' @param name The argument's name.
#' @param at_least The smallest value allowed.
#' @return `x` as an integer.
#' @keywords internal
#' @noRd
episodic_simulation_whole_number <- function(x, name, at_least = -Inf) {
  ok <- is.numeric(x) && length(x) == 1 && is.finite(x) && x == round(x) &&
    x >= at_least && abs(x) <= .Machine$integer.max
  if (!ok) {
    stop(
      "`", name, "` must be a single whole number",
      if (is.finite(at_least)) paste0(" of at least ", at_least), ".",
      call. = FALSE
    )
  }
  as.integer(x)
}

#' The settings an outbreak can begin in, and how often each is drawn
#'
#' The weights are a modelling choice: no source gives outbreaks per
#' setting on one denominator.
#' @keywords internal
#' @noRd
episodic_simulation_setting_weights <- c(hospital = 0.4, ltc = 0.3, community = 0.3)

#' The random streams a simulation draws from
#'
#' Unpaired, everything is drawn from the session's stream in the order it
#' is asked for. Paired, each named part draws from a stream of its own,
#' seeded from the seed and the part's name, so that what one part draws,
#' or how much of it, leaves the others as they were. A part may draw
#' within another: the outer one continues where it was.
#'
#' @param seed The simulation's seed, `NULL` for none.
#' @param paired `TRUE` for a stream per part.
#' @return A function of a part's name and an expression, returning the
#'   expression's value.
#' @keywords internal
#' @noRd
episodic_simulation_streams <- function(seed, paired) {
  if (!is.logical(paired) || length(paired) != 1 || is.na(paired)) {
    stop("`paired` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!paired) {
    return(function(part, expr) expr)
  }
  if (is.null(seed)) {
    stop("`paired = TRUE` needs a `seed`: without one there is nothing to pair on.", call. = FALSE)
  }
  states <- list()
  function(part, expr) {
    around <- episodic_seed_snapshot()
    on.exit(episodic_seed_restore(around))
    if (is.null(states[[part]])) {
      digest <- digest::digest(paste(seed, part), algo = "md5", serialize = FALSE)
      set.seed(strtoi(substr(digest, 1, 7), 16L))
    } else {
      episodic_seed_restore(states[[part]])
    }
    value <- expr
    states[[part]] <<- episodic_seed_snapshot()
    value
  }
}

#' Everything a simulation draws from, checked
#'
#' Draws the season of each pathogen (the height and week of a winter wave
#' differ from year to year), so it is the first thing to use the random
#' stream, in both functions alike.
#'
#' @param start_date,end_date,pathogens,settings,confirmed,geography,parameters,onset_window,outbreaks_per_month,baseline
#'   As in [episodic_simulate_cases()].
#' @param draw From `episodic_simulation_streams()`.
#' @return A list: `dates`; `curves`, the plain season of each pathogen as
#'   a mean count per day (rows) and pathogen (columns), which is what
#'   outbreaks are timed by; `expected`, the same with the options of
#'   `baseline`, which is what the background is drawn from; `onsets`, the
#'   days an outbreak may begin on, `NULL` for any; `pairs`, the
#'   parameters allowed, with the fitted distributions and the `weight` of
#'   each; `n_expected`, the outbreaks expected, `NULL` for a number asked
#'   for; `confirmed`, per pathogen; `baseline`, checked; `draw`; and the
#'   region (`institutions`, `pc_pool`, `places`, `provinces`).
#' @keywords internal
#' @noRd
episodic_simulation_design <- function(start_date,
                                       end_date,
                                       pathogens,
                                       settings,
                                       confirmed,
                                       geography,
                                       parameters,
                                       onset_window = NULL,
                                       outbreaks_per_month = NULL,
                                       baseline = list(),
                                       draw = episodic_simulation_streams(NULL, FALSE)) {
  baseline <- episodic_synthetic_baseline_options(baseline)
  period <- tryCatch(
    c(as.Date(start_date), as.Date(end_date)),
    error = function(e) as.Date(c(NA, NA))
  )
  if (length(period) != 2 || anyNA(period) || period[1] > period[2]) {
    stop("`start_date` and `end_date` must be two dates, the first not after the last.", call. = FALSE)
  }
  profiles <- episodic_synthetic_pathogen_profiles()
  pathogens <- episodic_simulation_choice(pathogens, profiles$pathogen, "pathogens")
  settings <- episodic_simulation_choice(
    settings, names(episodic_simulation_setting_weights), "settings"
  )
  parameters <- episodic_simulation_check_parameters(parameters, profiles$pathogen)
  pairs <- parameters[parameters$pathogen %in% pathogens & parameters$setting %in% settings, , drop = FALSE]
  if (nrow(pairs) == 0) {
    stop(
      "No outbreaks of ", paste(pathogens, collapse = ", "), " are described for ",
      paste(settings, collapse = ", "), "; see episodic_simulation_parameters().",
      call. = FALSE
    )
  }
  if (is.null(names(confirmed)) && length(confirmed) == 1) {
    share <- stats::setNames(rep(confirmed, length(pathogens)), pathogens)
  } else {
    unknown <- setdiff(names(confirmed), profiles$pathogen)
    if (is.null(names(confirmed)) || length(unknown) > 0) {
      stop("`confirmed` must be one number, or numbers named by pathogen.", call. = FALSE)
    }
    share <- stats::setNames(rep(1, length(profiles$pathogen)), profiles$pathogen)
    share[names(confirmed)] <- confirmed
  }
  if (!is.numeric(share) || anyNA(share) || any(share <= 0 | share > 1)) {
    stop("`confirmed` must be above 0 and at most 1.", call. = FALSE)
  }

  geography <- episodic_synthetic_geography_name(geography)
  region <- draw("region", episodic_synthetic_geography(geography))
  dates <- seq(period[1], period[2], by = "day")
  onsets <- episodic_simulation_onsets(onset_window, dates)
  # Every pathogen's season is drawn, wanted or not, so that a selection
  # of pathogens leaves the seasons of the others as they were.
  curves <- draw("seasons", episodic_simulation_curves(dates, profiles, baseline))

  base <- episodic_simulation_setting_weights[pairs$setting] / table(pairs$setting)[pairs$setting]
  rates <- episodic_simulation_rates(outbreaks_per_month, pairs$pathogen, as.vector(base))
  pairs$weight <- rates$weight
  months <- (if (is.null(onsets)) length(dates) else length(onsets)) / (365.25 / 12)

  size <- lapply(seq_len(nrow(pairs)), function(i) {
    episodic_simulation_fit_size(
      c(pairs$size_q25[i], pairs$size_median[i], pairs$size_q75[i]), pairs$size_max[i]
    )
  })
  pairs$size_meanlog <- vapply(size, `[[`, numeric(1), "meanlog")
  pairs$size_sdlog <- vapply(size, `[[`, numeric(1), "sdlog")
  z75 <- stats::qnorm(0.75)
  pairs$duration_meanlog <- rowMeans(log(
    pairs[c("duration_q25", "duration_median", "duration_q75")]
  ))
  pairs$duration_sdlog <- (log(pairs$duration_q75) - log(pairs$duration_q25)) / (2 * z75)

  list(
    dates = dates,
    curves = curves$plain[, pathogens, drop = FALSE],
    expected = curves$expected[, pathogens, drop = FALSE],
    onsets = onsets,
    pairs = pairs,
    n_expected = if (is.null(rates$per_month)) NULL else rates$per_month * months,
    confirmed = share,
    baseline = baseline,
    draw = draw,
    institutions = region$institutions,
    pc_pool = region$pc_pool,
    places = episodic_synthetic_places(region$institutions),
    provinces = episodic_synthetic_provinces(region$institutions, region$pc_pool)
  )
}

#' The seasons of a set of pathogens, plain and as the baseline has them
#'
#' @param dates The days.
#' @param profiles Rows of `episodic_synthetic_pathogen_profiles()`.
#' @param baseline From `episodic_synthetic_baseline_options()`.
#' @return A list of two matrices, days by pathogens: `plain`, and
#'   `expected`, with the baseline's trend, holidays and season. Both from
#'   the same winters, whatever the baseline.
#' @keywords internal
#' @noRd
episodic_simulation_curves <- function(dates, profiles, baseline) {
  shape <- list(NULL, profiles$pathogen)
  plain <- matrix(0, length(dates), nrow(profiles), dimnames = shape)
  expected <- plain
  multiplier <- episodic_synthetic_baseline_multiplier(dates, baseline)
  for (i in seq_len(nrow(profiles))) {
    before <- episodic_seed_snapshot()
    season <- episodic_synthetic_seasonal_mean(dates, profiles[i, ])
    plain[, i] <- pmax(season, 0.01)
    if (!identical(baseline$season, "unimodal")) {
      episodic_seed_restore(before)
      season <- episodic_synthetic_seasonal_mean(dates, profiles[i, ], season = baseline$season)
    }
    expected[, i] <- pmax(season * multiplier, 0.01)
  }
  list(plain = plain, expected = expected)
}

#' The seasons of copy `j` of the pathogens simulated
#'
#' @param design From `episodic_simulation_design()`.
#' @param j The copy, 2 or higher.
#' @return A matrix as `design$expected`, the pathogens renamed.
#' @keywords internal
#' @noRd
episodic_simulation_copy_curves <- function(design, j) {
  profiles <- episodic_synthetic_pathogen_profiles()
  profiles <- profiles[match(colnames(design$expected), profiles$pathogen), , drop = FALSE]
  profiles$pathogen <- episodic_synthetic_copy_name(profiles$pathogen, j)
  episodic_simulation_curves(design$dates, profiles, design$baseline)$expected
}

#' The days an outbreak may begin on
#'
#' @param window `NULL`, or two dates within the period.
#' @param dates The days of the period.
#' @return `NULL`, or positions in `dates`.
#' @keywords internal
#' @noRd
episodic_simulation_onsets <- function(window, dates) {
  if (is.null(window)) {
    return(NULL)
  }
  window <- tryCatch(as.Date(window), error = function(e) as.Date(NA))
  if (length(window) != 2 || anyNA(window) || window[1] > window[2]) {
    stop(
      "`onset_window` must be two dates, the first and last day an outbreak ",
      "may begin on, in order.",
      call. = FALSE
    )
  }
  if (window[1] < dates[1] || window[2] > dates[length(dates)]) {
    stop(
      "`onset_window` must lie within the period simulated (", format(dates[1]),
      " to ", format(dates[length(dates)]), ").",
      call. = FALSE
    )
  }
  which(dates >= window[1] & dates <= window[2])
}

#' How often each setting and pathogen is drawn, and how many in a month
#'
#' @param per_month `outbreaks_per_month`: `NULL`, one number, or numbers
#'   named by pathogen.
#' @param pathogens The pathogen of each pair that can be drawn.
#' @param base The weight of each pair when no pathogen is named.
#' @return A list of `weight`, per pair, and `per_month`, the outbreaks
#'   expected in a month over all pairs, or `NULL`.
#' @keywords internal
#' @noRd
episodic_simulation_rates <- function(per_month, pathogens, base) {
  if (is.null(per_month)) {
    return(list(weight = base, per_month = NULL))
  }
  if (!is.numeric(per_month) || length(per_month) == 0 || !all(is.finite(per_month)) ||
    any(per_month < 0) || (is.null(names(per_month)) && length(per_month) != 1)) {
    stop(
      "`outbreaks_per_month` must be one number of 0 or more, or such numbers named by pathogen.",
      call. = FALSE
    )
  }
  if (is.null(names(per_month))) {
    return(list(weight = base, per_month = per_month))
  }
  unknown <- setdiff(names(per_month), pathogens)
  if (length(unknown) > 0 || anyDuplicated(names(per_month)) > 0) {
    stop(
      "`outbreaks_per_month` must name each pathogen once, and only pathogens with ",
      "outbreaks in the settings chosen",
      if (length(unknown) > 0) paste0("; not ", paste0("\"", unknown, "\"", collapse = ", ")), ".",
      call. = FALSE
    )
  }
  if (sum(per_month) == 0) {
    return(list(weight = base, per_month = 0))
  }
  rate <- unname(per_month[pathogens])
  rate[is.na(rate)] <- 0
  list(weight = rate * base / stats::ave(base, pathogens, FUN = sum), per_month = sum(per_month))
}

#' A selection from a fixed set of names, `NULL` for all of them
#' @keywords internal
#' @noRd
episodic_simulation_choice <- function(x, all, name) {
  if (is.null(x)) {
    return(all)
  }
  unknown <- setdiff(x, all)
  if (length(x) == 0 || length(unknown) > 0) {
    stop(
      "`", name, "` must be one or more of ", paste0("\"", all, "\"", collapse = ", "),
      if (length(unknown) > 0) paste0("; not ", paste0("\"", unknown, "\"", collapse = ", ")), ".",
      call. = FALSE
    )
  }
  all[all %in% x]
}

#' Parameters a simulation can draw from, or an error saying what is wrong
#' @keywords internal
#' @noRd
episodic_simulation_check_parameters <- function(parameters, pathogens) {
  numbers <- c(
    "size_q25", "size_median", "size_q75", "size_max",
    "duration_q25", "duration_median", "duration_q75", "duration_size_slope"
  )
  needed <- c("setting", "pathogen", numbers)
  problem <- function(...) {
    stop("`parameters` ", ..., "; see episodic_simulation_parameters().", call. = FALSE)
  }
  if (!is.data.frame(parameters) || nrow(parameters) == 0) {
    problem("must be a data frame")
  }
  missing <- setdiff(needed, names(parameters))
  if (length(missing) > 0) {
    problem("has no column ", paste(missing, collapse = ", "))
  }
  if (!all(parameters$setting %in% names(episodic_simulation_setting_weights))) {
    problem("names an unknown setting")
  }
  if (!all(parameters$pathogen %in% pathogens)) {
    problem("names a pathogen without an endemic background")
  }
  if (anyDuplicated(parameters[c("setting", "pathogen")]) > 0) {
    problem("describes a pathogen twice for one setting")
  }
  parameters$size_max[is.na(parameters$size_max)] <- Inf
  for (column in numbers) {
    if (!is.numeric(parameters[[column]]) || anyNA(parameters[[column]])) {
      problem("must have a number in every row of ", column)
    }
  }
  for (what in c("size", "duration")) {
    q <- as.matrix(parameters[paste0(what, c("_q25", "_median", "_q75"))])
    if (any(q <= 0) || any(q[, 1] > q[, 2]) || any(q[, 2] > q[, 3]) || any(q[, 1] == q[, 3])) {
      problem("must have ", what, " quartiles above 0 and in ascending order")
    }
  }
  if (any(parameters$size_max < pmax(parameters$size_q75, 2))) {
    problem("has a size_max below its third quartile, or below 2")
  }
  parameters
}

#' The lognormal whose outbreaks have these quartiles
#'
#' An outbreak has at least two patients, and at most the largest number
#' reported. The distribution is cut there, which shifts its quartiles, so
#' it is fitted with the cuts in place. Rounding to whole patients makes
#' the cuts 1.5 and `max + 0.5`.
#'
#' @param quartiles The three quartiles.
#' @param max The largest size.
#' @return A list of `meanlog` and `sdlog`.
#' @keywords internal
#' @noRd
episodic_simulation_fit_size <- function(quartiles, max) {
  target <- log(quartiles)
  start <- c(target[2], log((target[3] - target[1]) / (2 * stats::qnorm(0.75))))
  loss <- function(p) {
    q <- episodic_simulation_cut_lognormal(
      c(0.25, 0.5, 0.75), p[1], exp(p[2]), 1.5, max + 0.5
    )
    value <- sum((log(q) - target)^2)
    if (is.finite(value)) value else 1e6
  }
  fit <- stats::optim(start, loss, control = list(reltol = 1e-10, maxit = 1000))
  list(meanlog = fit$par[1], sdlog = exp(fit$par[2]))
}

#' Quantiles of a lognormal cut at both ends
#' @keywords internal
#' @noRd
episodic_simulation_cut_lognormal <- function(p, meanlog, sdlog, low, high) {
  bounds <- stats::plnorm(c(low, high), meanlog, sdlog)
  stats::qlnorm(bounds[1] + p * (bounds[2] - bounds[1]), meanlog, sdlog)
}

#' The cases of a number of outbreaks
#'
#' What an outbreak is, how large, when and for how long is drawn from one
#' part of the random stream, and where its cases are from another, so that
#' a paired simulation of a second region has the same outbreaks at its own
#' places.
#'
#' @param n The number of outbreaks, unless `design$n_expected` says how
#'   many to expect.
#' @param design From `episodic_simulation_design()`.
#' @return Case rows as `episodic_synthetic_case_rows()` makes them, with
#'   `outbreak_id`, `n_patients` (the outbreak's size before confirmation)
#'   and `began_in` (its setting).
#' @keywords internal
#' @noRd
episodic_simulation_outbreak_cases <- function(n, design) {
  pairs <- design$pairs
  draw <- design$draw
  if (!is.null(design$n_expected)) {
    n <- draw("number", stats::rpois(1, design$n_expected))
  }
  rows <- draw("outbreaks", lapply(seq_len(n), function(i) {
    pair <- pairs[sample.int(nrow(pairs), 1, prob = pairs$weight), ]
    n_patients <- as.integer(round(episodic_simulation_cut_lognormal(
      stats::runif(1), pair$size_meanlog, pair$size_sdlog, 1.5, pair$size_max + 0.5
    )))
    day <- episodic_simulation_outbreak_days(n_patients, pair, design)
    at <- draw("places", episodic_synthetic_generated_spread(
      design$places, design$provinces, design$pc_pool, pair$setting, n_patients
    ))
    confirm <- stats::runif(n_patients)
    cases <- draw("places", episodic_synthetic_case_rows(
      patient_key = sprintf("outbreak %d patient %d", i, seq_len(n_patients)),
      # Days past the period are left out below.
      sample_date = design$dates[1] + day - 1,
      pathogen = pair$pathogen,
      institution = at,
      ward = at$ward,
      pc = at$pc,
      sex = sample(c("M", "F"), n_patients, replace = TRUE),
      age = episodic_simulation_ages(at$institution_type)
    ))
    cases$outbreak_id <- rep(sprintf("OB%0*d", max(3L, nchar(n)), i), n_patients)
    cases$n_patients <- n_patients
    cases$began_in <- pair$setting
    within <- day <= length(design$dates)
    keep <- within & confirm < design$confirmed[[pair$pathogen]]
    if (!any(keep)) {
      keep[within][which.min(confirm[within])] <- TRUE
    }
    cases[keep, , drop = FALSE]
  }))
  if (length(rows) == 0) {
    none <- episodic_simulation_no_cases(design$institutions)
    none$outbreak_id <- character(0)
    none$n_patients <- integer(0)
    none$began_in <- character(0)
    return(none)
  }
  do.call(rbind, rows)
}

#' The day of every case of one outbreak
#'
#' Without an onset window an outbreak falls wholly within the period: its
#' length is cut at the period's, and it begins early enough to end in
#' time. Within a window it begins when the season says, and what falls
#' after the period is still to come. Of an outbreak the period would hold
#' only one case of, nothing can be seen that is an outbreak: its days are
#' drawn once more, to fall wholly within the period.
#'
#' @param n_patients The outbreak's size.
#' @param pair Its row of `design$pairs`.
#' @param design From `episodic_simulation_design()`.
#' @return Days as positions in `design$dates`, the first case first; past
#'   its length for a case after the period.
#' @keywords internal
#' @noRd
episodic_simulation_outbreak_days <- function(n_patients, pair, design) {
  last <- length(design$dates)
  draw_days <- function(starts, whole) {
    longest <- if (whole) last - starts[1] + 1 else last
    # Days from the first case to the last.
    span <- as.integer(round(episodic_simulation_cut_lognormal(
      stats::runif(1),
      pair$duration_meanlog + pair$duration_size_slope * log(n_patients / pair$size_median),
      pair$duration_sdlog, 0, longest - 0.5
    )))
    if (whole) {
      starts <- starts[starts <= last - span]
    }
    onset <- starts[sample.int(length(starts), 1, prob = design$curves[starts, pair$pathogen])]
    shape <- stats::runif(2, 1, 3)
    between <- floor((span + 1) * stats::rbeta(n_patients - 2L, shape[1], shape[2]))
    # The first row is where the outbreak begins, so it has the first day.
    later <- c(span, between)
    onset + c(0, later[sample.int(length(later))])
  }
  if (is.null(design$onsets)) {
    return(draw_days(seq_len(last), whole = TRUE))
  }
  day <- draw_days(design$onsets, whole = FALSE)
  if (sum(day <= last) < 2) {
    day <- draw_days(design$onsets, whole = TRUE)
  }
  day
}

#' The endemic cases around the outbreaks
#'
#' Each case on a day and of a pathogen drawn in proportion to the expected
#' counts: `n` of them, or, for the pathogens' own volume, a count per day
#' and pathogen from a Poisson distribution with the expected count as its
#' mean. Overdispersion multiplies every expected count by a gamma variable
#' with mean 1, which makes those counts negative binomial.
#'
#' @param n The number of cases, or `NULL` for the pathogens' own volume.
#' @param expected Expected counts, days by pathogens.
#' @param design From `episodic_simulation_design()`.
#' @return Case rows, with `outbreak_id` `NA`.
#' @keywords internal
#' @noRd
episodic_simulation_background_cases <- function(n, expected, design) {
  size <- design$baseline$overdispersion
  if (!is.null(size)) {
    expected <- expected * stats::rgamma(length(expected), shape = size, rate = size)
  }
  if (is.null(n)) {
    cell <- rep.int(seq_along(expected), stats::rpois(length(expected), expected))
    n <- length(cell)
  } else {
    cell <- if (n == 0) integer(0) else sample.int(length(expected), n, replace = TRUE, prob = expected)
  }
  if (n == 0) {
    out <- episodic_simulation_no_cases(design$institutions)
    out$outbreak_id <- character(0)
    return(out)
  }
  day <- (cell - 1L) %% nrow(expected) + 1L
  pathogen <- colnames(expected)[(cell - 1L) %/% nrow(expected) + 1L]
  institutions <- design$institutions
  at <- institutions[sample.int(nrow(institutions), n, replace = TRUE, prob = institutions$weight), ]
  pc <- design$pc_pool[sample.int(length(design$pc_pool), n, replace = TRUE)]
  is_ltc <- at$institution_type == "ltc_institution"
  pc[is_ltc] <- episodic_synthetic_ltc_pc(at$institution_key[is_ltc], design$places, design$pc_pool)
  for (province in design$provinces) {
    here <- which(at$institution_key %in% province$municipalities)
    pc[here] <- province$pc[sample.int(length(province$pc), length(here), replace = TRUE)]
  }
  # A pool of three times the cases of each pathogen leaves about one case
  # in six a repeat of a patient already in the data.
  size <- as.vector(table(pathogen)[pathogen])
  patient_key <- paste(pathogen, ceiling(stats::runif(n) * pmax(3 * size, 10)))
  cases <- episodic_synthetic_case_rows(
    patient_key = patient_key,
    sample_date = design$dates[day],
    pathogen = pathogen,
    institution = at,
    ward = episodic_synthetic_ward_draw(at),
    pc = pc,
    sex = sample(c("M", "F"), n, replace = TRUE),
    age = episodic_simulation_ages(at$institution_type)
  )
  # A patient found twice is the same person at the same place.
  same <- setdiff(names(cases), c("patient_key", "sample_date", "receipt_date", "pathogen"))
  cases[same] <- cases[match(patient_key, patient_key), same]
  cases$outbreak_id <- NA_character_
  cases
}

#' No cases, in the shape of cases
#' @keywords internal
#' @noRd
episodic_simulation_no_cases <- function(institutions) {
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
}

#' Ages by kind of institution, the same for background and outbreaks
#' @param type The `institution_type` of each case.
#' @return Whole years.
#' @keywords internal
#' @noRd
episodic_simulation_ages <- function(type) {
  centre <- c(hospital = 65, ltc_institution = 84, gp_municipality = 40)[type]
  spread <- c(hospital = 20, ltc_institution = 7, gp_municipality = 25)[type]
  centre[is.na(centre)] <- 40
  spread[is.na(spread)] <- 25
  unname(pmin(pmax(round(stats::rnorm(length(type), centre, spread)), 0), 101))
}
