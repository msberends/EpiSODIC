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

all_detectors <- c("farrington", "cusum", "same_place", "rare_trigger", "mem")
all_languages <- c("en", "nl", "de", "fr", "es", "hi", "zh", "ar")

test_that("every detector a run can store has a name, a type and an explanation", {
  registered <- vapply(episodic_detector_register(), `[[`, character(1), "detector")
  expect_setequal(registered, all_detectors)
  # The detectors as the code writes them, so that a detector added later
  # cannot reach a screen under its stored name.
  code <- unlist(lapply(
    list.files(file.path(testthat::test_path(), "..", "..", "R"), "^detect_.*[.]R$", full.names = TRUE),
    readLines,
    warn = FALSE
  ))
  skip_if(length(code) == 0, "package sources not available")
  written <- unique(sub(
    '.*detector = "([a-z_]+)".*', "\\1",
    grep('^ +detector = "[a-z_]+"', code, value = TRUE)
  ))
  expect_setequal(written, registered)
  for (lang in all_languages) {
    for (entry in episodic_detector_register()) {
      html <- as.character(episodic_ui_detector_entry(entry, episodic_config_resolve(NA), lang = lang))
      expect_false(grepl("[[", html, fixed = TRUE))
      expect_false(grepl("[{][a-z_]+[}]", html))
    }
  }
})

test_that("the CUSUM explanation spells out the abbreviation in every language", {
  cusum <- Filter(function(d) identical(d$detector, "cusum"), episodic_detector_register())[[1]]
  for (lang in all_languages) {
    html <- as.character(episodic_ui_detector_entry(cusum, NULL, lang = lang))
    expect_true(grepl("CUSUM[^<]*cumulative sum", html), info = lang)
  }
})

test_that("method names are the same in every language, and the rules are translated", {
  expect_equal(
    episodic_detector_label(all_detectors, lang = "en"),
    c("Farrington", "CUSUM", "Same Place", "Rare", "MEM")
  )
  expect_equal(
    episodic_detector_label(all_detectors, lang = "nl"),
    c("Farrington", "CUSUM", "Zelfde plek", "Zeldzaam", "MEM")
  )
  for (lang in all_languages) {
    expect_equal(
      episodic_detector_label(c("farrington", "cusum", "mem"), lang = lang),
      c("Farrington", "CUSUM", "MEM")
    )
  }
})

test_that("a detector this version does not know keeps its stored name, escaped", {
  expect_equal(episodic_detector_label(c("mem", "later_one"), lang = "en"), c("MEM", "later_one"))
  expect_equal(episodic_ui_detector_names("a&b<c>", lang = "en"), "a&amp;b&lt;c&gt;")
  expect_false(grepl("<c>", episodic_ui_detector_links("a&b<c>", lang = "en"), fixed = TRUE))
})

test_that("detectors are joined by the language's own 'and'", {
  expect_equal(episodic_ui_detector_names(character(0), lang = "en"), "")
  expect_equal(episodic_ui_detector_names("cusum", lang = "en"), "CUSUM")
  expect_equal(episodic_ui_detector_names(c("cusum", "same_place"), lang = "en"), "CUSUM and Same Place")
  expect_equal(
    episodic_ui_detector_names(c("farrington", "cusum", "same_place"), lang = "en"),
    "Farrington, CUSUM, and Same Place"
  )
  expect_equal(
    episodic_ui_detector_names(c("farrington", "cusum", "same_place"), lang = "nl"),
    "Farrington, CUSUM en Zelfde plek"
  )
})

test_that("a detector's name is a button that says which detector it opens", {
  html <- episodic_ui_detector_links(c("farrington", "same_place"), lang = "en")
  expect_true(grepl('data-episodic-detector="farrington"', html, fixed = TRUE))
  expect_true(grepl('data-episodic-detector="same_place"', html, fixed = TRUE))
  expect_true(grepl("</button> and <button", html, fixed = TRUE))
  expect_false(grepl("<code>", html, fixed = TRUE))
})

test_that("the modal holds every detector and marks only the one that was clicked", {
  html <- as.character(episodic_ui_detectors_modal(
    episodic_config_resolve(NA),
    selected = "cusum", lang = "en"
  ))
  for (detector in all_detectors) {
    expect_true(grepl(sprintf('data-episodic-detector-entry="%s"', detector), html, fixed = TRUE))
  }
  expect_equal(lengths(regmatches(html, gregexpr('aria-current="true"', html, fixed = TRUE))), 1L)
  expect_match(html, 'data-episodic-detector-entry="cusum" aria-current="true"', fixed = TRUE)
  expect_false(grepl("activity_run_detail", html, fixed = TRUE))
})

test_that("the modal opened from a run offers the way back to that run", {
  html <- as.character(episodic_ui_detectors_modal(
    episodic_config_resolve(NA),
    selected = "mem", run_id = 12L, lang = "en"
  ))
  expect_true(grepl("Back to detection run 12", html, fixed = TRUE))
  expect_true(grepl("activity_run_detail", html, fixed = TRUE))
})

test_that("the modal says whether Farrington is configured as the improved method", {
  farrington <- episodic_detector_register()[[1]]
  config <- episodic_config_resolve(NA)
  expect_equal(episodic_farrington_improved_diff(config), character(0))
  html <- as.character(episodic_ui_detector_entry(farrington, config, lang = "en"))
  expect_true(grepl("This instance uses the improved method", html, fixed = TRUE))

  config$farrington$noPeriods <- 1L
  config$farrington$thresholdMethod <- "delta"
  expect_equal(episodic_farrington_improved_diff(config), c("noPeriods", "thresholdMethod"))
  html <- as.character(episodic_ui_detector_entry(farrington, config, lang = "en"))
  expect_true(grepl("does not use the improved method", html, fixed = TRUE))
  expect_true(grepl("noPeriods and thresholdMethod", html, fixed = TRUE))

  # The level and the years of reference are choices within the method.
  config <- episodic_config_resolve(NA)
  config$farrington$alpha <- 0.05
  config$farrington$b <- 5L
  expect_equal(episodic_farrington_improved_diff(config), character(0))
})

test_that("the example settings in the configuration file are what they are said to be", {
  path <- system.file("config", "episodic_default_config.yaml", package = "EpiSODIC")
  lines <- readLines(path, warn = FALSE)
  example <- function(after) {
    from <- grep(after, lines, fixed = TRUE)
    expect_length(from, 1L)
    block <- lines[seq(from, length(lines))]
    start <- which(block == "# farrington:")[1]
    end <- start + which(!grepl("^#   ", block[-seq_len(start)]))[1] - 1L
    yaml::yaml.load(paste(sub("^# ", "", block[start:end]), collapse = "\n"))
  }
  improved <- example("To set it so in a configuration that changed it")
  original <- example("To set it as the original method")
  config <- episodic_config_resolve(NA)
  expect_setequal(names(improved$farrington), names(episodic_farrington_improved_settings()))
  expect_true(all(names(original$farrington) %in% names(config$farrington)))

  config$farrington[names(original$farrington)] <- original$farrington
  expect_gt(length(episodic_farrington_improved_diff(config)), 0L)
  config$farrington[names(improved$farrington)] <- improved$farrington
  expect_equal(episodic_farrington_improved_diff(config), character(0))
})

test_that("the modal states the instance's own settings, not the shipped ones", {
  config <- episodic_config_resolve(NA)
  fires <- function(detector) {
    paste(episodic_ui_detector_fires(detector, config, lang = "en"), collapse = " ")
  }
  expect_true(grepl("At least 3 cases of the same pathogen at the same place within 14 days", fires("same_place"), fixed = TRUE))
  expect_true(grepl("(3 cases, 7 days)", fires("same_place"), fixed = TRUE))
  # An override that repeats the default is no difference.
  expect_false(grepl("MRSA", fires("same_place"), fixed = TRUE))
  expect_true(grepl("clearly more cases than usual", fires("same_place"), fixed = TRUE))
  expect_true(grepl("156 weeks of history", fires("farrington"), fixed = TRUE))
  expect_true(grepl("about 1% of weeks", fires("farrington"), fixed = TRUE))
  expect_false(grepl("only when CUSUM", fires("farrington"), fixed = TRUE))

  config$same_place$default_n_cases <- 5L
  config$same_place$expected$method <- "none"
  config$farrington$b <- 4L
  config$farrington$alpha <- 0.005
  config$farrington$require_cusum_levels <- list("pathogen_region")
  config$mem$in_season_expectation <- "high"
  config$rare_trigger$pathogens <- list()
  expect_true(grepl("At least 5 cases", fires("same_place"), fixed = TRUE))
  expect_false(grepl("clearly more cases than usual", fires("same_place"), fixed = TRUE))
  expect_true(grepl("260 weeks of history", fires("farrington"), fixed = TRUE))
  expect_true(grepl("about 0.5% of weeks", fires("farrington"), fixed = TRUE))
  expect_true(grepl("only when CUSUM fires as well: L5", fires("farrington"), fixed = TRUE))
  expect_true(grepl("this intensity upwards: High", fires("farrington"), fixed = TRUE))
  expect_true(grepl("this intensity upwards: High", fires("cusum"), fixed = TRUE))
  expect_true(grepl("on the list: none", fires("rare_trigger"), fixed = TRUE))
  config$mem$enabled <- FALSE
  expect_false(grepl("this intensity upwards", fires("farrington"), fixed = TRUE))
})

test_that("a detector that is switched off says so", {
  config <- episodic_config_resolve(NA)
  mem <- episodic_detector_register()[[5]]
  expect_false(grepl("Switched off", as.character(episodic_ui_detector_entry(mem, config, lang = "en")), fixed = TRUE))
  config$mem$enabled <- FALSE
  expect_true(grepl("Switched off", as.character(episodic_ui_detector_entry(mem, config, lang = "en")), fixed = TRUE))
})

test_that("an unreadable configuration is named, and the explanations still stand", {
  html <- as.character(episodic_ui_detectors_modal(simpleError("no such file"), selected = "mem", lang = "en"))
  expect_true(grepl("could not be read: no such file", html, fixed = TRUE))
  expect_true(grepl("Moving Epidemic Method", html, fixed = TRUE))
  expect_false(grepl("When it fires", html, fixed = TRUE))
})

test_that("no screen renders a detector's stored name in code style", {
  sources <- list.files(file.path(testthat::test_path(), "..", "..", "R"), "^app_.*[.]R$", full.names = TRUE)
  skip_if(length(sources) == 0, "package sources not available")
  code <- unlist(lapply(sources, readLines, warn = FALSE))
  expect_length(grep("code_join\\((obj|settings|row)[$]detector", code), 0L)
  for (lang in all_languages) {
    text <- unlist(episodic_i18n_load(lang))
    expect_length(grep("<code>(farrington|cusum|same_place|rare_trigger|mem)", text), 0L)
  }
})

test_that("MEM is explained by the start and the end of an epidemic alike", {
  config <- episodic_config_resolve(NA)
  fires <- paste(as.character(episodic_ui_detector_fires("mem", config, lang = "en")), collapse = " ")
  expect_true(grepl("Start: ", fires, fixed = TRUE))
  expect_true(grepl("End: ", fires, fixed = TRUE))
  expect_true(grepl("closed automatically", fires, fixed = TRUE))
})

test_that("each detector says what its own detections must reach to open a dossier", {
  config <- episodic_config_resolve(NA)
  floor <- function(detector) episodic_ui_detector_floor(detector, config, lang = "en")
  expect_match(floor("farrington"), "at least 3 cases above the threshold and at least 1.5 times", fixed = TRUE)
  expect_match(floor("cusum"), "must also be at least 1.5 times the expected", fixed = TRUE)
  expect_match(floor("same_place"), "With such a history, a new outbreak opens only from 1.5 times", fixed = TRUE)
  expect_null(floor("rare_trigger"))

  # What is said follows what each detector records.
  records <- list(
    farrington = c(expected = 2, upperbound = 5),
    cusum = c(expected = 2, upperbound = NA),
    mem = c(expected = NA, upperbound = 5),
    rare_trigger = c(expected = NA, upperbound = NA)
  )
  for (detector in names(records)) {
    held <- !all(is.na(records[[detector]])) && !detector %in% episodic_season_detectors
    expect_equal(!is.null(floor(detector)), held, info = detector)
  }

  config$same_place$expected$method <- "none"
  expect_null(floor("same_place"))
  config$effect_size_floor["min_ratio_observed_expected"] <- list(NULL)
  expect_match(floor("farrington"), "must also be at least 3 cases above the threshold.", fixed = TRUE)
  expect_null(floor("cusum"))
  config$effect_size_floor$min_excess_over_upperbound <- NA
  expect_null(floor("farrington"))
})
