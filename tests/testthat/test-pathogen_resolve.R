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


# Resolving pathogen names: only a literal match, or an admin's decision,
# counts a name as a pathogen; everything else is held with a suggestion.

pathogen_test_admin <- function(con, username = "admin1") {
  episodic_db_app_user_insert(con, username, "Admin One", "a@example.org", "hash", is_admin = TRUE)
}

test_that("a name is matched on letter case, spacing, hyphens and underscores alone", {
  expect_equal(
    episodic_pathogen_key(c("Influenza A-virus", " influenza_a  VIRUS ", NA)),
    c("influenza a virus", "influenza a virus", NA)
  )
})

test_that("the shipped catalogue gives every name and alias to one pathogen only", {
  catalogue <- episodic_pathogen_catalogue()
  ids <- catalogue$pathogens$id
  expect_false(anyDuplicated(ids) > 0)
  expect_true(all(catalogue$aliases$id %in% ids))
  keys <- data.frame(
    key = episodic_pathogen_key(c(catalogue$pathogens$name, catalogue$aliases$alias)),
    id = c(ids, catalogue$aliases$id)
  )
  keys <- unique(keys)
  expect_false(anyDuplicated(keys$key) > 0)
})

test_that("no catalogue name or alias is also a name in AMR", {
  catalogue <- episodic_pathogen_catalogue()
  keys <- episodic_pathogen_key(c(catalogue$pathogens$name, catalogue$aliases$alias))
  expect_length(intersect(keys, episodic_pathogen_amr_keys()$key), 0)
})

test_that("every catalogue parent is a catalogue entry or an AMR code", {
  pathogens <- episodic_pathogen_catalogue()$pathogens
  parents <- unlist(strsplit(stats::na.omit(pathogens$parent), "|", fixed = TRUE))
  expect_true(all(parents %in% c(pathogens$id, as.character(AMR::microorganisms$mo))))
})

test_that("every test of a routine diagnostic virology panel gets a suggestion, and none is resolved on its own", {
  panel <- testthat::test_path("..", "..", "data-raw", "virus_tests_dutch_lab.txt")
  skip_if_not(file.exists(panel), "the panel file is only in the source tree")
  names <- unique(readLines(panel, warn = FALSE))
  resolved <- episodic_pathogen_resolve(names)
  expect_true(all(resolved$status == "held"))
  # One test, influenza typing by sequencing, names no type, and the
  # catalogue has no single influenza virus to suggest.
  expect_lte(sum(is.na(resolved$suggestion_id)), 1)
})

test_that("catalogue names, aliases and AMR names resolve on their own, to the name the pathogen has now", {
  resolved <- episodic_pathogen_resolve(c(
    "MRSA", "Norovirus", "RSV", "Escherichia coli", "Candida auris", "Mycoplasma pneumoniae"
  ))
  expect_true(all(resolved$status == "resolved"))
  expect_equal(
    resolved$method,
    c("catalogue", "catalogue", "catalogue", "amr", "amr", "amr")
  )
  expect_equal(
    resolved$pathogen,
    c(
      "Methicillin-resistant Staphylococcus aureus", "Norovirus",
      "Human respiratory syncytial virus", "Escherichia coli",
      "Candidozyma auris", "Mycoplasmoides pneumoniae"
    )
  )
  # The former name is what was matched, the current one what is counted.
  expect_equal(resolved$matched_id[5], "F_CANDD_AURS")
  expect_equal(resolved$pathogen_id[5], "F_CNDDZ_AURS")
})

test_that("an approximate name is held with a suggestion, never resolved: a species is not its resistance group", {
  resolved <- episodic_pathogen_resolve(c("S. aureus MRSA", "E. coli", "Mazelenvirus IgM (CLIA)"))
  expect_true(all(resolved$status == "held"))
  expect_true(all(is.na(resolved$pathogen_id)))
  expect_equal(resolved$suggestion_id, c("G_MRSA", "B_ESCHR_COLI", "V_MEV"))
  # AMR's score where AMR suggested, none where the catalogue did.
  expect_true(is.na(resolved$suggestion_score[1]))
  expect_true(resolved$suggestion_score[2] > 0 && resolved$suggestion_score[2] <= 1)
})

test_that("a held name whose suggestion is on the rare-trigger list is urgent", {
  resolved <- episodic_pathogen_resolve(
    c("Mazelenvirus IgM", "Norovirus RNA"),
    rare = c("Measles virus")
  )
  expect_equal(resolved$urgent, c(TRUE, FALSE))
})

test_that("an admin's decision resolves a name, can make it not a pathogen, and can be withdrawn", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  admin <- pathogen_test_admin(con)
  episodic_pathogen_decision_record(con, "E. coli", pathogen = "Escherichia coli", user_id = admin)
  episodic_pathogen_decision_record(con, "Geen groei", decision = "not_pathogen", user_id = admin)
  resolved <- episodic_pathogen_resolve(c("e. coli", "Geen groei"), con = con)
  expect_equal(resolved$status, c("resolved", "excluded"))
  expect_equal(resolved$method, c("decision", "not_pathogen"))
  expect_equal(resolved$pathogen_id[1], "B_ESCHR_COLI")

  episodic_pathogen_decision_record(con, "E. coli", decision = "review", user_id = admin)
  expect_equal(episodic_pathogen_resolve("E. coli", con = con)$status, "held")
})

test_that("a decision must name a known pathogen, by id or by a name that resolves literally", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  admin <- pathogen_test_admin(con)
  expect_error(
    episodic_pathogen_decision_record(con, "E. coli", pathogen = "E. coli", user_id = admin),
    "neither a pathogen id nor a name"
  )
  expect_error(
    episodic_pathogen_decision_record(con, "E. coli", user_id = admin),
    "must say which"
  )
  id <- episodic_pathogen_decision_record(con, "E. coli", pathogen = "B_ESCHR_COLI", user_id = admin)
  expect_true(id > 0)
})

test_that("a pathogen an admin adds gets an id of its own and resolves its own name", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  admin <- pathogen_test_admin(con)
  id <- episodic_pathogen_custom_record(
    con, "Local outbreak strain X",
    user_id = admin, parent = "Escherichia coli"
  )
  expect_match(id, "^L_[0-9]+$")
  resolved <- episodic_pathogen_resolve("local outbreak strain x", con = con)
  expect_equal(resolved$status, "resolved")
  expect_equal(resolved$method, "custom")
  expect_equal(resolved$pathogen_id, id)
  expect_equal(episodic_pathogen_custom(con)$parent_id, "B_ESCHR_COLI")
  expect_error(
    episodic_pathogen_custom_record(con, "Escherichia coli", user_id = admin),
    "already a known pathogen"
  )
})

test_that("the console functions act only for an active admin", {
  path <- episodic_test_db_path()
  con <- episodic_db_connect(path)
  episodic_db_app_user_insert(con, "viewer1", "View Er", "v@example.org", "hash", role = "viewer")
  pathogen_test_admin(con)
  DBI::dbDisconnect(con)
  expect_error(
    episodic_pathogen_decide(path, name = "E. coli", pathogen = "B_ESCHR_COLI", username = "viewer1"),
    "not an active admin"
  )
  expect_error(
    episodic_pathogen_decide(path, name = "E. coli", pathogen = "B_ESCHR_COLI", username = "nobody"),
    "No account"
  )
  episodic_pathogen_decide(path, name = "E. coli", pathogen = "B_ESCHR_COLI", username = "admin1")
  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con))
  expect_equal(episodic_pathogen_decisions(con)$pathogen_id, "B_ESCHR_COLI")
})

test_that("a configuration naming a pathogen that does not resolve, or one pathogen twice, stops", {
  expect_error(
    episodic_pathogen_config_names(c("Norovirus", "Some bug"), where = "The list"),
    "The list names 1 pathogen\\(s\\) that do not resolve.*Some bug"
  )
  config <- list(rare_trigger = list(pathogens = list("Candida auris")))
  pathogen_config <- data.frame(pathogen = c("MRSA", "Methicillin-resistant Staphylococcus aureus"))
  expect_error(
    episodic_pathogen_config_apply(config, pathogen_config),
    "names one pathogen more than once"
  )
  applied <- episodic_pathogen_config_apply(config, pathogen_config[1, , drop = FALSE])
  expect_equal(applied$config$rare_trigger$pathogens, "Candidozyma auris")
  expect_equal(applied$pathogen_config$pathogen, "Methicillin-resistant Staphylococcus aureus")
})

test_that("the shipped pathogen configuration and rare-trigger list resolve in full", {
  config <- episodic_config_resolve(NA)
  pathogen_config <- episodic_pathogen_config_resolve(NA)
  applied <- episodic_pathogen_config_apply(config, pathogen_config)
  expect_equal(nrow(applied$pathogen_config), nrow(pathogen_config))
  expect_false(anyNA(applied$config$rare_trigger$pathogens))
})

test_that("the settings of a genus, complex or virus reach what lies within it, unless it has its own", {
  config <- episodic_config_resolve(NA)
  pathogen_config <- episodic_pathogen_config_resolve(NA)
  present <- episodic_pathogen_resolve(c(
    "Legionella pneumophila", "Mycobacterium tuberculosis", "Norovirus GII",
    "Klebsiella pneumoniae", "MRSA", "Some bug"
  ))
  applied <- episodic_pathogen_config_apply(config, pathogen_config, present = present)
  settings <- applied$pathogen_config
  rules <- applied$config$same_place$overrides
  row <- function(name) {
    out <- settings[settings$pathogen == name, setdiff(names(settings), "pathogen")]
    rownames(out) <- NULL
    out
  }
  expect_equal(row("Legionella pneumophila"), row("Legionella"))
  expect_equal(row("Mycobacterium tuberculosis"), row("Mycobacterium tuberculosis complex"))
  expect_equal(row("Norovirus genogroup II"), row("Norovirus"))
  expect_equal(rules[["Legionella pneumophila"]], rules[["Legionella"]])
  expect_equal(rules[["Norovirus genogroup II"]], rules[["Norovirus"]])
  # One that lies within nothing listed gets no settings, one listed keeps its own.
  expect_equal(nrow(settings), nrow(pathogen_config) + 3)
  expect_false("Klebsiella pneumoniae" %in% names(rules))

  own <- pathogen_config[pathogen_config$pathogen == "Legionella", ]
  own$pathogen <- "Legionella pneumophila"
  own$episode_days <- 99
  applied <- episodic_pathogen_config_apply(
    config, rbind(pathogen_config, own),
    present = present
  )
  settings <- applied$pathogen_config
  expect_equal(settings$episode_days[settings$pathogen == "Legionella pneumophila"], 99)
})

test_that("a virus name stays upright, a bacterial species not", {
  expect_equal(
    episodic_ui_italicise_taxon(c("Norovirus", "Influenza A virus", "Escherichia coli")),
    c("Norovirus", "Influenza A virus", "<i>Escherichia coli</i>")
  )
})

test_that("a virus is shown in title case, without Human but where the field keeps it", {
  expect_equal(
    episodic_pathogen_display_name(c(
      "Human respiratory syncytial virus", "Human metapneumovirus", "Human parainfluenza virus 3",
      "Human immunodeficiency virus 1", "Varicella-zoster virus", "Rhinovirus/enterovirus",
      "Human adenovirus", "Seasonal human coronavirus", "Human coronavirus 229E",
      "Human herpesvirus 6", "Human T-lymphotropic virus 1", "Human cytomegalovirus",
      "Methicillin-resistant Staphylococcus aureus", "Escherichia coli", NA
    )),
    c(
      "Respiratory syncytial virus", "Human metapneumovirus", "Parainfluenza virus 3",
      "Human immunodeficiency virus 1", "Varicella-zoster virus", "Rhinovirus/enterovirus",
      "Adenovirus", "Seasonal coronavirus", "Coronavirus 229E",
      "Human herpesvirus 6", "Human T-lymphotropic virus 1", "Cytomegalovirus",
      "Methicillin-resistant Staphylococcus aureus", "Escherichia coli", NA
    )
  )
})

test_that("every pathogen in EpiSODIC's catalogue has a name in every language, and a short name where English has one", {
  ids <- episodic_pathogen_catalogue()$pathogens$id
  for (lang in c("en", "ar", "nl", "fr", "de", "hi", "zh", "es")) {
    table <- episodic_i18n_load(lang)
    expect_true(all(paste0("pathogen.name.", ids) %in% names(table)), info = lang)
    shorts <- grep("^pathogen[.]short[.]", names(table), value = TRUE)
    expect_true(all(sub("^pathogen[.]short[.]", "", shorts) %in% ids), info = lang)
    expect_setequal(shorts, grep("^pathogen[.]short[.]", names(episodic_i18n_load("en")), value = TRUE))
  }
})

test_that("a pathogen is shown in the reader's language: the catalogue by its translation, AMR's taxa by AMR", {
  stored <- c(
    "Human respiratory syncytial virus", "Measles virus", "Methicillin-resistant Staphylococcus aureus",
    "Streptococcus Group A", "Escherichia coli"
  )
  expect_equal(
    episodic_pathogen_display_name(stored, lang = "nl"),
    c(
      "Respiratoir syncytieel virus", "Mazelenvirus", "Meticilline-resistente Staphylococcus aureus",
      AMR::mo_fullname("B_STRPT_GRPA", language = "nl"), "Escherichia coli"
    )
  )
  expect_equal(
    episodic_ov_short_name(stored, lang = "fr"),
    c(
      "VRS", "Virus de la rougeole", "SARM",
      AMR::mo_shortname("B_STRPT_GRPA", language = "fr"), "E. coli"
    )
  )
  expect_equal(episodic_ov_short_name("Coagulase-negative Staphylococcus (CoNS)", lang = "de"), "KNS")
  # A marker stays as it is, the species behind it is translated; a name
  # EpiSODIC does not know, such as one an admin added, is shown as stored.
  expect_equal(
    episodic_pathogen_display_name(c("NDM-Escherichia coli", "Our own pathogen", NA), lang = "zh"),
    c("NDM-Escherichia coli", "Our own pathogen", NA)
  )
  # A former name stays itself, and so does a name already translated, so
  # that it can pass twice.
  expect_equal(episodic_pathogen_display_name("Mycoplasma pneumoniae", lang = "nl"), "Mycoplasma pneumoniae")
  expect_equal(episodic_ov_short_name("Clostridium difficile", lang = "nl"), "C. difficile")
  expect_equal(episodic_pathogen_display_name("Mazelenvirus", lang = "nl"), "Mazelenvirus")
  expect_equal(
    episodic_ui_italicise_taxon("Methicillin-resistant Staphylococcus aureus", lang = "es"),
    "<i>Staphylococcus aureus</i> resistente a la meticilina"
  )
})

test_that("a pathogen's title puts its abbreviation in front only where it is one, in the reader's language", {
  title <- function(pathogen, lang) as.character(episodic_ui_pathogen_title(pathogen, lang = lang))
  expect_match(title("Human respiratory syncytial virus", "fr"), "VRS</span>.*Virus respiratoire syncytial")
  expect_match(title("Methicillin-resistant Staphylococcus aureus", "en"), "MRSA</span>")
  # A short name the full name begins with is not repeated in front of it.
  expect_false(grepl("episodic-pv-abbr", title("Influenza A virus", "zh"), fixed = TRUE))
  expect_false(grepl("episodic-pv-abbr", title("Dengue virus", "en"), fixed = TRUE))
})

test_that("the translated names are for display only: resolution matches none of them", {
  sources <- unlist(lapply(
    list.files(file.path(testthat::test_path(), "..", "..", "R"), "^(pathogen|detect|cases|cron)_.*[.]R$", full.names = TRUE),
    readLines,
    warn = FALSE
  ))
  skip_if(length(sources) == 0, "package sources not available")
  expect_false(any(grepl("pathogen[.](name|short)[.]|episodic_pathogen_display_name|episodic_ov_short_name", sources)))
  translated <- episodic_tr("pathogen.name.V_HRSV", lang = "zh")
  expect_equal(episodic_pathogen_resolve(translated)$status, "held")
})

test_that("a former name is the latest synonym older than the accepted name, never a later one folded into it", {
  former <- episodic_pathogen_former_name(c(
    "Mycoplasmoides pneumoniae", # Mycoplasma pneumoniae, 1963, before 2018
    "Clostridioides difficile",
    "Staphylococcus aureus", # S. roterodami (2021) is later, not a former name
    "Norovirus", # catalogue: no former name
    NA
  ))
  expect_identical(former, c(
    "Mycoplasma pneumoniae", "Clostridium difficile", NA, NA, NA
  ))
})

test_that("the former-name line is shown only for a pathogen that has one, in the reader's language", {
  line <- episodic_ui_pathogen_formerly("Mycoplasmoides pneumoniae", lang = "nl")
  html <- as.character(line)
  expect_match(html, "voorheen <i>Mycoplasma pneumoniae</i>", fixed = TRUE)
  expect_match(html, "episodic-dossier-formerly", fixed = TRUE)
  expect_null(episodic_ui_pathogen_formerly("Staphylococcus aureus", lang = "en"))
  expect_null(episodic_ui_pathogen_formerly("Influenza A virus", lang = "en"))
})

test_that("a chart's y axis ends on a round number at most a quarter above its highest week", {
  for (max in c(1, 5, 9, 20, 63, 77, 106, 146, 1000)) {
    b <- episodic_ui_axis_breaks(max)
    expect_equal(b[1], 0L)
    expect_gte(b[length(b)], max)
    expect_lte(b[length(b)], max(max * 1.25, 5))
    expect_true(length(unique(diff(b))) == 1)
  }
  expect_equal(episodic_ui_axis_breaks(106), c(0L, 40L, 80L, 120L))
  expect_equal(episodic_ui_axis_breaks(63), c(0L, 25L, 50L, 75L))
  expect_equal(episodic_ui_axis_breaks(0), 0:4)
})

test_that("where no axis top is within a quarter, the axis still has four to seven breaks", {
  expect_equal(episodic_ui_axis_breaks(19), c(0L, 5L, 10L, 15L, 20L, 25L))
  for (max in 0:500) {
    expect_lte(length(episodic_ui_axis_breaks(max)), 7)
  }
})
