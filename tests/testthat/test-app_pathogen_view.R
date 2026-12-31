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

# The Pathogens screen: what it counts must be what the case table holds,
# and its headline may say only what its approved rules allow
# (ui-redesign/pathogens_headline_rules.md): a season has started only
# when an assessor declared it, and an unassessed signal is a
# signal.

pv_run_date <- as.Date("2025-01-20")

# A pathogen summarised as a run would, from weekly counts on Mondays:
# two cases every week from 2022 on, and `season` for the weeks of the
# 2024/2025 season (anchor week 40, from 2024-09-30) up to the last
# complete week, 2025-01-13.
pv_setup <- function(season = c(rep(2L, 13), 3L, 10L, 20L),
                     pre = 8, post = 6,
                     band = "low",
                     typical_onset = 51L,
                     seasonal = TRUE) {
  s <- app_read_setup()
  con <- s$con
  geography <- episodic_geography_config(episodic_test_config())
  pid <- test_pathogen_id("Influenza A virus")
  stream_id <- episodic_db_stream_upsert(
    con,
    stream_key = episodic_stream_key("pathogen_region", pid, region_code = geography$region_code),
    level = "pathogen_region",
    pathogen = "Influenza A virus",
    region_code = geography$region_code,
    observed_date = "2022-01-03",
    pathogen_id = pid
  )
  run_id <- episodic_db_run_start(con, "host", "account")
  mondays <- seq(as.Date("2022-01-03"), as.Date("2025-01-13"), by = 7)
  n <- rep(2L, length(mondays))
  season_mondays <- seq(as.Date("2024-09-30"), by = 7, length.out = length(season))
  n[match(season_mondays, mondays)] <- season
  keep <- n > 0
  episodic_db_write_many(
    con,
    "episodic_cache_stream_day",
    c("stream_id", "run_id", "sample_day", "first_seen_run", "n_cases"),
    data.frame(stream_id = stream_id, run_id = run_id, sample_day = as.integer(mondays[keep]), first_seen_run = run_id, n_cases = n[keep])
  )
  episodic_db_write_many(
    con,
    "episodic_cache_pathogen_week",
    c("stream_id", "run_id", "week_day", "part", "part_key", "n_cases"),
    data.frame(
      stream_id = stream_id, run_id = run_id, week_day = as.integer(as.Date("2025-01-13")),
      part = c("care_line", "age_sex", "area", "institution"),
      part_key = c("second", "80:F", "AREA-97", as.character(s$institution_id)),
      n_cases = 20L
    )
  )
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_cache_pathogen (stream_id, run_id, pathogen_id, pathogen, region_code,
       area_code_prefix, area_pc_characters, n_cases, first_day, last_day, seasonal, anchor_week,
       season_label, week_start, week_count, pre_epidemic_threshold, post_epidemic_threshold,
       intensity_medium, intensity_high, intensity_very_high, intensity_level, typical_onset_week,
       typical_length_weeks, typical_length_lower, typical_length_upper, seasons_used, mem_unavailable)
     VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      stream_id, run_id, pid, "Influenza A virus", geography$region_code, geography$area_code_prefix,
      as.integer(geography$area_pc_characters), sum(n), "2022-01-03", "2025-01-13",
      as.integer(seasonal), if (seasonal) 40L else NA_integer_,
      if (seasonal) "2024/2025" else NA_character_, if (seasonal) "2025-01-13" else NA_character_,
      if (seasonal) season[length(season)] else NA_integer_,
      if (seasonal) pre else NA_real_, if (seasonal) post else NA_real_,
      if (seasonal) 30 else NA_real_, if (seasonal) 50 else NA_real_, if (seasonal) 80 else NA_real_,
      if (seasonal) band else NA_character_, if (seasonal) typical_onset else NA_integer_,
      if (seasonal) 14 else NA_real_, if (seasonal) 12 else NA_real_, if (seasonal) 16 else NA_real_,
      if (seasonal) "2020/2021, 2021/2022, 2022/2023, 2023/2024" else NA_character_,
      if (seasonal) NA_character_ else "not_seasonal"
    )
  )
  user_id <- episodic_db_app_user_insert(con, "tester", "Test Epidemiologist", "t@example.com", "hash")
  c(s, list(pv_stream = stream_id, pv_run_id = run_id, geography = geography, pid = pid, user_id = user_id))
}

pv_signal <- function(s, level, first, last, scale = "outbreak", n = 5) {
  stream_id <- episodic_db_stream_upsert(
    s$con,
    stream_key = episodic_stream_key(level, s$pid, region_code = paste0("R-", level), institution_id = NA, ward = NA),
    level = level,
    pathogen = "Influenza A virus",
    region_code = paste0("R-", level),
    observed_date = first,
    pathogen_id = s$pid
  )
  episodic_db_cluster_insert(
    s$con,
    stream_id = stream_id, first_day = first, last_day = last, n_cases = n,
    expected = 1, excess = n - 1, ratio = n, priority_score = 50, detector_agreement = 1,
    run_id = s$pv_run_id, scale = scale
  )
}

pv_headline <- function(s, period = NULL, lang = "en") {
  data <- episodic_app_pathogens(s$con, geography = s$geography, asof = pv_run_date)
  m <- episodic_pv_model(s$con, s$pv_stream, data, period, lang = lang, config = episodic_test_config())
  list(m = m, text = vapply(episodic_pv_headline(m, lang), function(x) as.character(x), character(1)))
}

test_that("the rail counts the last eight weeks against the same weeks a year earlier", {
  s <- pv_setup()
  on.exit(DBI::dbDisconnect(s$con))
  data <- episodic_app_pathogens(s$con, geography = s$geography, asof = pv_run_date)
  row <- data$pathogens[data$pathogens$stream_id == s$pv_stream, ]
  expect_equal(row$spark[[1]], c(2L, 2L, 2L, 2L, 2L, 3L, 10L, 20L))
  expect_equal(row$n_8w, 43L)
  expect_equal(row$n_8w_before, 16L)
  expect_equal(row$band, "low")
  expect_equal(episodic_pv_default(data), s$pv_stream)
  # Written under another geography, the summaries are not used.
  other <- s$geography
  other$region_code <- "ELSEWHERE"
  expect_null(episodic_app_pathogens(s$con, geography = other, asof = pv_run_date))
})

test_that("above the start threshold for weeks: since when, the band and the onset against the typical one", {
  s <- pv_setup()
  on.exit(DBI::dbDisconnect(s$con))
  h <- pv_headline(s)
  expect_equal(h$m$kind, "season")
  expect_match(h$text[1], "^Week of 13 Jan: 20 cases\\.$")
  expect_true(any(grepl("than in the same weeks of 2023/2024", h$text)))
  expect_true("Above the MEM start threshold since week 2, in the low intensity band." %in% h$text)
  expect_true("3 weeks later than the typical onset (week 51)." %in% h$text)
  expect_true("No season declared." %in% h$text)
  expect_true("No signals in this period." %in% h$text)
  # Never that the season has started, nor that anything is an epidemic.
  expect_false(any(grepl("started|epidemic", h$text)))
})

test_that("each MEM case of the latest week has its own sentence", {
  s <- pv_setup(season = c(rep(2L, 15), 12L))
  h <- pv_headline(s)
  DBI::dbDisconnect(s$con)
  expect_true("Above the MEM epidemic start threshold (8) for the first time this season." %in% h$text)

  s <- pv_setup(season = rep(2L, 16))
  h <- pv_headline(s)
  DBI::dbDisconnect(s$con)
  expect_true("Below the MEM start threshold (8)." %in% h$text)
  expect_false(any(grepl("declared|typical onset", h$text)))

  s <- pv_setup(season = c(rep(2L, 10), 12L, 14L, 9L, 5L, 4L, 3L))
  h <- pv_headline(s)
  DBI::dbDisconnect(s$con)
  expect_true("Back below the MEM end threshold (6) since week 1." %in% h$text)
  expect_true("No season declared." %in% h$text)
})

test_that("no MEM sentence for a pathogen that is not seasonal", {
  s <- pv_setup(seasonal = FALSE)
  on.exit(DBI::dbDisconnect(s$con))
  h <- pv_headline(s, list(kind = "season"))
  expect_equal(h$m$kind, "12m")
  expect_false(any(grepl("MEM|season", h$text)))
  expect_true(any(grepl("in the last 12 months", h$text)))
})

test_that("a declared season is stated with who declared it, when and on which epidemic", {
  s <- pv_setup()
  on.exit(DBI::dbDisconnect(s$con))
  e <- pv_signal(s, "pathogen_province", "2025-01-06", "2025-01-13", scale = "epidemic")
  DBI::dbExecute(s$con, "INSERT INTO episodic_epidemic_season (cluster_id, season_label, anchor_week) VALUES (?, '2024/2025', 40)", params = list(e))
  episodic_db_assessment_event_insert(s$con, e, s$user_id, verdict = "season_started", rationale = "")
  h <- pv_headline(s)
  plain <- gsub("<[^>]+>", "", h$text)
  expect_true(any(grepl(sprintf("^Declared started by Test Epidemiologist on .*, on E-%d\\.$", e), plain)))
  expect_true(any(grepl(sprintf('data-episodic-epidemic="%d"', e), h$text, fixed = TRUE)))
  expect_false("No season declared." %in% h$text)
})

test_that("open signals are counted per level and scale, and the unassessed among them", {
  s <- pv_setup()
  on.exit(DBI::dbDisconnect(s$con))
  a <- pv_signal(s, "pathogen_area", "2025-01-06", "2025-01-13")
  pv_signal(s, "pathogen_area", "2025-01-08", "2025-01-13")
  pv_signal(s, "pathogen_province", "2025-01-06", "2025-01-13", scale = "epidemic")
  # Suppressed by another signal: the same event, counted once.
  sup <- pv_signal(s, "pathogen_ward", "2025-01-06", "2025-01-10")
  DBI::dbExecute(s$con, "UPDATE episodic_cluster SET suppressed_by = ? WHERE cluster_id = ?", params = list(a, sup))
  episodic_db_assessment_event_insert(s$con, a, s$user_id, verdict = "cluster_not_yet", rationale = "")
  h <- pv_headline(s)
  expect_true("Open: 2 outbreaks at area level (L3) and 1 epidemic at province level (L4); no regional signal." %in% h$text)
  expect_true("2 of the 3 not yet assessed." %in% h$text, info = paste(h$text, collapse = " | "))
})

test_that("a past period counts its signals and only recorded confirmations", {
  s <- pv_setup()
  on.exit(DBI::dbDisconnect(s$con))
  e <- pv_signal(s, "pathogen_province", "2023-03-01", "2023-03-20", scale = "epidemic")
  pv_signal(s, "pathogen_area", "2023-05-01", "2023-05-09")
  episodic_db_assessment_event_insert(s$con, e, s$user_id, verdict = "confirmed_epidemic", rationale = "")
  h <- pv_headline(s, list(kind = "custom", from = "2023-01-01", to = "2023-12-31"))
  expect_false(h$m$present)
  expect_match(h$text[1], "^Peak in the week of ")
  expect_true("In this period: 1 outbreak and 1 epidemic, of which 1 confirmed." %in% h$text)
  expect_false(any(grepl("MEM", h$text)))
})

test_that("a period without cases says so and nothing about weeks or comparisons", {
  s <- pv_setup()
  on.exit(DBI::dbDisconnect(s$con))
  h <- pv_headline(s, list(kind = "custom", from = "2021-01-01", to = "2021-06-30"))
  expect_true("No cases in this period." %in% h$text)
  expect_false(any(grepl("^Peak|^Week of|fewer|more than", h$text)))
})

test_that("every pane renders in every language, with no placeholder left", {
  s <- pv_setup()
  on.exit(DBI::dbDisconnect(s$con))
  pv_signal(s, "pathogen_area", "2025-01-06", "2025-01-13")
  data <- episodic_app_pathogens(s$con, geography = s$geography, asof = pv_run_date)
  for (lang in episodic_languages) {
    m <- episodic_pv_model(s$con, s$pv_stream, data, NULL, lang = lang, config = episodic_test_config())
    html <- as.character(htmltools::renderTags(shiny::tagList(
      episodic_ui_pv_rail(data, lang = lang),
      episodic_ui_pv_main(m, lang = lang),
      episodic_ui_pv_side(m, lang = lang)
    ))$html)
    text <- gsub("<script[^>]*>.*?</script>", "", html, perl = TRUE)
    expect_false(grepl("\\{[a-z_]+\\}", text), info = lang)
    expect_false(grepl("[[pv.", text, fixed = TRUE), info = lang)
    expect_true(grepl("data-episodic-outbreak", html), info = lang)
  }
})

test_that("the weekly chart starts at the first week with data, not at the period's start", {
  s <- pv_setup()
  on.exit(DBI::dbDisconnect(s$con))
  m <- pv_headline(s, list(kind = "custom", from = "2021-01-01", to = "2022-06-30"))$m
  expect_equal(min(m$weekly$week_start), as.Date("2022-01-03"))
})

test_that("the seasons chart keeps the current season's thresholds when the weekly chart shows an earlier period's", {
  s <- pv_setup()
  on.exit(DBI::dbDisconnect(s$con))
  m <- pv_headline(s)$m
  m$mem$thresholds <- list(pre_epidemic = 4, intensity = c(medium = 10, high = 20, very_high = 30))
  j <- jsonlite::fromJSON(episodic_pv_chart_json(m, "en"))
  expect_equal(j$thresholds$very_high, 30)
  expect_equal(j$overlay$thresholds$very_high, 80)
  expect_equal(j$overlay$thresholds$pre, 8)
})

test_that("a date outside the current year names its year", {
  expect_identical(episodic_ov_day("2024-12-30", lang = "nl", current = "2026-02-01"), "30 dec. 2024")
  expect_identical(episodic_ov_day("2026-01-05", lang = "nl", current = "2026-02-01"), "5 jan.")
  expect_identical(episodic_ov_day("2024-12-30", lang = "nl"), "30 dec.")
  expect_identical(episodic_ov_day("2024-12-30", lang = "en-US", current = "2026-02-01"), "Dec 30, 2024")
})

test_that("a run of seasons includes its last", {
  expect_identical(episodic_pv_seasons_span(c("2022/2023", "2023/2024", "2024/2025"), lang = "nl"), "2022/2023 t/m 2024/2025")
  expect_identical(episodic_pv_seasons_span("2024/2025", lang = "nl"), "2024/2025")
})

test_that("a pathogen's taxonomy runs from domain to subspecies, from AMR or ICTV", {
  coli <- episodic_pathogen_taxonomy("B_ESCHR_COLI", lang = "en")
  expect_identical(coli$rank[1:8], c("domain", "kingdom", "phylum", "class", "order", "family", "genus", "species"))
  expect_identical(coli$value[coli$rank == "species"], "E. coli")
  expect_true("gramstain" %in% coli$rank)
  expect_identical(attr(coli, "source"), "AMR")
  # A fungus: no domain that only repeats the kingdom, no Gram stain, a yeast line.
  candida <- episodic_pathogen_taxonomy("F_CANDD_ALBC", lang = "en")
  expect_false("domain" %in% candida$rank)
  expect_false("gramstain" %in% candida$rank)
  expect_identical(candida$value[candida$rank == "yeast"], "Yes")
  salmonella <- episodic_pathogen_taxonomy("B_SLMNL_ENTR_ENTR", lang = "en")
  expect_identical(salmonella$value[salmonella$rank == "subspecies"], "S. enterica subsp. enterica")
  expect_match(as.character(episodic_ui_pv_taxonomy("B_SLMNL_ENTR_ENTR", lang = "en")), "<em>S. enterica</em> subsp. <em>enterica</em>", fixed = TRUE)
  # A serovar keeps its species but is named without it, its genus alone in italics.
  kentucky <- episodic_pathogen_taxonomy("B_SLMNL_KNTC", lang = "en")
  expect_identical(kentucky$value[kentucky$rank == "species"], "S. enterica")
  expect_identical(kentucky$value[kentucky$rank == "serovar"], "Salmonella Kentucky")
  expect_false("subspecies" %in% kentucky$rank)
  html <- as.character(episodic_ui_pv_taxonomy("B_SLMNL_KNTC", lang = "nl"))
  expect_match(html, "<em>Salmonella</em> Kentucky", fixed = TRUE)
  expect_match(html, ">Serovar<", fixed = TRUE)
  # A group takes its taxon's taxonomy.
  expect_identical(episodic_pathogen_taxonomy("G_MRSA", lang = "en")$value[8], "S. aureus")
  flu <- episodic_pathogen_taxonomy("V_FLUAV", lang = "en")
  expect_identical(flu$rank, c("realm", "kingdom", "phylum", "subphylum", "class", "order", "family", "genus", "species", "genome"))
  expect_identical(flu$value[flu$rank == "family"], "Orthomyxoviridae")
  # The family is the highest rank set in italics.
  expect_identical(coli$italic[coli$rank %in% c("order", "family", "genus")], c(FALSE, TRUE, TRUE))
  # A virus's every taxon is in italics, as ICTV writes it; its genome is not a taxon.
  expect_true(all(flu$italic[flu$rank != "genome"]))
  expect_false(flu$italic[flu$rank == "genome"])
  expect_identical(flu$value[flu$rank == "species"], "Alphainfluenzavirus influenzae")
  # A virus's intermediate ranks appear where ICTV fills them.
  hsv <- episodic_pathogen_taxonomy("V_HSV1", lang = "nl")
  expect_identical(hsv$value[hsv$rank == "subfamily"], "Alphaherpesvirinae")
  expect_identical(match(c("family", "subfamily", "genus"), hsv$rank), sort(match(c("family", "subfamily", "genus"), hsv$rank)))
  expect_identical(episodic_pathogen_taxonomy("V_DENV", lang = "en")$value[episodic_pathogen_taxonomy("V_DENV", lang = "en")$rank == "subgenus"], "Euflavivirus")
  expect_false("subfamily" %in% flu$rank)
  expect_identical(nrow(episodic_pathogen_taxonomy("unknown pathogen", lang = "en")), 0L)
  expect_null(episodic_ui_pv_taxonomy("unknown pathogen", lang = "en"))
  # The source is named and linked, not left as a bare acronym.
  expect_match(as.character(episodic_ui_pv_taxonomy("B_ESCHR_COLI", lang = "nl")), 'Bron: <a href="https://amr-for-r.org"', fixed = TRUE)
  expect_match(as.character(episodic_ui_pv_taxonomy("V_FLUAV", lang = "en")), 'Source: <a href="https://ictv.global/taxonomy"', fixed = TRUE)
})

test_that("a week outside the current year names its year", {
  expect_identical(episodic_pv_week("2024-10-21", current = "2026-02-01", lang = "nl"), "week 43 (2024)")
  expect_identical(episodic_pv_week("2026-01-26", current = "2026-02-01", lang = "nl"), "week 5")
  # An ISO week names its own year, never the year of its Monday.
  expect_identical(episodic_pv_week("2024-12-30", current = "2026-02-01", lang = "en"), "week 1 (2025)")
})
