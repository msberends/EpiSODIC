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

# The dashboard summaries (schema.sql 5.11d) are a cache of what the
# dashboard would otherwise compute from the case table: every test here
# states what they must agree with.

view_cache_setup <- function() {
  s <- app_read_setup()
  con <- s$con
  other_institution <- episodic_test_institution(con, "hosp-view-cache-2", display_name = "Other")
  run_id <- episodic_db_run_start(con, "host", "account")
  background <- data.frame(
    source_key = sprintf("B%d", 1:7),
    lab_number = sprintf("LAB-B%d", 1:7),
    patient_key = sprintf("Q%d", 1:7),
    sample_date = c(
      "2024-03-01", # long before the window: age baseline only
      "2024-11-20", # same ward, in the window
      "2024-12-01", # same institution, other ward
      "2025-01-02", # other institution, same area (97)
      "2025-01-05", # other institution, other area (12)
      "2025-01-11", # same institution, no ward
      "2025-01-25" # after the run date: in no scope
    ),
    pathogen = "Norovirus",
    care_line = "second",
    institution_id = c(
      s$institution_id, s$institution_id, s$institution_id,
      other_institution, other_institution, s$institution_id, s$institution_id
    ),
    ward = c("B4", "B4", "C1", NA, NA, NA, "B4"),
    specialism = NA,
    pc = c("9711", "9700", "9711", "9799", "1234", "9711", "9711"),
    sex = "F",
    age = c(5, 25, 45, 65, 85, 85, 85),
    first_seen_run = run_id,
    stringsAsFactors = FALSE
  )
  background$receipt_date <- background$sample_date
  episodic_db_case_insert_new(con, test_with_pathogen_id(background), run_id)
  other <- background[1:2, ]
  other$source_key <- c("C1", "C2")
  other$lab_number <- c("LAB-C1", "LAB-C2")
  other$pathogen <- "Campylobacter"
  other$sample_date <- other$receipt_date <- c("2024-12-15", "2025-01-12")
  episodic_db_case_insert_new(con, test_with_pathogen_id(other), run_id)
  s$cache_run_id <- run_id
  s
}

case_ids_by_key <- function(con, keys) {
  rows <- DBI::dbGetQuery(con, "SELECT case_id, source_key FROM episodic_case")
  rows$case_id[match(keys, rows$source_key)]
}

test_that("a run's summaries count the stream's background ages, without the outbreak's own cases", {
  s <- view_cache_setup()
  on.exit(DBI::dbDisconnect(s$con))
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", episodic_geography_config(episodic_test_config()))

  ages <- DBI::dbGetQuery(
    s$con,
    "SELECT age_from, n_cases FROM episodic_cache_stream_age WHERE stream_id = ? ORDER BY age_from",
    params = list(s$stream_id)
  )
  # Background ages 5, 25, 45, 65, 85, 85, 85; the six outbreak cases
  # (82, 79, 88, 45, 30, 76) are left out.
  expect_equal(ages$age_from, c(0L, 20L, 40L, 60L, 80L))
  expect_equal(ages$n_cases, c(1L, 1L, 1L, 1L, 3L))
})

test_that("the summarised age baseline names the same dominant band as the dossier computes", {
  s <- view_cache_setup()
  on.exit(DBI::dbDisconnect(s$con))
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", episodic_geography_config(episodic_test_config()))
  cases <- episodic_db_cluster_cases(s$con, s$cluster_id)
  live <- episodic_app_demography_shift(s$con, s$stream_id, cases)
  ages <- DBI::dbGetQuery(
    s$con,
    "SELECT age_from, n_cases FROM episodic_cache_stream_age WHERE stream_id = ?",
    params = list(s$stream_id)
  )
  bands <- c("0-19", "20-39", "40-59", "60-79", "80+")
  expect_identical(bands[which.max(ages$n_cases[order(ages$age_from)])], live$baseline_band)
})

test_that("scope cases are flagged per ward, institution and area, inside the window only", {
  s <- view_cache_setup()
  on.exit(DBI::dbDisconnect(s$con))
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", episodic_geography_config(episodic_test_config()))

  scope <- DBI::dbGetQuery(
    s$con,
    "SELECT window_from, window_to, area_code FROM episodic_cache_cluster_scope WHERE cluster_id = ?",
    params = list(s$cluster_id)
  )
  expect_equal(scope$window_from, format(as.Date("2025-01-10") - 7 * 26))
  expect_equal(scope$window_to, "2025-01-20")
  # Four of the six outbreak cases live in postcode area 97.
  expect_equal(scope$area_code, "AREA-97")

  rows <- DBI::dbGetQuery(
    s$con,
    "SELECT case_id, in_ward, in_institution, in_area FROM episodic_cache_cluster_scope_case WHERE cluster_id = ?",
    params = list(s$cluster_id)
  )
  flags <- function(key) unlist(rows[rows$case_id == case_ids_by_key(s$con, key), c("in_ward", "in_institution", "in_area")])
  expect_equal(unname(flags("K1")), c(1L, 1L, 1L))
  expect_equal(unname(flags("B2")), c(1L, 1L, 1L))
  expect_equal(unname(flags("B3")), c(0L, 1L, 1L))
  expect_equal(unname(flags("B4")), c(0L, 0L, 1L))
  expect_equal(unname(flags("B6")), c(0L, 1L, 1L))
  # Before the window, outside every scope, after the run date, another pathogen.
  expect_false(any(rows$case_id %in% case_ids_by_key(s$con, c("B1", "B5", "B7", "C1", "C2"))))
})

test_that("the place history counts the outbreak's pathogen and all others at its institution per month", {
  s <- view_cache_setup()
  on.exit(DBI::dbDisconnect(s$con))
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", episodic_geography_config(episodic_test_config()))
  months <- DBI::dbGetQuery(
    s$con,
    "SELECT month_start, n_pathogen, n_other FROM episodic_cache_cluster_place_month WHERE cluster_id = ?",
    params = list(s$cluster_id)
  )
  # From the month of the first case the database holds, not five years
  # of months before the data begin.
  first <- DBI::dbGetQuery(s$con, "SELECT MIN(sample_date) AS d FROM episodic_case")$d
  expect_equal(min(months$month_start), format(episodic_view_month_start(as.Date(substr(first, 1, 10)))))
  expect_gt(min(months$month_start), "2020-01-01")
  expect_equal(max(months$month_start), "2025-01-01")
  expect_equal(nrow(months), length(seq(as.Date(min(months$month_start)), as.Date("2025-01-01"), by = "1 month")))
  at <- function(m) months[months$month_start == m, ]
  # January 2025: six outbreak cases, B6 and B7 at the institution (B7
  # after the run date still counts: the history is of the place, not of
  # the window), one Campylobacter.
  expect_equal(at("2025-01-01")$n_pathogen, 8L)
  expect_equal(at("2025-01-01")$n_other, 1L)
  expect_equal(at("2024-12-01")$n_pathogen, 1L)
  expect_equal(at("2024-12-01")$n_other, 1L)
  expect_equal(at("2024-03-01")$n_pathogen, 1L)
  expect_equal(sum(months$n_pathogen), 11L)
})

test_that("every run replaces the summaries rather than adding to them", {
  s <- view_cache_setup()
  on.exit(DBI::dbDisconnect(s$con))
  geography <- episodic_geography_config(episodic_test_config())
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", geography)
  first <- DBI::dbGetQuery(s$con, "SELECT COUNT(*) AS n FROM episodic_cache_cluster_scope_case")$n
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", geography)
  expect_equal(DBI::dbGetQuery(s$con, "SELECT COUNT(*) AS n FROM episodic_cache_cluster_scope_case")$n, first)
  expect_equal(DBI::dbGetQuery(s$con, "SELECT COUNT(*) AS n FROM episodic_cache_cluster_scope")$n, 1L)
})

test_that("with no open outbreak, a run leaves the summaries empty", {
  s <- view_cache_setup()
  on.exit(DBI::dbDisconnect(s$con))
  geography <- episodic_geography_config(episodic_test_config())
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", geography)
  DBI::dbExecute(s$con, "UPDATE episodic_cluster SET suppressed_by = cluster_id")
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", geography)
  for (table in setdiff(episodic_view_cache_tables, "episodic_cache_institution_month")) {
    expect_equal(DBI::dbGetQuery(s$con, paste0("SELECT COUNT(*) AS n FROM ", table))$n, 0L)
  }
  # The institutions' positives do not depend on any outbreak being open.
  expect_gt(DBI::dbGetQuery(s$con, "SELECT COUNT(*) AS n FROM episodic_cache_institution_month")$n, 0L)
})

test_that("an institution's positives per pathogen and month agree with the case table", {
  s <- view_cache_setup()
  on.exit(DBI::dbDisconnect(s$con))
  geography <- episodic_geography_config(episodic_test_config())
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", geography)
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", geography)
  cached <- DBI::dbGetQuery(
    s$con,
    "SELECT institution_id, pathogen, month_start, n_cases FROM episodic_cache_institution_month"
  )
  cases <- DBI::dbGetQuery(
    s$con,
    "SELECT institution_id, pathogen, sample_date FROM episodic_case
      WHERE institution_id IS NOT NULL AND sample_date <= '2025-01-20'"
  )
  direct <- stats::aggregate(
    list(n_cases = rep(1L, nrow(cases))),
    by = list(
      institution_id = cases$institution_id,
      pathogen = cases$pathogen,
      month_start = substr(cases$sample_date, 1, 7)
    ),
    FUN = length
  )
  key <- function(d) paste(d$institution_id, d$pathogen, d$month_start)
  # Written once per run, never added to: the second run left one row per
  # institution, pathogen and month.
  expect_false(anyDuplicated(key(cached)) > 0)
  expect_setequal(key(cached), key(direct))
  expect_equal(cached$n_cases[order(key(cached))], direct$n_cases[order(key(direct))])
  # B7, sampled after the run date, is not counted.
  expect_equal(
    sum(cached$n_cases[cached$institution_id == s$institution_id & cached$month_start == "2025-01" & cached$pathogen == "Norovirus"]),
    sum(cases$institution_id == s$institution_id & substr(cases$sample_date, 1, 7) == "2025-01" & cases$pathogen == "Norovirus")
  )
})

test_that("an open epidemic's stream is kept as cases per day, and read back as the same dates", {
  s <- view_cache_setup()
  on.exit(DBI::dbDisconnect(s$con))
  geography <- episodic_geography_config(episodic_test_config())
  stream_id <- episodic_db_stream_upsert(
    s$con,
    stream_key = episodic_stream_key("pathogen_region", "Norovirus", region_code = geography$region_code),
    level = "pathogen_region",
    pathogen = "Norovirus",
    region_code = geography$region_code,
    observed_date = "2025-01-15",
    pathogen_id = test_pathogen_id("Norovirus")
  )
  epidemic_id <- episodic_db_cluster_insert(
    s$con,
    stream_id = stream_id,
    first_day = "2024-11-20",
    last_day = "2025-01-11",
    n_cases = 2,
    priority_score = 50,
    detector_agreement = 1,
    run_id = s$cache_run_id,
    scale = "epidemic"
  )
  episodic_db_cluster_case_link_many(s$con, epidemic_id, case_ids_by_key(s$con, c("B2", "B3")))
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", geography)

  live <- episodic_db_cases_for_stream_id(s$con, stream_id, geography = geography)
  cached <- episodic_epidemic_cached_history(s$con, epidemic_id, stream_id, geography = geography)
  expect_false(is.null(cached))
  expect_identical(sort(cached$history$sample_date), sort(as.Date(live$sample_date)))
  expect_identical(cached$n_missing, 0L)

  # Under another geography the stream would hold other cases: not used.
  other <- geography
  other$region_code <- "ELSEWHERE"
  expect_null(episodic_epidemic_cached_history(s$con, epidemic_id, stream_id, geography = other))
})

test_that("each pathogen's region stream is summarised as its cases, per day and per week part", {
  s <- view_cache_setup()
  on.exit(DBI::dbDisconnect(s$con))
  geography <- episodic_geography_config(episodic_test_config())
  stream_id <- episodic_db_stream_upsert(
    s$con,
    stream_key = episodic_stream_key("pathogen_region", "Norovirus", region_code = geography$region_code),
    level = "pathogen_region",
    pathogen = "Norovirus",
    region_code = geography$region_code,
    observed_date = "2025-01-15",
    pathogen_id = test_pathogen_id("Norovirus")
  )
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", geography, config = episodic_test_config())

  all <- episodic_db_cases_for_stream_id(s$con, stream_id, columns = c("case_id", "sample_date", "age", "institution_id"), geography = geography)
  all <- all[!duplicated(all$case_id), ]
  live <- all[as.Date(all$sample_date) <= as.Date("2025-01-20"), ]
  p <- DBI::dbGetQuery(s$con, "SELECT * FROM episodic_cache_pathogen WHERE stream_id = ?", params = list(stream_id))
  expect_equal(nrow(p), 1L)
  expect_equal(p$n_cases, nrow(live))
  expect_equal(p$region_code, geography$region_code)
  expect_equal(p$seasonal, 0L)
  expect_false(is.na(p$mem_unavailable))

  days <- DBI::dbGetQuery(s$con, "SELECT sample_day, n_cases FROM episodic_cache_stream_day WHERE stream_id = ?", params = list(stream_id))
  # The days are kept whole, as an open epidemic reads them; the counts
  # stop at the run date.
  expect_equal(sum(days$n_cases), nrow(all))
  expect_setequal(as.Date(days$sample_day, origin = "1970-01-01"), unique(as.Date(all$sample_date)))
  expect_lt(nrow(live), nrow(all))

  parts <- DBI::dbGetQuery(s$con, "SELECT part, part_key, SUM(n_cases) AS n FROM episodic_cache_pathogen_week WHERE stream_id = ? GROUP BY part, part_key", params = list(stream_id))
  for (part in c("care_line", "age_sex", "institution")) {
    expect_equal(sum(parts$n[parts$part == part]), nrow(live), info = part)
  }
  expect_equal(parts$n[parts$part == "care_line" & parts$part_key == "second"], nrow(live))
  ages <- parts[parts$part == "age_sex", ]
  expect_equal(sum(ages$n[startsWith(ages$part_key, "80:")]), sum(live$age >= 80, na.rm = TRUE))
  inst <- parts[parts$part == "institution", ]
  expect_equal(inst$n[inst$part_key == as.character(s$institution_id)], sum(live$institution_id == s$institution_id))

  # A second run replaces the summary rather than adding to it.
  episodic_view_cache_run(s$con, s$cache_run_id, "2025-01-20", geography, config = episodic_test_config())
  expect_equal(DBI::dbGetQuery(s$con, "SELECT COUNT(*) AS n FROM episodic_cache_pathogen WHERE stream_id = ?", params = list(stream_id))$n, 1L)
  days2 <- DBI::dbGetQuery(s$con, "SELECT SUM(n_cases) AS n FROM episodic_cache_stream_day WHERE stream_id = ?", params = list(stream_id))
  expect_equal(days2$n, nrow(all))
})
