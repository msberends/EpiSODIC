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

test_that("episodic_stream_key() is a 40-character hex digest", {
  key <- episodic_stream_key("pathogen_region", "Human bocavirus")
  expect_equal(nchar(key), 40)
  expect_match(key, "^[0-9a-f]{40}$")
})

test_that("episodic_stream_key() is deterministic for identical inputs", {
  k1 <- episodic_stream_key(
    "pathogen_ward",
    "Human bocavirus",
    institution_id = 3,
    ward = "ICU"
  )
  k2 <- episodic_stream_key(
    "pathogen_ward",
    "Human bocavirus",
    institution_id = 3,
    ward = "ICU"
  )
  expect_equal(k1, k2)
})

test_that("episodic_stream_key() differs when ward differs (item 20 fix)", {
  k1 <- episodic_stream_key(
    "pathogen_ward",
    "Human bocavirus",
    institution_id = 3,
    ward = "ICU"
  )
  k2 <- episodic_stream_key(
    "pathogen_ward",
    "Human bocavirus",
    institution_id = 3,
    ward = "Pulmonology"
  )
  expect_false(identical(k1, k2))
})

test_that("episodic_stream_key() differs when any other dimension differs", {
  base <- episodic_stream_key(
    "pathogen_institution",
    "Human bocavirus",
    institution_id = 1
  )
  expect_false(identical(
    base,
    episodic_stream_key(
      "pathogen_institution",
      "Other pathogen",
      institution_id = 1
    )
  ))
  expect_false(identical(
    base,
    episodic_stream_key(
      "pathogen_institution",
      "Human bocavirus",
      institution_id = 2
    )
  ))
  expect_false(identical(
    base,
    episodic_stream_key("pathogen_area", "Human bocavirus", institution_id = 1)
  ))
})

test_that("NA dimensions are treated consistently (no accidental collision with the string 'NA')", {
  k_na <- episodic_stream_key(
    "pathogen_region",
    "Human bocavirus",
    region_code = NA
  )
  k_literal <- episodic_stream_key(
    "pathogen_region",
    "Human bocavirus",
    region_code = "NA"
  )
  expect_equal(k_na, k_literal) # documented behaviour: NA maps to the literal "NA"
})

test_that("a stream is described by the care line most of its cases came from, whatever their order", {
  mixed <- c("first", "second", "second", "unknown", "unknown", "unknown", NA)
  expect_identical(episodic_stream_care_line(mixed), "second")
  expect_identical(episodic_stream_care_line(rev(mixed)), "second")
  # A tie is settled by the order of the care lines, not of the cases.
  expect_identical(episodic_stream_care_line(c("third", "first")), "first")
  expect_identical(episodic_stream_care_line(c("first", "third")), "first")
  # Unknown is what is left when no case says anything else.
  expect_identical(episodic_stream_care_line(c("unknown", NA)), "unknown")
  expect_identical(episodic_stream_care_line(c(NA, NA)), NA_character_)
  expect_identical(episodic_stream_care_line(NULL), NA_character_)
})

test_that("an institution reporting under several care lines is one stream, however its cases are ordered", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  institution_id <- episodic_test_institution(con, "hosp-mixed", is_monitored = TRUE)
  cases <- data.frame(
    pathogen = "Norovirus",
    pathogen_id = test_pathogen_id("Norovirus"),
    sample_date = c("2025-01-10", "2025-01-11", "2025-01-12"),
    care_line = c("second", "first", "second"),
    institution_id = institution_id,
    ward = NA_character_,
    pc = NA_character_,
    stringsAsFactors = FALSE
  )
  enumerate <- function(cases) {
    episodic_lattice_enumerate(
      con, cases, episodic_db_institutions(con), episodic_test_config()
    )
    streams <- episodic_db_streams(con, active_only = FALSE)
    streams[streams$level == "pathogen_institution", ]
  }

  first <- enumerate(cases)
  expect_identical(nrow(first), 1L)
  expect_identical(first$care_line, "second")

  # The same cases, another one first: the same stream, the same words.
  again <- enumerate(cases[c(2, 1, 3), ])
  expect_identical(again$stream_id, first$stream_id)
  expect_identical(again$care_line, "second")

  # Most of its cases now come from another care line: the description
  # follows, the stream stays.
  more <- cases[c(2, 2, 2), ]
  more$sample_date <- c("2025-01-13", "2025-01-14", "2025-01-15")
  later <- enumerate(rbind(cases, more))
  expect_identical(later$stream_id, first$stream_id)
  expect_identical(later$care_line, "first")
})

test_that("a stream opened without a known care line takes the first known one, and keeps it", {
  con <- episodic_test_db()
  on.exit(DBI::dbDisconnect(con))
  key <- episodic_stream_key("pathogen_region", "V_HBOV", region_code = "R1")
  upsert <- function(care_line) {
    episodic_db_stream_upsert(
      con,
      stream_key = key,
      level = "pathogen_region",
      pathogen = "Human bocavirus",
      care_line = care_line,
      region_code = "R1",
      observed_date = "2025-01-15",
      pathogen_id = "V_HBOV"
    )
    episodic_db_stream_get(con, key)$care_line
  }
  expect_identical(upsert("unknown"), "unknown")
  expect_identical(upsert(NA), "unknown")
  expect_identical(upsert("first"), "first")
  expect_identical(upsert("second"), "first")
})
