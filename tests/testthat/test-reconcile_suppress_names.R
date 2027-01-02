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


# One event is one dossier, under its most specific name, whichever way a
# laboratory delivered it. Each test here replays cases as a run sees
# them and reads what is left standing on the board.

mrsa <- "G_MRSA"
aureus <- "B_STPHY_AURS"

test_that("an MRSA outbreak is one dossier, not one of MRSA and one of S. aureus", {
  # On both names the hospital's cluster has taken the wards behind it, as
  # each ward holds too small a part. That must not keep the one from
  # being filed behind the other.
  con <- marker_mrsa_board(c(3, 3, 3))
  on.exit(DBI::dbDisconnect(con))
  board <- marker_board_of(con)
  standing <- board[is.na(board$suppressed_by), ]
  expect_equal(standing$pathogen_id, mrsa)
  expect_equal(standing$level, "pathogen_institution")
  # Every link is one step, to that dossier.
  expect_equal(unique(stats::na.omit(board$suppressed_by)), standing$cluster_id)
})

test_that("MRSA on one ward is one dossier, on the ward", {
  con <- marker_mrsa_board(4)
  on.exit(DBI::dbDisconnect(con))
  board <- marker_board_of(con)
  standing <- board[is.na(board$suppressed_by), ]
  expect_equal(standing$pathogen_id, mrsa)
  expect_equal(standing$level, "pathogen_ward")
})

test_that("a rise elsewhere in the region does not keep an MRSA outbreak under two names", {
  con <- marker_mrsa_board(4)
  on.exit(DBI::dbDisconnect(con))
  # The detection counted 20 cases, of which the cluster holds these four.
  DBI::dbExecute(
    con,
    "UPDATE episodic_detection SET n_cases = 20, expected = 7
      WHERE detector = 'cusum' AND stream_id IN
        (SELECT stream_id FROM episodic_stream WHERE pathogen_id = 'B_STPHY_AURS')"
  )
  board <- marker_board_of(con)
  expect_equal(board$pathogen_id[is.na(board$suppressed_by)], mrsa)
})

test_that("MRSA on three wards is never hidden behind the S. aureus it makes up", {
  # Only S. aureus has a cluster for the hospital as a whole.
  con <- marker_mrsa_board(c(3, 3, 3), hospital = aureus)
  on.exit(DBI::dbDisconnect(con))
  board <- marker_board_of(con)
  standing <- board[is.na(board$suppressed_by), ]
  expect_equal(standing$pathogen_id, rep(mrsa, 3))
  # Each ward's S. aureus is shown on that ward's own MRSA dossier.
  wards <- board[board$level == "pathogen_ward", ]
  expect_equal(
    wards$suppressed_by[wards$pathogen_id == aureus],
    wards$cluster_id[wards$pathogen_id == mrsa]
  )
})

test_that("S. aureus rising beyond the MRSA in it stands beside it", {
  con <- marker_mrsa_board(c(3, 3, 3), other = c(4, 4, 4))
  on.exit(DBI::dbDisconnect(con))
  board <- marker_board_of(con)
  standing <- board[is.na(board$suppressed_by), ]
  expect_setequal(standing$pathogen_id, c(mrsa, aureus))
  expect_false(any(board$pathogen_id == mrsa & board$behind %in% aureus))
})

test_that("an assessed cluster stands whatever explains it", {
  con <- marker_mrsa_board(c(3, 3, 3))
  on.exit(DBI::dbDisconnect(con))
  hospital <- DBI::dbGetQuery(
    con,
    "SELECT c.cluster_id FROM episodic_cluster c
     INNER JOIN episodic_stream s ON s.stream_id = c.stream_id
     WHERE s.pathogen_id = 'B_STPHY_AURS' AND s.level = 'pathogen_institution'"
  )$cluster_id
  user_id <- episodic_db_app_user_insert(con, "jdoe", "Jane Doe", "j@x.nl", "hash")
  episodic_app_submit_assessment(
    con, hospital, user_id,
    verdict = "cluster_not_yet", rationale = "looked at this one"
  )
  board <- marker_board_of(con)
  expect_true(is.na(board$suppressed_by[board$cluster_id == hospital]))
  expect_true(any(board$pathogen_id == mrsa & is.na(board$suppressed_by)))
})

test_that("one patient delivered in two rows, under both names, is one event", {
  # The laboratory reports the species, and the resistance on a second row.
  cases <- do.call(rbind, lapply(1:4, function(i) {
    day <- as.Date("2025-03-03") + i
    rbind(
      marker_case(paste0("S", i), day, "Staphylococcus aureus", patient = paste0("P", i)),
      marker_case(paste0("R", i), day, "MRSA", patient = paste0("P", i))
    )
  }))
  board <- marker_board(marker_run(cases, "2025-03-14"))
  standing <- board[is.na(board$suppressed_by), ]
  expect_equal(unique(standing$pathogen_id), mrsa)
  expect_equal(nrow(standing), 1)
  # Four patients at S. aureus too, not eight.
  expect_true(all(board$n_cases == 4))
})

test_that("S. aureus that rises beyond the MRSA in it keeps a dossier of its own", {
  cases <- rbind(
    do.call(rbind, lapply(1:3, function(i) {
      marker_case(paste0("R", i), as.Date("2025-03-03") + i, "MRSA")
    })),
    do.call(rbind, lapply(1:6, function(i) {
      marker_case(paste0("S", i), as.Date("2025-03-03") + i, "Staphylococcus aureus")
    }))
  )
  board <- marker_board(marker_run(cases, "2025-03-14"))
  standing <- board[is.na(board$suppressed_by), ]
  expect_setequal(unique(standing$pathogen_id), c(mrsa, aureus))
  expect_equal(standing$n_cases[standing$pathogen_id == aureus], 9)
})

test_that("a broader cluster holding fewer other cases than its detector needs is explained", {
  # Two S. aureus cases beside three of MRSA: without the MRSA nothing
  # meets the three-in-14-days rule.
  cases <- rbind(
    do.call(rbind, lapply(1:3, function(i) {
      marker_case(paste0("R", i), as.Date("2025-03-03") + i, "MRSA")
    })),
    do.call(rbind, lapply(1:2, function(i) {
      marker_case(paste0("S", i), as.Date("2025-03-03") + i, "Staphylococcus aureus")
    }))
  )
  board <- marker_board(marker_run(cases, "2025-03-14"))
  expect_equal(unique(board$pathogen_id[is.na(board$suppressed_by)]), mrsa)
})

test_that("an unrelated pathogen on the same ward is untouched by a related pair", {
  cases <- do.call(rbind, lapply(1:3, function(i) {
    day <- as.Date("2025-03-03") + i
    rbind(
      marker_case(paste0("M", i), day, "MRSA"),
      marker_case(paste0("C", i), day, "Clostridioides difficile", patient = paste0("P-M", i))
    )
  }))
  board <- marker_board(marker_run(cases, "2025-03-14"))
  standing <- board[is.na(board$suppressed_by), ]
  expect_setequal(standing$pathogen, c(
    "Methicillin-resistant Staphylococcus aureus", "Clostridioides difficile"
  ))
})

test_that("what is left of a detection decides whether a broader cluster still stands", {
  stands <- function(detector, n_cases, n_removed, days = integer(0), params = "{}",
                     expected = NA_real_, upperbound = NA_real_) {
    episodic_suppression_still_stands(
      list(
        detector = detector, n_cases = n_cases, expected = expected,
        upperbound = upperbound, params = params
      ),
      days_left = days, n_removed = n_removed,
      floor = list(min_excess_over_upperbound = 3, min_ratio_observed_expected = 1.5)
    )
  }
  # Nothing taken away: it stands, whatever it is.
  expect_true(stands("same_place", 3, 0))
  # Everything taken away: it does not.
  expect_false(stands("farrington", 5, 5, upperbound = 2, expected = 1))
  # The same-place rule has to be met again by what is left, in its window.
  rule <- "{\"rule_n\":3,\"rule_k_days\":14}"
  expect_true(stands("same_place", 6, 3, days = c(1, 5, 9), params = rule))
  expect_false(stands("same_place", 6, 3, days = c(1, 20, 40), params = rule))
  # The rare trigger needs its own number of cases.
  expect_true(stands("rare_trigger", 2, 1, days = 3))
  # A statistical detector has to stay over its threshold and the floor.
  expect_true(stands("farrington", 12, 2, days = 1:10, expected = 2, upperbound = 4))
  expect_false(stands("farrington", 12, 9, days = 1:3, expected = 2, upperbound = 4))
  expect_false(stands("farrington", 12, 6, days = 1:6, expected = 2, upperbound = 4))
  expect_true(stands("cusum", 20, 5, days = 1:15, expected = 5))
  # A season detector has no floor, only its threshold.
  expect_true(stands("mem", 12, 6, days = 1:6, upperbound = 5))
  expect_false(stands("mem", 12, 8, days = 1:4, upperbound = 5))
  # The background of other places does not keep a regional cluster up.
  expect_false(stands("cusum", 33, 28, days = integer(0), expected = 4))
  # No baseline to measure against: nothing says the rise is explained.
  expect_true(stands("farrington", 12, 11, days = 1))
})
