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

# Rehearsal of the external validation, on generated data.
#
# Two made-up sites go through everything a real one does: prepare, replay,
# two assessors, file, read, analyse. The generator knows which cases belong
# to an outbreak, so the first assessor's verdicts are the truth and what
# the analysis must report can be worked out without it. Any difference
# stops the script.
#
#   Rscript data-raw/external_validation/rehearsal.R          a short period
#   Rscript data-raw/external_validation/rehearsal.R full     the study period
#
# Seeds 1901 and 1902 are development seeds. Nothing here measures how well
# EpiSODIC detects; it tests that the validation reports it correctly.

suppressMessages(pkgload::load_all(".", quiet = TRUE))
source(file.path("inst", "validation", "site.R"))
source(file.path("inst", "validation", "analysis.R"))

full <- "full" %in% commandArgs(trailingOnly = TRUE)
period <- if (full) {
  ev_period()
} else {
  ev_period(first_run = "2026-08-30", last_run = "2026-11-01", warmup_weeks = 2, data_from = "2022-08-01")
}
folder <- tempfile("rehearsal-")
dir.create(folder)

# What a laboratory's extract looks like: names of its own, a marker beside
# the species, pathogens nobody asked for, and a result some days later.
site_data <- function(seed) {
  cases <- episodic_simulate_cases(
    n_rows = if (full) 20000 else 10000, n_outbreaks = if (full) 110 else 200,
    start_date = period$data_from, end_date = period$last_run, seed = seed
  )
  set.seed(seed)
  own_names <- c(
    "Campylobacter" = "Campylobacter jejuni", "Salmonella" = "Salmonella Enteritidis",
    "Giardia lamblia" = "Giardia intestinalis", "Norovirus" = "Norovirus GII"
  )
  renamed <- cases$pathogen %in% names(own_names)
  truth <- data.frame(
    source_key = cases$source_key, pathogen = cases$pathogen,
    outbreak = !is.na(cases$outbreak_id), stringsAsFactors = FALSE
  )
  cases$outbreak_id <- NULL
  cases$marker <- ifelse(cases$pathogen == "MRSA", "mecA", NA)
  cases$pathogen[cases$pathogen == "MRSA"] <- "Staphylococcus aureus"
  cases$pathogen[renamed] <- own_names[cases$pathogen[renamed]]
  other <- cases[sample.int(nrow(cases), 1500), ]
  other$source_key <- paste0("other-", seq_len(nrow(other)))
  other$marker <- NA
  other$pathogen <- rep_len(c("Escherichia coli", "Staphylococcus aureus", "No growth"), nrow(other))
  cases <- rbind(cases, other)
  cases$result_date <- as.Date(cases$sample_date) + sample(0:4, nrow(cases), replace = TRUE)
  list(cases = cases[sample.int(nrow(cases)), ], truth = truth)
}

rehearse <- function(site, seed) {
  dir <- file.path(folder, site)
  made <- site_data(seed)
  refused <- tryCatch(ev_prepare(made$cases, period = period), ev_names = function(e) e$unrecognised)
  stopifnot(identical(refused$pathogen, "No growth"), refused$n_rows == 500)
  # One site has a province map, the other has none.
  province_map <- if (site == "two") file.path(folder, "provinces.csv")
  if (!is.null(province_map)) {
    pc <- sort(unique(stats::na.omit(made$cases$pc)))
    utils::write.csv(
      data.frame(pc = pc, province_code = ifelse(seq_along(pc) %% 2 == 0, "EAST", "WEST")),
      province_map, row.names = FALSE
    )
  }
  data <- ev_prepare(made$cases, province_map = province_map, names_reviewed = TRUE, period = period)
  # Exactly the generated cases are kept, each under its own pathogen.
  at <- match(data$cases$source_key, made$truth$source_key)
  stopifnot(!anyNA(at), nrow(data$cases) == nrow(made$truth), data$listed == made$truth$pathogen[at])

  worklist <- ev_replay(data, dir)
  members <- ev_query(
    file.path(dir, "replay.sqlite"),
    "SELECT cc.cluster_id, c.source_key FROM episodic_cluster_case cc JOIN episodic_case c ON c.case_id = cc.case_id"
  )
  members$outbreak <- made$truth$outbreak[match(members$source_key, made$truth$source_key)]
  share <- tapply(members$outbreak, members$cluster_id, mean)
  is_true <- unname(share[as.character(worklist$cluster_id)] >= 0.5)

  set.seed(seed)
  second <- xor(is_true, stats::runif(length(is_true)) < 0.1)
  for (assessor in c("A", "B")) {
    says <- if (assessor == "A") is_true else second
    # A password nobody needs: the board is thrown away with the folder.
    db_path <- ev_add_assessor(
      dir, assessor, paste0("assessor_", tolower(assessor)), paste("Assessor", assessor),
      paste0(tolower(assessor), "@example.org"), paste(sample(letters, 20, TRUE), collapse = "")
    )
    con <- episodic_db_connect(db_path)
    for (i in seq_len(nrow(worklist))) {
      # Changing one's mind: the last verdict is the one that counts.
      if (i %% 5 == 0) {
        episodic_app_submit_assessment(con, worklist$cluster_id[i], 1L, "cluster_not_yet", "Still looking")
      }
      episodic_app_submit_assessment(
        con, worklist$cluster_id[i], 1L,
        if (says[i]) sample(ev_true_verdicts, 1) else sample(c("artefact", "expected_variation", "cluster_not_yet"), 1),
        "Mrs Example, ward 3, 1 May 2026", close = i %% 2 == 0
      )
    }
    DBI::dbDisconnect(con)
  }
  out <- ev_file_results(dir, site)
  filed <- paste(unlist(lapply(list.files(out, full.names = TRUE), readLines)), collapse = "\n")
  stopifnot(!grepl("Example|ward 3", filed))
  list(out = out, true = sum(is_true), n = length(is_true), agreed = sum(is_true == second))
}

started <- Sys.time()
sites <- parallel::mcmapply(
  rehearse, c("one", "two"), c(1901, 1902),
  SIMPLIFY = FALSE, mc.cores = if (.Platform$OS.type == "unix") 2L else 1L
)
failed <- vapply(sites, inherits, logical(1), "try-error")
if (any(failed)) {
  stop(paste(unlist(sites[failed]), collapse = "\n"), call. = FALSE)
}

results <- ev_read_results(vapply(sites, `[[`, character(1), "out"))
analysis <- ev_analyse(results)
reported <- function(site, measure, group) {
  analysis[analysis$site == site & analysis$measure == measure & analysis$group == group, ]
}
for (site in names(sites)) {
  expected <- sites[[site]]
  precision <- reported(site, "precision", "all")
  agreement <- reported(site, "agreement on outbreak or not", "assessed by both")
  stopifnot(
    precision$x == expected$true, precision$n == expected$n,
    agreement$x == expected$agreed, agreement$n == expected$n
  )
}
pooled <- reported("all sites", "precision", "all")
stopifnot(
  pooled$x == sum(vapply(sites, `[[`, numeric(1), "true")),
  pooled$n == sum(vapply(sites, `[[`, numeric(1), "n"))
)

print(results$about)
print(analysis[analysis$site == "all sites", -1], digits = 3, row.names = FALSE, right = FALSE)
cat("\nWhat was filed, the first rows of site one:\n")
print(utils::head(results$outbreaks), row.names = FALSE)
message(
  "Rehearsal passed: the analysis reports the known answer. It took ",
  round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1), " minutes."
)
if ("keep" %in% commandArgs(trailingOnly = TRUE)) {
  message("Kept in ", folder)
} else {
  unlink(folder, recursive = TRUE)
}
