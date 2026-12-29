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

# External validation at a site: prepare the data, replay the weekly runs,
# let assessors judge what EpiSODIC showed, and file the results.
#
# The guideline is vignette("external-validation"). These functions are
# sourced, not part of the package's own code: detection at a site is then,
# byte for byte, the detection the published validation study measured.
#
#   source(system.file("validation", "site.R", package = "EpiSODIC"))

ev_ns <- asNamespace("EpiSODIC")

# The study period, the same at every site: 52 weekly runs that count, on
# Sundays, since the statistical detectors test whole weeks from Monday to
# Sunday. The warm-up runs before them bring the board up to date and are
# not judged, and there are four years of history before the first run that
# counts: both as in the study on generated outbreaks.
ev_period <- function(data_from = "2021-11-01",
                      first_run = "2025-11-09",
                      last_run = "2026-11-01",
                      warmup_weeks = 13L) {
  period <- list(
    data_from = as.Date(data_from),
    first_run = as.Date(first_run),
    last_run = as.Date(last_run),
    warmup_weeks = as.integer(warmup_weeks)
  )
  sunday <- function(d) format(d, "%u") == "7"
  stopifnot(
    "`first_run` and `last_run` must be Sundays" = sunday(period$first_run) && sunday(period$last_run),
    "`last_run` must not lie before `first_run`" = period$last_run >= period$first_run,
    "`data_from` must lie before the warm-up runs" =
      period$data_from < period$first_run - 7 * period$warmup_weeks
  )
  period
}

ev_run_dates <- function(period) {
  seq(period$first_run - 7 * period$warmup_weeks, period$last_run, by = 7)
}

ev_pathogens <- function(path = system.file("validation", "pathogens.csv", package = "EpiSODIC")) {
  utils::read.csv(path, stringsAsFactors = FALSE)
}

ev_say <- function(...) message(format(Sys.time(), "%H:%M:%S"), "  ", ...)

# --------------------------------------------------------------------
# 1. Prepare the data
# --------------------------------------------------------------------

# Which pathogen of the list each distinct name and marker belongs to, and
# the name its cases are counted under. A case EpiSODIC already counts
# towards the listed pathogen (norovirus genogroup II, Klebsiella
# pneumoniae with NDM) stays as delivered. A species or serovar it would
# count on its own (Legionella pneumophila) goes under the listed name, so
# that a listed pathogen is one pathogen however a laboratory reports it.
ev_match_names <- function(pathogen, marker, listed = ev_pathogens()) {
  names <- ev_ns$episodic_pathogen_resolve(pathogen)
  at <- match(ev_ns$episodic_pathogen_key(pathogen), names$name_key)
  known <- !is.na(at) & names$status[at] == "resolved"
  out <- data.frame(
    pathogen = pathogen, marker = marker, recognised = known,
    listed = NA_character_, counted_as = pathogen, stringsAsFactors = FALSE
  )
  if (!any(known)) {
    return(out)
  }
  applied <- ev_ns$episodic_marker_apply(
    names$pathogen_id[at[known]], names$pathogen[at[known]], marker[known]
  )
  read <- applied$resolved
  ancestry <- ev_ns$episodic_pathogen_ancestry(combined = unique(read$pathogen_id))
  wanted <- strsplit(listed$ids, ";", fixed = TRUE)
  ids <- unique(read$pathogen_id)
  found <- lapply(ids, function(id) {
    counted <- c(id, ancestry$ancestor_id[ancestry$pathogen_id == id])
    first_in <- function(x) which(vapply(wanted, function(w) any(w %in% x), logical(1)))[1]
    direct <- first_in(counted)
    # The first id of a listed pathogen is its own; any other widens what
    # belongs to it (Giardia, for a laboratory that says G. duodenalis).
    if (!is.na(direct) && wanted[[direct]][1] %in% counted) {
      return(list(row = direct, rename = FALSE))
    }
    list(row = first_in(c(counted, ev_ns$episodic_taxon_lineage(id))), rename = TRUE)
  })
  row <- vapply(found, `[[`, integer(1), "row")[match(read$pathogen_id, ids)]
  rename <- vapply(found, `[[`, logical(1), "rename")[match(read$pathogen_id, ids)]
  out$listed[known] <- listed$pathogen[row]
  put <- known
  put[known] <- !is.na(row) & rename
  out$counted_as[put] <- out$listed[put]
  attr(out, "unread") <- applied$unread[c("marker", "pathogen", "reason")]
  out
}

# Check a site's cases and keep those the validation is about.
#
# cases             the case data (see vignette("data-format")), all
#                   positives of the study period or only those of the
#                   listed pathogens; an extra column `result_date` may hold
#                   the day each result was reported
# province_map      path to a CSV with `pc` and `province_code`, or NULL for
#                   no detection at province level
# names_reviewed    TRUE once the names EpiSODIC does not recognise have been
#                   looked at: a listed pathogen among them would be missed
ev_prepare <- function(cases,
                       province_map = NULL,
                       names_reviewed = FALSE,
                       period = ev_period(),
                       listed = ev_pathogens()) {
  cases <- as.data.frame(cases, stringsAsFactors = FALSE)
  result_date <- cases$result_date
  cases$result_date <- NULL
  ev_ns$episodic_validate_cases(cases)
  if (!is.null(province_map)) {
    province_map <- normalizePath(province_map, mustWork = TRUE)
  }
  cases$sample_date <- as.Date(cases$sample_date)
  result_date <- if (is.null(result_date)) rep(as.Date(NA), nrow(cases)) else as.Date(result_date)
  n_delivered <- nrow(cases)

  inside <- cases$sample_date >= period$data_from & cases$sample_date <= period$last_run
  cases <- cases[inside, , drop = FALSE]
  result_date <- result_date[inside]
  if (nrow(cases) == 0) {
    stop("No case was sampled within the study period.", call. = FALSE)
  }
  if (min(cases$sample_date) > period$data_from + 31) {
    warning(
      "The first case was sampled on ", min(cases$sample_date), ", but the data must start on ",
      period$data_from, ". Without the full history the statistical detectors have less to go on ",
      "than in the study.",
      call. = FALSE
    )
  }

  marker <- if ("marker" %in% names(cases)) as.character(cases$marker) else rep(NA_character_, nrow(cases))
  pair <- paste(cases$pathogen, marker, sep = "\r")
  first <- !duplicated(pair)
  names <- ev_match_names(as.character(cases$pathogen)[first], marker[first], listed)
  unread <- attr(names, "unread")
  at <- match(pair, pair[first])
  names$n_rows <- tabulate(at, nbins = nrow(names))

  unknown <- names[!names$recognised, , drop = FALSE]
  if (nrow(unknown) > 0) {
    unknown <- stats::aggregate(n_rows ~ pathogen, data = unknown, FUN = sum)
    unknown <- unknown[order(-unknown$n_rows), , drop = FALSE]
    rownames(unknown) <- NULL
  }
  if (nrow(unknown) > 0 && !isTRUE(names_reviewed)) {
    message(
      nrow(unknown), " name(s) in the data are not recognised, in ", sum(unknown$n_rows), " row(s). ",
      "The most frequent:\n",
      paste0("  ", utils::head(unknown$pathogen, 25), " (", utils::head(unknown$n_rows, 25), ")", collapse = "\n"),
      "\nRename those that are a listed pathogen in your extract, then call ev_prepare() again with ",
      "names_reviewed = TRUE. All of them are in the `unrecognised` table of the error object:\n",
      "  tryCatch(ev_prepare(cases), ev_names = function(e) e$unrecognised)"
    )
    stop(structure(
      class = c("ev_names", "error", "condition"),
      list(message = "Names that are not recognised must be reviewed first.", call = NULL, unrecognised = unknown)
    ))
  }

  keep <- !is.na(names$listed[at])
  used <- cases[keep, , drop = FALSE]
  used$pathogen <- names$counted_as[at][keep]
  result_date <- result_date[keep]
  if (nrow(used) == 0) {
    stop("None of the cases is of a listed pathogen.", call. = FALSE)
  }
  # A run is handed what the laboratory had reported by then. A result
  # cannot be reported before its sample was taken; one that says so, or
  # says nothing, counts from the day of sampling.
  known_date <- !is.na(result_date) & result_date >= used$sample_date
  available <- used$sample_date
  available[known_date] <- result_date[known_date]

  who <- names$listed[at][keep]
  per_pathogen <- data.frame(
    pathogen = listed$pathogen,
    rows = as.integer(table(factor(who, listed$pathogen))),
    in_study_year = as.integer(table(factor(who[used$sample_date > period$first_run - 7], listed$pathogen))),
    delivered_as = vapply(listed$pathogen, function(p) {
      paste(unique(names$pathogen[which(names$listed == p)]), collapse = "; ")
    }, character(1)),
    row.names = NULL, stringsAsFactors = FALSE
  )
  rownames(used) <- NULL
  structure(
    list(
      cases = used,
      available = available,
      listed = who,
      province_map = province_map,
      period = period,
      per_pathogen = per_pathogen,
      unrecognised = unknown,
      unread_markers = unread,
      counts = list(
        n_rows_delivered = n_delivered,
        n_rows_used = nrow(used),
        n_rows_unrecognised = as.integer(sum(unknown$n_rows)),
        share_result_date = mean(known_date)
      )
    ),
    class = "ev_data"
  )
}

print.ev_data <- function(x, ...) {
  cat(
    "Rows delivered: ", x$counts$n_rows_delivered, "\n",
    "Rows used:      ", x$counts$n_rows_used, " (listed pathogens, ", format(x$period$data_from), " to ",
    format(x$period$last_run), ")\n",
    "Result dates:   ", round(100 * x$counts$share_result_date), "% of the rows\n",
    "Province level: ", if (is.null(x$province_map)) "no, there is no province map" else "yes", "\n\n",
    sep = ""
  )
  print(x$per_pathogen, right = FALSE, row.names = FALSE)
  if (NROW(x$unread_markers) > 0) {
    cat("\nMarkers that are not read, so that their cases count towards the species alone:\n")
    print(x$unread_markers, right = FALSE, row.names = FALSE)
  }
  absent <- x$per_pathogen$pathogen[x$per_pathogen$rows == 0]
  if (length(absent) > 0) {
    cat("\nNot in the data at all, please check that this is right: ", paste(absent, collapse = ", "), "\n", sep = "")
  }
  invisible(x)
}

# --------------------------------------------------------------------
# 2. Replay the weekly runs
# --------------------------------------------------------------------

ev_path <- function(dir, ...) file.path(dir, ...)

ev_with_province_map <- function(province_map, code) {
  before <- Sys.getenv("EPISODIC_PC_PROVINCE_MAP", unset = NA)
  on.exit(
    if (is.na(before)) {
      Sys.unsetenv("EPISODIC_PC_PROVINCE_MAP")
    } else {
      Sys.setenv(EPISODIC_PC_PROVINCE_MAP = before)
    }
  )
  if (is.null(province_map)) {
    Sys.unsetenv("EPISODIC_PC_PROVINCE_MAP")
  } else {
    Sys.setenv(EPISODIC_PC_PROVINCE_MAP = province_map)
  }
  force(code)
}

ev_query <- function(db_path, sql) {
  con <- ev_ns$episodic_db_connect(db_path)
  on.exit(DBI::dbDisconnect(con))
  ev_ns$episodic_db_get_query(con, sql)
}

# The date of the last run a replay completed, or NA before its first.
ev_last_run <- function(db_path) {
  if (!file.exists(db_path)) {
    return(as.Date(NA))
  }
  done <- ev_query(
    db_path,
    "SELECT MAX(run_date) AS last FROM episodic_detection_run WHERE status IN ('success', 'partial')"
  )$last
  as.Date(substr(done, 1, 10))
}

# What stood on the board after a run.
ev_snapshot <- function(db_path, run_date) {
  board <- ev_query(
    db_path,
    "SELECT cluster_id, priority_score,
            (SELECT COUNT(*) FROM episodic_cluster_case cc
              WHERE cc.cluster_id = episodic_cluster.cluster_id) AS n_cases,
            (suppressed_by IS NULL AND merged_into IS NULL) AS shown
       FROM episodic_cluster WHERE origin = 'detected'"
  )
  if (nrow(board) == 0) {
    return(NULL)
  }
  # What the dashboard lists as open: EpiSODIC closes an entry by itself
  # when nothing new is detected for some time.
  con <- ev_ns$episodic_db_connect(db_path)
  on.exit(DBI::dbDisconnect(con))
  open <- lapply(c("outbreak", "epidemic"), function(scale) {
    ev_ns$episodic_db_clusters_not_closed(con, scale)$cluster_id
  })
  board$open <- board$cluster_id %in% unlist(open)
  cbind(run_date = run_date, board)
}

ev_save <- function(x, path) {
  part <- paste0(path, ".part")
  saveRDS(x, part)
  if (!file.rename(part, path)) {
    stop("Could not write ", path, ".", call. = FALSE)
  }
}

# Run EpiSODIC once for every week of the study, as it would have run at the
# time. Calling this again after an interruption continues where it stopped.
ev_replay <- function(data, dir) {
  stopifnot("`data` must come from ev_prepare()" = inherits(data, "ev_data"))
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  db_path <- ev_path(dir, "replay.sqlite")
  log_path <- ev_path(dir, "replay.rds")
  stamp <- digest::digest(data[c("cases", "available", "province_map", "period")])
  log <- if (file.exists(log_path)) {
    readRDS(log_path)
  } else if (file.exists(db_path)) {
    stop(dir, " holds a database but no record of its replay; use an empty folder.", call. = FALSE)
  } else {
    list(
      stamp = stamp, period = data$period, province_map = data$province_map, counts = data$counts,
      version = ev_version(), listed = stats::setNames(data$listed, data$cases$source_key),
      snapshots = list()
    )
  }
  if (!identical(log$stamp, stamp)) {
    stop("The replay in ", dir, " was started on other data; use an empty folder.", call. = FALSE)
  }
  if (!identical(log$version, ev_version())) {
    stop("The replay in ", dir, " was started with another version of a package; use an empty folder.", call. = FALSE)
  }
  ev_save(log, log_path)

  run_dates <- ev_run_dates(data$period)
  last <- ev_last_run(db_path)
  if (!is.na(last) && !format(last) %in% names(log$snapshots)) {
    log$snapshots[format(last)] <- list(ev_snapshot(db_path, last))
    ev_save(log, log_path)
  }
  todo <- run_dates[is.na(last) | run_dates > last]
  ev_say(length(todo), " of ", length(run_dates), " weekly runs to do")
  for (run_date in as.list(todo)) {
    started <- Sys.time()
    new <- data$available <= run_date & (is.na(last) | data$available > last)
    run <- function() {
      suppressMessages(episodic_run_cron(
        cases = data$cases[new, , drop = FALSE],
        db_path = db_path,
        episodic_config_path = NA,
        pathogen_config_path = NA,
        host = "external-validation",
        account = "external-validation",
        run_date = run_date,
        backfill = FALSE
      ))
    }
    # A week without any new result is run like any other; the warning that
    # there are no rows is about an extract gone wrong, which this is not.
    ev_with_province_map(data$province_map, if (any(new)) run() else suppressWarnings(run()))
    if (!identical(ev_last_run(db_path), run_date)) {
      stop("The run of ", run_date, " did not complete.", call. = FALSE)
    }
    log$snapshots[format(run_date)] <- list(ev_snapshot(db_path, run_date))
    ev_save(log, log_path)
    last <- run_date
    ev_say(
      "run of ", format(run_date), " done in ",
      round(as.numeric(difftime(Sys.time(), started, units = "secs"))), " s, ",
      sum(run_dates > run_date), " to go"
    )
  }
  if (!file.exists(ev_path(dir, "worklist.csv"))) {
    ev_make_worklist(dir)
  }
  invisible(ev_worklist(dir))
}

# The versions a replay rests on. Detection is EpiSODIC's own code and
# that of the packages it fits with.
ev_version <- function() {
  version <- function(p) as.character(utils::packageVersion(p))
  commit <- utils::packageDescription("EpiSODIC")$RemoteSha
  list(
    episodic = version("EpiSODIC"),
    commit = if (is.null(commit)) NA_character_ else commit,
    config_hash = ev_ns$episodic_config_hash(ev_ns$episodic_config_resolve(NA))$hash,
    amr = version("AMR"),
    surveillance = version("surveillance"),
    r = as.character(getRversion())
  )
}

# --------------------------------------------------------------------
# 3. What there is to assess
# --------------------------------------------------------------------

# Every outbreak and epidemic the replay raised, with whether it counts:
# opened during a run that counts, standing on the board in its own right
# at the end, and raised by more than the seasonal method alone, which says
# that a season has started and not that there is an outbreak. These are
# the rules of the study on generated outbreaks.
ev_board <- function(dir) {
  log <- readRDS(ev_path(dir, "replay.rds"))
  db_path <- ev_path(dir, "replay.sqlite")
  if (!identical(ev_last_run(db_path), log$period$last_run)) {
    stop("The replay in ", dir, " is not finished; call ev_replay() again.", call. = FALSE)
  }
  snapshots <- do.call(rbind, log$snapshots)
  board <- ev_query(
    db_path,
    "SELECT c.cluster_id, c.first_day, c.last_day, c.scale, s.level, s.pathogen,
            (SELECT COUNT(*) FROM episodic_cluster_case cc WHERE cc.cluster_id = c.cluster_id) AS n_cases,
            s.region_code, s.ward, i.display_name AS institution,
            (c.suppressed_by IS NULL AND c.merged_into IS NULL) AS shown
       FROM episodic_cluster c
       JOIN episodic_stream s ON s.stream_id = c.stream_id
       LEFT JOIN episodic_institution i ON i.institution_id = s.institution_id
      WHERE c.origin = 'detected' ORDER BY c.cluster_id"
  )
  if (nrow(board) == 0) {
    return(board)
  }
  raised_by <- ev_query(
    db_path, "SELECT DISTINCT cluster_id, detector FROM episodic_detection WHERE cluster_id IS NOT NULL"
  )
  detectors <- split(raised_by$detector, factor(raised_by$cluster_id, board$cluster_id))
  board$detectors <- unname(vapply(detectors, function(d) paste(sort(d), collapse = "+"), character(1)))
  seen <- split(snapshots, factor(snapshots$cluster_id, board$cluster_id))
  board$opened <- as.Date(vapply(seen, function(d) as.numeric(min(d$run_date)), numeric(1)), origin = "1970-01-01")
  on_board <- lapply(seen, function(d) d[d$shown == 1 & d$run_date >= log$period$first_run, , drop = FALSE])
  first <- function(column) {
    vapply(on_board, function(d) {
      if (nrow(d) == 0) NA_real_ else as.numeric(d[[column]][which.min(d$run_date)])
    }, numeric(1))
  }
  board$first_shown <- as.Date(first("run_date"), origin = "1970-01-01")
  board$n_first_shown <- first("n_cases")
  board$priority <- first("priority_score")
  board$weeks_open <- vapply(on_board, function(d) sum(d$open), integer(1))
  board$season_signal <- ev_ns$episodic_validation_season_signal(board$detectors)
  board$in_warmup <- board$opened < log$period$first_run
  board$counts <- board$shown == 1 & !board$season_signal & !board$in_warmup
  board
}

# The assessors' list, in an order drawn at random and kept here only:
# whoever stops half way has then judged a random sample, and the order
# says nothing about when an outbreak was.
ev_make_worklist <- function(dir) {
  board <- ev_board(dir)
  board <- board[board$counts, , drop = FALSE]
  board <- board[sample.int(nrow(board)), , drop = FALSE]
  place <- ifelse(is.na(board$institution), board$region_code, board$institution)
  worklist <- data.frame(
    id = seq_len(nrow(board)),
    cluster_id = board$cluster_id,
    open_with = sprintf("?cluster=%d", as.integer(board$cluster_id)),
    kind = board$scale,
    pathogen = board$pathogen,
    place = ifelse(is.na(board$ward), place, paste(place, board$ward, sep = ", ")),
    first_day = board$first_day,
    last_day = board$last_day,
    n_cases = board$n_cases,
    stringsAsFactors = FALSE
  )
  utils::write.csv(worklist, ev_path(dir, "worklist.csv"), row.names = FALSE, na = "")
  ev_say(nrow(worklist), " outbreaks and epidemics to assess, listed in ", ev_path(dir, "worklist.csv"))
  invisible(worklist)
}

ev_worklist <- function(dir) {
  utils::read.csv(ev_path(dir, "worklist.csv"), stringsAsFactors = FALSE)
}

# --------------------------------------------------------------------
# 4. Assess
# --------------------------------------------------------------------

ev_assessor_db <- function(dir, assessor) {
  stopifnot("`assessor` must be \"A\" or \"B\"" = length(assessor) == 1 && assessor %in% c("A", "B"))
  ev_path(dir, paste0("assessor_", assessor, ".sqlite"))
}

# Give an assessor a copy of the board of their own, so that neither sees
# what the other wrote. A is the first assessor, whose verdicts are the main
# result; B judges independently.
ev_add_assessor <- function(dir, assessor, username, full_name, email, password) {
  ev_board(dir)
  db_path <- ev_assessor_db(dir, assessor)
  if (file.exists(db_path)) {
    stop("Assessor ", assessor, " already has a board in ", dir, ".", call. = FALSE)
  }
  con <- ev_ns$episodic_db_connect(ev_path(dir, "replay.sqlite"))
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "VACUUM INTO ?", params = list(db_path))
  episodic_add_user(
    db_path, username = username, full_name = full_name, email = email, password = password
  )
  invisible(db_path)
}

ev_dashboard <- function(dir, assessor, lang = Sys.getenv("EPISODIC_LANGUAGE"), ...) {
  db_path <- ev_assessor_db(dir, assessor)
  if (!file.exists(db_path)) {
    stop("Assessor ", assessor, " has no board yet; see ev_add_assessor().", call. = FALSE)
  }
  log <- readRDS(ev_path(dir, "replay.rds"))
  ev_with_province_map(log$province_map, episodic_run_app(db_path, lang = lang, ...))
}

ev_verdicts <- c(
  "confirmed_epidemic", "possible_epidemic", "cluster_not_yet", "expected_variation", "artefact"
)

# An assessor's latest verdict on each entry of the worklist, one of the
# five; NA without a board, "not_assessed" without a verdict.
ev_read_verdicts <- function(dir, assessor, worklist = ev_worklist(dir)) {
  db_path <- ev_assessor_db(dir, assessor)
  if (!file.exists(db_path)) {
    return(rep(NA_character_, nrow(worklist)))
  }
  events <- ev_query(
    db_path, "SELECT cluster_id, verdict FROM episodic_assessment_event WHERE verdict IS NOT NULL ORDER BY event_id"
  )
  events <- events[events$verdict %in% ev_verdicts, , drop = FALSE]
  latest <- events[!duplicated(events$cluster_id, fromLast = TRUE), , drop = FALSE]
  verdict <- latest$verdict[match(worklist$cluster_id, latest$cluster_id)]
  ifelse(is.na(verdict), "not_assessed", verdict)
}

# How far each assessor is, and what comes next on the list.
ev_progress <- function(dir) {
  worklist <- ev_worklist(dir)
  for (assessor in c("A", "B")) {
    verdict <- ev_read_verdicts(dir, assessor, worklist)
    if (nrow(worklist) > 0 && all(is.na(verdict))) {
      cat("Assessor ", assessor, ": no board\n", sep = "")
      next
    }
    open <- which(verdict == "not_assessed")
    cat(
      "Assessor ", assessor, ": ", nrow(worklist) - length(open), " of ", nrow(worklist), " assessed",
      if (length(open) > 0) paste0("; next: number ", open[1], ", ", worklist$open_with[open[1]]), "\n",
      sep = ""
    )
  }
  invisible(NULL)
}

# --------------------------------------------------------------------
# 5. File the results
# --------------------------------------------------------------------

# Entries that are one event, such as one seen under two names or at two
# levels: two entries of which the larger has at least half its cases in
# common with the other. A regional epidemic is therefore not the same
# event as each institution's outbreak within it.
ev_events <- function(members) {
  n <- length(members)
  event <- seq_len(n)
  for (i in seq_len(n)) {
    for (j in seq_len(i - 1L)) {
      shared <- length(intersect(members[[i]], members[[j]]))
      if (shared > 0 && shared >= 0.5 * max(length(members[[i]]), length(members[[j]]))) {
        event[event == event[i]] <- event[j]
      }
    }
  }
  match(event, unique(event))
}

# Write the two files that may leave the site: outbreaks.csv, one row per
# outbreak or epidemic, and about.csv, what the replay was run on. Neither
# holds a date, a place, a patient, a case or anything an assessor typed,
# and a pathogen with fewer than `min_per_pathogen` entries is named by its
# group only.
ev_file_results <- function(dir, site, out = ev_path(dir, paste0("results_", site)), min_per_pathogen = 5L) {
  log <- readRDS(ev_path(dir, "replay.rds"))
  worklist <- ev_worklist(dir)
  board <- ev_board(dir)
  at <- match(worklist$cluster_id, board$cluster_id)
  if (anyNA(at) || nrow(worklist) != sum(board$counts)) {
    stop("The worklist in ", dir, " does not match its replay.", call. = FALSE)
  }
  mine <- board[at, , drop = FALSE]

  members <- ev_query(
    ev_path(dir, "replay.sqlite"),
    "SELECT cc.cluster_id, c.source_key FROM episodic_cluster_case cc JOIN episodic_case c ON c.case_id = cc.case_id"
  )
  members <- split(members$source_key, factor(members$cluster_id, worklist$cluster_id))
  listed <- ev_pathogens()
  pathogen <- vapply(members, function(keys) {
    counted <- table(factor(log$listed[keys], listed$pathogen))
    names(counted)[which.max(counted)]
  }, character(1))
  group <- listed$group[match(pathogen, listed$pathogen)]
  few <- pathogen %in% names(which(table(pathogen) < min_per_pathogen))
  raised_by <- strsplit(mine$detectors, "+", fixed = TRUE)
  raised <- function(detector) vapply(raised_by, function(d) detector %in% d, logical(1))
  n <- nrow(worklist)
  verdict_b <- ev_read_verdicts(dir, "B", worklist)

  outbreaks <- data.frame(
    site = rep(site, n),
    id = worklist$id,
    event = ev_events(members),
    pathogen_group = group,
    pathogen = unname(ifelse(few, "too few to name", pathogen)),
    kind = mine$scale,
    level = sub("^pathogen_", "", mine$level),
    farrington = raised("farrington"),
    same_place = raised("same_place"),
    cusum = raised("cusum"),
    mem = raised("mem"),
    rare_trigger = raised("rare_trigger"),
    n_cases_first_shown = as.integer(mine$n_first_shown),
    n_cases = as.integer(mine$n_cases),
    duration_days = as.integer(as.Date(mine$last_day) - as.Date(mine$first_day)) + 1L,
    days_to_detection = as.integer(mine$first_shown - as.Date(mine$first_day)),
    weeks_open = as.integer(mine$weeks_open),
    priority_score = round(unname(mine$priority), 1),
    verdict_a = ev_read_verdicts(dir, "A", worklist),
    verdict_b = verdict_b,
    stringsAsFactors = FALSE
  )
  runs <- ev_query(
    ev_path(dir, "replay.sqlite"),
    "SELECT COUNT(*) AS n_cases FROM episodic_case"
  )
  streams <- ev_query(
    ev_path(dir, "replay.sqlite"),
    "SELECT n_streams FROM episodic_detection_run WHERE status IN ('success', 'partial') ORDER BY run_date DESC LIMIT 1"
  )
  about <- list(
    format = 1L,
    site = site,
    episodic = log$version$episodic,
    commit = log$version$commit,
    config_hash = log$version$config_hash,
    amr = log$version$amr,
    surveillance = log$version$surveillance,
    r = log$version$r,
    data_from = format(log$period$data_from),
    first_run = format(log$period$first_run),
    last_run = format(log$period$last_run),
    warmup_weeks = log$period$warmup_weeks,
    n_runs = length(ev_run_dates(log$period)) - log$period$warmup_weeks,
    n_rows_delivered = log$counts$n_rows_delivered,
    n_rows_used = log$counts$n_rows_used,
    n_rows_unrecognised = log$counts$n_rows_unrecognised,
    share_result_date = round(log$counts$share_result_date, 3),
    n_cases = runs$n_cases,
    n_streams = streams$n_streams,
    province_level = !is.null(log$province_map),
    n_shown = n,
    n_season_signals = sum(board$shown == 1 & board$season_signal & !board$in_warmup),
    n_opened_in_warmup = sum(board$shown == 1 & !board$season_signal & board$in_warmup),
    min_per_pathogen = as.integer(min_per_pathogen)
  )
  about <- data.frame(
    item = names(about),
    value = vapply(about, function(v) if (is.na(v)) "" else as.character(v), character(1)),
    row.names = NULL, stringsAsFactors = FALSE
  )
  ev_check_results(outbreaks, about)
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  utils::write.csv(outbreaks, file.path(out, "outbreaks.csv"), row.names = FALSE, na = "")
  utils::write.csv(about, file.path(out, "about.csv"), row.names = FALSE, na = "")
  left <- sum(outbreaks$verdict_a == "not_assessed", na.rm = TRUE)
  if (n > 0 && all(is.na(outbreaks$verdict_a))) {
    warning("There is no first assessor yet: the file holds no verdicts.", call. = FALSE)
  } else if (left > 0) {
    warning(left, " of ", n, " entries have no verdict of the first assessor; they are filed as such.", call. = FALSE)
  }
  ev_say("results written to ", out)
  invisible(out)
}

# What each column of a results file may hold, and nothing else: checked
# before a file is written, so that free text or an identifier cannot leave
# the site, and again when it is read.
ev_check_results <- function(outbreaks, about, listed = ev_pathogens()) {
  whole <- function(from) function(x) is.numeric(x) && !anyNA(x) && all(x == round(x) & x >= from)
  one_of <- function(allowed, na = FALSE) function(x) all((na & is.na(x)) | x %in% allowed)
  flag <- function(x) is.logical(x) && !anyNA(x)
  verdict <- function(x) all(is.na(x)) || all(x %in% c(ev_verdicts, "not_assessed"))
  label <- function(x) all(!is.na(x) & grepl("^[a-z0-9_]{1,20}$", x)) && length(unique(x)) <= 1
  columns <- list(
    site = label,
    id = function(x) identical(as.integer(x), seq_along(x)),
    event = whole(1),
    pathogen_group = one_of(unique(listed$group)),
    pathogen = one_of(c(listed$pathogen, "too few to name")),
    kind = one_of(c("outbreak", "epidemic")),
    level = one_of(c("ward", "institution", "area", "province", "region")),
    farrington = flag, same_place = flag, cusum = flag, mem = flag, rare_trigger = flag,
    n_cases_first_shown = whole(1),
    n_cases = whole(1),
    duration_days = whole(1),
    days_to_detection = whole(0),
    weeks_open = whole(0),
    priority_score = function(x) is.numeric(x) && !anyNA(x) && all(x >= 0 & x <= 100),
    verdict_a = verdict,
    verdict_b = verdict
  )
  refuse <- function(...) stop("This is not a valid results file: ", ..., ".", call. = FALSE)
  if (!identical(names(outbreaks), names(columns))) {
    refuse("its columns are not those of outbreaks.csv")
  }
  if (nrow(outbreaks) > 0) {
    for (column in names(columns)) {
      if (!isTRUE(columns[[column]](outbreaks[[column]]))) {
        refuse("column `", column, "` holds something it may not")
      }
    }
  }
  items <- c(
    "format", "site", "episodic", "commit", "config_hash", "amr", "surveillance", "r",
    "data_from", "first_run", "last_run", "warmup_weeks", "n_runs", "n_rows_delivered", "n_rows_used",
    "n_rows_unrecognised", "share_result_date", "n_cases", "n_streams", "province_level", "n_shown",
    "n_season_signals", "n_opened_in_warmup", "min_per_pathogen"
  )
  if (!identical(names(about), c("item", "value")) || !identical(about$item, items)) {
    refuse("its items are not those of about.csv")
  }
  value <- stats::setNames(as.character(about$value), about$item)
  if (!all(is.na(value) | grepl("^[A-Za-z0-9_.-]*$", value))) {
    refuse("about.csv holds something it may not")
  }
  if (!label(value[["site"]]) || (nrow(outbreaks) > 0 && outbreaks$site[1] != value[["site"]])) {
    refuse("the site must be one short label of lower case letters, digits and underscores")
  }
  if (as.integer(value[["n_shown"]]) != nrow(outbreaks)) {
    refuse("outbreaks.csv does not have the number of rows about.csv says")
  }
  invisible(TRUE)
}
