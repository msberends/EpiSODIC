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

#' The formal names of the pathogens on the rare-trigger list
#'
#' @param config The resolved configuration.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @return A character vector; empty when the list is.
#' @keywords internal
#' @noRd
episodic_pathogen_rare_names <- function(config, con = NULL) {
  episodic_pathogen_config_names(
    unlist(config$rare_trigger$pathogens),
    con = con,
    where = episodic_pathogen_rare_where
  )
}

episodic_pathogen_rare_where <- "rare_trigger.pathogens in the configuration"

#' Hold, drop and resolve the pathogen names of a run's cases
#'
#' Run before the detection transaction, in a transaction of its own, so
#' that what it records survives a run that stops: a first run refused
#' because names are held still leaves those names, and their cases, for
#' an admin to decide on. It writes nothing a detection reads.
#'
#' Every name this instance knows is resolved afresh, not only this
#' batch's, so a decision an admin took since the last run is in force on
#' this one: the registry (`episodic_pathogen_name`) always says what the
#' next run will do with each name.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param cases The run's combined case rows.
#' @param origin_instance_id One value per row of `cases`.
#' @param run_id The current run.
#' @param config The resolved configuration.
#' @return A list: `cases` and `origin_instance_id` (the rows to take in
#'   now), `resolved` (their `pathogen_id` and `pathogen`, from the name
#'   and the `marker` column together), `unread` (the markers that could
#'   not be read, `episodic_marker_apply()`), `names` (the resolution of
#'   every known name), `n_held` (rows of this batch set aside) and
#'   `n_excluded` (rows of this batch dropped as not a pathogen).
#' @keywords internal
#' @noRd
episodic_pathogen_cases_prepare <- function(con, cases, origin_instance_id, run_id, config) {
  origin_instance_id <- rep_len(as.character(origin_instance_id), nrow(cases))
  rare <- episodic_pathogen_rare_names(config, con = con)
  known <- episodic_db_get_query(
    con,
    "SELECT name_key, reported FROM episodic_pathogen_name"
  )
  names <- episodic_pathogen_resolve(
    c(as.character(cases$pathogen), as.character(known$reported)),
    con = con,
    rare = rare
  )
  names$is_new <- !names$name_key %in% known$name_key

  at <- match(episodic_pathogen_key(cases$pathogen), names$name_key)
  status <- names$status[at]
  held <- status == "held"
  if (any(held)) {
    rows <- cases[held, , drop = FALSE]
    episodic_db_write_many(
      con,
      table = "episodic_case_held",
      cols = c(
        "source_key", "name_key", "sample_date", "origin_instance_id",
        "case_json", "held_run_id"
      ),
      values = list(
        source_key = as.character(rows$source_key),
        name_key = names$name_key[at[held]],
        sample_date = episodic_sql_date(rows$sample_date),
        origin_instance_id = origin_instance_id[held],
        case_json = episodic_pathogen_case_json(rows),
        held_run_id = rep(run_id, nrow(rows))
      ),
      # A row delivered again while held is held as delivered last, as a
      # case on file would be: the latest delivery is the laboratory's
      # current word on it.
      key_cols = "source_key",
      update_cols = c("name_key", "sample_date", "origin_instance_id", "case_json")
    )
  }
  names <- episodic_pathogen_registry_write(con, names, run_id, seen = unique(at))

  take <- status == "resolved"
  read <- episodic_marker_apply(
    names$pathogen_id[at[take]],
    names$pathogen[at[take]],
    cases[["marker"]][take],
    con = con
  )
  list(
    cases = cases[take, , drop = FALSE],
    origin_instance_id = origin_instance_id[take],
    resolved = read$resolved,
    unread = read$unread,
    names = names,
    n_held = sum(held),
    n_excluded = sum(status == "excluded")
  )
}

#' Write the registry of pathogen names
#'
#' One row per name, inserted the first time a run sees it and brought up
#' to date on every run after. `n_held` is counted from the held cases
#' themselves, never carried forward, so it cannot drift from them.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param names From `episodic_pathogen_resolve()`.
#' @param run_id The current run.
#' @param seen Rows of `names` this run's batch delivered: their
#'   `last_seen_run` moves to `run_id`.
#' @return Invisibly, `names` with `n_held` added.
#' @keywords internal
#' @noRd
episodic_pathogen_registry_write <- function(con, names, run_id, seen = integer(0)) {
  if (nrow(names) == 0) {
    names$n_held <- integer(0)
    return(invisible(names))
  }
  counts <- episodic_db_get_query(
    con,
    "SELECT name_key, COUNT(*) AS n FROM episodic_case_held GROUP BY name_key"
  )
  n_held <- counts$n[match(names$name_key, counts$name_key)]
  n_held[is.na(n_held)] <- 0L
  on_file <- episodic_db_get_query(
    con,
    "SELECT name_key, last_seen_run FROM episodic_pathogen_name"
  )
  last_seen <- on_file$last_seen_run[match(names$name_key, on_file$name_key)]
  is_seen <- seq_len(nrow(names)) %in% seen | is.na(last_seen)
  last_seen[is_seen] <- run_id
  method <- names$method
  episodic_db_write_many(
    con,
    table = "episodic_pathogen_name",
    cols = c(
      "name_key", "reported", "status", "method", "pathogen_id", "pathogen",
      "suggestion_id", "suggestion_score", "urgent", "n_held",
      "first_seen_run", "last_seen_run"
    ),
    values = list(
      name_key = names$name_key,
      reported = names$reported,
      status = names$status,
      method = method,
      pathogen_id = names$pathogen_id,
      pathogen = names$pathogen,
      suggestion_id = names$suggestion_id,
      suggestion_score = names$suggestion_score,
      urgent = as.integer(names$urgent),
      n_held = as.integer(n_held),
      first_seen_run = rep(run_id, nrow(names)),
      last_seen_run = as.integer(last_seen)
    ),
    key_cols = "name_key",
    update_cols = c(
      "status", "method", "pathogen_id", "pathogen", "suggestion_id",
      "suggestion_score", "urgent", "n_held", "last_seen_run"
    )
  )
  names$n_held <- as.integer(n_held)
  invisible(names)
}

#' A case row as the JSON it is held in
#'
#' Every column of the case data interface, absent ones included as
#' `null`, so the row reads back in the same shape whichever columns the
#' feed happened to supply.
#'
#' @param rows Case rows.
#' @return A character vector, one JSON object per row.
#' @keywords internal
#' @noRd
episodic_pathogen_case_json <- function(rows) {
  vapply(seq_len(nrow(rows)), function(i) {
    row <- lapply(episodic_case_columns, function(col) {
      if (!col %in% names(rows)) {
        return(NULL)
      }
      value <- rows[[col]][i]
      if (is.na(value)) {
        return(NULL)
      }
      if (inherits(value, "Date")) {
        return(format(value, "%Y-%m-%d"))
      }
      if (is.factor(value)) {
        return(as.character(value))
      }
      value
    })
    names(row) <- episodic_case_columns
    as.character(jsonlite::toJSON(row, auto_unbox = TRUE, null = "null", digits = NA))
  }, character(1))
}

#' Case rows back from the JSON they were held in
#'
#' @param json A character vector from `episodic_pathogen_case_json()`.
#' @return A data frame with every column of the case data interface.
#' @keywords internal
#' @noRd
episodic_pathogen_case_from_json <- function(json) {
  rows <- lapply(json, function(j) {
    x <- jsonlite::fromJSON(j, simplifyVector = FALSE)
    vapply(episodic_case_columns, function(col) {
      v <- x[[col]]
      if (is.null(v)) NA_character_ else as.character(v)
    }, character(1))
  })
  out <- as.data.frame(
    do.call(rbind, rows),
    stringsAsFactors = FALSE
  )
  if (length(rows) == 0) {
    out <- as.data.frame(
      stats::setNames(
        rep(list(character(0)), length(episodic_case_columns)),
        episodic_case_columns
      ),
      stringsAsFactors = FALSE
    )
  }
  names(out) <- episodic_case_columns
  rownames(out) <- NULL
  out$sample_date <- as.Date(out$sample_date)
  out$receipt_date <- as.Date(out$receipt_date)
  out$age <- as.integer(out$age)
  # Optional columns that are empty on every row are left out, as the
  # feed would have, rather than handed on as a column of missing text.
  empty <- vapply(out, function(col) all(is.na(col)), logical(1)) &
    !names(out) %in% episodic_case_columns_required
  out[, !empty, drop = FALSE]
}

#' Take held cases back in once their name is decided
#'
#' Inside the detection transaction, so a run that rolls back leaves them
#' held. A case whose name is now a pathogen joins this run's batch, to be
#' validated, deduplicated and inserted like any other; one whose name is
#' now not a pathogen is dropped.
#'
#' A held row that this run's batch delivers again is released with
#' nothing to add: the batch's own copy, the laboratory's latest, is the
#' one taken in.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param names From `episodic_pathogen_cases_prepare()`.
#' @param delivered The `source_key`s this run's batch takes in.
#' @return A list: `cases`, `origin_instance_id`, `resolved`, `unread` (as
#'   in `episodic_pathogen_cases_prepare()`), `source_keys` (every held row
#'   taken in, whichever copy), `n_released` and `n_excluded`.
#' @keywords internal
#' @noRd
episodic_pathogen_cases_release <- function(con, names, delivered = character(0)) {
  decided <- names$name_key[names$status %in% c("resolved", "excluded")]
  none <- list(
    cases = NULL,
    origin_instance_id = character(0),
    resolved = data.frame(pathogen_id = character(0), pathogen = character(0)),
    unread = episodic_marker_apply(character(0), character(0), NULL)$unread,
    source_keys = character(0),
    n_released = 0L,
    n_excluded = 0L
  )
  if (length(decided) == 0) {
    return(none)
  }
  held <- episodic_db_get_query(
    con,
    paste0(
      "SELECT held_id, name_key, origin_instance_id, case_json
         FROM episodic_case_held
        WHERE name_key IN (", paste(rep("?", length(decided)), collapse = ", "), ")
        ORDER BY held_id"
    ),
    params = as.list(decided)
  )
  if (nrow(held) == 0) {
    return(none)
  }
  episodic_db_execute(
    con,
    paste0(
      "DELETE FROM episodic_case_held WHERE held_id IN (",
      paste(rep("?", nrow(held)), collapse = ", "),
      ")"
    ),
    params = as.list(held$held_id)
  )
  at <- match(held$name_key, names$name_key)
  resolved <- names$status[at] == "resolved"
  cases <- episodic_pathogen_case_from_json(held$case_json)
  take <- resolved & !cases$source_key %in% delivered
  read <- episodic_marker_apply(
    names$pathogen_id[at[take]],
    names$pathogen[at[take]],
    cases[["marker"]][take],
    con = con
  )
  list(
    cases = cases[take, , drop = FALSE],
    origin_instance_id = as.character(held$origin_instance_id[take]),
    resolved = read$resolved,
    unread = read$unread,
    source_keys = as.character(cases$source_key[resolved]),
    n_released = sum(resolved),
    n_excluded = sum(!resolved)
  )
}

#' Join the cases released from holding to a run's own
#'
#' The two come with different columns (a feed supplies what it has; a
#' released row has every column it was held with), so each takes the
#' other's absent columns as missing.
#'
#' @param a,b Case rows; `b` may be `NULL`.
#' @return One data frame, `a`'s rows first.
#' @keywords internal
#' @noRd
episodic_pathogen_cases_bind <- function(a, b) {
  if (is.null(b) || nrow(b) == 0) {
    return(a)
  }
  if (nrow(a) == 0) {
    a <- a[, intersect(names(a), names(b)), drop = FALSE]
  }
  cols <- union(names(a), names(b))
  fill <- function(x) {
    for (col in setdiff(cols, names(x))) {
      x[[col]] <- rep(NA, nrow(x))
    }
    for (col in intersect(c("sample_date", "receipt_date"), cols)) {
      x[[col]] <- as.Date(x[[col]])
    }
    x[, cols, drop = FALSE]
  }
  out <- rbind(fill(as.data.frame(a)), fill(b))
  rownames(out) <- NULL
  out
}

#' Say in the run's log what became of the pathogen names
#'
#' With it, which markers could not be read (`episodic_marker_trace()`).
#' A held name is a `warn` line: rows of this instance's data that no
#' detector sees until an admin decides. An urgent one is `danger`: its
#' suggestion is a pathogen on the rare-trigger list, where one case can
#' be the alarm.
#'
#' @param pathogens From `episodic_pathogen_cases_prepare()`.
#' @return Invisible `NULL`.
#' @keywords internal
#' @noRd
episodic_pathogen_trace <- function(pathogens) {
  names <- pathogens$names
  held <- names[names$status == "held", , drop = FALSE]
  n_excluded <- sum(names$status == "excluded")
  episodic_trace(
    "Pathogen names: ",
    episodic_trace_n(nrow(names), "name"),
    " known, ",
    if (nrow(held) == 0 && n_excluded == 0) {
      "all resolved"
    } else {
      episodic_trace_nonzero(c(
        "resolved" = sum(names$status == "resolved"),
        "held" = nrow(held),
        "not a pathogen" = n_excluded
      ))
    },
    "; ",
    episodic_trace_n(nrow(pathogens$cases), "row"),
    " taken in",
    if (pathogens$n_held > 0) paste0(", ", pathogens$n_held, " held") else "",
    if (pathogens$n_excluded > 0) paste0(", ", pathogens$n_excluded, " left out as not a pathogen") else ""
  )
  episodic_marker_trace(pathogens$unread)
  if (nrow(held) == 0) {
    return(invisible(NULL))
  }
  describe <- function(rows) {
    paste0(
      "\"", rows$reported, "\" (", episodic_trace_n(rows$n_held, "case"), ")",
      collapse = ", "
    )
  }
  urgent <- held[held$urgent, , drop = FALSE]
  if (nrow(urgent) > 0) {
    episodic_trace(
      "Held pathogen name(s) that may be a pathogen on the rare-trigger ",
      "list, where a single case can be an alarm: ",
      describe(urgent),
      ". Decide on them first.",
      severity = "danger"
    )
  }
  rest <- held[!held$urgent, , drop = FALSE]
  if (nrow(rest) > 0) {
    episodic_trace(
      "Pathogen name(s) held until an admin decides what they are, their ",
      "cases not counted: ",
      describe(rest),
      severity = "warn"
    )
  }
  invisible(NULL)
}

#' Why a first run cannot go ahead, if it cannot
#'
#' The first run on a database reports the whole case history. Every run
#' after it reports only what falls inside the lookback windows, so a
#' history taken in without the cases of a held name would have those
#' cases arrive later as an afterthought rather than as part of the
#' record. The first run therefore waits until no name is held.
#'
#' @param names From `episodic_pathogen_cases_prepare()`.
#' @param first_run Whether this run is the first on its database.
#' @return A single string, or `NULL` when the run may go ahead.
#' @keywords internal
#' @noRd
episodic_pathogen_first_run_refusal <- function(names, first_run) {
  held <- names[names$status == "held", , drop = FALSE]
  if (!isTRUE(first_run) || nrow(held) == 0) {
    return(NULL)
  }
  paste0(
    "This is the first run on this database, and ", nrow(held),
    " pathogen name(s) in the case data are not resolved to a known ",
    "pathogen (", sum(held$n_held), " case(s) held): ",
    paste0("\"", utils::head(held$reported, 10), "\"", collapse = ", "),
    if (nrow(held) > 10) paste0(" and ", nrow(held) - 10, " more") else "",
    ". The first run reports the whole case history, so it waits until ",
    "every name is decided. Decide on them in the dashboard (Instance, ",
    "Pathogen names) or with episodic_pathogen_decide(), then run again."
  )
}

#' Resolve the pathogen names a configuration uses
#'
#' The rare-trigger list, the `same_place` overrides and the pathogen
#' configuration all name pathogens; each name becomes the formal name the
#' cases carry. Two names for one pathogen in the same place is an error:
#' the configuration would say two things about it.
#'
#' A combined pathogen named in any of the three (`"NDM-Klebsiella
#' pneumoniae"`) is one this instance follows as a pathogen of its own.
#' Each gets a row in the pathogen configuration, marked with its id in
#' `combined_id`. What that row does not say is taken from the group its
#' first marker puts it in, then from its species, then from the defaults
#' every pathogen has, and so is its `same_place` rule; being on the
#' rare-trigger list is not taken over, since that list says itself which
#' pathogens are on it.
#'
#' In the same way a pathogen in the case data that the configuration does
#' not name takes the settings of the nearest pathogen it lies within that
#' it does name (`episodic_pathogen_within()`): *Legionella pneumophila*
#' those of *Legionella*, Norovirus genogroup II those of Norovirus. Its
#' `same_place` rule is looked up apart from its row, as either may be
#' given without the other.
#'
#' @param config The resolved configuration.
#' @param pathogen_config From `episodic_pathogen_config_resolve()`.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @param present The pathogens in the case data: a data frame with
#'   `pathogen_id` and `pathogen`, as `episodic_pathogen_resolve()` returns
#'   it, or `NULL`.
#' @return A list with `config` and `pathogen_config`, the latter with a
#'   column `combined_id`.
#' @keywords internal
#' @noRd
episodic_pathogen_config_apply <- function(config, pathogen_config, con = NULL, present = NULL) {
  twice <- function(original, formal, where) {
    dup <- formal[duplicated(formal)]
    if (length(dup) > 0) {
      clash <- original[formal %in% dup]
      stop(
        where, " names one pathogen more than once: ",
        paste0("\"", clash, "\"", collapse = ", "),
        " (", paste(unique(dup), collapse = ", "), ").",
        call. = FALSE
      )
    }
  }
  named <- data.frame(pathogen = character(0), pathogen_id = character(0))
  if (!is.null(pathogen_config) && nrow(pathogen_config) > 0) {
    where <- "The pathogen configuration"
    formal <- episodic_pathogen_resolve_strict(pathogen_config$pathogen, con = con, where = where)
    twice(pathogen_config$pathogen, formal$pathogen, where)
    pathogen_config$pathogen <- formal$pathogen
    named <- rbind(named, formal)
  }
  if (length(config$rare_trigger$pathogens) > 0) {
    formal <- episodic_pathogen_resolve_strict(
      unlist(config$rare_trigger$pathogens),
      con = con,
      where = episodic_pathogen_rare_where
    )
    config$rare_trigger$pathogens <- unique(formal$pathogen)
    named <- rbind(named, formal)
  }
  overrides <- config$same_place$overrides
  if (length(overrides) > 0) {
    where <- "same_place.overrides in the configuration"
    formal <- episodic_pathogen_resolve_strict(names(overrides), con = con, where = where)
    twice(names(overrides), formal$pathogen, where)
    names(overrides) <- formal$pathogen
    config$same_place$overrides <- overrides
    named <- rbind(named, formal)
  }
  followed <- named[episodic_is_combined(named$pathogen_id) & !duplicated(named$pathogen_id), , drop = FALSE]
  if (!is.null(pathogen_config)) {
    pathogen_config$combined_id <- followed$pathogen_id[match(pathogen_config$pathogen, followed$pathogen)]
  }
  for (i in seq_len(nrow(followed))) {
    # Whose settings stand in for the ones not given, first one first.
    parents <- episodic_combined_parents(followed$pathogen_id[i], con = con)
    species <- episodic_combined_parse(followed$pathogen_id[i])$taxon
    from <- episodic_pathogen_canonical(
      unique(c(setdiff(parents, species), species, episodic_pathogen_within(species, con = con)[[1]])),
      con = con
    )$pathogen
    if (!is.null(pathogen_config)) {
      pathogen_config <- episodic_combined_config_row(pathogen_config, followed[i, ], from)
    }
    given <- names(config$same_place$overrides)
    if (!followed$pathogen[i] %in% given && any(from %in% given)) {
      config$same_place$overrides[[followed$pathogen[i]]] <-
        config$same_place$overrides[[from[from %in% given][1]]]
    }
  }
  present <- unique(present[!is.na(present$pathogen_id), c("pathogen_id", "pathogen")])
  if (NROW(present) > 0) {
    present <- present[!episodic_is_combined(present$pathogen_id), , drop = FALSE]
    within <- episodic_pathogen_within(present$pathogen_id, con = con)
    wider <- episodic_pathogen_canonical(unique(unlist(within)), con = con)
    listed <- pathogen_config$pathogen
    given <- names(config$same_place$overrides)
    for (i in seq_len(nrow(present))) {
      name <- present$pathogen[i]
      from <- wider$pathogen[match(within[[i]], wider$id)]
      row <- match(from[from %in% listed][1], listed)
      if (!name %in% listed && !is.na(row)) {
        taken <- pathogen_config[row, , drop = FALSE]
        taken$pathogen <- name
        taken$combined_id <- NA_character_
        pathogen_config <- rbind(pathogen_config, taken)
        rownames(pathogen_config) <- NULL
      }
      if (!name %in% given && any(from %in% given)) {
        config$same_place$overrides[[name]] <-
          config$same_place$overrides[[from[from %in% given][1]]]
      }
    }
  }
  list(config = config, pathogen_config = pathogen_config)
}

#' The pathogens whose settings a pathogen can take
#'
#' What each lies within (`episodic_taxon_lineage()`), nearest first,
#' without itself and without the family and order: settings are given for
#' an organism, its complex or its genus, and those of an order such as
#' Enterobacterales say nothing of one species in it.
#'
#' @param pathogen_id Pathogen ids.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @return A list of character vectors of ids, one per element.
#' @keywords internal
#' @noRd
episodic_pathogen_within <- function(pathogen_id, con = NULL) {
  lineage <- lapply(pathogen_id, function(id) episodic_taxon_lineage(id, con = con)[-1])
  mo <- AMR::microorganisms
  at <- match(unique(unlist(lineage)), as.character(mo$mo))
  broad <- as.character(mo$mo[at[mo$rank[at] %in% c("family", "order")]])
  lapply(lineage, setdiff, broad)
}

#' Complete a followed combined pathogen's row of the configuration
#'
#' @param pathogen_config The pathogen configuration, with `combined_id`.
#' @param pathogen One row: `pathogen_id` and `pathogen`.
#' @param from Formal names whose rows stand in for what is not given,
#'   first one first.
#' @return `pathogen_config`, with a complete row for the pathogen.
#' @keywords internal
#' @noRd
episodic_combined_config_row <- function(pathogen_config, pathogen, from) {
  at <- match(pathogen$pathogen, pathogen_config$pathogen)
  if (is.na(at)) {
    at <- nrow(pathogen_config) + 1L
    pathogen_config[at, ] <- NA
    pathogen_config$pathogen[at] <- pathogen$pathogen
    pathogen_config$combined_id[at] <- pathogen$pathogen_id
    rownames(pathogen_config) <- NULL
  }
  # The columns the schema requires a value for, with its own defaults.
  defaults <- list(
    episode_days = 30L, case_free_days = 14L, rt_applicable = 0L,
    mem_mode = "auto", severity_weight = 1
  )
  settings <- setdiff(names(pathogen_config), c("pathogen", "combined_id"))
  # Columns that mean something only together are taken over together.
  sets <- list(
    c("end_r", "end_k"),
    c("si_mean_days", "si_sd_days", "si_dist"),
    c("incub_min_days", "incub_max_days")
  )
  for (source in match(from, pathogen_config$pathogen)) {
    if (is.na(source)) {
      next
    }
    absent <- settings[is.na(unlist(lapply(settings, function(s) pathogen_config[[s]][at])))]
    for (set in sets) {
      if (!all(intersect(set, settings) %in% absent)) {
        absent <- setdiff(absent, set)
      }
    }
    for (column in absent) {
      pathogen_config[[column]][at] <- pathogen_config[[column]][source]
    }
  }
  for (column in intersect(names(defaults), settings)) {
    if (is.na(pathogen_config[[column]][at])) {
      pathogen_config[[column]][at] <- defaults[[column]]
    }
  }
  pathogen_config
}

#' Bring the cases on file in line with what their names resolve to now
#'
#' Two things move a case on file to another pathogen, and this applies
#' both, inside the detection transaction:
#'
#' * **A new name for its pathogen.** AMR files a renamed species under a
#'   new record and marks the old one a synonym; the catalogue may rename
#'   an entry. A pathogen whose formal name has moved carries its cases,
#'   streams and denominators with it, so its history continues under the
#'   new name. Where the new name already has cases of its own (two taxa
#'   merged into one), nothing is merged: joining two histories, each
#'   with its own streams and clusters, is not a relabelling, so the run
#'   says so (`danger`), flags the names (`taxonomic_merge`) and finishes
#'   `partial`.
#' * **An admin's changed decision.** The cases of a name an admin now
#'   counts under another pathogen move to it, each with the marker it was
#'   delivered with. Clusters keep the cases they had; the run says how
#'   many.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param names From `episodic_pathogen_cases_prepare()`.
#' @return A list with `n_cases` (cases moved), `source_keys` (those an
#'   admin's changed decision moved) and `n_merges` (pathogens left
#'   unmerged).
#' @keywords internal
#' @noRd
episodic_pathogen_relabel <- function(con, names) {
  n_cases <- 0L
  merges <- character(0)
  decided_keys <- character(0)
  on_file <- episodic_db_get_query(
    con,
    "SELECT pathogen_id, pathogen, COUNT(*) AS n
       FROM episodic_case
      GROUP BY pathogen_id, pathogen"
  )
  canonical <- episodic_pathogen_canonical(on_file$pathogen_id, con = con)
  unknown <- is.na(canonical$pathogen_id)
  if (any(unknown)) {
    episodic_trace(
      "Cases on file are counted under pathogen id(s) this installation ",
      "no longer knows, and stay counted under them: ",
      paste0(on_file$pathogen[unknown], " (", on_file$pathogen_id[unknown], ")", collapse = ", "),
      severity = "danger"
    )
  }
  moved <- which(!unknown & (
    canonical$pathogen_id != on_file$pathogen_id | canonical$pathogen != on_file$pathogen
  ))
  for (i in moved) {
    old_id <- on_file$pathogen_id[i]
    old_name <- on_file$pathogen[i]
    new_id <- canonical$pathogen_id[i]
    new_name <- canonical$pathogen[i]
    others <- on_file[-i, , drop = FALSE]
    occupied <- any(others$pathogen_id == new_id | others$pathogen == new_name) ||
      nrow(episodic_db_get_query(
        con,
        "SELECT stream_id FROM episodic_stream WHERE pathogen_id = ? LIMIT 1",
        params = list(new_id)
      )) > 0
    if (occupied) {
      merges <- c(merges, new_id)
      episodic_trace(
        old_name, " (", old_id, ") is now filed under ", new_name, " (",
        new_id, "), which already has cases of its own. The two are not ",
        "merged: ", on_file$n[i], " case(s) stay counted under ", old_name,
        ", with their streams and clusters. Joining the two histories is ",
        "a decision about the surveillance record, not a relabelling.",
        severity = "danger"
      )
      next
    }
    episodic_db_execute(
      con,
      "UPDATE episodic_case SET pathogen_id = ?, pathogen = ? WHERE pathogen_id = ? AND pathogen = ?",
      params = list(new_id, new_name, old_id, old_name)
    )
    streams <- episodic_db_get_query(
      con,
      "SELECT stream_id, level, region_code, institution_id, ward
         FROM episodic_stream WHERE pathogen_id = ?",
      params = list(old_id)
    )
    for (j in seq_len(nrow(streams))) {
      key <- episodic_stream_key(
        level = streams$level[j],
        pathogen_id = new_id,
        region_code = streams$region_code[j],
        institution_id = streams$institution_id[j],
        ward = streams$ward[j]
      )
      episodic_db_execute(
        con,
        "UPDATE episodic_stream SET pathogen = ?, pathogen_id = ?, stream_key = ?
          WHERE stream_id = ?",
        params = list(new_name, new_id, key, streams$stream_id[j])
      )
    }
    episodic_db_execute(
      con,
      "UPDATE episodic_denominator SET pathogen = ? WHERE pathogen = ?",
      params = list(new_name, old_name)
    )
    n_cases <- n_cases + as.integer(on_file$n[i])
    episodic_trace(
      old_name, " is now ", new_name, ": ", on_file$n[i], " case(s) and ",
      nrow(streams), " stream(s) carried over to the new name"
    )
  }

  by_name <- episodic_db_get_query(
    con,
    "SELECT pathogen_reported, marker, pathogen_id, COUNT(*) AS n
       FROM episodic_case
      GROUP BY pathogen_reported, marker, pathogen_id"
  )
  at <- match(episodic_pathogen_key(by_name$pathogen_reported), names$name_key)
  now <- names[at, , drop = FALSE]
  # A case is counted under its name and its marker together.
  now[, c("pathogen_id", "pathogen")] <- episodic_marker_apply(
    now$pathogen_id, now$pathogen, by_name$marker,
    con = con
  )$resolved
  stored_canonical <- episodic_pathogen_canonical(by_name$pathogen_id, con = con)$pathogen_id
  # A case whose stored id is merely a former name of what its name
  # resolves to now is the rename above, left unmerged, not a decision.
  decided <- which(!is.na(at) & now$status == "resolved" &
    now$pathogen_id != by_name$pathogen_id &
    (is.na(stored_canonical) | stored_canonical != now$pathogen_id))
  for (i in decided) {
    marker <- if (is.na(by_name$marker[i])) "" else by_name$marker[i]
    clusters <- episodic_db_get_query(
      con,
      "SELECT COUNT(DISTINCT cc.cluster_id) AS n
         FROM episodic_cluster_case cc
         JOIN episodic_case c ON c.case_id = cc.case_id
        WHERE c.pathogen_reported = ? AND c.pathogen_id = ?
          AND COALESCE(c.marker, '') = ?",
      params = list(by_name$pathogen_reported[i], by_name$pathogen_id[i], marker)
    )$n
    episodic_db_execute(
      con,
      "UPDATE episodic_case SET pathogen_id = ?, pathogen = ?
        WHERE pathogen_reported = ? AND pathogen_id = ?
          AND COALESCE(marker, '') = ?",
      params = list(
        now$pathogen_id[i], now$pathogen[i],
        by_name$pathogen_reported[i], by_name$pathogen_id[i], marker
      )
    )
    decided_keys <- c(decided_keys, episodic_db_get_query(
      con,
      "SELECT source_key FROM episodic_case
        WHERE pathogen_reported = ? AND pathogen_id = ?
          AND COALESCE(marker, '') = ?",
      params = list(by_name$pathogen_reported[i], now$pathogen_id[i], marker)
    )$source_key)
    n_cases <- n_cases + as.integer(by_name$n[i])
    episodic_trace(
      by_name$n[i], " case(s) reported as \"", by_name$pathogen_reported[i],
      if (nzchar(marker)) paste0("\" with marker \"", marker) else "",
      "\" are now counted under ", now$pathogen[i], " by an admin's decision",
      if (isTRUE(clusters > 0)) {
        paste0("; ", clusters, " cluster(s) holding some of them keep them")
      } else {
        ""
      },
      severity = if (isTRUE(clusters > 0)) "warn" else "plain"
    )
  }
  stranded <- which(!is.na(at) & now$status != "resolved")
  if (length(stranded) > 0) {
    episodic_trace(
      "Cases on file whose reported name no longer resolves stay counted ",
      "where they are: ",
      paste0("\"", by_name$pathogen_reported[stranded], "\" (", by_name$n[stranded], ")", collapse = ", "),
      severity = "warn"
    )
  }

  episodic_db_execute(con, "UPDATE episodic_pathogen_name SET flag = NULL WHERE flag IS NOT NULL")
  merges <- unique(merges)
  if (length(merges) > 0) {
    episodic_db_execute(
      con,
      paste0(
        "UPDATE episodic_pathogen_name SET flag = 'taxonomic_merge' WHERE pathogen_id IN (",
        paste(rep("?", length(merges)), collapse = ", "), ")"
      ),
      params = as.list(merges)
    )
  }
  list(n_cases = n_cases, source_keys = decided_keys, n_merges = length(merges))
}
