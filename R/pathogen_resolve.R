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

#' The decision in force for each pathogen name
#'
#' The latest event per name. A `review` decision is in force too: it is
#' an admin withdrawing an earlier decision, so the name is resolved as if
#' none had been taken.
#'
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @return A data frame with `name_key`, `decision`, `pathogen_id`,
#'   `created_at`, `username` and `note`.
#' @keywords internal
#' @noRd
episodic_pathogen_decisions <- function(con) {
  empty <- data.frame(
    name_key = character(0),
    reported = character(0),
    decision = character(0),
    pathogen_id = character(0),
    created_at = character(0),
    username = character(0),
    note = character(0),
    stringsAsFactors = FALSE
  )
  if (is.null(con)) {
    return(empty)
  }
  rows <- episodic_db_get_query(
    con,
    "SELECT d.name_key, d.reported, d.decision, d.pathogen_id, d.created_at,
            d.note, u.username
       FROM episodic_pathogen_decision_event d
       JOIN episodic_app_user u ON u.user_id = d.user_id
       JOIN (SELECT name_key, MAX(event_id) AS event_id
               FROM episodic_pathogen_decision_event
              GROUP BY name_key) latest
         ON latest.event_id = d.event_id"
  )
  if (nrow(rows) == 0) {
    return(empty)
  }
  data.frame(
    name_key = as.character(rows$name_key),
    reported = as.character(rows$reported),
    decision = as.character(rows$decision),
    pathogen_id = as.character(rows$pathogen_id),
    created_at = as.character(rows$created_at),
    username = as.character(rows$username),
    note = as.character(rows$note),
    stringsAsFactors = FALSE
  )
}

#' Resolve pathogen names to the pathogens they are counted under
#'
#' In this order, and nothing else:
#'
#' 1. An admin's decision in force for the name: a pathogen, or not a
#'    pathogen at all.
#' 2. A literal match (`episodic_pathogen_key()`) on one of this
#'    instance's own pathogens, a name or alias in the catalogue, or a
#'    name in `AMR::microorganisms`, a former name included.
#' 3. One or more markers of the marker table followed by a species
#'    (`"NDM-K. pneumoniae"`, `episodic_combined_read_names()`), read as
#'    the `marker` column is: every word of the name has to be accounted
#'    for.
#' 4. Otherwise the name is held, with what the matcher would suggest.
#'    A fuzzy match is never applied: no list of the words that turn a
#'    species into a resistance group ("MRSA", "ESBL") can be complete,
#'    so `"S. aureus MRSA"` resolved to *S. aureus* would be a quiet,
#'    plausible, wrong count.
#'
#' Whatever a name resolves to is then followed to the name it is counted
#' under (`episodic_pathogen_canonical()`).
#'
#' @param names A character vector of reported names.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @param rare Formal names of the pathogens on the rare-trigger list; a
#'   held name whose suggestion is one of them is marked `urgent`.
#' @return A data frame with one row per distinct normalised name:
#'   `name_key`, `reported` (its first spelling in `names`), `status`
#'   (`"resolved"`, `"held"` or `"excluded"`), `method`, `matched_id`
#'   (the id as matched, which may be a synonym's), `pathogen_id`,
#'   `pathogen`, `suggestion_id`, `suggestion_score` and `urgent`.
#' @keywords internal
#' @noRd
episodic_pathogen_resolve <- function(names, con = NULL, rare = character(0)) {
  names <- as.character(names)
  keys <- episodic_pathogen_key(names)
  keep <- !is.na(keys) & nzchar(keys) & !duplicated(keys)
  n <- sum(keep)
  out <- data.frame(
    name_key = keys[keep],
    reported = names[keep],
    status = rep("held", n),
    method = rep("uncertain", n),
    matched_id = rep(NA_character_, n),
    pathogen_id = rep(NA_character_, n),
    pathogen = rep(NA_character_, n),
    suggestion_id = rep(NA_character_, n),
    suggestion_score = rep(NA_real_, n),
    urgent = rep(FALSE, n),
    stringsAsFactors = FALSE
  )
  if (nrow(out) == 0) {
    return(out)
  }

  decisions <- episodic_pathogen_decisions(con)
  at <- match(out$name_key, decisions$name_key)
  decided <- !is.na(at) & decisions$decision[at] %in% c("pathogen", "not_pathogen")
  excluded <- decided & decisions$decision[at] == "not_pathogen"
  out$status[excluded] <- "excluded"
  out$method[excluded] <- "not_pathogen"
  chosen <- decided & decisions$decision[at] == "pathogen"
  out$method[chosen] <- "decision"
  out$matched_id[chosen] <- decisions$pathogen_id[at[chosen]]

  literal <- episodic_pathogen_literal(con)
  open <- !decided
  at <- match(out$name_key[open], literal$key)
  found <- which(open)[!is.na(at)]
  out$matched_id[found] <- literal$pathogen_id[at[!is.na(at)]]
  out$method[found] <- literal$method[at[!is.na(at)]]

  open <- which(!decided & is.na(out$matched_id))
  if (length(open) > 0) {
    combined <- episodic_combined_read_names(
      out$reported[open],
      con = con,
      decisions = decisions
    )
    read <- !is.na(combined)
    out$matched_id[open[read]] <- combined[read]
    out$method[open[read]] <- "marker"
  }

  matched <- !is.na(out$matched_id)
  canonical <- episodic_pathogen_canonical(out$matched_id[matched], con = con)
  out$pathogen_id[matched] <- canonical$pathogen_id
  out$pathogen[matched] <- canonical$pathogen
  out$status[matched & !is.na(out$pathogen_id)] <- "resolved"
  # A decision naming a pathogen nothing knows any more (an admin's own
  # pathogen cannot be removed, so in practice an AMR code a later AMR
  # dropped) holds the name again rather than counting it under nothing.
  lost <- matched & is.na(out$pathogen_id)
  out$method[lost] <- "uncertain"
  out$matched_id[lost] <- NA_character_

  held <- out$status == "held"
  if (any(held)) {
    suggested <- episodic_pathogen_suggest(out$reported[held], con = con)
    out$suggestion_id[held] <- suggested$suggestion_id
    out$suggestion_score[held] <- suggested$suggestion_score
    if (length(rare) > 0) {
      named <- held & !is.na(out$suggestion_id)
      suggestion <- episodic_pathogen_canonical(out$suggestion_id[named], con = con)
      # A case of a combined pathogen is a case of the groups its markers
      # put it in, and one of those may be the pathogen on the list.
      out$urgent[named] <- vapply(seq_len(nrow(suggestion)), function(i) {
        counted <- suggestion$pathogen[i]
        if (episodic_is_combined(suggestion$pathogen_id[i])) {
          counted <- c(counted, episodic_pathogen_canonical(
            episodic_combined_parents(suggestion$pathogen_id[i], con = con),
            con = con
          )$pathogen)
        }
        any(episodic_pathogen_key(counted) %in% episodic_pathogen_key(rare))
      }, logical(1))
    }
  }
  out
}

#' Resolve the names a configuration lists to the pathogens they name
#'
#' The configuration names pathogens (the rare-trigger list, the
#' per-pathogen CSV), and those names are resolved exactly as a case's
#' are, so that `"Candida auris"` in a configuration file and
#' `"Candidozyma auris"` in the data are one pathogen. A name that does
#' not resolve is an error: a configuration that cannot say which
#' pathogen it means is not one to run on.
#'
#' @param names A character vector of names from the configuration.
#' @param con A [DBI::DBIConnection-class], or `NULL`.
#' @param where Where the names come from, for the error.
#' @return A character vector of formal names, one per element of
#'   `names`.
#' @keywords internal
#' @noRd
episodic_pathogen_config_names <- function(names, con = NULL, where) {
  episodic_pathogen_resolve_strict(names, con = con, where = where)$pathogen
}

#' Resolve names that must resolve, or stop
#'
#' @inheritParams episodic_pathogen_config_names
#' @return A data frame with `pathogen` (formal name) and `pathogen_id`,
#'   one row per element of `names`.
#' @keywords internal
#' @noRd
episodic_pathogen_resolve_strict <- function(names, con = NULL, where) {
  if (length(names) == 0) {
    return(data.frame(pathogen = character(0), pathogen_id = character(0)))
  }
  resolved <- episodic_pathogen_resolve(names, con = con)
  at <- match(episodic_pathogen_key(names), resolved$name_key)
  failed <- unique(names[is.na(at) | resolved$status[at] != "resolved"])
  if (length(failed) > 0) {
    stop(
      where, " names ", length(failed), " pathogen(s) that do not resolve ",
      "to a known pathogen: ", paste0("\"", failed, "\"", collapse = ", "),
      ". Use a name from AMR::microorganisms or the pathogen catalogue ",
      "(episodic_pathogen_catalogue_table()), or add the pathogen with ",
      "episodic_pathogen_add().",
      call. = FALSE
    )
  }
  data.frame(
    pathogen = resolved$pathogen[at],
    pathogen_id = resolved$pathogen_id[at],
    stringsAsFactors = FALSE
  )
}

#' Stop when case rows carry no pathogen id
#'
#' A stream is keyed on its pathogen's id (`episodic_stream_key()`), so
#' cases handed over without one would key a stream on nothing.
#'
#' @param cases Case rows.
#' @param where The caller, for the error.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
episodic_cases_require_pathogen_id <- function(cases, where) {
  if (!"pathogen_id" %in% names(cases) || anyNA(cases$pathogen_id)) {
    stop(
      where, ": not every case carries a pathogen id. Cases are read ",
      "from episodic_case, where every row has one.",
      call. = FALSE
    )
  }
  invisible(NULL)
}
