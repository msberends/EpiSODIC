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

#' Pathogen names: what each is counted under, and deciding on them
#'
#' Every pathogen name a laboratory delivers is resolved to one pathogen
#' before anything is detected on it. A name resolves on its own only when
#' it matches literally (letter case, spaces, hyphens and underscores
#' aside): a name in [AMR::microorganisms], former names included and
#' counted under the current one; a name or alias in EpiSODIC's own
#' catalogue of viruses and of groups defined by a resistance mechanism
#' or pathotype ([episodic_pathogen_catalogue_table()]); a pathogen an
#' admin added; or a marker followed by a species it has a meaning for,
#' such as `"NDM-K. pneumoniae"` ([episodic_pathogen_marker_table()]).
#' Any other name is **held**: its cases are kept aside,
#' counted by no detector, until an admin decides what it is. The run that
#' follows the decision takes them in. Nothing is matched approximately,
#' because an approximate match of `"S. aureus MRSA"` is *S. aureus*,
#' which is a plausible, wrong count.
#'
#' The dashboard's Pathogen names screen (Instance) does all of this for an
#' admin. These functions do the same from the R console:
#'
#' * `episodic_pathogen_names()` lists every name and what it resolves to.
#' * `episodic_pathogen_decide()` records an admin's decision on a name: a
#'   pathogen, not a pathogen at all, or `"review"` to withdraw an earlier
#'   decision.
#' * `episodic_pathogen_add()` adds a pathogen that neither AMR nor the
#'   catalogue has, with an id of its own (`L_1`, `L_2`, ...).
#'
#' A decision is never removed: each one is a new event, the latest in
#' force, with the admin who took it.
#'
#' @param db_path Path to the EpiSODIC database: an existing SQLite file,
#'   or a MariaDB/MySQL DSN.
#' @param name The pathogen name as the laboratory delivers it.
#' @param pathogen What `name` is: a code from [AMR::microorganisms], an
#'   id from [episodic_pathogen_catalogue_table()], an id an admin's own
#'   pathogen has (`"L_1"`), or a name any of those resolves to literally.
#'   `NULL` with `decision = "not_pathogen"` or `"review"`.
#' @param decision `"pathogen"`, `"not_pathogen"` (cases of `name` are
#'   dropped) or `"review"` (the name is resolved as if no decision had
#'   been taken).
#' @param username The admin account taking the decision; see
#'   [episodic_add_user()].
#' @param note An optional note, kept with the decision.
#' @param parent Optionally, what an added pathogen belongs to, as for
#'   `pathogen`.
#' @param definition Optionally, a short definition of an added pathogen.
#' @return `episodic_pathogen_names()`: a data frame, one row per name,
#'   with `reported`, `status` (`"resolved"`, `"held"` or `"excluded"`),
#'   `method`, `pathogen_id`, `pathogen`, `suggestion_id`, `suggestion`,
#'   `urgent`, `n_held`, `flag`, and the decision in force (`decided_by`,
#'   `decided_at`, `note`). `episodic_pathogen_decide()`: invisibly, the
#'   new event's id. `episodic_pathogen_add()`: invisibly, the new
#'   pathogen's id.
#' @name episodic_pathogen_names
#' @examples
#' \dontrun{
#' episodic_pathogen_names("episodic.sqlite")
#' episodic_pathogen_decide(
#'   "episodic.sqlite",
#'   name = "S. aureus MRSA",
#'   pathogen = "MRSA",
#'   username = "admin"
#' )
#' episodic_pathogen_decide(
#'   "episodic.sqlite",
#'   name = "Geen groei",
#'   decision = "not_pathogen",
#'   username = "admin"
#' )
#' }
NULL

#' @rdname episodic_pathogen_names
#' @export
episodic_pathogen_names <- function(db_path = Sys.getenv("EPISODIC_DB", unset = NA)) {
  con <- episodic_db_open(db_path)
  on.exit(DBI::dbDisconnect(con))
  episodic_pathogen_names_read(con)
}

#' The registry of pathogen names, with the decision in force on each
#'
#' @param con A [DBI::DBIConnection-class].
#' @return As `episodic_pathogen_names()`.
#' @keywords internal
#' @noRd
episodic_pathogen_names_read <- function(con) {
  rows <- episodic_db_get_query(
    con,
    "SELECT name_key, reported, status, method, pathogen_id, pathogen,
            suggestion_id, suggestion_score, urgent, n_held, flag,
            first_seen_run, last_seen_run
       FROM episodic_pathogen_name
      ORDER BY CASE status WHEN 'held' THEN 0 ELSE 1 END, urgent DESC,
               n_held DESC, reported"
  )
  rows$urgent <- as.logical(rows$urgent)
  rows$suggestion <- episodic_pathogen_canonical(rows$suggestion_id, con = con)$pathogen
  decisions <- episodic_pathogen_decisions(con)
  at <- match(rows$name_key, decisions$name_key)
  rows$decision <- decisions$decision[at]
  rows$decided_id <- decisions$pathogen_id[at]
  rows$decided_by <- decisions$username[at]
  rows$decided_at <- decisions$created_at[at]
  rows$note <- decisions$note[at]
  rows
}

#' @rdname episodic_pathogen_names
#' @export
episodic_pathogen_decide <- function(db_path = Sys.getenv("EPISODIC_DB", unset = NA),
                                     name,
                                     pathogen = NULL,
                                     decision = "pathogen",
                                     username,
                                     note = NULL) {
  con <- episodic_db_open(db_path)
  on.exit(DBI::dbDisconnect(con))
  user <- episodic_pathogen_admin(con, username)
  invisible(episodic_pathogen_decision_record(
    con,
    name = name,
    pathogen = pathogen,
    decision = decision,
    user_id = user$user_id,
    note = note
  ))
}

#' @rdname episodic_pathogen_names
#' @export
episodic_pathogen_add <- function(db_path = Sys.getenv("EPISODIC_DB", unset = NA),
                                  name,
                                  username,
                                  parent = NULL,
                                  definition = NULL) {
  con <- episodic_db_open(db_path)
  on.exit(DBI::dbDisconnect(con))
  user <- episodic_pathogen_admin(con, username)
  invisible(episodic_pathogen_custom_record(
    con,
    name = name,
    user_id = user$user_id,
    parent = parent,
    definition = definition
  ))
}

#' The admin account a console decision is taken by
#'
#' @param con A [DBI::DBIConnection-class].
#' @param username A username.
#' @return The resolved account row.
#' @keywords internal
#' @noRd
episodic_pathogen_admin <- function(con, username) {
  if (!is.character(username) || length(username) != 1 || is.na(username)) {
    stop("`username` must be a single account name.", call. = FALSE)
  }
  user <- episodic_db_user_by_username(con, username)
  if (is.null(user)) {
    stop("No account named \"", username, "\".", call. = FALSE)
  }
  user <- episodic_auth_resolve_user(con, user)
  if (!isTRUE(as.logical(user$is_active)) || !episodic_user_is_admin(user)) {
    stop(
      "\"", username, "\" is not an active admin account; only an admin ",
      "decides what a pathogen name is.",
      call. = FALSE
    )
  }
  user
}

#' The pathogen id a decision names
#'
#' An id is taken as it is when something knows it; otherwise it is read
#' as a name and must resolve literally, so that a decision can never
#' rest on a guess either.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param pathogen An id or a name.
#' @return A single pathogen id, the one it is counted under.
#' @keywords internal
#' @noRd
episodic_pathogen_id_of <- function(con, pathogen) {
  if (!is.character(pathogen) || length(pathogen) != 1 || is.na(pathogen) || !nzchar(trimws(pathogen))) {
    stop("`pathogen` must be a single id or name.", call. = FALSE)
  }
  known <- episodic_pathogen_canonical(pathogen, con = con)
  if (!is.na(known$pathogen_id)) {
    return(known$pathogen_id)
  }
  literal <- episodic_pathogen_literal(con)
  at <- match(episodic_pathogen_key(pathogen), literal$key)
  id <- if (is.na(at)) {
    episodic_combined_read_names(pathogen, con = con)
  } else {
    literal$pathogen_id[at]
  }
  if (is.na(id)) {
    stop(
      "\"", pathogen, "\" is neither a pathogen id nor a name that resolves ",
      "literally to one. Use a code from AMR::microorganisms, an id from ",
      "episodic_pathogen_catalogue_table(), a marker of ",
      "episodic_pathogen_marker_table() followed by a species ",
      "(\"NDM-Klebsiella pneumoniae\"), or add the pathogen with ",
      "episodic_pathogen_add().",
      call. = FALSE
    )
  }
  episodic_pathogen_canonical(id, con = con)$pathogen_id
}

#' Record an admin's decision on a pathogen name
#'
#' Shared by the console and the dashboard. A name whose cases are
#' already on file cannot be made "not a pathogen", nor handed back to
#' automatic resolution: those cases are counted, in streams and perhaps
#' clusters, and removing them would rewrite the surveillance record
#' rather than decide on a name. Counting them under another pathogen is
#' allowed, and the next run moves them.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param name The reported name.
#' @param pathogen,decision,note As for `episodic_pathogen_decide()`.
#' @param user_id The deciding admin's `user_id`.
#' @return The new event's id.
#' @keywords internal
#' @noRd
episodic_pathogen_decision_record <- function(con,
                                              name,
                                              pathogen = NULL,
                                              decision = "pathogen",
                                              user_id,
                                              note = NULL) {
  decision <- match.arg(decision, c("pathogen", "not_pathogen", "review"))
  if (!is.character(name) || length(name) != 1 || is.na(name) || !nzchar(trimws(name))) {
    stop("`name` must be a single pathogen name.", call. = FALSE)
  }
  key <- episodic_pathogen_key(name)
  pathogen_id <- NA_character_
  if (decision == "pathogen") {
    if (is.null(pathogen)) {
      stop("A decision that `name` is a pathogen must say which: `pathogen`.", call. = FALSE)
    }
    pathogen_id <- episodic_pathogen_id_of(con, pathogen)
  } else if (!is.null(pathogen)) {
    stop("`pathogen` is only given with `decision = \"pathogen\"`.", call. = FALSE)
  }
  if (decision != "pathogen") {
    reported <- episodic_db_get_query(
      con,
      "SELECT DISTINCT pathogen_reported FROM episodic_case"
    )$pathogen_reported
    if (key %in% episodic_pathogen_key(reported)) {
      stop(
        "Cases reported as \"", name, "\" are already counted. They can be ",
        "counted under another pathogen, but not removed or left undecided: ",
        "that would rewrite the surveillance record.",
        call. = FALSE
      )
    }
  }
  if (!is.null(note) && (!is.character(note) || length(note) != 1)) {
    stop("`note` must be a single string.", call. = FALSE)
  }
  params <- list(
    key,
    name,
    decision,
    pathogen_id,
    as.integer(user_id),
    episodic_now(),
    if (is.null(note) || !nzchar(trimws(note))) NA_character_ else note
  )
  episodic_db_execute(
    con,
    "INSERT INTO episodic_pathogen_decision_event
       (name_key, reported, decision, pathogen_id, user_id, created_at, note)
     VALUES (?, ?, ?, ?, ?, ?, ?)",
    params = params
  )
  episodic_db_last_insert_id(con)
}

#' Add a pathogen of this instance's own
#'
#' A name already known (to AMR, the catalogue or this instance) is
#' refused: the pathogen exists, and a decision is what names it.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param name,parent,definition As for `episodic_pathogen_add()`.
#' @param user_id The adding admin's `user_id`.
#' @return The new pathogen's id, `"L_<custom_id>"`.
#' @keywords internal
#' @noRd
episodic_pathogen_custom_record <- function(con,
                                            name,
                                            user_id,
                                            parent = NULL,
                                            definition = NULL) {
  if (!is.character(name) || length(name) != 1 || is.na(name) || !nzchar(trimws(name))) {
    stop("`name` must be a single, non-empty pathogen name.", call. = FALSE)
  }
  name <- trimws(gsub("\\s+", " ", name))
  literal <- episodic_pathogen_literal(con)
  at <- match(episodic_pathogen_key(name), literal$key)
  known <- if (is.na(at)) {
    episodic_combined_read_names(name, con = con)
  } else {
    literal$pathogen_id[at]
  }
  if (!is.na(known)) {
    stop(
      "\"", name, "\" is already a known pathogen (",
      known, "); decide on the reported name instead.",
      call. = FALSE
    )
  }
  parent_id <- if (is.null(parent)) NA_character_ else episodic_pathogen_id_of(con, parent)
  if (!is.null(definition) && (!is.character(definition) || length(definition) != 1)) {
    stop("`definition` must be a single string.", call. = FALSE)
  }
  episodic_db_execute(
    con,
    "INSERT INTO episodic_pathogen_custom (name, parent_id, definition, user_id, created_at)
     VALUES (?, ?, ?, ?, ?)",
    params = list(
      name,
      parent_id,
      if (is.null(definition) || !nzchar(trimws(definition))) NA_character_ else definition,
      as.integer(user_id),
      episodic_now()
    )
  )
  paste0("L_", episodic_db_last_insert_id(con))
}

#' EpiSODIC's catalogue of pathogens beside AMR
#'
#' Viruses, named after the ICTV Virus Metadata Resource and linked to
#' NCBI Taxonomy, and groups defined by a resistance mechanism or a
#' pathotype (MRSA, ESBL, STEC and the like) with the source of their
#' definition. A name or alias here resolves a reported pathogen name
#' literally; see [episodic_pathogen_names()].
#'
#' @param aliases Whether to return the aliases (one row per alias, with
#'   its language) rather than the pathogens.
#' @return A data frame.
#' @examples
#' head(episodic_pathogen_catalogue_table())
#' @export
episodic_pathogen_catalogue_table <- function(aliases = FALSE) {
  catalogue <- episodic_pathogen_catalogue()
  if (isTRUE(aliases)) catalogue$aliases else catalogue$pathogens
}
