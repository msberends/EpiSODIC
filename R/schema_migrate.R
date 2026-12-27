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

#' Connect EpiSODIC to a MariaDB or MySQL Server
#'
#' EpiSODIC stores its data in either a SQLite file (the default, and all
#' you need for a single-server deployment) or a MariaDB/MySQL database.
#' This function builds the connection string ("DSN") for the latter, so
#' you never have to hand-assemble one or worry about special characters
#' in your password breaking it. Use the resulting string as `db_path`
#' anywhere EpiSODIC expects one, or store it in the `EPISODIC_DB`
#' environment variable. `episodic_db_dsn_mysql()` is an identical alias -
#' use whichever name matches the server you run.
#'
#' @param host Server hostname or IP address.
#' @param dbname Database (schema) name.
#' @param user,password Credentials.
#' @param port TCP port. Defaults to `3306`.
#' @return A single string, ready to pass as `db_path` or to
#'   `Sys.setenv(EPISODIC_DB = ...)`.
#' @examples
#' episodic_db_dsn_mariadb(
#'   host = "db.internal", dbname = "episodic",
#'   user = "episodic_app", password = "s3cr3t!"
#' )
#' @export
episodic_db_dsn_mariadb <- function(host,
                                    dbname,
                                    user,
                                    password,
                                    port = 3306L) {
  stopifnot(
    is.character(host),
    nzchar(host),
    is.character(dbname),
    nzchar(dbname),
    is.character(user),
    is.character(password)
  )
  sprintf(
    "mysql://%s:%s@%s:%d/%s",
    utils::URLencode(user, reserved = TRUE),
    utils::URLencode(password, reserved = TRUE),
    host,
    as.integer(port),
    utils::URLencode(dbname, reserved = TRUE)
  )
}

#' @rdname episodic_db_dsn_mariadb
#' @export
episodic_db_dsn_mysql <- episodic_db_dsn_mariadb

#' @keywords internal
#' @noRd
episodic_db_dialect <- function(path) {
  if (grepl("^(mysql|mariadb)://", path)) "mariadb" else "sqlite"
}

#' Whether a database already exists at `path`
#'
#' For SQLite this is just `file.exists()`; a `mysql://` DSN always
#' "exists" as a server + schema, so this connects and checks whether the
#' EpiSODIC tables have already been created in it. Used by entry points
#' such as [episodic_run_cron()] that connect to an already-initialised
#' database or create a fresh one, whichever applies.
#'
#' "EpiSODIC's tables", not "any tables". A schema shared with another
#' application - a perfectly ordinary way to deploy - holds that other
#' application's tables before EpiSODIC has created anything at all.
#' Answering "are there any tables here" instead routes the first
#' `episodic_run_cron()` to "open an existing database", which refuses
#' it for having no schema version and sends the operator to
#' `episodic_db_migrate()`; following that instruction stamps the schema
#' as current with two of the twenty-four tables in it.
#' @param path Path to a SQLite file, or a `mysql://` DSN.
#' @return `TRUE`/`FALSE`.
#' @keywords internal
#' @noRd
episodic_db_exists <- function(path) {
  if (episodic_db_dialect(path) == "sqlite") {
    return(file.exists(path))
  }
  con <- episodic_db_mariadb_connect(path)
  on.exit(DBI::dbDisconnect(con))
  mine <- intersect(DBI::dbListTables(con), episodic_db_schema_tables())
  length(mine) > 0
}

#' The tables that mark a database as one EpiSODIC has created
#'
#' A database with no schema version is either one written by a
#' pre-release EpiSODIC or a schema where EpiSODIC has never created
#' anything. `episodic_db_migrate()` tells those apart, because the
#' answer to the first is "recreate it" and the answer to the second is
#' "you wanted `episodic_db_create()`".
#'
#' These four have carried the core of the model in every schema
#' EpiSODIC has written, so a database missing any of them is not an
#' EpiSODIC database at all.
#' @return A character vector of table names.
#' @keywords internal
#' @noRd
episodic_db_core_tables <- function() {
  c(
    "episodic_stream",
    "episodic_case",
    "episodic_cluster",
    "episodic_detection_run"
  )
}

#' @keywords internal
#' @noRd
episodic_db_parse_mariadb_dsn <- function(x) {
  m <- regmatches(
    x,
    regexec(
      "^(?:mysql|mariadb)://(?:([^:@/]*)(?::([^@/]*))?@)?([^:@/]+)(?::([0-9]+))?/([^?]+)$",
      x
    )
  )[[1]]
  if (length(m) == 0) {
    stop(
      "Not a valid MariaDB/MySQL DSN: '",
      x,
      "'. Expected the form ",
      "mysql://user:password@host:port/dbname - see episodic_db_dsn_mariadb().",
      call. = FALSE
    )
  }
  list(
    user = utils::URLdecode(m[2]),
    password = utils::URLdecode(m[3]),
    host = m[4],
    port = if (nzchar(m[5])) as.integer(m[5]) else 3306L,
    dbname = utils::URLdecode(m[6])
  )
}

#' @keywords internal
#' @noRd
episodic_db_mariadb_connect <- function(dsn) {
  if (!requireNamespace("RMariaDB", quietly = TRUE)) {
    stop(
      "Connecting to a MariaDB/MySQL EPISODIC_DB requires the 'RMariaDB' ",
      "package. Install it with install.packages(\"RMariaDB\").",
      call. = FALSE
    )
  }
  parts <- episodic_db_parse_mariadb_dsn(dsn)
  DBI::dbConnect(
    RMariaDB::MariaDB(),
    host = parts$host,
    port = parts$port,
    dbname = parts$dbname,
    user = parts$user,
    password = parts$password,
    # Never bit64::integer64, RMariaDB's default. An integer64 is a double
    # holding an integer's bit pattern, and every base operation that drops
    # its class (subassignment into an ordinary vector, `c()`, `ifelse()`)
    # silently turns it into a subnormal double instead of erroring, so an
    # id fetched here is written back as 0. Nothing in this package needs
    # 64-bit ids, so the safest thing is for them never to exist:
    # `episodic_db_last_insert_id()` guards the same boundary for callers
    # that reach the database another way.
    bigint = "integer"
  )
}

#' Set Up a New EpiSODIC Database
#'
#' Run this once, when setting up a new EpiSODIC instance: it creates a new
#' database at `path` and builds all the required tables. Refuses to run
#' against a database that already has tables in it, so it cannot
#' accidentally overwrite existing surveillance data - use
#' [episodic_db_connect()] to open a database you have already set up.
#'
#' @param path Path to a SQLite file to create, or a `mysql://` DSN (see
#'   [episodic_db_dsn_mariadb()]) pointing at a MariaDB/MySQL database.
#'   The schema does not have to be empty: EpiSODIC only ever enumerates
#'   and touches its own tables, so it can share one with another
#'   application. It does have to be free of *EpiSODIC's* tables, unless
#'   `overwrite = TRUE`.
#' @param overwrite If `TRUE`, delete an existing SQLite file (or drop all
#'   tables in an existing MariaDB/MySQL database) first. Use with care -
#'   this destroys any data already there.
#' @return (Invisibly) an open [DBI::DBIConnection-class] to the new
#'   database. You are responsible for disconnecting it (with
#'   [DBI::dbDisconnect()]) when done.
#' @examples
#' db_path <- tempfile(fileext = ".sqlite")
#' con <- episodic_db_create(db_path)
#' DBI::dbDisconnect(con)
#' file.remove(db_path)
#' @export
episodic_db_create <- function(path, overwrite = FALSE) {
  dialect <- episodic_db_dialect(path)

  if (dialect == "sqlite") {
    if (file.exists(path)) {
      if (overwrite) {
        file.remove(path)
      } else {
        stop(
          "A file already exists at '",
          path,
          "'. Pass overwrite = TRUE to ",
          "replace it, or use episodic_db_connect() to open an existing database.",
          call. = FALSE
        )
      }
    }
    dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
    con <- DBI::dbConnect(RSQLite::SQLite(), path)
  } else {
    con <- episodic_db_mariadb_connect(path)

    # Refusing has to close the connection it opened to find out, the
    # same way episodic_db_check_schema_version() does: the caller never
    # received it, so nobody else can, and RMariaDB complains about the
    # leak whenever the handle is finally collected - long after the
    # call that caused it.
    refuse <- function(...) {
      if (DBI::dbIsValid(con)) {
        DBI::dbDisconnect(con)
      }
      stop(..., call. = FALSE)
    }

    existing_tables <- DBI::dbListTables(con)
    intended_tables <- episodic_db_schema_tables()
    tables_to_drop <- intersect(existing_tables, intended_tables)

    if (length(tables_to_drop) > 0) {
      if (!overwrite) {
        refuse(
          "Database already contains these EpiSODIC tables: ",
          paste(sprintf('"%s"', tables_to_drop), collapse = ", "),
          ". Pass overwrite = TRUE to drop and recreate them, ",
          "or use episodic_db_connect() to open an existing database."
        )
      }

      episodic_db_execute(con, "SET FOREIGN_KEY_CHECKS = 0")
      on.exit(
        episodic_db_execute(con, "SET FOREIGN_KEY_CHECKS = 1"),
        add = TRUE,
        after = FALSE
      )

      dropped <- character(0)
      failed <- NULL
      for (tbl in tables_to_drop) {
        result <- tryCatch(
          {
            DBI::dbRemoveTable(con, tbl)
            TRUE
          },
          error = function(e) e
        )
        if (isTRUE(result)) {
          dropped <- c(dropped, tbl)
        } else {
          failed <- list(table = tbl, error = result)
          break
        }
      }

      if (!is.null(failed)) {
        refuse(
          "Failed to drop table \"",
          failed$table,
          "\" while recreating the schema. ",
          "Successfully dropped: ",
          if (length(dropped)) paste(dropped, collapse = ", ") else "(none)",
          ". Database is now in a partially-dropped state and must be inspected manually. ",
          "Original error: ",
          conditionMessage(failed$error)
        )
      }
    }
  }

  episodic_db_pragmas(con)
  episodic_db_apply_schema(con, dialect)
  episodic_db_schema_version_stamp(con, episodic_schema_version)
  episodic_db_instance_ensure(con)

  invisible(con)
}

#' Run the schema statements, in an order MySQL will accept
#'
#' `inst/sql/schema.sql` is written in the order the tables read best,
#' which is not a topological order of their foreign keys:
#' `episodic_stream` references `episodic_institution` sixty lines before
#' that table is declared, and `episodic_stream_mute` references
#' `episodic_app_user` several hundred lines before it. SQLite does not
#' mind - it resolves a foreign key when a row is written, not when the
#' table is declared - but MariaDB refuses the very first statement with
#' `errno: 150, Foreign key constraint is incorrectly formed`, and
#' refuses it whatever else is right about the rest of the schema.
#'
#' `FOREIGN_KEY_CHECKS = 0` is the documented way to declare a forward
#' reference: the constraint is still created, and still enforced from
#' the moment the flag goes back on. It is only reordering, not
#' relaxation, and the flag is put back before this returns - including
#' on the error path, so a half-built schema is never left with foreign
#' keys switched off.
#'
#' Sorting the statements instead was the alternative, and it is worse: a
#' topological sort is one more thing to keep correct as the schema
#' grows, and it fails outright the first time two tables genuinely
#' reference each other.
#'
#' @param con An open connection.
#' @param dialect `"sqlite"` or `"mariadb"`.
#' @return Invisibly `TRUE`.
#' @keywords internal
#' @noRd
episodic_db_apply_schema <- function(con, dialect) {
  if (dialect == "mariadb") {
    episodic_db_execute(con, "SET FOREIGN_KEY_CHECKS = 0")
    on.exit(
      episodic_db_execute(con, "SET FOREIGN_KEY_CHECKS = 1"),
      add = TRUE,
      after = FALSE
    )
  }
  for (statement in episodic_db_schema_statements(dialect)) {
    episodic_db_execute(con, statement)
  }
  invisible(TRUE)
}

#' The schema version this build of EpiSODIC expects
#'
#' Bumped by one whenever `inst/sql/schema.sql` changes shape, or what a
#' stored key is computed from changes, in a way an existing database has
#' to be brought along for, with a matching entry added to
#' `episodic_db_migrations()`. Never bumped for a comment, and never
#' reused.
#' @keywords internal
#' @noRd
episodic_schema_version <- 23L

#' The lowest schema version a database can be brought forward from
#'
#' A database below it, or one carrying no version at all, was written
#' by a pre-release EpiSODIC whose schema has no migration path: it is
#' refused with `episodic_db_schema_prerelease_message()` and has to be
#' recreated with `episodic_db_create()`. Every version from here up to
#' `episodic_schema_version` is reached through `episodic_db_migrations()`.
#' @keywords internal
#' @noRd
episodic_schema_baseline <- 21L

#' Record that a schema version has been applied
#' @keywords internal
#' @noRd
episodic_db_schema_version_stamp <- function(con, version) {
  episodic_db_execute(
    con,
    "INSERT INTO episodic_schema_version (version, applied_at, applied_by)
     VALUES (?, ?, ?)",
    params = list(
      as.integer(version),
      episodic_now(),
      as.character(utils::packageVersion("EpiSODIC"))
    )
  )
  invisible(NULL)
}

#' The schema version a database is currently at
#'
#' `NA_integer_` for a database with no version table, or an empty one:
#' either a database EpiSODIC has never created anything in, or one
#' written by a pre-release EpiSODIC. Neither can be brought forward
#' (see `episodic_schema_baseline`).
#' @param con A [DBI::DBIConnection-class].
#' @return A single integer, or `NA_integer_`.
#' @keywords internal
#' @noRd
episodic_db_schema_version <- function(con) {
  if (!DBI::dbExistsTable(con, "episodic_schema_version")) {
    return(NA_integer_)
  }
  versions <- episodic_db_get_query(
    con,
    "SELECT version FROM episodic_schema_version"
  )$version
  if (length(versions) == 0) {
    return(NA_integer_)
  }
  as.integer(max(versions))
}

#' The forward migrations this build knows how to apply
#'
#' A named list, one entry per version above `episodic_schema_baseline`,
#' each a function `(con, dialect)` that brings a database from the
#' previous version to that one. Empty at the baseline: a database is
#' either created at it by `episodic_db_create()` or comes from a
#' pre-release schema that is refused rather than brought forward.
#'
#' A migration must be idempotent per version (it runs exactly once,
#' inside a transaction, and the version row is written in the same
#' transaction) and must never destroy data: adding a column, adding a
#' table, backfilling a value. MariaDB/MySQL commit implicitly on DDL,
#' so a step that fails after a `CREATE` leaves that change behind with
#' no version row recorded; every step must therefore skip what it finds
#' already in place. A change that cannot be made that way is a change
#' that needs a documented export/reimport, not a silent one.
#'
#' The helpers a step is written with follow below:
#' `episodic_db_column_exists()` and `episodic_db_index_exists()` to skip
#' what is already in place, and `episodic_db_schema_statements_for()` and
#' `episodic_db_schema_index_statement()` to take a new table's or index's
#' DDL from `inst/sql/schema.sql` rather than repeating it, so a migrated
#' database and a freshly created one cannot drift apart.
#' `episodic_db_drop_empty_column()` removes a column nothing reads any
#' more, only where it holds no data, and
#' `episodic_db_detector_check_rebuild()` brings a table's `detector`
#' CHECK to the schema file's list when a detector is added.
#'
#' A step may return a character vector of lines to report, which
#' `episodic_db_migration_step()` passes to `say` once the step has
#' committed.
#' @keywords internal
#' @noRd
episodic_db_migrations <- function() {
  list(
    `22` = function(con, dialect) {
      # The dashboard summaries each run rewrites (schema.sql, 5.11d).
      # New tables only: the next run fills them, and until it does the
      # dashboard computes what it shows from the tables above.
      tables <- c(
        "episodic_cache_stream_age",
        "episodic_cache_cluster_scope",
        "episodic_cache_cluster_scope_case",
        "episodic_cache_cluster_place_month"
      )
      created <- character(0)
      for (table in tables) {
        if (DBI::dbExistsTable(con, table)) {
          next
        }
        for (statement in episodic_db_schema_statements_for(dialect, table)) {
          episodic_db_execute(con, statement)
        }
        created <- c(created, table)
      }
      if (length(created) > 0) {
        paste0("Created ", paste(created, collapse = ", "), ".")
      }
    },
    `23` = function(con, dialect) {
      # The same summaries for open epidemics: their streams' cases per
      # day. New tables only, filled by the next run.
      created <- character(0)
      for (table in c("episodic_cache_stream_day", "episodic_cache_epidemic")) {
        if (DBI::dbExistsTable(con, table)) {
          next
        }
        for (statement in episodic_db_schema_statements_for(dialect, table)) {
          episodic_db_execute(con, statement)
        }
        created <- c(created, table)
      }
      if (length(created) > 0) {
        paste0("Created ", paste(created, collapse = ", "), ".")
      }
    }
  )
}

#' Bring a table's `detector` CHECK to what the schema file says
#'
#' The list of detectors a row may name is written once, in
#' `inst/sql/schema.sql`, and this reads it from there rather than
#' carrying a second copy.
#'
#' MariaDB/MySQL replace a column's definition in place
#' (`MODIFY COLUMN`), with the column as the adapted schema defines it,
#' type included: `episodic_detection_run_detector.detector` is part of
#' a primary key, and is a bounded `VARCHAR` there for that reason.
#'
#' SQLite cannot alter a constraint, so the table is rebuilt: created
#' under a temporary name from the schema file's own statement, filled
#' with every row, the old one dropped, the new one renamed into its
#' place and its indexes recreated. Columns are copied by name, the ones
#' the two share. No table references either of these two, so nothing
#' points at the table while it is replaced.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param dialect `"sqlite"` or `"mariadb"`.
#' @param table The table to bring along.
#' @keywords internal
#' @noRd
episodic_db_detector_check_rebuild <- function(con, dialect, table) {
  statements <- episodic_db_schema_statements_for(dialect, table)
  create <- statements[grepl(paste0("CREATE TABLE\\s+", table, "\\s*\\("), statements)]
  indexes <- setdiff(statements, create)
  if (length(create) != 1) {
    stop(
      "Expected one CREATE TABLE statement for \"", table,
      "\" in inst/sql/schema.sql, found ", length(create), ".",
      call. = FALSE
    )
  }
  if (dialect == "mariadb") {
    column <- regmatches(
      create,
      regexpr("\\bdetector\\s+[^\n]*CHECK \\(detector IN \\([^)]*\\)\\)", create)
    )
    if (length(column) != 1) {
      stop(
        "Could not find the detector column of \"", table,
        "\" in inst/sql/schema.sql.",
        call. = FALSE
      )
    }
    episodic_db_execute(
      con,
      paste0("ALTER TABLE ", table, " MODIFY COLUMN ", gsub("\\s+", " ", column))
    )
    return(invisible(NULL))
  }
  staging <- paste0(table, "_new")
  episodic_db_execute(
    con,
    sub(
      paste0("CREATE TABLE\\s+", table, "\\s*\\("),
      paste0("CREATE TABLE ", staging, " ("),
      create
    )
  )
  shared <- intersect(
    episodic_db_get_query(con, paste0("PRAGMA table_info(", staging, ")"))$name,
    episodic_db_get_query(con, paste0("PRAGMA table_info(", table, ")"))$name
  )
  columns <- paste(shared, collapse = ", ")
  episodic_db_execute(con, paste0(
    "INSERT INTO ", staging, " (", columns, ") SELECT ", columns, " FROM ", table
  ))
  episodic_db_execute(con, paste0("DROP TABLE ", table))
  episodic_db_execute(con, paste0("ALTER TABLE ", staging, " RENAME TO ", table))
  for (statement in indexes) {
    episodic_db_execute(con, statement)
  }
  invisible(NULL)
}

#' Drop a column that holds no data
#'
#' The one way a migration removes a column: only when it exists and
#' every row holds `NULL` in it. A column with a value on any row is kept
#' and said so, never emptied first. SQLite before 3.35 has no
#' `DROP COLUMN`, and there the column is kept and said so too; it is
#' harmless, since nothing reads it.
#'
#' A server that records a column's `CHECK` as a table constraint can
#' refuse to drop a column one still names. So on MariaDB/MySQL a refused
#' drop is retried once after dropping the `CHECK` constraints on the
#' table that name the column; a drop refused again, or refused with no
#' such constraint to blame, fails the step. A refused `ALTER TABLE`
#' changes nothing, so the retry starts from the same table.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param dialect `"sqlite"` or `"mariadb"`.
#' @param table The table.
#' @param column The column to drop.
#' @return A character vector of lines to report: empty when the column
#'   was already absent, otherwise one line saying it was dropped or why
#'   it was kept.
#' @keywords internal
#' @noRd
episodic_db_drop_empty_column <- function(con, dialect, table, column) {
  if (!episodic_db_column_exists(con, dialect, table, column)) {
    return(character(0))
  }
  qualified <- paste0(table, ".", column)
  held <- as.numeric(episodic_db_get_query(
    con,
    paste0(
      "SELECT COUNT(*) AS n FROM ", table,
      " WHERE ", column, " IS NOT NULL"
    )
  )$n)
  if (held > 0) {
    return(paste0(
      "Kept ", qualified, ": it holds a value on ", held,
      " row(s), and a migration never deletes data."
    ))
  }
  drop <- paste0("ALTER TABLE ", table, " DROP COLUMN ", column)
  if (dialect == "sqlite") {
    version <- episodic_db_get_query(con, "SELECT sqlite_version() AS v")$v
    if (numeric_version(version) < numeric_version("3.35.0")) {
      return(paste0(
        "Kept ", qualified, ", which holds no data: SQLite ", version,
        " cannot drop a column (3.35.0 or later can). Nothing reads it."
      ))
    }
    episodic_db_execute(con, drop)
  } else {
    refused <- tryCatch(
      {
        episodic_db_execute(con, drop)
        NULL
      },
      error = function(e) e
    )
    if (!is.null(refused)) {
      # A server without `information_schema.CHECK_CONSTRAINTS` (MySQL
      # before 8.0.16) enforces no CHECK, so none can be what refused the
      # drop: the original refusal is the one to report.
      checks <- tryCatch(
        episodic_db_get_query(
          con,
          "SELECT tc.CONSTRAINT_NAME AS name
             FROM information_schema.TABLE_CONSTRAINTS tc
             JOIN information_schema.CHECK_CONSTRAINTS cc
               ON cc.CONSTRAINT_SCHEMA = tc.CONSTRAINT_SCHEMA
              AND cc.CONSTRAINT_NAME = tc.CONSTRAINT_NAME
            WHERE tc.TABLE_SCHEMA = DATABASE()
              AND tc.TABLE_NAME = ?
              AND tc.CONSTRAINT_TYPE = 'CHECK'
              AND cc.CHECK_CLAUSE LIKE ?",
          params = list(table, paste0("%", column, "%"))
        )$name,
        error = function(e) character(0)
      )
      if (length(checks) == 0) {
        stop(refused)
      }
      for (name in unique(checks)) {
        episodic_db_execute(con, paste0(
          "ALTER TABLE ", table, " DROP CONSTRAINT `",
          gsub("`", "``", name, fixed = TRUE), "`"
        ))
      }
      episodic_db_execute(con, drop)
    }
  }
  paste0("Dropped ", qualified, ", which held no data and nothing reads.")
}

#' Whether a column already exists on a table
#'
#' Asked the way each server answers it, and for the same reason
#' `episodic_db_index_exists()` is: MariaDB/MySQL commit implicitly on
#' DDL, so a migration that adds one column and fails before the next
#' leaves the first behind with no version row recorded, and the retry
#' must not fall over on "Duplicate column name".
#' @param con A [DBI::DBIConnection-class].
#' @param dialect `"sqlite"` or `"mariadb"`.
#' @param table The table to look in.
#' @param column The column name.
#' @return A single logical.
#' @keywords internal
#' @noRd
episodic_db_column_exists <- function(con, dialect, table, column) {
  if (dialect == "sqlite") {
    found <- episodic_db_get_query(
      con,
      paste0("PRAGMA table_info(", table, ")")
    )
    return(column %in% found$name)
  }
  found <- episodic_db_get_query(
    con,
    "SELECT COLUMN_NAME FROM information_schema.COLUMNS
      WHERE TABLE_SCHEMA = DATABASE()
        AND TABLE_NAME = ?
        AND COLUMN_NAME = ?",
    params = list(table, column)
  )
  nrow(found) > 0
}

#' Whether an index already exists on a table
#'
#' Asked the way each server answers it: SQLite lists indexes in
#' `sqlite_master`, MariaDB/MySQL in `information_schema.STATISTICS` for
#' the schema the connection is already using. Needed because a MariaDB
#' migration that fails after its `CREATE INDEX` leaves the index behind
#' with no version row recorded, and the retry must not fall over on
#' "Duplicate key name".
#' @param con A [DBI::DBIConnection-class].
#' @param dialect `"sqlite"` or `"mariadb"`.
#' @param index The index name.
#' @param table The table it belongs to.
#' @return A single logical.
#' @keywords internal
#' @noRd
episodic_db_index_exists <- function(con, dialect, index, table) {
  if (dialect == "sqlite") {
    found <- episodic_db_get_query(
      con,
      "SELECT name FROM sqlite_master WHERE type = 'index' AND name = ?",
      params = list(index)
    )
  } else {
    found <- episodic_db_get_query(
      con,
      "SELECT INDEX_NAME FROM information_schema.STATISTICS
        WHERE TABLE_SCHEMA = DATABASE()
          AND TABLE_NAME = ?
          AND INDEX_NAME = ?",
      params = list(table, index)
    )
  }
  nrow(found) > 0
}

#' One `CREATE INDEX` statement, by name, from the dialect-adapted schema
#'
#' Same reason `episodic_db_schema_statements_for()` exists: a migration
#' that adds an index adds exactly the index the schema file declares,
#' rather than a second copy of the DDL that can drift from it.
#' @param dialect `"sqlite"` or `"mariadb"`.
#' @param index The index name.
#' @return A single SQL statement.
#' @keywords internal
#' @noRd
episodic_db_schema_index_statement <- function(dialect, index) {
  statements <- episodic_db_schema_statements(dialect)
  wanted <- statements[grepl(
    paste0("CREATE (UNIQUE )?INDEX\\s+", index, "\\s+ON\\s"),
    statements
  )]
  if (length(wanted) != 1) {
    stop(
      "Expected exactly one statement creating index \"",
      index,
      "\" in inst/sql/schema.sql, found ",
      length(wanted),
      ". The package installation may be corrupted.",
      call. = FALSE
    )
  }
  wanted
}

#' The `CREATE` statements naming one table, from the dialect-adapted schema
#'
#' A migration that adds a table must create exactly the table the
#' schema file describes, or a migrated database and a freshly created
#' one drift apart - so it takes the statements from there rather than
#' repeating the DDL. Matches the table's `CREATE TABLE` and every
#' `CREATE INDEX` on it, and nothing else: a plain substring match would
#' give `episodic_app_user` every statement belonging to
#' `episodic_app_user_event` as well.
#'
#' @param dialect `"sqlite"` or `"mariadb"`.
#' @param table The table name.
#' @return A character vector of SQL statements, in schema-file order.
#' @keywords internal
#' @noRd
episodic_db_schema_statements_for <- function(dialect, table) {
  statements <- episodic_db_schema_statements(dialect)
  wanted <- paste0(
    "(CREATE TABLE\\s+", table, "\\s*\\(|CREATE INDEX\\s+\\S+\\s+ON\\s+", table, "\\s*\\()"
  )
  matches <- statements[grepl(wanted, statements)]
  if (length(matches) == 0) {
    stop(
      "No statements for table \"",
      table,
      "\" in inst/sql/schema.sql. The package installation may be ",
      "corrupted.",
      call. = FALSE
    )
  }
  matches
}

#' Bring an Existing Database up to the Current Schema
#'
#' EpiSODIC records which version of its schema a database was built
#' with, and refuses to open one it does not recognise rather than
#' failing later with an unexplained SQL error (or, worse, not failing
#' and reading a column that has since come to mean something else).
#' When you upgrade the package and its schema has moved on, this is what
#' brings your existing database along - in one transaction per step, so
#' a failed migration leaves the database exactly as it was.
#'
#' You rarely need to call this yourself: [episodic_run_cron()] does it
#' at the start of every run that finds the database behind the installed
#' package, unless `database.auto_migrate` is set to `false` in your
#' configuration. Call it directly where schema changes go through change
#' control rather than through the application - with that setting off,
#' and from an account that holds the privileges to change the schema.
#'
#' Nothing is ever dropped or rewritten: migrations add tables, add
#' columns, and backfill values. Your surveillance history, your
#' assessments and your audit trail are carried forward untouched. A
#' SQLite database is copied beside itself before the first step
#' (`<file>.schema-<from>-to-<to>.bak`); a MariaDB or MySQL database is
#' not, since a server's backups belong to whoever runs the server.
#'
#' Each step runs inside a transaction, which under SQLite covers the
#' schema changes themselves. MariaDB and MySQL commit implicitly on
#' every `CREATE`/`ALTER`, so there a failed step can leave its schema
#' change in place with no version row recorded; every migration is
#' written to skip what it finds already done, so simply running this
#' again is the correct response.
#'
#' Two processes can safely be asked to migrate the same database at
#' once - a scheduled run and a manual call, or two servers sharing one
#' MariaDB schema. One migrates; the other waits for it (up to ten
#' minutes on MariaDB/MySQL, five seconds per step on SQLite), finds the
#' work done, and carries on.
#'
#' A database from before schema version 21 was written by a pre-release
#' EpiSODIC and cannot be brought forward: it is refused, with an error
#' saying so, whether it carries an older version or none at all.
#' Recreate it with [episodic_db_create()] (`overwrite = TRUE`) and run
#' [episodic_run_cron()], whose first run backfills the case history.
#' Assessments, declarations and dashboard accounts in the old database
#' are not carried over.
#'
#' @param db_path Path to an existing SQLite database, or a MariaDB/MySQL
#'   DSN (see [episodic_db_dsn_mariadb()]). Defaults to the `EPISODIC_DB`
#'   environment variable.
#' @param backup Whether to copy a SQLite database beside itself before
#'   the first step. Ignored for MariaDB/MySQL.
#' @return Invisibly, the schema version the database is at afterwards.
#' @examples
#' db_path <- tempfile(fileext = ".sqlite")
#' con <- episodic_db_create(db_path)
#' DBI::dbDisconnect(con)
#'
#' # already current: reports so and changes nothing
#' episodic_db_migrate(db_path)
#'
#' file.remove(db_path)
#' @export
episodic_db_migrate <- function(db_path = Sys.getenv("EPISODIC_DB", unset = NA),
                                backup = TRUE) {
  con <- episodic_db_open(db_path, check_schema_version = FALSE)
  on.exit(DBI::dbDisconnect(con))
  result <- episodic_db_migrate_con(
    con,
    db_path,
    backup = backup,
    say = function(...) message(...)
  )
  invisible(result$to)
}

#' Bring an open connection's database up to the current schema
#'
#' The work behind `episodic_db_migrate()`, on a connection the caller
#' owns, so that `episodic_run_cron()` can migrate on the connection it
#' goes on to run with and write its progress to the run's own log.
#'
#' @param con A [DBI::DBIConnection-class], opened without the version
#'   check.
#' @param db_path The path or DSN `con` was opened from, for the backup's
#'   file name and the dialect.
#' @param backup Whether to copy a SQLite database before the first step.
#' @param say A function taking `...`, called with each progress line.
#' @return A list with `from` (the version found), `to` (the version
#'   afterwards) and `backup` (the backup's path, or `NA`). A database
#'   with no version, or one below `episodic_schema_baseline`, is refused
#'   with an error before anything is changed.
#' @keywords internal
#' @noRd
episodic_db_migrate_con <- function(con,
                                    db_path,
                                    backup = TRUE,
                                    say = function(...) message(...)) {
  dialect <- episodic_db_dialect(db_path)
  episodic_db_migration_lock(con, dialect)
  on.exit(episodic_db_migration_unlock(con, dialect), add = TRUE)

  # Read after the lock is held: a process that waited for another's
  # migration finds the database already brought forward here, and does
  # nothing.
  current <- episodic_db_schema_version(con)
  if (is.na(current)) {
    stop(episodic_db_schema_unversioned_message(con), call. = FALSE)
  }
  if (current < episodic_schema_baseline) {
    stop(episodic_db_schema_prerelease_message(current), call. = FALSE)
  }

  if (current > episodic_schema_version) {
    stop(episodic_db_schema_newer_message(current), call. = FALSE)
  }

  pending <- seq_len(episodic_schema_version)
  pending <- pending[pending > current]
  backup_path <- NA_character_
  if (length(pending) > 0) {
    if (dialect == "sqlite" && isTRUE(backup)) {
      backup_path <- episodic_db_migration_backup(
        con,
        db_path,
        from = current,
        to = episodic_schema_version,
        say = say
      )
    } else if (dialect == "mariadb") {
      say(
        "No copy of a MariaDB/MySQL database is made before migrating; ",
        "take one with your own tooling if the server's backups do not ",
        "already cover it."
      )
    }
  }

  migrations <- episodic_db_migrations()
  for (version in pending) {
    step <- migrations[[as.character(version)]]
    if (is.null(step)) {
      stop(
        "No migration is registered for schema version ",
        version,
        ", so this database cannot be brought up to date. This is a bug ",
        "in EpiSODIC; please report it.",
        call. = FALSE
      )
    }
    say("Applying schema version ", version, "...")
    episodic_db_migration_step(con, dialect, version, step, say = say)
  }

  final <- episodic_db_schema_version(con)
  say("Database is at schema version ", final, ".")
  list(from = current, to = final, backup = backup_path)
}

#' Apply one migration step, unless it has already been applied
#'
#' Under SQLite the step's transaction is taken with `BEGIN IMMEDIATE`,
#' which holds the write lock from the start: a second process asking to
#' migrate waits here (up to the connection's `busy_timeout`) instead of
#' reading the version, finding the step pending, and stamping it a
#' second time after the first has already done so. The version is then
#' read again inside the transaction, so a step another process applied
#' while this one waited is skipped rather than repeated.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param dialect `"sqlite"` or `"mariadb"`.
#' @param version The version this step brings the database to.
#' @param step The migration function, `(con, dialect)`.
#' @param say A function taking `...`, called once the step has committed
#'   with each line the step returned.
#' @return Invisibly, `TRUE` when the step was applied, `FALSE` when it
#'   was already in place.
#' @keywords internal
#' @noRd
episodic_db_migration_step <- function(con,
                                       dialect,
                                       version,
                                       step,
                                       say = function(...) message(...)) {
  if (dialect == "sqlite") {
    episodic_db_execute(con, "BEGIN IMMEDIATE")
  } else {
    DBI::dbBegin(con)
  }
  finish <- function(statement) {
    if (dialect == "sqlite") {
      episodic_db_execute(con, statement)
    } else if (statement == "COMMIT") {
      DBI::dbCommit(con)
    } else {
      DBI::dbRollback(con)
    }
  }
  notes <- character(0)
  applied <- tryCatch(
    {
      at <- episodic_db_schema_version(con)
      if (!is.na(at) && at >= version) {
        FALSE
      } else {
        returned <- step(con, dialect)
        if (is.character(returned)) {
          notes <- returned
        }
        episodic_db_schema_version_stamp(con, version)
        TRUE
      }
    },
    error = function(e) e
  )
  if (inherits(applied, "error")) {
    finish("ROLLBACK")
    stop(
      episodic_db_migration_failure_message(
        version,
        conditionMessage(applied),
        dialect
      ),
      call. = FALSE
    )
  }
  finish("COMMIT")
  for (note in notes) {
    say(note)
  }
  invisible(applied)
}

#' What a failed migration step says
#'
#' The server's own error is kept, and two things are added to it. What
#' state the database is in, which differs by dialect: SQLite rolls a
#' schema change back with the rest of the transaction, MariaDB and MySQL
#' commit it on their own. And, where the error is the database account
#' lacking the right to change the schema - the ordinary state of affairs
#' where schema changes go through a DBA - what to do about it, since the
#' server's wording ("CREATE command denied to user") names a statement
#' rather than a remedy.
#'
#' @param version The version the step was bringing the database to.
#' @param error_text The server's error message.
#' @param dialect `"sqlite"` or `"mariadb"`.
#' @return A single string.
#' @keywords internal
#' @noRd
episodic_db_migration_failure_message <- function(version,
                                                  error_text,
                                                  dialect) {
  state <- if (dialect == "sqlite") {
    paste0(
      "Migration to schema version ",
      version,
      " failed and was rolled back; the database is unchanged at version ",
      version - 1L,
      "."
    )
  } else {
    paste0(
      "Migration to schema version ",
      version,
      " failed. MariaDB and MySQL commit a schema change on their own, so ",
      "part of this step may already be in place; every step skips what ",
      "it finds done, so running the migration again is the correct ",
      "response once the cause is fixed."
    )
  }
  privilege <- grepl(
    "command denied|access denied|readonly database|read-only|permission denied",
    error_text,
    ignore.case = TRUE
  )
  remedy <- if (!privilege) {
    ""
  } else if (dialect == "sqlite") {
    paste0(
      " The database file (or the directory it is in) cannot be written ",
      "by the account running EpiSODIC; give that account write access, ",
      "or run episodic_db_migrate() as one that has it."
    )
  } else {
    paste0(
      " The database account EpiSODIC connects with may not change the ",
      "schema (it needs CREATE, ALTER, INDEX and REFERENCES on its ",
      "database). Either grant those, or have whoever holds them run ",
      "episodic_db_migrate() and set `database.auto_migrate: false` so ",
      "scheduled runs stop attempting it."
    )
  }
  paste0(state, " ", error_text, remedy)
}

#' Hold the lock that makes one process at a time migrate
#'
#' MariaDB/MySQL: a named server lock (`GET_LOCK()`), held for the whole
#' migration because the server commits schema changes step by step and
#' a second process must not start the next step before the first has
#' finished this one. SQLite needs nothing here: each step's
#' `BEGIN IMMEDIATE` serialises it (`episodic_db_migration_step()`).
#'
#' @param con A [DBI::DBIConnection-class].
#' @param dialect `"sqlite"` or `"mariadb"`.
#' @param timeout Seconds to wait for another process's migration.
#' @keywords internal
#' @noRd
episodic_db_migration_lock <- function(con, dialect, timeout = 600L) {
  if (dialect != "mariadb") {
    return(invisible(TRUE))
  }
  got <- episodic_db_get_query(
    con,
    "SELECT GET_LOCK(?, ?) AS got",
    params = list(episodic_db_migration_lock_name, as.integer(timeout))
  )$got
  if (!isTRUE(as.integer(got) == 1L)) {
    stop(
      "Another process has held this database's migration lock for ",
      timeout,
      " seconds, so the schema was not brought forward. If no migration ",
      "is running, a crashed session may still hold it; it is released ",
      "when that session's connection closes.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' @keywords internal
#' @noRd
episodic_db_migration_unlock <- function(con, dialect) {
  if (dialect == "mariadb" && DBI::dbIsValid(con)) {
    episodic_db_get_query(
      con,
      "SELECT RELEASE_LOCK(?) AS released",
      params = list(episodic_db_migration_lock_name)
    )
  }
  invisible(TRUE)
}

#' The server lock name migrations serialise on
#' @keywords internal
#' @noRd
episodic_db_migration_lock_name <- "episodic_schema_migration"

#' Copy a SQLite database beside itself before migrating it
#'
#' `VACUUM INTO` rather than a file copy: in WAL mode the database file
#' alone does not hold what has not been checkpointed yet, and
#' `VACUUM INTO` writes a consistent, self-contained snapshot of what the
#' connection sees. A backup already at the path is kept, not replaced -
#' it is the copy taken before an earlier attempt at this same upgrade,
#' and under SQLite a failed step leaves the database as it was, so the
#' two are the same database.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param db_path The database file's path.
#' @param from,to The versions the migration goes from and to.
#' @param say A function taking `...`, for the progress line.
#' @return The backup's path.
#' @keywords internal
#' @noRd
episodic_db_migration_backup <- function(con, db_path, from, to, say) {
  path <- sprintf("%s.schema-%d-to-%d.bak", db_path, as.integer(from), as.integer(to))
  if (file.exists(path)) {
    say("Keeping the backup already at ", path, " from an earlier attempt.")
    return(path)
  }
  episodic_db_execute(con, "VACUUM INTO ?", params = list(path))
  say("Copied the database to ", path, " before migrating.")
  path
}

#' What a database from a pre-release schema is refused with
#'
#' One text for every place that meets such a database (connecting,
#' `episodic_db_migrate()`, `episodic_run_cron()`), so the operator reads
#' the same remedy whichever of them they ran first.
#'
#' @param version The database's schema version, or `NA` for a database
#'   that carries none.
#' @return A single string.
#' @keywords internal
#' @noRd
episodic_db_schema_prerelease_message <- function(version) {
  found <- if (is.na(version)) {
    "This database carries no schema version"
  } else {
    paste0("This database is at schema version ", version)
  }
  paste0(
    found,
    ", so it was written by a pre-release EpiSODIC from before schema ",
    "version ",
    episodic_schema_baseline,
    ". Such a database cannot be brought forward. Recreate it with ",
    "episodic_db_create(path, overwrite = TRUE) and run ",
    "episodic_run_cron(); its first run backfills the case history. ",
    "Assessments, declarations and dashboard accounts in the old ",
    "database are not carried over."
  )
}

#' What a database carrying no schema version is refused with
#'
#' "No schema version" means one of two things, and they need different
#' answers: a database EpiSODIC has never created anything in (run
#' `episodic_db_create()`), or one written by a pre-release EpiSODIC
#' (recreate it, `episodic_db_schema_prerelease_message()`). The core
#' tables tell them apart.
#'
#' @param con A [DBI::DBIConnection-class].
#' @return A single string.
#' @keywords internal
#' @noRd
episodic_db_schema_unversioned_message <- function(con) {
  missing <- setdiff(episodic_db_core_tables(), DBI::dbListTables(con))
  if (length(missing) == 0) {
    return(episodic_db_schema_prerelease_message(NA_integer_))
  }
  paste0(
    "This database carries no schema version and is missing ",
    paste0("`", missing, "`", collapse = ", "),
    ", so it is not an EpiSODIC database to bring forward - it is a ",
    "database EpiSODIC has never created anything in. Run ",
    "episodic_db_create() on it instead. (A schema shared with another ",
    "application looks non-empty without holding any EpiSODIC table.)"
  )
}

#' What a database newer than this build is refused with
#'
#' @param version The database's schema version.
#' @return A single string.
#' @keywords internal
#' @noRd
episodic_db_schema_newer_message <- function(version) {
  paste0(
    "This database is at schema version ",
    version,
    ", which is newer than the version this EpiSODIC (",
    as.character(utils::packageVersion("EpiSODIC")),
    ") knows about (",
    episodic_schema_version,
    "). Upgrade the package rather than downgrading the database; if the ",
    "upgrade is already installed, restart the R process that is still ",
    "running the old one (a dashboard's, for instance)."
  )
}

#' Empty Every EpiSODIC Table, Keeping the Schema Itself
#'
#' A hard reset back to "freshly created, no data" - every row in every
#' EpiSODIC table is deleted, but the tables, indexes and constraints
#' stay exactly as [episodic_db_create()] built them, so the database is
#' immediately ready for a new [episodic_run_cron()] without a schema
#' migration. This includes `episodic_app_user`: dashboard accounts are
#' data too, and are deleted along with everything else - there is
#' nothing this function leaves behind to sign in with afterwards. The
#' one row kept is the instance identifier (see `vignette("import-export")`):
#' partners already know the instance by it, so it stays the same
#' instance after a reset.
#'
#' Deliberately hard to trigger by accident:
#'
#' \describe{
#'   \item{Interactive only}{Refuses outright under [interactive()]
#'     `FALSE` - a script, a cron job, or any other unattended context
#'     can never reach the confirmation prompt, so it can never reach
#'     the deletion either.}
#'   \item{Typed confirmation}{Prints exactly what is about to be
#'     deleted (every table, and its row count) and then requires you to
#'     type the database's own name back at a prompt. A bare yes/no is
#'     answerable on autopilot; typing the name back is not.}
#' }
#'
#' @param path Path to an existing SQLite file, or a `mysql://` DSN (see
#'   [episodic_db_dsn_mariadb()]) pointing at an existing MariaDB/MySQL
#'   database.
#' @return Invisibly, the character vector of tables that were
#'   truncated - `character(0)` if you cancelled, or if the database had
#'   no EpiSODIC tables to begin with.
#' @examples
#' \dontrun{
#' episodic_db_truncate(db_path)
#' }
#' @export
episodic_db_truncate <- function(path) {
  if (!interactive()) {
    stop(
      "episodic_db_truncate() only runs in an interactive session - never ",
      "from a script, a cron job, or any other unattended context. This is ",
      "deliberate: it permanently deletes every row in every EpiSODIC table, ",
      "including dashboard accounts.",
      call. = FALSE
    )
  }

  con <- episodic_db_connect(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  dialect <- episodic_db_dialect(path)

  # `episodic_schema_version` is schema metadata, not data: emptying it
  # leaves a database that is structurally intact and that
  # `episodic_db_connect()` then refuses as unversioned. "The schema
  # itself is kept" is what this function promises, and the recorded
  # version is part of the schema. `episodic_instance` is kept for a
  # reason of its own: the identifier has been handed to partners, and
  # the files and prefixed keys they hold name it, so an emptied
  # database is still the same instance to them.
  tables <- setdiff(
    intersect(episodic_db_schema_tables(), DBI::dbListTables(con)),
    c("episodic_schema_version", "episodic_instance")
  )
  if (length(tables) == 0) {
    message(
      "No EpiSODIC tables found on this connection - nothing to truncate."
    )
    return(invisible(character(0)))
  }

  counts <- vapply(
    tables,
    function(tbl) {
      tryCatch(
        as.numeric(episodic_db_get_query(
          con,
          paste0("SELECT COUNT(*) AS n FROM ", tbl)
        )$n[1]),
        error = function(e) NA_real_
      )
    },
    numeric(1)
  )
  total_rows <- sum(counts, na.rm = TRUE)

  # Both RSQLite and RMariaDB report this the same way, so it is the one
  # thing that reliably names "this database" regardless of dialect -
  # the file path for SQLite, the schema name for MariaDB/MySQL.
  dbname <- tryCatch(DBI::dbGetInfo(con)$dbname, error = function(e) NULL)
  if (is.null(dbname) || is.na(dbname) || !nzchar(dbname)) {
    dbname <- path
  }

  cat(
    "This will permanently delete all data in ",
    length(tables),
    " EpiSODIC table(s) (",
    format(total_rows, big.mark = ",", scientific = FALSE),
    " row(s) total) on:\n\n  ",
    dbname,
    "\n\nTables: ",
    paste(tables, collapse = ", "),
    "\n\nThe schema itself is kept - this is not the same as ",
    "episodic_db_create(overwrite = TRUE), which drops and rebuilds the ",
    "tables from scratch.\n\n",
    sep = ""
  )
  answer <- readline(paste0(
    "Type the database name shown above (",
    dbname,
    ") to confirm, or anything else to cancel: "
  ))
  if (!identical(trimws(answer), dbname)) {
    message("Cancelled - no data was deleted.")
    return(invisible(character(0)))
  }

  restore_fk <- if (dialect == "mariadb") {
    "SET FOREIGN_KEY_CHECKS = 1"
  } else {
    # SQLite has no per-statement equivalent of MariaDB's FK-check
    # toggle; the pragma is connection-wide.
    "PRAGMA foreign_keys = ON"
  }
  episodic_db_execute(
    con,
    if (dialect == "mariadb") {
      "SET FOREIGN_KEY_CHECKS = 0"
    } else {
      "PRAGMA foreign_keys = OFF"
    }
  )
  # A safety net for the error path only - the happy path restores this
  # explicitly, right after the loop below, and disconnects after that.
  # `on.exit(..., add = TRUE)` appends to the *end* of the connection's
  # exit-handler list; con's own on.exit(dbDisconnect(con)) above was
  # registered first and so would otherwise run first, closing the
  # connection before this handler got to use it - RMariaDB's own
  # response to a query issued against an already-freed connection is
  # not a catchable R error but a C++ bad_weak_ptr abort. `after = FALSE`
  # prepends instead, so this runs before the disconnect even then.
  on.exit(
    tryCatch(episodic_db_execute(con, restore_fk), error = function(e) NULL),
    add = TRUE,
    after = FALSE
  )

  truncated <- character(0)
  for (tbl in tables) {
    if (dialect == "mariadb") {
      episodic_db_execute(con, paste0("TRUNCATE TABLE ", tbl))
    } else {
      episodic_db_execute(con, paste0("DELETE FROM ", tbl))
      # DELETE alone leaves AUTOINCREMENT counters where they were;
      # dropping the table's own row from sqlite_sequence is what makes
      # the next insert start back at 1, matching what TRUNCATE does on
      # MariaDB and what a genuinely empty table implies. sqlite_sequence
      # itself only exists once at least one AUTOINCREMENT table has
      # been created, so its absence (a schema with none, or none used
      # yet) is not a real failure.
      tryCatch(
        episodic_db_execute(
          con,
          "DELETE FROM sqlite_sequence WHERE name = ?",
          params = list(tbl)
        ),
        error = function(e) NULL
      )
    }
    truncated <- c(truncated, tbl)
  }

  episodic_db_execute(con, restore_fk)

  message(
    length(truncated),
    " table(s) truncated (",
    format(total_rows, big.mark = ",", scientific = FALSE),
    " row(s) deleted)."
  )
  invisible(truncated)
}

#' Connect to an Existing EpiSODIC Database
#'
#' Opens a connection to a database you have already set up with
#' [episodic_db_create()], with the settings EpiSODIC needs enabled (for
#' SQLite: WAL journal mode, a busy timeout, and foreign key enforcement).
#' Remember to disconnect with [DBI::dbDisconnect()] when you are done.
#'
#' @param path Path to an existing SQLite file, or a `mysql://` DSN (see
#'   [episodic_db_dsn_mariadb()]) pointing at an existing MariaDB/MySQL
#'   database.
#' @param check_schema_version Whether to refuse a database whose schema
#'   version is not the one this build of EpiSODIC expects, with an
#'   error naming the fix: [episodic_db_migrate()] for a database behind
#'   it, [episodic_db_create()] for one from a pre-release schema (before
#'   schema version 21). `TRUE` (the
#'   default) everywhere except inside `episodic_db_migrate()` itself,
#'   which by definition has to open a database that is out of date.
#' @return An open [DBI::DBIConnection-class].
#' @examples
#' db_path <- tempfile(fileext = ".sqlite")
#' con <- episodic_db_create(db_path)
#' DBI::dbDisconnect(con)
#' con <- episodic_db_connect(db_path)
#' DBI::dbDisconnect(con)
#' file.remove(db_path)
#' @export
episodic_db_connect <- function(path, check_schema_version = TRUE) {
  dialect <- episodic_db_dialect(path)
  if (dialect == "sqlite") {
    if (!file.exists(path)) {
      stop("No database file found at '", path, "'.", call. = FALSE)
    }
    con <- DBI::dbConnect(RSQLite::SQLite(), path)
  } else {
    con <- episodic_db_mariadb_connect(path)
  }
  episodic_db_pragmas(con)
  if (isTRUE(check_schema_version)) {
    episodic_db_check_schema_version(con)
  }
  con
}

#' Refuse a database this build of EpiSODIC does not understand
#'
#' Checked once, on connect, and stated as an instruction rather than
#' discovered later as "no such column: x" halfway through a detection
#' run - by which point the operator has an error naming a column
#' instead of an error naming the upgrade they have not run.
#'
#' Disconnects before throwing, so the caller's `on.exit()` (which has
#' not been registered yet, since the connection never reached them) is
#' not the thing responsible for a leaked handle.
#'
#' @param con An open connection.
#' @return Invisibly `TRUE`; throws otherwise.
#' @keywords internal
#' @noRd
episodic_db_check_schema_version <- function(con) {
  version <- episodic_db_schema_version(con)
  if (!is.na(version) && version == episodic_schema_version) {
    return(invisible(TRUE))
  }
  refuse <- function(...) {
    if (DBI::dbIsValid(con)) {
      DBI::dbDisconnect(con)
    }
    stop(..., call. = FALSE)
  }
  if (is.na(version)) {
    # Read before refuse() disconnects: its argument is evaluated lazily.
    unversioned <- episodic_db_schema_unversioned_message(con)
    refuse(unversioned)
  }
  if (version < episodic_schema_baseline) {
    refuse(episodic_db_schema_prerelease_message(version))
  }
  if (version < episodic_schema_version) {
    refuse(
      "This database is at schema version ",
      version,
      ", and this EpiSODIC expects ",
      episodic_schema_version,
      ". The next episodic_run_cron() brings it up to date on its own ",
      "unless `database.auto_migrate` is set to false; ",
      "episodic_db_migrate() does it now (nothing is dropped or ",
      "rewritten)."
    )
  }
  refuse(episodic_db_schema_newer_message(version))
}

#' Connect Using the `EPISODIC_DB` Environment Variable
#'
#' Like [episodic_db_connect()], but falls back to the `EPISODIC_DB`
#' environment variable when you do not pass a path explicitly - handy for
#' one-off console use, e.g. [episodic_add_user()] uses it
#' internally so adding an account needs only a username and
#' password, not a connection you build yourself first.
#'
#' @param db_path Path to an existing SQLite database, or a `mysql://` DSN
#'   (see [episodic_db_dsn_mariadb()]). Defaults to the `EPISODIC_DB`
#'   environment variable.
#' @inheritParams episodic_db_connect
#' @return An open [DBI::DBIConnection-class]; you are responsible for
#'   disconnecting it.
#' @examples
#' db_path <- tempfile(fileext = ".sqlite")
#' con <- episodic_db_create(db_path)
#' DBI::dbDisconnect(con)
#' Sys.setenv(EPISODIC_DB = db_path)
#' con <- episodic_db_open()
#' DBI::dbDisconnect(con)
#' file.remove(db_path)
#' @export
episodic_db_open <- function(db_path = Sys.getenv("EPISODIC_DB", unset = NA),
                             check_schema_version = TRUE) {
  if (is.na(db_path) || !nzchar(db_path)) {
    stop(
      "No database path given and EPISODIC_DB is not set. Pass db_path ",
      "explicitly, or set the EPISODIC_DB environment variable.",
      call. = FALSE
    )
  }
  episodic_db_connect(db_path, check_schema_version = check_schema_version)
}

#' The database server a connection is talking to, as a log names it
#'
#' EpiSODIC has two dialects, and one of them covers two servers that
#' differ in more than their name (see `vignette("deployment")`), so the
#' dialect alone does not say which one a run met. MariaDB reports itself
#' in `VERSION()` (`"11.4.2-MariaDB"`); MySQL reports a bare number.
#'
#' @param con A [DBI::DBIConnection-class].
#' @return A single string, e.g. `"SQLite 3.46.0"`, `"MariaDB 11.4.2"`,
#'   `"MySQL 8.0.36"`; `"MariaDB/MySQL"` when the server does not say.
#' @keywords internal
#' @noRd
episodic_db_server_label <- function(con) {
  if (inherits(con, "SQLiteConnection")) {
    return(paste("SQLite", RSQLite::rsqliteVersion()[["library"]]))
  }
  version <- tryCatch(
    as.character(episodic_db_get_query(con, "SELECT VERSION() AS v")$v[1]),
    error = function(e) NA_character_
  )
  if (length(version) != 1 || is.na(version) || !nzchar(version)) {
    return("MariaDB/MySQL")
  }
  number <- sub("^([0-9][0-9.]*).*$", "\\1", version)
  if (grepl("mariadb", version, ignore.case = TRUE)) {
    paste("MariaDB", number)
  } else {
    paste("MySQL", number)
  }
}

#' @keywords internal
#' @noRd
episodic_db_pragmas <- function(con) {
  if (inherits(con, "SQLiteConnection")) {
    episodic_db_execute(con, "PRAGMA journal_mode = WAL")
    episodic_db_execute(con, "PRAGMA busy_timeout = 5000")
    episodic_db_execute(con, "PRAGMA foreign_keys = ON")
  } else {
    episodic_db_execute(con, "SET SESSION foreign_key_checks = 1")
    # Say what the client speaks rather than inheriting whatever my.cnf
    # happens to set. Left implicit, the connection charset is decided
    # off-host and can differ from the server's own
    # (`character_set_connection = utf8mb4` against
    # `character_set_server = utf8` is what this deployment had), which is
    # a standing invitation for a string to arrive declaring one encoding
    # while holding bytes for another. Declaring it here makes what comes
    # back deterministic and identical on every machine that connects.
    episodic_db_execute(con, "SET NAMES utf8mb4")
  }
  invisible(con)
}

#' The id generated by the most recent `INSERT` on `con`
#'
#' `last_insert_rowid()` (SQLite) and `LAST_INSERT_ID()` (MariaDB/MySQL)
#' are dialect-specific spellings of the same thing; every insert helper
#' in `R/db_app_write.R` and `R/db_cron_write.R` goes through this instead
#' of hardcoding one dialect's function name.
#' @param con A [DBI::DBIConnection-class].
#' @return The last auto-generated id, as inserted on `con` by the current
#'   connection, as a plain `integer`.
#' @keywords internal
#' @noRd
episodic_db_last_insert_id <- function(con) {
  id <- if (inherits(con, "SQLiteConnection")) {
    episodic_db_get_query(con, "SELECT last_insert_rowid() AS id")$id[1]
  } else {
    episodic_db_get_query(con, "SELECT LAST_INSERT_ID() AS id")$id[1]
  }

  # Returned as a plain integer on purpose. MariaDB's LAST_INSERT_ID() is
  # BIGINT, and RMariaDB's default (`bigint = "integer64"`) hands that back
  # as a bit64::integer64 - which is physically a double carrying the
  # integer's *bit pattern*, not its value. Assigning one into an ordinary
  # vector (`ids <- integer(n); ids[i] <- ...`, as
  # `episodic_institutions_resolve()` does) drops the class and keeps the
  # payload, so institution 368 becomes 1.8e-321 and is written into an
  # INTEGER column as 0 - every case in a MariaDB run pointing at a
  # non-existent institution 0, where SQLite, whose last_insert_rowid()
  # is a plain numeric, is unaffected. `as.numeric()` is bit64's own
  # method and yields the real value, never the bit pattern.
  id <- as.numeric(id)
  if (is.na(id) || id > .Machine$integer.max) {
    stop(
      "Could not read the last inserted id from the database (got ",
      format(id),
      "). This should not happen; the run cannot safely continue, since ",
      "every row written after this point would reference the wrong id.",
      call. = FALSE
    )
  }
  as.integer(id)
}

#' Every table name `inst/sql/schema.sql` declares
#'
#' Parsed from the schema file's own `CREATE TABLE` statements rather
#' than kept as a separate hand-maintained list, so a new table is
#' picked up here the moment it is added to the schema.
#'
#' @return A character vector of table names, in the order the schema
#'   creates them (parents before the children that reference them).
#' @keywords internal
#' @noRd
episodic_db_schema_tables <- function() {
  schema_path <- system.file("sql", "schema.sql", package = "EpiSODIC")
  if (identical(schema_path, "")) {
    # not-yet-installed package (devtools::load_all()) - fall back to source tree
    schema_path <- file.path("inst", "sql", "schema.sql")
  }
  lines <- readLines(schema_path, warn = FALSE)
  create_lines <- lines[grepl("^\\s*CREATE TABLE", lines, ignore.case = TRUE)]
  tables <- gsub(
    "^\\s*CREATE TABLE\\s+([a-zA-Z0-9_]+).*",
    "\\1",
    create_lines,
    ignore.case = TRUE
  )
  if (length(tables) == 0) {
    stop(
      "No 'CREATE TABLE' statements found in the schema file `inst/sql/schema.sql`. ",
      "The package installation may be corrupted.",
      call. = FALSE
    )
  }
  tables
}

#' Load and dialect-adapt `inst/sql/schema.sql`
#'
#' The schema is written once, in SQLite syntax; for a MariaDB/MySQL
#' connection this rewrites the handful of tokens that differ
#' (`AUTOINCREMENT`, the SQLite-only `PRAGMA` line, and every `TEXT`
#' column that is unsafe as-is under MySQL - one carrying a `UNIQUE` or
#' `PRIMARY KEY` constraint, a `DEFAULT` value, or used in a `CREATE
#' INDEX`/composite `PRIMARY KEY`, all of which MySQL rejects on a bare
#' `TEXT`/`BLOB` column ("BLOB/TEXT column can't have a default value"
#' \[1101\]; "BLOB/TEXT column used in key specification without a key
#' length" \[1170\]) - given a bounded `VARCHAR` instead) rather than
#' maintaining a second schema file. `episodic_denominator`'s nullable
#' `area_code` is also, in the schema itself rather than here, kept out
#' of any `PRIMARY KEY` (a surrogate `denominator_id` plus a `UNIQUE`
#' constraint stand in for it) - MySQL implicitly forces every
#' `PRIMARY KEY` column `NOT NULL`, which would otherwise reject a row
#' with no area stratum.
#' @param dialect `"sqlite"` or `"mariadb"`.
#' @return A character vector of individual SQL statements.
#' @keywords internal
#' @noRd
episodic_db_schema_statements <- function(dialect) {
  schema_path <- system.file("sql", "schema.sql", package = "EpiSODIC")
  if (identical(schema_path, "")) {
    # not-yet-installed package (devtools::load_all()) - fall back to source tree
    schema_path <- file.path("inst", "sql", "schema.sql")
  }
  schema_sql <- readLines(schema_path, warn = FALSE)
  schema_sql <- paste(schema_sql, collapse = "\n")

  if (dialect == "mariadb") {
    schema_sql <- sub(
      "PRAGMA foreign_keys = ON;\n",
      "",
      schema_sql,
      fixed = TRUE
    )
    schema_sql <- gsub(
      "AUTOINCREMENT",
      "AUTO_INCREMENT",
      schema_sql,
      fixed = TRUE
    )

    # Every TEXT column that is either UNIQUE/PRIMARY KEY, carries a
    # DEFAULT, or appears in a CREATE INDEX or composite PRIMARY KEY,
    # rewritten to a bounded VARCHAR. Bounds: 40 for a fixed-length hash
    # key, 191 for an otherwise-unconstrained free-text key (the
    # conventional safe width for an indexed utf8mb4 column under
    # MySQL's default 767-byte key-part limit), 20 for a short CHECK'd
    # enum, 10 for an ISO 8601 YYYY-MM-DD date stored as text.
    #
    # Scoped per table (not a flat find/replace over the whole file):
    # several tables pad their column names to different widths, so the
    # same "colname   TEXT NOT NULL," text can occur verbatim in more
    # than one CREATE TABLE block, and a flat sub() would silently only
    # touch whichever one happens to come first.
    text_to_varchar <- list(
      episodic_stream = c(
        "stream_key      TEXT NOT NULL UNIQUE" = "stream_key      VARCHAR(40) NOT NULL UNIQUE",
        "  pathogen        TEXT NOT NULL,  -- formal name of pathogen_id, relabelled on a rename" = "  pathogen        VARCHAR(191) NOT NULL,  -- formal name of pathogen_id, relabelled on a rename",
        "  pathogen_id     TEXT NOT NULL,  -- the pathogen, as in episodic_case.pathogen_id; hashed into stream_key" = "  pathogen_id     VARCHAR(191) NOT NULL,  -- the pathogen, as in episodic_case.pathogen_id; hashed into stream_key",
        "denominator     TEXT NOT NULL DEFAULT 'none' CHECK (denominator IN (" = "denominator     VARCHAR(20) NOT NULL DEFAULT 'none' CHECK (denominator IN ("
      ),
      episodic_institution = c(
        "institution_key  TEXT NOT NULL UNIQUE" = "institution_key  VARCHAR(40) NOT NULL UNIQUE"
      ),
      episodic_institution_activity = c(
        "  period_start   TEXT NOT NULL," = "  period_start   VARCHAR(10) NOT NULL,"
      ),
      episodic_pathogen_config = c(
        "  pathogen        TEXT NOT NULL PRIMARY KEY,  -- formal name, as episodic_case.pathogen" = "  pathogen        VARCHAR(191) NOT NULL PRIMARY KEY,  -- formal name, as episodic_case.pathogen",
        "mem_mode        TEXT NOT NULL DEFAULT 'auto' CHECK (mem_mode IN ('auto', 'yes', 'no'))" = "mem_mode        VARCHAR(4) NOT NULL DEFAULT 'auto' CHECK (mem_mode IN ('auto', 'yes', 'no'))"
      ),
      episodic_case = c(
        "source_key     TEXT NOT NULL UNIQUE," = "source_key     VARCHAR(191) NOT NULL UNIQUE,",
        "  lab_number     TEXT NOT NULL,  -- the lab's own specimen/culture number; not unique, unlike source_key" = "  lab_number     VARCHAR(191) NOT NULL,  -- the lab's own specimen/culture number; not unique, unlike source_key",
        "  patient_key    TEXT NOT NULL," = "  patient_key    VARCHAR(191) NOT NULL,",
        "  sample_date    TEXT NOT NULL," = "  sample_date    VARCHAR(10) NOT NULL,",
        "  pathogen       TEXT NOT NULL,  -- formal name of pathogen_id, written by the run" = "  pathogen       VARCHAR(191) NOT NULL,  -- formal name of pathogen_id, written by the run",
        "  pathogen_id    TEXT NOT NULL," = "  pathogen_id    VARCHAR(191) NOT NULL,",
        "care_line      TEXT NOT NULL DEFAULT 'unknown' CHECK (care_line IN ('first', 'second', 'third', 'other', 'unknown'))," = "care_line      VARCHAR(20) NOT NULL DEFAULT 'unknown' CHECK (care_line IN ('first', 'second', 'third', 'other', 'unknown')),"
      ),
      episodic_pathogen_name = c(
        "  name_key         TEXT NOT NULL PRIMARY KEY," = "  name_key         VARCHAR(191) NOT NULL PRIMARY KEY,",
        "  status           TEXT NOT NULL CHECK (status IN ('resolved', 'held', 'excluded'))," = "  status           VARCHAR(20) NOT NULL CHECK (status IN ('resolved', 'held', 'excluded')),"
      ),
      episodic_case_held = c(
        "  source_key         TEXT NOT NULL UNIQUE," = "  source_key         VARCHAR(191) NOT NULL UNIQUE,",
        "  name_key           TEXT NOT NULL," = "  name_key           VARCHAR(191) NOT NULL,"
      ),
      episodic_pathogen_custom = c(
        "  name       TEXT NOT NULL UNIQUE," = "  name       VARCHAR(191) NOT NULL UNIQUE,"
      ),
      episodic_pathogen_decision_event = c(
        "  name_key    TEXT NOT NULL," = "  name_key    VARCHAR(191) NOT NULL,"
      ),
      episodic_stream_trend = c(
        "  week_start TEXT NOT NULL," = "  week_start VARCHAR(10) NOT NULL,"
      ),
      episodic_epidemic_week = c(
        "  week_start      TEXT NOT NULL," = "  week_start      VARCHAR(10) NOT NULL,"
      ),
      episodic_forecast = c(
        "  kind        TEXT NOT NULL," = "  kind        VARCHAR(20) NOT NULL,"
      ),
      episodic_forecast_value = c(
        "  resolution  TEXT NOT NULL CHECK (resolution IN ('day', 'week'))," = "  resolution  VARCHAR(4) NOT NULL CHECK (resolution IN ('day', 'week')),",
        "  target_date TEXT NOT NULL," = "  target_date VARCHAR(10) NOT NULL,"
      ),
      episodic_cluster_forecast = c(
        "  kind                TEXT NOT NULL," = "  kind                VARCHAR(20) NOT NULL,"
      ),
      episodic_cluster_forecast_value = c(
        "  target_date         TEXT NOT NULL," = "  target_date         VARCHAR(10) NOT NULL,"
      ),
      episodic_cluster_forecast_week = c(
        "  target_date         TEXT NOT NULL," = "  target_date         VARCHAR(10) NOT NULL,"
      ),
      episodic_cluster_forecast_estimate = c(
        "  quantity            TEXT NOT NULL," = "  quantity            VARCHAR(40) NOT NULL,"
      ),
      episodic_detection_run_detector = c(
        "  detector              TEXT NOT NULL CHECK (detector IN (" = "  detector              VARCHAR(20) NOT NULL CHECK (detector IN ("
      ),
      episodic_detector_cache = c(
        "  detector   TEXT NOT NULL CHECK (detector IN ('mem'))," = "  detector   VARCHAR(20) NOT NULL CHECK (detector IN ('mem')),"
      ),
      episodic_denominator = c(
        "  pathogen       TEXT NOT NULL," = "  pathogen       VARCHAR(191) NOT NULL,",
        "  sample_date    TEXT NOT NULL," = "  sample_date    VARCHAR(10) NOT NULL,",
        "  care_line      TEXT NOT NULL CHECK (care_line IN ('first', 'second', 'third', 'other', 'unknown'))," = "  care_line      VARCHAR(20) NOT NULL CHECK (care_line IN ('first', 'second', 'third', 'other', 'unknown')),",
        "  area_code      TEXT," = "  area_code      VARCHAR(191),"
      ),
      episodic_app_user = c(
        "username      TEXT NOT NULL UNIQUE," = "username      VARCHAR(191) NOT NULL UNIQUE,"
      ),
      episodic_cluster = c(
        "  origin                   TEXT NOT NULL DEFAULT 'detected' CHECK (origin IN ('detected', 'manual'))" = "  origin                   VARCHAR(20) NOT NULL DEFAULT 'detected' CHECK (origin IN ('detected', 'manual'))",
        "  scale                    TEXT NOT NULL DEFAULT 'outbreak' CHECK (scale IN ('outbreak', 'epidemic'))" = "  scale                    VARCHAR(20) NOT NULL DEFAULT 'outbreak' CHECK (scale IN ('outbreak', 'epidemic'))"
      ),
      episodic_report_subscription_event = c(
        "  created_at       TEXT NOT NULL," = "  created_at       VARCHAR(30) NOT NULL,"
      ),
      episodic_report_subscription_send = c(
        "  sent_at               TEXT NOT NULL," = "  sent_at               VARCHAR(30) NOT NULL,"
      ),
      episodic_app_login_failure = c(
        "  attempted_at TEXT NOT NULL," = "  attempted_at VARCHAR(30) NOT NULL,"
      ),
      episodic_app_resume_event = c(
        "  token_hash  TEXT NOT NULL CHECK (length(token_hash) = 64)," = "  token_hash  VARCHAR(64) NOT NULL CHECK (length(token_hash) = 64),"
      )
    )
    for (table in names(text_to_varchar)) {
      # (?s) makes "." span newlines - these blocks are multi-line.
      block_pattern <- paste0("(?s)CREATE TABLE ", table, " \\(.*?\\n\\);")
      block_span <- regexpr(block_pattern, schema_sql, perl = TRUE)
      block <- regmatches(schema_sql, block_span)
      rules <- text_to_varchar[[table]]
      for (pattern in names(rules)) {
        new_block <- sub(pattern, rules[[pattern]], block, fixed = TRUE)
        if (identical(new_block, block)) {
          stop(
            "episodic_db_schema_statements(): pattern not found in ",
            table,
            ": '",
            pattern,
            "'. inst/sql/schema.sql may have changed - ",
            "update the mariadb rewrite rules to match.",
            call. = FALSE
          )
        }
        block <- new_block
      }
      # regmatches<-() substitutes the matched span with `block` literally
      # (unlike sub()'s replacement string, it never interprets \1/\\-style
      # backreferences in it), which matters here since `block` is
      # arbitrary already-rewritten SQL text, not a hand-written pattern.
      regmatches(schema_sql, block_span) <- block
    }
  }

  if (dialect == "mariadb") {
    # Comments go first, then the foreign keys, because appending a
    # table-level clause means putting a comma on the line above and
    # several of those lines end in a `--` comment. A comma added after
    # one of those is a comma inside a comment, which the split below
    # strips along with the comment, leaving invalid SQL.
    schema_sql <- episodic_strip_sql_comments(schema_sql)
    schema_sql <- episodic_mariadb_table_level_foreign_keys(schema_sql)
  }

  episodic_split_sql_statements(schema_sql)
}

#' Turn inline column references into table-level FOREIGN KEY clauses
#'
#' Every foreign key in `inst/sql/schema.sql` is written the SQLite way,
#' inline on the column: `institution_id INTEGER REFERENCES
#' episodic_institution(institution_id)`. SQLite honours that. MariaDB
#' honours it too, and refuses the table outright when the referenced
#' table has not been declared yet. **MySQL parses it and throws it
#' away.** That is documented MySQL behaviour for inline column-level
#' references, measured on MySQL 8.4, and its consequence here is a
#' MySQL instance with all twenty-four tables, not one foreign key, and
#' orphan rows accepted without complaint.
#'
#' So for this dialect the references are rewritten into the table-level
#' form, which both servers honour. Derived from the schema rather than
#' listed beside it: a hand-kept list is a second place for a foreign key
#' to be forgotten, and forgetting one here is silent on MySQL. A
#' reference added to `schema.sql` tomorrow is converted tomorrow,
#' without anyone remembering to.
#'
#' @param schema_sql The whole schema, comments already stripped.
#' @return The same SQL with every inline reference moved to a
#'   table-level clause.
#' @keywords internal
#' @noRd
episodic_mariadb_table_level_foreign_keys <- function(schema_sql) {
  spans <- gregexpr(
    "(?s)CREATE TABLE [A-Za-z_][A-Za-z0-9_]* *\\(.*?\\n\\);",
    schema_sql,
    perl = TRUE
  )
  blocks <- regmatches(schema_sql, spans)[[1]]
  if (length(blocks) == 0) {
    stop(
      "episodic_db_schema_statements(): no CREATE TABLE block could be ",
      "found to rewrite foreign keys in. inst/sql/schema.sql may have ",
      "changed shape.",
      call. = FALSE
    )
  }
  regmatches(schema_sql, spans) <- list(
    vapply(blocks, episodic_mariadb_block_foreign_keys, character(1), USE.NAMES = FALSE)
  )
  schema_sql
}

#' One `CREATE TABLE` block, with its references moved to the end
#' @param block One complete `CREATE TABLE ... );` block.
#' @return The rewritten block, or `block` unchanged when it declares no
#'   references.
#' @keywords internal
#' @noRd
episodic_mariadb_block_foreign_keys <- function(block) {
  lines <- strsplit(block, "\n", fixed = TRUE)[[1]]
  pattern <- paste0(
    "^(\\s+[A-Za-z_][A-Za-z0-9_]*\\s+.*?)",
    "\\s+REFERENCES\\s+([A-Za-z_][A-Za-z0-9_]*)",
    "\\s*\\(\\s*([A-Za-z_][A-Za-z0-9_]*)\\s*\\)(.*)$"
  )
  keys <- character(0)
  for (i in seq_along(lines)) {
    if (!grepl(pattern, lines[i], perl = TRUE)) {
      next
    }
    column <- sub(
      "^\\s+([A-Za-z_][A-Za-z0-9_]*).*$",
      "\\1",
      lines[i],
      perl = TRUE
    )
    keys <- c(keys, sprintf(
      "  FOREIGN KEY (%s) REFERENCES %s(%s)",
      column,
      sub(pattern, "\\2", lines[i], perl = TRUE),
      sub(pattern, "\\3", lines[i], perl = TRUE)
    ))
    lines[i] <- sub(pattern, "\\1\\4", lines[i], perl = TRUE)
  }
  if (length(keys) == 0) {
    return(block)
  }

  # The closing `);` is the last line; the element before it carries no
  # trailing comma, and now has to.
  closing <- length(lines)
  last_element <- max(which(
    nzchar(trimws(lines[seq_len(closing - 1)]))
  ))
  lines[last_element] <- paste0(sub("\\s+$", "", lines[last_element]), ",")
  # Every clause but the last one needs its own comma too.
  if (length(keys) > 1) {
    keys[-length(keys)] <- paste0(keys[-length(keys)], ",")
  }
  paste(
    c(lines[seq_len(last_element)], keys, lines[seq(last_element + 1, closing)]),
    collapse = "\n"
  )
}

#' Strip `--` line comments from a SQL file
#'
#' The same rule `episodic_split_sql_statements()` applies, pulled out so
#' it can be applied earlier as well. Idempotent.
#' @param sql A single string holding SQL.
#' @return The same SQL with line comments removed.
#' @keywords internal
#' @noRd
episodic_strip_sql_comments <- function(sql) {
  lines <- strsplit(sql, "\n", fixed = TRUE)[[1]]
  paste(sub("--.*$", "", lines), collapse = "\n")
}

#' Split a SQL file into individual statements
#'
#' `DBI::dbExecute()` on SQLite runs one statement at a time, so a schema
#' file with several `CREATE TABLE` statements has to be split first. This
#' splits on semicolons that terminate a statement, while respecting `--`
#' line comments so a semicolon inside a comment is not mistaken for one.
#'
#' @param sql A single string holding the full contents of a `.sql` file.
#' @return A character vector of individual statements, comments and blank
#'   entries removed.
#' @keywords internal
#' @noRd
episodic_split_sql_statements <- function(sql) {
  lines <- strsplit(sql, "\n", fixed = TRUE)[[1]]
  lines <- sub("--.*$", "", lines)
  cleaned <- paste(lines, collapse = "\n")
  statements <- strsplit(cleaned, ";")[[1]]
  statements <- trimws(statements)
  statements[nzchar(statements)]
}
