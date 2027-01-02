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
# Background tasks for the dashboard: work that takes seconds (rendering a
# report, running a plugin) goes to a worker process, so the one R
# process that serves every session keeps answering the others meanwhile.
# Workers come from mirai, a suggested package; without it, or without
# workers started, a task runs in the session's own process as before.

# The compute profile the dashboard's workers run under, apart from any
# daemons the user has set up for their own work.
episodic_app_task_profile <- "episodic"

#' Start the dashboard's worker processes
#'
#' Called by [episodic_app()] before the app starts. Each worker loads
#' EpiSODIC once, from the same library paths as this process, or from
#' the source directory when EpiSODIC was loaded with `pkgload`.
#'
#' Workers that cannot be started (a system that refuses mirai's sockets
#' or processes) leave the dashboard to run every task in its own
#' process, with a warning, rather than keep it from opening.
#'
#' @param workers Number of worker processes; `0` starts none.
#' @return `TRUE` when workers were started, invisibly; `FALSE` when
#'   `workers` is `0`, mirai is not installed, or the workers could not
#'   be started.
#' @keywords internal
#' @noRd
episodic_app_workers_start <- function(workers = 2L) {
  workers <- as.integer(workers)
  if (is.na(workers) || workers < 1L || !requireNamespace("mirai", quietly = TRUE)) {
    return(invisible(FALSE))
  }
  started <- tryCatch(
    {
      mirai::daemons(workers, .compute = episodic_app_task_profile)
      # Loaded in the background now, so the first report is not the one
      # that waits for it.
      episodic_task_load <- episodic_app_task_loader()
      libs <- .libPaths()
      source <- episodic_app_task_source()
      mirai::everywhere(
        episodic_task_load(libs, source),
        episodic_task_load = episodic_task_load,
        libs = libs,
        source = source,
        .compute = episodic_app_task_profile
      )
      TRUE
    },
    error = function(e) {
      try(mirai::daemons(0L, .compute = episodic_app_task_profile), silent = TRUE)
      warning(
        "The dashboard's worker processes could not be started (", conditionMessage(e), "); ",
        "reports and plugins run in the dashboard's own process instead.",
        call. = FALSE,
        immediate. = TRUE
      )
      FALSE
    }
  )
  invisible(started)
}

#' Stop the dashboard's worker processes
#' @keywords internal
#' @noRd
episodic_app_workers_stop <- function() {
  if (episodic_app_workers_running()) {
    mirai::daemons(0L, .compute = episodic_app_task_profile)
  }
  invisible(NULL)
}

#' Whether the dashboard's workers are running
#' @keywords internal
#' @noRd
episodic_app_workers_running <- function() {
  requireNamespace("mirai", quietly = TRUE) &&
    isTRUE(mirai::daemons_set(.compute = episodic_app_task_profile))
}

#' The source directory of EpiSODIC when it was loaded with pkgload
#' @keywords internal
#' @noRd
episodic_app_task_source <- function() {
  if (requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("EpiSODIC")) {
    getNamespaceInfo("EpiSODIC", "path")
  } else {
    NULL
  }
}

#' The function a worker loads EpiSODIC with
#'
#' Sent to the worker as a function of its own, without this package's
#' namespace around it, since the worker has not loaded EpiSODIC yet.
#' @keywords internal
#' @noRd
episodic_app_task_loader <- function() {
  loader <- function(libs, source) {
    if (!"EpiSODIC" %in% loadedNamespaces()) {
      .libPaths(libs)
      if (is.null(source)) {
        loadNamespace("EpiSODIC")
      } else {
        pkgload::load_all(source, quiet = TRUE, export_all = FALSE)
      }
    }
    invisible(TRUE)
  }
  environment(loader) <- globalenv()
  loader
}

#' A background task in a dashboard session
#'
#' `work` names a function in EpiSODIC's namespace, called with `args`;
#' it opens its own database connection, since a connection cannot cross
#' to another process. When it finishes, `done` is called in the session
#' with `list(ok = TRUE, value = )`, or `list(ok = FALSE, message = )` if
#' it failed. The settings from `EPISODIC_*` environment variables are
#' carried to the worker as they are in this process.
#'
#' @param work Name of the function to run.
#' @param done A function of one result, called in the session.
#' @return A function that starts the task, taking `args`, a named list.
#' @keywords internal
#' @noRd
episodic_app_task <- function(work, done) {
  if (!episodic_app_workers_running()) {
    return(function(args) {
      done(episodic_app_task_call(work, args))
    })
  }
  task <- shiny::ExtendedTask$new(function(args) {
    env <- Sys.getenv()
    load <- episodic_app_task_loader()
    libs <- .libPaths()
    source <- episodic_app_task_source()
    mirai::mirai(
      {
        if (length(env) > 0L) do.call(Sys.setenv, as.list(env))
        load(libs, source)
        get("episodic_app_task_call", envir = asNamespace("EpiSODIC"))(work, args)
      },
      load = load,
      libs = libs,
      source = source,
      env = env[grepl("^EPISODIC_", names(env))],
      work = work,
      args = args,
      .compute = episodic_app_task_profile
    )
  })
  shiny::observe({
    status <- task$status()
    if (status %in% c("success", "error")) {
      result <- tryCatch(
        task$result(),
        error = function(e) list(ok = FALSE, message = rlang::cnd_message(e, inherit = TRUE))
      )
      shiny::isolate(done(result))
    }
  })
  function(args) task$invoke(args)
}

#' Run a task's function and catch its error
#' @keywords internal
#' @noRd
episodic_app_task_call <- function(work, args) {
  fn <- get(work, envir = asNamespace("EpiSODIC"), mode = "function")
  tryCatch(
    list(ok = TRUE, value = do.call(fn, args)),
    # The class too, so that a caller can put a known error in the
    # session language rather than show the package's English message.
    error = function(e) list(ok = FALSE, message = rlang::cnd_message(e, inherit = TRUE), class = class(e))
  )
}

#' Render an outbreak report, in a task, on a connection of its own
#' @keywords internal
#' @noRd
episodic_app_task_report <- function(db_path, cluster_id, output_dir, user_id, lang) {
  con <- episodic_db_connect(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  episodic_report_render(
    con,
    cluster_id = cluster_id,
    output_dir = output_dir,
    user_id = user_id,
    lang = lang
  )
}

#' Run a plugin from its dashboard button, in a task, on a connection of
#' its own
#' @keywords internal
#' @noRd
episodic_app_task_plugin <- function(db_path, plugin, context, config, lang, user_id) {
  con <- episodic_db_connect(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  episodic_plugin_invoke(con, plugin, context, "dashboard", config, lang = lang, user_id = user_id)
}

