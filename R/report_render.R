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

#' Render an Outbreak Report for Clinical Colleagues
#'
#' Produces a self-contained HTML outbreak report for one cluster - the
#' document you send to a treating physician, an infection prevention
#' nurse, or a clinical colleague (e.g., a clinical microbiologist) who has
#' neither an EpiSODIC account nor R installed. The report includes the
#' epidemic curve, trend chart, the narrative summary shown in the
#' dashboard, and (optionally) the case line list.
#'
#' Every render is kept, versioned, and logged to the database, including
#' exactly which cases it contained - so what was sent out on a given date
#' stays a fully recoverable record, even if the underlying data changes
#' later.
#'
#' By default the report uses EpiSODIC's own report template. If your
#' organisation needs its own layout or branding, set the
#' `EPISODIC_QUARTO_REPORT` environment variable to your own `.qmd` file;
#' the default `r doc_system_file("inst/report/episodic_default_report.qmd")`
#' is a good starting point to copy and adapt.
#'
#' The report is styled from the instance palette ([episodic_palette()]),
#' the same colours and font as the dashboard: its charts are drawn in it,
#' and an `episodic.scss` theme built from it is written beside the
#' template, which the shipped template names as its `theme`. A custom
#' template receives the palette as `palette` in its data and can name the
#' same theme file.
#'
#' Rendering requires [Quarto](https://quarto.org) to be installed
#' separately (both the `quarto` R package and the Quarto command-line
#' tool) - this function raises an informative error if it is not found.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param cluster_id The cluster to report on.
#' @param output_dir Directory the rendered HTML is written to. Created if
#'   it does not exist.
#' @param user_id The id of the user requesting the report, or `NA` for an
#'   automated (cron) render.
#' @param include_linelist If `TRUE` (default), the case line list is
#'   included in the report. Set to `FALSE` for a summary-only report, e.g.
#'   when sending outside your own organisation.
#' @param small_count_threshold Small counts in the geography/institution
#'   breakdown tables are suppressed (shown as `"<threshold"`) below this
#'   value, to avoid identifying individuals in a small population.
#'   Defaults to `config$report$small_count_threshold`.
#' @param episodic_config_path The config path.
#' @param lang Report language: `"en"`, `"ar"`, `"nl"`, `"fr"`, `"de"`,
#'   `"hi"`, `"zh"`, or `"es"`, or a regional variant of
#'   one (`"en-US"`, `"es-419"`). Defaults to the `EPISODIC_LANGUAGE`
#'   environment variable, falling back to `"en"` if that is unset.
#' @param qmd_path Path to the Quarto template to render. Defaults to the
#'   `EPISODIC_QUARTO_REPORT` environment variable, falling back to the
#'   shipped template if that is unset.
#' @return Invisibly, a list with `file_path` (where the HTML was written),
#'   `file_sha256`, `version_no`, and `report_id`.
#' @examples
#' \dontrun{
#' # needs both the quarto R package and the Quarto CLI installed, plus a
#' # database with at least one detected cluster - see episodic_demo() for
#' # a populated one, and the app's rail for a cluster_id to render
#' db_path <- episodic_demo(launch = FALSE)
#' con <- episodic_db_connect(db_path)
#' episodic_report_render(con, cluster_id = 1, output_dir = tempdir())
#' DBI::dbDisconnect(con)
#' }
#' @export
episodic_report_render <- function(con,
                                   cluster_id,
                                   output_dir,
                                   user_id = NA,
                                   include_linelist = TRUE,
                                   small_count_threshold = NULL,
                                   episodic_config_path = Sys.getenv("EPISODIC_CONFIG", unset = NA),
                                   lang = Sys.getenv("EPISODIC_LANGUAGE"),
                                   qmd_path = Sys.getenv("EPISODIC_QUARTO_REPORT", unset = NA)) {
  if (!episodic_quarto_available()) {
    # Classed, so that the app can say it in the session language.
    stop(errorCondition(
      paste0(
        "Rendering a report needs Quarto (https://quarto.org) and the ",
        "'quarto' R package, and at least one was not found. Install ",
        "Quarto, or RStudio or Positron, which both include it; if it is ",
        "installed somewhere unusual, set QUARTO_PATH to its full path."
      ),
      class = "episodic_error_no_quarto",
      call = NULL
    ))
  }

  config <- episodic_config_resolve(episodic_config_path)

  threshold <- small_count_threshold %||%
    config$report$small_count_threshold %||%
    5L

  obj <- episodic_cluster_object(con, cluster_id, lang = lang)
  epi_curve <- episodic_app_epi_curve(con, cluster_id)
  trend <- episodic_app_trend(con, obj$stream_id)
  linelist <- if (isTRUE(include_linelist)) {
    episodic_app_linelist(con, cluster_id)
  } else {
    NULL
  }
  timeline <- episodic_app_assessment_timeline(
    con,
    cluster_id,
    lang = lang,
    level = obj$level
  )
  similar <- episodic_app_similar_clusters(con, cluster_id, lang = lang)
  case_ids <- episodic_db_cluster_cases(con, cluster_id)$case_id

  if (!is.null(obj$concentration)) {
    obj$concentration$rows <- episodic_report_suppress_small_counts(
      obj$concentration$rows,
      "n",
      threshold
    )
  }

  qmd_path <- episodic_report_qmd_path(qmd_path)

  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  existing <- episodic_db_reports_for_cluster(con, cluster_id)
  # Claimed here, before the render, not derived from `existing` after
  # it: the render below is the slowest thing this package does, and a
  # second render of the same cluster starting inside that window used
  # to reach for the same number - see
  # `episodic_db_report_version_claim()`. The claim is a single insert
  # and returns immediately; no lock is held across the render.
  version_no <- episodic_db_report_version_claim(con, cluster_id)
  snapshot <- episodic_report_snapshot(obj)
  diff <- episodic_report_diff(existing, snapshot, case_ids)

  # Resolved here, by the process asking for the render, and handed to
  # the template - see `episodic_palette_use()`.
  palette <- episodic_palette()
  report_data <- list(
    obj = obj,
    epi_curve = epi_curve,
    trend = trend,
    linelist = linelist,
    timeline = timeline,
    similar = similar,
    diff = diff,
    small_count_threshold = threshold,
    rendered_at = episodic_now(),
    lang = lang,
    epidemic_levels = unlist(config$scale$epidemic_levels),
    palette = palette,
    package_version = as.character(utils::packageVersion("EpiSODIC"))
  )

  work_dir <- tempfile("episodic_report_")
  dir.create(work_dir)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)
  if (!file.copy(qmd_path, file.path(work_dir, "episodic_default_report.qmd"))) {
    stop(
      "The report template '",
      qmd_path,
      "' could not be copied into the working directory for rendering.",
      call. = FALSE
    )
  }
  data_path <- file.path(work_dir, "report_data.rds")
  saveRDS(report_data, data_path)
  # Beside the template whichever template it is: the shipped one names it
  # as its theme, and an operator's own can do the same.
  writeLines(
    episodic_report_scss(palette),
    file.path(work_dir, "episodic.scss"),
    useBytes = TRUE
  )

  tryCatch(
    {
      quarto::quarto_render(
        input = file.path(work_dir, "episodic_default_report.qmd"),
        execute_params = list(data_path = "report_data.rds"),
        metadata = episodic_report_quarto_metadata(
          lang,
          scale = episodic_scale_for_level(obj$level, config),
          shipped = identical(
            normalizePath(qmd_path, mustWork = FALSE),
            normalizePath(episodic_report_qmd_path(NA), mustWork = FALSE)
          )
        ),
        # quiet = FALSE (not TRUE): the quarto R package always captures the
        # CLI's stderr into the condition it raises on failure, but only
        # embeds it in the error *message* when the CLI itself was not told
        # to be quiet - with quiet = TRUE the caller only ever sees "rerun
        # with quiet = FALSE", never the actual underlying cause.
        output_file = "report.html",
        quiet = FALSE,
        as_job = FALSE
      )
    },
    error = function(e) {
      stop(
        "Quarto failed to render this report: ",
        rlang::cnd_message(e, inherit = TRUE),
        call. = FALSE
      )
    }
  )

  rendered_path <- file.path(work_dir, "report.html")
  if (!file.exists(rendered_path)) {
    stop(
      "Quarto did not produce the expected output file: ",
      rendered_path,
      call. = FALSE
    )
  }

  out_file <- file.path(
    output_dir,
    sprintf("outbreak-%d-v%d.html", cluster_id, version_no)
  )
  # file.copy() reports a failure by returning FALSE, not by raising:
  # unchecked, a report that never arrived in output_dir would go on to
  # be hashed and recorded as though it had.
  if (!file.copy(rendered_path, out_file, overwrite = TRUE)) {
    stop(
      "The rendered report could not be written to '",
      out_file,
      "'. Nothing was recorded for this render; version ",
      version_no,
      " of cluster ",
      cluster_id,
      " stays unused.",
      call. = FALSE
    )
  }

  file_sha256 <- digest::digest(out_file, algo = "sha256", file = TRUE)
  params_json <- as.character(jsonlite::toJSON(
    list(
      cluster_id = cluster_id,
      include_linelist = include_linelist,
      small_count_threshold = threshold,
      lang = lang,
      snapshot = snapshot,
      diff = diff
    ),
    auto_unbox = TRUE,
    null = "null",
    na = "null"
  ))
  case_ids_json <- as.character(jsonlite::toJSON(case_ids))

  report_id <- episodic_db_report_render_insert(
    con,
    cluster_id = cluster_id,
    user_id = user_id,
    file_path = out_file,
    file_sha256 = file_sha256,
    params_json = params_json,
    case_ids_json = case_ids_json,
    version_no = version_no
  )

  invisible(list(
    file_path = out_file,
    file_sha256 = file_sha256,
    version_no = version_no,
    report_id = report_id
  ))
}

#' The Quarto metadata that puts a report in the session language
#'
#' Quarto writes a few texts of its own into the page: the link that
#' skips to the content, the titles of callouts, and labels for screen
#' readers. It translates them only for a document that declares its
#' language, and not at all for Hindi and Arabic, so they are given here
#' from EpiSODIC's own translations, together with the language and, for
#' Arabic, the right-to-left direction. The title is the shipped
#' template's only: an operator's own template keeps its own.
#' @param lang Report language.
#' @param scale `"outbreak"` or `"epidemic"`, for the title.
#' @param shipped Whether the shipped template is rendered.
#' @return A list for [quarto::quarto_render()]'s `metadata`.
#' @keywords internal
#' @noRd
episodic_report_quarto_metadata <- function(lang, scale = "outbreak", shipped = TRUE) {
  tr <- function(key) episodic_tr(key, lang = lang)
  meta <- list(
    lang = episodic_lang(lang),
    language = list(
      "skip-to-content" = tr("report.quarto.skip_to_content"),
      "callout-note-title" = tr("report.quarto.note"),
      "callout-tip-title" = tr("report.quarto.tip"),
      "callout-important-title" = tr("report.quarto.important"),
      "scrollable-output-label" = tr("report.quarto.scrollable_output")
    )
  )
  if (episodic_lang_is_rtl(lang)) {
    meta$dir <- "rtl"
  }
  if (isTRUE(shipped)) {
    meta$title <- tr(if (identical(scale, "epidemic")) "report.document_title_epidemic" else "report.document_title")
  }
  meta
}

#' Whether report rendering is actually possible in this R session
#'
#' Both the `quarto` R package (Suggests) and the separate Quarto CLI
#' (https://quarto.org, not an R package at all) are required - the R
#' package is only a thin wrapper that shells out to the CLI binary, so
#' `requireNamespace("quarto")` alone is not sufficient.
#' [quarto::quarto_path()] looks only at `QUARTO_PATH` and the `PATH`. A
#' CLI that came with RStudio (Desktop or Server) or Positron is on
#' neither outside an R session those started, as under `Rscript`, a
#' service or Shiny Server, so `episodic_quarto_find()` looks there too
#' and, when it finds one, sets `QUARTO_PATH` for this R session, which
#' is where the quarto package looks first.
#' @return A single logical.
#' @keywords internal
#' @noRd
episodic_quarto_available <- function() {
  requireNamespace("quarto", quietly = TRUE) && !is.na(episodic_quarto_find())
}

#' Find the Quarto CLI, and make the quarto package use it
#'
#' `QUARTO_PATH` and the `PATH` first, as the quarto package itself
#' looks; then the places a Quarto installer, RStudio Desktop, RStudio
#' Server and Positron put the CLI, on Linux, macOS and Windows. A CLI
#' found in one of those places is written into `QUARTO_PATH` for this R
#' session (and the processes it starts later, such as background
#' workers), so that [quarto::quarto_render()] runs that same binary. A
#' `QUARTO_PATH` already set is never changed.
#' @return The CLI's path, or `NA_character_`.
#' @keywords internal
#' @noRd
episodic_quarto_find <- function() {
  set <- Sys.getenv("QUARTO_PATH", unset = "")
  if (nzchar(set)) {
    return(if (file.exists(set)) set else NA_character_)
  }
  on_path <- unname(Sys.which("quarto"))
  if (nzchar(on_path)) {
    return(on_path)
  }
  candidates <- episodic_quarto_candidates()
  found <- candidates[file.exists(candidates) & !dir.exists(candidates)]
  if (length(found) == 0) {
    return(NA_character_)
  }
  path <- normalizePath(found[[1]], winslash = "/", mustWork = FALSE)
  Sys.setenv(QUARTO_PATH = path)
  path
}

#' Where the Quarto CLI is installed when it is not on the PATH
#'
#' RStudio Desktop, RStudio Server and Positron each ship a Quarto CLI of
#' their own, so an instance that has any of them can render reports
#' without installing Quarto separately. Per operating system: a Quarto
#' installed on its own first (it is the one an administrator chose),
#' then the one inside RStudio Desktop, RStudio Server (Linux only, the
#' only system it exists for) and Positron, each for both a system-wide
#' and a per-user install. RStudio also names its own pandoc in
#' `RSTUDIO_PANDOC`, which sits inside its Quarto, wherever RStudio was
#' installed; that is tried first.
#' @param sysname The operating system, as `Sys.info()[["sysname"]]`.
#' @return A character vector of candidate paths, most likely first.
#' @keywords internal
#' @noRd
episodic_quarto_candidates <- function(sysname = Sys.info()[["sysname"]]) {
  env <- function(name) Sys.getenv(name, unset = "")
  home <- path.expand("~")
  exe <- if (identical(sysname, "Windows")) "quarto.exe" else "quarto"

  # <quarto>/bin/tools/<arch>/pandoc or <quarto>/bin/tools/pandoc
  pandoc <- env("RSTUDIO_PANDOC")
  from_rstudio <- if (nzchar(pandoc)) {
    file.path(c(dirname(dirname(pandoc)), dirname(dirname(dirname(pandoc)))), exe)
  }

  by_os <- switch(sysname,
    Windows = {
      roots <- unique(Filter(nzchar, c(
        env("ProgramFiles"), env("ProgramW6432"), env("ProgramFiles(x86)")
      )))
      user <- Filter(nzchar, file.path(env("LOCALAPPDATA"), "Programs"))
      c(
        file.path(c(roots, user), "Quarto", "bin", exe),
        file.path(c(roots, user), "RStudio", "resources", "app", "bin", "quarto", "bin", exe),
        file.path(c(roots, user), "RStudio", "bin", "quarto", "bin", exe),
        file.path(c(roots, user), "Positron", "resources", "app", "quarto", "bin", exe)
      )
    },
    Darwin = {
      apps <- c("/Applications", file.path(home, "Applications"))
      c(
        file.path(apps, "quarto", "bin", exe),
        "/opt/homebrew/bin/quarto",
        "/usr/local/bin/quarto",
        file.path(apps, "RStudio.app", "Contents", "Resources", "app", "quarto", "bin", exe),
        file.path(apps, "RStudio.app", "Contents", "Resources", "app", "bin", "quarto", "bin", exe),
        file.path(apps, "RStudio.app", "Contents", "MacOS", "quarto", "bin", exe),
        file.path(apps, "Positron.app", "Contents", "Resources", "app", "quarto", "bin", exe)
      )
    },
    # Linux and other Unix-likes
    c(
      "/opt/quarto/bin/quarto",
      "/usr/local/bin/quarto",
      "/usr/bin/quarto",
      file.path(home, "opt", "quarto", "bin", exe),
      "/usr/lib/rstudio/resources/app/bin/quarto/bin/quarto",
      "/usr/lib/rstudio/bin/quarto/bin/quarto",
      "/opt/rstudio/resources/app/bin/quarto/bin/quarto",
      "/usr/lib/rstudio-server/bin/quarto/bin/quarto",
      "/opt/rstudio-server/bin/quarto/bin/quarto",
      "/usr/share/positron/resources/app/quarto/bin/quarto",
      "/opt/positron/resources/app/quarto/bin/quarto"
    )
  )
  unique(c(from_rstudio, by_os))
}

#' Resolve the directory reports or config exports are written to
#'
#' `config$report$output_dir`, once set, always wins, and a value that
#' cannot be created is refused rather than silently falling back to
#' something else - a configured path pointing nowhere is an error, not
#' a fallback. Left unset, `db_path` is taken as a SQLite filesystem path
#' and `<subdir>` resolved next to it.
#'
#' That fallback only means something for SQLite. For a MariaDB/MySQL
#' DSN (`mysql://user:password@host:port/db`), `db_path` is not a
#' filesystem path at all, and taking its "parent directory" turns the
#' DSN's own text, credentials included, into a directory name on disk -
#' the database password ends up on the filesystem, in backups, in `ls`
#' output. So with no `report.output_dir` configured and a DSN for
#' `db_path`, this refuses outright rather than deriving anything from
#' it.
#'
#' The one place an output directory is resolved - the scheduled report
#' dispatcher, the dossier's on-demand render button and
#' [episodic_config_export()] all come through here, so they cannot
#' drift from each other or from this rule. Pure aside from the `dir.create()` needed to validate
#' a configured path; takes a config list and a path string, not a
#' connection, so it is unit-testable without a database.
#'
#' @param config The resolved configuration.
#' @param db_path Path to the EpiSODIC database, or a MariaDB/MySQL DSN.
#' @param subdir The subdirectory to resolve within the base directory,
#'   e.g. `"reports"` or `"config_exports"`.
#' @return The resolved directory path, as a single string.
#' @keywords internal
#' @noRd
episodic_report_output_dir <- function(config, db_path, subdir) {
  configured <- config$report$output_dir
  if (!is.null(configured) && !is.na(configured) && nzchar(configured)) {
    output_dir <- file.path(configured, subdir)
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
    if (!dir.exists(output_dir)) {
      stop(
        "'report.output_dir' is set to '", configured, "', but '",
        output_dir, "' could not be created. Point it at a directory ",
        "that exists, or whose parent is writable.",
        call. = FALSE
      )
    }
    return(output_dir)
  }

  if (episodic_db_dialect(db_path) != "sqlite") {
    stop(
      "The database is a MariaDB/MySQL DSN, and 'report.output_dir' is ",
      "not configured, so there is no filesystem path to derive one ",
      "from. Deriving it from the DSN would put the database password ",
      "into a directory name on disk, so this refuses instead - set ",
      "'report.output_dir' in the instance configuration.",
      call. = FALSE
    )
  }

  file.path(dirname(db_path), subdir)
}

#' A report's Bootstrap theme, from the instance palette
#'
#' Written beside the template as `episodic.scss` for every render, and
#' named by the shipped template as `theme: [default, episodic.scss]`, so
#' the report's text, headings, links, tables and callouts are in the same
#' colours and font as the dashboard that asked for it. Bootstrap's own
#' variables rather than rules of our own, so every component Bootstrap
#' draws follows them without being listed here.
#'
#' Every value has already been validated by
#' `episodic_palette_config_resolve()`: a colour is a hex colour and the
#' font stack carries nothing that could end a Sass declaration.
#'
#' @param palette A palette, as returned by `episodic_palette()`.
#' @return A single string: a Quarto theme file.
#' @keywords internal
#' @noRd
episodic_report_scss <- function(palette) {
  vars <- c(
    `font-family-sans-serif` = palette$font,
    `font-size-root` = palette$font_size_base,
    `body-color` = palette$ink,
    `body-bg` = palette$surface,
    `primary` = palette$primary,
    `secondary` = palette$quinary,
    `success` = palette$success,
    `info` = palette$primary_soft,
    `warning` = palette$warning,
    `danger` = palette$danger,
    `light` = palette$bg,
    `dark` = palette$primary,
    `border-color` = palette$border,
    `table-border-color` = palette$border,
    `link-color` = palette$primary_text,
    `headings-color` = palette$primary_text,
    `text-muted` = palette$muted,
    `callout-color-note` = palette$primary,
    `callout-color-tip` = palette$success,
    `callout-color-caution` = palette$warning,
    `callout-color-warning` = palette$warning,
    `callout-color-important` = palette$danger
  )
  paste0(
    "/*-- scss:defaults --*/\n",
    paste0("$", names(vars), ": ", vars, ";", collapse = "\n"),
    "\n\n/*-- scss:rules --*/\n"
  )
}

#' Resolve the Quarto report template to use
#'
#' An operator's own template, if `EPISODIC_QUARTO_REPORT` (or the
#' explicit `qmd_path` argument) names a file that actually exists;
#' otherwise the shipped `inst/report/episodic_default_report.qmd` default -
#' matching the shape `EPISODIC_CONFIG`/`EPISODIC_GEO_DATA`/... already
#' establish.
#' @param qmd_path A path, or `NA`.
#' @return A path to an existing `.qmd` file.
#' @keywords internal
#' @noRd
episodic_report_qmd_path <- function(qmd_path = Sys.getenv("EPISODIC_QUARTO_REPORT", unset = NA)) {
  if (!is.na(qmd_path) && nzchar(qmd_path)) {
    # Set but missing is a configuration error, not a fallback. Silently
    # rendering the shipped template instead sends an organisation's
    # outbreak reports out under EpiSODIC's own layout and branding
    # rather than theirs, which is exactly the kind of thing nobody
    # notices until the report has already left the building.
    if (!file.exists(qmd_path)) {
      stop(
        "EPISODIC_QUARTO_REPORT points at '",
        qmd_path,
        "', but no file exists there. Correct the path, or unset it to ",
        "render the shipped report template.",
        call. = FALSE
      )
    }
    return(qmd_path)
  }
  default_path <- system.file(
    "report",
    "episodic_default_report.qmd",
    package = "EpiSODIC"
  )
  if (identical(default_path, "")) {
    default_path <- file.path("inst", "report", "episodic_default_report.qmd")
  }
  default_path
}

#' Suppress small counts in a breakdown table
#'
#' Standard disclosure control for a report that may leave the department
#' : a cell with `0 < n < threshold` is replaced
#' with `"<threshold"` rather than the exact count, since a single-digit
#' count at a named place can be personally identifying in a small
#' population. Zero is left as `0` (absence is not disclosive) and `NA`
#' passes through unchanged.
#'
#' @param df A data frame with a count column.
#' @param count_col The name of the count column.
#' @param threshold Counts below this are suppressed. `NULL` or `<= 1`
#'   disables suppression (returns `df` unchanged).
#' @return `df`, with `count_col` coerced to character where suppression
#'   applied.
#' @keywords internal
#' @noRd
episodic_report_suppress_small_counts <- function(df, count_col, threshold) {
  if (is.null(df) || nrow(df) == 0 || is.null(threshold) || threshold <= 1) {
    return(df)
  }
  n <- df[[count_col]]
  small <- !is.na(n) & n > 0 & n < threshold
  out <- as.character(n)
  out[small] <- paste0("<", threshold)
  df[[count_col]] <- out
  df
}

#' The most recent render among a cluster's report rows
#'
#' `which.max()` on `version_no` alone returns the *first* row holding
#' the highest value, which is only unambiguous while no two renders of
#' one cluster share a version number. The schema keeps them from doing
#' so (see `episodic_db_report_version_claim()` and the unique index
#' behind it); should a table written by hand hold a tie all the same,
#' "the previous report" is not left to decide itself by row order: the
#' later row - the higher `report_id` - is the one that was rendered
#' last.
#'
#' @param existing A cluster's `episodic_report_render` rows, as
#'   returned by `episodic_db_reports_for_cluster()`.
#' @return A single-row data frame, or `NULL` when there are no rows.
#' @keywords internal
#' @noRd
episodic_report_latest_render <- function(existing) {
  if (is.null(existing) || nrow(existing) == 0) {
    return(NULL)
  }
  absent <- setdiff(c("version_no", "report_id"), names(existing))
  if (length(absent) > 0) {
    stop(
      "Report rows without ",
      paste0("`", absent, "`", collapse = " and "),
      " cannot be ordered; pass the rows episodic_db_reports_for_cluster() ",
      "returns.",
      call. = FALSE
    )
  }
  ordered <- existing[
    order(existing$version_no, existing$report_id), ,
    drop = FALSE
  ]
  ordered[nrow(ordered), ]
}

#' Build the comparable "snapshot" of one report render
#'
#' Stored alongside every render's other parameters (inside `params`, as
#' `episodic_db_reports_for_cluster()` already returns it - no schema
#' change needed) so the *next* render of the same cluster can compute
#' what changed since this one, without re-deriving anything from case
#' data that may since have moved on (dedup, corrections). Deliberately
#' just the handful of headline numbers a reader compares report to
#' report - not a copy of `obj` itself, which carries far more than a
#' diff needs.
#' @param obj A cluster object, as returned by `episodic_cluster_object()`.
#' @return A list of scalars, JSON-serialisable.
#' @keywords internal
#' @noRd
episodic_report_snapshot <- function(obj) {
  list(
    n_cases = obj$n_cases,
    expected = obj$expected,
    ratio = obj$ratio,
    priority_score = obj$priority_score,
    last_day = obj$last_day
  )
}

#' What changed since the previous rendered version of this report
#'
#' `NULL` when there is no previous version, or when the previous
#' version predates this feature and therefore carries no `snapshot` in
#' its stored `params` - in both cases the report simply omits the
#' "changes since the previous report" section rather than showing a
#' diff against nothing.
#' @param existing The cluster's existing `episodic_report_render` rows,
#'   as returned by `episodic_db_reports_for_cluster()` (zero rows for
#'   the first-ever render).
#' @param snapshot This render's own snapshot, from
#'   `episodic_report_snapshot()`.
#' @param case_ids This render's case ids, for an exact new-case count
#'   even when a late-arriving result backdates into the earlier period.
#' @return A list with `previous_version_no`, `previous_rendered_at`,
#'   `n_new_cases`, `n_cases_delta`, `priority_score_delta`,
#'   `ratio_delta`, and `period_extended` (logical) - or `NULL`.
#' @keywords internal
#' @noRd
episodic_report_diff <- function(existing, snapshot, case_ids) {
  if (nrow(existing) == 0) {
    return(NULL)
  }
  previous_row <- episodic_report_latest_render(existing)
  previous_params <- tryCatch(
    jsonlite::fromJSON(previous_row$params),
    error = function(e) NULL
  )
  previous_snapshot <- previous_params$snapshot
  if (is.null(previous_snapshot)) {
    return(NULL)
  }
  previous_case_ids <- tryCatch(
    jsonlite::fromJSON(previous_row$case_ids),
    error = function(e) integer(0)
  )
  previous_ratio <- previous_snapshot$ratio %||% NA_real_

  list(
    previous_version_no = previous_row$version_no,
    previous_rendered_at = previous_row$rendered_at,
    n_new_cases = length(setdiff(case_ids, previous_case_ids)),
    n_cases_delta = snapshot$n_cases - previous_snapshot$n_cases,
    priority_score_delta = snapshot$priority_score - previous_snapshot$priority_score,
    ratio_delta = if (is.na(snapshot$ratio) || is.na(previous_ratio)) {
      NA_real_
    } else {
      snapshot$ratio - previous_ratio
    },
    period_extended = !identical(snapshot$last_day, previous_snapshot$last_day) &&
      as.Date(snapshot$last_day) > as.Date(previous_snapshot$last_day)
  )
}
