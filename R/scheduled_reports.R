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

#' The email channels a scheduled report can be sent through
#'
#' Deliberately a subset of `notifications.channels`: ntfy, Teams and
#' Slack take a topic/webhook, not a list of colleagues' addresses, so
#' they are not offered here regardless of whether they are enabled.
#' @keywords internal
#' @noRd
episodic_report_subscription_email_channels <- c("smtp", "sendmail", "microsoft365")

#' Which configured channels a new schedule may be pointed at
#' @param config The resolved configuration (including `notifications`).
#' @return A character vector of enabled, email-capable channel names -
#'   possibly empty, if none are configured.
#' @keywords internal
#' @noRd
episodic_report_subscription_available_channels <- function(config) {
  channels <- config$notifications$channels
  if (is.null(channels)) {
    return(character(0))
  }
  Filter(
    function(name) isTRUE(channels[[name]]$enabled),
    episodic_report_subscription_email_channels
  )
}

#' Whether a cluster's schedule should end after one final report
#'
#' A cluster a schedule points at always exists (the event carries a
#' foreign key to it), but it may since have closed, merged into another
#' cluster, or been suppressed behind one - each of those ends the
#' schedule, after one last report, rather than continuing to update
#' colleagues about a cluster that is no longer live. Pure and
#' side-effect-free, taking one already-fetched row rather than a
#' connection, so this is unit-testable without a database.
#' @param cluster_row One row from `episodic_db_clusters()`, with a
#'   `state` column attached (see `episodic_app_derive_states_batch()`).
#' @return A single logical.
#' @keywords internal
#' @noRd
episodic_scheduled_report_terminal <- function(cluster_row) {
  isTRUE(cluster_row$state[1] == "closed") ||
    !is.na(cluster_row$merged_into[1]) ||
    !is.na(cluster_row$suppressed_by[1])
}

#' Send every scheduled report that is due, after a cron run commits
#'
#' Called by [episodic_cron()] once the detection transaction has
#' committed and `episodic_notify()` has run, on the same "never block
#' the run" footing: one subscription's failure (a misconfigured
#' channel, an unreachable SMTP relay) is logged and skipped, never
#' allowed to stop another cluster's report from going out or to fail
#' the cron run itself. See [episodic_scheduled_reports] for the cadence
#' and closure rules this applies.
#'
#' A schedule on an epidemic waits while the dashboard shows none
#' (`episodic_single_institution()`), and goes on once it does.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param config The resolved configuration, with the same
#'   `notifications` overlay `episodic_notify()` was called with (so a
#'   Settings-screen channel change reaches this without a redeploy).
#' @param run_id The current run ID, recorded on every send it makes.
#' @param run_date The run date, for judging cadence.
#' @param db_path Path to the database (or MariaDB DSN) - passed to
#'   `episodic_report_output_dir()` to resolve the `reports/` directory
#'   renders are written to, exactly like the dossier's on-demand render
#'   button does.
#' @param episodic_config_path Passed through to
#'   [episodic_report_render()] unchanged.
#' @return Invisible `NULL`.
#' @keywords internal
#' @noRd
episodic_scheduled_reports_dispatch <- function(con,
                                                config,
                                                run_id,
                                                run_date,
                                                db_path,
                                                episodic_config_path) {
  events_all <- episodic_db_report_subscription_events_all(con)
  current <- episodic_report_subscription_current_all(events_all)
  if (length(current) == 0) {
    return(invisible(NULL))
  }

  sends_all <- episodic_db_report_subscription_sends_all(con)
  cluster_ids <- vapply(current, function(x) x$cluster_id, integer(1))

  clusters <- episodic_db_clusters(con, include_suppressed = TRUE)
  clusters <- clusters[clusters$cluster_id %in% cluster_ids, , drop = FALSE]
  streams <- episodic_db_streams(con, active_only = FALSE)
  clusters$pathogen <- streams$pathogen[match(clusters$stream_id, streams$stream_id)]
  clusters$level <- streams$level[match(clusters$stream_id, streams$stream_id)]
  clusters$state <- episodic_app_derive_states_batch(con, clusters)
  shown <- episodic_shown_clusters(clusters, config)$cluster_id
  waiting <- setdiff(clusters$cluster_id, shown)

  for (subscription in current) {
    if (subscription$cluster_id %in% waiting) {
      next
    }
    cluster_row <- clusters[clusters$cluster_id == subscription$cluster_id, ]
    terminal <- episodic_scheduled_report_terminal(cluster_row)

    already_finalised <- nrow(sends_all[
      sends_all$subscription_event_id == subscription$event_id &
        sends_all$final == 1, ,
      drop = FALSE
    ]) > 0

    if (terminal && already_finalised) {
      next
    }

    due <- if (terminal) {
      TRUE
    } else {
      episodic_report_subscription_due(subscription, sends_all, run_date)
    }
    if (!due) {
      next
    }

    tryCatch(
      episodic_scheduled_report_send_one(
        con,
        config,
        subscription,
        run_id = run_id,
        db_path = db_path,
        episodic_config_path = episodic_config_path,
        final = terminal,
        run_date = run_date
      ),
      error = function(e) {
        # episodic_scheduled_report_send_one() already catches and logs
        # every failure it can attribute to a specific step (rendering,
        # sending) as a 'failed' send row; this is the backstop for
        # anything that slipped past that - it must never propagate and
        # take the whole cron run down with it.
        episodic_trace(
          "Scheduled report dispatch for cluster ",
          subscription$cluster_id,
          " failed unexpectedly: ",
          conditionMessage(e),
          severity = "danger"
        )
      }
    )
  }

  invisible(NULL)
}

#' Render and send one scheduled report, logging the attempt either way
#' @keywords internal
#' @noRd
episodic_scheduled_report_send_one <- function(con,
                                               config,
                                               subscription,
                                               run_id,
                                               db_path,
                                               episodic_config_path,
                                               final,
                                               run_date = Sys.Date()) {
  lang <- episodic_lang()
  result <- tryCatch(
    {
      channel_name <- subscription$channel
      channel_cfg <- config$notifications$channels[[channel_name]]
      if (is.null(channel_cfg) || !isTRUE(channel_cfg$enabled)) {
        stop(
          "Notification channel '",
          channel_name,
          "' is no longer enabled - cannot deliver this scheduled report.",
          call. = FALSE
        )
      }

      rendered <- episodic_report_render(
        con,
        cluster_id = subscription$cluster_id,
        output_dir = episodic_report_output_dir(config, db_path, "reports"),
        user_id = NA,
        include_linelist = subscription$include_linelist,
        episodic_config_path = episodic_config_path,
        lang = lang
      )

      message <- episodic_scheduled_report_message(
        con,
        config,
        subscription,
        final = final,
        attachment_path = rendered$file_path,
        run_date = run_date,
        lang = lang
      )
      channel_override <- channel_cfg
      channel_override$to <- subscription$recipients

      channel_fn <- switch(channel_name,
        smtp = episodic_notify_smtp,
        sendmail = episodic_notify_sendmail,
        microsoft365 = episodic_notify_microsoft365
      )
      episodic_trace(
        "Sending scheduled report for cluster ",
        subscription$cluster_id,
        " via ",
        channel_name,
        " to ",
        length(subscription$recipients),
        " recipient(s)"
      )
      channel_fn(channel_override, message)
      list(status = "sent", report_id = rendered$report_id, error_text = NA)
    },
    error = function(e) {
      episodic_trace(
        "Scheduled report for cluster ",
        subscription$cluster_id,
        " failed: ",
        conditionMessage(e),
        severity = "danger"
      )
      list(status = "failed", report_id = NA, error_text = conditionMessage(e))
    }
  )

  episodic_db_report_subscription_send_insert(
    con,
    cluster_id = subscription$cluster_id,
    subscription_event_id = subscription$event_id,
    run_id = run_id,
    report_id = result$report_id,
    recipients_json = episodic_report_subscription_recipients_to_json(subscription$recipients),
    status = result$status,
    error_text = result$error_text,
    final = final
  )
  invisible(NULL)
}

#' Build the email a scheduled report is sent with
#'
#' The signal as its dossier describes it today, what changed since the
#' previous report (`episodic_report_diff()`), the attachment, and when
#' the next report follows: enough for a reader to tell at a glance
#' whether opening the attachment is urgent.
#'
#' The body is the operator's own template when
#' `EPISODIC_MAIL_TEMPLATE_REPORT` names one (`episodic_mail_body()`),
#' and the built-in one otherwise or when that template fails to render.
#' @param con A [DBI::DBIConnection-class].
#' @param config The resolved configuration: its `notifications` section
#'   gives the dashboard URL and the demography rule.
#' @param subscription One entry from
#'   `episodic_report_subscription_current_all()`.
#' @param final Whether this is the closure/suppression send that ends
#'   the schedule.
#' @param attachment_path Path to the rendered report HTML.
#' @param run_date The run date.
#' @param lang Language for the email text.
#' @return A list with `title`, `html`, `plain` and `attachment_path`:
#'   the shape every `episodic_notify_*()` channel function expects.
#' @keywords internal
#' @noRd
episodic_scheduled_report_message <- function(con,
                                              config,
                                              subscription,
                                              final,
                                              attachment_path,
                                              run_date = Sys.Date(),
                                              lang = episodic_lang()) {
  settings <- episodic_notify_settings(config$notifications)
  scale <- episodic_db_get_query(
    con,
    "SELECT scale FROM episodic_cluster WHERE cluster_id = ?",
    params = list(as.integer(subscription$cluster_id))
  )$scale
  epidemic <- identical(scale, "epidemic")
  item <- episodic_notify_signal_item(
    con,
    subscription$cluster_id,
    if (epidemic) "epidemic" else "outbreak",
    open = if (epidemic) NULL else episodic_app_open_clusters(con, lang = lang),
    open_epidemics = if (epidemic) episodic_app_open_epidemics(con, lang = lang),
    min_patients = settings$min_patients,
    dashboard_url = settings$dashboard_url,
    config = config,
    lang = lang
  )
  diff <- episodic_scheduled_report_latest_diff(con, subscription$cluster_id)
  built <- episodic_scheduled_report_build(
    item,
    diff = diff,
    final = final,
    interval_days = subscription$interval_days,
    attachment_name = basename(attachment_path),
    run_date = run_date,
    dashboard_url = settings$dashboard_url,
    min_patients = settings$min_patients,
    lang = lang
  )
  html <- built$html
  if (!is.na(episodic_mail_template_env("report"))) {
    html <- episodic_mail_body("report", episodic_mail_data_report(built))
  }
  list(
    title = built$title,
    html = html,
    plain = built$plain,
    attachment_path = attachment_path
  )
}

#' What changed since the previous report, as that render recorded it
#'
#' @param con A [DBI::DBIConnection-class].
#' @param cluster_id A single cluster id.
#' @return The `diff` list from the latest render's parameters, or `NULL`
#'   when there is no render, its parameters cannot be read, or it had
#'   nothing to compare against.
#' @keywords internal
#' @noRd
episodic_scheduled_report_latest_diff <- function(con, cluster_id) {
  reports_so_far <- episodic_db_reports_for_cluster(con, cluster_id)
  latest_report <- episodic_report_latest_render(reports_so_far)
  if (is.null(latest_report)) {
    return(NULL)
  }
  params <- tryCatch(
    jsonlite::fromJSON(latest_report$params),
    error = function(e) NULL
  )
  params$diff
}

#' The built-in email of a scheduled report
#'
#' No database access, so the same email can be built for a preview
#' (`episodic_mail_template_preview()`) as for a real send. Laid out with
#' `episodic_mail_kit()`, as the notification of new signals is.
#'
#' @param item The signal, from `episodic_notify_signal_item()`.
#' @param diff As from `episodic_scheduled_report_latest_diff()`, or
#'   `NULL` for a first report.
#' @param final Whether this send ends the schedule.
#' @param interval_days The schedule's interval.
#' @param attachment_name The attached file's name.
#' @param run_date The run date.
#' @param dashboard_url The checked dashboard URL, or `NULL`.
#' @param min_patients As for `episodic_notify_signals()`.
#' @param lang Language for the email text.
#' @param pal The palette.
#' @return A list of `title`, `plain` (Markdown), `html`, `html_content`,
#'   `blocks` (the rows of `html_content`: `header`, `heading`,
#'   `changes`, `signal`, `attachment`, `footer`), `preheader`, and the
#'   arguments it was built from.
#' @keywords internal
#' @noRd
episodic_scheduled_report_build <- function(item,
                                            diff,
                                            final,
                                            interval_days,
                                            attachment_name,
                                            run_date,
                                            dashboard_url = NULL,
                                            min_patients = episodic_notify_demography_default,
                                            lang = episodic_lang(),
                                            pal = episodic_palette()) {
  k <- episodic_mail_kit(pal, lang)
  esc <- episodic_html_escape
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  run_date <- as.Date(run_date)
  signal <- tr("notif.signals.signal", pathogen = item$short, place = item$place, ref = item$ref)
  title <- tr("scheduled_report.email_subject", signal = signal)
  schedule <- if (isTRUE(final)) {
    tr("scheduled_report.email_final")
  } else {
    tr(
      "scheduled_report.email_recurrence",
      interval = episodic_count_phrase(interval_days, tr("unit.day"), tr("unit.days"), lang = lang)
    )
  }
  changes <- episodic_scheduled_report_changes(diff, item, lang = lang)
  attached <- tr("scheduled_report.attached", file = attachment_name)
  footer <- episodic_notify_signals_footer(list(run_date = run_date, min_patients = min_patients, lang = lang))

  blocks <- list(
    header = k$header(tr("scheduled_report.header", date = episodic_format_date(run_date, lang = lang))),
    heading = k$heading(signal, schedule),
    changes = k$row(k$card(paste0(
      k$caption(tr("scheduled_report.since_title")),
      if (is.null(changes$figures)) {
        k$text(esc(changes$lines))
      } else {
        paste0(
          if (length(changes$sub) > 0) k$text(esc(changes$sub), colour = pal$muted),
          k$figures(changes$figures),
          paste(vapply(changes$lines, function(l) k$text(esc(l)), character(1)), collapse = "")
        )
      }
    ))),
    signal = k$row(k$signal_card(item, run_date)),
    attachment = k$row(k$card(paste0(
      k$caption(tr("scheduled_report.attached_title")),
      k$text(esc(attached)),
      k$button(tr("notif.signals.open_app"), dashboard_url, filled = FALSE)
    ))),
    footer = k$footer(footer)
  )
  preheader <- paste(c(changes$preheader, item$headline), collapse = " ")
  content <- paste0(k$preheader(preheader), k$frame_open, paste(unlist(blocks), collapse = ""), k$frame_close)

  md <- function(text) if (length(text) > 0) episodic_notify_inline(esc(text), "markdown")
  plain <- paste(c(
    paste0("## ", md(signal)),
    md(schedule),
    paste0("### ", md(tr("scheduled_report.since_title"))),
    if (is.null(changes$figures)) {
      md(changes$lines)
    } else {
      c(
        md(changes$sub),
        paste(vapply(changes$figures, function(f) paste0("**", md(f$cap), "** ", md(episodic_notify_figure_text(f))), character(1)), collapse = "  \n"),
        if (length(changes$lines) > 0) md(changes$lines)
      )
    },
    episodic_notify_signal_markdown(item, run_date, lang = lang),
    "---",
    md(attached),
    if (!is.null(dashboard_url)) paste0("[", md(tr("notif.signals.open_app")), "](", dashboard_url, ")"),
    md(footer)
  ), collapse = "\n\n")

  list(
    title = title,
    plain = plain,
    html = episodic_mail_document(content, title, lang = lang, pal = pal),
    html_content = content,
    blocks = blocks,
    preheader = preheader,
    item = item,
    diff = diff,
    final = isTRUE(final),
    interval_days = as.integer(interval_days),
    attachment_name = attachment_name,
    run_date = run_date,
    dashboard_url = dashboard_url,
    min_patients = min_patients,
    lang = lang,
    palette = pal
  )
}

#' What changed since the previous report, as figures and sentences
#'
#' @param diff As from `episodic_scheduled_report_latest_diff()`, or `NULL`.
#' @param item The signal.
#' @param lang Language.
#' @return A list of `figures` (`NULL` for a first report), `sub` (which
#'   report it is compared with), `lines` and `preheader`.
#' @keywords internal
#' @noRd
episodic_scheduled_report_changes <- function(diff, item, lang = episodic_lang()) {
  tr <- function(key, ...) episodic_tr(key, ..., lang = lang)
  if (is.null(diff) || is.null(diff$n_new_cases)) {
    first <- tr("scheduled_report.since_first")
    return(list(figures = NULL, sub = NULL, lines = first, preheader = NULL))
  }
  # A change shows its sign, so "no change" reads as 0 and not as a
  # value that went missing; one that was not measured is a dash.
  signed <- function(x, digits = 0) {
    if (is.null(x) || length(x) == 0 || is.na(x)) {
      return(tr("misc.dash"))
    }
    x <- round(x, digits)
    # The left-to-right mark keeps the sign before the number in a
    # right-to-left language too.
    paste0("\u200e", if (x > 0) "+" else if (x < 0) "\u2212" else "", episodic_format_number(abs(x), digits = digits, lang = lang))
  }
  n_new <- as.integer(diff$n_new_cases)
  figures <- list(
    list(
      cap = tr("scheduled_report.new_cases"),
      value = episodic_format_number(n_new, lang = lang),
      chip = NULL,
      sub = NULL
    ),
    list(cap = tr("scheduled_report.change_priority"), value = signed(diff$priority_score_delta)),
    list(cap = tr("scheduled_report.change_ratio"), value = signed(diff$ratio_delta, digits = 1))
  )
  sub <- if (!is.null(diff$previous_version_no) && !is.na(diff$previous_version_no)) {
    tr(
      "scheduled_report.since_previous",
      version = diff$previous_version_no,
      date = episodic_format_date(as.Date(substr(diff$previous_rendered_at %||% NA_character_, 1, 10)), lang = lang)
    )
  }
  lines <- if (isTRUE(diff$period_extended) && !is.null(item$last_day) && !is.na(item$last_day)) {
    tr("scheduled_report.period_extended", date = episodic_format_date(item$last_day, lang = lang))
  }
  list(
    figures = figures,
    sub = sub,
    lines = lines,
    preheader = paste0(figures[[1]]$cap, ": ", figures[[1]]$value, ".")
  )
}

#' A made-up scheduled report's email, for a template preview and tests
#'
#' @param lang Language.
#' @param model From `episodic_notify_signals_example()`.
#' @param final Whether the send ends the schedule.
#' @param diff What changed since the previous report.
#' @return As `episodic_scheduled_report_build()` returns.
#' @keywords internal
#' @noRd
episodic_scheduled_report_example <- function(lang = episodic_lang(),
                                              model = episodic_notify_signals_example(lang = lang),
                                              final = FALSE,
                                              diff = list(
                                                previous_version_no = 1L,
                                                previous_rendered_at = "2025-01-09 08:00:00",
                                                n_new_cases = 3L,
                                                n_cases_delta = 3L,
                                                priority_score_delta = 5,
                                                ratio_delta = 0.4,
                                                period_extended = TRUE
                                              )) {
  item <- model$outbreaks[[1]]
  episodic_scheduled_report_build(
    item,
    diff = diff,
    final = final,
    interval_days = 7L,
    attachment_name = paste0("outbreak-", item$id, "-v2.html"),
    run_date = model$run_date,
    dashboard_url = model$dashboard_url,
    min_patients = model$min_patients,
    lang = lang
  )
}
