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

#' Authentication server logic
#'
#' Wires the login modal, the forced first-login password change, and
#' sign-out. Returns the session's `current_user` reactive so the rest of
#' the server can read it (`NULL` for an anonymous viewer).
#'
#' @param input,output,session The Shiny server function's own arguments.
#' @param con A [DBI::DBIConnection-class].
#' @param lang Session language.
#' @param require_login Whether this instance closes the app to anonymous
#'   visitors (`episodic_app_require_login()`). When it does, the sign-in
#'   prompt is raised on connect and again on sign-out, and cannot be
#'   dismissed - there is nothing behind it to go back to.
#' @param resume_minutes From `episodic_auth_resume_minutes()`: how long
#'   after its connection drops a sign-in carries over to the reconnected
#'   page, or `NULL` for never.
#' @return A `shiny::reactiveVal` holding the signed-in user's account row,
#'   or `NULL`.
#' @keywords internal
#' @noRd
episodic_app_server_auth <- function(input,
                                     output,
                                     session,
                                     con,
                                     lang = Sys.getenv("EPISODIC_LANGUAGE"),
                                     require_login = FALSE,
                                     resume_minutes = NULL) {
  current_user <- shiny::reactiveVal(NULL)
  # The hash of the token this session's sign-in can be resumed with,
  # recorded as 'seen' when the session ends: the window a reconnected
  # page has runs from when its connection dropped.
  resume_hash <- NULL
  resume_hold <- function(user) {
    if (is.null(resume_minutes)) {
      return(invisible(NULL))
    }
    token <- episodic_auth_resume_issue(con, user$user_id)
    resume_hash <<- episodic_auth_resume_hash(token)
    session$sendCustomMessage("episodic_resume", list(token = token))
  }
  resume_drop <- function(user) {
    if (!is.null(resume_hash) && !is.null(user)) {
      episodic_auth_resume_record(con, resume_hash, user$user_id, "revoked")
    }
    resume_hash <<- NULL
    session$sendCustomMessage("episodic_resume", list(token = NULL))
  }
  session$onSessionEnded(function() {
    user <- shiny::isolate(current_user())
    if (!is.null(resume_hash) && !is.null(user) && DBI::dbIsValid(con)) {
      try(episodic_auth_resume_record(con, resume_hash, user$user_id, "seen"), silent = TRUE)
    }
  })
  # Offered by a page that reconnected after its connection dropped.
  shiny::observeEvent(input$auth_resume_token, {
    if (!is.null(current_user())) {
      return(invisible(NULL))
    }
    user <- episodic_auth_resume(con, input$auth_resume_token, resume_minutes)
    if (is.null(user)) {
      session$sendCustomMessage("episodic_resume", list(token = NULL))
      return(invisible(NULL))
    }
    resume_hash <<- episodic_auth_resume_hash(input$auth_resume_token)
    current_user(user)
    shiny::removeModal()
  })
  prompt <- function(error = FALSE) {
    shiny::showModal(episodic_ui_login_modal(
      error = error,
      dismissible = !isTRUE(require_login),
      lang = lang
    ))
  }

  # Raised without being asked for, on an instance that requires a
  # sign-in: the alternative is a reader looking at a locked screen and
  # having to find the way in themselves.
  if (isTRUE(require_login)) {
    session$onFlushed(function() prompt(), once = TRUE)
  }

  shiny::observeEvent(input$auth_show_login, prompt())

  shiny::observeEvent(input$auth_cancel_login, shiny::removeModal())

  shiny::observeEvent(input$auth_login_submit, {
    username <- input$auth_username_val %||% ""
    password <- input$auth_password_val %||% ""
    result <- episodic_auth_login(con, username, password)
    if (!isTRUE(result$ok)) {
      prompt(error = TRUE)
      return(invisible(NULL))
    }
    current_user(result$user)
    if (isTRUE(result$must_change)) {
      shiny::showModal(episodic_ui_must_change_modal(lang = lang))
    } else {
      resume_hold(result$user)
      shiny::removeModal()
    }
  })

  shiny::observeEvent(input$auth_signout, {
    resume_drop(current_user())
    current_user(NULL)
    # Signing out of a login-required instance lands back where an
    # anonymous session starts, prompt and all, rather than on a locked
    # screen with no way forward.
    if (isTRUE(require_login)) {
      prompt()
    }
  })

  shiny::observeEvent(input$auth_change_password_submit, {
    new_pw <- input$auth_new_password_val %||% ""
    confirm_pw <- input$auth_confirm_password_val %||% ""
    user <- current_user()
    shiny::req(user)

    if (nchar(new_pw) < 8) {
      shiny::showModal(episodic_ui_must_change_modal(
        error = episodic_tr("auth.password_too_short", lang = lang),
        lang = lang
      ))
      return(invisible(NULL))
    }
    if (!identical(new_pw, confirm_pw)) {
      shiny::showModal(episodic_ui_must_change_modal(
        error = episodic_tr("auth.password_mismatch", lang = lang),
        lang = lang
      ))
      return(invisible(NULL))
    }

    episodic_auth_change_password(con, user$user_id, new_pw)
    resume_hold(user)
    shiny::removeModal()
  })

  current_user
}
