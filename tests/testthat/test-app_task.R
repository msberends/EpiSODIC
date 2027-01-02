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

test_that("without workers, a task runs in the session and hands back its result", {
  skip_if(episodic_app_workers_running())
  got <- NULL
  start <- episodic_app_task("episodic_format_number", function(result) got <<- result)
  start(list(x = 1234.5, lang = "en"))
  expect_true(got$ok)
  expect_equal(got$value, episodic_format_number(1234.5, lang = "en"))
})

test_that("a task that fails hands back its message instead of an error", {
  skip_if(episodic_app_workers_running())
  got <- NULL
  start <- episodic_app_task("episodic_app_task_report", function(result) got <<- result)
  start(list(db_path = tempfile(fileext = ".sqlite"), cluster_id = 1L, output_dir = tempdir(), user_id = 1L, lang = "en"))
  expect_false(got$ok)
  expect_match(got$message, "No database file found", fixed = TRUE)
})

test_that("no workers are started when none are asked for", {
  expect_false(episodic_app_workers_start(0L))
  expect_false(episodic_app_workers_start(NA))
})

test_that("workers that cannot be started leave the dashboard to run tasks itself", {
  skip_if_not_installed("mirai")
  skip_if(episodic_app_workers_running())
  testthat::local_mocked_bindings(
    daemons = function(n, ...) if (identical(n, 0L)) invisible(0L) else stop("16 | Permission denied"),
    .package = "mirai"
  )
  expect_warning(started <- episodic_app_workers_start(2L), "Permission denied")
  expect_false(started)
  expect_false(episodic_app_workers_running())
})

test_that("with workers, a task runs in a worker process and reaches the session", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(episodic_app_workers_running())
  expect_true(episodic_app_workers_start(1L))
  withr::defer(episodic_app_workers_stop())
  expect_true(episodic_app_workers_running())
  got <- NULL
  shiny::testServer(
    function(input, output, session) {
      start <- episodic_app_task("Sys.getpid", function(result) got <<- result)
      shiny::observeEvent(input$go, start(list()))
    },
    {
      session$setInputs(go = 1)
      for (i in 1:600) {
        if (!is.null(got)) break
        later::run_now(0.1)
        session$flushReact()
      }
    }
  )
  expect_true(got$ok)
  expect_false(identical(got$value, Sys.getpid()))
})
