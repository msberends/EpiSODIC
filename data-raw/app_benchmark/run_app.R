# Starts the dashboard on a benchmark database for time_browser.py.
# Usage, from the package root: Rscript data-raw/app_benchmark/run_app.R <db or "bench"> <port>
# With BENCH_RPROF set to a file, every session is profiled into it.

args <- commandArgs(trailingOnly = TRUE)
db <- args[[1]]; if (identical(db, "bench")) db <- Sys.getenv("EPISODIC_BENCH_MARIADB_DSN")
pkgload::load_all(quiet = TRUE)
env <- readLines(file.path(Sys.getenv("EPISODIC_BENCH_DIR", unset = "~/EpiSODIC-bench"), "bench.env"))
do.call(Sys.setenv, as.list(stats::setNames(sub("^[^=]*=", "", env), sub("=.*$", "", env))))
prof <- Sys.getenv("BENCH_RPROF")
if (nzchar(prof)) {
  shiny::addResourcePath("www", system.file("app", "www", package = "EpiSODIC"))
  inner <- episodic_app_server_factory(db, lang = "en")
  server <- function(input, output, session) {
    Rprof(prof, interval = 0.005, append = TRUE)
    session$onSessionEnded(function() Rprof(NULL))
    inner(input, output, session)
  }
  shiny::runApp(shiny::shinyApp(episodic_app_ui(lang = "en"), server),
    port = as.integer(args[[2]]), launch.browser = FALSE)
} else {
  episodic_run_app(db_path = db, lang = "en", port = as.integer(args[[2]]), launch.browser = FALSE)
}
