# Times what the dashboard computes in R for its main actions, on a
# benchmark database from build_db.R, without a browser: the rail's data
# and HTML, and for a sample of outbreaks the model and the main pane.
# time_browser.py measures the whole round trip, charts included.
#
# Usage: Rscript data-raw/app_benchmark/time_server.R <target> [n_clusters]

args <- commandArgs(trailingOnly = TRUE)
target <- args[[1]]
if (identical(target, "bench")) target <- Sys.getenv("EPISODIC_BENCH_MARIADB_DSN")
n_clusters <- if (length(args) >= 2) as.integer(args[[2]]) else 10L
pkgload::load_all(quiet = TRUE)
env <- readLines(file.path(Sys.getenv("EPISODIC_BENCH_DIR", unset = "~/EpiSODIC-bench"), "bench.env"))
do.call(Sys.setenv, as.list(stats::setNames(sub("^[^=]*=", "", env), sub("=.*$", "", env))))

con <- episodic_db_connect(target)
on.exit(DBI::dbDisconnect(con))
lang <- "en"
ms <- function(expr) {
  t <- system.time(force(expr))[["elapsed"]]
  round(1000 * t)
}

counts <- episodic_db_get_query(con, "SELECT
  (SELECT COUNT(*) FROM episodic_case) AS cases,
  (SELECT COUNT(*) FROM episodic_stream) AS streams,
  (SELECT COUNT(*) FROM episodic_cluster) AS clusters")
print(counts)

open <- NULL
rail_data <- ms(open <- episodic_app_open_clusters(con, lang = lang))
rail_html <- ms(html <- episodic_ui_ov_rail(episodic_ov_rail_data(con, open), lang = lang))
cat(sprintf("open outbreaks: %d\nrail data: %d ms\nrail HTML: %d ms (%s kB)\n",
  nrow(open), rail_data, rail_html,
  round(nchar(as.character(html)) / 1024)))

ids <- utils::head(open$cluster_id, n_clusters)
rows <- lapply(ids, function(id) {
  m <- NULL
  t_model <- ms(m <- episodic_ov_model(con, id, open = open, lang = lang))
  t_main <- ms(episodic_ui_ov_main(m, lang = lang))
  data.frame(cluster_id = id, cases = nrow(m$cases) %||% NA, model_ms = t_model, main_ms = t_main)
})
res <- do.call(rbind, rows)
print(res, row.names = FALSE)
cat(sprintf("median per outbreak switch (R, before charts): %d ms\n",
  as.integer(stats::median(res$model_ms + res$main_ms))))
