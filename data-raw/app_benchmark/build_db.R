# Builds a benchmark database for measuring the dashboard at the volume
# of a large regional laboratory: 100,000 positives a year by default,
# over five years, from episodic_simulate_cases(), whose outbreaks are
# sized as published outbreaks are. Not part of the package (data-raw/
# is in .Rbuildignore). These data measure speed, never detection:
# nothing here may be used as a validation result.
#
# Usage, from the package root:
#   Rscript data-raw/app_benchmark/build_db.R <target> [per_year] [years] [outbreaks_per_year]
# <target> is a .sqlite path, a mysql:// DSN, or "bench" for the value of
# EPISODIC_BENCH_MARIADB_DSN; an existing EpiSODIC database there is
# dropped first.

args <- commandArgs(trailingOnly = TRUE)
target <- if (length(args) >= 1) args[[1]] else stop("Name a target database.")
if (identical(target, "bench")) target <- Sys.getenv("EPISODIC_BENCH_MARIADB_DSN")
per_year <- if (length(args) >= 2) as.numeric(args[[2]]) else 100000
years <- if (length(args) >= 3) as.numeric(args[[3]]) else 5
outbreaks_per_year <- if (length(args) >= 4) as.numeric(args[[4]]) else 50
end_date <- as.Date("2026-12-27")
# One backfill, then weekly runs over the last four weeks, so clusters
# carry a history of runs as they would after a month in use.
run_dates <- end_date - rev(seq(0, 28, by = 7))

pkgload::load_all(quiet = TRUE)

t0 <- Sys.time()
cases <- episodic_simulate_cases(
  n_rows = round(per_year * years),
  n_outbreaks = round(outbreaks_per_year * years),
  start_date = end_date - round(years * 365),
  end_date = end_date,
  seed = 1
)
cases$outbreak_id <- NULL
denominators <- episodic_synthetic_denominators(end_date = end_date)
message(sprintf(
  "%s cases, %d pathogens, %s to %s (%.0f s)",
  format(nrow(cases), big.mark = ","), length(unique(cases$pathogen)),
  min(cases$sample_date), max(cases$sample_date),
  as.numeric(difftime(Sys.time(), t0, units = "secs"))
))

out_dir <- Sys.getenv("EPISODIC_BENCH_DIR", unset = "~/EpiSODIC-bench")
dir.create(out_dir, showWarnings = FALSE)
base <- file.path(normalizePath(out_dir), "bench")
demo <- episodic_demo_files(paste0(base, ".sqlite"))
writeLines(episodic_demo_config_yaml(), demo$config)
utils::write.csv(episodic_demo_pc_province_map(), demo$pc_province_map,
  row.names = FALSE, quote = FALSE
)
utils::write.csv(episodic_demo_pathogen_config(), demo$pathogen_config,
  row.names = FALSE
)
Sys.setenv(
  EPISODIC_CONFIG = demo$config,
  EPISODIC_PC_PROVINCE_MAP = demo$pc_province_map,
  EPISODIC_PATHOGEN_CONFIG = demo$pathogen_config
)
geo_path <- episodic_geo_source_default_path()
if (file.exists(geo_path)) Sys.setenv(EPISODIC_GEO_DATA = geo_path)

if (grepl("^mysql://", target)) {
  con <- episodic_db_mariadb_connect(target)
  tables <- DBI::dbListTables(con)
  tables <- tables[grepl("^episodic_", tables)]
  if (length(tables) > 0) {
    episodic_db_execute(con, "SET FOREIGN_KEY_CHECKS = 0")
    for (tb in tables) episodic_db_execute(con, paste0("DROP TABLE `", tb, "`"))
    episodic_db_execute(con, "SET FOREIGN_KEY_CHECKS = 1")
  }
  DBI::dbDisconnect(con)
} else if (file.exists(target)) {
  file.remove(target)
}

for (i in seq_along(run_dates)) {
  day <- run_dates[[i]]
  t1 <- Sys.time()
  episodic_run_cron(
    cases = cases[which(as.Date(cases$receipt_date) <= day), , drop = FALSE],
    db_path = target,
    denominators = denominators[which(as.Date(denominators$sample_date) <= day), , drop = FALSE],
    run_date = day
  )
  message(sprintf(
    "Run %s: %.0f s", format(day),
    as.numeric(difftime(Sys.time(), t1, units = "secs"))
  ))
}
episodic_add_user(
  db_path = target, username = "bench", full_name = "Benchmark User",
  email = "bench@example.org", password = "bench", is_admin = TRUE,
  role = "epidemiologist", must_change = FALSE
)
writeLines(c(
  paste0("EPISODIC_CONFIG=", demo$config),
  paste0("EPISODIC_PC_PROVINCE_MAP=", demo$pc_province_map),
  paste0("EPISODIC_PATHOGEN_CONFIG=", demo$pathogen_config)
), file.path(out_dir, "bench.env"))
message(sprintf("Done in %.0f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
