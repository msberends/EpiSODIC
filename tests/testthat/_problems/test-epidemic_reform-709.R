# Extracted from test-epidemic_reform.R:709

# prequel ----------------------------------------------------------------------
epidemic_synthetic_seasons <- function(n_seasons = 5,
                                       seed = 42,
                                       peak_month = 1) {
  set.seed(seed)
  dates <- c()
  for (yr in seq_len(n_seasons) + 2018) {
    all_days <- seq(
      as.Date(sprintf("%d-01-01", yr)),
      as.Date(sprintf("%d-12-31", yr)),
      by = "day"
    )
    months <- as.integer(format(all_days, "%m"))
    lambda <- 2 + 15 * exp(-((months - peak_month)^2) / 4)
    n <- stats::rpois(length(all_days), lambda / 10)
    dates <- c(dates, rep(all_days, n))
  }
  data.frame(sample_date = as.character(as.Date(dates, origin = "1970-01-01")))
}
epidemic_setup <- function() {
  con <- episodic_test_db()
  config <- episodic_config_resolve(NA)
  run_id <- episodic_db_run_start(con, "h", "a")

  stream <- function(level, region_code = NA, institution_id = NA, ward = NA) {
    episodic_db_stream_upsert(
      con,
      stream_key = episodic_stream_key(
        level,
        "RSV",
        region_code = region_code,
        institution_id = institution_id,
        ward = ward
      ),
      level = level,
      pathogen = "RSV",
      region_code = region_code,
      institution_id = institution_id,
      ward = ward,
      observed_date = "2026-01-15",
      pathogen_id = test_pathogen_id("RSV")
    )
  }

  province_stream_id <- stream("pathogen_province", region_code = "GR")
  region_stream_id <- stream("pathogen_region", region_code = "NORTH")

  key <- digest::digest("hosp", algo = "sha1", serialize = FALSE)
  DBI::dbExecute(
    con,
    "INSERT INTO episodic_institution
      (institution_key, display_name, institution_type, care_line, is_monitored, is_active)
     VALUES (?, 'Hospital A', 'hospital', 'second', 1, 1)",
    params = list(key)
  )
  inst_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]

  ward_stream_id <- stream("pathogen_ward", institution_id = inst_id, ward = "ICU")
  inst_stream_id <- stream("pathogen_institution", institution_id = inst_id)
  area_stream_id <- stream("pathogen_area", region_code = "GEBIED-97")

  list(
    con = con,
    config = config,
    run_id = run_id,
    inst_id = inst_id,
    ward_stream_id = ward_stream_id,
    inst_stream_id = inst_stream_id,
    area_stream_id = area_stream_id,
    province_stream_id = province_stream_id,
    region_stream_id = region_stream_id
  )
}

# test -------------------------------------------------------------------------
inserted <- list()
local_mocked_bindings(
    episodic_db_link_epidemics = function(con) {
      data.frame(
        # 899 overlaps no outbreak in time, so it has no candidate at all;
        # it comes first, so an empty candidate set turned into a row of
        # NAs would be inserted before 900 is reached.
        cluster_id = c(899L, 900L),
        stream_id = 1L,
        first_day = c("2020-01-06", "2026-09-01"),
        last_day = c("2020-02-02", "2026-09-30"),
        scale = "epidemic",
        pathogen = "Norovirus",
        level = "pathogen_region",
        region_code = "NNL",
        institution_id = NA_integer_,
        stringsAsFactors = FALSE
      )
    },
    episodic_db_link_outbreaks = function(con) {
      data.frame(
        cluster_id = c(1L, 2L),
        stream_id = c(2L, 3L),
        # The second leads with a value as.Date() cannot read: parsed as
        # one vector it takes the first element's NA down with it too.
        first_day = c("2026-09-08", ""),
        last_day = c("2026-09-11", "2026-09-10"),
        scale = "outbreak",
        pathogen = "Norovirus",
        level = "pathogen_institution",
        region_code = NA_character_,
        institution_id = c(10L, 11L),
        ward = NA_character_,
        stringsAsFactors = FALSE
      )[c(2, 1), ]
    },
    episodic_db_cluster_links_all = function(con) {
      data.frame(
        outbreak_cluster_id = integer(0),
        epidemic_cluster_id = integer(0)
      )
    },
    episodic_db_cluster_link_insert = function(con,
                                               outbreak_cluster_id,
                                               epidemic_cluster_id,
                                               run_id) {
      inserted[[length(inserted) + 1]] <<- c(outbreak_cluster_id, epidemic_cluster_id)
      invisible(NULL)
    }
  )
cases <- data.frame(
    sample_date = "2026-09-08",
    pathogen = "Norovirus",
    institution_id = 10L,
    ward = NA_character_,
    pc = "9713AB",
    care_line = "first",
    stringsAsFactors = FALSE
  )
n <- episodic_epidemic_link_outbreaks(
    con = NULL,
    cases = cases,
    geography = list(),
    run_id = 1L
  )
expect_equal(n, 1L)
expect_equal(inserted, list(c(1L, 900L)))
