# Try EpiSODIC With Synthetic Outbreak Data

The fastest way to see what EpiSODIC does: this single call creates a
fresh database, generates several years of synthetic laboratory data,
runs detection over it, creates a demo epidemiologist account, and opens
the dashboard - all without needing access to any real laboratory system
or an instance configuration file. It needs nothing but the package: the
shipped defaults, plus the few files it writes beside the database (see
below).

## Usage

``` r
episodic_demo(
  db_path = tempfile(fileext = ".sqlite"),
  username = "demo",
  full_name = "Demo User",
  email = "demo@example.org",
  password = "demo",
  launch = TRUE,
  run_date = NULL,
  replay_days = 14L,
  lang = Sys.getenv("EPISODIC_LANGUAGE"),
  cases = NULL,
  denominators = NULL,
  overwrite = FALSE,
  ...
)
```

## Arguments

- db_path:

  Path to the SQLite database to create. Defaults to a temporary file,
  so repeated calls never collide and nothing is left behind once the R
  session ends. A database that already exists is refused, and a
  MariaDB/MySQL DSN is refused outright: this call generates synthetic
  cases and runs detection over them, which is contamination anywhere
  but a throwaway database.

- username, full_name, email, password:

  Credentials for the demo epidemiologist account this creates, so you
  can sign in and classify a cluster right away. These are placeholder
  values - change them for anything beyond a local demo.

- launch:

  If `TRUE` (default), opens the dashboard afterwards (see
  [`episodic_run_app()`](https://msberends.github.io/EpiSODIC/reference/episodic_run_app.md));
  this call blocks until you close it. Set to `FALSE` to only build the
  demo database and return its path, e.g. for scripting or screenshots.

- run_date:

  The date to run detection as of. Left `NULL` (the default) it is
  chosen for you, and which way depends on whose data this is: for the
  bundled synthetic data, the end of the last complete week, so the week
  the statistical detectors test is a full one however far into the week
  you happen to run the demo; for a `cases` extract you supply yourself,
  the last day that extract covers, and the demo says so when it does
  it.

  That second rule is the demo's alone. Detection is bounded to a
  lookback window around `run_date`, so a run dated today against an
  extract from last year correctly finds nothing - which is right for a
  scheduled run and useless for someone trying the system out on a
  historical export.
  [`episodic_run_cron()`](https://msberends.github.io/EpiSODIC/reference/episodic_run_cron.md)
  therefore keeps dating its runs from the system date, as a real
  surveillance run must.

- replay_days:

  For the bundled synthetic data, how many of its last days are replayed
  as daily runs, each loading only the cases received by its date, after
  a first run over everything before them. A scheduled instance learns
  its reporting delays this way, one run at a time, and the delays are
  what the reporting completeness, the nowcast and the end-of-outbreak
  probability are computed from: with a single run there are none to
  learn from. Each replayed day adds a few seconds; `0` builds the demo
  in one run, without them. A `cases` extract you supply is always run
  once, as of `run_date`: its receipt dates are not necessarily the
  dates its cases were reported.

- lang:

  Dashboard language when `launch = TRUE`: `"en"`, `"ar"`, `"nl"`,
  `"fr"`, `"de"`, `"hi"`, `"zh"`, or `"es"`, or a regional variant of
  one (`"en-US"`, `"es-419"`). Defaults to the `EPISODIC_LANGUAGE`
  environment variable, falling back to `"en"` if that is unset.

- cases, denominators:

  The data to generate the demo from - normally data frames (or
  tibbles), passed on unchanged to
  [`episodic_run_cron()`](https://msberends.github.io/EpiSODIC/reference/episodic_run_cron.md).
  Default to several years of synthetic data; generate a narrower date
  range yourself (see
  [`episodic_synthetic_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_synthetic_cases.md))
  and pass it here for a quicker demo. Trying the demo with your own
  extract is a good way to see EpiSODIC work end to end: `cases` is
  checked against the
  [episodic_case_data](https://msberends.github.io/EpiSODIC/reference/episodic_case_data.md)
  requirements first, so data it cannot use stops here with an
  explanation of what to fix, rather than opening a dashboard with
  nothing in it. Run
  [`episodic_check_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_check_cases.md)
  on your extract yourself to see the same findings, plus the advisory
  ones.

- overwrite:

  If `TRUE`, an existing demo database at `db_path` and the three
  configuration files beside it are deleted and rebuilt. `FALSE` (the
  default) refuses instead. This deletes whatever is at that path, so it
  is deliberately not something the demo decides for you.

- ...:

  Arguments passed on to
  [`episodic_run_app()`](https://msberends.github.io/EpiSODIC/reference/episodic_run_app.md).

## Value

Invisibly, `db_path`.

## What the demo writes beside the database

EpiSODIC has no built-in geography - no default map, and no built-in
rule for turning a postcode into a province - because a default for
either would be a default for one country. The demo therefore configures
its own, exactly the way a real deployment does: two files named after
`db_path` (`<name>-config.yaml` and `<name>-pc-province.csv`), plus the
Netherlands postcode geometry bundled with the package. A third,
`<name>-pathogens.csv`, gives the transmissible pathogens in the
synthetic data an offspring distribution (`end_r`, `end_k`), which ships
empty, so the outbreak dossier can show its end-of-outbreak probability.
Its values are illustrative, chosen for the demo, not estimates for any
setting.

They are left in place, so a database built with `launch = FALSE` can be
re-opened later with the same geography by setting `EPISODIC_DB`,
`EPISODIC_CONFIG`, `EPISODIC_PC_PROVINCE_MAP`,
`EPISODIC_PATHOGEN_CONFIG` and `EPISODIC_GEO_DATA` back to them - the
paths are printed when the demo finishes. Without them the database
still opens; it simply shows no map and no provinces.

## Check your data before you run anything

Do not find out from an empty dashboard. Run
[`episodic_check_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_check_cases.md)
on your extract - it needs no database, changes nothing, and reports
every problem it finds at once, with the rows and values involved and
what to do about each:

    cases <- my_extract_and_transform_function()
    episodic_check_cases(cases)

It also reports what is merely worth a look: one pathogen spelled two
ways (two streams instead of one), no `ward` on any hospital row (no
ward-level detection), a `patient_key` that never repeats (no
deduplication), postcodes the map cannot place, sample dates in the
future. `episodic_check_cases(..., stop_on_problem = TRUE)` runs the
same checks but throws an error, for use in a script.
[`episodic_run_cron()`](https://msberends.github.io/EpiSODIC/reference/episodic_run_cron.md)
runs that before every run, and refuses to start on data it cannot use,
naming what to fix.

## See also

[`episodic_check_cases()`](https://msberends.github.io/EpiSODIC/reference/episodic_check_cases.md)
to see what EpiSODIC makes of your own extract first, and
[episodic_case_data](https://msberends.github.io/EpiSODIC/reference/episodic_case_data.md)
for the shape it expects.

## Examples

``` r
if (FALSE) { # \dontrun{
# launches a blocking, interactive Shiny session against several years
# of freshly-generated synthetic data
episodic_demo()
} # }

# \donttest{
# non-interactive: populate a database and stop there, e.g. for scripting
cases <- episodic_synthetic_cases(
  start_date = as.Date("2025-01-01"), end_date = as.Date("2025-03-31")
)
db_path <- episodic_demo(launch = FALSE, cases = cases, denominators = NULL)
#> Running detection as of 2025-03-31, the last day your case data covers.
#> Running detection...
#> 2026-12-13 22:35:21.669 | episodic_run_cron() starting (host=ip-10-0-134-118, account=runner)
#> 2026-12-13 22:35:21.669 | Resolving configuration
#> 2026-12-13 22:35:21.675 | Configuration resolved (hash 6672ff53f621)
#> 2026-12-13 22:35:21.675 | Connecting to database
#> 2026-12-13 22:35:21.676 | No existing database found - creating one
#> 2026-12-13 22:35:21.700 | Database connected (SQLite 3.54.1)
#> 2026-12-13 22:35:21.701 | Run 1 started
#> 2026-12-13 22:35:21.701 | Resolving and checking case data
#> 2026-12-13 22:35:22.034 | Case data checked: 421 rows, 0 problems, 1 advisory finding(s)
#> episodic_check_cases() has 1 advisory finding about this case data, starting with: `pc` has no area in EPISODIC_GEO_DATA in 165 of 421 rows. Run episodic_check_cases() on it to see them all.
#> 2026-12-13 22:35:22.035 | Resolving pathogen names
#> 2026-12-13 22:35:22.164 | Pathogen names: 10 resolved, 0 held, 0 not a pathogen; this batch: 421 row(s) taken in, 0 held, 0 dropped
#> 2026-12-13 22:35:22.165 | Beginning transaction
#> 2026-12-13 22:35:22.166 | Loading pathogen configuration
#> 2026-12-13 22:35:22.368 | Pathogen configuration overlaid from /tmp/RtmpQ0mdvF/file22de2273d860-pathogens.csv
#> 2026-12-13 22:35:22.370 | Pathogen configuration loaded (39 pathogen(s))
#> 2026-12-13 22:35:22.372 | Loading case data into the database
#> 2026-12-13 22:35:22.689 | Case data loaded: supplied=421, deduplicated=403, inserted=403
#> 2026-12-13 22:35:22.690 | Stale-data check: new cases last arrived in the run of 2025-03-31 (0 day(s) ago, 2 allowed)
#> 2026-12-13 22:35:22.691 | Fetching all known cases and institutions
#> 2026-12-13 22:35:22.710 | Counted 2 case(s) also towards the pathogen(s) they belong to
#> 2026-12-13 22:35:22.711 | First run on this database: reporting the whole case history rather than only what falls inside the detectors' lookback windows. Clusters whose last case is more than 60 day(s) before this run's date close in this same run and go straight to the Archive; the rest open for assessment. Every run after this one is bounded again, so nothing here is reported twice.
#> 2026-12-13 22:35:22.713 | Case history on file spans 2025-01-01 to 2025-03-31, ending 0 day(s) before this run's date (2025-03-31)
#> 2026-12-13 22:35:22.713 | Enumerating lattice streams
#> 2026-12-13 22:35:22.742 | Running same-place detector
#> 2026-12-13 22:35:22.806 | Same-place detector found 5 detection(s)
#> 2026-12-13 22:35:22.806 | Running rare-trigger detector
#> 2026-12-13 22:35:22.811 | Rare-trigger detector found 1 detection(s)
#> 2026-12-13 22:35:22.811 | Farrington tests every week its streams can carry this run, rather than the 8-week catch-up cap: there is no earlier run to catch up to
#> 2026-12-13 22:35:22.813 | Reconciling 349 stream(s) (Farrington/MEM detection, triangle update, cluster reconciliation)
#> ! 2026-12-13 22:35:23.218 | MEM: declined stream Bordetella pertussis/pathogen_province/PROV_FRYSLAN, disabled by mem_mode
#> ! 2026-12-13 22:35:23.226 | MEM: declined stream Campylobacter/pathogen_province/PROV_DRENTHE, insufficient history for climatology
#> ! 2026-12-13 22:35:23.231 | MEM: declined stream Campylobacter/pathogen_province/PROV_FRYSLAN, insufficient history for climatology
#> ! 2026-12-13 22:35:23.236 | MEM: declined stream Campylobacter/pathogen_province/PROV_GRONINGEN, insufficient history for climatology
#> ! 2026-12-13 22:35:23.243 | MEM: declined stream Clostridioides difficile/pathogen_province/PROV_DRENTHE, disabled by mem_mode
#> ! 2026-12-13 22:35:23.248 | MEM: declined stream Clostridioides difficile/pathogen_province/PROV_FRYSLAN, disabled by mem_mode
#> ! 2026-12-13 22:35:23.252 | MEM: declined stream Clostridioides difficile/pathogen_province/PROV_GRONINGEN, disabled by mem_mode
#> ! 2026-12-13 22:35:23.259 | MEM: declined stream Giardia lamblia/pathogen_province/PROV_FRYSLAN, insufficient history for climatology
#> ! 2026-12-13 22:35:23.264 | MEM: declined stream Giardia lamblia/pathogen_province/PROV_GRONINGEN, insufficient history for climatology
#> ! 2026-12-13 22:35:23.271 | MEM: declined stream Human respiratory syncytial virus/pathogen_province/PROV_DRENTHE, insufficient history for climatology
#> ! 2026-12-13 22:35:23.276 | MEM: declined stream Human respiratory syncytial virus/pathogen_province/PROV_FRYSLAN, insufficient history for climatology
#> ! 2026-12-13 22:35:23.280 | MEM: declined stream Human respiratory syncytial virus/pathogen_province/PROV_GRONINGEN, insufficient history for climatology
#> ! 2026-12-13 22:35:23.288 | MEM: declined stream Influenza A virus/pathogen_province/PROV_DRENTHE, insufficient history for climatology
#> ! 2026-12-13 22:35:23.319 | MEM: declined stream Influenza A virus/pathogen_province/PROV_FRYSLAN, insufficient history for climatology
#> ! 2026-12-13 22:35:23.325 | MEM: declined stream Influenza A virus/pathogen_province/PROV_GRONINGEN, insufficient history for climatology
#> ! 2026-12-13 22:35:23.333 | MEM: declined stream Methicillin-resistant Staphylococcus aureus/pathogen_province/PROV_DRENTHE, disabled by mem_mode
#> ! 2026-12-13 22:35:23.337 | MEM: declined stream Methicillin-resistant Staphylococcus aureus/pathogen_province/PROV_GRONINGEN, disabled by mem_mode
#> ! 2026-12-13 22:35:23.344 | MEM: declined stream Neisseria meningitidis/pathogen_province/PROV_FRYSLAN, disabled by mem_mode
#> ! 2026-12-13 22:35:23.351 | MEM: declined stream Norovirus/pathogen_province/PROV_DRENTHE, insufficient history for climatology
#> ! 2026-12-13 22:35:23.356 | MEM: declined stream Norovirus/pathogen_province/PROV_FRYSLAN, insufficient history for climatology
#> ! 2026-12-13 22:35:23.361 | MEM: declined stream Norovirus/pathogen_province/PROV_GRONINGEN, insufficient history for climatology
#> ! 2026-12-13 22:35:23.368 | MEM: declined stream Salmonella/pathogen_province/PROV_FRYSLAN, insufficient history for climatology
#> ! 2026-12-13 22:35:23.378 | MEM: declined stream Bordetella pertussis/pathogen_region/NORTHERN_NETHERLANDS, disabled by mem_mode
#> ! 2026-12-13 22:35:23.383 | MEM: declined stream Campylobacter/pathogen_region/NORTHERN_NETHERLANDS, insufficient history for climatology
#> ! 2026-12-13 22:35:23.388 | MEM: declined stream Clostridioides difficile/pathogen_region/NORTHERN_NETHERLANDS, disabled by mem_mode
#> ! 2026-12-13 22:35:23.392 | MEM: declined stream Giardia lamblia/pathogen_region/NORTHERN_NETHERLANDS, insufficient history for climatology
#> ! 2026-12-13 22:35:23.397 | MEM: declined stream Human respiratory syncytial virus/pathogen_region/NORTHERN_NETHERLANDS, insufficient history for climatology
#> ! 2026-12-13 22:35:23.402 | MEM: declined stream Influenza A virus/pathogen_region/NORTHERN_NETHERLANDS, insufficient history for climatology
#> ! 2026-12-13 22:35:23.408 | MEM: declined stream Methicillin-resistant Staphylococcus aureus/pathogen_region/NORTHERN_NETHERLANDS, disabled by mem_mode
#> ! 2026-12-13 22:35:23.412 | MEM: declined stream Neisseria meningitidis/pathogen_region/NORTHERN_NETHERLANDS, disabled by mem_mode
#> ! 2026-12-13 22:35:23.417 | MEM: declined stream Norovirus/pathogen_region/NORTHERN_NETHERLANDS, insufficient history for climatology
#> ! 2026-12-13 22:35:23.422 | MEM: declined stream Salmonella/pathogen_region/NORTHERN_NETHERLANDS, insufficient history for climatology
#> 2026-12-13 22:35:23.575 | Stream loop time by stage: cases 0.1s, mem 0.1s, eligibility 0.0s, farrington 0.0s, trend 0.0s, cusum 0.1s, detections 0.0s, reconciliation 0.3s, total 0.6s (349 stream(s))
#> 2026-12-13 22:35:23.577 | Stream reconciliation done: 6 detection(s), 6 new signal(s), 0 updated signal(s)
#> 2026-12-13 22:35:23.577 | Backfill: 6 cluster(s) opened from the case history, 1 of them already closed by the system and in the Archive, 5 left open for assessment
#> 2026-12-13 22:35:23.579 | Suppressing lattice: weighing 6 cluster(s) across 5 pathogen(s)
#> 2026-12-13 22:35:23.581 | Suppressing lattice: 42 case link(s) read for 6 cluster(s), 0 assessed cluster(s) exempt
#> 2026-12-13 22:35:23.607 | Suppressing lattice done: 0 cluster(s) suppressed (0 parent(s) behind a dominant child, 0 child(ren) behind a diffuse parent, 0 child(ren) behind a parent they make up together)
#> 2026-12-13 22:35:23.621 | Nowcast: 0 of 5 stream(s) with an open cluster nowcast, 5 without enough reported yet to nowcast from, 0 failed
#> 2026-12-13 22:35:23.622 | Epidemic direction: no open epidemic
#> 2026-12-13 22:35:23.623 | Epidemic outlook: no open epidemic
#> 2026-12-13 22:35:23.683 | Outbreak-end forecast: 0 of 4 open outbreak(s) of a transmissible pathogen computed, 1 point source, 3 without the parameters or reporting history, 0 failed
#> 2026-12-13 22:35:23.684 | Committing transaction
#> 2026-12-13 22:35:23.686 | Finishing run 1 (status: success)
#> 2026-12-13 22:35:23.688 | episodic_run_cron() finished in 2s (status: success)
#> OK
#> ===========================================================================
#> 
#>   EpiSODIC demo account (admin) - username: demo, password: demo
#> 
#>   To re-open this demo later, with its geography:
#>     Sys.setenv(EPISODIC_DB = "/tmp/RtmpQ0mdvF/file22de2273d860.sqlite",
#>                EPISODIC_CONFIG = "/tmp/RtmpQ0mdvF/file22de2273d860-config.yaml",
#>                EPISODIC_PC_PROVINCE_MAP = "/tmp/RtmpQ0mdvF/file22de2273d860-pc-province.csv",
#>                EPISODIC_PATHOGEN_CONFIG = "/tmp/RtmpQ0mdvF/file22de2273d860-pathogens.csv")
#>     episodic_run_app()
#> 
#> ===========================================================================
file.remove(db_path)
#> [1] TRUE
# }
```
