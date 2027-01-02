# EpiSODIC

EpiSODIC stands for: Epidemiological Signal Observation, Detection, Identification, and Classification.

This is an R package that detects aberrations in laboratory-confirmed infections, reconciles them into persistent outbreaks and epidemics, and gives assessors a Shiny dashboard to assess each one, with a full audit trail and outbreak reports.

**Status: not released, and not in production anywhere.** EpiSODIC is in development. It has not been shipped to any laboratory, no epidemiologist relies on it, and no outbreak decision is taken on its output. The instances that exist are development and test instances, filled by the outbreak generator (`episodic_generator()`). No real case data has been used in its development. So:

- A change in what the dashboard shows affects nobody's work. Do not frame changes in terms of users, colleagues or deployments that would be affected; there are none.
- Until the first release, the schema is redesigned in place in `inst/sql/schema.sql`, and the baseline (`episodic_schema_baseline`) may be reset: databases below it are refused as pre-release and recreated, never migrated. From the first release onwards the baseline is frozen, and every schema change needs a working migration in `episodic_db_migrations()`, because the product is built for the day it is released and every instance after it.
- The quality standard below applies in full regardless: the package is built to production grade for when it is released, not to "beta grade" because it is not yet.

## Quality standard

EpiSODIC is designed to run at any laboratory, in any country, against any set of pathogens, with no dependency on any one laboratory information system or data warehouse:

- No shortcuts, no placeholder logic, no "good enough for now". If a proper implementation is more effort than a shortcut, implement it properly or check with the user.
- No silent failures. Every error path must be handled explicitly and must fail loudly, never fail quietly and produce a plausible-looking wrong result.
- **Absence of a measurement is never a measurement of zero.** This is the failure mode this codebase is most prone to. A zero is a legal value of the quantity, so substituting one for "cannot be computed" produces a number that reads as a finding. Watch `%||%` in particular: this package's own (`R/interpretation.R`) swallows `NA` as well as `NULL`, so `x %||% 0` turns an unmeasured quantity into a measured zero. When a quantity cannot be computed, drop the component, skip the fragment, or return `NULL`, never substitute a zero and carry on.
- No hidden assumptions about a specific laboratory's data structure, coding system, or naming convention. Anything laboratory-specific must be configurable, not hardcoded.
- No untested code paths merged into main. Every function that touches detection logic, data transformation, or reporting must have accompanying tests before it is considered complete, and must be placed in a separate branch WITH a PR.
- No inconsistent interfaces. Function signatures, argument naming, return types, and error conventions must be uniform across the entire codebase.

## Architecture

### Pipeline

```
case data (data frame)
  -> episodic_cron()          # scheduled detection run
    -> fetch registered import sources (a failing source marks the run partial)
    -> resolve pathogen names (own small transaction; uncertain names held)
    -> validate + deduplicate (own cases and imported ones together)
    -> detect (5 detectors, per stream)
    -> reconcile (match detections to persistent outbreaks/epidemics)
    -> route on scale (outbreak at L1-L3, epidemic at L4-L5)
    -> score priority
    -> link outbreaks to concurrent epidemics
    -> suppress lattice duplicates (continuous across the scale boundary)
    -> notify (if configured)
    -> dispatch due scheduled reports and scheduled exports (after commit)
    -> run plugins triggered by run_committed (after the run row is final)
  -> episodic_app()           # Shiny dashboard
    -> assessor assesses outbreaks (Outbreaks screen)
    -> assessor assesses epidemics and records declarations (Epidemics screen)
    -> outbreak reports rendered
```

### Detectors

Five independent detectors, each producing detections per stream:

| Detector | Method | File |
|---|---|---|
| Farrington | Improved Farrington (surveillance::farringtonFlexible) | `R/detect_farrington.R` |
| same_place | Rule-based: N cases at one location within K days | `R/detect_same_place.R` |
| rare_trigger | Single-case alert for curated rare pathogens | `R/detect_rare_trigger.R` |
| MEM | Moving Epidemic Method seasonal threshold (mem::memmodel), derived anchor and eligibility | `R/detect_mem.R` |
| CUSUM | Cumulative sum of the evidence for a rise over the stream's own fitted baseline; no eligibility gate | `R/detect_cusum.R` |

Both rule-based detectors and Farrington are bounded by configured lookback windows and report only hits whose most recent case falls inside. Unbounded, they re-emit the whole case history on every run, resetting `runs_since_detected` and making `reconciliation.close_after_runs` unreachable.

All bounds are lifted for exactly one run: the first against a database (`episodic_run_is_backfill()`). A backfilled cluster carries `opened_in_backfill` as a flag, deliberately not a third `origin`, because `episodic_db_clusters_for_stream()` and `episodic_db_clusters_for_suppression()` select on `origin = 'detected'` and a third value would exclude them from reconciliation and suppression.

MEM derives its season anchor and seasonality eligibility from each stream's own data rather than from per-pathogen configuration. Seasons are full-year (52 or 53 weeks) with no off-season gap. MEM runs at L4 and L5 (configurable via `mem.levels`). MEM is not held to the effect-size floor: a season opens at its threshold. A later crossing in the same season is only linked to the epidemic that season already has (`episodic_reconcile_find_season()`), whose days and cases stay as they are: stretched over the weeks between, it would drown an outbreak in unrelated cases.

The names in the table are stored names and configuration keys. A reader sees Farrington, CUSUM, Same Place, Rare, and MEM, the two rules translated: a detector reaches a screen or a report only through `R/app_detectors.R`, on the dashboard as a link that opens the modal explaining all of them (`episodic_ui_detector_links()`), in a report as text (`episodic_ui_detector_names()`). A new detector needs an entry in `episodic_detector_register()`, its `detectors.about.*`, `detectors.type.*` and `detectors.*` keys, and its case in `episodic_ui_detector_fires()`.

Each detector's config section carries `enabled`, read through `episodic_detector_enabled()`. It lives in config rather than as an argument because which detectors ran changes what a run computes, and so must be inside `config_hash`.

### Streams and the lattice

A "stream" is a unique surveillance unit: a (pathogen, level, location) tuple. Levels form a geographic lattice from finest to coarsest: `pathogen_ward`, `pathogen_institution`, `pathogen_area`, `pathogen_province`, `pathogen_region`.

A configurable boundary (`scale.epidemic_levels`) splits the lattice: streams at or above the boundary produce **epidemics**, those below produce **outbreaks**. Suppression is continuous across the scale boundary, first within each pathogen, then between a pathogen and the ones it belongs to (`R/reconcile_suppress_names.R`): one event is one dossier, under its most specific name, matched on patients and never on case rows. A broader pathogen's cluster stands beside it only when one of its own detections would still stand without the explained patients (`episodic_suppression_still_stands()`). A name with a marker, or on the rare-trigger list, is never filed behind a broader one. Data without related names never reach this step. Outbreaks are linked to concurrent epidemics via `episodic_cluster_link`, defined on pathogen, time overlap and geographic nesting, never on case-set containment.

Stream keys are SHA-1 hashes computed in `R/lattice_stream_key.R`, over the level, the pathogen's id (`pathogen_id`, never its name) and the place. The care line is not part of the key: it describes a stream (`episodic_stream_care_line()`, the care line most of its cases came from), and a detector that knows none must still find the same stream.

The geography a run uses is resolved once from that run's own config and passed down. Nothing is hardcoded to one country: L5 and L3 come from `config$geography`; L4 is an operator-supplied postcode-to-province CSV (`EPISODIC_PC_PROVINCE_MAP`); `EPISODIC_GEO_DATA` has no default.

### Database

Single schema in `inst/sql/schema.sql` (SQLite dialect), adapted at load time for MariaDB/MySQL. The MariaDB adapter derives table-level `FOREIGN KEY` clauses from inline `REFERENCES` (MySQL silently discards inline references), and applies the schema with `FOREIGN_KEY_CHECKS = 0`.

The schema is versioned (`episodic_schema_version` in `R/schema_migrate.R`), from a baseline (`episodic_schema_baseline`, currently 26). A database below the baseline, or with no version, was written by a pre-release EpiSODIC: connecting, `episodic_db_migrate()` and `episodic_cron()` all refuse it with `episodic_db_schema_prerelease_message()`, and it is recreated with `episodic_db_create()`. `episodic_cron()` auto-migrates a database between the baseline and the current version via `episodic_run_cron_connect()` unless `database.auto_migrate` is `false`. Until the first release, a schema change may instead be made in place with the baseline reset (version numbers are never reused). From the first release onwards the baseline is frozen: any change to `inst/sql/schema.sql` means bumping the version constant and adding a matching entry to `episodic_db_migrations()`, a function `(con, dialect)` that is idempotent, runs inside a transaction, and never drops or rewrites data. Never remove an old migration.

Write ownership is strict: cron-owned tables are written only by `episodic_cron()`, app-owned tables only by the Shiny app (append-only, event-sourced). Three deliberate exceptions: `episodic_add_manual_cluster()` writes to cron-owned tables for `origin = 'manual'` clusters, `episodic_add_user()` writes to `episodic_app_user`, and `episodic_export_event` is written by the export itself, whichever process runs it (`episodic_cases_export()` from a script, the cron's scheduled exports, the dashboard's download button), insert-only, through `episodic_db_export_record()`. `episodic_plugin_run_event` is the same kind of exception: written by whichever process ran the plugin (a dossier button, the cron's hook, `episodic_plugin_run()`), insert-only, through `episodic_db_plugin_run_record()`. So are `episodic_pathogen_decision_event` and `episodic_pathogen_custom`: app-owned, written also by `episodic_pathogen_decide()` and `episodic_pathogen_add()` from the console, insert-only, admins only. `episodic_instance` belongs to the database: written once by `episodic_db_create()`, never by either process.

### Pathogen names

`R/pathogen_*.R`, `R/app_pathogen_names.R`; see `vignette("pathogen-names")`. Every case's pathogen name is resolved by `episodic_pathogen_resolve()` before detection, in its own transaction ahead of the run's: an admin's decision, then a literal match (letter case, spaces, hyphens and underscores aside) against an admin's own pathogen (`L_<id>`), the catalogue in `inst/pathogens/` (built by `data-raw/pathogen_catalogue.R`), or `AMR::microorganisms` (synonyms counted under the accepted name). Never an approximate match: anything else is held in `episodic_case_held` until an admin decides, and its suggestion is advice only. Cases store the formal name in `pathogen`, the id in `pathogen_id`, the delivered name in `pathogen_reported`. Streams carry `pathogen_id` and are keyed on it; a taxonomic rename gives a new id, and `episodic_pathogen_relabel()` updates the stream row in place (same `stream_id`, clusters and history) with its key recomputed. A renamed species' former name is shown under its name in the dossier header and on the Pathogen names screen (`episodic_pathogen_former_name()`, from `AMR::mo_synonyms()`). A pathogen can have several parents: the optional case column `marker`, and a marker in front of a species in the name, resolve through `inst/pathogens/episodic_markers.csv` (built by `data-raw/pathogen_markers.R`; never through AMR name recognition) to a combined pathogen `M_<markers>_<taxon id>` that belongs to the species and to each marker's group (`R/pathogen_marker.R`, `R/pathogen_combined.R`). A combined pathogen has streams only when the instance follows it, by naming it in the pathogen configuration, `rare_trigger.pathogens` or `same_place.overrides`; none is by default. A marker that is not recognised or has no meaning for the species is reported and changes nothing. A case also counts towards every pathogen it belongs to (catalogue `parent`, a custom pathogen's `parent_id`, a combined pathogen's parents, chains followed; never an AMR species to its genus) through `episodic_cases_attribute()`, deduplicated per patient episode there, by the episode length of each. A pathogen that belongs to one with another episode length (MRSA 180 days, *S. aureus* 30) is stored once per episode of any of those lengths (`episodic_pathogen_episodes()`, `episodic_cases_open_episode()`) and taken into its own episodes again on reading (`episodic_pathogen_recounted()`), so its stored rows are not its case count; the run applies it to `cases_all`, and every read of a pathogen's or stream's cases goes through `episodic_db_cases_of_pathogen()`, so the two agree. A case a decision brings in reaches detection through `decided` (`episodic_detector_cases_decided()`), which lifts the lookback for its window only. Configuration names must resolve, or the run stops.

What a reader sees is a display name, never what is matched on: `episodic_pathogen_display_name()` and `episodic_ov_short_name()` (with `lang`) translate a catalogue pathogen through `pathogen.name.<id>`/`pathogen.short.<id>` in `inst/i18n/`, an AMR taxon through `AMR::mo_fullname()`/`mo_shortname()` (with `keep_synonyms = TRUE`, so a former name stays itself), and the species behind a marker. Resolution, decisions and configuration read none of these: a translated name added as an alias would change which cases are counted, and so detection.

### Import and export between instances

`R/import_export_*.R`; see `vignette("import-export")`. An export file is a versioned envelope (`episodic_import_export_format_version`) around a plain JSON payload (`episodic_import_export_payload_version`), never RDS. Every failure raises an `episodic_import_export_error` with a `reason` code; nothing is returned from a file that does not verify in full. `episodic_cases_import()` never writes: imported cases enter only through `episodic_cron(imports = ...)` or a registered source, with `source_key`, `patient_key` and `lab_number` prefixed `<instance_id>:`, `episodic_case.origin_instance_id` set, and `institution_key` used as the stored hash (`episodic_institution_key_stored()`). Export schedules and import sources (`episodic_export_schedule_event`, `episodic_import_source_event`) are app-owned, admin-only, and store no secret: every key, passphrase, credential and secret URL is an environment variable's name.

### Plugins

`R/plugin_*.R`, `R/app_plugins.R`; see `vignette("plugins")`. A plugin is one `<id>.yaml` in `EPISODIC_PLUGIN_DIR` (default: a `plugins` folder beside `EPISODIC_CONFIG`), parsed strictly by `episodic_plugin_read()`: unknown keys are problems, and a plugin with any problem cannot run. Its steps (`r`, `bash`, `python`) run through `processx` in a process of their own, under one timeout, with an environment from `episodic_plugin_env_allowlist` plus only granted secrets; nothing from the data is pasted into code (`${{ }}` placeholders are filled into a step's `env` values only, and an absent value stops the run), and `EPISODIC_*` variables are never passed. Input is `EPISODIC_PAYLOAD` (JSON, only the parts granted by `permissions`), output is `key=value` lines in `EPISODIC_RESULT`. Which plugins are enabled, and what each was granted, lives only in `plugins.enabled` in the configuration file; the database holds only the run record. A plugin acts on what a run computed and never takes part in detection. Note `Sys.getenv(character(0))` returns the whole environment: look secrets up through `episodic_plugin_getenv()`.

### Configuration

YAML-based with recursive merge. `inst/config/episodic_default_config.yaml` ships defaults; an operator's config (`EPISODIC_CONFIG`) overlays key-by-key. The resolved config is hashed (SHA-1 over canonical JSON) and stored per run. `episodic_config_unhashed_sections` (`notifications`, `access`, `report`, `database`, `export`, `plugins`) are stripped before hashing.

`run.command` (unhashed section `run`) names the command the Pathogen names screen's button starts; unset, there is no button.

The operator's configuration file is the only record of an instance's settings. When the dashboard changes one (notification settings, enabled plugins), it writes that file through `episodic_config_set()`, which replaces one key on the text, keeps every other line and comment, proves the edit by reading it back and validating it, and writes atomically under a lock. Never add a database overlay for settings.

Validation (`episodic_config_validate()`) checks against shipped defaults: unknown keys, wrong types, or nulls where values are needed stop the run. Adding a new key means adding it to the defaults, or to `episodic_config_open_sections` for operator-named children. A nullable setting must be listed in `episodic_config_nullable_keys`.

`EPISODIC_CONFIG`, `EPISODIC_PATHOGEN_CONFIG` and `EPISODIC_QUARTO_REPORT` set to a nonexistent path are errors. `EPISODIC_STYLE` is the exception: a missing or invalid palette is announced (Info screen, log warning) but falls back to shipped defaults, because refusing would stop the dashboard over a colour.

The same palette styles everything: dashboard, reports, emails. A colour written literally into an email or report is a bug. Emails are styled inline from `episodic_mail_style()`.

The palette file holds nine colours and the font, nothing else: five house colours (`primary` to `quinary`), which may be anything, and four with a meaning (`success`, `warning`, `danger`, `critical`), which with the derived `warning_danger` form the one scale for classifications and intensity; nothing on that scale may name a house colour. The neutrals, the shades (`<colour>_strong`, `_soft`, `_tint`) and what each thing is drawn in (`episodic_palette_components`) live in `R/app_palette.R`; no key is added to the file for them. The navigation bar and filled buttons are `primary` exactly as set, never a shade. Charts, dots and lines are in `primary_bright`, the same hue made brighter; cases that stand out are `primary` itself, and what is beside them is lighter, never darker. The shipped `primary` is `#005F7E`, the EpiSODIC blue of the logo: it is not changed. `vignettes/styling.Rmd` (website only, not on CRAN) documents this. No hex value belongs in the stylesheet, or the scripts (a test checks this). Code reads what a thing *is*: a new place where a colour carries a meaning gets its own entry in `episodic_palette_components` (read as `pal$<group>_<key>`), never a borrowed `pal$secondary`. Text colours are never configured: write a colour as text through `episodic_ui_text_in()` or a `*_text` variant, and text on a fill through `episodic_ui_text_on()` or a `*_on` variant.

Pathogen-specific parameters live in `inst/config/episodic_default_pathogen_config.csv`. An operator's CSV (`EPISODIC_PATHOGEN_CONFIG`) overlays row-by-row: non-NA values override, unlisted pathogens keep shipped defaults. A pathogen in the case data that is not listed takes the settings, and the `same_place` rule, of the nearest listed one it lies within: complex, genus or the catalogue's `parent`, never family or order (`episodic_pathogen_within()`).

### Internationalisation

Eight languages (en, ar, nl, fr, de, hi, zh, es) plus regional variants. The CSS uses logical properties throughout (`margin-inline-start`, not `margin-left`); a physical `left`/`right` in `episodic.css` is a bug.

Every number a reader sees goes through `episodic_format_number()`, driven by per-language `misc.decimal.mark`/`misc.thousands.*` keys, never `options(OutDec)` or the system locale. A `format(x, big.mark = ",")` reaching a screen is a bug; `episodic_css_pct()` is the one exception (machine-read CSS value). Identifiers (`O-123`, `E-45`, page numbers, versions) are rendered as-is, never grouped.

Regional variants carry **only what differs** from their base language. `en` is British English, `es` is Spain's Spanish; `en-GB`/`es-ES` are aliases. Unshipped regions (`nl-BE`) resolve to their language.

Every language file lists keys sorted by byte order (`sort(method = "radix")`); `test-i18n.R` enforces this. A new key goes at its sorted place in every file it belongs to.

### Keys that must agree across feeds

- **`institution_key`** is hashed by `episodic_institution_key_hash()` before storage; every feed must supply the raw key and have it hashed to match.
- **The episode key** is built by `episodic_case_group_key()` with a control-character separator. `episodic_cases_deduplicate()` and `episodic_db_last_case_dates()` must agree on it, and `episodic_cases_open_episode()` groups by it.

### Notifications

Six channels: ntfy, SMTP, sendmail, Microsoft 365, Teams, Slack. Dispatched after the detection transaction commits, never inside it. Errors caught and logged, never propagated.

Email bodies can be operator Quarto templates (`EPISODIC_MAIL_TEMPLATE_NEW_CLUSTERS`, `EPISODIC_MAIL_TEMPLATE_REPORT`); only `.qmd` accepted. A template that fails falls back to the built-in body and logs a `danger` line.

### Roles

- `assessor`: read + write (assess, classify, close, mute, declare, render reports)
- `viewer`: read-only (sees everything but cannot record assessments or declarations)

`is_admin` is not a role but a right on top of either: it opens the Settings screen. In the app and its documentation the person who assesses is the assessor, not the epidemiologist: the role is typically, but not necessarily, held by one (see `vignette("deployment")`).

`access.require_login` ships `false`; fails closed on anything it cannot read as `false`. The app reconnects after a dropped connection (`session$allowReconnect("force")`); a sign-in carries over through a resume token in the tab's sessionStorage, stored hashed in the app-owned, insert-only `episodic_app_resume_event`, valid for `access.resume_minutes` since last use, revoked on sign-out. Both sign-in outcomes are recorded (success as event, failure in `episodic_app_login_failure`). The auth endpoint reveals nothing about which failure reason applied.

### Measuring detection

`episodic_validate_detection()` replays synthetic cases week by week against a throwaway SQLite database, matching clusters to seeded outbreaks **on case sets, in both directions**. Ground truth comes from `episodic_synthetic_ground_truth()`, not naming conventions.

Rules: a metric with no denominator is `NA`, never 0; an undetected outbreak is right-censored, never dropped; a threshold sweep re-matches a finished replay (`episodic_validate_rethreshold()`) rather than re-running detection. If a result is unflattering, it is reported.

**After any change to detection, the full study runs again on newly generated outbreaks, from seeds no version was ever measured or developed on, against every comparator at every setting. No exceptions, also not to compare two versions.** "Any change" is code, configuration or a shipped default. Tuning is done on development seeds only (1001 and up, `data-raw/validation/develop.R`), with EpiSODIC alone; study seeds are 1 to 1000. `run_study.R` enforces this through `data-raw/validation/study_seeds.csv` and refuses seeds already spent on other code: move `first_seed`, never edit or remove a row, never work around the check.

**There is no baseline version.** The results of a study stand on their own, against the comparators on the same histories, and are never compared with those of an earlier version. The studies up to 28 December 2026, 0.28.0 included, ran on a generator that drew an outbreak's size and duration without regard to its pathogen; their results are kept (`*_0.28.0.*`, `*_0.30.0.old.*`) and are not quoted as results of EpiSODIC. In development, a candidate must do at least as well as the shipped settings on the same development histories. Finding an outbreak weighs more than avoiding a false alarm, so F2 decides between candidates that pass. F2 is the main measure and F1 is reported beside it; no measure that weighs precision above finding outbreaks is used. The comparators and their settings are fixed in `data-raw/validation/comparator_settings.R` before a study is read, and every one measured is in the results table.

The external validation at a site (`vignette("external-validation")`) runs from scripts in `inst/validation/`, not from functions in `R/`: the code a site runs stays the code the study measured, and its digest with it. A site uses the shipped configuration only, `pathogens.csv` is the same everywhere, and only what `ev_check_results()` allows may leave a site: widening it is a decision about privacy, not a convenience. It measures precision, never sensitivity. After changing any of it, run `data-raw/external_validation/rehearsal.R`.

**The three parts have fixed names, in every text for users: the EpiSODIC Generator, the EpiSODIC Detector and the EpiSODIC App**, in full at first mention and in titles, then the Generator, the Detector, the App. A single method (Farrington, CUSUM) is a detector, in lower case. False alarms are given per 100 weekly runs, never as a bare count.

`episodic_detector()` (`R/detect.R`) is the EpiSODIC Detector for use without the App. It only prepares the data, calls `episodic_cron()` for each week and reads the result: it holds no detection rule of its own, and must keep giving exactly what the scheduled run gives (`test-detect.R`). It never writes to a database that exists, and never reads an instance's configuration, notifications or plugins.

`episodic_cluster.n_cases` belongs to reconciliation, which compares with it, and can be lower than the cases filed under a cluster. Anything that shows a number of cases takes it through `episodic_app_filed_cases()`, so that it equals the line list.

The multi-seed study and operating-point sweep live in `data-raw/validation/run_study.R` (in `.Rbuildignore`): nothing that takes minutes may reach the suite, CI, an example or a vignette.

## Development

If R is available, find the appropriate functions below. If not, consult the user on whether the user will run the functions themselves on their computers instead.

### Running tests

```bash
Rscript -e 'devtools::test()'
```

All tests run against temporary SQLite databases (`helper-db.R`). `test-mariadb_live.R` skips unless `EPISODIC_TEST_MARIADB_DSN` is set.

### Building documentation

```bash
Rscript -e 'devtools::document()'
Rscript -e 'styler::style_pkg()'
```

### R CMD check

```bash
R CMD build . && R CMD check EpiSODIC_*.tar.gz
```

There is a pre-existing NOTE about Author/Maintainer fields because the package uses `Authors@R`. This is not a real problem.

### NEWS.md

One version heading, then `## New`/`## Changed`/`## Fixed` sections, each a flat list of single-line bullets. No sub-bullets, no elaboration, no multi-sentence entries.

### pkgdown

Do not regenerate the site; a GitHub Action does that. But `_pkgdown.yml` groups every exported topic, so new exports must be added to it or the build fails.

### Code style

- **File header**: the standard Certe GPL-2 banner (17-line comment block) at the top of every R file.
- **Multi-line function signatures**: hanging-indent, not single-indent. First argument on the same line as `function(`, continuation lines align under it, `) {` on the last argument's line. This is stable across `styler::style_pkg()` runs. Renaming a function means realigning its continuation lines by hand.
- **Comments describe the code as it is, never as it was.** No "this used to", "was wrong until", "the exact bug this fixes". Name the alternative and its cost, present tense. Test comments state the invariant, not the regression. History belongs in the commit message, PR and `NEWS.md`.
- **Internal functions**: use `@keywords internal` and `@noRd`. Reference functions as \`some_function()\`, not `[some_function()]`.
- **Logging**: `episodic_trace()` for cron-side, `message()` for interactive. Severity (`plain`, `warn`, `danger`) is for structural problems only, never phase headings, counts or decoration.
- **Database**: all SQL inline, parameterised, through `episodic_db_get_query()`/`episodic_db_execute()` only, never `DBI::dbGetQuery()`/`DBI::dbExecute()` directly (MariaDB re-entrancy kills the R process). `test-db_reentrancy.R` enforces this.
- **Dependencies**: hard dependencies in Imports, optional in Suggests. `bslib`, `cli`, `commonmark`, `htmltools`, `jsonlite` live in Suggests (guaranteed by `shiny`'s own Imports) but must be called as `pkg::fun()`, never `@importFrom`. `rlang` stays in Imports because `R/app_charts.R` imports `.data` for `ggplot2::aes()`.
- **Config hash**: `episodic_config_unhashed_sections` strips secrets and operationally irrelevant sections before hashing. New sections with secrets or no detection relevance must be added there.
- **Anonymous access**: `episodic_app_access_granted()` gates every output and data-bearing observer server-side. Any new output reading surveillance data must go behind the same gate.
- **Error handling**: notification and report-rendering errors must not propagate to the cron pipeline. Wrap in `tryCatch` and log via `episodic_trace()`.
- **Event sourcing**: the app only inserts into `episodic_assessment_event`, never updates or deletes.

### Environment variables

See `vignette("environment-variables")` for the full reference.

### Key invariants

- Detection runs are transactional: full commit or nothing.
- Notifications fire after commit, never inside the transaction.
- `config_hash` is deterministic regardless of key order or platform.
- Stream keys are deterministic SHA-1 hashes.
- Cluster IDs are database-assigned; cluster identity is stream + case-free-days gap logic. Rendered as `O-{id}` / `E-{id}`.
- The scale boundary is configuration, not a constant.
- A seasonal epidemic closes on post-epidemic threshold or trough backstop; non-seasonal on case-free-days. Declarations are human acts, never automatic.
- The app never writes to cron-owned tables; the cron never writes to app-owned tables.
