# Dashboard benchmark

Measures how fast the dashboard answers, on synthetic data at the volume
of a large regional laboratory. Speed only: nothing here is a detection
result.

- `build_db.R`: builds the benchmark database (100,000 cases a year over
  five years from `episodic_simulate_cases()`), and writes the
  configuration files it was built with to `~/EpiSODIC-bench`.
- `run_app.R`: starts the dashboard on it, optionally profiled.
- `time_server.R`: times the R side of the main actions, without a
  browser.
- `time_browser.py`: times actions in a real browser (Playwright), from
  the request to the drawn result, with the browser's processor slowed
  to approximate a mid-range laptop, for one or more simultaneous users.

## Target

A Windows 11 consumer laptop (8 GB, quad-core 2.5 GHz), at most three
people at once, MariaDB. Measured on an Apple M4; the R side of a laptop
of that class is estimated at about three times slower per core. That
factor is an estimate, not a measurement.

## Baseline, 0.30.0 (46ae5448), MariaDB, 496,994 cases, 39 open outbreaks

Switching outbreak, from the request to the drawn dossier and assessment
pane (median, 95th percentile; the first switch of each user is left
out):

| Users | Browser slowed | Median | P95 | Page load |
|---|---|---|---|---|
| 1 | no | 763 ms | 1,855 ms | 2,930 ms |
| 1 | 4x | 653 ms | 1,061 ms | 1,563 ms |
| 3 | 4x | 1,990 ms | 3,632 ms | 2,474 ms |

Slowing the browser four times changes little: the time is spent in R,
and with three users their requests queue in the one R process.

Where R spends it (profile over 65 switches and five page loads, share
of all R time):

| Part | Share |
|---|---|
| Building the dossier HTML | 54% |
| Reading every case of the pathogen (`episodic_db_cases_of_pathogen()`) | 23% |
| Demography shift against the pathogen's history | 21% |
| Drawing ggplot charts as images | 18% + 9% for `renderPlot` |
| Similar clusters panel | 14% |
| Deriving cluster states | 10% |
| Database queries in total | 17% |

## After the rebuild (branch app-performance), same database and method

The Outbreaks screen rebuilt on the run's dashboard summaries (schema
version 22), its panes as plain HTML with the charts drawn in the
browser, and the tabs beyond Overview and In context built only when
opened. Measured after one warm-up page load; the first switch of each
user is left out, as above.

| Users | Browser slowed | Median | P95 | Page load |
|---|---|---|---|---|
| 1 | no | 193 ms | 274 ms | 923 ms |
| 1 | 4x | 114 ms | 258 ms | 752 ms |
| 3 | 4x | 157 ms | 311 ms | 1,619 ms |

The first page load after the app starts takes about a second longer:
that is when R reads the pathogen catalogue and the AMR package's
taxonomy, which the app now does as it starts rather than for its first
visitor. Over twelve switches the differences between the slowed and
the unslowed browser are within what repeated runs vary by.
