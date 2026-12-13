# Pathogen names: what each is counted under, and deciding on them

Every pathogen name a laboratory delivers is resolved to one pathogen
before anything is detected on it. A name resolves on its own only when
it matches literally (letter case, spaces, hyphens and underscores
aside): a name in
[AMR::microorganisms](https://amr-for-r.org/reference/microorganisms.html),
former names included and counted under the current one; a name or alias
in EpiSODIC's own catalogue of viruses and of groups defined by a
resistance mechanism or pathotype
([`episodic_pathogen_catalogue_table()`](https://msberends.github.io/EpiSODIC/reference/episodic_pathogen_catalogue_table.md));
or a pathogen an admin added. Any other name is **held**: its cases are
kept aside, counted by no detector, until an admin decides what it is.
The run that follows the decision takes them in. Nothing is matched
approximately, because an approximate match of `"S. aureus MRSA"` is *S.
aureus*, which is a plausible, wrong count.

## Usage

``` r
episodic_pathogen_names(db_path = Sys.getenv("EPISODIC_DB", unset = NA))

episodic_pathogen_decide(
  db_path = Sys.getenv("EPISODIC_DB", unset = NA),
  name,
  pathogen = NULL,
  decision = "pathogen",
  username,
  note = NULL
)

episodic_pathogen_add(
  db_path = Sys.getenv("EPISODIC_DB", unset = NA),
  name,
  username,
  parent = NULL,
  definition = NULL
)
```

## Arguments

- db_path:

  Path to the EpiSODIC database: an existing SQLite file, or a
  MariaDB/MySQL DSN.

- name:

  The pathogen name as the laboratory delivers it.

- pathogen:

  What `name` is: a code from
  [AMR::microorganisms](https://amr-for-r.org/reference/microorganisms.html),
  an id from
  [`episodic_pathogen_catalogue_table()`](https://msberends.github.io/EpiSODIC/reference/episodic_pathogen_catalogue_table.md),
  an id an admin's own pathogen has (`"L_1"`), or a name any of those
  resolves to literally. `NULL` with `decision = "not_pathogen"` or
  `"review"`.

- decision:

  `"pathogen"`, `"not_pathogen"` (cases of `name` are dropped) or
  `"review"` (the name is resolved as if no decision had been taken).

- username:

  The admin account taking the decision; see
  [`episodic_add_user()`](https://msberends.github.io/EpiSODIC/reference/episodic_add_user.md).

- note:

  An optional note, kept with the decision.

- parent:

  Optionally, what an added pathogen belongs to, as for `pathogen`.

- definition:

  Optionally, a short definition of an added pathogen.

## Value

`episodic_pathogen_names()`: a data frame, one row per name, with
`reported`, `status` (`"resolved"`, `"held"` or `"excluded"`), `method`,
`pathogen_id`, `pathogen`, `suggestion_id`, `suggestion`, `urgent`,
`n_held`, `flag`, and the decision in force (`decided_by`, `decided_at`,
`note`). `episodic_pathogen_decide()`: invisibly, the new event's id.
`episodic_pathogen_add()`: invisibly, the new pathogen's id.

## Details

The dashboard's Pathogen names screen (Instance) does all of this for an
admin. These functions do the same from the R console:

- `episodic_pathogen_names()` lists every name and what it resolves to.

- `episodic_pathogen_decide()` records an admin's decision on a name: a
  pathogen, not a pathogen at all, or `"review"` to withdraw an earlier
  decision.

- `episodic_pathogen_add()` adds a pathogen that neither AMR nor the
  catalogue has, with an id of its own (`L_1`, `L_2`, ...).

A decision is never removed: each one is a new event, the latest in
force, with the admin who took it.

## Examples

``` r
if (FALSE) { # \dontrun{
episodic_pathogen_names("episodic.sqlite")
episodic_pathogen_decide(
  "episodic.sqlite",
  name = "S. aureus MRSA",
  pathogen = "MRSA",
  username = "admin"
)
episodic_pathogen_decide(
  "episodic.sqlite",
  name = "Geen groei",
  decision = "not_pathogen",
  username = "admin"
)
} # }
```
