# Pathogen names

Every laboratory names its pathogens in its own way. One writes
`Staphylococcus aureus`, another `S. aureus`, a third `MRSA` or
`Mazelenvirus IgM`. Before EpiSODIC detects anything, every name in the
case data is resolved to one pathogen, so that all cases of the same
pathogen are counted together, under the same formal name, whatever the
laboratory called them.

## Certain names are taken in, all others are held

A name resolves on its own only when it matches a known pathogen
**literally**. Letter case, spaces, hyphens and underscores do not
count; everything else does. A name is known when it is:

- a name in the [AMR package](https://amr-for-r.org)’s list of
  microorganisms, a former name included (see “Renamed species” below);
- a name or alias in EpiSODIC’s own catalogue of viruses and of groups
  defined by a resistance mechanism or pathotype, such as `MRSA`, `VRE`,
  `ESBL` or `STEC` (see
  [`episodic_pathogen_catalogue_table()`](https://msberends.github.io/EpiSODIC/reference/episodic_pathogen_catalogue_table.md));
- a pathogen an admin added (see “Pathogens of your own” below);
- a name an admin already decided on.

Any other name is **held**. Its cases are kept aside and counted by no
detector until an admin decides what the name means. EpiSODIC does not
guess: the nearest match of `S. aureus MRSA` is *Staphylococcus aureus*,
which would add every MRSA case to the count of all *S. aureus*. That
count looks plausible, and it is wrong. A held case is never lost. The
run after the decision takes it in, and any cluster it belongs to is
reported then, however long ago it was sampled.

A run that holds a name has the status `partial`, and logs a warning
that names each held name and its number of cases. When the matcher has
a suggestion that is a pathogen on the rare-trigger list, where a single
case can be an alarm, the warning is marked urgent.

The very first run against a database is refused while any name is held,
because that run sets the baseline every later run builds on. The names
it found are still recorded, so an admin can decide on them and start
the run again.

## Deciding on a name

Only an admin decides what a name means. In the dashboard, **Instance,
Pathogen names** lists every name waiting for a decision, the most
urgent first, with the matcher’s suggestion already filled in. A banner
above every screen says when names are waiting. For each name, an admin
can:

- **Count as this**: assign it to a pathogen, the suggestion or any
  other;
- **Not a pathogen**: exclude it (`Geen groei`, `Negatief`), so its
  cases are dropped, and counted in the run’s `n_cases_excluded`;
- **Withdraw decision**: resolve the name again as if no decision had
  been taken.

A decision takes effect at the next run. When the configuration file
sets `run.command`, the screen has a button that starts that run
straight away:

``` yaml
run:
  command: "Rscript /srv/episodic/run.R"
```

The same can be done from the R console:

``` r

library(EpiSODIC)
names <- episodic_pathogen_names("episodic.sqlite")
names[names$status == "held", c("reported", "n_held", "suggestion")]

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
```

Every decision is kept, with the admin who took it and when; a changed
decision is a new one, never an edit. Changing the pathogen of a name
whose cases are already on file moves those cases to the new pathogen at
the next run. Excluding such a name, or returning it to review, is
refused, because the cases already counted under it would otherwise be
left behind.

To be told when a name waits, set the `pathogen_names` notification
trigger; see
[`vignette("notifications")`](https://msberends.github.io/EpiSODIC/articles/notifications.md).
It is sent once per name, on the run that first holds it.

## Pathogens of your own

A pathogen that neither the AMR package nor the catalogue knows can be
added, in the dashboard or from the console. It receives an id of its
own (`L_1`, `L_2`, and so on) and can then be chosen for any name:

``` r

episodic_pathogen_add(
  "episodic.sqlite",
  name = "Klebsiella pneumoniae ST307",
  username = "admin",
  parent = "Klebsiella pneumoniae",
  definition = "Sequence type 307, as typed by the regional reference laboratory"
)
```

A pathogen of your own exists only in your instance. An exported case
carries its name, not its id, and a partner instance that imports it
holds the name until its own admin decides what it is.

## Pathogens that belong to another

A case of Norovirus genogroup II is a case of Norovirus as well. Every
case counts towards its own pathogen and towards each pathogen it
belongs to: genogroup II towards Norovirus, MRSA towards *Staphylococcus
aureus*, STEC towards *Escherichia coli*, ESBL- and
carbapenemase-producing Enterobacterales towards Enterobacterales. These
links are the catalogue’s, plus the parent you give a pathogen of your
own, followed along the whole chain. A species in the AMR package does
not count towards its genus: counting every *Klebsiella pneumoniae*
under *Klebsiella* would be a choice about surveillance, not a fact of
taxonomy.

Each pathogen counted this way has streams, detection and clusters of
its own. At the pathogen above, a patient’s cases are taken again as
episodes, under that pathogen’s own episode length: a patient with a
genogroup I and a genogroup II positive in one week is one Norovirus
case. A cluster of genogroup II and the Norovirus cluster it raises are
one rise seen twice, and are weighed against each other as the levels of
one pathogen are: the one that describes the rise best stays in the
queue, and the other is shown on its dossier. The dashboard reads a
pathogen’s cases by the same rule as the run, so a Norovirus stream
shows the cases the run counted in it.

## Renamed species

Taxonomy changes: *Candida auris* is now *Candidozyma auris*. The AMR
package keeps every former name as a synonym of the current one, so a
case reported under the former name is counted under the current one,
with the name the laboratory delivered kept beside it. When an update of
the AMR package renames a species that already has cases, the next run
moves its cases and streams to the new name and id. Each stream keeps
its history, clusters and assessments; only its key is recomputed, since
streams are keyed on the pathogen’s id. The dossier header and the
Pathogen names screen show the name it had before, such as *formerly
Clostridium difficile* under *Clostridioides difficile*: the latest
synonym in the AMR package that is older than the current name. A
synonym described after the current name, a species later folded into
it, is never shown as a former name.

When two species that both have cases are merged into one, EpiSODIC does
not merge their counts on its own: the history of each would change in a
way no earlier assessment saw. The name is flagged on the Pathogen names
screen, and every run is `partial` and logs the merge until an admin
decides.

## The catalogue

EpiSODIC’s catalogue holds what the AMR package does not: viruses, and
groups defined by a resistance mechanism or a pathotype rather than by
taxonomy. The viruses are those behind the viral diseases under EU
surveillance (Commission Implementing Decision (EU) 2018/945) and those
of a routine diagnostic virology panel, each named and placed after the
[ICTV](https://ictv.global) Virus Metadata Resource (Master Species List
41), with its NCBI taxonomy id. The groups follow the EUCAST guidelines
for the detection of resistance mechanisms, and the established *E.
coli* pathotypes. Each alias is a name a laboratory writes for exactly
that entity, in English, Dutch, German, French or Spanish; an
abbreviation that names more than one virus (`RV`, `NV`) is left out on
purpose. A virus that is not in the catalogue is held like any other
unknown name, and can be added as a pathogen of your own. The whole
catalogue can be read with:

``` r

episodic_pathogen_catalogue_table(aliases = TRUE)
```

## Configuration names

The pathogen names in the configuration (the pathogen configuration
file, `rare_trigger.pathogens` and `same_place.overrides`) are resolved
the same way, but they are never held: a name there that does not
resolve stops the run, because a setting that silently applies to
nothing is a setting nobody notices is missing.
