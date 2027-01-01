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

#' Collapse one outbreak seen at several levels into one dossier
#'
#' The lattice watches the same cases at up to five levels at once, so a
#' single ward outbreak is a signal on that ward, in that hospital, and -
#' if it is large enough - in the area, the province and the region. All
#' five are true. Only one of them is a dossier worth opening, and which
#' one depends on where the rise actually sits:
#'
#' - A child suppresses its parent when it accounts for most of the
#'   parent's rise. The rise is local; the wider view is a restatement.
#' - A parent suppresses its children when each of them accounts for
#'   under half of its rise. The rise is diffuse; separate dossiers per
#'   area would be the same outbreak, filed five times. That holds for a
#'   single flagged child as much as for several: a region whose rise
#'   lies mostly outside the one province that crossed its own threshold
#'   is a regional rise, and the province is part of it.
#' - Between the two - a child holding more than half of its parent's
#'   rise but not dominating it - both stay, since neither view clearly
#'   explains the other.
#' - Before either, and only within one scale (`scale.epidemic_levels`):
#'   a parent takes its children when two or more of them lie mostly
#'   inside it and together hold at least `children_min_coverage` of its
#'   cases. Two wards of one hospital inside its institution cluster are
#'   one hospital outbreak, and the institution, being mostly those wards,
#'   is the one dossier that describes it whole. Left to the rules above,
#'   one ward would take the institution and the other stand beside it,
#'   the same event filed again. Across the scale boundary the rule does
#'   not apply: two care homes inside a regional cluster are two outbreaks
#'   and one epidemic, each home its own dossier for the help it needs and
#'   the region tracked as a whole, tied together by the epidemic link
#'   (`episodic_cluster_link`) rather than filed one behind the other. Nor
#'   does any one of the homes take the region there, however much of its
#'   rise it holds: a parent made of several children is the sum of them,
#'   a restatement of none.
#'
#' A parent's rise is its excess over expectation where the detection
#' behind it supplies one: the cases of that detection's window, less
#' the number its baseline expected there, both from the one detection
#' so that the two cover the same weeks. A regional cluster holds every
#' case of its weeks, background included, and measured against all of
#' them a whole care-home outbreak that is the entire reason the region
#' alarmed is a minority of its cases. Measured that way, the outbreak
#' read as one part of a diffuse rise and was filed behind the regional
#' dossier, and the dossier left standing was mostly background. Where no
#' detection supplies an expectation (`same_place`, `rare_trigger`), the
#' rise is the parent's cases, as there is nothing else to measure it
#' by. See `episodic_suppression_basis()`.
#'
#' Which cluster is a child of which is decided by the cases they share,
#' at any two levels, not by a fixed list of level pairs: shared cases
#' are what nesting means, and a fixed list misses every pair it does not
#' name. An institution's outbreak and the area alarm it causes share
#' their cases although no geographic chain runs from one to the other,
#' and where no province is configured an area and the region would
#' otherwise never be compared at all.
#'
#' The two directions are not symmetric. A child explaining most of a
#' parent's rise makes the parent a restatement at any two levels. A
#' parent files children behind itself only along the chains where a
#' child is part of it by construction, ward into institution and area
#' into province into region (`episodic_suppression_absorbs()`), and only
#' children that lie mostly inside it
#' (`episodic_suppression_containment()`). A ward or institution outbreak
#' built into a diffuse regional rise is the more actionable of the two,
#' and filing it behind the vaguer one would hide it; and a hospital's
#' patients live in many areas, so its outbreak is not part of any one
#' area's rise. The rule for several children is the exception, at any
#' two levels of one scale: a parent that is mostly its children's cases
#' is no vaguer than they are.
#'
#' One event is also one dossier across the names its cases are counted
#' under (MRSA and *Staphylococcus aureus*; NDM-*Klebsiella pneumoniae*,
#' CPE and *K. pneumoniae*): the dossier of the most specific name, with a
#' broader name's cluster filed behind it unless that rises beyond the
#' event. That is settled after the levels of each pathogen, by patient
#' rather than by case, and never files a resistant name or one on the
#' rare-trigger list behind a broader one
#' (`episodic_suppression_across_names()`).
#'
#' Nothing is discarded. A suppressed cluster keeps its cases, its
#' history and its assessment, and is attached to the cluster that
#' suppressed it (`episodic_cluster.suppressed_by`), which is where the
#' dossier shows it.
#'
#' Chains are not formed. `suppressed_by` is followed exactly one step
#' by everything that reads it (`episodic_db_clusters_suppressed_by()`,
#' the dossier), so a cluster suppressed this run never goes on to
#' suppress another, and a cluster that has already absorbed one is
#' never itself suppressed. Without that, the geographic chain
#' (area -> province -> region) could put a cluster behind one that is
#' itself behind a third: the reader follows the link out of the queue
#' and lands somewhere that is also not in the queue, and the cluster at
#' the far end is shown on no dossier at all. First writer wins, and the
#' effect of the rule is always to leave a cluster visible rather than
#' to hide it - which is the direction a surveillance system should err
#' in. Two rules are the exception to "never itself suppressed": the one
#' for several children, where an institution that took two of its wards
#' can be one of the places an area outbreak is made of (where the area is
#' outbreak scale), and the one between names, where a *S. aureus*
#' institution that took two of its wards is explained by MRSA there. The
#' cluster then hands up what it held, so every cluster still points
#' straight at the one dossier it is shown on.
#'
#' Recomputed from scratch every run: a rise that was local last week and
#' has spread this week must be able to change which cluster survives, and
#' a suppression nothing justifies any more has to lift.
#'
#' Everything the comparison needs is read up front, in two batched
#' queries: which cases each candidate cluster holds, and which of them
#' somebody has assessed. The comparison itself then runs in memory.
#' Read per parent and per child instead, a backfill that opens
#' thousands of clusters asks the database tens of thousands of
#' questions, one round trip each, inside the run's transaction.
#'
#' @param con A [DBI::DBIConnection-class].
#' @param config The resolved configuration; uses `config$suppression`.
#' @param progress_every Seconds between progress lines while the pass
#'   runs. A pass that finishes sooner writes none; one that does not
#'   says how far it has got, rather than leaving the log silent.
#' @return Invisibly, the number of clusters suppressed.
#' @keywords internal
#' @noRd
episodic_suppress_lattice <- function(con, config, progress_every = 30) {
  sup <- config$suppression
  child_dominance <- as.numeric(sup$child_dominance_threshold %||% 0.7)
  parent_diffuse <- as.numeric(sup$parent_diffuse_threshold %||% 0.5)
  min_children <- as.integer(sup$parent_min_flagged_children %||% 1L)
  min_coverage <- as.numeric(sup$children_min_coverage %||% 0.5)

  clusters <- episodic_db_clusters_for_suppression(con)
  if (nrow(clusters) == 0) {
    episodic_trace("Suppression: no open cluster to weigh")
    return(invisible(0L))
  }

  # Every run starts from no suppression at all, so that last run's
  # verdict cannot outlive the picture that justified it. One statement,
  # not one per suppressed cluster - the set is exactly what the WHERE
  # clause selects, so there is nothing for a loop to add.
  if (any(!is.na(clusters$suppressed_by))) {
    episodic_db_execute(
      con,
      "UPDATE episodic_cluster SET suppressed_by = NULL WHERE suppressed_by IS NOT NULL"
    )
  }
  if (any(!is.na(clusters$would_be_suppressed_by))) {
    episodic_db_execute(
      con,
      paste0(
        "UPDATE episodic_cluster SET would_be_suppressed_by = NULL ",
        "WHERE would_be_suppressed_by IS NOT NULL"
      )
    )
  }
  clusters$suppressed_by <- NA_integer_

  pathogens <- unique(clusters$pathogen)
  links <- episodic_db_cluster_case_dates_batch(con, clusters$cluster_id)
  case_ids_of <- split(links$case_id, links$cluster_id)
  case_dates <- stats::setNames(as.Date(links$sample_date), links$case_id)
  cases_of <- function(id) {
    ids <- case_ids_of[[as.character(id)]]
    if (is.null(ids)) integer(0) else ids
  }
  detections <- episodic_db_cluster_detection_windows(con, clusters$cluster_id)
  windows <- episodic_suppression_windows(detections)
  assessed_ids <- episodic_db_assessed_cluster_ids(con, clusters$cluster_id)
  episodic_trace(
    "Suppression: weighing ",
    episodic_trace_n(nrow(clusters), "cluster"),
    " of ",
    episodic_trace_n(length(pathogens), "pathogen"),
    " (",
    episodic_trace_n(nrow(links), "case link"),
    if (length(assessed_ids) > 0) {
      paste0("; ", length(assessed_ids), " assessed, and so left as they are")
    } else {
      ""
    },
    ")"
  )

  # Every cluster that has been suppressed this run, and every cluster
  # that has suppressed one. A cluster in either set is out of the
  # running for the other role - see this function's own documentation
  # for why chains are refused rather than resolved - and a cluster
  # already suppressed is not suppressed again: the first writer wins,
  # rather than whichever parent happens to be weighed last.
  suppressed_ids <- integer(0)
  suppressor_ids <- integer(0)
  # Who each suppressed cluster was filed behind, for the one rule that
  # may file a suppressor itself and so has to move what it held.
  filed_behind <- integer(0)
  free_to_suppress <- function(id) !(id %in% suppressed_ids)
  free_to_be_suppressed <- function(id) {
    !(id %in% suppressor_ids) && !(id %in% suppressed_ids)
  }
  file_behind <- function(child_id, parent_id) {
    applied <- episodic_suppression_apply(con, child_id, parent_id, assessed_ids)
    if (applied > 0L) {
      suppressed_ids <<- c(suppressed_ids, child_id)
      suppressor_ids <<- union(suppressor_ids, parent_id)
      filed_behind[as.character(child_id)] <<- parent_id
    }
    applied
  }
  # What a cluster that is itself filed had taken goes to the same place,
  # so every link stays one step.
  hand_up <- function(held, to) {
    for (id in held) {
      episodic_db_cluster_set_suppressed_by(con, id, to)
      filed_behind[as.character(id)] <<- to
    }
  }

  n_suppressed <- 0L
  n_by_child <- 0L
  n_by_parent <- 0L
  n_by_children <- 0L
  last_progress <- Sys.time()
  # One parent level weighed against one child level. `pair` names the
  # two levels, and whether a parent may file a child of that level
  # behind itself (`absorbs`).
  weigh <- function(parents, children, pair) {
    for (p in seq_len(nrow(parents))) {
      parent <- parents[p, ]
      overlapping <- children[
        episodic_suppression_overlaps(parent, children),
      ]
      if (nrow(overlapping) == 0) {
        next
      }

      parent_cases <- cases_of(parent$cluster_id)
      # Nothing to measure a share against. Zero shares would otherwise
      # read as "spread thinly across the children", which is a
      # statement about the data this parent does not have.
      if (length(parent_cases) == 0) {
        next
      }

      basis <- episodic_suppression_basis(
        parent_cases,
        windows[windows$cluster_id == parent$cluster_id, , drop = FALSE],
        case_dates
      )
      shares <- vapply(
        overlapping$cluster_id,
        function(child_id) {
          length(intersect(basis$cases, cases_of(child_id))) / basis$rise
        },
        numeric(1)
      )
      contained <- vapply(
        overlapping$cluster_id,
        function(child_id) {
          episodic_suppression_containment(parent_cases, cases_of(child_id))
        },
        numeric(1)
      )
      # Overlapping in time at the child level is not being one of the
      # parent's children: a ward cluster in another hospital overlaps
      # every institution cluster of the same weeks and shares none of
      # its cases. Its share of zero is not a measurement of a rise
      # spread thinly across this parent - there is nothing of the
      # parent in it to measure - so it is no child of this parent,
      # neither counted towards a diffuse rise nor suppressed by one.
      own <- contained > 0
      overlapping <- overlapping[own, , drop = FALSE]
      shares <- shares[own]
      contained <- contained[own]
      if (length(shares) == 0) {
        next
      }

      # Several children that together are most of the parent: one
      # outbreak at several places, which the parent, holding exactly
      # those places, describes whole. It takes them all, and is
      # weighed before any one child may take the parent.
      inside_any <- contained >= child_dominance
      covered <- if (sum(inside_any) >= 2L) {
        episodic_suppression_coverage(
          parent_cases,
          lapply(overlapping$cluster_id[inside_any], cases_of)
        )
      } else {
        0
      }
      if (covered >= min_coverage) {
        same_scale <- identical(
          episodic_scale_for_level(pair$child, config),
          episodic_scale_for_level(pair$parent, config)
        )
        # Across the scale boundary the parent is the sum of several
        # outbreaks, a restatement of none of them: all stand.
        if (!same_scale) {
          next
        }
        if (free_to_suppress(parent$cluster_id)) {
          for (child_id in overlapping$cluster_id[inside_any]) {
            if (child_id %in% suppressed_ids) {
              next
            }
            # A child that has already taken clusters of its own hands
            # them up to this parent, so every link stays one step.
            held <- as.integer(names(filed_behind)[filed_behind == child_id])
            applied <- file_behind(child_id, parent$cluster_id)
            if (applied == 0L) {
              next
            }
            n_suppressed <<- n_suppressed + applied
            n_by_children <<- n_by_children + applied
            suppressor_ids <<- setdiff(suppressor_ids, child_id)
            hand_up(held, parent$cluster_id)
          }
        }
        next
      }

      dominant <- which(shares >= child_dominance)
      if (length(dominant) > 0) {
        # The largest child of a parent it dominates: one cluster
        # survives, and it is the one the cases are actually in.
        strongest <- dominant[which.max(shares[dominant])]
        winner <- overlapping$cluster_id[strongest]
        if (
          free_to_suppress(winner) &&
            free_to_be_suppressed(parent$cluster_id)
        ) {
          applied <- file_behind(parent$cluster_id, winner)
          n_suppressed <<- n_suppressed + applied
          n_by_child <<- n_by_child + applied
        }
        next
      }

      inside <- contained >= child_dominance &
        pair$absorbs
      diffuse <- all(shares < parent_diffuse) &&
        sum(inside) >= min_children
      if (diffuse && free_to_suppress(parent$cluster_id)) {
        for (child_id in overlapping$cluster_id[inside]) {
          if (!free_to_be_suppressed(child_id)) {
            next
          }
          applied <- file_behind(child_id, parent$cluster_id)
          n_suppressed <<- n_suppressed + applied
          n_by_parent <<- n_by_parent + applied
        }
      }
    }
  }

  for (i in seq_along(pathogens)) {
    pathogen <- pathogens[i]
    if (
      as.numeric(difftime(Sys.time(), last_progress, units = "secs")) >=
        progress_every
    ) {
      episodic_trace(
        "Suppression: pathogen ",
        i,
        " of ",
        length(pathogens),
        ", ",
        episodic_trace_n(n_suppressed, "cluster"),
        " suppressed so far"
      )
      last_progress <- Sys.time()
    }
    same_pathogen <- clusters[clusters$pathogen == pathogen, ]
    for (pair in episodic_suppression_pairs()) {
      parents <- same_pathogen[same_pathogen$level == pair$parent, ]
      children <- same_pathogen[same_pathogen$level == pair$child, ]
      if (nrow(parents) == 0 || nrow(children) == 0) {
        next
      }
      weigh(parents, children, pair)
    }
  }

  # Then between the names one case is counted under: a genogroup II
  # cluster and the Norovirus cluster it raised, or CPE and the species,
  # are one event. After the lattice within each pathogen, so that each
  # restatement there is settled first.
  n_by_name <- 0L
  related <- episodic_suppression_related(con, unique(clusters$pathogen_id), config)
  if (!is.null(related)) {
    named <- clusters$cluster_id[
      clusters$pathogen_id %in% c(related$links$broad, related$links$specific)
    ]
    plan <- episodic_suppression_across_names(
      clusters = clusters,
      held = filed_behind,
      cases = episodic_suppression_cases(con, named),
      detections = detections,
      related = related,
      assessed_ids = assessed_ids,
      episode_days = episodic_suppression_episode_days(con, related$ranking$pathogen_id),
      lineage = episodic_suppression_lineage(con),
      config = config
    )
    for (i in seq_len(nrow(plan))) {
      if (plan$rule[i] == "moved") {
        hand_up(plan$cluster_id[i], plan$behind[i])
        next
      }
      held <- as.integer(names(filed_behind)[filed_behind == plan$cluster_id[i]])
      applied <- file_behind(plan$cluster_id[i], plan$behind[i])
      if (applied == 0L) {
        next
      }
      hand_up(held, plan$behind[i])
      n_suppressed <- n_suppressed + applied
      n_by_name <- n_by_name + (plan$rule[i] == "specific")
      n_by_parent <- n_by_parent + (plan$rule[i] == "diffuse")
      n_by_children <- n_by_children + (plan$rule[i] == "children")
    }
  }

  how <- episodic_trace_nonzero(c(
    "behind a finer level that holds most of their cases" = n_by_child,
    "behind a coarser level they are scattered parts of" = n_by_parent,
    "behind a coarser level they make up together" = n_by_children,
    "behind a more specific pathogen" = n_by_name
  ))
  episodic_trace(
    "Suppression: ",
    if (n_suppressed == 0) "none" else n_suppressed,
    " of ",
    episodic_trace_n(nrow(clusters), "cluster"),
    " filed as the same event as another",
    if (nzchar(how)) paste0(" (", how, ")") else ""
  )
  invisible(n_suppressed)
}

#' The lattice's levels, the finest first
#' @keywords internal
#' @noRd
episodic_suppression_levels <- c(
  "pathogen_ward", "pathogen_institution", "pathogen_area",
  "pathogen_province", "pathogen_region"
)

#' Which levels are weighed against which
#'
#' Every finer level against every coarser one, parents from the finest
#' up and, for each, children from the nearest down: shared cases decide
#' whether two clusters are nested (see `episodic_suppress_lattice()`),
#' so no pair of levels is ruled out in advance. The order is what makes
#' "first writer wins" deterministic, and it settles each restatement at
#' the lowest level that explains it before a coarser parent is weighed.
#' @keywords internal
#' @noRd
episodic_suppression_pairs <- function() {
  levels <- episodic_suppression_levels
  pairs <- list()
  for (p in seq(2, length(levels))) {
    for (ch in rev(seq_len(p - 1))) {
      pairs[[length(pairs) + 1]] <- list(
        child = levels[ch],
        parent = levels[p],
        absorbs = episodic_suppression_absorbs(levels[ch], levels[p])
      )
    }
  }
  pairs
}

#' Whether a parent may file a child of this level behind itself
#'
#' Along the chains where every case of the child level lies in one unit
#' of the parent level: ward in institution, and the geographic chain.
#' See `episodic_suppress_lattice()`.
#' @keywords internal
#' @noRd
episodic_suppression_absorbs <- function(child_level, parent_level) {
  chains <- list(
    c("pathogen_ward", "pathogen_institution"),
    c("pathogen_area", "pathogen_province", "pathogen_region")
  )
  any(vapply(
    chains,
    function(chain) {
      child_level %in% chain && parent_level %in% chain &&
        match(child_level, chain) < match(parent_level, chain)
    },
    logical(1)
  ))
}

#' The rise a parent's children are measured against
#'
#' The parent's excess in the window of its most recent detection that
#' supplies an expectation: that detection's own case count less its own
#' expected count, so both cover the same weeks, and the cases counted
#' towards it are the parent's cases inside that window. The cluster's
#' own `expected` cannot serve: it belongs to the run that last detected
#' the cluster, while the cluster's cases accumulate over its lifetime.
#' Several detections of that run supply one: the widest window is taken,
#' and of equally wide ones the largest expected count, the cautious
#' direction as in `episodic_reconcile_merge_detections()`.
#'
#' An excess under one case is taken as one: a parent its baseline
#' accounts for entirely has no rise of its own, and any child sharing a
#' case with it in that window explains all there is.
#'
#' With no detection supplying an expectation, the rise is the parent's
#' cases, all of them.
#'
#' @param parent_cases The parent's `case_id`s.
#' @param window The parent's row of `episodic_suppression_windows()`, or
#'   no row.
#' @param case_dates Sample dates, named by `case_id`.
#' @return A list: `cases` (the parent's cases the rise is made of) and
#'   `rise` (the number they are measured against).
#' @keywords internal
#' @noRd
episodic_suppression_basis <- function(parent_cases, window, case_dates) {
  if (nrow(window) == 0) {
    return(list(cases = parent_cases, rise = length(parent_cases)))
  }
  dates <- case_dates[as.character(parent_cases)]
  inside <- !is.na(dates) &
    dates >= as.Date(window$first_day[1]) &
    dates <= as.Date(window$last_day[1])
  list(
    cases = parent_cases[inside],
    rise = max(1, window$n_cases[1] - window$expected[1])
  )
}

#' Each cluster's measuring window, from its detections
#'
#' @param detections From `episodic_db_cluster_detection_windows()`.
#' @return One row per cluster that has a detection with an expectation:
#'   `cluster_id`, `first_day`, `last_day`, `n_cases`, `expected`.
#' @keywords internal
#' @noRd
episodic_suppression_windows <- function(detections) {
  empty <- data.frame(
    cluster_id = integer(0),
    first_day = character(0),
    last_day = character(0),
    n_cases = integer(0),
    expected = numeric(0),
    stringsAsFactors = FALSE
  )
  detections <- detections[!is.na(detections$expected), , drop = FALSE]
  if (nrow(detections) == 0) {
    return(empty)
  }
  width <- as.numeric(as.Date(detections$last_day) - as.Date(detections$first_day))
  detections <- detections[order(
    detections$cluster_id,
    -detections$run_id,
    -width,
    -detections$expected
  ), , drop = FALSE]
  best <- detections[!duplicated(detections$cluster_id), , drop = FALSE]
  rownames(best) <- NULL
  best[, names(empty)]
}

#' How much of a child lies inside its parent
#'
#' @return The share of the child's cases the parent also holds, 0 to 1;
#'   0 for a child with no cases.
#' @keywords internal
#' @noRd
episodic_suppression_containment <- function(parent_cases, child_cases) {
  if (length(child_cases) == 0) {
    return(0)
  }
  length(intersect(parent_cases, child_cases)) / length(child_cases)
}

#' How much of a parent its children hold between them
#'
#' @param parent_cases The parent's `case_id`s.
#' @param children_cases A list of each child's `case_id`s.
#' @return The share of the parent's cases that some child also holds,
#'   0 to 1; 0 for a parent with no cases.
#' @keywords internal
#' @noRd
episodic_suppression_coverage <- function(parent_cases, children_cases) {
  if (length(parent_cases) == 0) {
    return(0)
  }
  length(intersect(parent_cases, unlist(children_cases))) / length(parent_cases)
}

#' Do two clusters describe the same episode in time?
#' @keywords internal
#' @noRd
episodic_suppression_overlaps <- function(parent, children) {
  as.Date(children$first_day) <= as.Date(parent$last_day) &
    as.Date(children$last_day) >= as.Date(parent$first_day)
}

#' Record one suppression, unless it would suppress an assessed cluster
#'
#' A cluster somebody has already classified stays in the queue whatever
#' the lattice says about it: the board's own record of a decision is not
#' something a later run gets to hide. What it would have been filed
#' under is recorded instead (`would_be_suppressed_by`), so its dossier
#' can say that it and that cluster are the same rise, rather than
#' leaving two dossiers that read as two events.
#'
#' @param assessed_ids The `cluster_id`s with at least one assessment
#'   event, read once for the whole pass.
#' @keywords internal
#' @noRd
episodic_suppression_apply <- function(con,
                                       cluster_id,
                                       suppressed_by,
                                       assessed_ids) {
  if (cluster_id %in% assessed_ids) {
    episodic_db_cluster_set_would_be_suppressed_by(con, cluster_id, suppressed_by)
    return(0L)
  }
  episodic_db_cluster_set_suppressed_by(con, cluster_id, suppressed_by)
  1L
}
