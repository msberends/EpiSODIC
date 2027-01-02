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

# One event, one dossier, across the names its cases are counted under.
#
# A case of NDM-Klebsiella pneumoniae is a case of K. pneumoniae and of
# CPE as well (R/pathogen_family.R), so one outbreak can raise a cluster
# under each name. `episodic_suppress_lattice()` settles the levels of one
# pathogen first; what stands after that is weighed here, name against
# name, and the event keeps the dossier of its most specific one.

#' How specific each pathogen's name is, for the dossier rule
#'
#' A **marker name** is a group of the marker table (MRSA, CPE), a species
#' with a marker, or anything that belongs to one: it says something about
#' an isolate beyond what organism it is. Marker names come before every
#' other name, and a name always comes before what it belongs to.
#'
#' Two marker names can hold the same patients without either belonging to
#' the other (an isolate with NDM and ESBL is a case of both groups). The
#' order between those is a convention, not a measurement: first the one on
#' the rare-trigger list, then the one with the higher `severity_weight`,
#' then the marker table's own order. Each counts with what it belongs to,
#' so NDM-*Klebsiella pneumoniae* is as rare as CPE is.
#'
#' **Protected** names are the marker names and the names on the
#' rare-trigger list: a cluster of one is never filed behind a cluster of a
#' less specific name.
#'
#' @param pathogen_ids The pathogens to order.
#' @param ancestry From `episodic_pathogen_ancestry()`.
#' @param rare_ids Ids of the pathogens on the rare-trigger list.
#' @param severity Severity weights, named by pathogen id; a pathogen not
#'   in it weighs 1, the schema default.
#' @return A data frame with `pathogen_id`, `is_marker` and `protected`,
#'   the most specific name first.
#' @keywords internal
#' @noRd
episodic_suppression_specificity <- function(pathogen_ids,
                                             ancestry,
                                             rare_ids = character(0),
                                             severity = numeric(0)) {
  table <- episodic_marker_catalogue()
  groups <- unique(table$rules$group[order(match(table$rules$marker, table$markers$marker))])
  about <- lapply(unique(pathogen_ids), function(id) {
    above <- ancestry$ancestor_id[ancestry$pathogen_id == id]
    names <- c(id, above)
    weight <- severity[names]
    data.frame(
      pathogen_id = id,
      is_marker = any(names %in% groups) || any(episodic_is_combined(names)),
      is_rare = any(names %in% rare_ids),
      protected = id %in% rare_ids,
      severity = max(ifelse(is.na(weight), 1, weight)),
      # A name outside every group sorts behind those in one.
      group = min(match(names, groups), length(groups) + 1L, na.rm = TRUE),
      n_above = length(above),
      stringsAsFactors = FALSE
    )
  })
  about <- do.call(rbind, about)
  about$protected <- about$protected | about$is_marker
  # Among names that are not marker names only what belongs to what says
  # which is the more specific.
  marked <- about$is_marker
  about <- about[order(
    -marked,
    ifelse(marked, -about$is_rare, 0),
    ifelse(marked, -about$severity, 0),
    ifelse(marked, about$group, 0),
    -about$n_above,
    about$pathogen_id
  ), , drop = FALSE]
  rownames(about) <- NULL
  about[, c("pathogen_id", "is_marker", "protected")]
}

#' Which cases of two names are one patient's episode of one organism
#'
#' The same case row counted under both names, or two rows of the same
#' patient taken fewer than `episode_days` apart whose organisms can be one
#' (a laboratory that copies a row under a resistant name delivers two).
#' Organisms can be one when the species of either lies within the other:
#' *Klebsiella pneumoniae* and a bare CPE, never *K. pneumoniae* and
#' *Escherichia coli*, however soon after each other a patient carried
#' both.
#'
#' @param cases Case links of the broader name's clusters: `cluster_id`,
#'   `case_id`, `patient_key`, `day` (numeric), `species`.
#' @param specific The same of the more specific names' clusters.
#' @param episode_days The broader name's episode length.
#' @param same_organism A function of two species ids.
#' @return A data frame of pairs: `cluster_id`, `case_id`, `specific_id`
#'   (the other cluster), `specific_case`.
#' @keywords internal
#' @noRd
episodic_suppression_pairs_by_patient <- function(cases,
                                                  specific,
                                                  episode_days,
                                                  same_organism) {
  pairs <- merge(
    cases[, c("cluster_id", "case_id", "patient_key", "day", "species")],
    specific[, c("cluster_id", "case_id", "patient_key", "day", "species")],
    by = "patient_key",
    suffixes = c("", ".s")
  )
  pairs <- pairs[abs(pairs$day - pairs$day.s) < episode_days, , drop = FALSE]
  if (nrow(pairs) > 0) {
    kinds <- unique(pairs[, c("species", "species.s")])
    alike <- vapply(seq_len(nrow(kinds)), function(i) {
      same_organism(kinds$species[i], kinds$species.s[i])
    }, logical(1))
    at <- match(
      paste(pairs$species, pairs$species.s, sep = "\r"),
      paste(kinds$species, kinds$species.s, sep = "\r")
    )
    pairs <- pairs[alike[at], , drop = FALSE]
  }
  data.frame(
    cluster_id = pairs$cluster_id,
    case_id = pairs$case_id,
    specific_id = pairs$cluster_id.s,
    specific_case = pairs$case_id.s
  )
}

#' Would a detection still stand without some of its cases?
#'
#' Asked of a broader name's detection with the cases a more specific name
#' explains taken out: what is left is judged by the detector's own rule,
#' as this run's configuration has it. For `same_place` that is its count
#' within its window; for `rare_trigger` its number of cases; for the
#' statistical detectors the threshold the detection was raised over and,
#' for all but a season detector, the effect-size floor their signals have
#' to clear. CUSUM keeps no weekly threshold, so its floor is measured from
#' what it expected.
#'
#' A detection whose threshold is not on file is taken to stand while it
#' has a case left: what cannot be measured is not explained away.
#'
#' @param detection One row of `episodic_db_cluster_detection_windows()`.
#' @param days_left Days (numeric) of the cluster's cases in the
#'   detection's window that are not explained.
#' @param n_removed How many cases in that window are.
#' @param floor `config$effect_size_floor`.
#' @return `TRUE` or `FALSE`.
#' @keywords internal
#' @noRd
episodic_suppression_still_stands <- function(detection, days_left, n_removed, floor) {
  if (n_removed == 0) {
    return(TRUE)
  }
  left <- detection$n_cases - n_removed
  if (left <= 0) {
    return(FALSE)
  }
  params <- jsonlite::fromJSON(detection$params)
  if (detection$detector == "rare_trigger") {
    return(left >= (params$min_cases %||% 1))
  }
  if (detection$detector == "same_place") {
    required <- params$n_required %||% params$rule_n
    return(length(episodic_same_place_hit_windows(
      sort(days_left),
      n = required, k_days = params$rule_k_days
    )) > 0)
  }
  threshold <- if (detection$detector == "cusum") detection$expected else detection$upperbound
  if (is.na(threshold)) {
    return(TRUE)
  }
  # A detection counts its whole stream; a regional cluster holds the
  # cases of the places where the rise sits. What is over the threshold
  # without the explained cases is at most the cluster's own unexplained
  # ones: the rest is the background of other places.
  left <- min(left, threshold + length(days_left))
  if (left <= threshold || detection$detector %in% episodic_season_detectors) {
    return(left > threshold)
  }
  episodic_reconcile_clears_floor(
    episodic_reconcile_candidate_metrics(list(
      n_cases = left, expected = detection$expected, upperbound = threshold
    )),
    floor$min_excess_over_upperbound %||% NA,
    floor$min_ratio_observed_expected %||% NA
  )
}

#' Which clusters are filed behind a cluster of another name
#'
#' Every pathogen that is broader than another with a cluster is taken in
#' turn, the most specific first, and each of its clusters still standing
#' is weighed against the clusters of the more specific names, found by the
#' patients they share (`episodic_suppression_pairs_by_patient()`):
#'
#' - It is filed behind the more specific cluster that explains it: one
#'   that holds at least `child_dominance_threshold` of its rise (at most
#'   the cases it holds itself in that window), where without those
#'   patients none of its detections would stand
#'   (`episodic_suppression_still_stands()`). Several protected clusters of
#'   the same scale can explain it together (MRSA on three wards, each its
#'   own dossier); it is then filed behind the one holding most of it, and
#'   of those holding as much behind the one nearest to its own level, so
#'   that a hospital's cluster is shown on that hospital's dossier rather
#'   than on the region's.
#' - Where it is not explained it rises beyond the specific event, and
#'   keeps a dossier of its own. A more specific cluster that is not
#'   protected is then filed behind it where it is part of it by the rules
#'   that hold between two levels: a small part of a diffuse rise, or one
#'   of several that make it up.
#'
#' Only a more specific cluster that lies mostly inside the broader one, in
#' the broader one's own days, explains it: MRSA rising all over the region
#' does not make a ward's *S. aureus* cluster a restatement of the regional
#' dossier.
#'
#' @param clusters From `episodic_db_clusters_for_suppression()`.
#' @param held The clusters filed behind another so far: cluster ids named
#'   by the cluster filed.
#' @param cases Case links as `episodic_suppression_pairs_by_patient()`
#'   takes them, for the clusters of every pathogen in `related`.
#' @param detections From `episodic_db_cluster_detection_windows()`.
#' @param related From `episodic_suppression_related()`.
#' @param assessed_ids Clusters somebody has assessed: they stand whatever
#'   explains them.
#' @param episode_days Episode lengths, named by pathogen id.
#' @param lineage A function giving the taxa a species lies within
#'   (`episodic_taxon_lineage()`).
#' @param config The resolved configuration.
#' @return A data frame with `cluster_id`, `behind` and `rule`
#'   (`"specific"`, `"diffuse"` or `"children"`, or `"moved"` for a cluster
#'   that was filed already and goes to another), in the order they apply.
#' @keywords internal
#' @noRd
episodic_suppression_across_names <- function(clusters,
                                              held,
                                              cases,
                                              detections,
                                              related,
                                              assessed_ids,
                                              episode_days,
                                              lineage,
                                              config) {
  sup <- config$suppression
  child_dominance <- as.numeric(sup$child_dominance_threshold %||% 0.7)
  parent_diffuse <- as.numeric(sup$parent_diffuse_threshold %||% 0.5)
  min_children <- as.integer(sup$parent_min_flagged_children %||% 1L)
  min_coverage <- as.numeric(sup$children_min_coverage %||% 0.5)

  same_organism <- function(a, b) a %in% lineage(b) || b %in% lineage(a)
  clusters$scale <- vapply(clusters$level, episodic_scale_for_level, character(1), config = config)
  at <- stats::setNames(seq_len(nrow(clusters)), clusters$cluster_id)
  about <- function(id, column) clusters[[column]][at[as.character(id)]]
  windows <- episodic_suppression_windows(detections)
  case_dates <- stats::setNames(
    as.Date(cases$day, origin = "1970-01-01"),
    cases$case_id
  )
  head_of <- function(ids) {
    behind <- unname(held[as.character(ids)])
    as.integer(ifelse(is.na(behind), ids, behind))
  }
  members_of <- split(cases$case_id, cases$cluster_id)
  filed <- list()
  file <- function(id, behind, rule) {
    filed[[length(filed) + 1L]] <<- data.frame(
      cluster_id = id, behind = behind, rule = rule, stringsAsFactors = FALSE
    )
    # An assessed cluster stands, so it keeps what is filed behind it.
    if (!id %in% assessed_ids) {
      held[names(held)[held == id]] <<- behind
      held[as.character(id)] <<- behind
    }
  }

  ranking <- related$ranking
  levels <- episodic_suppression_levels
  for (broad_id in ranking$pathogen_id[ranking$pathogen_id %in% related$links$broad]) {
    specific_ids <- related$links$specific[related$links$broad == broad_id]
    broad <- clusters[
      clusters$pathogen_id == broad_id & !clusters$cluster_id %in% as.integer(names(held)), ,
      drop = FALSE
    ]
    specific <- clusters[clusters$pathogen_id %in% specific_ids, , drop = FALSE]
    if (nrow(broad) == 0 || nrow(specific) == 0) {
      next
    }
    broad_cases <- cases[cases$cluster_id %in% broad$cluster_id, , drop = FALSE]
    specific_cases <- cases[cases$cluster_id %in% specific$cluster_id, , drop = FALSE]
    pairs <- episodic_suppression_pairs_by_patient(
      broad_cases, specific_cases, episode_days[[broad_id]], same_organism
    )
    taxon <- episodic_marker_species(broad_id)
    of_taxon <- vapply(unique(specific_cases$species), same_organism, logical(1), b = taxon)
    specific_cases <- specific_cases[of_taxon[specific_cases$species], , drop = FALSE]

    # Looked up per cluster, once each: a backfill weighs thousands.
    pairs_of <- split(pairs, pairs$cluster_id)
    cases_of <- split(broad_cases, broad_cases$cluster_id)
    specific_of <- split(specific_cases, specific_cases$cluster_id)
    detections_of <- split(
      detections[detections$cluster_id %in% pairs$cluster_id, , drop = FALSE],
      detections$cluster_id[detections$cluster_id %in% pairs$cluster_id]
    )
    broad <- broad[broad$cluster_id %in% pairs$cluster_id, , drop = FALSE]
    for (i in seq_len(nrow(broad))) {
      one <- broad[i, ]
      id <- one$cluster_id
      found <- pairs_of[[as.character(id)]]
      found <- found[episodic_suppression_overlaps(
        one, clusters[at[as.character(found$specific_id)], ]
      ), , drop = FALSE]
      # Filed behind another cluster of this same pathogen, a more
      # specific one is part of what that cluster describes.
      found$head <- head_of(found$specific_id)
      found <- found[about(found$head, "pathogen_id") != broad_id, , drop = FALSE]
      if (nrow(found) == 0) {
        next
      }
      own <- cases_of[[as.character(id)]]
      # How much of each more specific cluster, in these days, lies in
      # this one.
      candidates <- unique(found$specific_id)
      inside <- vapply(candidates, function(specific_id) {
        rows <- specific_of[[as.character(specific_id)]]
        rows <- rows$case_id[
          rows$day >= as.numeric(as.Date(one$first_day)) &
            rows$day <= as.numeric(as.Date(one$last_day))
        ]
        if (length(rows) == 0) {
          return(0)
        }
        mean(rows %in% found$specific_case[found$specific_id == specific_id])
      }, numeric(1))
      explaining <- found[
        found$specific_id %in% candidates[inside >= child_dominance], ,
        drop = FALSE
      ]
      if (nrow(explaining) == 0) {
        next
      }

      basis <- episodic_suppression_basis(
        own$case_id, windows[windows$cluster_id == id, , drop = FALSE], case_dates
      )
      # A regional cluster holds the cases of the places carrying the rise,
      # while its detection counted the whole region: the rise elsewhere is
      # no part of this cluster, as in episodic_suppression_still_stands().
      basis$rise <- max(1, min(basis$rise, length(basis$cases)))
      own_detections <- detections_of[[as.character(id)]]
      share_of <- function(ids) length(intersect(basis$cases, ids)) / basis$rise
      explained_by <- function(ids) {
        if (share_of(ids) < child_dominance) {
          return(FALSE)
        }
        for (d in seq_len(NROW(own_detections))) {
          detection <- own_detections[d, ]
          in_window <- own$day >= as.numeric(as.Date(detection$first_day)) &
            own$day <= as.numeric(as.Date(detection$last_day))
          taken <- own$case_id %in% ids
          if (episodic_suppression_still_stands(
            detection,
            days_left = own$day[in_window & !taken],
            n_removed = sum(in_window & taken),
            floor = config$effect_size_floor
          )) {
            return(FALSE)
          }
        }
        TRUE
      }

      by_head <- split(explaining$case_id, explaining$head)
      heads <- as.integer(names(by_head))
      shares <- vapply(by_head, share_of, numeric(1))
      ranked <- order(
        -shares,
        abs(match(about(heads, "level"), levels) - match(one$level, levels)),
        match(about(heads, "pathogen_id"), ranking$pathogen_id),
        heads
      )
      heads <- heads[ranked]
      by_head <- by_head[ranked]
      shares <- shares[ranked]
      protected <- about(heads, "pathogen_id") %in% ranking$pathogen_id[ranking$protected]

      behind <- NA_integer_
      for (h in seq_along(heads)) {
        if (explained_by(by_head[[h]])) {
          behind <- heads[h]
          break
        }
      }
      together <- protected & about(heads, "scale") == one$scale
      if (is.na(behind) && sum(together) >= 2L &&
        explained_by(unique(unlist(by_head[together])))) {
        behind <- heads[together][1]
      }
      if (!is.na(behind)) {
        followers <- setdiff(as.integer(names(held)[held == id]), assessed_ids)
        file(id, behind, "specific")
        if (id %in% assessed_ids) {
          next
        }
        # What the broader cluster had taken goes with it, except to the
        # cluster that holds more of its own cases: a ward's S. aureus is
        # shown on that ward's MRSA dossier, not on another ward's.
        for (follower in followers) {
          shared <- vapply(by_head, function(ids) {
            length(intersect(ids, members_of[[as.character(follower)]]))
          }, integer(1))
          nearest <- heads[which.max(shared)]
          if (max(shared) > shared[heads == behind]) {
            file(follower, nearest, "moved")
          }
        }
        next
      }

      # What stands beside a cluster that rises beyond it: part of that
      # rise, where its name may be filed at all.
      parts <- heads[!protected & about(heads, "scale") == one$scale]
      parts <- parts[vapply(parts, function(head) {
        rows <- specific_of[[as.character(head)]]$case_id
        length(rows) > 0 &&
          mean(rows %in% found$specific_case[found$specific_id == head]) >= child_dominance
      }, logical(1))]
      covered <- if (length(parts) >= 2L) {
        length(unique(found$case_id[found$specific_id %in% parts])) / nrow(own)
      } else {
        0
      }
      if (covered >= min_coverage) {
        for (part in parts) {
          file(part, id, "children")
        }
        next
      }
      belongs <- vapply(about(parts, "level"), function(level) {
        level == one$level || episodic_suppression_absorbs(level, one$level)
      }, logical(1))
      if (all(shares < parent_diffuse) && sum(belongs) >= min_children) {
        for (part in parts[belongs]) {
          file(part, id, "diffuse")
        }
      }
    }
  }
  if (length(filed) == 0) {
    return(data.frame(
      cluster_id = integer(0), behind = integer(0), rule = character(0),
      stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, filed)
}

#' Which pathogens with a cluster are names for the same cases
#'
#' A pathogen belongs with each it is counted towards, and a marker name
#' with every less specific name, since a laboratory can deliver the same
#' isolate as a row for its species and a row for the group. Whether two
#' clusters are the same event is for their patients to say
#' (`episodic_suppression_across_names()`).
#'
#' @param con A [DBI::DBIConnection-class].
#' @param pathogen_ids The pathogens that have a cluster.
#' @param config The resolved configuration.
#' @return A list with `ranking` (`episodic_suppression_specificity()`) and
#'   `links` (a data frame with `broad` and `specific`), or `NULL` when no
#'   two of them are names for the same cases.
#' @keywords internal
#' @noRd
episodic_suppression_related <- function(con, pathogen_ids, config) {
  ancestry <- episodic_pathogen_ancestry(con, combined = pathogen_ids)
  groups <- episodic_marker_catalogue()$rules$group
  about <- ancestry$pathogen_id %in% pathogen_ids
  marked <- any(pathogen_ids %in% groups) || any(episodic_is_combined(pathogen_ids)) ||
    any(ancestry$ancestor_id[about] %in% groups)
  if (!marked && !any(ancestry$ancestor_id[about] %in% pathogen_ids)) {
    return(NULL)
  }
  rare <- if (episodic_detector_enabled(config, "rare_trigger") &&
    length(config$rare_trigger$pathogens) > 0) {
    episodic_pathogen_resolve_strict(
      unlist(config$rare_trigger$pathogens),
      con = con, where = episodic_pathogen_rare_where
    )$pathogen_id
  } else {
    character(0)
  }
  names <- unique(c(pathogen_ids, ancestry$ancestor_id[about]))
  formal <- episodic_pathogen_canonical(names, con = con)
  stored <- episodic_db_pathogen_config(con)
  severity <- stats::setNames(
    stored$severity_weight[match(formal$pathogen, stored$pathogen)],
    formal$pathogen_id
  )
  ranking <- episodic_suppression_specificity(pathogen_ids, ancestry, rare, severity)
  ids <- ranking$pathogen_id
  species <- vapply(ids, episodic_marker_species, character(1))
  within <- lapply(species, episodic_taxon_lineage, con = con)
  links <- lapply(seq_along(ids), function(i) {
    later <- seq_along(ids) > i
    broad <- ids %in% ancestry$ancestor_id[ancestry$pathogen_id == ids[i]]
    if (ranking$is_marker[i]) {
      # Two organisms that cannot be one have no isolate in common.
      broad <- broad | species %in% within[[i]] |
        vapply(within, function(taxa) species[[i]] %in% taxa, logical(1))
    }
    data.frame(
      specific = rep(ids[i], sum(later & broad)), broad = ids[later & broad],
      stringsAsFactors = FALSE
    )
  })
  links <- do.call(rbind, links)
  if (nrow(links) == 0) {
    return(NULL)
  }
  list(ranking = ranking, links = links)
}

#' The cases of the clusters weighed between names
#' @param cluster_ids A vector of `cluster_id`s.
#' @return A data frame as `episodic_suppression_pairs_by_patient()` takes
#'   it.
#' @keywords internal
#' @noRd
episodic_suppression_cases <- function(con, cluster_ids) {
  cases <- episodic_db_cluster_case_patients_batch(con, cluster_ids)
  ids <- unique(cases$pathogen_id)
  species <- vapply(ids, episodic_marker_species, character(1))
  data.frame(
    cluster_id = cases$cluster_id,
    case_id = cases$case_id,
    patient_key = cases$patient_key,
    day = as.numeric(as.Date(cases$sample_date)),
    species = unname(species[match(cases$pathogen_id, ids)]),
    stringsAsFactors = FALSE
  )
}

#' Episode lengths by pathogen id, the schema default where none is set
#' @keywords internal
#' @noRd
episodic_suppression_episode_days <- function(con, pathogen_ids) {
  stored <- episodic_db_pathogen_config(con)
  formal <- episodic_pathogen_canonical(pathogen_ids, con = con)$pathogen
  days <- stored$episode_days[match(formal, stored$pathogen)]
  as.list(stats::setNames(ifelse(is.na(days), 30, days), pathogen_ids))
}

#' `episodic_taxon_lineage()`, each species looked up once
#' @keywords internal
#' @noRd
episodic_suppression_lineage <- function(con) {
  known <- list()
  function(id) {
    if (is.null(known[[id]])) {
      known[[id]] <<- episodic_taxon_lineage(id, con = con)
    }
    known[[id]]
  }
}
