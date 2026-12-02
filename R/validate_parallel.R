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

#' Map over independent validation replicates, in parallel when asked
#'
#' Every replicate generates its own history from its own seed and
#' replays it against a throwaway database of its own, so replicates
#' share nothing and may run in any order on any process. When
#' `future.apply` is installed this maps through
#' `future.apply::future_lapply()`, which follows whatever
#' `future::plan()` the caller set: sequential unless they chose
#' otherwise, so nothing runs in parallel that was not asked to. Without
#' `future.apply` it is `lapply()`, unless the caller set a plan with more
#' than one worker, which is an error: running sequentially after being
#' asked for workers would be silently ignoring the request.
#'
#' One future per element (`future.chunk.size = 1`): replicates differ in
#' cost by an order of magnitude, and chunking several onto one worker
#' leaves the others idle while it works through them.
#'
#' `future.seed = FALSE`: each replicate seeds itself from its own seed
#' and hands the session's random stream back as it found it, so its
#' result does not depend on the process it runs in. `future` checks
#' that claim on every element and warns if a replicate leaves the
#' stream changed.
#'
#' A worker that loaded a different copy of EpiSODIC than the caller (an
#' installed version where the caller used `pkgload::load_all()`, under a
#' plan that starts fresh R sessions) would compute with other code and
#' return results indistinguishable from correct ones. Each element
#' therefore reports the namespace path it ran under, and any mismatch
#' stops the map.
#' @param X The elements to map over.
#' @param FUN A function of one element.
#' @return A list as long as `X`, in the order of `X`.
#' @keywords internal
#' @noRd
episodic_validation_lapply <- function(X, FUN) {
  if (!requireNamespace("future.apply", quietly = TRUE)) {
    if (requireNamespace("future", quietly = TRUE) &&
      future::nbrOfWorkers() > 1) {
      stop(
        "A future::plan() with ", future::nbrOfWorkers(), " workers is set, ",
        "but the 'future.apply' package that maps replicates over them is ",
        "not installed. Install it, or set future::plan(\"sequential\").",
        call. = FALSE
      )
    }
    return(lapply(X, FUN))
  }
  here <- episodic_validation_namespace_path()
  out <- future.apply::future_lapply(
    X,
    function(x) {
      list(
        namespace_path = episodic_validation_namespace_path(),
        value = FUN(x)
      )
    },
    future.seed = FALSE,
    future.chunk.size = 1
  )
  paths <- vapply(out, function(o) o$namespace_path, character(1))
  if (any(paths != here)) {
    stop(
      "A worker ran a different copy of EpiSODIC (",
      paste(unique(paths[paths != here]), collapse = ", "),
      ") than this session (", here, "). Its results would come from other ",
      "code, so none are returned. Under pkgload::load_all(), use a forking ",
      "plan (future::plan(\"multicore\")), or install the package being ",
      "measured.",
      call. = FALSE
    )
  }
  lapply(out, function(o) o$value)
}

#' Where the running copy of EpiSODIC was loaded from
#' @keywords internal
#' @noRd
episodic_validation_namespace_path <- function() {
  normalizePath(
    getNamespaceInfo(asNamespace("EpiSODIC"), "path"),
    winslash = "/",
    mustWork = FALSE
  )
}

#' Combine Validation Results Measured Over Different Seeds
#'
#' A validation study is a set of independent replicates, one per seed,
#' and nothing requires them to be measured in one call. Replicates of
#' the same design can be measured separately, on different processes or
#' different machines, and combined here into the result one call over
#' all their seeds would have returned: the per-seed tables are bound
#' together, and the time-to-detection curve and the summary are
#' recomputed from them rather than averaged, because a pooled
#' proportion is not the mean of per-seed ones.
#'
#' Only results of one design combine. Everything in `meta` other than
#' the seeds, the stream-weeks they add up to and the time they were
#' generated must be identical: the package version, the configuration
#' hash, the run dates, the thresholds, the generator's settings and, for
#' a comparator, its method and parameters. A result that differs in any
#' of these is a different study, and combining it is an error. So is a
#' seed that occurs in more than one result, which would count one
#' realisation twice.
#'
#' Results previously re-matched by [episodic_validate_rethreshold()]
#' combine only with results re-matched from the same thresholds.
#' @param ... `episodic_validation` objects, from
#'   [episodic_validate_detection()] or [episodic_validate_comparator()],
#'   or a single list of them.
#' @return An `episodic_validation` object over all their seeds, with
#'   rows in the order the results were given, and `meta$generated_at`
#'   the latest of theirs.
#' @seealso [episodic_validate_detection()]
#' @examples
#' \donttest{
#' one <- episodic_validate_detection(seeds = 1)
#' two <- episodic_validate_detection(seeds = 2)
#' both <- episodic_validate_combine(one, two)
#' both$meta$seeds
#' }
#' @export
episodic_validate_combine <- function(...) {
  parts <- list(...)
  if (length(parts) == 1 && is.list(parts[[1]]) &&
    !inherits(parts[[1]], "episodic_validation")) {
    parts <- parts[[1]]
  }
  if (length(parts) == 0) {
    stop("Nothing to combine: give one or more validation results.", call. = FALSE)
  }
  if (!all(vapply(parts, inherits, logical(1), what = "episodic_validation"))) {
    stop(
      "Every result to combine must be an `episodic_validation` object, ",
      "from episodic_validate_detection() or episodic_validate_comparator().",
      call. = FALSE
    )
  }

  per_seed <- c("seeds", "n_seeds", "n_stream_weeks", "generated_at")
  design <- function(p) p$meta[setdiff(names(p$meta), per_seed)]
  reference <- design(parts[[1]])
  for (i in seq_along(parts)[-1]) {
    other <- design(parts[[i]])
    keys <- union(names(reference), names(other))
    differ <- keys[!vapply(
      keys,
      function(k) identical(reference[[k]], other[[k]]),
      logical(1)
    )]
    if (length(differ) > 0) {
      stop(
        "Result ", i, " was measured with a different design from result 1 ",
        "(differs in: ", paste(differ, collapse = ", "), "). Only replicates ",
        "of one design combine into one result.",
        call. = FALSE
      )
    }
  }
  seeds <- unlist(lapply(parts, function(p) p$meta$seeds), use.names = FALSE)
  if (anyDuplicated(seeds)) {
    stop(
      "Seed(s) ", paste(unique(seeds[duplicated(seeds)]), collapse = ", "),
      " occur in more than one result. Each seed is one realisation and ",
      "may be counted once.",
      call. = FALSE
    )
  }

  bind <- function(get) {
    out <- do.call(rbind, lapply(parts, get))
    rownames(out) <- NULL
    out
  }
  outbreak_rows <- bind(function(p) p$outbreaks)
  cluster_rows <- bind(function(p) p$clusters)
  run_rows <- bind(function(p) p$runs)
  detection_rows <- bind(function(p) p$detections)
  stream_levels <- bind(function(p) p$stream_levels)

  meta <- parts[[1]]$meta
  meta$seeds <- seeds
  meta$n_seeds <- length(seeds)
  meta$n_stream_weeks <- sum(run_rows$stream_weeks)
  meta$generated_at <- max(do.call(
    c,
    lapply(parts, function(p) p$meta$generated_at)
  ))

  structure(
    list(
      outbreaks = outbreak_rows,
      clusters = cluster_rows,
      runs = run_rows,
      detections = detection_rows,
      stream_levels = stream_levels,
      overlap = bind(function(p) p$overlap),
      truth = list(
        outbreaks = bind(function(p) p$truth$outbreaks),
        cases = bind(function(p) p$truth$cases)
      ),
      time_to_detection = episodic_validation_km_from(outbreak_rows),
      summary = episodic_validation_summarise(
        outbreak_rows,
        cluster_rows,
        run_rows,
        detections = detection_rows,
        stream_levels = stream_levels
      ),
      meta = meta
    ),
    class = "episodic_validation"
  )
}
