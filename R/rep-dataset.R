#' Is a replicate dataset complete
#'
#' TRUE iff `root` already holds a `replicate=<id>/*.parquet` partition for EVERY requested repID,
#' i.e. the parquet dataset is complete and can be reused instead of recomputed. A dataset pooled
#' over the NRV years (`nrvYears` given) must also have been built for these years: the years it
#' was built for are in its `nrvYears.txt`, and a dataset without one (an earlier run's) is rebuilt.
#'
#' @param root The dataset root folder.
#' @param repIDs Replicate ids, one parquet partition each.
#' @param nrvYears The NRV years the dataset pools, stamped beside it; `NULL` for none.
#' @noRd
agg_complete <- function(root, repIDs, nrvYears = NULL) {
  complete <- dir.exists(root) &&
    all(vapply(repIDs, function(r) {
      length(list.files(file.path(root, paste0("replicate=", r)), pattern = "\\.parquet$")) > 0L
    }, logical(1L)))
  if (!complete || is.null(nrvYears)) {
    return(complete)
  }
  file.exists(nrv_stamp(root)) &&
    identical(readLines(nrv_stamp(root), warn = FALSE), paste(nrvYears, collapse = ","))
}

#' File recording the NRV years of a dataset
#'
#' What a dataset pooled over the NRV years records, in `<root>/nrvYears.txt`, of the years it holds
#'
#' @param root The dataset root folder.
#' @noRd
nrv_stamp <- function(root) file.path(root, "nrvYears.txt")

#' Run a function on a worker and collect its messages
#'
#' On a worker, for cluster_lapply(): .fun(x, ...), with its messages and warnings collected (without
#' their calls) to be signalled in the calling process.
#'
#' @param x The element passed to `.fun`.
#' @param .fun The function to run.
#' @param ... Further arguments passed on.
#' @noRd
relay_conditions <- function(x, .fun, ...) {
  conditions <- list()
  keep <- function(cnd) {
    cnd$call <- NULL
    conditions[[length(conditions) + 1L]] <<- cnd
  }
  value <- withCallingHandlers(
    .fun(x, ...),
    message = function(m) {
      keep(m)
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      keep(w)
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, conditions = conditions)
}

#' Apply a function on the workers of a cluster
#'
#' Run `fun(X[[i]], ...)` on the workers of cluster `cl`, load-balanced (parallel::clusterApplyLB()),
#' and return the values in the order of X. Only `fun`, the element and `...` go to a worker. A future
#' would also carry the calls on the stack (future 1.82.0 keeps sys.calls() in every future), and in
#' a SpaDES event those hold the simList: GBs sent with every task. So `fun` must be self-contained
#' (see detached_fn()). The workers' messages and warnings are signalled here once all tasks are done;
#' a worker's error stops with its message.
#'
#' @param cl A cluster.
#' @param X A list; one element goes to each task.
#' @param fun The function to apply to each element.
#' @param ... Further arguments passed on.
#' @return A list of the values, in the order of `X`.
#'
#' @export
cluster_lapply <- function(cl, X, fun, ...) {
  out <- parallel::clusterApplyLB(cl, X, detached_fn(relay_conditions), .fun = fun, ...)
  for (o in out) {
    for (cnd in o$conditions) {
      if (inherits(cnd, "warning")) warning(cnd) else message(cnd)
    }
  }
  lapply(out, `[[`, "value")
}

#' A function without its enclosing environment
#'
#' `f` with a fresh environment under globalenv() and no source references: a closure carries its
#' enclosing environment, which for a module function is the module's (and `sim`), and a srcref the
#' whole parsed file (parse data included, MBs), and `future` would serialize both with the function
#' to every worker. For functions that use only namespaced and base calls. (globalenv, not baseenv:
#' the latter trips future's "cycles in parent chains" during serialization.)
#'
#' @param f A function that uses only namespaced and base calls.
#' @return The function.
#'
#' @export
detached_fn <- function(f) {
  f <- utils::removeSource(f)
  environment(f) <- new.env(parent = globalenv())
  f
}

#' One replicate of a dataset on a worker
#'
#' One replicate of a dataset on a worker: run the spec's nrvtools producer, tidy its result and
#' write the replicate's partition; returns the partition's folder. Only namespaced calls, so it runs
#' detached from the module (see detached_fn()). An error names the producer, the dataset and the
#' replicate.
#'
#' @param spec A replicate spec, as `spec_fn` returns it.
#' @param repID The replicate id.
#' @param root The dataset root folder.
#' @param studyArea Passed to [tidy_nrv_metrics()].
#' @param scenario Passed to [tidy_nrv_metrics()].
#' @noRd
rep_partition_worker <- function(spec, repID, root, studyArea = NULL, scenario = NULL) {
  tryCatch(
    {
      args <- spec$args
      if (!is.null(spec$shared)) {
        args <- c(args, qs2::qs_read(spec$shared))
      }
      raw <- do.call(getExportedValue("nrvtools", spec$fun), args)
      tidied <- nrvtools::tidy_nrv_metrics(raw, studyArea = studyArea, scenario = scenario)
      nrvtools::write_nrv_parquet(tidied, root, replicate = repID)
      file.path(root, paste0("replicate=", repID))
    },
    error = function(e) {
      stop("NRV_summary: ", spec$fun, " failed for ", basename(root), ", replicate ", repID, ": ",
           conditionMessage(e), call. = FALSE)
    }
  )
}

#' Write the arguments all specs share once
#'
#' The arguments every spec in `specs` shares (identical(); the same layer polygons, polygon column
#' and metric list for each replicate) written once to a qs2 file in `dir` and replaced in each spec by
#' `shared = <that file>`, which rep_partition_worker() reads back. Sent inside every replicate's future,
#' a landbase layer's polygons (~150 MB serialized) took the calling process minutes per replicate
#' to send, while the workers waited. Returns list(specs, file); with one spec or nothing shared, the
#' specs unchanged and no file.
#'
#' @param specs A list of replicate specs.
#' @param dir The folder to write to.
#' @noRd
share_spec_args <- function(specs, dir = tempdir()) {
  if (length(specs) < 2L) {
    return(list(specs = specs, file = character(0)))
  }
  first <- specs[[1L]]$args
  same <- names(first)[vapply(names(first), function(a) {
    all(vapply(specs[-1L], function(sp) identical(sp$args[[a]], first[[a]]), logical(1)))
  }, logical(1))]
  if (!length(same)) {
    return(list(specs = specs, file = character(0)))
  }
  file <- tempfile("nrvShared", tmpdir = dir, fileext = ".qs2")
  qs2::qs_save(first[same], file)
  specs <- lapply(specs, function(sp) {
    sp$args[same] <- NULL
    sp$shared <- file
    sp
  })
  list(specs = specs, file = file)
}

#' Write the parquet dataset of one reporting layer
#'
#' Build the parquet dataset for one refCode: one partition per replicate. `compute_fn(repID)`
#' returns the raw metric list for one replicate (from a raw nrvtools producer). Given the event's
#' `cluster` (from .useNrvWorkers()), more than one replicate and `spec_fn`, the replicates are
#' computed on the cluster's workers instead (cluster_lapply()): `spec_fn(repID)` returns the
#' plain-data spec of the same call, `list(fun = <name of an nrvtools producer>, args = <its
#' arguments>, cacheExtra = <as for Cache()>)`, which rep_partition_worker() runs. `reuse = TRUE` skips the (expensive) recompute +
#' rewrite when the dataset is already complete for `repIDs` (see `agg_complete()`) -- useful for
#' iterating on the plots/CSVs without re-running the landscape-metric aggregation.
#' A dataset pooled over the NRV years passes them as `nrvYears`, stamped beside it, so that changing
#' `nrvWindow` rebuilds it rather than reusing the years of the earlier run.
#'
#' @param root The dataset root folder.
#' @param repIDs Replicate ids, one parquet partition each.
#' @param compute_fn `function(repID)` returning the raw metric list of one replicate.
#' @param studyArea Passed to [tidy_nrv_metrics()].
#' @param scenario Passed to [tidy_nrv_metrics()].
#' @param reuse Skip the recompute when the dataset is already complete? Defaults to
#'   `getOption("nrvtools.reuseAggregates", FALSE)`.
#' @param nrvYears The NRV years the dataset pools, stamped beside it; `NULL` for none.
#' @param spec_fn `function(repID)` returning the plain-data spec of the same call, `list(fun, args, cacheExtra)`; used with `cluster`.
#' @param cluster A cluster of workers (see [cluster_lapply()]), or `NULL`.
#' @return `root`, invisibly.
#'
#' @export
write_rep_dataset <- function(root, repIDs, compute_fn, studyArea = NULL, scenario = NULL,
                             reuse = getOption("nrvtools.reuseAggregates", FALSE),
                             nrvYears = NULL, spec_fn = NULL, cluster = NULL) {
  if (!(reuse && agg_complete(root, repIDs, nrvYears))) {
    unlink(root, recursive = TRUE)
    if (!is.null(cluster) && !is.null(spec_fn) && length(repIDs) > 1L) {
      ## the specs are built here, so only plain data (and the detached worker) go to the workers; what
      ## every replicate shares (the layer's polygons) goes once, in a file the workers read
      shared <- share_spec_args(lapply(repIDs, spec_fn))
      on.exit(unlink(shared$file), add = TRUE)
      ## made here: workers making it at once can race (EACCES on a folder another one is making)
      dir.create(root, recursive = TRUE, showWarnings = FALSE)
      tasks <- Map(function(spec, repID) list(spec = spec, repID = repID), shared$specs, repIDs)
      runTask <- detached_fn(function(task, worker, root, studyArea, scenario) {
        worker(task$spec, task$repID, root, studyArea, scenario)
      })
      cluster_lapply(cluster, unname(tasks), runTask, worker = detached_fn(rep_partition_worker),
                     root = root, studyArea = studyArea, scenario = scenario)
    } else {
      for (repID in repIDs) {
        tidied <- tidy_nrv_metrics(compute_fn(repID), studyArea = studyArea, scenario = scenario)
        write_nrv_parquet(tidied, root, replicate = repID)
      }
    }
    if (!is.null(nrvYears)) {
      writeLines(paste(nrvYears, collapse = ","), nrv_stamp(root))
    }
  }
  invisible(root)
}

#' The across-replicate envelope of a parquet dataset
#'
#' The across-replicate envelope of one refCode's dataset.
#' id_cols = NULL -> summarize_nrv() default (per-time envelopes); the LandWeb summaries pass an
#' explicit set excluding `time` so the NRV distribution pools across replicates AND NRV years.
#' `perReplicate = TRUE` first reduces each replicate's patches to their mean
#' (nrvtools::nrv_replicate_values()), so that a patch-level metric's envelope is, like a class- or
#' landscape-level one's, the range of the replicates rather than of every patch of every
#' replicate; class- and landscape-level metrics pass through unchanged. A replicate without a
#' value there (an undefined metric, such as the standard deviation of a single patch) is then left
#' out, so the envelope's n_reps counts the replicates that have one.
#'
#' @param root The dataset root folder.
#' @param id_cols Passed to [summarize_nrv()].
#' @param perReplicate Reduce each replicate's patches to their mean first?
#' @return The envelope, from [summarize_nrv()].
#'
#' @export
summarize_rep_dataset <- function(root, id_cols = NULL, perReplicate = FALSE) {
  if (!perReplicate) {
    return(summarize_nrv(root, id_cols = id_cols))
  }
  v <- nrv_replicate_values(root)
  if (nrow(v)) {
    v <- v[!is.na(v$value), , drop = FALSE]
  }
  summarize_nrv(v, id_cols = id_cols)
}

#' Build a parquet dataset and its across-replicate envelope
#'
#' Build the parquet dataset for one refCode and return the across-replicate envelope.
#'
#' @param root The dataset root folder.
#' @param repIDs Replicate ids, one parquet partition each.
#' @param compute_fn `function(repID)` returning the raw metric list of one replicate.
#' @param studyArea Passed to [tidy_nrv_metrics()].
#' @param scenario Passed to [tidy_nrv_metrics()].
#' @param id_cols Passed to [summarize_nrv()].
#' @param reuse Skip the recompute when the dataset is already complete? Defaults to
#'   `getOption("nrvtools.reuseAggregates", FALSE)`.
#' @param perReplicate Reduce each replicate's patches to their mean first?
#' @param spec_fn `function(repID)` returning the plain-data spec of the same call, `list(fun, args, cacheExtra)`; used with `cluster`.
#' @param cluster A cluster of workers (see [cluster_lapply()]), or `NULL`.
#' @return The envelope, from [summarize_nrv()].
#'
#' @export
build_rep_dataset <- function(root, repIDs, compute_fn, studyArea = NULL, scenario = NULL,
                             id_cols = NULL, reuse = getOption("nrvtools.reuseAggregates", FALSE),
                             perReplicate = FALSE, spec_fn = NULL, cluster = NULL) {
  write_rep_dataset(root, repIDs, compute_fn, studyArea = studyArea, scenario = scenario,
                   reuse = reuse, spec_fn = spec_fn, cluster = cluster)
  summarize_rep_dataset(root, id_cols = id_cols, perReplicate = perReplicate)
}

