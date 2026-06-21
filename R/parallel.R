# Cross-platform CPU parallelism via future + furrr. `plan(multisession)` behaves
# identically on Windows and macOS (PSOCK background sessions).

#' Set a process-wide multisession plan
#'
#' @param workers Worker count; `NULL` => `parallelly::availableCores() - 1`.
#' @return (invisibly) the worker count.
#' @export
configure_parallel <- function(workers = NULL) {
  if (is.null(workers)) workers <- max(1L, parallelly::availableCores() - 1L)
  if (workers > 1L) {
    future::plan(future::multisession, workers = workers)
  } else {
    future::plan(future::sequential)
  }
  invisible(workers)
}

#' Evaluate `expr` under a temporary worker plan, restoring the previous plan
#'
#' Use around a parallel stage: `with_workers(cfg$workers$parse, process_quarter(cfg, y, q))`.
#' `workers <= 1` runs sequentially (handy for tests/debugging and for code
#' loaded via `devtools::load_all()`, where background workers cannot
#' `loadNamespace()` an uninstalled package).
#'
#' @param workers Integer worker count.
#' @param expr Expression to evaluate (lazily; run under the plan).
#' @return The value of `expr`.
#' @export
with_workers <- function(workers, expr) {
  old <- future::plan()
  on.exit(future::plan(old), add = TRUE)
  if (is.numeric(workers) && workers > 1L) {
    future::plan(future::multisession, workers = workers)
  } else {
    future::plan(future::sequential)
  }
  force(expr)
}

#' `furrr::future_map` with a progress bar and package loading on workers
#'
#' @param .x A list/vector to map over.
#' @param .f A function applied to each element.
#' @param ... Passed to `.f`.
#' @param .packages Packages workers must load (default `"edgar8k"`; pass
#'   `character()` in tests using `globalenv()` functions).
#' @param .progress Show a progressr bar.
#' @return A list of results.
#' @keywords internal
#' @noRd
parallel_map <- function(.x, .f, ..., .packages = "edgar8k", .progress = TRUE) {
  opts <- furrr::furrr_options(seed = TRUE, packages = .packages)
  if (!.progress) {
    return(furrr::future_map(.x, .f, ..., .options = opts))
  }
  progressr::with_progress({
    p <- progressr::progressor(steps = length(.x))
    furrr::future_map(.x, function(.item, ...) {
      data.table::setDTthreads(1L)  # avoid workers x DT-threads oversubscription
      on.exit(p(), add = TRUE)
      .f(.item, ...)
    }, ..., .options = opts)
  })
}
