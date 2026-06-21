# Stage 2: the per-quarter download -> clean -> compress loop. To bound disk
# use, each quarter's raw filings are downloaded to a transient scratch dir,
# cleaned into a ZSTD-compressed Parquet partition, and the scratch dir is then
# deleted. A completion marker makes the whole stage resumable.

# Delete a single year/quarter partition of a dataset (without touching others).
.delete_partition <- function(cfg, key, year, quarter) {
  p <- ds_path(cfg, key, sprintf("year=%d", year), sprintf("quarter=%s", quarter))
  if (fs::dir_exists(p)) fs::dir_delete(p)
  invisible(NULL)
}

#' Download, clean, and store one quarter of 8-K filings
#'
#' @param cfg Config.
#' @param year Integer filing year.
#' @param quarter Quarter string, e.g. `"Q1"`.
#' @param workers Parse worker count (default `cfg$workers$parse`).
#' @param overwrite Reprocess even if the quarter is already marked done
#'   (default `cfg$overwrite$process`).
#' @return (invisibly) a one-row summary `data.table`.
#' @export
process_quarter <- function(cfg, year, quarter, workers = NULL, overwrite = NULL) {
  if (is.null(workers)) workers <- cfg$workers$parse
  if (is.null(overwrite)) overwrite <- isTRUE(cfg$overwrite$process)
  quarter <- as.character(quarter)

  if (!overwrite && quarter_done(cfg, year, quarter)) {
    cli::cli_alert_info("{year} {quarter}: already processed (marker present); skipping.")
    return(invisible(data.table(year = year, quarter = quarter, n = NA_integer_, status = "skip")))
  }

  idx <- read_filing_index(cfg, where = sprintf("year = %d AND quarter = '%s'", year, quarter))
  if (is.null(idx) || !nrow(idx)) {
    cli::cli_warn("{year} {quarter}: no filings in the index (build the index first?).")
    return(invisible(data.table(year = year, quarter = quarter, n = 0L, status = "empty")))
  }

  scratch <- quarter_scratch_dir(cfg, year, quarter)
  ensure_dir(scratch)
  on.exit(if (!isTRUE(cfg$storage$keep_raw) && fs::dir_exists(scratch)) fs::dir_delete(scratch),
          add = TRUE)

  dests <- as.character(scratch_filing_path(cfg, year, quarter, idx$accession))
  cli::cli_alert_info("{year} {quarter}: downloading {nrow(idx)} filing(s) (<= {cfg$sec$requests_per_second} req/s).")
  download_files(idx$url, dests, cfg, overwrite = FALSE)

  opts <- cfg$cleaning
  metas <- lapply(seq_len(nrow(idx)), function(i) {
    list(path = dests[i], accession = idx$accession[i], cik = idx$cik[i],
         form = idx$form[i], year = year, quarter = quarter)
  })

  cli::cli_alert_info("{year} {quarter}: cleaning + parsing (workers={workers}).")
  results <- with_workers(workers, parallel_map(
    metas,
    function(m, opts) parse_one_path(m$path, meta = m, opts = opts),
    opts = opts
  ))
  results <- Filter(Negate(is.null), results)
  rows <- rbindlist(results, fill = TRUE)

  if (overwrite) .delete_partition(cfg, "corpus", year, quarter)
  if (nrow(rows)) {
    write_ds(rows, cfg, "corpus", partitioning = c("year", "quarter"))
  }

  # Mark done (scratch is removed by on.exit).
  ensure_dir(ds_path(cfg, "quarters_done"))
  writeLines(format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), quarter_marker(cfg, year, quarter))

  cli::cli_alert_success("{year} {quarter}: stored {nrow(rows)} cleaned filing(s).")
  invisible(data.table(year = year, quarter = quarter, n = nrow(rows), status = "ok"))
}

#' Process every quarter in the configured date range
#'
#' Iterates the period grid, calling [process_quarter()] for each. Quarters with
#' a completion marker are skipped unless `overwrite`. Safe to interrupt and
#' resume: finished quarters are not redone and no scratch is left behind.
#'
#' @param cfg Config.
#' @param workers Parse worker count (default `cfg$workers$parse`).
#' @param overwrite Reprocess all quarters (default `cfg$overwrite$process`).
#' @return (invisibly) a per-quarter summary `data.table`.
#' @export
process_all_quarters <- function(cfg, workers = NULL, overwrite = NULL) {
  grid <- period_grid(cfg)
  grid[, quarter := paste0("Q", q)]
  out <- vector("list", nrow(grid))
  for (i in seq_len(nrow(grid))) {
    out[[i]] <- process_quarter(cfg, grid$year[i], grid$quarter[i],
                                workers = workers, overwrite = overwrite)
  }
  invisible(rbindlist(out, fill = TRUE))
}
