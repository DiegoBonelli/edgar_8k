# Bulk and single-file downloads via curl, with explicit rate limiting and a
# resumable Parquet manifest. Concurrency is capped by batching to
# `max_connections`; throughput is paced to `requests_per_second` (both <= 10).

#' Download a single (possibly large) file to disk, with resume
#'
#' Honest User-Agent; skips an existing non-empty file unless `overwrite`.
#'
#' @param url Source URL.
#' @param dest Destination path.
#' @param cfg Config.
#' @param overwrite Re-download even if a non-empty file exists.
#' @return (invisibly) `dest`.
#' @keywords internal
#' @noRd
download_file <- function(url, dest, cfg, overwrite = FALSE) {
  ensure_dir(fs::path_dir(dest))
  if (!overwrite && file_nonempty(dest)) return(invisible(dest))
  res <- curl::multi_download(
    url, dest, resume = TRUE, progress = FALSE,
    useragent = sec_user_agent(cfg), timeout = cfg$sec$timeout_seconds %||% 60L
  )
  if (!isTRUE(res$success[1])) {
    cli::cli_abort("Download failed: {.url {url}} (status {res$status_code[1] %||% NA}).")
  }
  invisible(dest)
}

#' Download many files concurrently, rate-limited, with a resumable manifest
#'
#' Batches URLs into groups of `max_connections` (concurrency cap) and paces
#' each batch so the average request rate stays at/below `requests_per_second`.
#' Transient failures are retried across sweeps with exponential backoff.
#' Results are merged into the dataset's download manifest.
#'
#' @param urls,dests Equal-length character vectors.
#' @param cfg Config.
#' @param overwrite If `FALSE` (default), skip URLs whose destination already
#'   exists and is non-empty.
#' @return (invisibly) the updated manifest `data.table`.
#' @keywords internal
#' @noRd
download_files <- function(urls, dests, cfg, overwrite = FALSE) {
  stopifnot(length(urls) == length(dests))
  urls <- as.character(urls)
  dests <- as.character(dests)

  if (!overwrite) {
    have <- file_nonempty(dests)
    urls <- urls[!have]
    dests <- dests[!have]
  }
  if (!length(urls)) return(invisible(read_manifest(cfg)))

  for (d in unique(fs::path_dir(dests))) ensure_dir(d)

  rate <- cfg$sec$requests_per_second %||% 8L
  batch <- max(1L, cfg$sec$max_connections %||% 8L)
  ua <- sec_user_agent(cfg)
  timeout <- cfg$sec$timeout_seconds %||% 60L
  max_tries <- cfg$sec$max_tries %||% 5L

  run_batches <- function(u, d) {
    groups <- split(seq_along(u), ceiling(seq_along(u) / batch))
    out <- vector("list", length(groups))
    prog <- progressr::progressor(steps = length(groups))
    for (k in seq_along(groups)) {
      sel <- groups[[k]]
      t0 <- Sys.time()
      out[[k]] <- as.data.table(curl::multi_download(
        u[sel], d[sel], resume = TRUE, progress = FALSE, multiplex = TRUE,
        useragent = ua, timeout = timeout
      ))
      prog()
      # Pace: a batch of n requests must span at least n / rate seconds.
      elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
      pause <- length(sel) / rate - elapsed
      if (pause > 0) Sys.sleep(pause)
    }
    rbindlist(out, fill = TRUE)
  }

  result <- progressr::with_progress(run_batches(urls, dests))

  # Bounded retry sweeps for transient failures.
  attempt <- 1L
  repeat {
    m <- build_manifest(result)
    retry <- m$status == "retryable"
    if (!any(retry) || attempt >= max_tries) break
    Sys.sleep(min(60, 2^attempt))
    redo <- progressr::with_progress(run_batches(m$url[retry], m$dest[retry]))
    result <- rbindlist(list(result[!result$url %in% redo$url, ], redo), fill = TRUE)
    attempt <- attempt + 1L
  }

  manifest <- merge_manifest(read_manifest(cfg), build_manifest(result))
  write_manifest(cfg, manifest)

  failed <- manifest[status == "failed"]
  if (nrow(failed)) {
    cli::cli_warn("{nrow(failed)} download(s) failed permanently; see the manifest.")
  }
  invisible(manifest)
}

# Classify a curl::multi_download result frame into a manifest.
build_manifest <- function(result) {
  res <- as.data.table(result)
  if (nrow(res) == 0L) {
    return(data.table(url = character(), dest = character(), status = character(),
                      status_code = integer(), bytes = double(), last_tried = character()))
  }
  dest <- as.character(res$destfile)
  ok <- (res$success %in% TRUE) & file_nonempty(dest)
  status <- fifelse(ok, "ok",
            fifelse(is.na(res$status_code) | res$status_code %in% .transient_status,
                    "retryable", "failed"))
  bytes <- rep(0, length(dest))
  ex <- file_nonempty(dest)
  if (any(ex)) bytes[ex] <- as.numeric(fs::file_size(dest[ex]))
  data.table(
    url = as.character(res$url), dest = dest, status = status,
    status_code = as.integer(res$status_code), bytes = bytes,
    last_tried = format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
  )
}

# Manifest persistence (a single parquet file under the manifest dataset dir).
.manifest_file <- function(cfg) fs::path(ds_path(cfg, "manifest"), "manifest.parquet")

read_manifest <- function(cfg) {
  f <- .manifest_file(cfg)
  if (!fs::file_exists(f)) return(NULL)
  as.data.table(arrow::read_parquet(f))
}

write_manifest <- function(cfg, manifest) {
  ensure_dir(ds_path(cfg, "manifest"))
  arrow::write_parquet(manifest, .manifest_file(cfg))
  invisible(manifest)
}

# Merge an old + new manifest, keeping the most recent row per URL.
merge_manifest <- function(old, new) {
  if (is.null(old) || nrow(old) == 0L) return(new)
  both <- rbindlist(list(old, new), fill = TRUE)
  setorder(both, url, last_tried)
  both[both[, .I[.N], by = url]$V1]
}
