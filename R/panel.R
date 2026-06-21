# Stage 3: build a slim, text-free metadata panel from the cleaned corpus.
# Amendments are de-duplicated (latest filing wins). The panel is a lightweight
# index for analysis; join back to `corpus` on `accession` to retrieve text.

# Keep, per (cik, rdate, items), the latest filing's row (by fdate then
# accession), so an 8-K/A supersedes the original it amends.
dedup_filings <- function(d) {
  d[, .ord := order(fcoalesce(as.integer(fdate), 0L), fcoalesce(accession, ""))]
  setorder(d, .ord)
  key <- c("cik", "rdate", "items")
  out <- d[d[, .I[.N], by = key]$V1]
  out[, .ord := NULL]
  out[]
}

#' Build the slim metadata panel from the cleaned corpus
#'
#' Reads each cleaned-corpus partition (excluding the heavy `cleaned_text`
#' column), de-duplicates amendments, and writes `panel` partitioned by
#' year/quarter. Processes one quarter at a time to bound memory.
#'
#' @param cfg Config.
#' @param overwrite Rebuild the panel first (default `cfg$overwrite$panel`).
#' @return (invisibly) total panel rows written.
#' @export
build_panel <- function(cfg, overwrite = NULL) {
  if (is.null(overwrite)) overwrite <- isTRUE(cfg$overwrite$panel)
  if (!ds_has_data(cfg, "corpus")) {
    cli::cli_warn("No cleaned corpus found; run the per-quarter processing first.")
    return(invisible(0L))
  }
  if (overwrite && ds_has_data(cfg, "panel")) fs::dir_delete(ds_path(cfg, "panel"))

  parts <- existing_partitions(cfg, "corpus")
  total <- 0L
  for (i in seq_len(nrow(parts))) {
    yy <- parts$year[i]; qq <- parts$quarter[i]
    d <- read_ds(cfg, "corpus",
                 where = sprintf("year = %d AND quarter = '%s'", yy, qq),
                 select = "* EXCLUDE (cleaned_text)")
    if (is.null(d) || !nrow(d)) next
    d <- dedup_filings(d)
    write_ds(d, cfg, "panel", partitioning = c("year", "quarter"))
    total <- total + nrow(d)
  }
  cli::cli_alert_success("Built 8-K panel: {total} rows across {nrow(parts)} quarter(s).")
  if (isTRUE(cfg$output$write_csv)) export_csv(cfg)
  invisible(total)
}

#' Export the slim panel as a flat CSV (text-free; the corpus stays in Parquet)
#' @param cfg Config.
#' @return (invisibly) the CSV directory.
#' @export
export_csv <- function(cfg) {
  dir <- ensure_dir(csv_dir(cfg))
  p <- read_ds(cfg, "panel")
  if (!is.null(p)) data.table::fwrite(p, fs::path(dir, "panel_8k.csv"))
  cli::cli_alert_success("Exported panel CSV to {.path {dir}}.")
  invisible(dir)
}
