# Path builders for the on-disk layout under `data_root`.

# Canonical dataset keys -> relative subpaths under data_root.
.dataset_dirs <- c(
  index_filings = "index/filings",
  manifest      = "manifest/downloads",
  quarters_done = "manifest/quarters_done",
  scratch       = "scratch",
  corpus        = "8k_corpus",
  panel         = "8k_panel",
  errors        = "errors"
)

#' Absolute path to a named dataset directory under `data_root`
#'
#' @param cfg An `edgar8k_config` (or any list with `$data_root`).
#' @param key One of the canonical dataset keys (see `names(.dataset_dirs)`).
#' @param ... Optional extra path components appended to the dataset directory.
#' @return An absolute `fs_path`.
#' @keywords internal
#' @noRd
ds_path <- function(cfg, key, ...) {
  if (!key %in% names(.dataset_dirs)) {
    cli::cli_abort("Unknown dataset key {.val {key}}.")
  }
  fs::path(cfg$data_root, .dataset_dirs[[key]], ...)
}

#' Ensure a directory exists, returning it
#' @keywords internal
#' @noRd
ensure_dir <- function(path) {
  if (!fs::dir_exists(path)) fs::dir_create(path, recurse = TRUE)
  path
}

#' Scratch directory for one quarter's transient raw downloads
#' @keywords internal
#' @noRd
quarter_scratch_dir <- function(cfg, year, quarter) {
  ds_path(cfg, "scratch", sprintf("%d_%s", year, quarter))
}

#' Local scratch path of a raw downloaded filing
#' (`scratch/<year>_<quarter>/<accession>.txt`)
#' @keywords internal
#' @noRd
scratch_filing_path <- function(cfg, year, quarter, accession) {
  fs::path(quarter_scratch_dir(cfg, year, quarter), paste0(accession, ".txt"))
}

#' Per-quarter completion marker file
#' @keywords internal
#' @noRd
quarter_marker <- function(cfg, year, quarter) {
  fs::path(ds_path(cfg, "quarters_done"), sprintf("%d_%s.marker", year, quarter))
}

#' Has a quarter already been fully processed?
#' @keywords internal
#' @noRd
quarter_done <- function(cfg, year, quarter) {
  fs::file_exists(quarter_marker(cfg, year, quarter))
}

#' Path of the CSV export directory (legacy consumers)
#' @keywords internal
#' @noRd
csv_dir <- function(cfg) cfg$output$csv_dir %||% fs::path(cfg$data_root, "final_csv")
