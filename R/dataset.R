# Arrow/Parquet dataset I/O. Writes use arrow::write_dataset (hive-partitioned,
# ZSTD-compressed); reads use DuckDB over the parquet glob (partition pruning,
# out-of-core).

#' Does a dataset have any parquet data on disk yet?
#' @keywords internal
#' @noRd
ds_has_data <- function(cfg, key) {
  path <- ds_path(cfg, key)
  fs::dir_exists(path) &&
    length(fs::dir_ls(path, recurse = TRUE, glob = "*.parquet")) > 0L
}

# DuckDB read_parquet() source expression for a dataset's hive-partitioned glob.
ds_source <- function(cfg, key) {
  glob <- fs::path(ds_path(cfg, key), "**", "*.parquet")
  sprintf("read_parquet('%s', hive_partitioning = true, union_by_name = true)",
          gsub("\\\\", "/", glob))
}

#' Open a short-lived DuckDB connection (auto-shutdown by the caller's on.exit)
#' @keywords internal
#' @noRd
duckdb_connect <- function() {
  DBI::dbConnect(duckdb::duckdb())
}

#' Read a dataset (optionally filtered/projected) into a data.table
#'
#' @param cfg Config.
#' @param key Dataset key (see `ds_path`).
#' @param where Optional SQL `WHERE` clause (without the keyword), e.g.
#'   `"year = 2020 AND quarter = 'Q1'"`. Enables partition pruning.
#' @param select SQL select list (default all columns). To keep the large
#'   `cleaned_text` column out of metadata scans, pass an explicit list.
#' @return A `data.table`, or `NULL` if the dataset has no data yet.
#' @keywords internal
#' @noRd
read_ds <- function(cfg, key, where = NULL, select = "*") {
  if (!ds_has_data(cfg, key)) return(NULL)
  con <- duckdb_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  sql <- sprintf("SELECT %s FROM %s", select, ds_source(cfg, key))
  if (!is.null(where)) sql <- paste(sql, "WHERE", where)
  as.data.table(DBI::dbGetQuery(con, sql))
}

#' Run an arbitrary DuckDB query, exposing dataset keys as table names
#'
#' Any `{key}` token in `sql` matching a known dataset key is replaced by its
#' `read_parquet(...)` source, so callers can write joins/aggregations directly.
#'
#' @param cfg Config.
#' @param sql A SQL string using `{key}` placeholders for datasets.
#' @return A `data.table`.
#' @keywords internal
#' @noRd
ds_sql <- function(cfg, sql) {
  for (key in names(.dataset_dirs)) {
    if (ds_has_data(cfg, key)) {
      sql <- gsub(paste0("\\{", key, "\\}"), ds_source(cfg, key), sql)
    }
  }
  con <- duckdb_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  as.data.table(DBI::dbGetQuery(con, sql))
}

#' Write a data.table to a partitioned, compressed parquet dataset
#'
#' @param x A data.frame/data.table. Empty input just ensures the directory.
#' @param cfg Config.
#' @param key Dataset key.
#' @param partitioning Character vector of partition columns (must be columns of
#'   `x`), or `NULL`.
#' @param overwrite If `TRUE`, delete the whole dataset directory first.
#' @param compression Parquet codec (default `cfg$storage$compression`, or
#'   `"zstd"`).
#' @return (invisibly) the dataset path.
#' @keywords internal
#' @noRd
write_ds <- function(x, cfg, key, partitioning = NULL, overwrite = FALSE,
                     compression = NULL) {
  x <- as.data.table(x)
  if (is.null(compression)) compression <- cfg$storage$compression %||% "zstd"
  path <- ds_path(cfg, key)
  if (overwrite && fs::dir_exists(path)) fs::dir_delete(path)
  ensure_dir(path)
  if (nrow(x) == 0L) return(invisible(path))
  if (!is.null(partitioning)) {
    missing_cols <- setdiff(partitioning, names(x))
    if (length(missing_cols)) {
      cli::cli_abort("Partition column(s) {.val {missing_cols}} not in data for {.val {key}}.")
    }
  }
  # Unique per-write basename so re-runs add files without clobbering siblings.
  tok <- gsub("[^0-9]", "", format(Sys.time(), "%Y%m%d%H%M%OS3"))
  arrow::write_dataset(
    x, path = path, partitioning = partitioning, format = "parquet",
    compression = compression,
    existing_data_behavior = "overwrite",
    basename_template = paste0("part-", tok, "-{i}.parquet")
  )
  invisible(path)
}

#' Which (year, quarter) partitions already exist for a dataset
#'
#' Used by resumable stages to skip already-built periods.
#' @return A `data.table(year, quarter)` (possibly empty).
#' @keywords internal
#' @noRd
existing_partitions <- function(cfg, key) {
  path <- ds_path(cfg, key)
  empty <- data.table(year = integer(), quarter = character())
  if (!fs::dir_exists(path)) return(empty)
  dirs <- as.character(fs::dir_ls(path, recurse = TRUE, type = "directory"))
  yq <- regmatches(dirs, regexpr("year=\\d+[/\\\\]quarter=Q\\d", dirs))
  if (length(yq) == 0L) return(empty)
  y <- as.integer(sub(".*year=(\\d+).*", "\\1", yq))
  q <- sub(".*quarter=(Q\\d).*", "\\1", yq)
  unique(data.table(year = y, quarter = q))
}
