# Stage 1: discover 8-K filings from EDGAR quarterly indexes -> Parquet index.

#' (year, quarter) grid spanning the configured date range, inclusive
#' @keywords internal
#' @noRd
period_grid <- function(cfg) {
  dr <- cfg$date_range
  start <- dr$start_year * 4L + (dr$start_quarter - 1L)
  end <- dr$end_year * 4L + (dr$end_quarter - 1L)
  k <- seq.int(start, end)
  data.table(year = k %/% 4L, q = (k %% 4L) + 1L)
}

#' Parse a quarterly EDGAR `master.idx` (pipe-delimited) into a data.table
#'
#' @param txt The file contents as a single string.
#' @param forms Optional character vector of form types to keep.
#' @return data.table(cik, company, form, fdate, filename) (unfiltered columns).
#' @keywords internal
#' @noRd
parse_master_idx <- function(txt, forms = NULL) {
  if (is.null(txt) || length(txt) == 0L) return(data.table())
  lines <- strsplit(paste(txt, collapse = "\n"), "\r?\n")[[1]]
  sep <- grep("^-{5,}", lines)
  start <- if (length(sep)) max(sep) + 1L else 1L
  if (start > length(lines)) return(data.table())
  body <- lines[start:length(lines)]
  # Only true data rows contain pipes; this also drops header/blank lines when
  # the separator is absent.
  body <- body[!is.na(body) & grepl("\\|", body)]
  if (!length(body)) return(data.table())
  dt <- tryCatch(
    data.table::fread(
      text = paste(body, collapse = "\n"), sep = "|", header = FALSE,
      quote = "", fill = TRUE, showProgress = FALSE, colClasses = "character"
    ),
    error = function(e) NULL
  )
  if (is.null(dt) || ncol(dt) < 5L) return(data.table())
  dt <- dt[, 1:5]
  data.table::setnames(dt, c("cik", "company", "form", "fdate", "filename"))
  dt <- dt[!is.na(filename) & nzchar(filename) & form != "Form Type"]
  if (!is.null(forms)) dt <- dt[form %in% forms]
  dt[]
}

#' Build the 8-K filing index from EDGAR quarterly master indexes
#'
#' Downloads each in-range quarter's `master.idx`, keeps the 8-K form types, and
#' writes an Arrow dataset partitioned by filing `year`/`quarter`. Resumable:
#' already-built partitions are skipped unless `overwrite`.
#'
#' @param cfg An `edgar8k_config`.
#' @param overwrite Rebuild the whole index (default `cfg$overwrite$index`).
#' @return (invisibly) a one-row-per-quarter summary `data.table`.
#' @export
build_filing_index <- function(cfg, overwrite = NULL) {
  if (is.null(overwrite)) overwrite <- isTRUE(cfg$overwrite$index)
  forms <- cfg$forms$all_8k
  grid <- period_grid(cfg)

  if (overwrite && ds_has_data(cfg, "index_filings")) {
    fs::dir_delete(ds_path(cfg, "index_filings"))
  }
  done <- existing_partitions(cfg, "index_filings")

  summary <- vector("list", nrow(grid))
  for (i in seq_len(nrow(grid))) {
    year <- grid$year[i]; qn <- grid$q[i]; qq <- paste0("Q", qn)
    if (nrow(done[year == grid$year[i] & quarter == qq])) {
      summary[[i]] <- data.table(year = year, quarter = qq, n = NA_integer_, status = "skip")
      next
    }
    url <- sprintf("%s/%d/QTR%d/master.idx", cfg$sec$base_fullindex, year, qn)
    txt <- tryCatch(sec_fetch_text(url, cfg), error = function(e) NULL)
    if (is.null(txt)) {
      summary[[i]] <- data.table(year = year, quarter = qq, n = 0L, status = "unavailable")
      next
    }
    dt <- parse_master_idx(txt, forms)
    if (nrow(dt) == 0L) {
      summary[[i]] <- data.table(year = year, quarter = qq, n = 0L, status = "empty")
      next
    }
    dt[, `:=`(
      cik = pad_cik(cik),
      fdate = as.Date(fdate),
      accession = sub("\\.txt$", "", basename(filename)),
      url = file.path("https://www.sec.gov/Archives", filename),
      year = year,
      quarter = qq
    )]
    write_ds(dt, cfg, "index_filings", partitioning = c("year", "quarter"))
    summary[[i]] <- data.table(year = year, quarter = qq, n = nrow(dt), status = "ok")
    cli::cli_alert_success("Index {year} {qq}: {nrow(dt)} 8-K filings.")
  }
  invisible(rbindlist(summary))
}

#' Read the filing index (optionally filtered) as a data.table
#' @param cfg Config.
#' @param where Optional SQL `WHERE` clause.
#' @return data.table or NULL.
#' @export
read_filing_index <- function(cfg, where = NULL) {
  read_ds(cfg, "index_filings", where = where)
}
