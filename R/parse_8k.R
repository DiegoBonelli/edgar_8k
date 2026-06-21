# Orchestrates the per-filing parse: header -> SRAF Stage One clean -> item
# detection -> one assembled row (metadata + cleaned text).

# Integer YYYYMMDD from a header date string (NA-safe).
to_yyyymmdd_int <- function(x) {
  suppressWarnings(as.integer(gsub("\\D", "", substr(as.character(x), 1L, 8L))))
}

#' Parse one filing's text into a single corpus row
#'
#' @param txt Character vector: the full filing text.
#' @param meta Optional list with authoritative `accession`, `cik`, `year`,
#'   `quarter` from the filing index (used as fallback / partition keys).
#' @param opts Cleaning options (see [clean_stage_one()]).
#' @return A one-row `data.table`, or `NULL` on failure.
#' @keywords internal
#' @noRd
parse_8k <- function(txt, meta = list(), opts = list()) {
  if (is.null(txt) || !length(txt)) return(NULL)
  hdr <- extract_header(txt)
  cleaned <- clean_stage_one(txt, hdr, opts)
  fdate <- hdr$fdate %||% meta$fdate
  detected <- extract_items(cleaned$text, fdate)
  flags <- item_flag_row(detected)

  cik <- hdr$filers$cik[1]
  if (is.na(cik) || !nzchar(cik %||% "")) cik <- meta$cik
  accession <- hdr$accession
  if (is.na(accession) || !nzchar(accession %||% "")) accession <- meta$accession

  base <- data.table(
    cik = pad_cik(cik),
    accession = accession,
    form = hdr$form %||% meta$form,
    is_amendment = hdr$is_amendment,
    rdate = to_yyyymmdd_int(hdr$rdate),
    fdate = to_yyyymmdd_int(fdate),
    items = detected$items_csv,
    cikname = hdr$filers$cikname[1],
    n_filers = hdr$n_filers
  )
  stats <- data.table(
    n_tables = cleaned$n_tables, n_exhibits = cleaned$n_exhibits,
    n_chars_raw = cleaned$n_chars_raw, n_chars_clean = cleaned$n_chars_clean,
    n_words = cleaned$n_words,
    cleaned_text = cleaned$text
  )
  cbind(base, flags, stats)
}

# Read one downloaded filing file and parse it. `meta` carries index identity +
# partition keys; on parse failure returns NULL (the caller filters those out).
parse_one_path <- function(path, meta = list(), opts = list()) {
  if (!file.exists(path)) return(NULL)
  txt <- tryCatch(readLines(path, warn = FALSE, encoding = "latin1"),
                  error = function(e) NULL)
  if (is.null(txt)) return(NULL)
  row <- tryCatch(parse_8k(txt, meta = meta, opts = opts), error = function(e) NULL)
  if (is.null(row)) return(NULL)
  row[, `:=`(year = as.integer(meta$year), quarter = as.character(meta$quarter))]
  row[]
}
