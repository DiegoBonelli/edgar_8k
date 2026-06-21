#' edgar8k: Download and Clean SEC 8-K Filings into an Arrow Dataset
#'
#' Builds a corpus of cleaned U.S. SEC Form 8-K filing text. The pipeline:
#' \enumerate{
#'   \item discovers filings from the EDGAR quarterly form indexes,
#'   \item processes one quarter at a time --- downloading that quarter's raw
#'         filings to a transient scratch directory, applying the
#'         Loughran-McDonald "Stage One" clean (remove encoded binaries,
#'         HTML/XML/XBRL markup and tables; keep tagged exhibits and the SEC
#'         header), detecting the triggered 8-K items, then writing the cleaned
#'         text and metadata to a ZSTD-compressed Apache Arrow (Parquet) data
#'         set and deleting the scratch directory, and
#'   \item builds a slim metadata panel (no text) for analysis.
#' }
#'
#' All configuration lives in a \code{config.yml} read by [load_config()]; no
#' working-directory or hardcoded-path assumptions. Network access respects
#' SEC fair-access limits (an honest User-Agent and a hard cap below 10
#' requests/second). CPU-bound work uses \pkg{future}/\pkg{furrr} so behaviour
#' is identical on Windows and macOS.
#'
#' @keywords internal
"_PACKAGE"

#' @importFrom data.table := .SD .N .I .GRP data.table as.data.table rbindlist
#'   fread fwrite setnames setcolorder setorder setorderv setDT setDTthreads
#'   nafill fifelse fcoalesce uniqueN shift
#' @importFrom rlang .data abort warn inform %||%
## usethis namespace: start
## usethis namespace: end
NULL

# Column names used via data.table non-standard evaluation. Declaring them here
# keeps `R CMD check` quiet about "no visible binding for global variable".
utils::globalVariables(c(
  ".", "..cols",
  # filing index / header
  "cik", "cikname", "company", "form", "rdate", "fdate", "accession",
  "filename", "url", "year", "quarter", "q", "k",
  "is_amendment", "n_filers", "filer_index",
  "street1", "street2", "city", "state", "zip", "phone",
  # parse / clean output
  "items", "items_csv", "cleaned_text", "n_tables", "n_exhibits",
  "n_words", "n_chars_raw", "n_chars_clean", "cleaned_path",
  # dedup / panel intermediates
  ".ord", "V1",
  # download manifest
  "dest", "status", "status_code", "bytes", "last_tried",
  "success", "destfile"
))
