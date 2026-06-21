# Small general-purpose helpers.

#' Evaluate an expression capturing both its value and any warning/error
#'
#' Returns a list with `value` (the result, or `NULL` on error), `warning`, and
#' `error`. Used to record parse problems without aborting a batch.
#'
#' @param expr An expression to evaluate.
#' @return `list(value=, warning=, error=)`.
#' @keywords internal
#' @noRd
catch_warning_error <- function(expr) {
  warn <- NULL
  err <- NULL
  value <- withCallingHandlers(
    tryCatch(expr, error = function(e) { err <<- e; NULL }),
    warning = function(w) { warn <<- w; invokeRestart("muffleWarning") }
  )
  list(value = value, warning = warn, error = err)
}

# --- Reporting-period (rdate) helpers --------------------------------------
# `rdate` is the SEC "CONFORMED PERIOD OF REPORT", a YYYYMMDD string/number.

#' Year (integer) from a YYYYMMDD report date
#' @keywords internal
#' @noRd
rd_year <- function(rdate) as.integer(substr(as.character(rdate), 1L, 4L))

#' Calendar quarter ("Q1".."Q4") from a YYYYMMDD report date
#' @keywords internal
#' @noRd
rd_quarter <- function(rdate) {
  m <- as.integer(substr(as.character(rdate), 5L, 6L))
  paste0("Q", ceiling(m / 3))
}

#' Two-character CIK partition bucket (zero-padded CIK -> first 2 digits)
#' @keywords internal
#' @noRd
cik_prefix <- function(cik) {
  substr(formatC(as.integer(cik), width = 10L, flag = "0", format = "d"), 1L, 2L)
}

#' Zero-pad a CIK to the canonical 10-digit string
#' @keywords internal
#' @noRd
pad_cik <- function(cik) {
  formatC(suppressWarnings(as.integer(cik)), width = 10L, flag = "0", format = "d")
}
