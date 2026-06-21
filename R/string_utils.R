# Fast multi-pattern string helpers. These batch many alternation patterns into
# single regex calls (use n ~ 100) so matching many patterns against many filing
# lines stays fast.

#' Vectorised "does x match ANY of pattern" with batching
#'
#' @param pattern Character vector of (sub)patterns to OR together.
#' @param x Character vector to test.
#' @param n Batch size; patterns are joined `n` at a time with `|`. Use `~100`.
#'   `n = 1` falls back to one `grepl()` per pattern.
#' @param ... Passed to [base::grepl()] (e.g. `ignore.case`).
#' @return Logical vector the length of `x`.
#' @keywords internal
#' @noRd
grepl_multiple <- function(pattern, x, n, ...) {
  matches <- rep(FALSE, length(x))
  len <- length(pattern)
  if (len == 0L) return(matches)
  if (n > 1) {
    for (i in seq_len(ceiling(len / n))) {
      idx <- (1 + (i - 1) * n):min(i * n, len)
      matches <- pmax(matches, grepl(paste0(pattern[idx], collapse = "|"), x, ...))
    }
  } else {
    for (p in pattern) matches <- pmax(matches, grepl(p, x, ...))
  }
  as.logical(matches)
}

#' Apply a sequence of `gsub` substitutions to `x`
#'
#' @param pattern,replacement Equal-length character vectors of regexes and
#'   replacements applied in order.
#' @param x Character vector.
#' @return `x` with all substitutions applied (unchanged if `pattern` is empty).
#' @keywords internal
#' @noRd
gsub_all <- function(pattern, replacement, x) {
  if (length(pattern) == 0L) return(x)
  for (i in seq_along(pattern)) x <- gsub(pattern[i], replacement[i], x)
  x
}
