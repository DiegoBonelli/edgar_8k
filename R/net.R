# SEC EDGAR HTTP layer: honest User-Agent, throttle <= 10 req/s, bounded retry.

# Treat these HTTP statuses as transient (worth retrying).
.transient_status <- c(429L, 500L, 502L, 503L, 504L)

#' The configured SEC User-Agent contact string (errors if unset)
#' @keywords internal
#' @noRd
sec_user_agent <- function(cfg) {
  ua <- cfg$sec$contact %||% ""
  if (!nzchar(trimws(ua))) {
    cli::cli_abort(c("SEC contact User-Agent is not set.",
                     "i" = "Set env var {.envvar SEC_CONTACT}."))
  }
  ua
}

#' Base httr2 request to SEC with UA, timeout, throttle, and retry/backoff
#' @keywords internal
#' @noRd
sec_request <- function(url, cfg) {
  httr2::request(url) |>
    httr2::req_user_agent(sec_user_agent(cfg)) |>
    httr2::req_timeout(cfg$sec$timeout_seconds %||% 60L) |>
    httr2::req_throttle(rate = cfg$sec$requests_per_second %||% 8L) |>
    httr2::req_retry(
      max_tries = cfg$sec$max_tries %||% 5L,
      backoff = function(i) min(60, 2^i),
      is_transient = function(resp) httr2::resp_status(resp) %in% .transient_status
    )
}

#' Fetch a URL body as a character string (for index/JSON/text endpoints)
#' @keywords internal
#' @noRd
sec_fetch_text <- function(url, cfg) {
  httr2::resp_body_string(httr2::req_perform(sec_request(url, cfg)))
}

#' Fetch and parse a JSON endpoint (e.g. data.sec.gov submissions)
#' @keywords internal
#' @noRd
sec_fetch_json <- function(url, cfg) {
  httr2::resp_body_json(httr2::req_perform(sec_request(url, cfg)),
                        simplifyVector = FALSE)
}

# TRUE for paths that exist and are non-empty (vectorised, no error on missing).
file_nonempty <- function(paths) {
  ok <- fs::file_exists(paths)
  if (any(ok)) ok[ok] <- as.numeric(fs::file_size(paths[ok])) > 0
  unname(ok)
}
