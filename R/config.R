# Configuration loading and validation.

#' Load and validate the edgar8k configuration
#'
#' Reads a `config.yml` (via the \pkg{config} package) and returns a validated,
#' normalised configuration list. The SEC contact string is read from the
#' environment by the YAML's `!expr` entry, not stored in the file.
#'
#' Resolution order for the file: the `file` argument, then the `R_CONFIG_FILE`
#' environment variable, then `./config.yml`, then the default shipped with the
#' package (`system.file("config/config.yml", package = "edgar8k")`).
#'
#' Validation: resolves `data_root` to an absolute path; fills an open-ended
#' `date_range` with the current year/quarter; **requires** a non-empty SEC
#' contact (SEC fair-access policy); caps request rate and connections at the
#' SEC ceiling of 10; and resolves `~` worker counts to
#' `parallelly::availableCores() - 1`.
#'
#' @param file Optional path to a `config.yml`.
#' @param config Active configuration name (default from `R_CONFIG_ACTIVE`, or
#'   `"default"`).
#' @return A list of class `"edgar8k_config"`. Also cached for [get_config()].
#' @export
load_config <- function(file = NULL, config = NULL) {
  if (is.null(file)) {
    env_file <- Sys.getenv("R_CONFIG_FILE", "")
    file <- if (nzchar(env_file) && fs::file_exists(env_file)) {
      env_file
    } else if (fs::file_exists("config.yml")) {
      "config.yml"
    } else {
      system.file("config", "config.yml", package = "edgar8k")
    }
  }
  if (!nzchar(file) || !fs::file_exists(file)) {
    cli::cli_abort("Could not locate a {.file config.yml}. Pass {.arg file} or create one.")
  }
  if (is.null(config)) config <- Sys.getenv("R_CONFIG_ACTIVE", "default")

  cfg <- config::get(file = file, config = config)
  cfg <- validate_config(cfg)
  cfg$.file <- fs::path_abs(file)
  cfg$.active <- config
  class(cfg) <- c("edgar8k_config", "list")
  .edgar8k_env$config <- cfg
  cfg
}

#' Return the configuration loaded most recently by [load_config()]
#' @return The cached `edgar8k_config`.
#' @export
get_config <- function() {
  cfg <- .edgar8k_env$config
  if (is.null(cfg)) cli::cli_abort("No configuration loaded yet; call {.fn load_config} first.")
  cfg
}

# Validate / normalise a raw config list. Exposed unexported for testing.
validate_config <- function(cfg) {
  # --- data root ---
  if (is.null(cfg$data_root) || !nzchar(cfg$data_root)) {
    cli::cli_abort("Config field {.field data_root} is required.")
  }
  cfg$data_root <- fs::path_abs(cfg$data_root)

  # --- date range (fill open ends with the current period) ---
  today <- Sys.Date()
  cur_year <- as.integer(format(today, "%Y"))
  cur_q <- ceiling(as.integer(format(today, "%m")) / 3)
  dr <- cfg$date_range %||% list()
  dr$start_year <- dr$start_year %||% 1993L
  dr$start_quarter <- dr$start_quarter %||% 4L
  dr$end_year <- dr$end_year %||% cur_year
  dr$end_quarter <- dr$end_quarter %||% cur_q
  cfg$date_range <- lapply(dr, as.integer)

  # --- SEC settings ---
  sec <- cfg$sec %||% list()
  if (is.null(sec$contact) || !nzchar(trimws(sec$contact))) {
    cli::cli_abort(c(
      "A SEC contact User-Agent is required by SEC fair-access policy.",
      "i" = "Set env var {.envvar SEC_CONTACT} (e.g. {.val Your Name Org you@example.com})."
    ))
  }
  sec$requests_per_second <- min(sec$requests_per_second %||% 8L, 10L)
  sec$max_connections <- min(sec$max_connections %||% 8L, 10L)
  sec$max_tries <- sec$max_tries %||% 5L
  sec$timeout_seconds <- sec$timeout_seconds %||% 60L
  sec$base_archives <- sec$base_archives %||% "https://www.sec.gov/Archives/edgar"
  sec$base_fullindex <- sec$base_fullindex %||% "https://www.sec.gov/Archives/edgar/full-index"
  sec$base_data <- sec$base_data %||% "https://data.sec.gov"
  cfg$sec <- sec

  # --- workers (resolve NULL -> availableCores - 1) ---
  default_workers <- max(1L, parallelly::availableCores() - 1L)
  wk <- cfg$workers %||% list()
  wk$download <- as.integer(wk$download %||% 4L)
  wk$parse <- as.integer(wk$parse %||% default_workers)
  cfg$workers <- wk

  # --- forms ---
  cfg$forms <- cfg$forms %||% list(all_8k = c("8-K", "8-K/A"))

  # --- cleaning options ---
  cl <- cfg$cleaning %||% list()
  cl$tag_exhibits <- isTRUE(cl$tag_exhibits %||% TRUE)
  cl$remove_tables <- isTRUE(cl$remove_tables %||% TRUE)
  cfg$cleaning <- cl

  # --- storage options ---
  st <- cfg$storage %||% list()
  st$compression <- st$compression %||% "zstd"
  st$keep_raw <- isTRUE(st$keep_raw %||% FALSE)
  cfg$storage <- st

  # --- overwrite defaults ---
  ow <- cfg$overwrite %||% list()
  for (k in c("index", "process", "panel")) ow[[k]] <- isTRUE(ow[[k]])
  cfg$overwrite <- ow

  out <- cfg$output %||% list()
  out$write_csv <- isTRUE(out$write_csv %||% FALSE)
  out$csv_dir <- out$csv_dir %||% fs::path(cfg$data_root, "final_csv")
  cfg$output <- out

  cfg
}

#' Print an edgar8k configuration
#' @param x An `edgar8k_config`.
#' @param ... Unused.
#' @return `x`, invisibly.
#' @export
print.edgar8k_config <- function(x, ...) {
  cli::cli_h1("edgar8k configuration")
  cli::cli_li("data_root: {.path {x$data_root}}")
  cli::cli_li("period: {x$date_range$start_year} Q{x$date_range$start_quarter} -> {x$date_range$end_year} Q{x$date_range$end_quarter}")
  cli::cli_li("SEC: {x$sec$requests_per_second} req/s, {x$sec$max_connections} connections")
  cli::cli_li("workers: download={x$workers$download}, parse={x$workers$parse}")
  cli::cli_li("storage: {x$storage$compression} compression, keep_raw={x$storage$keep_raw}")
  invisible(x)
}
