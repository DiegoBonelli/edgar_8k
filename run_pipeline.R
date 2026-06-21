#!/usr/bin/env Rscript
# ---------------------------------------------------------------------------
# edgar8k end-to-end pipeline.
#
# Downloads and cleans every SEC 8-K / 8-K/A filing in the configured date
# range, storing the cleaned text as a ZSTD-compressed Arrow dataset and a slim
# metadata panel. Runs one quarter at a time so peak disk stays small.
#
# Prerequisites:
#   * Set the SEC contact User-Agent (required by SEC fair-access policy):
#       Sys.setenv(SEC_CONTACT = "Your Name Org you@example.com")
#     or put it in .Renviron as SEC_CONTACT=...
#   * Edit inst/config/config.yml (or a local config.yml) as needed.
#
# Usage:
#   Rscript run_pipeline.R                 # full range from config
#   (or source() it interactively and call the stage functions directly)
# ---------------------------------------------------------------------------

# Load the package. During development use devtools::load_all(); once installed,
# library(edgar8k) works too.
if (requireNamespace("devtools", quietly = TRUE) && file.exists("DESCRIPTION")) {
  devtools::load_all(".", quiet = TRUE)
} else {
  library(edgar8k)
}

progressr::handlers(global = TRUE)

cfg <- load_config()
print(cfg)

# Stage 1: build the filing index (tiny; metadata only).
build_filing_index(cfg)

# Stage 2: per-quarter download -> SRAF Stage One clean -> compressed corpus.
#          Resumable; finished quarters are skipped.
process_all_quarters(cfg)

# Stage 3: build the slim, text-free metadata panel.
build_panel(cfg)

cli::cli_alert_success("edgar8k pipeline complete.")
