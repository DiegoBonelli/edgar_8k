# Detect the 8-K "items" (triggering events) declared in a filing.
#
# The 8-K form was restructured effective 2004-08-23 (SEC Release 33-8400):
# before that date items were single integers (old Items 1-9); after, a
# sectioned X.YZ scheme (e.g. 1.01, 2.02, 5.02, 9.01). We branch on the filing
# date and keep the two schemes in separate flag sets so no information is
# invented by remapping.

.form_restructure_date <- 20040823L

# The standard post-2004 item set (used to build the fixed flag columns).
.modern_items <- c(
  "1.01","1.02","1.03","1.04","1.05",
  "2.01","2.02","2.03","2.04","2.05","2.06",
  "3.01","3.02","3.03",
  "4.01","4.02",
  "5.01","5.02","5.03","5.04","5.05","5.06","5.07","5.08",
  "6.01","6.02","6.03","6.04","6.05",
  "7.01",
  "8.01",
  "9.01"
)

# Normalise a filing date to an integer YYYYMMDD (NA-safe).
.fdate_int <- function(fdate) {
  suppressWarnings(as.integer(gsub("\\D", "", substr(as.character(fdate), 1L, 8L))))
}

#' Detect triggered 8-K items in cleaned filing text
#'
#' @param text The cleaned body text (single string) or a character vector.
#' @param fdate Filing date (YYYYMMDD-ish); selects the item scheme.
#' @return A list with `items` (character vector of detected item codes),
#'   `legacy` (integer vector of old single-digit items, pre-2004), and
#'   `items_csv` (comma-joined `items`).
#' @keywords internal
#' @noRd
extract_items <- function(text, fdate = NA) {
  s <- paste(text, collapse = "\n")
  fi <- .fdate_int(fdate)
  is_legacy <- !is.na(fi) && fi < .form_restructure_date

  items <- character(0)
  legacy <- integer(0)

  if (is_legacy) {
    # Old scheme: "Item 5", "Item 7." etc. (single digit 1-9).
    m <- regmatches(s, gregexpr("\\bItem\\s+([1-9])\\b", s, ignore.case = TRUE, perl = TRUE))[[1]]
    if (length(m)) {
      legacy <- sort(unique(as.integer(sub("(?i).*Item\\s+", "", m, perl = TRUE))))
    }
  } else {
    # Modern scheme: "Item 1.01", "Item 9.01" (X.YZ).
    m <- regmatches(s, gregexpr("\\bItem\\s+(\\d\\.\\d{2})\\b", s, ignore.case = TRUE, perl = TRUE))[[1]]
    if (length(m)) {
      items <- sort(unique(sub("(?i).*Item\\s+", "", m, perl = TRUE)))
    }
  }

  list(items = items, legacy = legacy, items_csv = paste(items, collapse = ","))
}

# Build the fixed wide flag columns (item_X_YZ / legacy_item_N) for one filing.
# Returns a one-row data.table.
item_flag_row <- function(detected) {
  cols <- list()
  for (it in .modern_items) {
    cols[[paste0("item_", gsub("\\.", "_", it))]] <- it %in% detected$items
  }
  for (n in 1:9) {
    cols[[paste0("legacy_item_", n)]] <- n %in% detected$legacy
  }
  as.data.table(cols)
}
