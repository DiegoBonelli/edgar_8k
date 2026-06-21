# Filing header extraction from the SEC SGML envelope. Produces the filing-level
# identity record (accession, form, dates, filer). 8-K headers carry no
# cover-page totals, so this is simpler than the 13F equivalent.

# Pull a single tagged value ("LABEL: value") from header lines.
hdr_value <- function(lines, label) {
  hit <- lines[grepl(label, lines, fixed = TRUE)]
  if (!length(hit)) return(NA_character_)
  trimws(sub(paste0("^.*", label), "", gsub("\t", "", hit[1])))
}

# One FILER block -> a one-row data.table of identity + business address.
one_filer <- function(block) {
  ba <- which(grepl("BUSINESS ADDRESS:", block))
  ma <- which(grepl("MAIL ADDRESS:", block))
  addr <- if (length(ba)) {
    block[(ba[1] + 1):(if (length(ma)) ma[1] - 1 else min(length(block), ba[1] + 8))]
  } else character(0)
  data.table(
    cik = hdr_value(block, "CENTRAL INDEX KEY:"),
    cikname = hdr_value(block, "COMPANY CONFORMED NAME:"),
    street1 = hdr_value(addr, "STREET 1:"),
    street2 = hdr_value(addr, "STREET 2:"),
    city = hdr_value(addr, "CITY:"),
    state = hdr_value(addr, "STATE:"),
    zip = hdr_value(addr, "ZIP:"),
    phone = hdr_value(addr, "BUSINESS PHONE:")
  )
}

#' Locate the end of the SGML header block (line index of `</SEC-HEADER>`)
#'
#' Recent filings use `<SEC-HEADER>...</SEC-HEADER>`; some legacy filings use
#' `<IMS-HEADER>`. Falls back to a fixed line budget if neither tag is present.
#' @keywords internal
#' @noRd
header_end_line <- function(txt) {
  end <- which(grepl("</SEC-HEADER>|</IMS-HEADER>", txt, ignore.case = TRUE))
  if (length(end)) min(end) else min(length(txt), 300L)
}

#' Extract the filing header / identity record
#'
#' @param txt Character vector: the full filing text (one element per line).
#' @return A list with `accession, form, rdate, fdate, is_amendment, filers`
#'   (a data.table, one row per FILER), and `n_filers`.
#' @keywords internal
#' @noRd
extract_header <- function(txt) {
  hdr <- txt[1:header_end_line(txt)]

  accession <- hdr_value(hdr, "ACCESSION NUMBER:")
  form <- hdr_value(hdr, "CONFORMED SUBMISSION TYPE:")
  rdate <- hdr_value(hdr, "CONFORMED PERIOD OF REPORT:")
  fdate <- hdr_value(hdr, "FILED AS OF DATE:")

  fi <- which(grepl("^\\s*FILER:|^\\s*FILED BY:|^\\s*SUBJECT COMPANY:", hdr))
  if (!length(fi)) fi <- 1L
  bounds <- c(fi, length(hdr) + 1L)
  filers <- rbindlist(lapply(seq_along(fi), function(i) {
    one_filer(hdr[fi[i]:(bounds[i + 1] - 1L)])
  }), fill = TRUE)
  filers[, filer_index := .I]

  list(
    accession = accession, form = form, rdate = rdate, fdate = fdate,
    is_amendment = isTRUE(grepl("/A$", form %||% "")),
    filers = filers, n_filers = nrow(filers)
  )
}
