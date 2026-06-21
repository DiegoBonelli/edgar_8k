# SRAF "Stage One" parsing (Loughran-McDonald). Turns a raw EDGAR full-submission
# .txt file into clean body text: encoded binaries, HTML/XML/XBRL markup and
# tables are removed; exhibits are kept and wrapped in <EX-##>...</EX-##> tags;
# the SEC header is preserved verbatim in a tagged block. A <FileStats> header
# records what was removed.
#
# Reference:
# https://sraf.nd.edu/sec-edgar-data/cleaned-10x-files/10x-stage-one-parsing-documentation/

# Document-segment types whose ASCII-encoded binary payload is removed wholesale.
.binary_types <- c("GRAPHIC", "ZIP", "EXCEL", "JSON", "PDF")

# gsub that also reports how many characters it removed (single string in).
.strip_count <- function(s, pattern, replacement = "", ignore.case = TRUE) {
  before <- nchar(s)
  s2 <- gsub(pattern, replacement, s, perl = TRUE, ignore.case = ignore.case)
  list(text = s2, removed = before - nchar(s2))
}

# Split a submission body into <DOCUMENT> segments. Returns a list of
# list(type, text). If there are no <DOCUMENT> tags (very old filings), the
# whole body is one segment of the given fallback type.
split_documents <- function(body, fallback_type = "8-K") {
  segs <- regmatches(body, gregexpr("(?s)<DOCUMENT>.*?</DOCUMENT>", body, perl = TRUE))[[1]]
  if (!length(segs)) {
    return(list(list(type = toupper(fallback_type), text = body)))
  }
  lapply(segs, function(seg) {
    type <- sub("(?s).*?<TYPE>([^\r\n<]*).*", "\\1", seg, perl = TRUE)
    if (identical(type, seg)) type <- fallback_type
    text <- if (grepl("<TEXT>", seg, fixed = TRUE)) {
      sub("(?s).*?<TEXT>(.*?)</TEXT>.*", "\\1", seg, perl = TRUE)
    } else seg
    list(type = toupper(trimws(type)), text = text)
  })
}

# Exhibit number from a document TYPE (e.g. "EX-99.1" -> "99.1"), or NA.
exhibit_number <- function(type) {
  if (is.na(type) || !grepl("^EX", type)) return(NA_character_)
  num <- sub("^EX[-.]?", "", type)
  if (nzchar(num)) num else "OTHER"
}

#' Clean one raw filing with the SRAF Stage One algorithm
#'
#' @param txt Character vector: the full filing text (one element per line).
#' @param header A header record from [extract_header()] (used for the preserved
#'   SEC-HEADER block and the fallback document type); optional.
#' @param opts Cleaning options (`tag_exhibits`, `remove_tables`); defaults on.
#' @return A list: `text` (the cleaned document string), and the statistics
#'   `n_chars_raw, n_chars_clean, n_words, n_tables, n_exhibits`.
#' @keywords internal
#' @noRd
clean_stage_one <- function(txt, header = NULL, opts = list()) {
  tag_exhibits <- isTRUE(opts$tag_exhibits %||% TRUE)
  remove_tables <- isTRUE(opts$remove_tables %||% TRUE)

  full <- paste(txt, collapse = "\n")
  gross <- nchar(full)

  # --- Preserve the SEC header, separate it from the body. -----------------
  he <- header_end_line(txt)
  header_text <- paste(txt[seq_len(he)], collapse = "\n")
  body <- if (he < length(txt)) paste(txt[(he + 1L):length(txt)], collapse = "\n") else ""

  fallback_type <- (header$form %||% "8-K")
  docs <- split_documents(body, fallback_type)

  ascii_chars <- 0L; xbrl_chars <- 0L; xml_chars <- 0L; html_chars <- 0L
  n_tables <- 0L; n_exhibits <- 0L
  kept <- character(0)

  for (doc in docs) {
    type <- doc$type
    content <- doc$text

    # Step 1: drop whole ASCII-encoded binary documents.
    if (type %in% .binary_types) { ascii_chars <- ascii_chars + nchar(content); next }
    # Drop a standalone XBRL/XML instance document wholesale.
    if (grepl("^EX-101", type) || grepl("^EX-99\\.SDR", type)) {
      xbrl_chars <- xbrl_chars + nchar(content); next
    }

    # Step 1 (inline): uuencoded blocks and <PDF>/<GRAPHIC> inline payloads.
    r <- .strip_count(content, "(?s)\nbegin [0-7]{3} .*?\nend\n"); content <- r$text; ascii_chars <- ascii_chars + r$removed
    r <- .strip_count(content, "(?s)<PDF>.*?</PDF>");             content <- r$text; ascii_chars <- ascii_chars + r$removed
    r <- .strip_count(content, "(?s)<GRAPHIC>.*?</GRAPHIC>");     content <- r$text; ascii_chars <- ascii_chars + r$removed

    # Step 4: remove XBRL (block form and inline ix:/xbrli: tags).
    r <- .strip_count(content, "(?s)<XBRL[ >].*?</XBRL>"); content <- r$text; xbrl_chars <- xbrl_chars + r$removed
    r <- .strip_count(content, "(?s)<(ix|xbrli|xbrldi|link|xsd):.*?>"); content <- r$text; xbrl_chars <- xbrl_chars + r$removed

    # Step 3: remove embedded XML blocks.
    r <- .strip_count(content, "(?s)<XML[ >]?.*?</XML>"); content <- r$text; xml_chars <- xml_chars + r$removed

    # Tables: SRAF excludes tables from the output (count, then drop).
    if (remove_tables) {
      hits <- gregexpr("<TABLE[ >]", content, ignore.case = TRUE)[[1]]
      n_tables <- n_tables + sum(hits > 0L)
      r <- .strip_count(content, "(?s)<TABLE[ >].*?</TABLE>"); content <- r$text
    }

    # Remove <style>/<script> blocks wholesale (their content is not prose).
    r <- .strip_count(content, "(?s)<STYLE[ >].*?</STYLE>");   content <- r$text; html_chars <- html_chars + r$removed
    r <- .strip_count(content, "(?s)<SCRIPT[ >].*?</SCRIPT>"); content <- r$text; html_chars <- html_chars + r$removed

    # Steps 6-7: non-breaking spaces and ampersand entities.
    content <- gsub("&nbsp;|&#160;", " ", content, ignore.case = TRUE)
    content <- gsub("&amp;|&#0*38;", "&", content, ignore.case = TRUE)

    # Step 10: remove all remaining markup tags (covers DIV/TR/TD/FONT etc.).
    r <- .strip_count(content, "<[^>]+>", replacement = " "); content <- r$text; html_chars <- html_chars + r$removed

    # Step 8: decode common entities, then drop any remaining references.
    content <- gsub("&lt;", "<", content, ignore.case = TRUE)
    content <- gsub("&gt;", ">", content, ignore.case = TRUE)
    content <- gsub("&quot;", "\"", content, ignore.case = TRUE)
    content <- gsub("&#0*39;|&apos;", "'", content, ignore.case = TRUE)
    content <- gsub("&#[0-9]+;|&#x[0-9a-f]+;|&[a-z]+;", " ", content, ignore.case = TRUE)

    # Step 11: collapse runs of spaces/tabs and excess blank lines.
    content <- gsub("[ \t]+", " ", content)
    content <- gsub(" *\n *", "\n", content)
    content <- gsub("\n{3,}", "\n\n", content)
    content <- trimws(content)

    if (!nzchar(content)) next

    # Step 9: tag exhibits.
    ex <- exhibit_number(type)
    if (!is.na(ex) && tag_exhibits) {
      n_exhibits <- n_exhibits + 1L
      content <- paste0("<EX-", ex, ">\n", content, "\n</EX-", ex, ">")
    }
    kept <- c(kept, content)
  }

  clean_body <- paste(kept, collapse = "\n\n")
  net <- nchar(clean_body)
  n_words <- if (nzchar(clean_body)) {
    length(strsplit(clean_body, "\\s+")[[1]])
  } else 0L

  filestats <- paste0(
    "<Header>\n  <FileStats>\n",
    sprintf("    <GrossFileSize>%d</GrossFileSize>\n", gross),
    sprintf("    <NetFileSize>%d</NetFileSize>\n", net),
    sprintf("    <ASCIIEncodedChars>%d</ASCIIEncodedChars>\n", ascii_chars),
    sprintf("    <HTMLChars>%d</HTMLChars>\n", html_chars),
    sprintf("    <XBRLChars>%d</XBRLChars>\n", xbrl_chars),
    sprintf("    <XMLChars>%d</XMLChars>\n", xml_chars),
    sprintf("    <NumberOfTables>%d</NumberOfTables>\n", n_tables),
    sprintf("    <NumberOfExhibits>%d</NumberOfExhibits>\n", n_exhibits),
    "  </FileStats>\n</Header>\n"
  )
  # Preserve the header, but strip any existing SGML header tags so we emit a
  # single, consistent <SEC-HEADER>...</SEC-HEADER> block.
  header_clean <- trimws(gsub("</?(SEC|IMS)-HEADER>", "", header_text, perl = TRUE, ignore.case = TRUE))
  out <- paste0(filestats,
                "<SEC-HEADER>\n", header_clean, "\n</SEC-HEADER>\n\n",
                clean_body, "\n")

  list(text = out, n_chars_raw = gross, n_chars_clean = net, n_words = n_words,
       n_tables = n_tables, n_exhibits = n_exhibits)
}
