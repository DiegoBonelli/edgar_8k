# edgar8k 0.1.0

Initial release.

* Stage 1 — `build_filing_index()`: discover all 8-K / 8-K/A filings from the
  EDGAR quarterly `master.idx` (1993 Q4 onward) into a Parquet index.
* Stage 2 — `process_quarter()` / `process_all_quarters()`: per-quarter
  download → SRAF "Stage One" clean → ZSTD-compressed corpus, deleting each
  quarter's transient scratch afterwards. Resumable via completion markers.
* Stage 3 — `build_panel()`: slim, text-free metadata panel with one logical
  flag per 8-K item (modern `item_*` and legacy `legacy_item_*`).
* SRAF Stage One cleaning (`clean_stage_one()`), header extraction, and item
  detection (handling the 2004-08-23 form restructure).
* Networking respects SEC fair-access limits (honest User-Agent, ≤ 10 req/s,
  bounded retry, resumable downloads).
