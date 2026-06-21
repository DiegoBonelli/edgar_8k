# edgar8k

Download and clean **every SEC Form 8-K / 8-K/A filing** from EDGAR into a
compressed, queryable Apache Arrow (Parquet) data set.

Each filing is cleaned with the Loughran–McDonald **"Stage One"** parse
(remove encoded binaries, HTML/XML/XBRL markup and tables; keep tagged
exhibits and the SEC header), then stored as a ZSTD-compressed corpus
partitioned by year/quarter, plus a slim, text-free metadata panel for
analysis.

> Companion to [`edgar13f`](https://github.com/dbonelli/edgar13f); same
> configuration, networking, and Arrow/DuckDB conventions.

---

## Why this design

The full raw 8-K corpus is **hundreds of GB** and typically will not fit on a
laptop. `edgar8k` never persists the whole raw corpus. It works **one quarter
at a time**:

```
for each (year, quarter) not yet marked complete:
  1. download that quarter's raw filings  -> scratch/<year>_<quarter>/   (a few GB)
  2. clean + parse each filing             (CPU-parallel, SRAF Stage One)
  3. write cleaned text INLINE             -> 8k_corpus/year=*/quarter=*/  (ZSTD Parquet)
  4. delete scratch/<year>_<quarter>/      <- frees the raw bytes immediately
  5. write a completion marker             (resumable; skipped on re-run)
```

Cleaning shrinks each filing to a small fraction of its raw size, and ZSTD
compresses the text a further ~5–10×. In a live test, **3 filings totalling
~1 MB of raw submission text occupied 22 KB on disk** — so the entire
1993–present cleaned corpus is expected to land in roughly **10–30 GB**.

Peak disk = one quarter of scratch + the accumulating compressed corpus.

---

## Installation

Requires **R ≥ 4.1**. Install the package dependencies:

```r
install.packages(c(
  "arrow", "cli", "config", "curl", "data.table", "DBI", "duckdb", "fs",
  "furrr", "future", "httr2", "parallelly", "progressr", "rlang", "zoo"
))
```

> `arrow` must be built with the ZSTD codec (the CRAN binaries are). Check with
> `arrow::codec_is_available("zstd")`.

Then install `edgar8k` from a local clone:

```r
# from the repository root
devtools::install(".")      # or devtools::load_all(".") during development
```

---

## Configuration

All settings live in [`inst/config/config.yml`](inst/config/config.yml). Copy
it to your project as `config.yml` and edit, or point `R_CONFIG_FILE` at it.

The **SEC contact User-Agent is required** by SEC fair-access policy and is read
from the environment, never committed. Put it in `.Renviron`:

```
SEC_CONTACT=Your Name, Your Org, you@example.com
```

Key options:

| Field | Default | Notes |
|-------|---------|-------|
| `data_root` | `./data_8k` | root for all data (scratch + corpus + panel) |
| `date_range` | 1993 Q4 → current | `~` means "current year/quarter" |
| `sec.requests_per_second` | 8 | hard-capped at the SEC ceiling of 10 |
| `sec.max_connections` | 8 | concurrent download cap (≤ 10) |
| `workers.parse` | `~` | parse workers; `~` = `availableCores() - 1` |
| `cleaning.tag_exhibits` | `true` | wrap exhibits in `<EX-##>…</EX-##>` |
| `cleaning.remove_tables` | `true` | drop `<TABLE>…</TABLE>` (counted) |
| `storage.compression` | `zstd` | corpus Parquet codec |
| `storage.keep_raw` | `false` | keep each quarter's scratch instead of deleting |

---

## Usage

### Full pipeline

```r
Sys.setenv(SEC_CONTACT = "Your Name, Your Org, you@example.com")
```

```sh
# from the repository root
Rscript run_pipeline.R
```

Or step through it interactively:

```r
library(edgar8k)
progressr::handlers(global = TRUE)

cfg <- load_config()

build_filing_index(cfg)      # Stage 1: discover filings (tiny, metadata only)
process_all_quarters(cfg)    # Stage 2: download -> clean -> compress, per quarter
build_panel(cfg)             # Stage 3: slim, text-free metadata panel
```

The run is **resumable**: interrupt it any time and re-run — completed quarters
are skipped (via per-quarter markers) and no scratch is left behind.

### A single quarter

```r
process_quarter(cfg, 2020L, "Q1")
```

---

## Pipeline stages

| Stage | Function | Output |
|-------|----------|--------|
| 1 — Index | `build_filing_index()` | `index/filings/` — all 8-K filings from the EDGAR quarterly `master.idx` |
| 2 — Process | `process_all_quarters()` / `process_quarter()` | `8k_corpus/` — cleaned text + metadata (ZSTD Parquet) |
| 3 — Panel | `build_panel()` | `8k_panel/` — slim metadata index (no text) |

### SRAF Stage One cleaning (`clean_stage_one()`)

Implements the 11-step Loughran–McDonald algorithm
([documentation](https://sraf.nd.edu/sec-edgar-data/cleaned-10x-files/10x-stage-one-parsing-documentation/)):

1. Remove ASCII-encoded binary segments (`<GRAPHIC>`, `<ZIP>`, `<EXCEL>`, `<JSON>`, `<PDF>`, uuencoded blocks)
2. Remove formatting HTML tags (`<DIV>`, `<TR>`, `<TD>`, `<FONT>`, …)
3. Remove embedded XML
4. Remove XBRL (`<XBRL>…</XBRL>`, inline `ix:`/`xbrli:`)
5. Separate and preserve the SEC header
6. `&nbsp;` / `&#160;` → space
7. `&amp;` / `&#38;` → `&`
8. Decode/strip remaining character references
9. Tag exhibits as `<EX-##>…</EX-##>`
10. Strip all remaining markup
11. Collapse excess whitespace/linefeeds

Tables are excluded (and counted). Each cleaned document is prefixed with a
`<FileStats>` block recording gross/net sizes and removed-character counts, and
the original SEC header is preserved in a `<SEC-HEADER>` block.

### Item detection (`extract_items()`)

The 8-K form was restructured on **2004-08-23** (SEC Release 33-8400). Detection
branches on the filing date:

- **Post-2004**: sectioned items (`1.01`, `2.02`, `5.02`, `9.01`, …) → `item_*` flags
- **Pre-2004**: legacy single-digit items (1–9) → `legacy_item_*` flags (no lossy remap)

---

## Output layout

```
data_8k/
├── index/filings/year=*/quarter=*/          # Stage 1 (tiny metadata)
├── scratch/<year>_<quarter>/                # Stage 2 TRANSIENT raw — deleted per quarter
├── 8k_corpus/year=*/quarter=*/              # Stage 2 cleaned text + metadata (ZSTD) ← bulk
├── manifest/
│   ├── downloads/manifest.parquet           # download resumability
│   └── quarters_done/<year>_<quarter>.marker# per-quarter completion markers
└── 8k_panel/year=*/quarter=*/               # Stage 3 slim metadata index (no text)
```

### Schema

`8k_corpus` holds every panel column below **plus** `cleaned_text` (the SRAF
output). `8k_panel` omits `cleaned_text` to stay small — join on `accession` to
retrieve text.

| Column | Type | Notes |
|--------|------|-------|
| `cik` | character | zero-padded 10-digit |
| `accession` | character | filing accession |
| `form` | character | `8-K` or `8-K/A` |
| `is_amendment` | logical | `form == "8-K/A"` |
| `rdate` | integer | YYYYMMDD report period (NA if absent) |
| `fdate` | integer | YYYYMMDD filing date |
| `items` | character | comma-separated, e.g. `"2.02,9.01"` |
| `item_1_01` … `item_9_01` | logical | one per standard (post-2004) item |
| `legacy_item_1` … `legacy_item_9` | logical | pre-2004 single-digit items |
| `cikname` | character | filer name |
| `n_filers` | integer | number of filers |
| `n_tables` | integer | HTML tables removed |
| `n_exhibits` | integer | exhibits tagged |
| `n_chars_raw` | integer | original character count |
| `n_chars_clean` | integer | post-cleaning character count |
| `n_words` | integer | word count of cleaned text |
| `cleaned_text` | character | SRAF Stage One output (**`8k_corpus` only**) |
| `year`, `quarter` | integer, character | partition keys |

---

## Querying the output

Anything that reads Parquet works (DuckDB, Polars, pandas, Arrow). From R:

```r
cfg <- load_config()

# Earnings-results 8-Ks (Item 2.02) filed in 2020:
read_ds(cfg, "panel", where = "year = 2020 AND item_2_02 = TRUE")

# Quarterly filing counts:
ds_sql(cfg, "SELECT year, quarter, COUNT(*) n FROM {panel} GROUP BY 1,2 ORDER BY 1,2")

# Full cleaned text for one filing:
read_ds(cfg, "corpus", where = "accession = '0001564590-20-002843'",
        select = "accession, cleaned_text")
```

With the DuckDB CLI directly:

```sql
SELECT year, quarter, COUNT(*)
FROM read_parquet('data_8k/8k_panel/**/*.parquet', hive_partitioning = true)
GROUP BY 1, 2 ORDER BY 1, 2;
```

---

## Development

```r
devtools::load_all(".")
```

---

## Notes on SEC fair access

- An honest `User-Agent` (`SEC_CONTACT`) is sent on every request.
- Request rate is hard-capped below the SEC's 10 req/s ceiling.
- Downloads retry transient failures with exponential backoff and resume
  partial files.

Please set a real contact string and be a good citizen.

## License

MIT — see [LICENSE.md](LICENSE.md).
