# ForexDatasets: Financial Data Ingestion, Transformation, and Storage Pipeline

`forexdatasets` is a robust, production-grade R pipeline designed to fetch, transform, clean, and store multi-frequency financial market data (Foreign Exchange, Commodities, Indices, Metals, and Futures) into high-performance Apache Parquet formats. Operating as the foundational "pantry" of a quantitative trading system, the package ensures rigorous type safety, UTC alignment, deduplication, and schema validation across local disk partitions and live web sources.

---

## Architecture Overview

The pipeline follows a structured, modular ETL (Extract, Transform, Load) design pattern divided into independent functional stages:

```
[Configuration & Metadata] ──> [Extraction (Local / Web Scraper)] ──> [Transformation & Aggregation] ──> [Storage (Parquet / Pantry)]
```

1. **Configuration (`01_config.R`)**: Validates environment parameters, directory structures, asset definitions, and mapping formats upfront to prevent downstream pipeline crashes. It constructs a centralized ticker metadata matrix.
2. **Extraction (`02_extract.R`)**: Handles multi-source data acquisition. Hourly records are loaded locally, while daily records dynamically route between local partitions or the web scraper (headless Google Chrome from the command line, with `polite` for `robots.txt`) depending on the designated data source.
3. **Data Transformation & Update (`03_dataupadate.R`)**: Performs strict UTC date conversion, deduplication, anti-joins against existing parquet histories, and time-series aggregation (generating 4-hour, weekly, monthly, and quarterly candles).
4. **CFTC COT Pipeline (`04_cot_report.R`)**: Automates the downloading, unpacking, standardizing, and caching of Commitments of Traders (COT) report archives from the CFTC.
5. **Persistence & Access (`05_save_and-get.R` / `06_save_and_get.R`)**: Implements atomic write patterns (`.tmp` swap to prevent file corruption) using Apache Arrow Parquet files, alongside retrieval functions (`get_dataset` and `get_cot_dataset`) featuring advanced filtering options.

---

## Data Extraction Strategy: Hybrid Local & Web Scraping

Data ingestion combines high-frequency local files with dynamic web extraction. A critical consideration in this pipeline is the handling of **Stooq** data sources.

### The Stooq Challenge & Manual Workflow
* **The Restriction**: Stooq (`https://stooq.com/`) enforces strict security policies, rate limits, and anti-scraping mechanisms (including blocking automated script access or enforcing CAPTCHAs on rapid programmatic queries). Attempts to write direct automated scraping loops for bulk historical files typically result in IP blocks or connection drops.
* **The Solution**: Bulk point-in-time snapshots and daily datasets from Stooq (`https://stooq.com/db/h/`) are **manually downloaded** and placed into the local directory base (`config$paths$local_base`). 
* **Pipeline Integration**: Once populated locally, the extraction modules (`extract_local_daily`) seamlessly parse, validate, and convert these manual downloads into clean, standardized structures, bypassing live network restrictions while retaining access to deep historical series.
* **Web Scraper for Stooq Futures Tables**: For the futures series that cannot be downloaded in bulk, `web_scraper()` reads the daily history table straight from the Stooq page. It checks `robots.txt` with `polite`, runs headless Google Chrome from the command line so the page's JavaScript can finish, and parses the table with `rvest`. Details are in the next section.

### Web Scraper Details (Headless Chrome via the Command Line)

**How one ticker is scraped**

1. Skip at once if Stooq has already blocked the current R session (see *Daily hits limit* below).
2. Wait `delay_between_requests` seconds (with a little randomness), then check `robots.txt` with `polite`.
3. Run Google Chrome with `system2()` (`--headless=new --dump-dom`) using a temporary profile folder named after the R process ID, so separate processes never share a profile. The folder is deleted afterwards.
4. Parse the table (CSS selector from `config$web$stooq$table_id`) with `rvest`.
5. Save the table to a CSV in the local data folder and return it. A failed scrape returns `NULL` and logs the reason.

**The data is kept raw.** The table is saved exactly as Stooq shows it. Dates stay text (for example `30 Nov 2026`), and `Volume` and `Open Interest` can contain commas (for example `12,589`), so they are text for some tickers. Later steps convert the types.

**Config keys used** (under `web:` in `config.yml`)

| Key | Purpose |
|---|---|
| `chrome_path` | Full path to the Chrome program (for example `/usr/bin/google-chrome-stable`) |
| `chrome_cache_dir` | Parent folder for the temporary Chrome profile |
| `timeout` | Seconds Chrome is given to load the page. The hard stop for a frozen Chrome is three times this value |
| `delay_between_requests` | Seconds to wait before each ticker |
| `user_agent` | User agent used for `robots.txt` and sent by Chrome (first value is used) |
| `stooq$base_url`, `stooq$table_id` | Site address and the CSS selector of the price table |

**Daily hits limit.** Stooq allows only a limited number of page loads per day. When the limit is reached, the page still loads but the data table is hidden and the page says *"Exceeded the daily site hits limit"*. `web_scraper()` detects this message, sets the option `forexdatasets.stooq_blocked`, and skips the remaining tickers in that R session. Wait until the next day and try again. To stay within the limit:

* Run the scraping step one ticker at a time (no parallel workers). The delay and the block flag only work inside one R process.
* Run the pipeline on a schedule (for example weekly) instead of repeatedly.
* Test with one ticker, or with a saved copy of the page, not with the whole set.
* In a `{targets}` pipeline, turn a failed scrape into an error (`stop()`) so only the failed branches are retried on the next run.

**Why not `chromote`?** An earlier version used the `chromote` package. It needs the `websocket` package, which failed to compile on current Arch Linux because of the newer OpenSSL. Running Chrome directly needs no extra R packages and is easier to rebuild and to test.

---

## Key Modules & Core Functions

### 1. Configuration & Metadata (`01_config.R`)
* `load_config(config_path)`: Reads the YAML configuration file and runs strict validation checks across top-level sections (`paths`, `web`, `asset_classes`, `directory_map`, `data_format`, `transformation`, `analysis`, `database`, `pipeline`).
* `ticker_metadata(config)`: Expands asset classes, frequencies, and source mappings into an exhaustive, unique ticker-level configuration table.

### 2. Extraction Engine (`02_extract.R`)
* `extract_hourly_data(ticker_row, source_paths, config)`: Reads raw hourly feeds, applies column mappings, forces UTC timestamps, and filters columns.
* `extract_daily_data(ticker_row, sources, config)`: Intelligent router directing execution to `extract_local_daily()` or `web_scraper()` based on the asset's defined `data_source`.
* `web_scraper(...)`: Reads a Stooq futures history table with headless Google Chrome (command line), checks `robots.txt` first, saves the raw table to CSV, and returns `NULL` on any failure or when the Stooq daily hits limit is reached.

### 3. Update & Timeframe Aggregation (`03_dataupadate.R`)
* `update_h1_data(...)` / `update_daily_data(...)`: Preloads existing parquet partitions, performs global anti-joins to isolate fresh records, cleans duplicates, and merges data while protecting time-series continuity.
* `aggregate_hourly_to_4hour(...)`: Summarizes hourly ticks into aligned 4-hour OHLC candles.
* `aggregate_daily_to_weekly(...)`, `aggregate_daily_to_monthly(...)`, `aggregate_daily_to_quarterly(...)`: Compresses daily records into weekly, monthly, and quarterly candles with weekend-adjustment logic for period-start boundaries.

### 4. CFTC Commitments of Traders (`04_cot_report.R`)
* `cot_pipeline(config)`: Downloads annual ZIP archives of Legacy, Disaggregated, and Traders in Financial Futures reports from the CFTC website.
* `clean_cot_dataset(...)`: Sanitizes raw column headers, strips unwanted prefixes, and standardizes market exchange nomenclature across legacy formats.

### 5. Storage & Serving Layer (`05_save_and-get.R` / `06_save_and_get.R`)
* `save_dataset(dt, config)` / `save_cot_dataset(cot_list, config)`: Implements atomic file writing by outputting data to temporary `.tmp` files before renaming them into place, guaranteeing resilience against system crashes or partial writes.
* `get_dataset(...)`: Serves OHLCV price data back out of the parquet pantry with flexible filtering options (`ticker`, `asset_class`, `from`, `to`, `columns`).
* `get_cot_dataset(...)`: Serves saved Commitments of Traders (COT) parquet reports back out of the pantry, supporting single or multiple report keys (`report_key`), inclusive date range bounds (`from`, `to`), and column selection (`columns`).

---

## Installation & Requirements

### Prerequisites
* R (version 4.0 or higher recommended)
* Google Chrome or Chromium installed, with its full path set in `config$web$chrome_path` (needed only for the web scraper)
* Required R Packages:
  * `data.table` (High-performance data manipulation)
  * `arrow` (Parquet file reading and writing)
  * `yaml` (Configuration parsing)
  * `fs` (File system operations)
  * `logger` (Logging and diagnostics)
  * `polite` & `robotstxt` (Polite web interaction)
  * `rvest` (HTML parsing)
  * `lubridate` (Date-time manipulation)
  * `tidyselect` (Column selection helpers)

### Special Installation Note (`polite`)
The `polite` package has been archived on CRAN and cannot be installed directly via `install.packages("polite")`. Install it directly from GitHub using `renv`:

```r
renv::install("dmi3kno/polite")
```

### Quick Start Example

```r
library(forexdatasets)

# 1. Load and validate pipeline configuration
config <- load_config("path/to/config.yml")

# 2. Build metadata mapping
meta <- ticker_metadata(config)

# 3. Extract and update daily data for a specific asset row
sample_row <- meta[ticker == "EURUSD" & frequency == "daily"][1]
raw_data <- extract_daily_data(sample_row, sample_row$source_path, config)
updated_data <- update_daily_data(raw_data, config)

# 4. Save processed data to the Parquet pantry
save_dataset(updated_data, config)

# 5. Retrieve price data back from the pantry with date filtering
eurusd_history <- get_dataset(
  timeframe = "daily",
  ticker = "EURUSD",
  asset_class = "Currency_Pairs",
  from = "2023-01-01",
  to = "2026-01-01",
  config = config
)

head(eurusd_history)

# 6. Retrieve saved CFTC COT reports from the pantry
cot_legacy <- get_cot_dataset(
  report_key = "legacy",
  from = "2024-01-01",
  config = config
)

head(cot_legacy)
```

---

## Error Handling & Logging Best Practices

* **Fail-Fast Configuration**: Configuration errors are caught immediately upon startup via `load_config()`, preventing long-running batch jobs from failing halfway through execution due to typos or missing paths.
* **Comprehensive Audit Trails**: The `logger` package logs debug info, execution warnings, and success metrics at every phase of data ingestion and transformation.
* **Safe Caching**: COT reports and Stooq archives utilize year-stamped `.rds` caching and local file registries to minimize redundant network calls while ensuring historical integrity.