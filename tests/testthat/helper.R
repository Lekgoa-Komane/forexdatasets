# tests/testthat/helper.R

make_valid_config <- function() {
  local_base <- tempfile("local_base")
  forexdataset_base <- tempfile("forexdatasets")
  forexengine_base <- tempfile("forexengine")
  db_dir <- file.path(forexengine_base, "Databases")

  dir.create(local_base, recursive = TRUE)
  dir.create(forexdataset_base, recursive = TRUE)
  dir.create(forexengine_base, recursive = TRUE)
  dir.create(db_dir, recursive = TRUE)

  list(
    default = list(
      project_name = "Data ETL Pipeline",
      environment = "dev"
    ),
    paths = list(
      local_base = local_base,
      forexengine = list(
        output_base = forexengine_base,
        table_names = c("registry", "bos_choch", "reversal_watch"),
        db_dir = db_dir
      ),
      forexdataset = list(output_base = forexdataset_base),
      frequency_folders = list(
        h1 = "h1",
        daily = "daily",
        h4 = "h4",
        weekly = "weekly",
        monthly = "monthly",
        quarterly = "quarterly"
      ),
      file_suffixes = list(
        h1 = "h1",
        daily = "d",
        h4 = "h4",
        weekly = "w",
        monthly = "m",
        quarterly = "q"
      ),
      subfolder = "csv"
    ),
    web = list(
      chrome_path = "/usr/bin/google-chrome-stable",
      chrome_cache_dir = "~/.cache/stooq-chrome",
      stooq = list(
        base_url = "https://stooq.com",
        polite_path = "/q/d/?s=",
        url_pattern = "https://stooq.com/q/d/?s={ticker}",
        table_id = "#f13",
        x_path = "//table"
      ),
      cftc = list(
        url = "https://www.cftc.gov/files/dea/history/"
      ),
      user_agent = c("Googlebot", "Bingbot"),
      delay_between_requests = 2,
      timeout = 30,
      poll_interval = 0.5
    ),
    asset_classes = list(
      names = c("Currency_Pairs", "Commodity_Futures"),
      Currency_Pairs = list(
        source = "local",
        frequencies = c("daily", "hourly"),
        tickers = c("audcad", "eurusd", "gbpjpy"),
        other_tickers = c("gbpjpy")
      ),
      Commodity_Futures = list(
        source = c("local", "stooq"),
        frequencies = "daily",
        tickers = c("gc.f", "si.f")
      )
    ),
    directory_map = list(
      Currency_Pairs = list(
        daily = list(major = "major", other = "other"),
        hourly = list(major = "major", other = "other")
      ),
      Commodity_Futures = list(
        daily = list(stooq = "Scraped/Commodity_Futures")
      )
    ),
    data_format = list(
      local_hourly = c("date", "time", "open", "high", "low", "close"),
      local_daily = c("date", "time", "open", "high", "low", "close"),
      stooq_daily = c(
        "Date",
        "Open",
        "High",
        "Low",
        "Close",
        "Volume",
        "Open Interest"
      ),
      file_extension = ".csv",
      fut_extension = "_d.csv",
      date_format = "%Y%m%d",
      date_time_format = "%Y%m%d%H%M%S",
      column_mapping = list(
        hourly = list(
          date = "date",
          time = "time",
          open = "open",
          high = "high",
          low = "low",
          close = "close"
        ),
        daily = list(
          date = "date",
          time = "time",
          open = "open",
          high = "high",
          low = "low",
          close = "close"
        ),
        stooq = list(
          Date = "date_time",
          Open = "open",
          High = "high",
          Low = "low",
          Close = "close",
          Volume = "volume",
          `Open Interest` = "open_interest"
        )
      )
    ),
    cot_report = list(
      report_names = list(
        fut_disagg = "fut_disagg_txt",
        fut_fin = "fut_fin_txt",
        legacy = "deacot"
      ),
      output_folder = "cot",
      cache_dir = "cot_cache",
      cot_regex = "CFTC|conc|concentration|FutOnly|old|other|YYMMDD",
      start_year = 2000,
      start_year_overrides = list(
        fut_disagg = 2010,
        fut_fin = 2010
      )
    ),
    transformation = list(
      missing_value_fill = 0,
      pip_factor = list(
        regex_pattern = "jpy|_i|xau|xag|xpd|xpt|dx.f|cb.f|gc.f|pa.f|pl.f|si.f|\\.b$",
        value_for_match = 0.001,
        default_value = 0.00001
      ),
      aggregation = list(
        h1_to_h4 = "4 hours",
        h1_to_daily = "day",
        daily_to_weekly = "week",
        daily_to_monthly = "month",
        daily_to_quarterly = "quarter"
      ),
      flat_history = list(
        asset_classes = c("Currency_Pairs"),
        min_flat_run = 3L,
        min_bars_after = 250L
      ),
      first_period = list(
        holidays = c("01-01", "12-25")
      )
    )
  )
}
