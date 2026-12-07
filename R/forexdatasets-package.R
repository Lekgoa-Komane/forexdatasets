#' forexengine: Fetch, Store and Serve Forex Price Data
#'
#' The "pantry" of the trading system. It fetches raw price data, stores it as
#' parquet files (one file per ticker, one folder per timeframe), and serves it
#' to the other packages.
#'
#' @keywords internal
#' @importFrom data.table data.table setorder setorderv setkeyv setcolorder
#' @importFrom data.table setattr setnames rbindlist uniqueN first last
#' @importFrom data.table fifelse fcase fcoalesce fread fwrite setDT copy CJ set
#' @importFrom logger log_debug log_info log_warn log_error
"_PACKAGE"

# Column names used inside data.table expressions. This only stops
# R CMD check from printing notes about "no visible binding".
utils::globalVariables(c(
  ".",
  ":=",
  ".BY",
  ".N",
  ".SD",
  ".row_in_ticker",
  "asset_class",
  "ticker",
  "timeframe",
  "date_time",
  "path",
  "first",
  "last",
  "file_path",
  "..critical_cols",
  "..required_cols",
  "body_ratio",
  "body_return",
  "calculated_pip_val",
  "complete",
  "cut_n",
  "daily_return",
  "data_source",
  "extract_flag",
  "file_ext",
  "fill_val",
  "first_day",
  "frequency",
  "h1_return",
  "high",
  "i.calculated_pip_val",
  "i.last_close",
  "i.subdir",
  "i.cut_n",
  "investing_ticker",
  "is_flat",
  "last_close",
  "low",
  "mnt_date",
  "open_interest",
  "pip_conv",
  "qrt_date",
  "quart_time",
  "real_after",
  "source_path",
  "subdir",
  "time",
  "type",
  "volatility",
  "volume",
  "Source_Year"
))
