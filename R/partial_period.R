# drop_partial_first_period -----------------------------------------------

# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# DROP THE FIRST CANDLE OF A TICKER WHEN IT HOLDS ONLY PART OF ITS PERIOD
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>

#' Drop each ticker's first aggregated candle when it is only partly filled
#'
#' A ticker's history can start in the middle of a week, month or quarter, but
#' the aggregated candle for that period is stamped like a whole one. This
#' function keeps the first candle only when the ticker's first daily bar falls
#' on the first business day of the period. A business day is a weekday that is
#' not one of the holidays listed in the config (for example "01-01" and
#' "12-25"). In every other case the first candle is dropped.
#'
#' The rule leans to the safe side: a period that was complete but began on a
#' holiday that is not in the list is dropped. A partial period is never kept.
#'
#' @param agg A `data.table` of aggregated candles with `asset_class`,
#'   `ticker` and `date_time` columns.
#' @param daily_data The cleaned daily `data.table` the candles were built from,
#'   with `asset_class`, `ticker` and `date_time`.
#' @param unit One of `"week"`, `"month"` or `"quarter"`. Weeks start on Monday.
#' @param config A validated configuration list with
#'   `transformation$first_period$holidays`, a list of `"MM-DD"` text values.
#'
#' @return `agg` without the dropped candles, in the same row and column order.
#'
#' @importFrom data.table is.data.table
#' @importFrom lubridate floor_date wday
#' @importFrom logger log_info
#' @export

drop_partial_first_period <- function(agg, daily_data, unit, config) {
  # ============================================================================
  # STEP 0: INPUT VALIDATION
  # ============================================================================
  if (!is.data.table(agg) || !is.data.table(daily_data)) {
    stop("agg and daily_data must both be data.tables")
  }
  if (
    !is.character(unit) ||
      length(unit) != 1 ||
      !unit %in% c("week", "month", "quarter")
  ) {
    stop("unit must be one of: week, month, quarter")
  }
  for (nm in c("asset_class", "ticker", "date_time")) {
    if (!nm %in% names(agg) || !nm %in% names(daily_data)) {
      stop("agg and daily_data must both have the column: ", nm)
    }
  }

  section <- config$transformation$first_period
  if (is.null(section) || is.null(section$holidays)) {
    stop("config missing required key: 'transformation$first_period$holidays'")
  }
  holidays <- as.character(unlist(section$holidays))
  if (length(holidays) > 0 && !all(grepl("^\\d{2}-\\d{2}$", holidays))) {
    stop("first_period$holidays must be a list of \"MM-DD\" text values")
  }

  if (nrow(agg) == 0L) {
    return(agg)
  }

  # ============================================================================
  # STEP 1: FIRST DAILY DATE AND FIRST BUSINESS DAY OF ITS PERIOD
  # ============================================================================
  first_days <- daily_data[,
    .(first_day = as.Date(min(date_time), tz = "UTC")),
    by = .(asset_class, ticker)
  ]

  period_start <- if (unit == "week") {
    floor_date(first_days$first_day, "week", week_start = 1)
  } else {
    floor_date(first_days$first_day, unit)
  }

  # First weekday on or after the period start that is not a listed holiday
  first_business_day <- as.Date(rep(NA_real_, length(period_start)))
  for (k in 0:7) {
    candidate <- period_start + k
    usable <- !wday(candidate) %in% c(1L, 7L) &
      !format(candidate, "%m-%d") %in% holidays &
      is.na(first_business_day)
    first_business_day[usable] <- candidate[usable]
  }

  first_days[, complete := first_day <= first_business_day]

  # ============================================================================
  # STEP 2: DROP THE FIRST CANDLE OF EVERY TICKER WITH A PARTIAL FIRST PERIOD
  # ============================================================================
  first_bars <- agg[,
    .(date_time = min(date_time)),
    by = .(asset_class, ticker)
  ]
  to_drop <- first_bars[
    first_days[complete == FALSE, .(asset_class, ticker)],
    on = .(asset_class, ticker),
    nomatch = NULL
  ]

  out <- agg[!to_drop, on = .(asset_class, ticker, date_time)]

  log_info(
    "Dropped a partial first {unit} candle for {n_drop} of {n_all} tickers",
    unit = unit,
    n_drop = nrow(to_drop),
    n_all = nrow(first_days)
  )

  out
}
