# drop_flat_history -------------------------------------------------------

# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# DROP THE FLAT-BAR HISTORY AT THE START OF THE DATA
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>

#' Drop the flat-bar history at the start of each ticker
#'
#' Some tickers start with a close-only history, where open, high, low and
#' close are all equal. For each ticker in the asset classes named in the
#' config, this function finds the LAST stretch of `min_flat_run` or more flat
#' bars in a row and drops every bar up to and including it. Isolated flat
#' bars (shorter than `min_flat_run`) are left alone. Tickers with no such
#' stretch are returned unchanged, and so are tickers in other asset classes.
#'
#' A safety guard stops the function if fewer than `min_bars_after` real
#' (non-flat) bars follow the last flat stretch. This protects the whole
#' history when a feed stalls and the newest bars arrive flat. Nothing is cut
#' in that case.
#'
#' @param dt A `data.table` with columns `date_time` (POSIXct), `open`,
#'   `high`, `low`, `close`, `ticker` and `asset_class`.
#' @param config A validated configuration list from `load_config()` with
#'   `transformation$flat_history` holding `asset_classes`, `min_flat_run` and
#'   `min_bars_after`.
#'
#' @return A `data.table` sorted by `asset_class`, `ticker` and `date_time`,
#'   with the same columns as `dt`. The input is not changed.
#'
#' @importFrom data.table copy setorderv fcoalesce
#' @importFrom logger log_info
#' @export
#'
#' @examples
#' \dontrun{
#' config <- load_config()
#' clean_daily <- drop_flat_history(daily_data, config)
#' }

drop_flat_history <- function(dt, config) {
  # ============================================================================
  # STEP 0: INPUT VALIDATION
  # ============================================================================
  if (!is.data.table(dt)) {
    stop("dt must be a data.table")
  }

  required_cols <- c(
    "date_time",
    "open",
    "high",
    "low",
    "close",
    "ticker",
    "asset_class"
  )
  missing_cols <- setdiff(required_cols, names(dt))
  if (length(missing_cols) > 0) {
    stop(
      "dt missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  settings <- config$transformation$flat_history
  if (is.null(settings)) {
    stop("config missing required section: 'transformation$flat_history'")
  }

  missing_keys <- setdiff(
    c("asset_classes", "min_flat_run", "min_bars_after"),
    names(settings)
  )
  if (length(missing_keys) > 0) {
    stop(
      "config transformation$flat_history missing keys: ",
      paste(missing_keys, collapse = ", ")
    )
  }

  asset_classes <- unlist(settings$asset_classes)
  min_flat_run <- settings$min_flat_run
  min_bars_after <- settings$min_bars_after

  if (!is.character(asset_classes) || length(asset_classes) == 0) {
    stop("flat_history$asset_classes must be a non-empty list of names")
  }
  if (
    !is.numeric(min_flat_run) || length(min_flat_run) != 1 || min_flat_run < 2
  ) {
    stop("flat_history$min_flat_run must be a single number of 2 or more")
  }
  if (
    !is.numeric(min_bars_after) ||
      length(min_bars_after) != 1 ||
      min_bars_after < 0
  ) {
    stop("flat_history$min_bars_after must be a single number of 0 or more")
  }

  if (nrow(dt) == 0) {
    return(dt)
  }

  # ============================================================================
  # STEP 1: LABEL FLAT BARS (work on a copy, the input is never changed)
  # ============================================================================
  dt <- copy(dt)
  setorderv(dt, c("asset_class", "ticker", "date_time"))

  # A missing price is NOT a flat bar, so it is kept
  dt[, is_flat := fcoalesce(open == high & high == low & low == close, FALSE)]

  # ============================================================================
  # STEP 2: FIND THE LAST LONG FLAT STRETCH OF EACH TICKER
  # ============================================================================
  cuts <- dt[
    asset_class %in% asset_classes,
    {
      r <- rle(is_flat)
      ends <- cumsum(r$lengths)
      long <- which(r$values & r$lengths >= min_flat_run)

      if (length(long) == 0L) {
        .(
          cut_n = 0L,
          real_after = NA_integer_,
          first_kept = as.POSIXct(NA, tz = "UTC")
        )
      } else {
        e <- ends[max(long)]
        .(
          cut_n = e,
          real_after = sum(!is_flat[-seq_len(e)]),
          first_kept = if (e < .N) date_time[e + 1L] else as.POSIXct(NA)
        )
      }
    },
    by = .(asset_class, ticker)
  ]

  # ============================================================================
  # STEP 3: SAFETY GUARD (never cut when the flat stretch is at the end)
  # ============================================================================
  too_close <- cuts[cut_n > 0L & real_after < min_bars_after]
  if (nrow(too_close) > 0L) {
    stop(
      "Flat stretch too close to the end of the data, nothing was cut. ",
      "Check: ",
      paste0(
        too_close$ticker,
        " (",
        too_close$real_after,
        " real bars after the last flat stretch)",
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  # ============================================================================
  # STEP 4: DROP THE BARS UP TO AND INCLUDING THE LAST FLAT STRETCH
  # ============================================================================
  dt[, .row_in_ticker := seq_len(.N), by = .(asset_class, ticker)]
  dt[cuts, cut_n := i.cut_n, on = .(asset_class, ticker)]
  dt[is.na(cut_n), cut_n := 0L]

  dropped <- cuts[cut_n > 0L]
  dt <- dt[.row_in_ticker > cut_n]
  dt[, c("is_flat", ".row_in_ticker", "cut_n") := NULL]

  if (nrow(dropped) > 0L) {
    log_info(
      "Dropped flat-bar history for {n_tickers} tickers: {details}",
      n_tickers = nrow(dropped),
      details = paste0(
        dropped$ticker,
        " (",
        dropped$cut_n,
        " bars, starts ",
        format(dropped$first_kept, "%Y-%m-%d"),
        ")",
        collapse = "; "
      )
    )
  } else {
    log_info("No flat-bar history to drop")
  }

  dt[]
}
