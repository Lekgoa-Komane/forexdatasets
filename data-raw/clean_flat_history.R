# =============================================================================
# ONE-TIME CLEAN: drop the flat-bar history from the SAVED daily files
# =============================================================================
# Put this script in `data-raw/` inside the data package. It is NOT part of the
# package (not exported, not loaded) and NOT part of the targets pipeline.
#
# WHY: update_daily_data() only ADDS new rows, it never rewrites old ones. So
# the flat-bar history that is already saved stays on the shelf, even though
# extract_local_daily() now drops it from new extractions.
#
# WHAT IT DOES (daily files of the asset classes named in
# config$transformation$flat_history$asset_classes, nothing else):
#   1. Reads the saved daily files with get_dataset().
#   2. Works out the cut with drop_flat_history(), the same rule as extraction.
#   3. Real run only: copies every file that changes into a backup folder,
#      writes the cleaned file with save_dataset() (the normal packer), then
#      reads it back and checks it.
#
# Files that do not change are never touched. Futures, h1 and every other
# timeframe are never touched. Weekly, monthly and quarterly files are not
# cleaned here: they are replaced when the pipeline rebuilds them from the
# clean daily data.
#
# HOW TO USE:
#
#   devtools::load_all()
#   config <- load_config()
#
#   # 1. Dry run: reads everything, writes nothing, shows the report
#   report <- clean_flat_history_daily(config)
#
#   # 2. The real clean (makes a backup first)
#   report <- clean_flat_history_daily(config, dry_run = FALSE)
#
#   # 3. Look at the report. Every changed row should say ok = TRUE.
#   # 4. Rebuild weekly, monthly and quarterly (run the pipeline).
#
# Running it again is safe: it finds nothing to drop and writes nothing.
# =============================================================================

clean_flat_history_daily <- function(
  config,
  dry_run = TRUE,
  backup_dir = NULL
) {
  tf <- "daily"
  settings <- config$transformation$flat_history
  if (is.null(settings)) {
    stop(
      "Config is missing `transformation$flat_history`.",
      call. = FALSE
    )
  }
  asset_classes <- unlist(settings$asset_classes)

  # ---- 1. Read the saved daily files ----------------------------------------
  logger::log_info(paste0(
    "Reading saved daily files for: ",
    paste(asset_classes, collapse = ", ")
  ))
  before <- get_dataset(tf, asset_class = asset_classes, config = config)

  # ---- 2. Work out the cut (stops with a clear message if the guard trips) --
  after <- drop_flat_history(before, config)

  n_before <- before[,
    .(rows_before = .N, first_before = min(date_time)),
    by = .(asset_class, ticker)
  ]
  n_after <- after[,
    .(rows_after = .N, first_after = min(date_time)),
    by = .(asset_class, ticker)
  ]
  report <- merge(n_before, n_after, by = c("asset_class", "ticker"))
  report[, dropped := rows_before - rows_after]
  report[, changed := dropped > 0L]
  data.table::setorder(report, -changed, asset_class, ticker)

  changed <- report[changed == TRUE]
  logger::log_info(paste0(
    nrow(changed),
    " of ",
    nrow(report),
    " file(s) would change."
  ))

  # ---- 3. Dry run stops here ------------------------------------------------
  if (dry_run) {
    logger::log_info("DRY RUN: nothing was written.")
    print(report)
    return(invisible(report))
  }

  if (nrow(changed) == 0L) {
    logger::log_info("Nothing to clean. Nothing was written.")
    report[, ok := TRUE]
    return(invisible(report))
  }

  # ---- 4. Back up every file that will change -------------------------------
  if (is.null(backup_dir)) {
    backup_dir <- file.path(
      config$paths$forexdataset$output_base,
      "Backups",
      paste0("daily_before_flat_clean_", format(Sys.Date(), "%Y%m%d"))
    )
  }
  if (dir.exists(backup_dir) && length(list.files(backup_dir)) > 0L) {
    stop(
      "The backup folder already has files in it:\n",
      backup_dir,
      "\nNothing was changed. Move or rename that folder, or pass a new ",
      "`backup_dir`.",
      call. = FALSE
    )
  }

  sources <- build_data_path(config, tf, changed$asset_class, changed$ticker)
  targets <- file.path(
    backup_dir,
    changed$asset_class,
    basename(sources)
  )
  for (d in unique(dirname(targets))) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }

  copied <- file.copy(sources, targets, overwrite = FALSE)
  same_size <- file.size(sources) == file.size(targets)
  if (!all(copied) || !isTRUE(all(same_size))) {
    stop(
      "The backup copy failed for some files. Nothing was changed.",
      call. = FALSE
    )
  }
  logger::log_info(paste0(
    "Backed up ",
    nrow(changed),
    " file(s) to: ",
    backup_dir
  ))

  # ---- 5. Write the cleaned files with the normal packer --------------------
  keep <- after[
    changed,
    on = .(asset_class, ticker),
    nomatch = NULL
  ][, c(names(after)), with = FALSE]
  save_dataset(keep, config)

  # ---- 6. Read them back and check ------------------------------------------
  back <- get_dataset(
    tf,
    ticker = changed$ticker,
    asset_class = unique(changed$asset_class),
    config = config
  )
  back <- back[changed, on = .(asset_class, ticker), nomatch = NULL][,
    c(names(back)),
    with = FALSE
  ]
  on_shelf <- back[,
    .(shelf_rows = .N, shelf_first = min(date_time)),
    by = .(asset_class, ticker)
  ]
  check <- merge(
    changed[, .(asset_class, ticker, rows_after, first_after)],
    on_shelf,
    by = c("asset_class", "ticker")
  )

  # Cleaning the cleaned table again must drop nothing
  again <- drop_flat_history(back, config)
  check[, nothing_left_to_drop := nrow(again) == nrow(back)]

  check[,
    ok := rows_after == shelf_rows &
      first_after == shelf_first &
      nothing_left_to_drop
  ]

  report <- merge(
    report,
    check[, .(asset_class, ticker, ok)],
    by = c("asset_class", "ticker"),
    all.x = TRUE
  )
  report[is.na(ok), ok := TRUE] # unchanged files are untouched
  data.table::setorder(report, -changed, asset_class, ticker)

  n_bad <- sum(!report$ok)
  if (n_bad == 0L) {
    logger::log_info(paste0(
      "CHECK PASSED: all ",
      nrow(changed),
      " cleaned file(s) match. Backup: ",
      backup_dir
    ))
  } else {
    logger::log_error(paste0(
      "CHECK FAILED: ",
      n_bad,
      " file(s) do not match. Restore them from: ",
      backup_dir
    ))
  }

  print(report)
  invisible(report)
}
