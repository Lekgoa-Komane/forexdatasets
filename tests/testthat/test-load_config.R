# tests/testthat/test-load_config.R

write_temp_config <- function(cfg) {
  path <- tempfile(fileext = ".yml")
  yaml::write_yaml(cfg, path)
  path
}

test_that("load_config returns valid list from YAML file", {
  config <- make_valid_config()
  config_file <- write_temp_config(config)

  result <- load_config(config_file)

  expect_type(result, "list")
  expect_true(all(
    c(
      "default",
      "paths",
      "web",
      "asset_classes",
      "directory_map",
      "data_format",
      "cot_report",
      "transformation"
    ) %in%
      names(result)
  ))
})

test_that("load_config errors when file does not exist", {
  expect_error(
    load_config(tempfile(fileext = ".yml")),
    regexp = "Configuration file not found"
  )
})

test_that("load_config errors when YAML is syntactically invalid", {
  invalid_file <- tempfile(fileext = ".yml")
  writeLines("key: [unclosed", invalid_file)

  expect_error(
    load_config(invalid_file),
    regexp = "Failed to parse configuration"
  )
})

test_that("load_config errors when required top-level key is missing", {
  config <- make_valid_config()
  config$web <- NULL
  config_file <- write_temp_config(config)

  expect_error(
    load_config(config_file),
    regexp = "Configuration missing critical sections"
  )
})

test_that("load_config validates default section fields", {
  cfg_bad_env <- make_valid_config()
  cfg_bad_env$default$environment <- "staging"
  expect_error(
    load_config(write_temp_config(cfg_bad_env)),
    regexp = "default\\$environment must be one of"
  )

  cfg_missing_proj <- make_valid_config()
  cfg_missing_proj$default$project_name <- NULL
  expect_error(
    load_config(write_temp_config(cfg_missing_proj)),
    regexp = "default section missing required keys"
  )
})

test_that("load_config errors when required paths keys are missing", {
  config <- make_valid_config()
  config$paths$local_base <- NULL
  config_file <- write_temp_config(config)

  expect_error(
    load_config(config_file),
    regexp = "paths section missing required keys"
  )
})

test_that("load_config errors when local base directory does not exist on disk", {
  config <- make_valid_config()
  config$paths$local_base <- tempfile("non_existent_dir")
  config_file <- write_temp_config(config)

  expect_error(
    load_config(config_file),
    regexp = "Local base directory does not exist"
  )
})

test_that("load_config errors when required web keys are missing", {
  config <- make_valid_config()
  config$web$stooq <- NULL
  config_file <- write_temp_config(config)

  expect_error(
    load_config(config_file),
    regexp = "web section missing required keys"
  )
})

test_that("load_config errors when web URL pattern is missing {ticker} placeholder", {
  config <- make_valid_config()
  config$web$stooq$url_pattern <- "https://stooq.com/q/d/?s="
  config_file <- write_temp_config(config)

  expect_error(
    load_config(config_file),
    regexp = "Invalid web URL pattern: missing \\{ticker\\} placeholder"
  )
})

test_that("load_config errors when required data_format keys are missing", {
  config <- make_valid_config()
  config$data_format$file_extension <- NULL
  config_file <- write_temp_config(config)

  expect_error(
    load_config(config_file),
    regexp = "data_format section missing required keys"
  )
})

test_that("load_config errors when required column mappings are missing", {
  config <- make_valid_config()
  config$data_format$column_mapping$stooq <- NULL
  config_file <- write_temp_config(config)

  expect_error(
    load_config(config_file),
    regexp = "column_mapping section missing required keys"
  )
})

test_that("load_config errors when asset_classes is missing 'names' key", {
  config <- make_valid_config()
  config$asset_classes$names <- NULL
  config_file <- write_temp_config(config)

  expect_error(
    load_config(config_file),
    regexp = "asset_classes must include a 'names' list"
  )
})

test_that("load_config errors when an asset class in names is not defined", {
  config <- make_valid_config()
  config$asset_classes$names <- c(
    config$asset_classes$names,
    "NonExistentAsset"
  )
  config_file <- write_temp_config(config)

  expect_error(
    load_config(config_file),
    regexp = "is listed in names but not defined in asset_classes"
  )
})

test_that("load_config errors when an asset class is missing required keys", {
  config <- make_valid_config()
  config$asset_classes$Currency_Pairs$tickers <- NULL
  config_file <- write_temp_config(config)

  expect_error(
    load_config(config_file),
    regexp = "missing required keys"
  )
})

test_that("load_config errors when an asset class specifies an unknown source", {
  config <- make_valid_config()
  config$asset_classes$Commodity_Futures$source <- "unknown_source"
  config_file <- write_temp_config(config)

  expect_error(
    load_config(config_file),
    regexp = "source contains unknown value"
  )
})

test_that("load_config validates cot_report output_folder and overrides", {
  cfg_no_out <- make_valid_config()
  cfg_no_out$cot_report$output_folder <- NULL
  expect_error(
    load_config(write_temp_config(cfg_no_out)),
    regexp = "cot_report section missing required keys"
  )

  cfg_bad_override <- make_valid_config()
  cfg_bad_override$cot_report$start_year_overrides <- list(
    unknown_report = 2020L
  )
  expect_error(
    load_config(write_temp_config(cfg_bad_override)),
    regexp = "cot_report.start_year_overrides has unknown keys"
  )
})

test_that("load_config errors when transformation is missing a new section", {
  cfg_no_flat <- make_valid_config()
  cfg_no_flat$transformation$flat_history <- NULL
  expect_error(
    load_config(write_temp_config(cfg_no_flat)),
    regexp = "transformation section missing required keys: flat_history"
  )

  cfg_no_period <- make_valid_config()
  cfg_no_period$transformation$first_period <- NULL
  expect_error(
    load_config(write_temp_config(cfg_no_period)),
    regexp = "transformation section missing required keys: first_period"
  )
})

test_that("load_config returns the flat_history and first_period settings", {
  result <- load_config(write_temp_config(make_valid_config()))

  expect_equal(
    unlist(result$transformation$flat_history$asset_classes),
    "Currency_Pairs"
  )
  expect_equal(result$transformation$flat_history$min_flat_run, 3)
  expect_equal(result$transformation$flat_history$min_bars_after, 250)
  expect_equal(
    unlist(result$transformation$first_period$holidays),
    c("01-01", "12-25")
  )
})

test_that("load_config validates transformation flat_history keys and classes", {
  cfg_missing_key <- make_valid_config()
  cfg_missing_key$transformation$flat_history$min_bars_after <- NULL
  expect_error(
    load_config(write_temp_config(cfg_missing_key)),
    regexp = "transformation\\$flat_history section missing required keys: min_bars_after"
  )

  cfg_empty <- make_valid_config()
  cfg_empty$transformation$flat_history$asset_classes <- list()
  expect_error(
    load_config(write_temp_config(cfg_empty)),
    regexp = "flat_history\\$asset_classes must not be empty"
  )

  cfg_unknown <- make_valid_config()
  cfg_unknown$transformation$flat_history$asset_classes <- c(
    "Currency_Pairs",
    "Crypto"
  )
  expect_error(
    load_config(write_temp_config(cfg_unknown)),
    regexp = "flat_history\\$asset_classes has unknown classes: Crypto"
  )
})

test_that("load_config validates flat_history min_flat_run and min_bars_after", {
  for (bad in list(1L, 2.5, "3", NA_integer_)) {
    cfg <- make_valid_config()
    cfg$transformation$flat_history$min_flat_run <- bad
    expect_error(
      load_config(write_temp_config(cfg)),
      regexp = "min_flat_run must be a whole number >= 2"
    )
  }

  for (bad in list(-1L, 10.5, "250")) {
    cfg <- make_valid_config()
    cfg$transformation$flat_history$min_bars_after <- bad
    expect_error(
      load_config(write_temp_config(cfg)),
      regexp = "min_bars_after must be a whole number >= 0"
    )
  }

  cfg_zero <- make_valid_config()
  cfg_zero$transformation$flat_history$min_bars_after <- 0L
  expect_no_error(load_config(write_temp_config(cfg_zero)))
})

test_that("load_config validates first_period holidays", {
  cfg_missing <- make_valid_config()
  cfg_missing$transformation$first_period <- list()
  expect_error(
    load_config(write_temp_config(cfg_missing)),
    regexp = "transformation\\$first_period section missing required keys: holidays"
  )

  cfg_null <- make_valid_config()
  cfg_null$transformation$first_period <- list(holidays = NULL)
  expect_error(
    load_config(write_temp_config(cfg_null)),
    regexp = "holidays must be a list \\(use \\[\\] for none\\)"
  )

  for (bad in list("1-1", "02-30", "13-01", "Jan 1", "2024-01-01")) {
    cfg <- make_valid_config()
    cfg$transformation$first_period$holidays <- c("01-01", bad)
    expect_error(
      load_config(write_temp_config(cfg)),
      regexp = "holidays has invalid MM-DD values"
    )
  }
})

test_that("load_config accepts an empty holiday list and a leap day", {
  cfg_none <- make_valid_config()
  cfg_none$transformation$first_period$holidays <- list()
  expect_no_error(load_config(write_temp_config(cfg_none)))

  cfg_leap <- make_valid_config()
  cfg_leap$transformation$first_period$holidays <- c("02-29")
  expect_no_error(load_config(write_temp_config(cfg_leap)))
})
