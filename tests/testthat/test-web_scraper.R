# tests/testthat/test-web_scraper.R
# web_scraper(), fully isolated: no Chrome, no network, no real robots.txt.
# Uses mock_scraper_guards() and fake_chromote() from helper-web_scraper.R.
#
# The two settings set below (scrape_timeout, poll_interval) keep these tests
# fast. They only take effect once web_scraper() reads them (see the small code
# change suggested with this file). Without the change the tests still pass,
# but the "table never appears" test waits the full 15 seconds.

library(data.table)

scraper_config <- function(folder = "stooq") {
  config <- make_valid_config()
  config$web$scrape_timeout <- 0.3
  config$web$poll_interval <- 0.01
  if (!is.null(folder)) {
    dir.create(
      file.path(
        config$paths$local_base,
        config$directory_map$Commodity_Futures$daily[[folder]]
      ),
      recursive = TRUE,
      showWarnings = FALSE
    )
  }
  config
}

run_scraper <- function(config, data_source = "stooq", ticker = "gc.f") {
  web_scraper(
    ticker = ticker,
    asset_class = "Commodity_Futures",
    data_source = data_source,
    url_path = "https://example.com/data",
    config = config
  )
}

test_that("web_scraper returns scraped data, saves CSV, and passes URL to Chrome", {
  config <- scraper_config()
  mock_scraper_guards(allowed = TRUE)
  state <- fake_chrome_cli()

  result <- run_scraper(config)

  expect_s3_class(result, "data.table")
  expect_equal(nrow(result), 2)
  expect_true(all(
    c("Date", "Close", "ticker", "asset_class") %in% names(result)
  ))
  expect_equal(state$count, 1L)
  expect_true(any(grepl(
    "https://example.com/data",
    unlist(state$calls[[1]]$args),
    fixed = TRUE
  )))

  saved <- file.path(
    config$paths$local_base,
    config$directory_map$Commodity_Futures$daily[["stooq"]],
    "gc.f_d.csv"
  )
  expect_true(file.exists(saved))
  expect_equal(nrow(data.table::fread(saved)), 2)
})

test_that("web_scraper does not invoke Chrome when robots.txt disallows access", {
  config <- scraper_config()
  mock_scraper_guards(allowed = FALSE)
  state <- fake_chrome_cli()

  result <- run_scraper(config)

  expect_null(result)
  expect_equal(state$count, 0L)
})

test_that("web_scraper returns NULL when headless Chrome returns empty output", {
  config <- scraper_config()
  mock_scraper_guards(allowed = TRUE)
  state <- fake_chrome_cli(html_lines = character(0))

  result <- run_scraper(config)

  expect_null(result)
  expect_equal(state$count, 1L)
})

test_that("web_scraper returns NULL when target table element is missing", {
  config <- scraper_config()
  mock_scraper_guards(allowed = TRUE)
  fake_chrome_cli(
    html_lines = "<html><body><div id='other'></div></body></html>"
  )

  result <- run_scraper(config)

  expect_null(result)
})

test_that("web_scraper returns NULL for a table with zero rows", {
  config <- scraper_config()
  mock_scraper_guards(allowed = TRUE)
  empty_table <- paste0(
    "<html><body><table id='f13'>",
    "<thead><tr><th>Date</th><th>Close</th></tr></thead>",
    "<tbody></tbody></table></body></html>"
  )
  fake_chrome_cli(html_lines = empty_table)

  result <- run_scraper(config)

  expect_null(result)
})

test_that("web_scraper returns NULL when saving the CSV fails", {
  config <- scraper_config()
  mock_scraper_guards(allowed = TRUE)
  fake_chrome_cli()
  testthat::local_mocked_bindings(
    fwrite = function(...) stop("Disk full"),
    .package = "data.table"
  )

  result <- run_scraper(config)

  expect_null(result)
})

test_that("web_scraper returns NULL when Chrome execution fails", {
  config <- scraper_config()
  mock_scraper_guards(allowed = TRUE)
  fake_chrome_cli(fails = TRUE)

  result <- run_scraper(config)

  expect_null(result)
})
