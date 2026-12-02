# tests/testthat/helper-web_scraper.R
# Fakes for external calls made by web_scraper():
#   1. polite::bow() / robotstxt::paths_allowed() (robots.txt guard)
#   2. base::system2() (headless Chrome --dump-dom output)
#   3. base::Sys.sleep() (no real waiting in tests)

default_scraped_table_html <- function() {
  paste0(
    "<html><body>",
    '<table id="f13">',
    "<thead><tr><th>Date</th><th>Open</th><th>High</th><th>Low</th><th>Close</th><th>Volume</th><th>Open Interest</th></tr></thead>",
    "<tbody>",
    "<tr><td>2024-01-02</td><td>99</td><td>102</td><td>98</td><td>100</td><td>1,200</td><td>500</td></tr>",
    "<tr><td>2024-01-03</td><td>100</td><td>104</td><td>99</td><td>101</td><td>1,500</td><td>520</td></tr>",
    "</tbody>",
    "</table>",
    "</body></html>"
  )
}

mock_scraper_guards <- function(allowed = TRUE, .env = parent.frame()) {
  testthat::local_mocked_bindings(
    bow = function(url, user_agent, force, delay) {
      list(url = url, user_agent = user_agent)
    },
    .package = "polite",
    .env = .env
  )
  testthat::local_mocked_bindings(
    paths_allowed = function(paths, domain, bot, user_agent) allowed,
    .package = "robotstxt",
    .env = .env
  )
  # no real waiting in tests
  testthat::local_mocked_bindings(
    Sys.sleep = function(time) invisible(NULL),
    .package = "base",
    .env = .env
  )
  # a test must never inherit (or leave behind) the "Stooq blocked" flag
  withr::local_options(
    forexdatasets.stooq_blocked = NULL,
    .local_envir = .env
  )
  invisible(NULL)
}

fake_chrome_cli <- function(
  html_lines = default_scraped_table_html(),
  fails = FALSE,
  .env = parent.frame()
) {
  state <- new.env(parent = emptyenv())
  state$calls <- list()
  state$count <- 0L

  testthat::local_mocked_bindings(
    system2 = function(command, args = character(), ...) {
      state$count <- state$count + 1L
      state$calls[[state$count]] <- list(command = command, args = args)
      if (fails) {
        stop("Headless Chrome failed")
      }
      html_lines
    },
    .package = "base",
    .env = .env
  )

  state
}
