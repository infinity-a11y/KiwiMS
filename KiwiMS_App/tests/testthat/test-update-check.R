# Unit tests for the update check at startup (app/logic/update_check.R).
# No test reaches GitHub: the requests go to a server of the test's own.

box::use(
  app/logic/update_check[fetch_remote_version, parse_remote_version, update_state],
)

test_that("only a version that was read and differs is an update", {
  expect_identical(update_state("0.8.2", "0.8.2")$label, "Version")
  expect_identical(update_state("0.8.2", "0.9.0")$message, "Update available")
  expect_identical(update_state("0.8.2-1", "0.8.2-2")$message, "Update available")
  expect_identical(update_state("0.9.0", "0.10.0")$message, "Update available")
  # Ahead of the published release: no downgrade offered
  expect_identical(update_state("0.8.2-1", "0.8.1")$label, "Version")
  # Offline (KIWI-172): nothing known, and no blank version offered
  unknown <- update_state("0.8.2", NULL)
  expect_identical(unknown$label, "Version")
  expect_no_match(unknown$message, "Update available")
  expect_no_match(unknown$hint, "<strong>", fixed = TRUE)
})

test_that("a version is taken from version.txt only", {
  expect_identical(
    parse_remote_version("version=0.8.2-1\r\nrelease_date=2026-12-15\r\n"),
    "0.8.2-1"
  )
  expect_null(parse_remote_version(""))
  expect_null(parse_remote_version("version=\n"))
  expect_null(parse_remote_version("<html><body>Please log in</body></html>"))
  expect_null(parse_remote_version("version=<b>1.0</b>"))
})

# lookup(): What fetch_remote_version() hands over, and how long it held R up
lookup <- function(url, timeout = 5) {
  result <- "nothing yet"
  held <- system.time(
    fetch_remote_version(function(v) result <<- v, url = url, timeout = timeout)
  )[["elapsed"]]
  limit <- Sys.time() + 10
  while (identical(result, "nothing yet") && Sys.time() < limit) {
    later::run_now(0.1)
  }
  list(result = result, held = held)
}

test_that("the lookup does not hold the app up, and failing gives no version", {
  app <- list(call = function(req) {
    switch(
      req$PATH_INFO,
      "/version.txt" = list(status = 200L, headers = list(), body = "version=9.9.9\n"),
      # Accepted, never answered within the timeout
      "/slow" = promises::promise(function(resolve, reject) {
        later::later(
          function() resolve(list(status = 200L, headers = list(), body = "version=9.9.9")),
          3
        )
      }),
      list(status = 404L, headers = list(), body = "version=9.9.9")
    )
  })
  port <- httpuv::randomPort()
  server <- httpuv::startServer("127.0.0.1", port, app)
  withr::defer(server$stop())
  base <- paste0("http://127.0.0.1:", port)

  expect_identical(lookup(paste0(base, "/version.txt"))$result, "9.9.9")
  suppressMessages({
    expect_null(lookup(paste0(base, "/missing"))$result)
    slow <- lookup(paste0(base, "/slow"), timeout = 1)
    expect_null(slow$result)
    expect_lt(slow$held, 0.5)
    # No such host
    expect_null(lookup("http://kiwims.invalid/")$result)
  })
})
