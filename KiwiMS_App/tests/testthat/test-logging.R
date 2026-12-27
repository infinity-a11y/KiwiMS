# Unit tests for the log files (app/logic/logging.R, app/view/log_view.R).
# Everything runs on temporary folders, never on the real log folder.

box::use(
  app/logic/logging[format_log, log_tail, prune_logs, read_tail, tail_lines],
)

# log_session(): a session folder below `root`, last written to `days` ago
log_session <- function(root, id, days, bytes = 10) {
  written <- Sys.time() - days * 86400
  day <- format(written, "%Y-%m-%d")
  dir <- file.path(root, day, paste0("KiwiMS_", day, "_id", id))
  dir.create(dir, recursive = TRUE)
  logs <- file.path(dir, c(
    paste0(basename(dir), ".log"),
    "console.log",
    "deconvolution_101500_workers.log"
  ))
  for (log in logs) {
    writeBin(raw(bytes), log)
    Sys.setFileTime(log, written)
  }
  dir
}

test_that("logs of sessions older than the limit are deleted", {
  root <- withr::local_tempdir()
  old <- log_session(root, "1111", days = 100)
  recent <- log_session(root, "2222", days = 10)
  expect_identical(prune_logs(root, current = "none", keep_days = 90), 1L)
  expect_false(dir.exists(old))
  # The date folder goes with its last session
  expect_false(dir.exists(dirname(old)))
  expect_length(list.files(recent), 3)
})

test_that("the oldest logs go until the rest is within the size limit", {
  root <- withr::local_tempdir()
  sessions <- vapply(
    1:4,
    function(i) log_session(root, 1000 + i, days = 5 * i, bytes = 1024^2 / 3),
    character(1)
  )
  # About 1 MB each
  prune_logs(root, current = "none", keep_days = 90, keep_mb = 2.5)
  expect_identical(dir.exists(sessions), c(TRUE, TRUE, FALSE, FALSE))
})

test_that("the running session and one just written to are kept", {
  root <- withr::local_tempdir()
  running <- log_session(root, "1111", days = 100)
  other <- log_session(root, "2222", days = 0.1)
  expect_identical(prune_logs(root, current = running, keep_days = 90, keep_mb = 0), 0L)
  expect_true(all(dir.exists(c(running, other))))
})

test_that("only files KiwiMS names in its log folder are deleted", {
  root <- withr::local_tempdir()
  old <- log_session(root, "1111", days = 100)
  day <- dirname(old)
  legacy <- file.path(day, "KiwiMS_2026-01-01_id4321.log")
  keep <- c(
    file.path(old, "my notes.txt"),
    file.path(day, "export.log"),
    file.path(root, "KiwiMS_2026-01-01_id4321.log")
  )
  other <- file.path(root, "results", "KiwiMS_2026-01-01_id1234")
  dir.create(other, recursive = TRUE)
  keep <- c(keep, file.path(other, "console.log"))
  file.create(legacy, keep)
  Sys.setFileTime(c(legacy, keep), Sys.time() - 100 * 86400)

  prune_logs(root, current = "none", keep_days = 90)
  expect_true(all(file.exists(keep)))
  expect_false(file.exists(legacy))
  expect_identical(list.files(old), "my notes.txt")
})

test_that("a log folder that does not exist is nothing to prune", {
  expect_identical(prune_logs(file.path(withr::local_tempdir(), "none")), 0L)
})

test_that("the end of a log is read without the rest", {
  path <- withr::local_tempfile()
  writeLines(sprintf("line %06d", 1:200000), path)
  tail <- read_tail(path, 1000)
  expect_false(tail$whole)
  expect_lt(length(tail$lines), 100)
  expect_identical(tail$lines[length(tail$lines)], "line 200000")
  # The line cut at the start is left out
  expect_true(all(grepl("^line \\d{6}$", tail$lines)))

  last <- tail_lines(path, 5000)
  expect_true(last$more)
  expect_identical(last$lines, sprintf("line %06d", 195001:200000))
  expect_identical(log_tail(path, 2), "line 199999\nline 200000")
})

test_that("a short log is read whole, and an unreadable one is told apart", {
  path <- withr::local_tempfile()
  writeLines(c("a \u00b5", "", "b"), path, useBytes = TRUE)
  expect_identical(tail_lines(path, 5), list(lines = c("a \u00b5", "", "b"), more = FALSE))
  expect_identical(tail_lines(path, 3)$more, FALSE)
  expect_identical(tail_lines(path, 2)$more, TRUE)
  file.create(path)
  expect_length(tail_lines(path, 5)$lines, 0)
  expect_null(tail_lines(file.path(withr::local_tempdir(), "none"), 5))
  expect_identical(log_tail(withr::local_tempdir()), "(not readable)")
  expect_identical(log_tail(NULL), "(not readable)")
})

test_that("text from opened files cannot add markup to the Logs tab", {
  payload <- "<img src=x onerror=alert('x')>"
  for (line in c("[INFO] %s", "[WARN] %s", "Warning: %s", "[ERROR] %s", "%s",
                 "NOTE: Elapsed Time: %s", "Log Path: %s")) {
    html <- format_log(sprintf(line, payload))
    expect_no_match(html, "<img", fixed = TRUE)
    expect_match(html, "&lt;img", fixed = TRUE)
  }
})

test_that("a warning is shown once, its first letter capitalized", {
  expect_match(format_log("[WARN] log moved"), ">[WARNING] Log moved<", fixed = TRUE)
  expect_match(format_log("Warning: log moved"), ">[WARNING] Log moved<", fixed = TRUE)
})

test_that("the Logs tab shows a log's last lines and loads more on demand", {
  box::use(app/view/log_view)
  view <- environment(log_view$server)
  path <- withr::local_tempfile()
  writeLines(sprintf("line %05d", 1:3000), path)
  entry <- list(path = path, kind = "text", value = "console", extra = NA_character_)

  html <- as.character(view$log_panel_body(entry, 500, "logs-load_more"))
  expect_match(html, "line 02501")
  expect_no_match(html, "line 02500")
  expect_match(html, "Load more")
  html <- as.character(view$log_panel_body(entry, 3000, "logs-load_more"))
  expect_match(html, "line 00001")
  expect_no_match(html, "Load more")
})

test_that("Load more on the Logs tab adds lines to the log it was clicked in", {
  box::use(app/view/log_view, app/logic/logging[get_session_dir])
  # The session folder of the test process: in the real log folder unless the
  # tests were started with LOCALAPPDATA elsewhere, so nothing is written
  allowed <- NULL
  buttons <- list(
    refresh = shiny::reactive(NULL),
    copy = shiny::reactive(NULL),
    show_file = shiny::reactive(NULL),
    allow = function(written) allowed <<- written
  )
  shiny::testServer(
    log_view$server,
    args = list(active_tab_reactive = shiny::reactive("Logs"), log_buttons = buttons),
    {
      session$flushReact()
      # The test process writes no console log to copy or open
      session$setInputs(log_file = "console")
      expect_false(allowed)
      expect_equal(lines_shown("console"), 500)
      session$setInputs(load_more = "console")
      expect_equal(lines_shown("console"), 1000)
      expect_equal(lines_shown("session"), 500)
      session$setInputs(load_more = "../else")
      expect_null(shown[["../else"]])
    }
  )
})
