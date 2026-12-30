# Unit tests for the deconvolution run scaffolding.  These never start a
# deconvolution, so they run everywhere in a few seconds.

box::use(
  app/logic/deconvolution_functions[
    analysis_name_problem,
    free_analysis_name,
    cleanup_wal,
    decon_clear_previous,
    decon_exit_failed,
    decon_log_reader,
    db_with_retry,
    decon_failed_samples,
    decon_failure_detail,
    decon_is_complete,
    decon_mark_unprocessed,
    decon_param,
    decon_poll_status,
    decon_progress_count,
    decon_samples_with_state,
    decon_threads,
    deconvolute,
    bin_spectrum,
    color_by_uniscore,
    decon_param_rows,
    downsample_spectrum,
    generate_decon_rslt,
    plate_heatmap,
    process_plot_data,
    plate_highlight,
    plate_layout,
    plate_format,
    plate_sample_at,
    parse_wells,
    read_decon_metrics,
    read_decon_peak_counts,
    sample_uniscore,
    spectrum_focus_range,
    spectrum_plot,
    summarise_decon_metrics,
    unmatched_trace_tag
  ],
  app/logic/deconvolution_ui[deconv_param_defaults, deconv_param_settings],
  app/logic/unidec_params[
    conf_values,
    run_conf,
    unidec_defaults,
    unidec_values
  ],
  app/logic/user_settings[read_user_settings],
)

# make_status_db(): Minimal run database with the tables the pipeline writes ----
make_status_db <- function(path, status = NULL) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (is.null(status)) {
    status <- data.frame(
      sample = character(0),
      state = character(0),
      reason = character(0),
      error_msg = character(0),
      timestamp = character(0),
      stringsAsFactors = FALSE
    )
  }
  DBI::dbWriteTable(con, "status", status)
  path
}

status_row <- function(
  sample,
  state,
  reason = NA_character_,
  error_msg = NA_character_
) {
  data.frame(
    sample = sample,
    state = state,
    reason = reason,
    error_msg = error_msg,
    timestamp = "2026-01-01 00:00:00",
    stringsAsFactors = FALSE
  )
}

test_that("unidecr gets every core of the machine but two", {
  expect_equal(decon_threads(), max(1L, as.integer(parallel::detectCores()) - 2L))

  # The variable of an earlier build changes nothing
  withr::local_envvar(KIWIMS_DECON_THREADS = "3")
  expect_equal(decon_threads(), max(1L, as.integer(parallel::detectCores()) - 2L))
})

test_that("unprocessed samples are marked failed without touching known rows", {
  db <- make_status_db(
    withr::local_tempfile(fileext = ".db"),
    rbind(
      status_row("a", "done"),
      status_row("b", "failed", "error")
    )
  )

  n <- decon_mark_unprocessed(db, c("a", "b", "c", "d"))
  expect_equal(n, 2L)

  status <- kiwims_db_query(db, "SELECT * FROM status ORDER BY sample")
  expect_equal(status$sample, c("a", "b", "c", "d"))
  expect_equal(status$state, c("done", "failed", "failed", "failed"))
  expect_equal(status$reason, c(NA, "error", "not_processed", "not_processed"))

  # Re-running must be a no-op rather than duplicating rows.
  expect_equal(decon_mark_unprocessed(db, c("a", "b", "c", "d")), 0L)
  expect_equal(nrow(kiwims_db_query(db, "SELECT * FROM status")), 4L)
})

test_that("marking unprocessed samples tolerates a missing or empty database", {
  expect_equal(decon_mark_unprocessed(tempfile(fileext = ".db"), "a"), 0L)

  db <- withr::local_tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbDisconnect(con)
  expect_equal(decon_mark_unprocessed(db, "a"), 0L)

  expect_equal(decon_mark_unprocessed(make_status_db(db), character(0)), 0L)
})

test_that("progress helpers report per-run counts and completion", {
  db <- make_status_db(
    withr::local_tempfile(fileext = ".db"),
    rbind(
      status_row("old_run", "done"),
      status_row("a", "done"),
      status_row("b", "failed", "error")
    )
  )

  expect_equal(decon_progress_count(db), 2L)
  expect_equal(decon_progress_count(db, c("a", "b")), 1L)
  expect_equal(decon_failed_samples(db), "b")
  expect_false(decon_is_complete(db))

  generate_decon_rslt(log = "log line", output = "output line", db_path = db)
  expect_true(decon_is_complete(db))
  expect_equal(kiwims_db_query(db, "SELECT line FROM session")$line, "log line")
})

test_that("decon_poll_status reads what the single helpers read, in one go", {
  db <- make_status_db(
    withr::local_tempfile(fileext = ".db"),
    rbind(
      status_row("old_run", "done"),
      status_row("a", "done"),
      status_row("b", "failed", "error")
    )
  )

  poll <- decon_poll_status(db, c("a", "b"))
  expect_equal(poll$done, decon_progress_count(db, c("a", "b")))
  expect_equal(poll$failed, decon_failed_samples(db))
  expect_false(poll$complete)
  expect_false(poll$engine_ready)
  expect_equal(decon_poll_status(db)$done, 2L)

  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(con, "CREATE TABLE engine_ready (at TEXT)")
  DBI::dbDisconnect(con)
  expect_true(decon_poll_status(db)$engine_ready)

  generate_decon_rslt(log = "log line", output = "output line", db_path = db)
  expect_true(decon_poll_status(db)$complete)
})

test_that("decon_poll_status tells an unreadable database from an empty one", {
  expect_null(decon_poll_status(file.path(tempdir(), "no_such_run.db"), "a"))

  # Locked by a writer: no reading, not "0 done"
  db <- make_status_db(
    withr::local_tempfile(fileext = ".db"),
    status_row("a", "done")
  )
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  withr::defer(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "BEGIN EXCLUSIVE")
  expect_null(decon_poll_status(db, "a"))
  DBI::dbExecute(con, "COMMIT")
  expect_equal(decon_poll_status(db, "a")$done, 1L)
})

test_that("decon_samples_with_state scopes to the requested samples and state", {
  db <- make_status_db(
    withr::local_tempfile(fileext = ".db"),
    rbind(
      status_row("old_run", "failed", "error"), # not in sample_bases: ignored
      status_row("a", "done"),
      status_row("b", "failed", "error"),
      status_row("c", "failed", "no_output_dir")
    )
  )

  expect_setequal(
    decon_samples_with_state(db, c("a", "b", "c"), "failed"),
    c("b", "c")
  )
  expect_equal(decon_samples_with_state(db, c("a", "b", "c"), "done"), "a")
  expect_equal(
    decon_samples_with_state(db, c("a", "b", "c"), "not_processed"),
    character(0)
  )
  expect_equal(decon_samples_with_state(db, character(0), "failed"), character(0))
  expect_equal(
    decon_samples_with_state(tempfile(fileext = ".db"), "a", "failed"),
    character(0)
  )
})

test_that("decon_failure_detail turns a failure code into a readable cause", {
  db <- make_status_db(
    withr::local_tempfile(fileext = ".db"),
    rbind(
      status_row("a", "done"),
      status_row("b", "failed", "no_output_dir"),
      status_row("c", "failed", "error", "boom: something broke\nsecond line"),
      status_row("d", "failed", "not_processed"),
      status_row("e", "failed", NA_character_),
      status_row("f", "failed", "path_too_long", "Working path is 287 characters, over Windows' 260-character limit: X")
    )
  )

  expect_null(decon_failure_detail(db, "a")) # not failed
  expect_null(decon_failure_detail(db, "does_not_exist"))

  no_output <- decon_failure_detail(db, "b")
  expect_match(no_output$cause, "no output")
  expect_null(no_output$detail)

  with_detail <- decon_failure_detail(db, "c")
  expect_match(with_detail$cause, "error")
  expect_equal(with_detail$detail, "boom: something broke\nsecond line")

  not_processed <- decon_failure_detail(db, "d")
  expect_match(not_processed$cause, "ended before it reached")

  # A NULL/NA reason must still produce something rather than erroring.
  unknown <- decon_failure_detail(db, "e")
  expect_true(nzchar(unknown$cause))

  path_too_long <- decon_failure_detail(db, "f")
  expect_match(path_too_long$cause, "260-character")
  expect_match(path_too_long$detail, "287 characters")
})

test_that("a long failure detail is capped rather than laid out in full", {
  db <- make_status_db(
    withr::local_tempfile(fileext = ".db"),
    status_row("a", "failed", "error", strrep("x", 5000))
  )
  info <- decon_failure_detail(db, "a")
  expect_lt(nchar(info$detail), 5000)
  expect_match(info$detail, "truncated")
})

test_that("a retried transaction re-runs its body instead of committing nothing", {
  db <- withr::local_tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  withr::defer(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE t (v INTEGER)")

  # Happy path: the body runs once and its writes are committed.
  runs <- 0L
  db_with_retry(con, {
    runs <- runs + 1L
    DBI::dbExecute(con, "INSERT INTO t(v) VALUES (1)")
  })
  expect_equal(runs, 1L)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM t")$n, 1L)

  # A lock error must send the whole transaction round again, body included.
  # A promise-based body would be evaluated only once, so the retry would
  # commit an empty transaction and drop the write.
  runs <- 0L
  db_with_retry(
    con,
    {
      runs <- runs + 1L
      if (runs == 1L) {
        stop("database is locked")
      }
      DBI::dbExecute(con, "INSERT INTO t(v) VALUES (2)")
    },
    max_wait_s = 30
  )
  expect_equal(runs, 2L)
  expect_equal(
    DBI::dbGetQuery(con, "SELECT v FROM t ORDER BY v")$v,
    c(1L, 2L)
  )

  # Anything that is not a lock/busy condition must surface immediately.
  expect_error(
    db_with_retry(con, stop("constraint violation"), max_wait_s = 1),
    "constraint violation"
  )
})

test_that("WAL cleanup leaves the database readable and the sidecars gone", {
  db <- withr::local_tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(con, "PRAGMA journal_mode=WAL")
  DBI::dbWriteTable(con, "peaks", data.frame(sample = "a", mass = 1))
  DBI::dbDisconnect(con)

  cleanup_wal(db)

  expect_false(file.exists(paste0(db, "-wal")))
  expect_false(file.exists(paste0(db, "-shm")))
  expect_equal(nrow(kiwims_db_query(db, "SELECT * FROM peaks")), 1L)
})

test_that("parse_wells normalises well IDs and drops anything off the plate", {
  pos <- parse_wells(c("A1", "a01", " B012 ", "P24", "Q1", "A25", "X", NA))
  expect_equal(pos$well_id[1:4], c("A1", "A1", "B12", "P24"))
  expect_equal(pos$row, c(1L, 1L, 2L, 16L, NA, NA, NA, NA))
  expect_equal(pos$col, c(1L, 1L, 12L, 24L, NA, NA, NA, NA))
})

test_that("plate_format picks 96 or 384 wells, never a size in between", {
  expect_equal(plate_format(c("A1", "A2"))$wells, 96L)
  expect_equal(plate_format("H12")$wells, 96L)
  expect_equal(plate_format(c("A1", "I1"))$wells, 384L)
  expect_equal(plate_format(c("A1", "A13"))$wells, 384L)
  # Off the plate does not count
  expect_equal(plate_format(c("A1", "Z99"))$wells, 96L)
  big <- plate_format("P24")
  expect_equal(big$rows, 1:16)
  expect_equal(big$cols, 1:24)
  small <- plate_format(character(0))
  expect_equal(small$rows, 1:8)
  expect_equal(small$cols, 1:12)
  # Without wells, the number of samples decides
  expect_equal(plate_format(n_samples = 96)$wells, 96L)
  expect_equal(plate_format(n_samples = 97)$wells, 384L)
})

test_that("plate_layout puts samples on their config wells, on the whole plate", {
  plate <- plate_layout(c("s1", "s2", "s3"), c("B2", "c03", "B4"))

  expect_true(plate$by_well)
  expect_equal(plate$tiles$well_id, c("B2", "C3", "B4"))
  expect_equal(plate$tiles$row, c(2L, 3L, 2L))
  expect_equal(plate$tiles$col, c(2L, 3L, 4L))
  # The whole 96-well plate, not just the wells in use
  expect_equal(plate$rows, 1:8)
  expect_equal(plate$cols, 1:12)

  # Any well beyond H12 makes it a 384-well plate
  for (wells in list(c("A1", "I1"), c("A1", "A13"))) {
    big <- plate_layout(c("s1", "s2"), wells)
    expect_true(big$by_well)
    expect_equal(big$rows, 1:16)
    expect_equal(big$cols, 1:24)
  }
})

test_that("plate_layout falls back to queue order without usable wells", {
  samples <- paste0("s", 1:14)
  for (wells in list(
    NULL,
    rep(NA_character_, 14),
    c(rep("A1", 13), "A2"), # duplicate wells
    c(paste0("A", 1:13), "Z9"), # a well off the plate
    c(paste0("A", 1:13), NA) # a sample without a well
  )) {
    plate <- plate_layout(samples, wells)
    expect_false(plate$by_well)
    # Left to right, then the next row, on a 96-well plate
    expect_equal(plate$tiles$row, c(rep(1L, 12), 2L, 2L))
    expect_equal(plate$tiles$col, c(1:12, 1:2))
    expect_equal(plate$tiles$well_id[13], "B1")
    expect_equal(plate$rows, 1:8)
    expect_equal(plate$cols, 1:12)
  }

  # A 384-well plate once the samples no longer fit 96 wells
  exactly_96 <- plate_layout(paste0("s", 1:96))
  expect_equal(exactly_96$cols, 1:12)
  big <- plate_layout(paste0("s", 1:97))
  expect_equal(big$rows, 1:16)
  expect_equal(big$cols, 1:24)
  expect_equal(big$tiles$well_id[25], "B1")

  # No samples yet still makes a (blank) plate
  empty <- plate_layout(character(0))
  expect_equal(nrow(empty$tiles), 0L)
  expect_equal(empty$rows, 1:8)
})

test_that("plate_sample_at and plate_highlight address tiles by position", {
  plate <- plate_layout(c("s1", "s2"), c("B2", "B3"))

  expect_equal(plate_sample_at(plate, 3, 2), "s2")
  expect_equal(plate_sample_at(plate, 3.2, 1.9), "s2")
  expect_length(plate_sample_at(plate, 4, 2), 0)
  expect_length(plate_sample_at(NULL, 3, 2), 0)

  frame <- plate_highlight(plate, "s2")
  expect_length(frame, 1)
  expect_equal(c(frame[[1]]$x0, frame[[1]]$x1), c(2.5, 3.5))
  expect_equal(c(frame[[1]]$y0, frame[[1]]$y1), c(1.5, 2.5))
  # Nothing to frame clears an earlier frame
  expect_equal(plate_highlight(plate, NULL), list())
  expect_equal(plate_highlight(plate, "__show_all__"), list())
})

test_that("plate_heatmap colours done tiles by peak count and crosses failures", {
  plate <- plate_layout(c("s1", "s2", "s3", "s4"), c("A1", "A2", "A3", "A4"))
  hm <- plate_heatmap(
    plate,
    peak_counts = data.frame(sample = c("s1", "s2"), n_peaks = c(3L, 0L)),
    failed = "s3"
  )
  built <- plotly::plotly_build(hm)
  traces <- built$x$data
  peaks <- traces[[2]]
  as_rows <- function(m) if (is.list(m)) do.call(rbind, m) else as.matrix(m)
  z <- as_rows(peaks$z)
  text <- as_rows(peaks$text)

  # The whole 96-well plate is drawn
  expect_equal(dim(z), c(8L, 12L))
  expect_equal(as.numeric(z[1, 1:2]), c(3, 0)) # done, 0 peaks still coloured
  expect_true(all(is.na(z[1, 3:4]))) # failed and pending stay uncoloured
  expect_match(text[1, 1], "Well: A1.*Sample: s1.*Peaks: 3")
  expect_match(text[1, 3], "Sample: s3.*Failed")
  expect_match(text[1, 4], "Sample: s4.*Pending")
  expect_match(text[8, 12], "Well: H12.*Empty")

  # One cross, on the failed tile
  crosses <- Filter(function(t) identical(t$type, "scatter"), traces)
  expect_length(crosses, 1)
  expect_equal(as.numeric(crosses[[1]]$x), 3)
  expect_equal(as.numeric(crosses[[1]]$y), 1)
  expect_match(crosses[[1]]$marker$symbol, "^x")
})

test_that("plate_heatmap draws a plate before anything is done", {
  plate <- plate_layout(c("s1", "s2"))
  for (counts in list(NULL, data.frame())) {
    built <- plotly::plotly_build(plate_heatmap(plate, peak_counts = counts))
    z <- unlist(built$x$data[[2]]$z)
    expect_true(all(is.na(z)))
    # No failures, no cross trace
    expect_false(any(vapply(
      built$x$data,
      function(t) identical(t$type, "scatter"),
      logical(1)
    )))
  }
})

test_that("read_decon_peak_counts counts peaks and reports 0 for none", {
  db <- withr::local_tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbWriteTable(
    con,
    "peaks",
    data.frame(
      sample = c("s1", "s1", "s1", "s2"),
      mass = c(1, 2, 3, 4),
      intensity = c(10, 20, 30, 40)
    )
  )
  DBI::dbDisconnect(con)

  counts <- read_decon_peak_counts(db, c("s2", "s1", "s3"))
  expect_equal(counts$sample, c("s2", "s1", "s3"))
  expect_equal(counts$n_peaks, c(1L, 3L, 0L))
  expect_equal(nrow(read_decon_peak_counts(db, character(0))), 0L)
})

test_that("read_decon_metrics labels the error table", {
  db <- withr::local_tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbWriteTable(
    con,
    "error",
    data.frame(
      sample = "s1",
      Key = c("error", "time", "iterations", "uniscore"),
      Value = c(123.4567891, 2.5, 100, 0.8765)
    )
  )
  DBI::dbDisconnect(con)

  metrics <- read_decon_metrics(db, "s1")
  expect_equal(
    metrics$Parameter,
    c(
      "Fitting Error",
      "Computation Time [s]",
      "Iteration Count",
      "UniScore (Quality)"
    )
  )
  expect_equal(metrics$Value[1], 123.456789)
  expect_equal(nrow(read_decon_metrics(db, "missing")), 0L)
})

test_that("decon_param_rows labels the run's settings like the start form", {
  params <- data.frame(
    startz = 1,
    endz = 100,
    minmz = 710,
    maxmz = 1100,
    masslb = 10000,
    massub = 60000,
    massbins = 0.5,
    peakthresh = 0.05,
    peakwindow = 40,
    peaknorm = 2,
    time_start = NA_real_,
    time_end = 1.5
  )
  rows <- decon_param_rows(params)
  value <- function(name) rows$Value[rows$Parameter == name]

  expect_equal(nrow(rows), 8L)
  expect_match(value("Charge State [z]"), "^1 . 100$")
  expect_match(value("Mass Range [Da]"), "^10000 . 60000$")
  expect_equal(value("Sample Rate [Da]"), "0.5")
  expect_equal(value("Peak Normalization"), "Normalization to Sum")
  expect_equal(value("Retention Time [min]"), "up to 1.5")

  params$time_end <- NA_real_
  expect_equal(
    decon_param_rows(params)$Value[4],
    "Whole run"
  )
  expect_equal(nrow(decon_param_rows(NULL)), 0L)

  # A run that imported a base configuration names its file; one without it
  # (and a run from before the setting existed) keeps the eight rows above.
  params$conf_file <- ""
  expect_equal(nrow(decon_param_rows(params)), 8L)
  params$conf_file <- "C:/Users/x/KiwiMS/settings/unidec_conf/native_conf.dat"
  named <- decon_param_rows(params)
  expect_equal(nrow(named), 9L)
  expect_equal(
    named$Value[named$Parameter == "Base Configuration"],
    "native_conf.dat"
  )

  # Further UniDec parameters are listed
  params$unidec <- "psfun 1\nmzsig 1.2"
  expect_equal(tail(decon_param_rows(params)$Value, 2), c("Lorentzian", "1.2"))

  # All of the advanced ones with their defaults, or none
  all <- decon_param_rows(params, advanced = "all")
  expect_equal(nrow(all), 9L + 26L)
  expect_equal(all$Value[all$Parameter == "Peak shape"], "Lorentzian")
  expect_equal(all$Value[all$Parameter == "Max. iterations"], "100")
  expect_equal(nrow(decon_param_rows(params, advanced = "none")), 9L)
  # Not recorded: the base configuration may have set them
  params$unidec <- NULL
  expect_equal(nrow(decon_param_rows(params, advanced = "all")), 9L)
})

test_that("spectrum_plot draws at display resolution: 1 Da, or 0.1 m/z raw", {
  points <- function(plot) {
    length(plotly::plotly_build(plot)$x$data[[1]]$x)
  }

  # Deconvoluted, sampled every 0.5 Da: one point per Da
  mass <- data.frame(mass = seq(1000, 1999.5, by = 0.5), intensity = 1)
  mass$intensity[701] <- 100
  deconv <- spectrum_plot(plot_data = list(mass = mass, highlight_peaks = NULL))
  expect_equal(points(deconv), 1000L)

  # Raw, read in 0.01 m/z bins: one point per 0.1 m/z, apex kept
  raw <- data.frame(mass = seq(500, 599.99, by = 0.01), intensity = 1)
  raw$intensity[5003] <- 100
  raw_plot <- spectrum_plot(plot_data = list(mass = raw), raw = TRUE)
  built <- plotly::plotly_build(raw_plot)$x$data[[1]]
  expect_equal(length(built$x), 1000L)
  expect_true(raw$mass[5003] %in% built$x)
})

test_that("spectrum_plot can build its peak markers hidden", {
  mass <- data.frame(mass = 1000 + 0:200, intensity = c(0:100, 99:0))
  plot_data <- list(mass = mass, highlight_peaks = mass[101, ])
  markers <- function(show) {
    built <- plotly::plotly_build(
      spectrum_plot(plot_data = plot_data, show_peak_symbols = show)
    )
    Filter(function(t) identical(t$mode, "markers"), built$x$data)
  }

  expect_length(markers(TRUE), 1)
  # Still built, so the figure on screen can show them again
  # With labels of their own, not the template of the line
  expect_null(markers(TRUE)[[1]]$hovertemplate)
  hidden <- markers(FALSE)
  expect_length(hidden, 1)
  expect_false(isTRUE(hidden[[1]]$visible))
})

test_that("summarise_decon_metrics gives mean and SD per statistic", {
  db <- withr::local_tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbWriteTable(
    con,
    "error",
    data.frame(
      sample = rep(c("s1", "s2", "s3"), each = 2),
      Key = rep(c("error", "time"), 3),
      Value = c(10, 1, 20, 1, 99, 5)
    )
  )
  DBI::dbDisconnect(con)

  summary <- summarise_decon_metrics(db, c("s1", "s2"))
  expect_equal(summary$Parameter, c("Fitting Error", "Computation Time [s]"))
  expect_equal(
    summary$Value,
    c("15.00 \u00b1 7.07", "1.00 \u00b1 0.00")
  )
  expect_equal(nrow(summarise_decon_metrics(db, character(0))), 0L)
  expect_equal(nrow(summarise_decon_metrics(db, "missing")), 0L)
})

test_that("bin_spectrum keeps the apex of every 1 Da bin", {
  df <- data.frame(
    mass = c(100.1, 100.4, 100.9, 101.2, 101.7, 102.5),
    intensity = c(1, 7, 3, 2, 9, 4)
  )
  binned <- bin_spectrum(df)
  expect_equal(binned$mass, c(100.4, 101.7, 102.5))
  expect_equal(binned$intensity, c(7, 9, 4))
  expect_identical(bin_spectrum(df[1, ]), df[1, ])
  expect_null(bin_spectrum(NULL))
})

test_that("downsample_spectrum caps the points and keeps every apex", {
  set.seed(1)
  df <- data.frame(mass = seq_len(10000), intensity = stats::runif(10000))
  df$intensity[c(1234, 8765)] <- c(50, 80)
  small <- downsample_spectrum(df, max_points = 500)
  expect_lte(nrow(small), 502)
  expect_true(all(c(1L, 1234L, 8765L, 10000L) %in% small$mass))
  expect_false(is.unsorted(small$mass))
  expect_identical(downsample_spectrum(df[1:10, ], max_points = 500), df[1:10, ])
})

test_that("bin_spectrum and downsample_spectrum keep every detected peak", {
  # A small peak (1002, 40 %) two Da from a tall one (1000, 100 %)
  df <- data.frame(mass = seq(900, 1100, by = 0.5), intensity = 1)
  df$intensity[df$mass == 1000] <- 100
  df$intensity[df$mass == 1002] <- 40
  peaks <- c(1000, 1002)

  # Squeezed to 20 points, the small apex shares a bucket with the tall one
  lost <- downsample_spectrum(df, max_points = 20)
  expect_false(1002 %in% lost$mass)
  kept <- downsample_spectrum(df, max_points = 20, peaks = peaks)
  expect_true(all(peaks %in% kept$mass))
  expect_equal(kept$intensity[kept$mass == 1002], 40)

  # In 5 Da bins they share a bin too
  expect_false(1002 %in% bin_spectrum(df, width = 5)$mass)
  binned <- bin_spectrum(df, width = 5, peaks = peaks)
  expect_true(all(peaks %in% binned$mass))
  expect_false(is.unsorted(binned$mass))
})

test_that("a peak's hover names every interpretation, the preferred one marked", {
  hit <- function(peak, cmp, mw, stoich, preferred) {
    data.frame(
      Protein = "P", `Mw Protein [Da]` = 1000, `Measured Mw Protein [Da]` = 1000,
      `Peak [Da]` = peak, Compound = cmp, `Compound Mw [Da]` = mw,
      `Binding Stoichiometry` = stoich, Preferred = preferred,
      check.names = FALSE
    )
  }
  sample <- list(
    mass = data.frame(mass = seq(900, 1400, by = 1), intensity = 1),
    peaks = data.frame(mass = c(1000, 1100, 1200), intensity = c(1, 1, 1)),
    hits = rbind(
      hit(1100, "A", 100, 1, TRUE),
      hit(1100, "A", 99, 1, FALSE),
      hit(1100, "B", 50, 2, FALSE),
      hit(1200, "A", 200, 1, TRUE)
    )
  )
  peaks <- process_plot_data(sample)$highlight_peaks
  label <- function(m) peaks$mass_stoich_label[peaks$mass == m]

  expect_equal(
    label(1100),
    "[100] x1 (preferred)\nAlternatives: [99] x1, [50] x2 (B)"
  )
  # One interpretation: no marking needed
  expect_equal(label(1200), "[200] x1")
})

# ---- Parameter defaults kept for the session (KIWI-108) ---------------------

test_that("every parameter input maps to a stored user setting", {
  expect_true(all(deconv_param_settings %in% names(read_user_settings())))
})

test_that("session values override the stored defaults, others fall back", {
  stored <- read_user_settings()
  entered <- list(startz = 7, time_start = NA)
  out <- deconv_param_defaults(entered)

  expect_equal(out$startz, 7)
  expect_true(is.na(out$time_start))
  # Untouched inputs still come from the settings
  expect_equal(out$massbins, stored$deconv_massbins)
  # Without session values the card starts from the settings alone
  expect_equal(deconv_param_defaults()$startz, stored$deconv_startz)
})

# ---- The settings of a run as unidecr parameters ----------------------------

# A run's settings; `...` replaces some
run_param <- function(..., lines = NULL, values = list()) {
  skip_if_not_installed("unidecr")
  dir <- withr::local_tempdir()
  form <- utils::modifyList(
    list(
      startz = 10, endz = 30, minmz = 700, maxmz = 1100, masslb = 20000,
      massub = 24000, massbins = 0.5, peakthresh = 0.03, peakwindow = 40,
      peaknorm = 2
    ),
    list(...)
  )
  form$conf_file <- run_conf(lines, unidec_values(conf_values(lines), values), dir)
  do.call(decon_param, form)
}

test_that("every setting of the form reaches unidecr", {
  p <- run_param()
  expect_equal(p@chargeRange, c(10L, 30L))
  expect_equal(p@mzRange, c(700, 1100))
  expect_equal(p@massRange, c(20000, 24000))
  expect_equal(p@massBinSize, 0.5)
  expect_equal(p@peakThreshold, 0.03)
  expect_equal(p@peakWindow, 40)
  expect_equal(p@peakNorm, 2L)
  expect_equal(run_param(minmz = "", maxmz = NA)@mzRange, c(NA_real_, NA_real_))
})

test_that("every further UniDec parameter reaches unidecr", {
  # A value other than the default for each that unidecr has
  values <- list(
    zzsig = 2, adductmass = 2, molig = 100, msig = 3, subtype = 1, subbuff = 10,
    smooth = 4, mzbins = 0.05, mzsig = 0.7, psfun = 1, numit = 50, psig = 5,
    beta = 6, nativezlb = -9, nativezub = 9, orbimode = 1, linflag = 0,
    intthresh = 0.1, reductionpercent = 7, datanorm = 0, accvol = 8,
    poolflag = 1, rawflag = 1, normthresh = 0
  )
  expect_setequal(
    c(names(values), "isotopemode", "peakshapeinflate"),
    names(unidec_defaults)
  )
  p <- run_param(values = values)
  slots <- list(
    zzSig = 2, adductMass = 2, mOlig = 100, mSig = 3, backgroundType = 1,
    backgroundWidth = 10, smoothWidth = 4, mzBinSize = 0.05, peakWidth = 0.7,
    peakShape = "lorentzian", iterations = 50, pSig = 5, beta = 6,
    nativeZRange = c(-9, 9), orbiMode = 1, linFlag = 0,
    intensityThreshold = 0.1, reductionPercent = 7, normalizeData = FALSE,
    detectorEffVa = 8, poolFlag = 1, rawFlag = 1, normThresh = 0
  )
  for (name in names(slots)) {
    expect_equal(methods::slot(p, name), slots[[name]], info = name)
  }
})

test_that("a setting unidecr does not have fails instead of being ignored", {
  expect_error(run_param(values = list(isotopemode = 1)), "not available")
  expect_error(run_param(values = list(peakshapeinflate = 2)), "not available")
})

test_that("an imported configuration counts where the form has no value", {
  p <- run_param(minmz = "", lines = c("minmz 650", "maxmz 900", "filterwidth 30"))
  expect_equal(p@mzRange, c(650, 1100))
  expect_equal(p@filterWidth, 30)
})

test_that("a run uses the m/z axis of the form", {
  axis <- function(...) {
    p <- run_param(...)
    c(p@linFlag, p@mzBinSize)
  }
  expect_equal(axis(), c(0, 0.02))
  # With other parameters changed too
  expect_equal(axis(values = list(psig = 5)), c(0, 0.02))
  expect_equal(axis(values = list(mzbins = 3)), c(2, 3))
  expect_equal(axis(values = list(linflag = 1, mzbins = 0.1)), c(1, 0.1))
  expect_equal(axis(values = list(mzsig = 0.1)), c(0, 0.02))
  # UniDec's own axis, chosen or from a configuration
  expect_equal(axis(values = list(linflag = 2, mzbins = 0)), c(2, 0))
  expect_equal(axis(lines = c("linflag 2", "mzbins 0")), c(2, 0))
  expect_equal(axis(lines = "zzsig 2"), c(0, 0.02))
})

# KIWI-152: a spectrum over 10 - 60 kDa with signal around 20 kDa only
wide_spectrum <- function() {
  mass <- data.frame(mass = 10000:60000)
  mass$intensity <- 0.5 + (mass$mass %% 7) / 100
  mass$intensity[mass$mass %in% 19990:20010] <- 100
  mass$intensity[mass$mass == 20500] <- 3
  list(mass = mass, highlight_peaks = mass[mass$mass %in% c(20000, 20500), ])
}

test_that("the focus range covers peaks and signal, not the baseline", {
  d <- wide_spectrum()
  # 5 % of the maximum finds 19990 - 20010, the peak list the one at 20500
  expect_equal(spectrum_focus_range(list(d)), c(19990 - 250, 20500 + 250))

  # Signal no peak was detected for counts too
  d$mass$intensity[d$mass$mass == 25000] <- 20
  expect_gt(spectrum_focus_range(list(d))[2], 25000)

  # One range for several spectra; none without a spectrum
  other <- d
  other$highlight_peaks$mass <- 40000
  expect_gt(spectrum_focus_range(list(d, NULL, other))[2], 40000)
  expect_null(spectrum_focus_range(list(NULL)))
  expect_null(spectrum_focus_range(list(list(mass = NULL))))
})

test_that("spectrum_plot opens on the focus range and carries both ranges", {
  d <- wide_spectrum()
  fit <- spectrum_plot(plot_data = d)$x
  full <- spectrum_plot(plot_data = d, fit_range = FALSE)$x
  focus <- spectrum_focus_range(list(d))

  expect_equal(unlist(fit$layout$xaxis$range), focus)
  expect_null(full$layout$xaxis$range)
  # The whole spectrum is there either way
  expect_equal(fit$data[[1]]$x, full$data[[1]]$x)
  expect_equal(fit$data[[1]]$type, "scattergl")

  # Switching gives the labels the place a new build would
  views <- fit$layout$meta$x_views
  expect_equal(views$fit$xaxis.range, focus)
  expect_true(views$full$xaxis.autorange)
  # (behind the bracket of the mass difference, which stays)
  moved <- setdiff(names(views$full), "xaxis.autorange")
  expect_length(moved, 4)
  for (key in moved) {
    part <- strsplit(key, "[].[]+")[[1]]
    item <- full$layout[[part[1]]][[as.integer(part[2]) + 1]]
    expect_equal(views$full[[key]], item[[part[3]]])
  }
})

test_that("downsampling leaves most points to the focus range", {
  d <- wide_spectrum()
  focus <- spectrum_focus_range(list(d))
  thin <- downsample_spectrum(d$mass, 400, peaks = 20500, focus = focus)
  inside <- thin$mass >= focus[1] & thin$mass <= focus[2]
  expect_lte(nrow(thin), 410)
  expect_gte(sum(inside), 280)
  expect_true(20500 %in% thin$mass)
  expect_false(is.unsorted(thin$mass))
  expect_equal(range(thin$mass), c(10000, 60000))
})

# Analysis name ----

test_that("only names Windows accepts as a file name are analysis names", {
  for (ok in c("run", "KiwiMS_2026-04-03_id1234", "a.b c+d (2)", "Console",
               "COM10", "M\u00fcller")) {
    expect_null(analysis_name_problem(ok), label = ok)
  }
  bad <- c(
    "", "  ", "sub\\run", "sub/run", "a:b", "a*b", "a?b", "a\"b", "a<b", "a>b",
    "a|b", "a\tb", "..", "run.", "run ", "CON", "nul", "NUL.x", "com1", "LPT9.a"
  )
  for (name in bad) {
    expect_type(analysis_name_problem(name), "character")
  }
  expect_type(analysis_name_problem(NULL), "character")
  expect_type(analysis_name_problem(NA_character_), "character")
})

test_that("a name in use is numbered on", {
  dir <- withr::local_tempdir()
  expect_equal(free_analysis_name("run", dir), "run")
  expect_equal(free_analysis_name("run", character()), "run")
  file.create(file.path(dir, c("run.db", "run_2.db")))
  expect_equal(free_analysis_name("run", dir), "run_3")
})

# End of the process ----

test_that("a run without the sentinel failed, whatever its exit status", {
  expect_false(decon_exit_failed(0L, TRUE))
  expect_true(decon_exit_failed(0L, FALSE))
  expect_true(decon_exit_failed(1L, FALSE))
  expect_true(decon_exit_failed(1L, TRUE))
  expect_false(decon_exit_failed(NA_integer_, TRUE))
  # Crashes of R: while closing, and in the middle of the run
  expect_false(decon_exit_failed(-1073741569L, TRUE))
  expect_true(decon_exit_failed(-1073741569L, FALSE))
  expect_true(decon_exit_failed(NULL, FALSE))
})

# Database handles ----

test_that("clearing the previous run touches the queued samples alone", {
  db <- make_status_db(
    withr::local_tempfile(fileext = ".db"),
    rbind(status_row("a", "done"), status_row("b", "done"))
  )
  generate_decon_rslt(log = "l", output = "o", db_path = db)
  decon_clear_previous(db, "a")
  expect_false(decon_is_complete(db))
  expect_equal(kiwims_db_query(db, "SELECT sample FROM status")$sample, "b")
  # No database yet: nothing to clear, and none is created
  missing <- withr::local_tempfile(fileext = ".db")
  expect_null(decon_clear_previous(missing, "a"))
  expect_false(file.exists(missing))
})

test_that("a locked database leaves no connection open", {
  skip_on_os(c("mac", "linux")) # an open file can be deleted there
  for (fn in list(function(db) decon_clear_previous(db, "a"), cleanup_wal)) {
    db <- make_status_db(
      withr::local_tempfile(fileext = ".db"),
      status_row("a", "done")
    )
    generate_decon_rslt(log = "l", output = "o", db_path = db)
    lock <- DBI::dbConnect(RSQLite::SQLite(), db)
    DBI::dbExecute(lock, "BEGIN EXCLUSIVE")
    try(suppressWarnings(fn(db)), silent = TRUE)
    DBI::dbExecute(lock, "ROLLBACK")
    DBI::dbDisconnect(lock)
    # Windows refuses to delete a file still open
    expect_equal(unlink(db), 0L)
    expect_false(file.exists(db))
  }
})

# Log of the running process ----

append_bytes <- function(path, bytes, mode = "ab") {
  con <- file(path, mode)
  on.exit(close(con))
  writeBin(if (is.character(bytes)) charToRaw(bytes) else bytes, con)
}

test_that("the log is read on from where the last poll ended", {
  log <- withr::local_tempfile()
  append_bytes(log, "one\r\ntwo", "wb")
  read <- decon_log_reader()
  first <- read(log)
  expect_equal(first$text, "one\ntwo") # unfinished last line included
  expect_true(first$changed)
  expect_false(read(log)$changed)
  expect_equal(read(log)$text, "one\ntwo")

  # The unfinished line is completed rather than repeated
  append_bytes(log, " more\r\nthree\n")
  expect_equal(read(log)$text, "one\ntwo more\nthree\n")

  # What was read is not read again: only the last bytes are compared, so a
  # change further back goes unseen
  append_bytes(log, strrep("x", 1000))
  read(log)
  bytes <- readBin(log, "raw", 1e5)
  bytes[1] <- charToRaw("O")
  append_bytes(log, bytes, "wb")
  append_bytes(log, "\nend\n")
  text <- read(log)$text
  expect_match(text, "^one\n")
  expect_match(text, "x\nend\n$")
})

test_that("a character split between two polls comes out whole", {
  log <- withr::local_tempfile()
  euro <- charToRaw(enc2utf8("\u20ac"))
  append_bytes(log, c(charToRaw("5 "), euro[1:2]), "wb")
  read <- decon_log_reader()
  expect_equal(read(log)$text, "5 ")
  append_bytes(log, c(euro[3], charToRaw("\n")))
  expect_equal(read(log)$text, "5 \u20ac\n")
  # Bytes that are no UTF-8 at all are shown, not an error
  append_bytes(log, as.raw(c(0xe4, 0x00, 0x0a)))
  expect_equal(read(log)$text, "5 \u20ac\n<e4>\n")
})

test_that("a truncated, replaced or other log is read from its start", {
  log <- withr::local_tempfile()
  append_bytes(log, "a long first run\n", "wb")
  read <- decon_log_reader()
  read(log)
  append_bytes(log, "short\n", "wb")
  expect_equal(read(log)$text, "short\n")
  # Longer than what was read of the old one
  append_bytes(log, "another and much longer run\n", "wb")
  expect_equal(read(log)$text, "another and much longer run\n")
  append_bytes(log, raw(0), "wb")
  expect_equal(read(log)[c("text", "changed")], list(text = "", changed = TRUE))

  other <- withr::local_tempfile()
  append_bytes(other, "other\n", "wb")
  expect_equal(read(other)$text, "other\n")
})

# The module's server ----

# with_decon_server(): Runs `expr` inside the deconvolution module ----
with_decon_server <- function(
  expr,
  dir,
  config = data.frame(),
  analysis_name = shiny::reactive("run")
) {
  box::use(app / view / deconvolution_main)
  shiny::testServer(
    deconvolution_main$server,
    args = list(
      deconvolution_sidebar_vars = list(
        dir = shiny::reactive(dir),
        targetpath = shiny::reactive(dir),
        analysis_name = analysis_name,
        check_files = function() NULL,
        selected = shiny::reactive("folder"),
        use_config = shiny::reactive(nrow(config) > 0),
        magic_fill_clicked = shiny::reactive(0)
      ),
      conversion_main_vars = list(cancel_continuation = shiny::reactive(0)),
      reset_button = shiny::reactiveVal(0),
      config_file = shiny::reactiveVal(config)
    ),
    expr = {{ expr }}
  )
}

fake_process <- function(alive = FALSE, status = 0L) {
  list(is_alive = function() alive, get_exit_status = function() status)
}

test_that("peak markers are filled by the UniScore, unmatched ones not", {
  marker <- function(meta) {
    list(
      mode = "markers",
      x = 1:2,
      text = c("a", "b"),
      meta = meta,
      marker = list(color = "red")
    )
  }
  x <- list(
    data = list(
      list(mode = "lines", hovertemplate = "Mass: %{x}<extra></extra>"),
      marker(NULL),
      marker(unmatched_trace_tag)
    )
  )
  res <- color_by_uniscore(x, 0.4)
  expect_equal(
    res$data[[1]]$hovertemplate,
    "Mass: %{x}<br>UniScore: 0.40<extra></extra>"
  )
  # Unmatched peaks name the score only
  expect_equal(res$data[[3]]$marker, x$data[[3]]$marker)
  expect_match(res$data[[3]]$text, "UniScore: 0.40", all = TRUE)
  # So do all peaks without the colours, and there is no key
  plain <- color_by_uniscore(x, 0.4, fill = FALSE)
  expect_equal(plain$data[[2]]$marker, x$data[[2]]$marker)
  expect_match(plain$data[[2]]$text, "UniScore: 0.40", all = TRUE)
  expect_null(plain$layout)
  expect_equal(as.numeric(res$data[[2]]$marker$color), c(0.4, 0.4))
  expect_equal(res$layout$coloraxis$cmax, 1)
  # The key is shown with the markers only
  key <- function(x) {
    layout <- color_by_uniscore(x, 0.4)$layout
    vapply(c(layout$shapes, layout$annotations), `[[`, NA, "visible")
  }
  expect_true(all(key(x)))
  x$data[[2]]$visible <- FALSE
  expect_false(any(key(x)))
  # No score, no change
  expect_equal(color_by_uniscore(x, NULL), x)
  expect_equal(color_by_uniscore(x, NA_real_), x)

  fit <- data.frame(Key = c("error", "uniscore"), Value = c(3, 0.8))
  expect_equal(sample_uniscore(list(error = fit)), 0.8)
  expect_true(is.na(sample_uniscore(list(error = data.frame()))))
  expect_true(is.na(sample_uniscore(list())))
})

test_that("the plate is coloured by peaks or by UniScore", {
  plate <- plate_layout(c("s1", "s2"), NULL)
  counts <- data.frame(
    sample = c("s1", "s2"),
    n_peaks = c(3L, 1L),
    uniscore = c(0.42, NA)
  )
  z <- function(...) {
    built <- plotly::plotly_build(plate_heatmap(plate, counts, ...))
    values <- unlist(built$x$data[[2]]$z)
    list(values = values[!is.na(values)], axis = built$x$layout$coloraxis)
  }
  expect_setequal(z()$values, c(3, 1))
  expect_null(z()$axis)
  score <- z(color_by = "uniscore")
  expect_equal(score$values, 0.42)
  expect_equal(c(score$axis$cmin, score$axis$cmax), c(0, 1))
})

test_that("Show All opens planar with symbols below 10 spectra", {
  for (n in c(9, 10)) {
    root <- withr::local_tempdir()
    samples <- sprintf("S%02d", seq_len(n + 1))
    # The failed sample does not count
    make_status_db(
      file.path(root, "run.db"),
      status_row(samples, c(rep("done", n), "failed"))
    )
    with_decon_server(dir = root, {
      analysis_dest(root)
      run_name("run")
      reactVars$sample_names <- samples
      refresh_results(final = TRUE)
      expect_equal(show_all_kind(), if (n < 10) "Planar" else "Cubic")
      expect_equal(show_all_symbols(), n < 10)

      # A choice made since is kept
      other <- if (n < 10) "Cubic" else "Planar"
      session$setInputs(spectrum_kind = other, spectrum_symbols_all = n >= 10)
      refresh_results(final = TRUE)
      expect_equal(show_all_kind(), other)
      expect_equal(show_all_symbols(), n >= 10)
    })
  }
})

test_that("switching the UniScore colours on shows the peaks", {
  with_decon_server(dir = withr::local_tempdir(), {
    for (all in c(TRUE, FALSE)) {
      result_files_sel(if (all) show_all_value else "S1")
      symbols <- if (all) show_all_symbols else sample_symbols
      other <- if (all) sample_symbols else show_all_symbols
      session$setInputs(
        spectrum_symbols = FALSE,
        spectrum_symbols_all = FALSE,
        spectrum_uniscore = FALSE
      )
      expect_false(symbols())
      session$setInputs(spectrum_uniscore = TRUE)
      expect_true(symbols())
      # The other view keeps its choice, and the peaks can be hidden again
      expect_false(other())
      session$setInputs(spectrum_symbols = FALSE, spectrum_symbols_all = FALSE)
      expect_false(symbols())
    }
  })
  # The first value of the switch leaves the default of many spectra alone
  with_decon_server(dir = withr::local_tempdir(), {
    result_files_sel(show_all_value)
    session$setInputs(spectrum_symbols_all = FALSE, spectrum_uniscore = TRUE)
    expect_false(show_all_symbols())
  })
})

test_that("Start needs a valid database name, and shows the one it will use", {
  root <- withr::local_tempdir()
  writeLines("x", file.path(root, "A.mzML"))
  name <- shiny::reactiveVal("a:b")
  with_decon_server(dir = root, analysis_name = name, {
    expect_match(deconv_validation_msg(), "must not contain")
    # Refused also when Continue is pressed all the same
    session$setInputs(target_selector = "A.mzML", deconvolute_start_conf = 1)
    expect_null(run_name())
    name("my run")
    session$flushReact()
    expect_null(deconv_validation_msg())
    expect_match(
      as.character(output$start_hint$html),
      "/my run.db",
      fixed = TRUE
    )
    expect_equal(analysis_name(), "my run")
  })
})

test_that("the form starts with the even m/z axis and saves it with its bin size", {
  box::use(app / logic / unidec_params, app / logic / user_settings)
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  axis <- function(values) unlist(values[c("linflag", "mzbins")])
  with_decon_server(dir = withr::local_tempdir(), {
    expect_equal(axis(unidec()), c(linflag = 0, mzbins = 0.02))
    # UniDec's own axis does not take the bin size of the even one
    session$setInputs(ud_linflag = "0", ud_mzbins = 0.02, save_ud_linflag_btn = 0)
    session$setInputs(ud_linflag = "2")
    expect_match(unidec_params$unidec_problem(unidec()), "0 or a whole number")
    session$setInputs(ud_mzbins = 0)
    expect_null(unidec_params$unidec_problem(unidec()))
    session$setInputs(save_ud_linflag_btn = 1)
    expect_equal(
      axis(user_settings$read_user_settings()$deconv_unidec),
      c(linflag = 2, mzbins = 0)
    )
    use_stored_conf()
    expect_equal(axis(unidec()), c(linflag = 2, mzbins = 0))
  })
})

test_that("each session has a run folder of its own, kept while a run needs it", {
  root <- withr::local_tempdir()
  folders <- vapply(c(FALSE, TRUE), function(alive) {
    folder <- NULL
    with_decon_server(dir = root, {
      expect_false(dir.exists(temp))
      dir.create(temp)
      folder <<- temp
      decon_process_data(fake_process(alive))
      session$close()
    })
    expect_equal(dir.exists(folder), alive)
    unlink(folder, recursive = TRUE)
    folder
  }, character(1))
  expect_match(basename(folders), "^session_.")
  expect_false(anyDuplicated(folders) > 0)
})

test_that("a process gone without the sentinel ends the run as failed", {
  root <- withr::local_tempdir()
  db <- make_status_db(file.path(root, "run.db"), status_row("A", "done"))
  start <- function(status) {
    bquote({
      analysis_dest(root)
      run_name("run")
      reactVars$is_running <- TRUE
      reactVars$expected_files <- 1
      reactVars$sample_names <- "A"
      reactVars$started_at <- Sys.time()
      decon_process_data(fake_process(status = .(status)))
      attach_run("A.mzML", "single")
      session$flushReact()
    })
  }
  with_decon_server(dir = root, {
    eval(start(0L))
    # One look may have been a failed read
    expect_true(reactVars$is_running)
    session$elapse(2100)
    expect_false(reactVars$is_running)
    expect_equal(reactVars$final_state$icon, "processing_error")
  })

  # A crash too: a page reloaded after it draws the run before that
  with_decon_server(dir = root, {
    eval(start(1L))
    expect_true(reactVars$is_running)
    session$elapse(2100)
    expect_false(reactVars$is_running)
    expect_equal(reactVars$final_state$icon, "processing_error")
  })

  # Finished in between: left to the progress poll, not reported as failed
  generate_decon_rslt(log = "l", output = "o", db_path = db)
  with_decon_server(dir = root, {
    eval(start(0L))
    session$elapse(2100)
    expect_equal(reactVars$final_state$icon %||% "none", "processing_fin")
  })
})

test_that("names from a config are text in the start dialog, not markup", {
  root <- withr::local_tempdir()
  writeLines("x", file.path(root, "A.mzML"))
  config <- data.frame(Sample = c("A", "<img src=x onerror=alert(1)>"))
  with_decon_server(dir = root, config = config, {
    session$setInputs(deconvolute_start = 1)
    html <- as.character(output$message_ui$html)
    expect_match(html, "&lt;img src=x", fixed = TRUE)
    expect_false(grepl("<img", html, fixed = TRUE))
  })
})

test_that("the spectra of Show All are let go when the view is left", {
  root <- withr::local_tempdir()
  with_decon_server(dir = root, {
    analysis_dest(root)
    run_name("run")
    result_files_sel(show_all_value)
    show_run_results(data.frame())
    session$flushReact()
    show_all_store$data <- list(a = 1)
    session$flushReact()
    expect_false(is.null(show_all_store$data))
    result_files_sel("a")
    session$flushReact()
    expect_null(show_all_store$data)

    show_all_store$data <- list(a = 1)
    reset_progress()
    expect_null(show_all_store$data)
  })
})

# The output database ----

# with_output(): Runs `expr` in the sidebar's server on a profile with `default`
# as output folder. pick_input(path) and pick_output(file) answer the dialogs;
# proposal() is the file the output dialog opens with. ----
with_output <- function(expr, default = "", restore = NULL, env = parent.frame()) {
  box::use(app / view / deconvolution_sidebar, app / logic / user_settings)
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  user_settings$update_user_setting("deconv_output_dir", default)
  picks <- list(folder = shiny::reactiveVal(character()), target_folder = shiny::reactiveVal(character()))
  proposal <- NULL
  imports <- parent.env(environment(deconvolution_sidebar$server))
  original <- get("folder_picker", imports)
  replace <- function(value) {
    unlockBinding("folder_picker", imports)
    assign("folder_picker", value, imports)
  }
  replace(function(input, session, id, initial_dir, ...) {
    if (id == "target_folder") proposal <<- initial_dir
    picks[[id]]
  })
  on.exit(replace(original))
  reset <- shiny::reactiveVal(0)
  answer <- function(id, path) {
    picks[[id]](character())
    picks[[id]](path)
  }
  expr <- substitute(expr)
  expr_env <- list2env(
    list(
      reset = reset,
      proposal = function() proposal(),
      pick_input = function(path) answer("folder", path),
      pick_output = function(file) {
        proposal()
        answer("target_folder", file)
      }
    ),
    parent = env
  )
  # As a quosure: `expr` sees the module and the helpers above
  rlang::inject(shiny::testServer(
    deconvolution_sidebar$server,
    args = list(
      reset_button = reset,
      config_file = shiny::reactiveVal(NULL),
      config_filename = shiny::reactiveVal(NULL),
      restore = restore
    ),
    expr = !!rlang::new_quosure(expr, expr_env)
  ))
}

# Folders in1, in2 and out below a temporary one
output_dirs <- function(env = parent.frame()) {
  root <- normalizePath(withr::local_tempdir(.local_envir = env), winslash = "/")
  dirs <- file.path(root, c("in1", "in2", "out", "out2"))
  lapply(dirs, dir.create)
  stats::setNames(as.list(dirs), basename(dirs))
}

test_that("a default output folder gives the database the name of the input", {
  d <- output_dirs()
  with_output(default = d$out, {
    # No file name before there is an input
    expect_equal(output$targetpath_selected, d$out)
    expect_match(output$targetpath_check$html, "named after the input")
    pick_input(d$in1)
    session$flushReact()
    expect_equal(output$targetpath_selected, file.path(d$out, "in1.db"))
    pick_input(d$in2)
    session$flushReact()
    expect_equal(output$targetpath_selected, file.path(d$out, "in2.db"))
  })
})

test_that("an existing database is added to only when it is picked", {
  d <- output_dirs()
  file.create(file.path(d$out, "in1.db"), file.path(d$out2, "in1_2.db"), file.path(d$out2, "in1.db"))
  with_output(default = d$out, {
    pick_input(d$in1)
    session$flushReact()
    expect_equal(analysis_name(), "in1_2")
    expect_match(output$targetpath_check$html, "New database")

    # Another folder under the proposed name, which exists there
    expect_equal(proposal(), file.path(d$out, "in1_2.db"))
    pick_output(file.path(d$out2, "in1_2.db"))
    session$flushReact()
    expect_equal(output_file(), file.path(d$out2, "in1_3.db"))

    pick_output(file.path(d$out, "in1.db"))
    session$flushReact()
    expect_equal(output_file(), file.path(d$out, "in1.db"))
    expect_match(output$targetpath_check$html, "Adds to this existing")
    # Confirmed again as it is
    pick_output(proposal())
    session$flushReact()
    expect_match(output$targetpath_check$html, "Adds to this existing")

    # Not for another input, and not for the next run
    pick_input(d$in2)
    session$flushReact()
    expect_equal(analysis_name(), "in2")
    pick_output(file.path(d$out, "in1.db"))
    session$flushReact()
    reset(1)
    session$flushReact()
    expect_equal(analysis_name(), "in1_2")
  })
})

test_that("a new name stays free, also when its file appears later", {
  d <- output_dirs()
  with_output(default = d$out, {
    # Given before the input: it is for the first one
    pick_output(file.path(d$out2, "my run.db"))
    session$flushReact()
    pick_input(d$in1)
    session$flushReact()
    expect_equal(output_file(), file.path(d$out2, "my run.db"))
    file.create(file.path(d$out2, "my run.db"))
    session$returned$check_files()
    expect_equal(session$returned$analysis_name(), "my run_2")
    file.create(file.path(d$out2, "my run_2.db"))
    reset(1)
    session$flushReact()
    expect_equal(analysis_name(), "my run_3")
    # Defaults again
    session$returned$show_defaults()
    session$flushReact()
    expect_equal(output$targetpath_selected, d$out)
  })
})
