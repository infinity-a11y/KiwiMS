# Unit tests of the HTML reports (app/logic/report*.R): the pieces every table
# is made of, and the deconvolution report of a small run database.

box::use(
  app/logic/report[report_table],
  app/logic/report_conversion,
  app/logic/report_deconvolution[decon_report, decon_report_elements],
  app/logic/deconvolution_functions[plate_layout, summarise_decon_metrics],
)

test_that("a report table escapes names and lines up its numbers", {
  html <- report_table(data.frame(
    Sample = c("<b>a</b>", "b"),
    Value = c(1.5, 20),
    Missing = c(NA, 3)
  ))
  expect_match(html, "&lt;b&gt;a&lt;/b&gt;", fixed = TRUE)
  expect_match(html, '<td class="n">1.5</td>', fixed = TRUE)
  expect_match(html, '<td class="n">20.0</td>', fixed = TRUE)
  expect_match(html, '<td class="n">–</td>', fixed = TRUE)
  # digits = NA: small concentrations keep their decimals
  html <- report_table(data.frame(Conc = c(0.0285, 1000)), digits = NA)
  expect_match(html, ">0.0285<", fixed = TRUE)
  expect_match(html, ">1000<", fixed = TRUE)
})

test_that("the protocol log keeps its warnings but no other markup", {
  log_html <- environment(report_conversion$conv_report)$log_html
  html <- log_html(paste0(
    'Sample <script>alert(1)</script><br><span class="log-warn">careful</span>',
    '<span onclick="x">y</span>'
  ))
  expect_false(grepl("<script|<span onclick", html))
  expect_match(html, '<span class="log-warn">careful</span>', fixed = TRUE)
})

# A run database of three deconvoluted samples and a failed one
run_db <- function(file) {
  con <- DBI::dbConnect(RSQLite::SQLite(), file)
  on.exit(DBI::dbDisconnect(con))
  done <- c("s <1>", "s2", "s3")
  mass <- seq(20000, 21000, 10)
  DBI::dbWriteTable(con, "peaks", data.frame(
    mass = 20500, intensity = 100, sample = done
  ))
  DBI::dbWriteTable(con, "mass_data", do.call(rbind, lapply(done, function(s) {
    data.frame(mass = mass, intensity = 100 * exp(-((mass - 20500) / 20)^2) + 1, sample = s)
  })))
  # Fitting errors of 1, 3 and one that is not a number
  DBI::dbWriteTable(con, "error", data.frame(
    Key = "error", Value = c(1, 3, NA), sample = done
  ))
  DBI::dbWriteTable(con, "status", data.frame(
    sample = c(done, "bad"),
    state = c("done", "done", "done", "failed"),
    reason = c(NA, NA, NA, "unidec_error"),
    error_msg = NA_character_
  ))
  DBI::dbWriteTable(con, "run_info", data.frame(started_at = "2026-01-01 10:00:00"))
  c(done, "bad")
}

test_that("the deconvolution report links samples, averages metrics and marks no peaks on overlays", {
  db <- withr::local_tempfile(fileext = ".db")
  samples <- run_db(db)
  rep <- decon_report(
    db, samples, plate_layout(samples, NULL),
    params = data.frame(
      startz = 1, endz = 50, minmz = 700, maxmz = 1100, masslb = 20000,
      massub = 21000, time_start = NA, time_end = NA, peakwindow = 40,
      peakthresh = 0.1, peaknorm = 2, massbins = 1
    ),
    selected = setdiff(decon_report_elements$id, "raw"),
    # One of the three has no spectrum in the report
    individual = samples[1:2]
  )
  html <- lapply(rep$steps, function(s) s$run())
  sections <- vapply(rep$steps, function(s) s$section, "")
  all <- paste(unlist(html), collapse = "")

  # KIWI-137: every link has its target, and only samples with one are links
  targets <- regmatches(all, gregexpr('(?<=href="#)[^"]+', all, perl = TRUE))[[1]]
  expect_length(targets, 2)
  for (id in targets) {
    expect_match(all, sprintf('id="%s"', id), fixed = TRUE)
  }
  expect_match(all, "s &lt;1&gt;</a>", fixed = TRUE)

  # KIWI-136: the missing value is left out of the mean
  metrics <- paste(unlist(html[sections == "metrics"]), collapse = "")
  expect_match(metrics, "2.00 ± 1.41", fixed = TRUE)

  # One sample has no spread
  expect_no_match(paste(unlist(summarise_decon_metrics(db, "s2")), collapse = ""), "±")

  # KIWI-135
  expect_no_match(all, "Main Peak", ignore.case = TRUE)

  # KIWI-138: no visible markers on the overlays, but on the single spectra
  visible_markers <- function(section) {
    json <- unlist(html[sections == section])
    json <- unlist(regmatches(json, gregexpr(
      '(?<=<script type="application/json">).*?(?=</script>)', json, perl = TRUE
    )))
    sum(vapply(json, function(j) {
      traces <- jsonlite::fromJSON(j, simplifyVector = FALSE)$data
      sum(vapply(traces, function(t) {
        grepl("markers", t$mode %||% "") && !isFALSE(t$visible)
      }, NA))
    }, 0))
  }
  expect_equal(visible_markers("spectra"), 0)
  expect_equal(visible_markers("individual"), 2)
})
