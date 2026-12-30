# Unit tests for the Python-free input path: the elution window, the summing of
# scans (UniDec's merge_spectra()), the start form's settings as a UniDecParam,
# and the plyr-free summarySE(). No input files needed.

box::use(
  app/logic/ms_readers[
    ms_merge_scans, ms_window_scans, read_ms_spectrum
  ],
  app/logic/deconvolution_functions[decon_param],
  app/logic/helper_functions[summarySE],
)

test_that("a blank elution window keeps every scan", {
  t <- c(0.1, 0.5, 1, 2, 3)
  expect_identical(ms_window_scans(t), 1:5)
  expect_identical(ms_window_scans(t, "", ""), 1:5)
  expect_identical(ms_window_scans(t, NA, NULL), 1:5)
})

test_that("an elution window runs from the start to before the end, as UniDec", {
  t <- c(0.1, 0.5, 1, 2, 3)
  expect_identical(ms_window_scans(t, 0.5, 2), 2:3)
  # Open end: up to, not including, the last scan (get_scans_from_times())
  expect_identical(ms_window_scans(t, 1, ""), 3:4)
  expect_identical(ms_window_scans(t, "", 1), 1:2)
})

test_that("an inverted or empty window selects nothing", {
  t <- c(0.1, 0.5, 1, 2, 3)
  expect_length(ms_window_scans(t, 2, 1), 0)
  expect_length(ms_window_scans(t, 5, ""), 0)
  expect_length(ms_window_scans(t, 1.1, 1.9), 0)
})

test_that("one scan is used as it is, without points below m/z 10", {
  s <- cbind(c(5, 100, 200), c(9, 1, 2))
  out <- ms_merge_scans(list(s))
  expect_equal(unname(out), unname(s[-1, ]))
  expect_identical(colnames(out), c("mz", "intensity"))
})

test_that("several scans are summed on one constant-resolution axis", {
  mz <- seq(1000, 1010, by = 0.01)
  a <- cbind(mz, dnorm(mz, 1005, 0.5))
  b <- cbind(mz + 0.003, dnorm(mz + 0.003, 1005, 0.5))
  out <- ms_merge_scans(list(a, b))
  # Axis: constant m / dm, from the lowest to the highest m/z of all scans
  r <- out[-1, 1] / diff(out[, 1])
  expect_lt(diff(range(r)) / mean(r), 1e-6)
  expect_equal(min(out[, 1]), 1000)
  expect_lte(max(out[, 1]), 1010.003)
  # Two copies of the same peak: twice its area
  area <- function(m) sum(diff(m[, 1]) * utils::head(m[, 2], -1))
  expect_equal(area(out), 2 * area(a), tolerance = 1e-3)
})

test_that("empty scans are dropped and no scan at all gives no spectrum", {
  s <- cbind(c(100, 200, 300), c(1, 2, 3))
  expect_equal(unname(ms_merge_scans(list(matrix(numeric(), 0, 2), s))), unname(s))
  expect_equal(nrow(ms_merge_scans(list())), 0)
})

test_that("with a bin size the scans are summed on an even axis in the range", {
  mz <- seq(1000, 1010, by = 0.01)
  a <- cbind(mz, dnorm(mz, 1005, 0.5))
  b <- cbind(mz + 0.003, dnorm(mz + 0.003, 1005, 0.5))
  out <- ms_merge_scans(list(a, b), 0.02, c(1002, 1008))
  expect_equal(range(out[, 1]), c(1002, 1008))
  expect_equal(unname(diff(out[, 1])), rep(0.02, 300))
  expect_equal(unname(out[, 2]), 2 * dnorm(out[, "mz"], 1005, 0.5),
    tolerance = 1e-3, ignore_attr = TRUE)
  # Open bounds: the range of the scans. One scan is put on the axis too
  expect_equal(range(ms_merge_scans(list(a), 0.02)[, 1]), c(1000, 1010))
  # Nothing in the range: no spectrum
  expect_equal(nrow(ms_merge_scans(list(a), 0.02, c(2000, 2100))), 0)
})

test_that("an unsupported input is refused by name", {
  expect_error(read_ms_spectrum("sample.txt"), "Unsupported input: sample.txt")
})

test_that("the start form's settings become a UniDecParam, blank m/z bounds open", {
  skip_if_not_installed("unidecr")
  p <- decon_param(10, 50, "", 1100, 20000, 24000, 0.5, 0.03, 40, 2)
  expect_identical(p@chargeRange, c(10L, 50L))
  expect_identical(p@mzRange, c(NA_real_, 1100))
  expect_identical(p@massRange, c(20000, 24000))
  expect_identical(p@massBinSize, 0.5)
  expect_identical(p@peakThreshold, 0.03)
  expect_identical(p@peakWindow, 40)
  expect_identical(p@peakNorm, 2L)
  expect_identical(p@linFlag, 0L)
  expect_identical(p@mzBinSize, 0.02)
})

test_that("summarySE() gives N, mean, sd, se and ci per group, sorted", {
  d <- data.frame(g = c("b", "a", "b", "a", "a"), v = c(4, 1, 6, 2, 3))
  s <- summarySE(d, measurevar = "v", groupvars = "g")
  expect_identical(s$g, c("a", "b"))
  expect_identical(s$N, c(3, 2))
  expect_equal(s$v, c(2, 5))
  expect_equal(s$sd, c(1, sd(c(4, 6))))
  expect_equal(s$se, s$sd / sqrt(s$N))
  expect_equal(s$ci, s$se * qt(0.975, s$N - 1))
})

test_that("terms newer than mzR do not stop the reading of an mzML", {
  skip_if_not_installed("mzR")
  scan <- function(id, extra = "") {
    zero <- function(x) jsonlite::base64_enc(writeBin(x, raw(), size = 8, endian = "little"))
    array <- function(x, term, name) {
      b64 <- zero(x)
      c(
        sprintf('<binaryDataArray encodedLength="%d">', nchar(b64)),
        '<cvParam cvRef="MS" accession="MS:1000523" name="64-bit float" value=""/>',
        '<cvParam cvRef="MS" accession="MS:1000576" name="no compression" value=""/>',
        sprintf('<cvParam cvRef="MS" accession="MS:%s" name="%s" value=""/>', term, name),
        sprintf("<binary>%s</binary></binaryDataArray>", b64)
      )
    }
    c(
      sprintf('<spectrum index="%d" id="scan=%d" defaultArrayLength="3">', id - 1L, id),
      '<cvParam cvRef="MS" accession="MS:1000511" name="ms level" value="1"/>', extra,
      '<scanList count="1"><scan>',
      sprintf('<cvParam cvRef="MS" accession="MS:1000016" name="scan start time" value="%d" unitCvRef="UO" unitAccession="UO:0000031" unitName="minute"/>', id),
      '</scan></scanList><binaryDataArrayList count="2">',
      array(c(500, 501, 502), "1000514", "m/z array"),
      array(c(1, 5, 2), "1000515", "intensity array"),
      "</binaryDataArrayList></spectrum>"
    )
  }
  mzml <- function(analyser = "", in_scan = "") c(
    '<?xml version="1.0" encoding="utf-8"?>',
    '<mzML xmlns="http://psi.hupo.org/ms/mzml" version="1.1.0">',
    '<cvList count="1"><cv id="MS" fullName="PSI-MS" version="4" URI="x"/></cvList>',
    '<fileDescription><fileContent/></fileDescription>',
    '<softwareList count="1"><software id="s" version="1"/></softwareList>',
    '<instrumentConfigurationList count="1"><instrumentConfiguration id="IC">',
    analyser, '</instrumentConfiguration></instrumentConfigurationList>',
    '<dataProcessingList count="1"><dataProcessing id="d"/></dataProcessingList>',
    '<run id="r" defaultInstrumentConfigurationRef="IC">',
    '<spectrumList count="2" defaultDataProcessingRef="d">',
    scan(1L), scan(2L, in_scan), "</spectrumList></run></mzML>"
  )
  dir <- withr::local_tempdir()
  write <- function(lines, name, sep = "\n") {
    path <- file.path(dir, name)
    con <- if (grepl("gz$", name)) gzfile(path, "wb") else file(path, "wb")
    writeLines(lines, con, sep = sep)
    close(con)
    path
  }
  new <- function(n) sprintf('<cvParam cvRef="MS" accession="MS:%d" name="new" value=""/>', n)
  expected <- read_ms_spectrum(write(mzml(), "plain.mzML"))
  expect_equal(unname(expected[, 2]), c(2, 10, 4), tolerance = 0.01)
  both <- mzml(paste0(new(1999998), new(1999999)), new(1999997))
  before <- list.files(tempdir())
  expect_equal(read_ms_spectrum(write(both, "new.mzML")), expected)
  expect_equal(read_ms_spectrum(write(both, "crlf.mzML", "\r\n")), expected)
  expect_equal(read_ms_spectrum(write(both, "one line.mzML", "")), expected)
  expect_equal(read_ms_spectrum(write(both, "new.mzML.gz")), expected)
  expect_identical(list.files(tempdir()), before)
  # Any other error is passed on
  expect_error(read_ms_spectrum(write("<mzML>", "broken.mzML")))
})
