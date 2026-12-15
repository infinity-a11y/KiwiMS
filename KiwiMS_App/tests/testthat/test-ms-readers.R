# Unit tests for the Python-free input path: the elution window, the summing of
# scans (UniDec's merge_spectra()), the start form's settings as a UniDecParam,
# and the plyr-free summarySE(). No input files needed.

box::use(
  app/logic/ms_readers[ms_merge_scans, ms_window_scans, read_ms_spectrum],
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

test_that("an unsupported input is refused by name", {
  expect_error(read_ms_spectrum("sample.d"), "Unsupported input: sample.d")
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
