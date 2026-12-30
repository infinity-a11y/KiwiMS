# The further UniDec parameters: where their values come from, and the
# configuration a run imports

box::use(
  testthat[...],
)

box::use(
  app / logic / unidec_params[...],
  app / logic / user_settings[sanitize_unidec_conf],
)

test_that("later sources go first and unknown keys are left out", {
  values <- unidec_values(list(mzsig = 1, numit = 50, x = 1), list(mzsig = 2))
  expect_identical(values$mzsig, 2)
  expect_identical(values$numit, 50)
  expect_identical(names(values), names(unidec_defaults))
})

test_that("the form starts with an even m/z axis of 0.02", {
  axis <- function(...) unlist(unidec_values(...)[c("linflag", "mzbins")])
  even <- c(linflag = 0, mzbins = 0.02)
  own <- c(linflag = 2, mzbins = 0)
  expect_identical(axis(), even)
  expect_identical(axis(NULL, list(mzsig = 1)), even)
  expect_identical(names(changed_values(unidec_values())), c("mzbins", "linflag"))
  # A configuration or a saved default counts as it is
  expect_identical(axis(conf_values(c("linflag 2", "mzbins 0"))), own)
  expect_identical(axis(conf_values("linflag 2")), own)
  expect_identical(axis(list(mzbins = 3)), c(linflag = 2, mzbins = 3))
  # The later source replaces both
  expect_identical(
    axis(list(linflag = 0, mzbins = 0.05), conf_values("mzbins 3")),
    c(linflag = 2, mzbins = 3)
  )
  # The record of a run is relative to UniDec's default
  expect_length(changed_values(recorded_values()), 0)
  values <- unidec_values()
  expect_identical(recorded_values(changed_values(values)), values)
})

test_that("the m/z axis and its bin size are saved together", {
  base <- unidec_values()
  expect_length(saved_values(base, base), 0)
  values <- unidec_values(list(linflag = 0, mzbins = 0.05, mzsig = 1))
  saved <- saved_values(values, base)
  expect_setequal(names(saved), c("mzbins", "linflag", "mzsig"))
  expect_identical(unidec_values(saved), values)
  # Also when UniDec's own axis is wanted
  own <- unidec_values(list(linflag = 2, mzbins = 0))
  expect_identical(unidec_values(saved_values(own, base)), own)
})

test_that("a conf.dat is read as UniDec reads it", {
  values <- conf_values(c("mzsig 1.2", "subbuff -50", "cmap viridis", "startz 5"))
  expect_identical(values, list(mzsig = 1.2, subbuff = 50, subtype = 2))
  expect_length(conf_values(character(0)), 0)
})

test_that("a run on UniDec's defaults imports nothing", {
  expect_identical(run_conf(NULL, recorded_values(), tempdir()), "")
})

test_that("the run's configuration has each key once, the form's value winning", {
  dir <- withr::local_tempdir()
  # What the form starts with is written, as UniDec's default is another
  expect_true(all(
    c("linflag 0", "mzbins 0.02") %in%
      readLines(run_conf(NULL, unidec_values(), dir))
  ))
  file <- run_conf(
    c("mzsig 1.2", "cmap viridis"),
    unidec_values(list(mzsig = 0.7)),
    dir
  )
  lines <- readLines(file)
  expect_identical(grep("^mzsig", lines, value = TRUE), "mzsig 0.7")
  expect_true("cmap viridis" %in% lines)
  expect_true("adductmass 1.007276467" %in% lines)
  # Every line is one UniDec can read
  expect_identical(sanitize_unidec_conf(lines), lines)
})

test_that("values UniDec cannot work with are refused", {
  expect_null(unidec_problem(unidec_values()))
  expect_match(unidec_problem(unidec_values(list(mzbins = 0.05))), "whole number")
  expect_null(unidec_problem(unidec_values(list(mzbins = 0.05, linflag = 0))))
  expect_match(unidec_problem(unidec_values(list(numit = 0))), "between")
  expect_match(unidec_problem(unidec_values(list(numit = 1.5))), "whole")
  expect_match(unidec_problem(unidec_values(list(psfun = 9))), "unknown")
  expect_match(unidec_problem(unidec_values(list(nativezlb = 1000))), "greater")
  # What UniDec has and unidecr does not
  expect_match(unidec_problem(unidec_values(list(isotopemode = 1))), "not available")
  expect_match(unidec_problem(unidec_values(list(peakshapeinflate = 2))), "not available")
})
