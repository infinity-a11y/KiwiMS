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
  expect_length(changed_values(unidec_values()), 0)
})

test_that("a conf.dat is read as UniDec reads it", {
  values <- conf_values(c("mzsig 1.2", "subbuff -50", "cmap viridis", "startz 5"))
  expect_identical(values, list(mzsig = 1.2, subbuff = 50, subtype = 2))
  expect_length(conf_values(character(0)), 0)
})

test_that("a run on UniDec's defaults imports nothing", {
  expect_identical(run_conf(NULL, unidec_values(), tempdir()), "")
})

test_that("the run's configuration has each key once, the form's value winning", {
  dir <- withr::local_tempdir()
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
