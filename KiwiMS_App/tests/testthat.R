# Entrypoint for `R CMD check`-style runs.  Day to day the tests are run with
# `testthat::test_dir("tests/testthat")` from the application root.
library(testthat)

test_dir("testthat")
