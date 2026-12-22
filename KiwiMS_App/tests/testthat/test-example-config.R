# The example config offered in the upload dialog has to pass the very check
# the dialog runs on an upload -- as .csv and as the preformatted workbook.

box::use(
  app/logic/conversion_constants[run_limits],
  app/logic/helper_functions[
    example_config,
    normalize_config_units,
    read_config_file,
    validate_config,
    write_example_config_xlsx,
  ],
)

test_that("the example config passes validation", {
  expect_length(validate_config(example_config()), 0)
})

test_that("the example workbook reads back typed and valid", {
  file <- withr::local_tempfile(fileext = ".xlsx")
  write_example_config_xlsx(file)

  df <- read_config_file(file, "xlsx")
  expect_equal(names(df), names(example_config()))
  expect_type(df$Compound_Concentration, "double")
  expect_type(df$Incubation_Time, "double")
  expect_type(df$Well, "character")
  expect_equal(df$Compound_Concentration, c(100, 200, 100))
  expect_length(validate_config(normalize_config_units(df)), 0)
})

test_that("the text format covers the rows a user still has to fill in", {
  file <- withr::local_tempfile(fileext = ".xlsx")
  write_example_config_xlsx(file)

  styled <- openxlsx::loadWorkbook(file)$styleObjects
  text_rows <- unlist(lapply(styled, function(s) {
    if (identical(s$style$numFmt$formatCode, "@")) s$rows else integer(0)
  }))
  expect_gte(max(text_rows), run_limits$max_samples + 1)
})

test_that("the example csv reads back valid", {
  file <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv2(example_config(), file, row.names = FALSE)

  df <- read_config_file(file, "csv")
  expect_length(validate_config(normalize_config_units(df)), 0)
})
