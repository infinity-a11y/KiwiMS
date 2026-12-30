# The licence notice of the vendor-file converter shipped with KiwiMS
# (converter_notice() in app/logic/main_ui.R, shown in the License dialog).

box::use(
  app/logic/main_ui[converter_notice],
)

test_that("the notice is there only with a converter and its licence texts", {
  dir <- withr::local_tempdir()
  expect_identical(converter_notice(dir), "")

  file.create(file.path(dir, "NOTICE"))
  html <- as.character(converter_notice(dir))
  expect_match(html, "Apache License 2.0", fixed = TRUE)
  expect_match(html, normalizePath(dir), fixed = TRUE)
})

test_that("the notice links to the source the converter is built from", {
  workflow <- file.path(
    kiwims_app_root(), "..", ".github", "workflows", "raw-converter.yaml"
  )
  skip_if_not(file.exists(workflow), "Not a checkout of the repository")
  line <- grep("CONVERTER_COMMIT: ", readLines(workflow), value = TRUE)
  commit <- sub(".*CONVERTER_COMMIT: *", "", line)
  expect_match(commit, "^[0-9a-f]{40}$")

  dir <- withr::local_tempdir()
  file.create(file.path(dir, "NOTICE"))
  html <- as.character(converter_notice(dir))
  expect_match(html, paste0("rawbridge/tree/", commit), fixed = TRUE)
})
