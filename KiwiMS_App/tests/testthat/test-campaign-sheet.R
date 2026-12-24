# The printable plate sheet.
#
# The sheet is what someone pipettes from, so the checks here are the ones a
# wrong sheet would fail at the bench: the grid has to match the plate, a well
# has to name its compound and its dose, controls have to be distinguishable
# from samples, and a compound name out of a vendor file must not be able to
# break the document it is printed in.

box::use(
  app / logic / campaign_db[campaign_query, create_campaign_db],
  app / logic / campaign_import[add_target, import_library, prepare_library],
  app / logic / campaign_plan[plan_plates, plan_samples, save_plates],
  app / logic / campaign_sheet[plate_sheet_html, sheet_data],
)

campaign_query_rows <- function(db) {
  campaign_query(db, "SELECT * FROM plate_well ORDER BY plate_id, well")
}

# A campaign with a target, three compounds and one saved 96-well plate.
seeded_campaign <- function(envir = parent.frame(), conc_unit = "nM",
                            time_unit = "min", format = 96) {
  dir <- withr::local_tempdir(.local_envir = envir)
  db <- file.path(dir, "c.kiwicamp")
  create_campaign_db(db, name = "Sheet test", objective = "Print a plate",
                     kiwims_version = "test")

  add_target(
    db, name = "KRASG12C", role = "primary", uniprot = "P01116",
    gene = "KRAS", declared_masses = "19285",
    sequence = "MTEYKLVVVGACGVGKSALTIQLIQNHFVDEYDPTIEDSYRKQCVVIDGETCLLDI"
  )

  lib <- file.path(dir, "lib.csv")
  writeLines(
    c(
      "name,catalogue_id,smiles,formula,mw",
      "ARS-1620,CAT-001,C=CC(=O)N1CCC,C23H20ClF2N3O2,443.12",
      # A name with markup in it: vendor files are not trusted input.
      "Cmp <script>,CAT-002,ClCC(=O)N,C9H11ClN2O2,214.05",
      "KIW-003,CAT-003,O=S(=O)(F)c1ccccc1,C12H9FO3S,252.03"
    ),
    lib
  )
  import_library(db, prepare_library(lib, ext = "csv")$compounds,
                 name = "Pilot set", vendor = "Acme")

  samples <- plan_samples(
    compounds = c("ARS-1620", "Cmp <script>", "KIW-003"),
    concentrations = c(100, 500, 2000), times = c(10, 30), replicates = 2
  )
  save_plates(
    db, plan_plates(samples, format = format), format = format,
    conc_unit = conc_unit, time_unit = time_unit, target_id = 1L
  )
  db
}

test_that("save_plates records the declared units and their SI values", {
  db <- seeded_campaign()
  w <- campaign_query_rows(db)

  expect_true(all(w$conc_unit == "nM"))
  expect_true(all(w$time_unit == "min"))
  # Declared in nM and minutes, stored in M and seconds alongside.
  s <- w[w$role == "sample", ]
  expect_equal(
    s$conc_m[order(s$concentration)][1],
    min(s$concentration) * 1e-9
  )
  expect_equal(s$incubation_s, s$incubation * 60)
})

test_that("a plan saved with no unit still saves", {
  db <- seeded_campaign(conc_unit = NA_character_, time_unit = NA_character_)
  w <- campaign_query_rows(db)
  expect_true(all(is.na(w$conc_unit)))
  expect_true(all(is.na(w$conc_m)))
  # The declared numbers survive; only the unit is unknown.
  expect_true(any(!is.na(w$concentration)))
})

test_that("the sheet is one self-contained document per plate", {
  db <- seeded_campaign()
  html <- plate_sheet_html(db, generated = "2026-12-24 10:00")

  expect_true(startsWith(html, "<!DOCTYPE html>"))
  expect_match(html, "<html", fixed = TRUE)
  expect_match(html, "</html>", fixed = TRUE)
  # The stylesheet is inlined, not linked: the sheet has to print offline.
  expect_match(html, "<style", fixed = TRUE)
  expect_false(grepl("<link", html, fixed = TRUE))
  expect_false(grepl("<script", html, fixed = TRUE))
  expect_match(html, "@page", fixed = TRUE)
  expect_match(html, "landscape", fixed = TRUE)
})

test_that("the grid has exactly the rows and columns of the format", {
  db <- seeded_campaign(format = 96)
  html <- plate_sheet_html(db)

  grid <- sub(".*?<table class=\"plate\">(.*?)</table>.*", "\\1", html)
  rows <- gregexpr("<tr>", grid)[[1]]
  # Eight plate rows plus the column header row.
  expect_equal(length(rows), 9L)
  # Every row carries its letter, and the last column is 12.
  for (letter in LETTERS[1:8]) {
    expect_match(grid, paste0(">", letter, "</th>"), fixed = TRUE)
  }
  expect_match(grid, ">12</th>", fixed = TRUE)
  expect_false(grepl(">13</th>", grid, fixed = TRUE))
  # 8 x 12 wells, every one of them drawn whether used or not.
  expect_equal(
    length(gregexpr("<td", grid)[[1]]),
    96L
  )
})

test_that("a 384 plate gets its own grid and its own type size", {
  db <- seeded_campaign(format = 384)
  html <- plate_sheet_html(db)

  expect_match(html, "sheet f384", fixed = TRUE)
  grid <- sub(".*?<table class=\"plate\">(.*?)</table>.*", "\\1", html)
  expect_equal(length(gregexpr("<tr>", grid)[[1]]), 17L)
  expect_equal(length(gregexpr("<td", grid)[[1]]), 384L)
  expect_match(grid, ">24</th>", fixed = TRUE)
  expect_match(grid, ">P</th>", fixed = TRUE)
})

test_that("a well names its compound and the dose that goes in it", {
  db <- seeded_campaign()
  html <- plate_sheet_html(db)

  expect_match(html, "ARS-1620", fixed = TRUE)
  # The dose is printed with the unit, not as a bare number.
  expect_match(html, "500 nM / 30 min", fixed = TRUE)
  expect_match(html, "2000 nM", fixed = TRUE)
  # No thousands separator, which would read as two numbers.
  expect_false(grepl("2 000 nM", html, fixed = TRUE))
})

test_that("controls are on the sheet and tinted apart from samples", {
  db <- seeded_campaign()
  html <- plate_sheet_html(db)

  expect_match(html, "DMSO vehicle", fixed = TRUE)
  expect_match(html, "Positive control", fixed = TRUE)
  expect_match(html, "Blank", fixed = TRUE)
  # The legend names every role, and each role has a distinct tint.
  legend <- sub(".*<div class=\"legend\">(.*?)</div>.*", "\\1", html)
  for (role in c("sample", "vehicle", "positive", "blank")) {
    expect_match(legend, role, fixed = TRUE)
  }
  expect_equal(length(unique(regmatches(
    html, gregexpr("background:#[0-9a-f]{6};", html)
  )[[1]])), 4L)
})

test_that("the sheet carries the target and the compounds of that plate", {
  db <- seeded_campaign()
  html <- plate_sheet_html(db)

  expect_match(html, "KRASG12C", fixed = TRUE)
  expect_match(html, "P01116", fixed = TRUE)
  # A mass is not rounded down to four significant digits.
  expect_match(html, "19285", fixed = TRUE)

  expect_match(html, "CAT-001", fixed = TRUE)
  expect_match(html, "CAT-003", fixed = TRUE)
  # The warhead the library import inferred travels to the bench.
  expect_match(html, "acrylamide", fixed = TRUE)
})

test_that("a compound name out of a vendor file cannot inject markup", {
  db <- seeded_campaign()
  html <- plate_sheet_html(db)

  # The name reads correctly ...
  expect_match(html, "Cmp &lt;script&gt;", fixed = TRUE)
  # ... as text, not as a tag.
  expect_false(grepl("<script", html, fixed = TRUE))
})

test_that("only the plates asked for are printed", {
  db <- seeded_campaign()
  samples <- plan_samples(compounds = "ARS-1620", concentrations = 100,
                          times = 10, replicates = 1)
  save_plates(db, plan_plates(samples, format = 96), format = 96,
              conc_unit = "nM", time_unit = "min")

  all_ids <- sheet_data(db)$plates$plate_id
  expect_equal(length(all_ids), 2L)

  both <- plate_sheet_html(db)
  expect_equal(length(gregexpr("<section", both)[[1]]), 2L)

  one <- plate_sheet_html(db, plate_ids = all_ids[2])
  expect_equal(length(gregexpr("<section", one)[[1]]), 1L)
  # The second plate holds only ARS-1620, so the first plate's compounds
  # must not appear in its compound table.
  expect_false(grepl("CAT-003", one, fixed = TRUE))
})

test_that("printing a campaign with no plates says so rather than erroring", {
  dir <- withr::local_tempdir()
  db <- file.path(dir, "empty.kiwicamp")
  create_campaign_db(db, name = "Empty", kiwims_version = "test")

  expect_error(plate_sheet_html(db), "no plates")
})
