# Keeping the coordinates an SDF already carried.
#
# The SDF reader walks past the atom and bond block to reach the "> <FIELD>"
# data, so the coordinates were in memory and were being discarded. Keeping
# them is the whole of the compound 3D view, because NGL parses a molblock
# directly and the viewer already ships for protein structures.
#
# What these tests protect: that the block is captured verbatim through
# "M  END", that it survives the column mapping (which otherwise drops every
# column it cannot map to a campaign field), that it reaches the database,
# and that a file without one is not thereby broken.

box::use(
  app / logic / campaign_db[campaign_query, create_campaign_db, open_campaign_db],
  app / logic / campaign_import[
    add_compounds,
    import_library,
    prepare_library,
    read_sdf,
  ],
)

new_campaign_file <- function(name, envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  file <- file.path(dir, "c.kiwicamp")
  create_campaign_db(file, name = name, kiwims_version = "test")
  file
}

# A minimal but genuine V2000 record: three atoms, two bonds, one data field.
# Written out rather than downloaded, because the test must not need a
# network -- the application does not have one either.
sdf_text <- function(title = "Test-Compound", z = "0.0000") {
  paste(
    title,
    "  KiwiMS-test",
    "",
    "  3  2  0     0  0  0  0  0  0999 V2000",
    paste0("    0.0000    0.0000    ", z, " C   0  0  0  0  0  0  0  0  0  0"),
    paste0("    1.5000    0.0000    ", z, " C   0  0  0  0  0  0  0  0  0  0"),
    paste0("    2.2500    1.2990    ", z, " O   0  0  0  0  0  0  0  0  0  0"),
    "  1  2  1  0  0  0  0",
    "  2  3  2  0  0  0  0",
    "M  END",
    "> <FORMULA>",
    "C2H4O",
    "",
    "$$$$",
    sep = "\n"
  )
}

write_sdf <- function(text, envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  file <- file.path(dir, "lib.sdf")
  writeLines(text, file)
  file
}

test_that("the connection table is kept, verbatim, through M END", {
  rows <- read_sdf(write_sdf(sdf_text()))

  expect_true(".molblock" %in% names(rows))
  block <- rows$.molblock[[1]]

  # Starts at the title line and stops at M END -- the data fields that
  # follow are columns of their own and must not be duplicated into it.
  expect_true(startsWith(block, "Test-Compound"))
  expect_true(endsWith(block, "M  END"))
  expect_false(grepl("FORMULA", block, fixed = TRUE))
  expect_false(grepl("$$$$", block, fixed = TRUE))

  # The counts line and both bond lines survived.
  expect_true(grepl("3  2  0", block, fixed = TRUE))
  expect_equal(lengths(regmatches(block, gregexpr("\n", block))), 9L)
})

test_that("the data fields still parse alongside it", {
  rows <- read_sdf(write_sdf(sdf_text()))
  expect_equal(rows$Title, "Test-Compound")
  expect_equal(rows$FORMULA, "C2H4O")
})

test_that("a record with no M END yields no molblock, and no error", {
  broken <- paste(
    "No-Table", "  KiwiMS-test", "", "> <FORMULA>", "C2H4O", "", "$$$$",
    sep = "\n"
  )
  rows <- read_sdf(write_sdf(broken))

  expect_equal(rows$Title, "No-Table")
  expect_equal(rows$FORMULA, "C2H4O")
  expect_true(
    !".molblock" %in% names(rows) || is.na(rows$.molblock[[1]])
  )
})

test_that("the molblock survives the column mapping", {
  # apply_column_map() builds its output from campaign_compound_fields() and
  # drops everything else, which is what a vendor's forty columns of assay
  # history deserve -- but the molblock is not a mapped column, it is the
  # file's own structure, so it has to be carried deliberately.
  prepared <- prepare_library(write_sdf(sdf_text()))
  expect_true("molblock" %in% names(prepared$compounds))
  expect_true(startsWith(prepared$compounds$molblock[[1]], "Test-Compound"))
})

test_that("an imported library stores the molblock in the campaign", {
  path <- new_campaign_file("mol")
  file <- write_sdf(sdf_text())

  import_library(path, prepare_library(file)$compounds, name = "SDF library")

  stored <- campaign_query(
    path, "SELECT name, molblock FROM compound"
  )
  expect_equal(nrow(stored), 1L)
  expect_true(startsWith(stored$molblock[[1]], "Test-Compound"))
  expect_true(endsWith(stored$molblock[[1]], "M  END"))
})

test_that("a compound added by hand has no molblock and is still added", {
  # The honest case: no coordinates, so no drawing. The 3D tab lists only
  # compounds that have one, and this must not become an error.
  path <- new_campaign_file("mol")
  add_compounds(
    path,
    data.frame(name = "Typed-In", formula = "C6H6", stringsAsFactors = FALSE),
    library_name = "By hand"
  )

  stored <- campaign_query(path, "SELECT name, molblock FROM compound")
  expect_equal(stored$name, "Typed-In")
  expect_true(is.na(stored$molblock[[1]]))
})

test_that("PubChem's PUBCHEM_ prefix does not hide the formula", {
  # An SDF straight from PubChem names every data field PUBCHEM_*, so
  # PUBCHEM_MOLECULAR_FORMULA missed `formula` and the compound arrived with
  # no formula and therefore no mass shift -- the one number the campaign
  # actually needs. PubChem is the obvious place to get a test library from,
  # so this is worth pinning.
  pubchem <- paste(
    "24821094",
    "  -OEChem-",
    "",
    "  3  2  0     0  0  0  0  0  0999 V2000",
    "    0.0000    0.0000    0.0000 C   0  0  0  0  0  0  0  0  0  0",
    "    1.5000    0.0000    0.0000 C   0  0  0  0  0  0  0  0  0  0",
    "    2.2500    1.2990    0.0000 O   0  0  0  0  0  0  0  0  0  0",
    "  1  2  1  0  0  0  0",
    "  2  3  2  0  0  0  0",
    "M  END",
    "> <PUBCHEM_MOLECULAR_FORMULA>",
    "C25H24N6O2",
    "",
    "> <PUBCHEM_MOLECULAR_WEIGHT>",
    "440.5",
    "",
    "> <PUBCHEM_EXACT_MASS>",
    "440.19608",
    "",
    "$$$$",
    sep = "\n"
  )
  prepared <- prepare_library(write_sdf(pubchem))

  expect_equal(prepared$compounds$formula[[1]], "C25H24N6O2")
  expect_equal(prepared$compounds$mw_avg[[1]], 440.5)
  expect_equal(prepared$compounds$mw_monoiso[[1]], 440.19608)
})

test_that("a campaign written before the column gains it on open", {
  # The column is added without a schema bump, deliberately: a bump makes
  # every campaign this build writes unopenable on an older install. The
  # upgrade therefore has to happen outside the version gate, for a file
  # already at the current version -- which is the easy thing to get wrong.
  path <- new_campaign_file("old")

  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "ALTER TABLE compound DROP COLUMN molblock")
  expect_false("molblock" %in% DBI::dbListFields(con, "compound"))
  DBI::dbDisconnect(con)

  open_campaign_db(path)

  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_true("molblock" %in% DBI::dbListFields(con, "compound"))
})

test_that("adding the column again is harmless", {
  path <- new_campaign_file("twice")
  expect_silent(open_campaign_db(path))
  expect_silent(open_campaign_db(path))

  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_equal(
    sum(DBI::dbListFields(con, "compound") == "molblock"), 1L
  )
})

test_that("a flat 2D record is stored as it was written", {
  # PubChem's default SDF has z = 0 on every atom. KiwiMS stores what the
  # file said rather than correcting it, so the viewer shows a flat molecule
  # for a flat file -- the alternative is inventing a conformer.
  flat <- read_sdf(write_sdf(sdf_text(z = "0.0000")))
  real <- read_sdf(write_sdf(sdf_text(z = "1.2345")))

  expect_true(grepl("    0.0000 C", flat$.molblock[[1]], fixed = TRUE))
  expect_true(grepl("    1.2345 C", real$.molblock[[1]], fixed = TRUE))
})
