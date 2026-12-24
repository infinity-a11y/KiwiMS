# Compounds entered by hand rather than imported from a vendor file.
#
# A screen does not always start from a vendor plate: a handful of compounds
# from a collaborator, or one more to follow up a hit, arrives as a list of
# names in an email. Two things are worth protecting. One is that the parser
# accepts what people actually paste -- a spreadsheet column, a comma list, a
# line with a trailing separator -- rather than only the tidy case. The other
# is that a second paste overlapping the first adds what is new instead of
# aborting on the UNIQUE (library_id, name) constraint and adding nothing.

box::use(
  app / logic / campaign_db[campaign_query, create_campaign_db],
  app / logic / campaign_import[add_compounds, parse_compound_list],
)

new_campaign_file <- function(name, envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  file <- file.path(dir, "c.kiwicamp")
  create_campaign_db(file, name = name, kiwims_version = "test")
  file
}

test_that("a pasted list is parsed the way people paste", {
  parsed <- parse_compound_list(paste(
    "BI-8925",
    "MLN-4760, C12H15Cl2NO3",
    "  Spaced-Out  ;  C6H6  ",
    "Tabbed\tC2H4",
    "Trailing-Separator,",
    "",
    "   ",
    sep = "\n"
  ))

  expect_equal(
    parsed$name,
    c("BI-8925", "MLN-4760", "Spaced-Out", "Tabbed", "Trailing-Separator")
  )
  # A name on its own, and a name with a separator but nothing after it, are
  # both "no formula" -- never the empty string, which annotate_compounds()
  # would try to weigh.
  expect_true(is.na(parsed$formula[[1]]))
  expect_true(is.na(parsed$formula[[5]]))
  expect_equal(parsed$formula[[2]], "C12H15Cl2NO3")
  expect_equal(parsed$formula[[3]], "C6H6")
  expect_equal(parsed$formula[[4]], "C2H4")
})

test_that("nothing pasted is an empty table, not an error", {
  for (empty in list("", "   \n\n  ", character(0), NULL)) {
    parsed <- parse_compound_list(empty)
    expect_equal(nrow(parsed), 0L)
    expect_named(parsed, c("name", "formula"))
  }
})

test_that("a character vector is taken as the lines it already is", {
  parsed <- parse_compound_list(c("A", "B, C2H4"))
  expect_equal(parsed$name, c("A", "B"))
  expect_equal(parsed$formula[[2]], "C2H4")
})

test_that("compounds entered by hand reach the campaign, with their masses", {
  db <- new_campaign_file("Manual")

  result <- add_compounds(db, parse_compound_list("BI-8925\nMLN-4760, C12H15Cl2NO3"))
  expect_equal(result, 2L)

  cmp <- campaign_query(db, "SELECT * FROM compound ORDER BY name")
  expect_equal(cmp$name, c("BI-8925", "MLN-4760"))
  # A formula is weighed; a bare name is not, and that is not an error.
  expect_equal(round(cmp$mw_monoiso[cmp$name == "MLN-4760"], 4), 291.0429)
  expect_true(is.na(cmp$mw_monoiso[cmp$name == "BI-8925"]))
})

test_that("a second paste adds what is new and nothing else", {
  db <- new_campaign_file("Overlap")
  add_compounds(db, parse_compound_list("A\nB\nC"))

  # The whole point of the dedupe: UNIQUE (library_id, name) would abort the
  # write on the first repeat, so an overlapping paste would add nothing and
  # report an error instead of adding the one new name.
  again <- add_compounds(db, parse_compound_list("B\nC\nD"))
  expect_equal(again, 1L)

  # Case is not a new compound either.
  same <- add_compounds(db, parse_compound_list("a\nD"))
  expect_equal(same, 0L)

  expect_setequal(
    campaign_query(db, "SELECT name FROM compound")$name,
    c("A", "B", "C", "D")
  )
  # One library, not one per paste.
  expect_equal(nrow(campaign_query(db, "SELECT * FROM compound_library")), 1L)
})

test_that("a paste that repeats itself adds each name once", {
  db <- new_campaign_file("Self repeat")
  result <- add_compounds(db, parse_compound_list("A\nA\na\nB"))
  expect_equal(result, 2L)
  expect_equal(nrow(campaign_query(db, "SELECT * FROM compound")), 2L)
})

test_that("compounds entered under a second library name stay apart", {
  db <- new_campaign_file("Two libraries")
  add_compounds(db, parse_compound_list("A"), library_name = "From Dana")
  add_compounds(db, parse_compound_list("A"), library_name = "From Kim")

  libs <- campaign_query(
    db, "SELECT name FROM compound_library ORDER BY name"
  )
  expect_equal(libs$name, c("From Dana", "From Kim"))
  # The same name in two libraries is two compounds: the UNIQUE constraint
  # is per library, because two collaborators' "A" need not be the same A.
  expect_equal(nrow(campaign_query(db, "SELECT * FROM compound")), 2L)
})

test_that("nothing to add is refused, with a message that says what is wrong", {
  db <- new_campaign_file("Refusals")

  expect_error(add_compounds(db, parse_compound_list("")), "no compounds")
  expect_error(add_compounds(db, NULL), "no compounds")
  expect_error(
    add_compounds(db, parse_compound_list("A"), library_name = "  "),
    "need a library"
  )
  # And nothing was written on the way to any of those.
  expect_equal(nrow(campaign_query(db, "SELECT * FROM compound_library")), 0L)
})

test_that("adding compounds is recorded in the campaign's own history", {
  db <- new_campaign_file("History")
  add_compounds(db, parse_compound_list("A\nB"))

  events <- campaign_query(
    db, "SELECT action FROM event_log WHERE action = 'compounds_added'"
  )
  expect_equal(nrow(events), 1L)

  # And a call that adds nothing does not claim it did.
  add_compounds(db, parse_compound_list("A"))
  expect_equal(
    nrow(campaign_query(
      db, "SELECT action FROM event_log WHERE action = 'compounds_added'"
    )),
    1L
  )
})
