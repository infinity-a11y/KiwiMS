# Taking things back out of a campaign, and correcting what is left in.
#
# A campaign accumulates for months and every other path only adds to it. The
# property worth protecting here is not that a row disappears -- SQL does that
# -- but that deleting a target or a compound never costs a measurement. The
# schema is built for it: result_* rows carry the protein and compound as
# plain text beside the key, and every foreign key from a table that holds a
# reading is ON DELETE SET NULL. These tests pin that down, because a later
# schema edit that quietly turned one of those into CASCADE would destroy data
# with no error anywhere.

box::use(
  app / logic / campaign_db[campaign_query, create_campaign_db],
  app / logic / campaign_import[
    add_compounds,
    add_target,
    remove_compounds,
    remove_library,
    remove_target,
    update_compound,
    update_target,
  ],
)

new_campaign_file <- function(name, envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  file <- file.path(dir, "c.kiwicamp")
  create_campaign_db(file, name = name, kiwims_version = "test")
  file
}

seeded <- function(envir = parent.frame()) {
  path <- new_campaign_file("remove", envir = envir)
  add_target(path, name = "MLKL", sequence = "MKTCCAYKLCK")
  add_compounds(
    path,
    data.frame(
      name = c("Afatinib", "Ibrutinib", "Osimertinib"),
      formula = c("C24H25ClFN5O3", "C25H24N6O2", "C28H33N7O2"),
      stringsAsFactors = FALSE
    ),
    library_name = "Covalent drugs"
  )
  path
}

test_that("removing a target takes its candidate sites with it", {
  path <- seeded()
  tid <- campaign_query(path, "SELECT target_id FROM target")$target_id[[1]]

  # The sequence has cysteines, so sites were listed on add.
  before <- campaign_query(
    path, "SELECT COUNT(*) AS n FROM target_residue"
  )$n[[1]]
  expect_gt(before, 0L)

  expect_equal(remove_target(path, tid), "MLKL")
  expect_equal(nrow(campaign_query(path, "SELECT * FROM target")), 0L)
  # ON DELETE CASCADE on target_residue.target_id.
  expect_equal(
    campaign_query(path, "SELECT COUNT(*) AS n FROM target_residue")$n[[1]],
    0L
  )
})

test_that("removing a library removes exactly its compounds", {
  path <- seeded()
  add_compounds(
    path,
    data.frame(name = "Keep-Me", formula = "C6H6", stringsAsFactors = FALSE),
    library_name = "Other library"
  )
  lib <- campaign_query(
    path,
    "SELECT library_id FROM compound_library WHERE name = 'Covalent drugs'"
  )$library_id[[1]]

  expect_equal(remove_library(path, lib), 3L)

  left <- campaign_query(path, "SELECT name FROM compound ORDER BY name")
  expect_equal(left$name, "Keep-Me")
  expect_equal(
    nrow(campaign_query(path, "SELECT * FROM compound_library")), 1L
  )
})

test_that("removing compounds leaves the library standing", {
  path <- seeded()
  ids <- campaign_query(
    path, "SELECT compound_id, name FROM compound ORDER BY name"
  )

  expect_equal(remove_compounds(path, ids$compound_id[1:2]), 2L)
  expect_equal(
    campaign_query(path, "SELECT name FROM compound")$name, "Osimertinib"
  )
  expect_equal(
    nrow(campaign_query(path, "SELECT * FROM compound_library")), 1L
  )
})

test_that("removing nothing is not an error and writes nothing", {
  path <- seeded()
  expect_equal(remove_compounds(path, integer(0)), 0L)
  expect_equal(remove_compounds(path, NA_integer_), 0L)
  expect_equal(
    campaign_query(path, "SELECT COUNT(*) AS n FROM compound")$n[[1]], 3L
  )
})

test_that("removing what is not there is refused by name", {
  path <- seeded()
  expect_error(remove_target(path, 999L), "No such target")
  expect_error(remove_library(path, 999L), "No such library")
})

test_that("a removal is written to the campaign's history", {
  path <- seeded()
  tid <- campaign_query(path, "SELECT target_id FROM target")$target_id[[1]]
  remove_target(path, tid)

  log <- campaign_query(
    path, "SELECT action, detail FROM event_log ORDER BY event_id"
  )
  expect_true("target_removed" %in% log$action)
})

test_that("editing a warhead recomputes the mass shift", {
  path <- seeded()
  row <- campaign_query(
    path,
    "SELECT compound_id, delta_mass_monoiso
       FROM compound WHERE name = 'Afatinib'"
  )

  update_compound(path, row$compound_id[[1]], warhead = "chloroacetamide")

  after <- campaign_query(
    path,
    "SELECT warhead, warhead_source, delta_formula, delta_mass_monoiso,
            delta_source
       FROM compound WHERE name = 'Afatinib'"
  )
  expect_equal(after$warhead, "chloroacetamide")
  expect_equal(after$warhead_source, "edited")
  # A chloroacetamide loses HCl on binding, so the adduct is lighter than the
  # compound -- the point of recomputing rather than leaving the old number.
  expect_true(!is.na(after$delta_mass_monoiso))
  expect_lt(after$delta_mass_monoiso, 485.2)
  expect_equal(after$delta_source, "warhead (edited)")
})

test_that("a hand-entered mass shift outranks the formula", {
  path <- seeded()
  id <- campaign_query(
    path, "SELECT compound_id FROM compound WHERE name = 'Ibrutinib'"
  )$compound_id[[1]]

  update_compound(path, id, warhead = "acrylamide",
                  delta_mass_monoiso = 123.456)

  after <- campaign_query(
    path,
    "SELECT delta_mass_monoiso, delta_source
       FROM compound WHERE name = 'Ibrutinib'"
  )
  expect_equal(after$delta_mass_monoiso, 123.456)
  expect_equal(after$delta_source, "entered by hand")
})

test_that("a target edit writes only the fields it was given", {
  path <- seeded()
  tid <- campaign_query(path, "SELECT target_id FROM target")$target_id[[1]]

  update_target(path, tid, list(uniprot = "Q8NB16", gene = "MLKL"))

  after <- campaign_query(
    path, "SELECT name, uniprot, gene, sequence FROM target"
  )
  expect_equal(after$uniprot, "Q8NB16")
  expect_equal(after$gene, "MLKL")
  expect_equal(after$name, "MLKL")
  # The sequence is not editable, so the sites listed against it stay true.
  expect_equal(after$sequence, "MKTCCAYKLCK")
})

test_that("a target edit ignores fields that are not editable", {
  path <- seeded()
  tid <- campaign_query(path, "SELECT target_id FROM target")$target_id[[1]]

  update_target(path, tid, list(sequence = "WRONG", structure = "WRONG"))

  expect_equal(
    campaign_query(path, "SELECT sequence FROM target")$sequence,
    "MKTCCAYKLCK"
  )
})

test_that("results outlive the compound they name", {
  # The property the whole feature rests on. A measurement must survive its
  # compound being deleted, because the ranking is the campaign's output and
  # a correction to the library must never silently drop a result.
  path <- seeded()
  id <- campaign_query(
    path, "SELECT compound_id FROM compound WHERE name = 'Afatinib'"
  )$compound_id[[1]]

  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "PRAGMA foreign_keys=ON")
  DBI::dbExecute(
    con,
    "INSERT INTO experiment (name, run_date, registered_utc)
     VALUES ('E1', '2026-01-01', '2026-01-01T00:00:00Z')"
  )
  eid <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[[1]]
  DBI::dbExecute(
    con,
    "INSERT INTO result_kinetics
       (experiment_id, protein, compound, compound_id, ratio)
     VALUES (?, 'MLKL', 'Afatinib', ?, 1234.5)",
    params = list(eid, id)
  )
  DBI::dbDisconnect(con)
  on.exit(NULL)

  remove_compounds(path, id)

  kept <- campaign_query(
    path,
    "SELECT compound, compound_id, ratio FROM result_kinetics"
  )
  expect_equal(nrow(kept), 1L)
  expect_equal(kept$compound, "Afatinib")
  expect_equal(kept$ratio, 1234.5)
  # The link is gone, the reading is not.
  expect_true(is.na(kept$compound_id))
})
