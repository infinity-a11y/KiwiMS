box::use(
  app / logic / campaign_db[campaign_query, create_campaign_db],
  app /
    logic /
    campaign_plan[
      campaign_progress,
      default_controls,
      plan_plates,
      plan_samples,
      plan_summary,
      plate_capacity,
      plate_dimensions,
      plate_matrix,
      plate_wells,
      save_plates,
    ],
)

new_campaign <- function(envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  path <- file.path(dir, "c.kiwicamp")
  create_campaign_db(path, name = "Plan test", kiwims_version = "test")
  path
}

test_that("plate geometry is right for the supported formats", {
  expect_equal(plate_capacity(96), 96L)
  expect_equal(plate_capacity(384), 384L)
  expect_equal(plate_dimensions(96)$rows, 8L)
  expect_equal(plate_dimensions(384)$cols, 24L)

  # 1536 would need two-letter rows, which validate_config() cannot read back.
  expect_error(plate_dimensions(1536), "96- and 384-well")
})

test_that("wells are filled down the columns, as a pipette moves", {
  w <- plate_wells(96)
  expect_equal(length(w), 96L)
  expect_equal(w[1:3], c("A1", "B1", "C1"))
  expect_equal(w[9], "A2")
  expect_equal(w[96], "H12")

  r <- plate_wells(96, order = "row")
  expect_equal(r[1:3], c("A1", "A2", "A3"))
})

test_that("plan_samples multiplies the design out", {
  s <- plan_samples(
    compounds = c("Cmp1", "Cmp2"),
    concentrations = c(100, 500),
    times = c(10, 30, 60),
    replicates = 2
  )
  # 2 compounds x 2 concentrations x 3 times x 2 replicates
  expect_equal(nrow(s), 24L)
  expect_setequal(unique(s$compound), c("Cmp1", "Cmp2"))
  expect_setequal(unique(s$replicate), c("R1", "R2"))
  expect_true(all(s$role == "sample"))

  # A compound's rows stay together and in ascending concentration.
  first <- s[s$compound == "Cmp1", ]
  expect_equal(first$concentration[1], 100)
  expect_true(all(diff(match(s$compound, unique(s$compound))) >= 0))
})

test_that("an incomplete design plans nothing rather than guessing", {
  expect_equal(nrow(plan_samples(character(0), 100, 10)), 0L)
  expect_equal(nrow(plan_samples("Cmp1", numeric(0), 10)), 0L)
  expect_equal(nrow(plan_samples("Cmp1", 100, numeric(0))), 0L)
})

test_that("plan_summary does the arithmetic that plans get wrong", {
  s <- plan_samples(
    compounds = paste0("Cmp", 1:4),
    concentrations = c(1, 2, 3, 4, 5),
    times = c(10, 30, 60),
    replicates = 2
  )
  # 4 x 5 x 3 x 2 = 120 samples. A 96-well plate carrying 4 controls holds
  # 92, so this is two plates and not one.
  expect_equal(nrow(s), 120L)
  sm <- plan_summary(s, format = 96)
  expect_equal(sm$samples, 120L)
  expect_equal(sm$controls_per_plate, 4L)
  expect_equal(sm$usable_per_plate, 92L)
  expect_equal(sm$plates, 2L)

  # The same design fits one 384-well plate.
  expect_equal(plan_summary(s, format = 384)$plates, 1L)
})

test_that("every plate carries its own controls", {
  s <- plan_samples(paste0("Cmp", 1:8), c(1, 2, 3, 4, 5), c(10, 30, 60), 2)
  layout <- plan_plates(s, format = 96)

  plates <- split(layout, layout$plate_index)
  expect_true(length(plates) > 1L)
  for (p in plates) {
    # A plate without a vehicle control cannot be quantified at all.
    expect_true(sum(p$role == "vehicle") == 2L)
    expect_true(sum(p$role == "positive") == 1L)
    # Controls take the first wells.
    expect_equal(p$well[1], "A1")
    expect_true(is.na(p$compound[1]))
    expect_true(nrow(p) <= 96L)
    expect_equal(anyDuplicated(p$well), 0L)
  }
})

test_that("a compound's series is not split across plates when it fits", {
  # Each compound needs 15 wells; a 96-well plate holds 92 usable, so six
  # compounds fit on one plate and the seventh starts the next -- but no
  # single compound should straddle the boundary.
  s <- plan_samples(paste0("Cmp", 1:8), c(1, 2, 3, 4, 5), c(10, 30, 60), 1)
  layout <- plan_plates(s, format = 96)

  samples <- layout[layout$role == "sample", ]
  per_compound <- tapply(samples$plate_index, samples$compound, function(x) {
    length(unique(x))
  })
  expect_true(all(per_compound == 1L))
})

test_that("a compound too big for one plate is split, not dropped", {
  # 200 samples for a single compound cannot fit a 96-well plate.
  s <- plan_samples("Big", seq_len(50), c(10, 30, 60, 90), 1)
  expect_equal(nrow(s), 200L)

  layout <- plan_plates(s, format = 96)
  samples <- layout[layout$role == "sample", ]
  expect_equal(nrow(samples), 200L)
  expect_true(length(unique(layout$plate_index)) >= 3L)
})

test_that("planning nothing returns an empty layout", {
  expect_equal(nrow(plan_plates(NULL, format = 96)), 0L)
  expect_equal(nrow(plan_plates(plan_samples(character(0), 1, 1))), 0L)
})

test_that("controls that would fill a plate are refused", {
  greedy <- data.frame(
    role = "vehicle", label = "DMSO", n = 96L, stringsAsFactors = FALSE
  )
  s <- plan_samples("Cmp1", 100, 10)
  expect_error(plan_plates(s, format = 96, controls = greedy), "controls alone")
})

test_that("a planned layout is written to the campaign and linked up", {
  path <- new_campaign()
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "INSERT INTO compound_library (name) VALUES ('Lib')")
  DBI::dbExecute(
    con, "INSERT INTO compound (library_id, name) VALUES (1, 'Cmp1')"
  )
  DBI::dbDisconnect(con)

  s <- plan_samples(c("Cmp1", "Cmp2"), c(100, 500), c(10, 30), 1)
  layout <- plan_plates(s, format = 96)
  ids <- save_plates(path, layout, format = 96)

  expect_equal(length(ids), 1L)
  expect_equal(nrow(campaign_query(path, "SELECT * FROM plate")), 1L)

  wells <- campaign_query(
    path, "SELECT * FROM plate_well ORDER BY well"
  )
  expect_equal(nrow(wells), nrow(layout))

  # Cmp1 is in the library and resolves; Cmp2 is not and still gets a well.
  linked <- campaign_query(
    path,
    "SELECT compound_name, compound_id FROM plate_well
      WHERE compound_name IS NOT NULL"
  )
  expect_equal(unique(linked$compound_id[linked$compound_name == "Cmp1"]), 1L)
  expect_true(all(is.na(linked$compound_id[linked$compound_name == "Cmp2"])))

  expect_error(save_plates(path, NULL), "nothing to save")
})

test_that("progress is counted in compounds, tested or not", {
  path <- new_campaign()
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "INSERT INTO compound_library (name) VALUES ('Lib')")
  for (i in 1:10) {
    DBI::dbExecute(
      con,
      "INSERT INTO compound (library_id, name) VALUES (1, ?)",
      params = list(paste0("Cmp", i))
    )
  }
  DBI::dbExecute(
    con,
    "INSERT INTO experiment (name, registered_utc) VALUES ('P1', '2026-01-01')"
  )
  # Cmp1 fitted; Cmp2 was screened and did nothing. Both are finished work.
  DBI::dbExecute(
    con,
    "INSERT INTO result_kinetics (experiment_id, protein, compound, ratio)
     VALUES (1, 'P', 'Cmp1', 50.0)"
  )
  DBI::dbExecute(
    con,
    "INSERT INTO result_kinetics (experiment_id, protein, compound, ratio)
     VALUES (1, 'P', 'Cmp2', NULL)"
  )
  DBI::dbDisconnect(con)

  pr <- campaign_progress(path)
  expect_equal(pr$library_compounds, 10L)
  expect_equal(pr$compounds_tested, 2L)
  expect_equal(pr$fits, 1L)
  expect_equal(pr$remaining, 8L)
  expect_equal(pr$percent, 20)
})

test_that("progress on an empty campaign does not divide by zero", {
  pr <- campaign_progress(new_campaign())
  expect_equal(pr$library_compounds, 0L)
  expect_true(is.na(pr$percent))
  expect_equal(pr$remaining, 0L)
})

test_that("plate_matrix lays a plate out as its physical grid", {
  s <- plan_samples("Cmp1", c(100, 500), c(10, 30), 1)
  layout <- plan_plates(s, format = 96)
  m <- plate_matrix(layout, format = 96)

  expect_equal(dim(m), c(8L, 12L))
  expect_equal(rownames(m)[1], "A")
  expect_equal(colnames(m)[12], "12")
  # Indexed by row letter and column number, not by well ID.
  # Controls take A1-D1 and show their label where they have no compound.
  expect_match(m["A", "1"], "DMSO")
  # The four samples follow them down the first column.
  expect_equal(m["E", "1"], "Cmp1")
  # Wells nothing was assigned to stay empty.
  expect_true(is.na(m["H", "12"]))
})
