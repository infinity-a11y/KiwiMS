box::use(
  app / logic / campaign_db[campaign_query, create_campaign_db],
  app /
    logic /
    campaign_register[
      register_experiment,
      si_factors,
      summarise_run,
      unregister_experiment,
    ],
)

# A result_list shaped exactly as the conversion module leaves it: one complex
# that fitted and saturated, one that was declared but never bound. Built by
# hand rather than by running a deconvolution, so the test says what the
# campaign reads out of the structure, not whether UniDec is installed.
fake_result <- function() {
  params <- matrix(
    c(
      0.002, 0.0003, NA, NA,
      500, 90, NA, NA
    ),
    nrow = 2, byrow = TRUE,
    dimnames = list(
      c("kinact", "KI"),
      c("Estimate", "Std. Error", "t value", "Pr(>|t|)")
    )
  )
  ratio <- c(
    Estimate = 4e-6, `Std. Error` = 5e-7,
    `t value` = NA_real_, `Pr(>|t|)` = NA_real_,
    `CI 2.5%` = 3e-6, `CI 97.5%` = 5e-6
  )
  kobs_table <- data.frame(
    kobs = c(0.0004, 0.0009),
    kobs_se = c(0.00005, 0.00008),
    v = c(1, 1),
    plateau = c(80, 85)
  )
  rownames(kobs_table) <- c("100", "500")

  hits_summary <- data.frame(
    Sample = c("s1", "s2", "s3"),
    Replicate = c("R1", "R1", "R2"),
    Protein = "RACA",
    Compound = c("Cmp1", "Cmp1", NA),
    `% Binding` = c(42.5, 61.0, NA),
    binding = c(42.5, 61.0, NA),
    `Conc. [nM]` = c(100, 500, 100),
    `Time [min]` = c(30, 30, 30),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  list(
    hits_summary = hits_summary,
    kinetics = list(
      "RACA + Cmp1" = list(
        protein = "RACA",
        compound = "Cmp1",
        hits = data.frame(binding = c(42.5, 61.0)),
        binding_kobs_result = list(kobs_result_table = kobs_table),
        kinact_ki_result = list(
          Params = params,
          Ratio = ratio,
          Status = "saturated",
          Model = "hyperbolic",
          Fit = list(n_points = 12L, n_concentrations = 2L),
          Warnings = list(
            list(code = "plateau_spread", title = "Plateaus differ",
                 detail = "80 % to 85 %")
          )
        )
      ),
      "RACA + Cmp2" = list(
        protein = "RACA",
        compound = "Cmp2",
        hits = NULL,
        binding_kobs_result = NULL,
        kinact_ki_result = NULL,
        reason = "No hits of Cmp2 in its samples"
      )
    )
  )
}

fake_sample_table <- function() {
  data.frame(
    Sample = c("s1", "s2", "s3"),
    Replicate = c("R1", "R1", "R2"),
    Well = c("A1", "A2", "A3"),
    Protein = "RACA",
    Compound_1 = c("Cmp1", "Cmp1", "Cmp2"),
    Compound_2 = c("Cmp2", NA, NA),
    `Compound_Concentration` = c(100, 500, 100),
    `Incubation_Time` = c(30, 30, 30),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

test_units <- c(Concentration = "nM", Time = "min")

new_campaign <- function(envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  path <- file.path(dir, "c.kiwicamp")
  create_campaign_db(path, name = "Register test", kiwims_version = "test")
  path
}

test_that("si_factors resolves the declared units", {
  f <- si_factors(c(Concentration = "nM", Time = "min"))
  expect_equal(f$conc, 1e-9)
  expect_equal(f$time, 60)
  expect_equal(f$conc_unit, "nM")

  # Unknown or absent units must not be guessed at.
  bad <- si_factors(c(Concentration = "furlongs", Time = "min"))
  expect_true(is.na(bad$conc))
  expect_equal(bad$time, 60)
  expect_true(is.na(si_factors(character(0))$conc))
})

test_that("summarise_run converts kinetics to SI", {
  s <- summarise_run(fake_result(), fake_sample_table(), test_units)

  fit <- s$kinetics[s$kinetics$compound == "Cmp1", ]
  expect_equal(nrow(fit), 1L)

  # kinact declared per minute -> per second
  expect_equal(fit$kinact, 0.002 / 60, tolerance = 1e-12)
  expect_equal(fit$kinact_se, 0.0003 / 60, tolerance = 1e-12)
  # KI declared in nM -> M
  expect_equal(fit$ki_m, 500e-9, tolerance = 1e-18)
  # kinact/KI declared per nM per minute -> per M per second
  expect_equal(fit$ratio, 4e-6 / (1e-9 * 60), tolerance = 1e-9)
  expect_equal(fit$ratio_ci_lo, 3e-6 / (1e-9 * 60), tolerance = 1e-9)
  expect_equal(fit$model, "hyperbolic")
  expect_equal(fit$n_concentrations, 2L)
  expect_equal(fit$max_binding, 61.0)
  expect_match(fit$warnings, "Plateaus differ")
})

test_that("a complex that never bound still gets a row", {
  s <- summarise_run(fake_result(), fake_sample_table(), test_units)

  # Dropping it would make the compound vanish from the campaign ranking as
  # though it had never been tested.
  expect_true("Cmp2" %in% s$kinetics$compound)
  cmp2 <- s$kinetics[s$kinetics$compound == "Cmp2", ]
  expect_equal(cmp2$fit_ok, 0L)
  expect_true(is.na(cmp2$ratio))
})

test_that("summarise_run converts k_obs and binding points", {
  s <- summarise_run(fake_result(), fake_sample_table(), test_units)

  expect_equal(nrow(s$kobs), 2L)
  expect_equal(sort(s$kobs$conc_m), c(100e-9, 500e-9), tolerance = 1e-12)
  # Picked by nearest value, not by ==: 100 * 1e-9 and 100e-9 need not be the
  # same double.
  lowest <- s$kobs[which.min(s$kobs$conc_m), ]
  expect_equal(lowest$kobs, 0.0004 / 60, tolerance = 1e-12)

  # Only rows that name a compound are binding observations.
  expect_equal(nrow(s$binding), 2L)
  expect_equal(unique(s$binding$compound), "Cmp1")
  expect_equal(sort(s$binding$incubation_s), c(1800, 1800))
})

test_that("summarise_run keeps the sample table, compounds collapsed", {
  s <- summarise_run(fake_result(), fake_sample_table(), test_units)

  expect_equal(nrow(s$samples), 3L)
  expect_equal(s$samples$compounds[1], "Cmp1, Cmp2")
  expect_equal(s$samples$compounds[2], "Cmp1")
  expect_equal(s$samples$conc_m[2], 500e-9, tolerance = 1e-18)
  expect_equal(s$samples$well, c("A1", "A2", "A3"))
})

test_that("summarise_run survives a run with no kinetics at all", {
  s <- summarise_run(list(hits_summary = NULL, kinetics = NULL), NULL, NULL)
  expect_equal(nrow(s$kinetics), 0L)
  expect_equal(nrow(s$kobs), 0L)
  expect_equal(nrow(s$binding), 0L)
  expect_equal(nrow(s$samples), 0L)
})

test_that("registering writes every table in one go", {
  path <- new_campaign()
  s <- summarise_run(fake_result(), fake_sample_table(), test_units)

  id <- register_experiment(path, s, list(
    name = "Plate 01",
    operator = "mf",
    run_date = "2026-12-20",
    purpose = "primary"
  ))
  expect_true(is.numeric(id) || is.integer(id))

  exp_row <- campaign_query(path, "SELECT * FROM experiment")
  expect_equal(nrow(exp_row), 1L)
  expect_equal(exp_row$name, "Plate 01")
  expect_equal(exp_row$conc_unit, "nM")
  expect_equal(exp_row$time_unit, "min")
  expect_equal(exp_row$n_samples, 3L)

  expect_equal(nrow(campaign_query(path, "SELECT * FROM result_kinetics")), 2L)
  expect_equal(nrow(campaign_query(path, "SELECT * FROM result_kobs")), 2L)
  expect_equal(nrow(campaign_query(path, "SELECT * FROM result_binding")), 2L)
  expect_equal(
    nrow(campaign_query(path, "SELECT * FROM experiment_sample")), 3L
  )

  # And the campaign records that it happened.
  ev <- campaign_query(
    path, "SELECT * FROM event_log WHERE action = 'experiment_registered'"
  )
  expect_equal(nrow(ev), 1L)
})

test_that("an experiment needs a name, and the same name twice is refused", {
  path <- new_campaign()
  s <- summarise_run(fake_result(), fake_sample_table(), test_units)

  expect_error(register_experiment(path, s, list(name = " ")), "needs a name")

  register_experiment(path, s, list(name = "Plate 01"))
  expect_error(
    register_experiment(path, s, list(name = "Plate 01")),
    "already in this campaign"
  )
  # The refusal must not have left a second experiment behind.
  expect_equal(nrow(campaign_query(path, "SELECT * FROM experiment")), 1L)
})

test_that("results resolve to library compounds where the names match", {
  path <- new_campaign()
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "INSERT INTO compound_library (name) VALUES ('Lib')")
  DBI::dbExecute(
    con,
    "INSERT INTO compound (library_id, name) VALUES (1, 'cmp1 ')"
  )
  DBI::dbDisconnect(con)

  s <- summarise_run(fake_result(), fake_sample_table(), test_units)
  register_experiment(path, s, list(name = "Plate 01"))

  kin <- campaign_query(
    path, "SELECT compound, compound_id FROM result_kinetics ORDER BY compound"
  )
  # "Cmp1" in the config is "cmp1 " in the library: matching has to ignore
  # case and padding, or a hand-typed config never links to its structures.
  expect_equal(kin$compound_id[kin$compound == "Cmp1"], 1L)
  expect_true(is.na(kin$compound_id[kin$compound == "Cmp2"]))
})

test_that("unregistering removes the run and everything it wrote", {
  path <- new_campaign()
  s <- summarise_run(fake_result(), fake_sample_table(), test_units)
  id <- register_experiment(path, s, list(name = "Plate 01"))

  unregister_experiment(path, id)

  expect_equal(nrow(campaign_query(path, "SELECT * FROM experiment")), 0L)
  expect_equal(nrow(campaign_query(path, "SELECT * FROM result_kinetics")), 0L)
  expect_equal(nrow(campaign_query(path, "SELECT * FROM result_kobs")), 0L)
  expect_equal(nrow(campaign_query(path, "SELECT * FROM result_binding")), 0L)
  expect_equal(
    nrow(campaign_query(path, "SELECT * FROM experiment_sample")), 0L
  )

  expect_error(unregister_experiment(path, id), "No such experiment")
})

test_that("an experiment declared in uM and seconds lands on the same scale", {
  path <- new_campaign()

  s_nm <- summarise_run(fake_result(), fake_sample_table(), test_units)
  register_experiment(path, s_nm, list(name = "nM plate"))

  # The identical numbers declared in uM and seconds are a thousand-fold
  # higher concentration and a sixtieth of the time, and must come out that
  # way -- this is the whole reason the database stores SI.
  s_um <- summarise_run(
    fake_result(), fake_sample_table(),
    c(Concentration = "\u03bcM", Time = "s")
  )
  register_experiment(path, s_um, list(name = "uM plate"))

  kin <- campaign_query(
    path,
    "SELECT e.name, k.ki_m, k.kinact FROM result_kinetics k
       JOIN experiment e USING (experiment_id)
      WHERE k.compound = 'Cmp1' ORDER BY e.name"
  )
  expect_equal(nrow(kin), 2L)
  nm <- kin[kin$name == "nM plate", ]
  um <- kin[kin$name == "uM plate", ]
  expect_equal(um$ki_m / nm$ki_m, 1000, tolerance = 1e-6)
  expect_equal(um$kinact / nm$kinact, 60, tolerance = 1e-6)
})
