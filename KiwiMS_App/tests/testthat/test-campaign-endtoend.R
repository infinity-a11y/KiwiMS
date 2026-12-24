# The whole campaign flow, from an empty file to a ranking.
#
# Each module has its own unit tests; this one checks they still fit together
# -- that a library imported on one screen resolves against results registered
# on another, and that the ranking comes out in the order the numbers say.

box::use(
  app / logic / campaign_db[campaign_counts, campaign_query, create_campaign_db],
  app / logic / campaign_import[add_target, import_library, prepare_library],
  app / logic / campaign_plan[campaign_progress, plan_plates, plan_samples,
                              save_plates],
  app / logic / campaign_plots[campaign_ranking],
  app / logic / campaign_register[register_experiment, summarise_run],
)

# A run result for one compound, with the kinetics the conversion module
# would have produced. `ratio` is in the declared units (per nM per min).
run_for <- function(compound, ratio, kinact = 3e-5, ki = 5e-7,
                    binding = 60) {
  params <- matrix(
    c(kinact, kinact / 10, NA, NA, ki, ki / 10, NA, NA),
    nrow = 2, byrow = TRUE,
    dimnames = list(
      c("kinact", "KI"),
      c("Estimate", "Std. Error", "t value", "Pr(>|t|)")
    )
  )
  kobs <- data.frame(kobs = c(4e-4, 9e-4), kobs_se = c(5e-5, 8e-5),
                     v = c(1, 1), plateau = c(80, 85))
  rownames(kobs) <- c("100", "500")

  list(
    hits_summary = data.frame(
      Sample = c("s1", "s2"),
      Replicate = c("R1", "R1"),
      Protein = "RACA",
      Compound = compound,
      `% Binding` = c(binding / 2, binding),
      binding = c(binding / 2, binding),
      `Conc. [nM]` = c(100, 500),
      `Time [min]` = c(30, 30),
      check.names = FALSE, stringsAsFactors = FALSE
    ),
    kinetics = setNames(
      list(list(
        protein = "RACA",
        compound = compound,
        hits = data.frame(binding = c(binding / 2, binding)),
        binding_kobs_result = list(kobs_result_table = kobs),
        kinact_ki_result = list(
          Params = params,
          Ratio = c(Estimate = ratio, `Std. Error` = ratio / 10,
                    `t value` = NA_real_, `Pr(>|t|)` = NA_real_,
                    `CI 2.5%` = ratio * 0.8, `CI 97.5%` = ratio * 1.2),
          Status = "saturated",
          Model = "hyperbolic",
          Fit = list(n_points = 8L, n_concentrations = 2L),
          Warnings = list()
        )
      )),
      paste("RACA", compound, sep = " + ")
    )
  )
}

sample_table_for <- function(compound) {
  data.frame(
    Sample = c("s1", "s2"),
    Replicate = "R1",
    Well = c("A1", "A2"),
    Protein = "RACA",
    Compound_1 = compound,
    Compound_Concentration = c(100, 500),
    Incubation_Time = c(30, 30),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

units_nm <- c(Concentration = "nM", Time = "min")

test_that("a campaign runs from empty file to ranked compounds", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "raca.kiwicamp")
  create_campaign_db(path, name = "RACA screen", kiwims_version = "test")

  # 1. The target.
  add_target(
    path, name = "RACA", uniprot = "P00000",
    sequence = "MKTCCAYKLLSWCGH", declared_masses = "1700"
  )
  expect_equal(campaign_counts(path)$targets, 1L)
  # Three cysteines in that sequence are listed as candidate sites.
  cys <- campaign_query(
    path, "SELECT * FROM target_residue WHERE aa = 'C'"
  )
  expect_equal(nrow(cys), 3L)

  # 2. The library.
  lib_file <- file.path(dir, "lib.csv")
  writeLines(
    c(
      "Compound Name,SMILES,Molecular Formula,Catalog ID",
      "Cmp1,C=CC(=O)Nc1ccccc1,C9H9NO,EN-1",
      "Cmp2,ClCC(=O)Nc1ccccc1,C8H8ClNO,EN-2",
      "Cmp3,C=CC(=O)NCC,C5H9NO,EN-3"
    ),
    lib_file
  )
  prep <- prepare_library(lib_file)
  expect_equal(nrow(prep$compounds), 3L)
  import_library(path, prep$compounds, name = "Covalent set",
                 vendor = "Enamine", source_file = lib_file)

  cmp <- campaign_query(path, "SELECT * FROM compound ORDER BY name")
  expect_equal(nrow(cmp), 3L)
  # The mass shift every one of them now carries is the number the experiment
  # config used to demand by hand.
  expect_true(all(cmp$delta_mass_monoiso > 0))
  expect_equal(cmp$delta_formula[cmp$name == "Cmp2"], "C8H7NO")

  # 3. The plan.
  samples <- plan_samples(cmp$name, c(100, 500), c(10, 30), replicates = 2)
  expect_equal(nrow(samples), 3L * 2L * 2L * 2L)
  save_plates(path, plan_plates(samples, format = 96), format = 96)
  expect_equal(campaign_counts(path)$plates, 1L)

  pr <- campaign_progress(path)
  expect_equal(pr$library_compounds, 3L)
  expect_equal(pr$compounds_tested, 0L)
  expect_equal(pr$remaining, 3L)

  # 4. Three runs come back, registered one at a time.
  register_experiment(
    path,
    summarise_run(run_for("Cmp1", 50), sample_table_for("Cmp1"), units_nm),
    list(name = "Plate 01", operator = "mf", run_date = "2026-12-01")
  )
  register_experiment(
    path,
    summarise_run(run_for("Cmp2", 900), sample_table_for("Cmp2"), units_nm),
    list(name = "Plate 02", operator = "mf", run_date = "2026-12-02")
  )
  register_experiment(
    path,
    summarise_run(run_for("Cmp3", 5), sample_table_for("Cmp3"), units_nm),
    list(name = "Plate 03", operator = "mf", run_date = "2026-12-03")
  )

  expect_equal(campaign_counts(path)$experiments, 3L)

  # 5. The compounds resolve back to the library they were imported from.
  kin <- campaign_query(
    path,
    "SELECT compound, compound_id, ratio FROM result_kinetics ORDER BY compound"
  )
  expect_equal(nrow(kin), 3L)
  expect_false(any(is.na(kin$compound_id)))

  # 6. And the ranking puts them in the order the rate constants say.
  fits <- campaign_query(
    path,
    "SELECT e.name AS experiment, k.protein, k.compound, k.compound_id,
            k.kinact, k.ki_m, k.ratio, k.ratio_se, k.max_binding, k.warnings
       FROM result_kinetics k JOIN experiment e USING (experiment_id)"
  )
  r <- campaign_ranking(fits)
  expect_equal(r$compound, c("Cmp2", "Cmp1", "Cmp3"))
  expect_true(all(diff(r$ratio) < 0))

  # 7. Progress has moved, and the history recorded every step.
  pr <- campaign_progress(path)
  expect_equal(pr$compounds_tested, 3L)
  expect_equal(pr$remaining, 0L)
  expect_equal(pr$percent, 100)

  actions <- campaign_query(
    path, "SELECT action FROM event_log ORDER BY event_id"
  )$action
  expect_true(all(c(
    "campaign_created", "target_added", "library_imported",
    "plates_planned", "experiment_registered"
  ) %in% actions))
  expect_equal(sum(actions == "experiment_registered"), 3L)
})

test_that("a compound measured twice is combined, not double-counted", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "repeat.kiwicamp")
  create_campaign_db(path, name = "Repeats", kiwims_version = "test")

  register_experiment(
    path,
    summarise_run(run_for("Cmp1", 50), sample_table_for("Cmp1"), units_nm),
    list(name = "Plate 01")
  )
  register_experiment(
    path,
    summarise_run(run_for("Cmp1", 70), sample_table_for("Cmp1"), units_nm),
    list(name = "Plate 02")
  )

  fits <- campaign_query(
    path,
    "SELECT e.name AS experiment, k.protein, k.compound, k.compound_id,
            k.kinact, k.ki_m, k.ratio, k.ratio_se, k.max_binding, k.warnings
       FROM result_kinetics k JOIN experiment e USING (experiment_id)"
  )
  expect_equal(nrow(fits), 2L)

  r <- campaign_ranking(fits)
  # One row, two experiments behind it, and the spread kept so the interface
  # can say how well supported the number is.
  expect_equal(nrow(r), 1L)
  expect_equal(r$n_experiments, 2L)
  expect_true(r$ratio_max > r$ratio_min)

  # The campaign counts one compound measured, not two.
  expect_equal(campaign_progress(path)$compounds_tested, 1L)
})
