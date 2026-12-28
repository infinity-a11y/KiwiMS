# The campaign module servers under a real Shiny session.
#
# The logic modules are tested on their own; this checks the wiring that only
# exists inside the module -- that the panels read the open campaign, that
# registering the analysis open in the Conversion tab reaches the database,
# and that none of it errors when nothing is open, which is the state every
# session starts in.
#
# Note: testServer evaluates its body inside the module server's environment,
# so a local called `path` here would be shadowed by the module's own `path`
# reactive. Campaign files are held in `db` for that reason.

box::use(
  app / logic / campaign_db[campaign_query, create_campaign_db],
  app / logic / campaign_import[add_target, import_library, prepare_library],
  app / logic / campaign_settings[
    campaign_auto_apply,
    campaign_set_auto_apply,
    campaign_settings_read,
    campaign_settings_write,
  ],
  app / logic / user_settings[
    active_settings_profile,
    DEFAULT_SETTINGS_PROFILE,
    get_default_user_settings,
    read_user_settings,
    save_user_settings,
  ],
  app / view / campaign_main,
  app / view / campaign_sidebar,
)

# renderUI gives testServer a list(html=, deps=), or NULL when it rendered
# nothing. Both are awkward to match against, so flatten to the markup.
ui_text <- function(x) {
  if (is.null(x)) {
    return("")
  }
  if (is.character(x)) {
    return(paste(x, collapse = ""))
  }
  if (is.list(x) && !is.null(x$html)) {
    return(paste(as.character(x$html), collapse = ""))
  }
  paste(as.character(x), collapse = "")
}

# The same shape conversion_sidebar_vars$result_list() returns.
fake_run <- function(compound = "Cmp1", ratio = 50) {
  params <- matrix(
    c(3e-5, 3e-6, NA, NA, 5e-7, 5e-8, NA, NA),
    nrow = 2, byrow = TRUE,
    dimnames = list(
      c("kinact", "KI"),
      c("Estimate", "Std. Error", "t value", "Pr(>|t|)")
    )
  )
  kobs <- data.frame(kobs = 4e-4, kobs_se = 5e-5, v = 1, plateau = 80)
  rownames(kobs) <- "100"

  list(
    hits_summary = data.frame(
      Sample = c("s1", "s2"),
      Replicate = "R1",
      Protein = "RACA",
      Compound = compound,
      `% Binding` = c(30, 60),
      binding = c(30, 60),
      `Conc. [nM]` = c(100, 100),
      `Time [min]` = c(10, 30),
      check.names = FALSE, stringsAsFactors = FALSE
    ),
    kinetics = stats::setNames(
      list(list(
        protein = "RACA",
        compound = compound,
        hits = data.frame(binding = c(30, 60)),
        binding_kobs_result = list(kobs_result_table = kobs),
        kinact_ki_result = list(
          Params = params,
          Ratio = c(Estimate = ratio, `Std. Error` = 5,
                    `t value` = NA_real_, `Pr(>|t|)` = NA_real_,
                    `CI 2.5%` = ratio * 0.8, `CI 97.5%` = ratio * 1.2),
          Status = "saturated", Model = "hyperbolic",
          Fit = list(n_points = 4L, n_concentrations = 1L),
          Warnings = list()
        )
      )),
      paste("RACA", compound, sep = " + ")
    )
  )
}

fake_conversion_vars <- function(run = NULL) {
  list(
    sidebar = list(
      result_list = shiny::reactive(run),
      peak_tolerance = shiny::reactive(3),
      max_multiples = shiny::reactive(4),
      hit_preference = shiny::reactive("stoichiometry")
    ),
    main = list(
      input_list = shiny::reactive(list(
        Samples_Table = data.frame(
          Sample = c("s1", "s2"), Replicate = "R1", Well = c("A1", "A2"),
          Protein = "RACA", Compound_1 = "Cmp1",
          Compound_Concentration = c(100, 100),
          Incubation_Time = c(10, 30),
          check.names = FALSE, stringsAsFactors = FALSE
        )
      )),
      decon_db_path = shiny::reactive(NULL)
    )
  )
}

# The committed demo campaign: three targets, two libraries, four
# experiments. Built by dev/seed-campaign.R.
demo_fixture <- function() {
  file.path(kiwims_app_root(), "dev", "fixtures", "demo-campaign.kiwicamp")
}

campaign_vars_for <- function(file, area = "overview") {
  refresh <- shiny::reactiveVal(0L)
  chosen <- shiny::reactiveVal(area)
  list(
    path = shiny::reactive(file),
    refresh = shiny::reactive(refresh()),
    # Which area the sidebar has selected. The main panel renders one area
    # at a time, so a test that wants a panel has to ask for it.
    area = shiny::reactive(chosen()),
    set_area = function(value) chosen(value),
    bump = function() refresh(shiny::isolate(refresh()) + 1L)
  )
}

new_campaign_file <- function(name, envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  file <- file.path(dir, "c.kiwicamp")
  create_campaign_db(file, name = name, kiwims_version = "test")
  file
}

test_that("the sidebar starts with no campaign open", {
  shiny::testServer(campaign_sidebar$server, {
    expect_equal(session$returned$path(), "")
  })
})

test_that("the main panel is quiet when no campaign is open", {
  shiny::testServer(
    campaign_main$server,
    args = list(campaign_vars = campaign_vars_for("")),
    {
      # The placeholder stands in for the panels, which req() out until a
      # campaign is open -- a silent error, which is how Shiny renders
      # nothing rather than an error the operator would see.
      expect_match(ui_text(output$no_campaign), "No campaign open")
      expect_error(output$panels, class = "shiny.silent.error")
      expect_equal(ui_text(output$register_ui), "")
    }
  )
})

test_that("the main panel reads an open campaign", {
  db <- new_campaign_file("Module test")

  shiny::testServer(
    campaign_main$server,
    args = list(campaign_vars = campaign_vars_for(db)),
    {
      expect_equal(ui_text(output$no_campaign), "")
      expect_true(nzchar(ui_text(output$panels)))
      expect_match(ui_text(output$target_detail), "No target yet")
      # No analysis is open, so the invitation rather than the button.
      expect_match(ui_text(output$register_ui), "Conversion tab")
    }
  )
})

test_that("registering the open analysis writes it to the campaign", {
  db <- new_campaign_file("Register test")
  conv <- fake_conversion_vars(fake_run("Cmp1", ratio = 50))

  shiny::testServer(
    campaign_main$server,
    args = list(
      campaign_vars = campaign_vars_for(db),
      conversion_sidebar_vars = conv$sidebar,
      conversion_main_vars = conv$main
    ),
    {
      # With an analysis open, the panel offers to add it.
      expect_match(ui_text(output$register_ui), "Add this analysis")

      session$setInputs(
        exp_name = "Plate 01",
        exp_date = "2026-12-20",
        exp_operator = "mf",
        exp_purpose = "primary",
        exp_instrument = "Synapt XS",
        exp_method = "C4 5 min",
        exp_buffer = "20 mM ammonium acetate",
        exp_notes = "",
        confirm_register = 1
      )

      ex <- campaign_query(db, "SELECT * FROM experiment")
      expect_equal(nrow(ex), 1L)
      expect_equal(ex$name, "Plate 01")
      expect_equal(ex$operator, "mf")
      expect_equal(ex$purpose, "primary")
      # The units come from the hits columns, not from the operator.
      expect_equal(ex$conc_unit, "nM")
      expect_equal(ex$time_unit, "min")
      # The settings the analysis ran with travel with it.
      expect_equal(ex$peak_tolerance, 3)
      expect_equal(ex$hit_preference, "stoichiometry")

      # The instrument was created once, by name.
      inst <- campaign_query(db, "SELECT * FROM instrument")
      expect_equal(nrow(inst), 1L)
      expect_equal(inst$name, "Synapt XS")
      expect_equal(ex$instrument_id, inst$instrument_id)

      kin <- campaign_query(db, "SELECT * FROM result_kinetics")
      expect_equal(nrow(kin), 1L)
      expect_equal(kin$compound, "Cmp1")
      # Declared per nM per min, stored per M per second.
      expect_equal(kin$ratio, 50 / (1e-9 * 60), tolerance = 1e-6)

      # And the panel now has a ranking to draw.
      expect_equal(nrow(ranking()), 1L)
      expect_equal(ranking()$compound, "Cmp1")
    }
  )
})

test_that("the same instrument name is not duplicated", {
  db <- new_campaign_file("Instrument test")
  conv <- fake_conversion_vars(fake_run("Cmp1"))

  shiny::testServer(
    campaign_main$server,
    args = list(
      campaign_vars = campaign_vars_for(db),
      conversion_sidebar_vars = conv$sidebar,
      conversion_main_vars = conv$main
    ),
    {
      session$setInputs(
        exp_name = "Plate 01", exp_date = "2026-12-20", exp_operator = "mf",
        exp_purpose = "primary", exp_instrument = "Synapt XS",
        exp_method = "", exp_buffer = "", exp_notes = "",
        confirm_register = 1
      )
      session$setInputs(exp_name = "Plate 02", confirm_register = 2)

      expect_equal(nrow(campaign_query(db, "SELECT * FROM experiment")), 2L)
      expect_equal(nrow(campaign_query(db, "SELECT * FROM instrument")), 1L)
    }
  )
})

test_that("the plan panel saves plates with their units and offers a sheet", {
  db <- new_campaign_file("Plan test")
  lib <- file.path(dirname(db), "lib.csv")
  writeLines(
    c("name,formula,mw",
      "ARS-1620,C23H20ClF2N3O2,443.12",
      "KIW-003,C12H9FO3S,252.03"),
    lib
  )
  import_library(db, prepare_library(lib, ext = "csv")$compounds,
                 name = "Pilot", vendor = "Acme")

  shiny::testServer(
    campaign_main$server,
    args = list(campaign_vars = campaign_vars_for(db)),
    {
      # Before anything is planned, the panel says where a sheet comes from.
      expect_match(ui_text(output$sheet_controls), "Save a plan")

      session$setInputs(
        plan_compounds = c("ARS-1620", "KIW-003"),
        plan_concs = "100, 500",
        plan_times = "10, 30",
        plan_conc_unit = "nM",
        plan_time_unit = "min",
        plan_reps = 1,
        plan_format = "96",
        save_plan = 1
      )

      w <- campaign_query(db, "SELECT * FROM plate_well")
      expect_true(nrow(w) > 0L)
      expect_true(all(w$conc_unit == "nM"))
      expect_true(all(w$time_unit == "min"))
      s <- w[w$role == "sample", ]
      expect_equal(s$conc_m, s$concentration * 1e-9)
      expect_equal(s$incubation_s, s$incubation * 60)

      # And now the sheet is on offer, listing the plate by its label.
      expect_match(ui_text(output$sheet_controls), "Plate sheet")
      expect_match(ui_text(output$sheet_controls), "Plate 01")
    }
  )
})

test_that("a target added through the module reaches the database", {
  db <- new_campaign_file("Target test")

  shiny::testServer(
    campaign_main$server,
    args = list(campaign_vars = campaign_vars_for(db)),
    {
      session$setInputs(
        tgt_name = "RACA",
        tgt_role = "primary",
        tgt_uniprot = "P00000",
        tgt_gene = "",
        tgt_mass = "1700",
        tgt_sequence = ">sp|P00000|RACA\nMKTCCAYK",
        save_target = 1
      )

      tg <- campaign_query(db, "SELECT * FROM target")
      expect_equal(nrow(tg), 1L)
      expect_equal(tg$name, "RACA")
      expect_equal(tg$uniprot, "P00000")
      # FASTA header stripped, sequence kept.
      expect_equal(tg$sequence, "MKTCCAYK")
      # Its cysteines were listed without being asked for.
      expect_equal(
        nrow(campaign_query(
          db, "SELECT * FROM target_residue WHERE aa = 'C'"
        )),
        2L
      )
      # And the target panel now shows it.
      expect_match(ui_text(output$target_detail), "RACA")
    }
  )
})

test_that("the settings panel reads the campaign and writes back to it", {
  # The settings store is resolved per call from LOCALAPPDATA, so pointing
  # it at a temporary folder keeps the test off the real one.
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  db <- new_campaign_file("Settings test")

  values <- get_default_user_settings()
  values$peak_tolerance <- 9
  campaign_settings_write(db, values)

  shiny::testServer(
    campaign_main$server,
    args = list(campaign_vars = campaign_vars_for(db, area = "settings")),
    {
      expect_true(nzchar(ui_text(output$panels)))
      expect_match(ui_text(output$settings_controls), "setting\\(s\\) differ")

      # Applying leaves the operator's own profile alone and activates one
      # named for the campaign.
      session$setInputs(apply_settings = 1)
      expect_identical(active_settings_profile(), "Campaign: Settings test")
      expect_equal(read_user_settings()$peak_tolerance, 9)
      expect_equal(
        read_user_settings(DEFAULT_SETTINGS_PROFILE)$peak_tolerance,
        get_default_user_settings()$peak_tolerance
      )

      # And with the session now matching, nothing is listed as differing.
      expect_match(ui_text(output$settings_controls), "match")

      # Taking from the session records what is active now.
      save_user_settings(list(max_multiples = 11), profile = "Campaign: Settings test")
      session$setInputs(store_settings = 1)
      expect_equal(campaign_settings_read(db)$max_multiples, 11)

      session$setInputs(settings_auto = TRUE)
      expect_true(campaign_auto_apply(db))
    }
  )
})

test_that("a campaign with no settings offers to take them, not to apply", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  db <- new_campaign_file("No settings")

  shiny::testServer(
    campaign_main$server,
    args = list(campaign_vars = campaign_vars_for(db, area = "settings")),
    {
      expect_match(ui_text(output$settings_controls), "no settings yet")
      # Applying nothing is a warning, not an error, and changes no profile.
      session$setInputs(apply_settings = 1)
      expect_identical(active_settings_profile(), DEFAULT_SETTINGS_PROFILE)
    }
  )
})

test_that("registering under different parameters is allowed but not silent", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  db <- new_campaign_file("Drift test")
  conv <- fake_conversion_vars(fake_run("Cmp1", ratio = 50))

  values <- get_default_user_settings()
  values$peak_tolerance <- 9
  campaign_settings_write(db, values)

  shiny::testServer(
    campaign_main$server,
    args = list(
      campaign_vars = campaign_vars_for(db, area = "results"),
      conversion_sidebar_vars = conv$sidebar,
      conversion_main_vars = conv$main
    ),
    {
      # fake_conversion_vars() reports the defaults, so the campaign's 9 Da
      # tolerance is what differs.
      expect_match(ui_text(output$register_ui), "Peak tolerance")
      expect_match(ui_text(output$register_ui), "Registering it is allowed")
      # The button is still there: a warning, never a block.
      expect_match(ui_text(output$register_ui), "Add this analysis")
    }
  )
})

test_that("creating a campaign records the settings it was set up with", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  folder <- withr::local_tempdir()

  shiny::testServer(campaign_sidebar$server, {
    # The folder normally arrives from the native picker; setting the
    # reactive it writes to is the same thing without the dialog.
    new_folder(folder)
    session$setInputs(
      new_name = "Setup test",
      new_objective = "",
      # The dialog is built from the Settings form (settings_form.R), so
      # the fields carry its ids rather than ids of the campaign's own.
      settings_peak_tol = 7,
      settings_max_mult = 6,
      settings_hit_pref = "mass_error",
      new_auto_apply = TRUE,
      create_campaign = 1
    )

    file <- file.path(folder, "Setup test.kiwicamp")
    expect_true(file.exists(file))
    expect_equal(session$returned$path(), file)

    stored <- campaign_settings_read(file)
    expect_equal(stored$peak_tolerance, 7)
    expect_equal(stored$max_multiples, 6)
    expect_identical(stored$hit_preference, "mass_error")
    # The rest came from the session rather than from the dialog.
    expect_equal(
      stored$deconv_minmz, get_default_user_settings()$deconv_minmz
    )

    # Asked for on creation, so it is both recorded and already in force.
    expect_true(campaign_auto_apply(file))
    expect_identical(active_settings_profile(), "Campaign: Setup test")
    expect_equal(read_user_settings()$peak_tolerance, 7)
  })
})

# The sidebar opens a campaign through the native file dialog, which no test
# can drive. Swapping folder_picker() for a reactive the test controls leaves
# everything downstream of it -- the observer under test -- untouched.
#
# A box module's own namespace is locked; the names it imported live one level
# up, in "imports:campaign_sidebar", and that environment is not.
with_stub_picker <- function(code) {
  env <- parent.env(environment(campaign_sidebar$server))
  original <- get("folder_picker", envir = env)
  picks <- shiny::reactiveVal(character())

  unlockBinding("folder_picker", env)
  assign(
    "folder_picker",
    function(input, session, id, ...) {
      if (identical(id, "open_campaign")) {
        shiny::reactive(picks())
      } else {
        shiny::reactive(character())
      }
    },
    envir = env
  )
  on.exit(assign("folder_picker", original, envir = env), add = TRUE)

  code(picks)
}

test_that("auto-apply on open applies, and only when the campaign asked for it", {
  # The one path that changes the operator's active analysis settings from a
  # plain file open. Everything it rests on is unit-tested; this covers the
  # observer wiring, where a dropped or inverted guard would be silent.
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  folder <- withr::local_tempdir()

  quiet <- file.path(folder, "quiet.kiwicamp")
  create_campaign_db(quiet, name = "Quiet", kiwims_version = "test")
  loud <- file.path(folder, "loud.kiwicamp")
  create_campaign_db(loud, name = "Loud", kiwims_version = "test")

  values <- get_default_user_settings()
  values$peak_tolerance <- 9
  for (f in c(quiet, loud)) campaign_settings_write(f, values)
  campaign_set_auto_apply(loud, TRUE)

  with_stub_picker(function(picks) {
    shiny::testServer(campaign_sidebar$server, {
      picks(quiet)
      session$flushReact()
      expect_equal(session$returned$path(), quiet)
      # Not asked for: the operator's own profile is still the active one.
      expect_identical(active_settings_profile(), DEFAULT_SETTINGS_PROFILE)

      picks(loud)
      session$flushReact()
      expect_equal(session$returned$path(), loud)
      expect_identical(active_settings_profile(), "Campaign: Loud")
      expect_equal(read_user_settings()$peak_tolerance, 9)
    })
  })
})

test_that("a campaign still opens when its settings cannot be applied", {
  # The settings store is a file too. If it cannot be written, the campaign
  # must still open: the switch that would stop it trying lives inside the
  # campaign, so an operator locked out of the file is locked out of the fix.
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  folder <- withr::local_tempdir()
  db <- file.path(folder, "c.kiwicamp")
  create_campaign_db(db, name = "Unwritable", kiwims_version = "test")
  campaign_settings_write(db, get_default_user_settings())
  campaign_set_auto_apply(db, TRUE)

  # A settings folder that is a file is the simplest way to make every write
  # to it fail, on any platform, without touching permissions.
  settings_dir <- file.path(Sys.getenv("LOCALAPPDATA"), "KiwiMS", "settings")
  dir.create(dirname(settings_dir), recursive = TRUE, showWarnings = FALSE)
  writeLines("not a folder", settings_dir)

  with_stub_picker(function(picks) {
    shiny::testServer(campaign_sidebar$server, {
      picks(db)
      # saveRDS() warns "cannot open compressed file" before it errors, and
      # the error is the point of this test. Muffled so the one deliberate
      # failure here does not show up as noise in the suite's warning count.
      suppressWarnings(session$flushReact())
      expect_equal(session$returned$path(), db)
    })
  })
})

test_that("the scores of a structure are saved to the sites", {
  # A straight chain with the residues of the sequence, one CA each and the
  # thiols the score is about
  sequence <- "MKTCCAYK"
  res3 <- c("MET", "LYS", "THR", "CYS", "CYS", "ALA", "TYR", "LYS")
  atom <- function(serial, name, res, i, y, element) {
    sprintf(
      "ATOM  %5d  %-3s %3s A%4d    %8.3f%8.3f%8.3f  1.00 20.00          %2s",
      serial, name, res, i, 3.8 * i, y, 0, element
    )
  }
  pdb <- c(
    vapply(1:8, function(i) atom(i, "CA", res3[i], i, 0, "C"), ""),
    atom(9L, "SG", "CYS", 4L, 2.8, "S"),
    atom(10L, "SG", "CYS", 5L, -2.8, "S"),
    "END"
  )
  db <- new_campaign_file("Score test")
  add_target(
    db, name = "RACA", sequence = sequence,
    structure = charToRaw(paste(pdb, collapse = "\n")),
    structure_format = "pdb", structure_source = "raca.pdb"
  )

  shiny::testServer(
    campaign_main$server,
    args = list(campaign_vars = campaign_vars_for(db, "target")),
    {
      session$flushReact()
      # Sites scores and stores in one step now: the button exists only
      # while a structure is unscored, and writes as it scores.
      session$setInputs(score_sites = 1)

      scored <- campaign_query(
        db, "SELECT position FROM target_residue WHERE score IS NOT NULL"
      )
      expect_equal(sort(scored$position), c(4L, 5L))
    }
  )
})

# A plot card's settings menu is only worth having if turning a number in it
# changes the plot. Each of these maps onto an argument the plot function
# already takes, so the test drives the module and counts what came out.
test_that("the result plots honour their settings menus", {
  skip_if_not(file.exists(demo_fixture()), "demo fixture not built")

  shiny::testServer(
    campaign_main$server,
    args = list(campaign_vars = campaign_vars_for(demo_fixture(), "results")),
    {
      session$setInputs(section = "Ranking")

      named <- function(n) {
        session$setInputs(kinact_label_n = n)
        built <- plotly::plotly_build(build_kinact_ki())
        pts <- Filter(function(tr) identical(tr$mode, "markers+text"),
                      built$x$data)
        sum(vapply(pts, function(tr) sum(nzchar(tr$text %||% "")), integer(1)))
      }
      expect_equal(named(5), 5)
      expect_equal(named(12), 12)

      series <- function(n) {
        session$setInputs(replicate_top_n = n)
        built <- plotly::plotly_build(build_replicate())
        length(Filter(function(tr) isTRUE(tr$showlegend %||% TRUE),
                      built$x$data))
      }
      expect_lte(series(6), 6)
      expect_gt(series(20), 6)

      # A compound shown in the ranking is a bar; fewer asked for, fewer bars
      bars <- function(n) {
        session$setInputs(rank_top_n = n)
        built <- plotly::plotly_build(build_rank())
        max(vapply(built$x$data, function(tr) length(tr$y %||% 0), integer(1)))
      }
      expect_lte(bars(8), 8)
      expect_gt(bars(25), 8)
    }
  )
})
