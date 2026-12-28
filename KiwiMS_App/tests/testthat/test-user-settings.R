# Unit tests for the persisted user settings.

box::use(
  app/logic/user_settings[
    ADD_SETTINGS_PROFILE,
    DEFAULT_SETTINGS_PROFILE,
    active_settings_profile,
    active_settings_profile_changed,
    delete_settings_profile,
    get_default_user_settings,
    list_settings_profiles,
    migrate_settings,
    read_user_settings,
    rename_settings_profile,
    sanitize_unidec_conf,
    save_unidec_conf,
    unidec_conf_file,
    update_user_setting,
    clear_unidec_conf,
    stored_unidec_conf,
    resolve_kinetics_settings,
    save_user_settings,
    set_active_settings_profile,
    settings_profile_choices,
    settings_profile_name_problem,
  ],
  app/logic/conversion_constants[hit_preference_rules, kinetics_settings],
)

# merged(): What read_user_settings() returns for a stored file ----
merged <- function(stored) {
  utils::modifyList(get_default_user_settings(), migrate_settings(stored))
}

test_that("the elution window defaults to the whole acquisition", {
  d <- get_default_user_settings()
  expect_true(is.na(d$deconv_time_start))
  expect_true(is.na(d$deconv_time_end))
})

test_that("max charge and peak threshold default to 100 and 0.05", {
  d <- get_default_user_settings()
  expect_equal(d$deconv_endz, 100)
  expect_equal(d$deconv_peakthresh, 0.05)
  # The max charge reaches the mass range at the lowest m/z
  expect_gte(d$deconv_endz, d$deconv_massub / d$deconv_minmz)
})

test_that("the preferred assignment defaults to the first rule", {
  d <- get_default_user_settings()
  expect_identical(d$hit_preference, names(hit_preference_rules)[1])
  # Settings saved before the option existed fall back to it
  expect_identical(merged(list(max_multiples = 3))$hit_preference, d$hit_preference)
})

test_that("the defaults carry the current settings version", {
  expect_identical(get_default_user_settings()$settings_version, 4L)
  # So a file saved now is not migrated again. Asserted on the merged result,
  # the form the application reads.
  d <- get_default_user_settings()
  expect_equal(merged(d), d)
})

# ---- Step 1: elution window -------------------------------------------------

test_that("the old 0.5-1.5 min default is dropped from pre-change settings", {
  # Earlier releases persisted 0.5-1.5 for everyone who saved any setting but
  # never applied it; keeping it now would silently narrow their runs.
  stored <- list(
    deconv_time_start = 0.5,
    deconv_time_end = 1.5,
    deconv_time_window_notice_seen = TRUE,
    deconv_peakthresh = 0.03
  )
  out <- migrate_settings(stored)
  expect_null(out$deconv_time_start)
  expect_null(out$deconv_time_end)
  expect_null(out$deconv_time_window_notice_seen)
  expect_equal(out$deconv_peakthresh, 0.03)
  expect_true(is.na(merged(stored)$deconv_time_start))
})

test_that("a window the operator changed survives the migration", {
  stored <- list(deconv_time_start = 0.6, deconv_time_end = 1.2)
  expect_equal(migrate_settings(stored)[names(stored)], stored)

  stored <- list(deconv_time_start = 0.5, deconv_time_end = 3)
  expect_equal(migrate_settings(stored)[names(stored)], stored)
})

test_that("a window saved after step 1 is left alone", {
  # The first 0.7.5 builds marked step 1 with deconv_time_window_applied; a
  # deliberately saved 0.5-1.5 behind that flag must not be cleared.
  stored <- list(
    deconv_time_start = 0.5,
    deconv_time_end = 1.5,
    deconv_time_window_applied = TRUE
  )
  out <- migrate_settings(stored)
  expect_equal(out$deconv_time_start, 0.5)
  expect_equal(out$deconv_time_end, 1.5)
  # The flag is superseded by settings_version
  expect_null(out$deconv_time_window_applied)

  stored$settings_version <- 1L
  stored$deconv_time_window_applied <- NULL
  expect_equal(migrate_settings(stored)$deconv_time_start, 0.5)
})

# ---- Step 2: max charge and peak threshold ----------------------------------

test_that("the old max charge and peak threshold defaults are dropped", {
  # A file written before step 2 holds 50 and 0.07 for everyone who saved any
  # setting; the new defaults must replace them.
  for (marker in list(list(), list(deconv_time_window_applied = TRUE), list(settings_version = 1L))) {
    stored <- c(list(deconv_endz = 50, deconv_peakthresh = 0.07, deconv_startz = 1), marker)
    out <- merged(stored)
    expect_equal(out$deconv_endz, 100)
    expect_equal(out$deconv_peakthresh, 0.05)
    expect_equal(out$deconv_startz, 1)
  }
})

test_that("a max charge or peak threshold the operator changed is kept", {
  stored <- list(deconv_endz = 60, deconv_peakthresh = 0.03)
  out <- merged(stored)
  expect_equal(out$deconv_endz, 60)
  expect_equal(out$deconv_peakthresh, 0.03)

  # Each value is judged on its own
  out <- merged(list(deconv_endz = 50, deconv_peakthresh = 0.1))
  expect_equal(out$deconv_endz, 100)
  expect_equal(out$deconv_peakthresh, 0.1)
})

test_that("50 and 0.07 saved after step 2 are left alone", {
  stored <- list(deconv_endz = 50, deconv_peakthresh = 0.07, settings_version = 2L)
  out <- merged(stored)
  expect_equal(out$deconv_endz, 50)
  expect_equal(out$deconv_peakthresh, 0.07)
})

test_that("a migrated file saved again keeps the new defaults", {
  # update_user_setting() writes the merged list back; reading that again must
  # not migrate anything a second time.
  once <- merged(list(deconv_endz = 50, deconv_peakthresh = 0.07, deconv_time_start = 0.5, deconv_time_end = 1.5))
  expect_identical(once$settings_version, 4L)
  expect_equal(merged(once), once)
})

# Base UniDec configuration ----

test_that("a conf.dat keeps only the lines UniDec can act on", {
  kept <- sanitize_unidec_conf(c(
    "version 6.0.5",
    "mzsig 0.85",
    "zzsig 1",
    "",
    "   peakwindow 40  ",
    "notaunidec key",      # unknown parameter
    "input C:/data/x.txt", # names a file
    "mfile C:/masses.txt", # names a file
    "cmap nipy_spectral; rm -rf", # value is not a plain token
    "kernel C:/k.txt",
    "smooth"               # no value
  ))
  expect_identical(
    kept,
    c("version 6.0.5", "mzsig 0.85", "zzsig 1", "peakwindow 40")
  )
})

test_that("doubledec is dropped along with the kernel file it needs", {
  # run_unidec() returns without deconvolving when doubledec is set and the
  # kernel file cannot be opened -- and the kernel line never survives.
  expect_identical(
    sanitize_unidec_conf(c("doubledec 1", "kernel C:/k.txt", "mzsig 0.85")),
    "mzsig 0.85"
  )
})

test_that("a file with nothing usable sanitises to nothing", {
  expect_length(sanitize_unidec_conf(c("", "hello world", "<html>")), 0)
})

test_that("saving a base configuration replaces single parameters saved before", {
  update_user_setting("deconv_unidec", list(mzsig = 2, numit = 50))
  src <- withr::local_tempfile(lines = c("mzsig 0.5", "zzsig 1"))
  save_unidec_conf(src, "a_conf.dat")
  expect_identical(read_user_settings()$deconv_unidec, list(numit = 50))
  expect_identical(stored_unidec_conf()$lines, c("mzsig 0.5", "zzsig 1"))
  clear_unidec_conf()
  expect_null(stored_unidec_conf())
})

test_that("a stored version is replaced by the current one", {
  # A file written by an older release carries that release's version. It must
  # not survive the merge: kept, every step below it would run again on every
  # read, so a value the operator set back to an old default would be reverted
  # for good.
  once <- merged(list(deconv_endz = 50, settings_version = 1L))
  expect_identical(once$settings_version, 4L)

  deliberate <- once
  deliberate$deconv_endz <- 50
  expect_equal(merged(deliberate)$deconv_endz, 50)
})

# ---- Step 3: kinetics thresholds --------------------------------------------

test_that("the kinetics thresholds keep the values they were fitted with", {
  d <- get_default_user_settings()
  expect_equal(d$kinetics_curvature_alpha, 0.05)
  expect_equal(d$kinetics_plateau_min_reached, 0.7)
  expect_equal(d$kinetics_plateau_max_spread, 10)
  expect_equal(d$kinetics_ki_max_rel_se, 0.5)
  expect_equal(d$kinetics_ki_max_over_conc, 2)
  expect_equal(d$kinetics_bootstrap_n, 999)
  expect_equal(d$kinetics_bootstrap_min_success, 0.8)
})

test_that("settings from before the thresholds existed pick up the defaults", {
  # Step 3 drops nothing: a file written by an older release carries no
  # kinetics_ key at all, so merging fills every one of them in.
  out <- merged(list(deconv_endz = 50, settings_version = 2L))
  d <- get_default_user_settings()
  for (key in grep("^kinetics_", names(d), value = TRUE)) {
    expect_equal(out[[key]], d[[key]])
  }
})

test_that("resolve_kinetics_settings applies the analyst's thresholds", {
  s <- merged(list(kinetics_curvature_alpha = 0.01, kinetics_bootstrap_n = 1999))
  ks <- resolve_kinetics_settings(s)
  expect_equal(ks$curvature_alpha, 0.01)
  expect_equal(ks$bootstrap_n, 1999)
  # Untouched thresholds keep their default, the fixed entries their constant
  expect_equal(ks$plateau_min_reached, 0.7)
  expect_identical(ks$bootstrap_seed, kinetics_settings$bootstrap_seed)
  expect_identical(ks$curve_points, kinetics_settings$curve_points)
})

test_that("an unusable stored threshold falls back to the built-in value", {
  # A hand-edited or truncated settings file must not break the fit
  ks <- resolve_kinetics_settings(
    list(kinetics_curvature_alpha = "x", kinetics_ki_max_rel_se = NA_real_)
  )
  expect_equal(ks$curvature_alpha, 0.05)
  expect_equal(ks$ki_max_rel_se, 0.5)
})

# ---- Limits -------------------------------------------------------------------

test_that("a stored value outside its limits is read as the limit", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  update_user_setting("max_multiples", 500)
  update_user_setting("deconv_massbins", 0)
  s <- read_user_settings()
  expect_equal(s$max_multiples, 20)
  expect_equal(s$deconv_massbins, 0.1)
  expect_true(is.na(s$deconv_time_start))
  expect_equal(s$peak_tolerance, 3)
})

# ---- Profiles ---------------------------------------------------------------

# write_legacy_settings(): a settings file as releases before profiles wrote it
write_legacy_settings <- function(stored) {
  d <- file.path(Sys.getenv("LOCALAPPDATA"), "KiwiMS", "settings")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  saveRDS(stored, file.path(d, "user_settings.rds"))
}

test_that("a settings file written before profiles loads as the default", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  write_legacy_settings(list(peak_tolerance = 7, deconv_minmz = 500))

  expect_identical(list_settings_profiles(), DEFAULT_SETTINGS_PROFILE)
  expect_identical(active_settings_profile(), DEFAULT_SETTINGS_PROFILE)
  expect_equal(read_user_settings()$peak_tolerance, 7)
  expect_equal(read_user_settings()$deconv_minmz, 500)
  # A pre-profile file is still carried up to the current version
  expect_identical(read_user_settings()$settings_version, 4L)
})

test_that("every profile takes over the output folder they used to share", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  write_legacy_settings(list(
    profiles = list(Default = list(settings_version = 3L), Other = list()),
    active = "Other"
  ))
  shared <- file.path(
    Sys.getenv("LOCALAPPDATA"), "KiwiMS", "settings", "default_dest_path.rds"
  )
  saveRDS(list(path = "C:/results", enabled = TRUE), shared)
  expect_identical(read_user_settings()$deconv_output_dir, "C:/results")

  # From then on it is the profile's own: cleared in one, kept in the other
  update_user_setting("deconv_output_dir", "")
  expect_identical(read_user_settings()$deconv_output_dir, "")
  expect_identical(
    read_user_settings(DEFAULT_SETTINGS_PROFILE)$deconv_output_dir,
    "C:/results"
  )

  # A damaged file is no folder
  write_legacy_settings(list())
  writeLines("x", shared)
  expect_identical(read_user_settings()$deconv_output_dir, "")
})

test_that("every profile is migrated, not just the active one", {
  # The store is migrated profile by profile, so a step that only ran for the
  # active profile would leave the others on their old values with no error --
  # silently, since nothing else checks a non-active profile.
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  old <- list(deconv_endz = 50, deconv_peakthresh = 0.07, settings_version = 1L)
  write_legacy_settings(
    list(
      profiles = list(Default = old, Other = old),
      active = DEFAULT_SETTINGS_PROFILE
    )
  )

  d <- get_default_user_settings()
  for (name in c(DEFAULT_SETTINGS_PROFILE, "Other")) {
    s <- read_user_settings(name)
    # Step 2 ran for this profile
    expect_equal(s$deconv_endz, 100)
    expect_equal(s$deconv_peakthresh, 0.05)
    # Step 3: no kinetics_ key was stored, so every one is the current default
    for (key in grep("^kinetics_", names(d), value = TRUE)) {
      expect_equal(s[[key]], d[[key]])
    }
    # The migration replaces the stored version with the current one, so the
    # steps do not run again -- the same for the active profile and the others
    expect_identical(s$settings_version, 4L)
  }
})

test_that("each profile is migrated on its own", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  # A pre-profile file is migrated as the default profile ...
  write_legacy_settings(list(deconv_endz = 50, deconv_peakthresh = 0.07))
  expect_equal(read_user_settings()$deconv_endz, 100)

  # ... and so is a profile written straight into the new store
  save_user_settings(list(deconv_endz = 50, deconv_peakthresh = 0.07), "Old")
  expect_equal(read_user_settings("Old")$deconv_peakthresh, 0.05)
})

test_that("saving a setting leaves the other profiles as they are (KIWI-153)", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  # Values equal to old defaults, but chosen with the current release
  chosen <- utils::modifyList(
    get_default_user_settings(),
    list(
      deconv_endz = 50,
      deconv_peakthresh = 0.07,
      deconv_time_start = 0.5,
      deconv_time_end = 1.5
    )
  )
  save_user_settings(chosen, "Instrument A")
  set_active_settings_profile(DEFAULT_SETTINGS_PROFILE)
  # Every save writes the whole store back; a migration replayed on it would
  # show at the latest after the second
  update_user_setting("peak_tolerance", 4)
  update_user_setting("peak_tolerance", 5)
  expect_equal(read_user_settings("Instrument A"), chosen)
})

test_that("an old profile is migrated once, whichever profile is saved", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  old <- list(deconv_endz = 50, deconv_peakthresh = 0.07, settings_version = 1L)
  write_legacy_settings(list(
    profiles = list(Default = old, Other = old),
    active = DEFAULT_SETTINGS_PROFILE
  ))
  update_user_setting("peak_tolerance", 4)
  expect_equal(read_user_settings("Other")$deconv_endz, 100)
  # Set back on purpose after the migration: kept from here on
  other <- read_user_settings("Other")
  other$deconv_endz <- 50
  save_user_settings(other, "Other")
  set_active_settings_profile(DEFAULT_SETTINGS_PROFILE)
  update_user_setting("peak_tolerance", 5)
  expect_equal(read_user_settings("Other")$deconv_endz, 50)
})

# ---- Damaged settings file (KIWI-182) ---------------------------------------

settings_file <- function() {
  file.path(Sys.getenv("LOCALAPPDATA"), "KiwiMS", "settings", "user_settings.rds")
}
truncate_settings <- function() {
  bytes <- readBin(settings_file(), "raw", n = file.size(settings_file()))
  writeBin(utils::head(bytes, length(bytes) %/% 2), settings_file())
}

test_that("a truncated settings file falls back to the copy before it", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  s <- get_default_user_settings()
  save_user_settings(utils::modifyList(s, list(peak_tolerance = 9)), "Intact")
  set_active_settings_profile(DEFAULT_SETTINGS_PROFILE)
  truncate_settings()

  suppressMessages({
    expect_setequal(
      list_settings_profiles(),
      c(DEFAULT_SETTINGS_PROFILE, "Intact")
    )
    expect_equal(read_user_settings("Intact")$peak_tolerance, 9)
    # Saving now must not put the damaged file in the place of the good copy
    update_user_setting("peak_tolerance", 4)
    truncate_settings()
    expect_equal(read_user_settings("Intact")$peak_tolerance, 9)
  })
  # Nothing left over beside the file and its one copy
  expect_setequal(
    list.files(dirname(settings_file())),
    c("user_settings.rds", "user_settings.rds.bak")
  )
})

test_that("a settings file that cannot be replaced does not end the session", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  skip_on_os(c("mac", "linux", "solaris"))
  update_user_setting("max_multiples", 4)
  # Windows neither renames over a read-only file nor writes to it
  path <- file.path(
    Sys.getenv("LOCALAPPDATA"), "KiwiMS", "settings", "user_settings.rds"
  )
  Sys.chmod(path, "0444")
  withr::defer(Sys.chmod(path, "0666"))

  after <- FALSE
  shiny::testServer(
    function(input, output, session) {
      shiny::observeEvent(input$save, {
        suppressWarnings(suppressMessages(update_user_setting("max_multiples", 5)))
        after <<- TRUE
      })
    },
    {
      session$setInputs(save = 1)
      expect_false(session$isClosed())
    }
  )
  # Nothing after the failed save runs, such as a "saved" message
  expect_false(after)
  expect_equal(read_user_settings()$max_multiples, 4)
})

test_that("a settings file of another shape reads as no settings", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  for (bad in list("text", 1:3, list(1, 2), NULL,
                   list(profiles = "x"), list(profiles = list(A = 1)),
                   list(profiles = list()))) {
    write_legacy_settings(bad)
    suppressMessages({
      expect_equal(read_user_settings(), get_default_user_settings())
      expect_identical(list_settings_profiles(), DEFAULT_SETTINGS_PROFILE)
    })
  }
  # And can be saved over
  suppressMessages(update_user_setting("peak_tolerance", 4))
  expect_equal(read_user_settings()$peak_tolerance, 4)
})

test_that("a base configuration named with a leading dot is used (KIWI-173)", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  expect_identical(unidec_conf_file(), "")
  src <- withr::local_tempfile(lines = "mzsig 0.85")
  stored <- save_unidec_conf(src, ".native_conf.dat")
  expect_identical(unidec_conf_file(), stored)
  expect_identical(readLines(unidec_conf_file()), "mzsig 0.85")
})

test_that("a fresh install starts with just the default profile", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  expect_identical(list_settings_profiles(), DEFAULT_SETTINGS_PROFILE)
  expect_equal(read_user_settings(), get_default_user_settings())
})

test_that("profiles round-trip and switching changes what is read", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  s <- get_default_user_settings()
  save_user_settings(utils::modifyList(s, list(peak_tolerance = 1)))
  save_user_settings(utils::modifyList(s, list(peak_tolerance = 9)), "Intact")

  # Saving under a name creates that profile and makes it active
  expect_setequal(
    list_settings_profiles(),
    c(DEFAULT_SETTINGS_PROFILE, "Intact")
  )
  expect_identical(active_settings_profile(), "Intact")
  expect_equal(read_user_settings()$peak_tolerance, 9)

  set_active_settings_profile(DEFAULT_SETTINGS_PROFILE)
  expect_equal(read_user_settings()$peak_tolerance, 1)
  # The other profile is untouched by the switch
  expect_equal(read_user_settings("Intact")$peak_tolerance, 9)
})

test_that("a profile switch signals the forms built from the settings", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  rev <- function() shiny::isolate(active_settings_profile_changed())
  save_user_settings(list(peak_tolerance = 9), "Intact")

  before <- rev()
  set_active_settings_profile(DEFAULT_SETTINGS_PROFILE)
  expect_false(identical(rev(), before))
  # Switching to the profile already active changes nothing
  before <- rev()
  set_active_settings_profile(DEFAULT_SETTINGS_PROFILE)
  expect_identical(rev(), before)
  # Deleting the active profile falls back, which is a switch too
  set_active_settings_profile("Intact")
  before <- rev()
  delete_settings_profile("Intact")
  expect_false(identical(rev(), before))
})

test_that("profiles are renamed and deleted, the default never", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  save_user_settings(list(peak_tolerance = 9), "Intact")

  expect_false(rename_settings_profile(DEFAULT_SETTINGS_PROFILE, "Other"))
  expect_false(rename_settings_profile("Intact", "  "))
  expect_false(rename_settings_profile("Intact", DEFAULT_SETTINGS_PROFILE))
  expect_false(delete_settings_profile(DEFAULT_SETTINGS_PROFILE))
  expect_false(delete_settings_profile("Missing"))
  expect_setequal(
    list_settings_profiles(),
    c(DEFAULT_SETTINGS_PROFILE, "Intact")
  )

  # Renaming the active profile keeps it active and keeps its values
  expect_true(rename_settings_profile("Intact", "Denatured"))
  expect_identical(active_settings_profile(), "Denatured")
  expect_equal(read_user_settings()$peak_tolerance, 9)

  # Deleting the active profile falls back to the default
  expect_true(delete_settings_profile("Denatured"))
  expect_identical(list_settings_profiles(), DEFAULT_SETTINGS_PROFILE)
  expect_identical(active_settings_profile(), DEFAULT_SETTINGS_PROFILE)
})

test_that("the entry adding a profile follows the default one", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  # A profile named like the entry's value is stored trimmed, so it stays apart
  save_user_settings(list(peak_tolerance = 9), ADD_SETTINGS_PROFILE)
  choices <- settings_profile_choices()
  expect_identical(unname(choices[1:2]), c(DEFAULT_SETTINGS_PROFILE, ADD_SETTINGS_PROFILE))
  expect_false(ADD_SETTINGS_PROFILE %in% list_settings_profiles())
  expect_false(anyDuplicated(choices) > 0)
})

test_that("unusable profile names are refused with a reason", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  save_user_settings(list(peak_tolerance = 9), "Intact")

  expect_match(settings_profile_name_problem(NULL), "Enter")
  expect_match(settings_profile_name_problem("  "), "Enter")
  expect_match(settings_profile_name_problem(" default "), "in use")
  expect_match(settings_profile_name_problem("intact"), "in use")
  expect_match(settings_profile_name_problem("add new\u2026"), "reserved")
  expect_identical(settings_profile_name_problem("Denatured"), "")

  # A profile being renamed may keep its own name, or change only its case
  expect_identical(settings_profile_name_problem("Intact", "Intact"), "")
  expect_true(rename_settings_profile("Intact", "intact"))
  expect_identical(active_settings_profile(), "intact")
})

# Each default of the Settings modal needs three parts that are written apart
# from each other: the input in the modal, the reset handler, and the branch in
# the save handler. "Sample rate" had only the reset, so the stored value could
# never be changed there (KIWI-127).
#
# The fields themselves now have a seam -- settings_analysis_sections() builds
# them for both the Settings dialog and the new-campaign dialog -- so they are
# checked by rendering them and looking for the input, rather than by grepping
# for the call that writes it. The save handler still lives inside main.R's
# server, so that half stays a source check.
test_that("every default the Settings modal resets has an input and is saved", {
  box::use(
    app / logic / deconvolution_ui[deconv_param_settings],
    app / logic / settings_form[settings_analysis_sections, settings_form],
    app / logic / unidec_params[unidec_params, unidec_values],
    app / logic / user_settings[get_default_user_settings],
  )

  ns <- shiny::NS("test")
  rendered <- function(mode) {
    paste(as.character(settings_analysis_sections(
      ns, settings_form(ns), get_default_user_settings(),
      unidec_values(list(), list()), mode = mode
    )), collapse = "")
  }
  # Both dialogs have to offer every analysis parameter: a campaign that
  # cannot settle one is not reproducible in it.
  for (mode in c("settings", "campaign")) {
    html <- rendered(mode)
    for (id in names(deconv_param_settings)) {
      expect_true(
        grepl(sprintf('"test-settings_%s"', id), html, fixed = TRUE),
        info = paste(id, "has no input in the", mode, "form")
      )
    }
    for (key in c("settings_peak_tol", "settings_max_mult",
                  "settings_hit_pref")) {
      expect_true(
        grepl(sprintf('"test-%s"', key), html, fixed = TRUE),
        info = paste(key, "has no input in the", mode, "form")
      )
    }
    # Every group of the further UniDec parameters is shown
    for (p in unidec_params) {
      expect_true(
        grepl(sprintf('"test-settings_ud_%s"', p$key), html, fixed = TRUE),
        info = paste(p$key, "has no input in the", mode, "form")
      )
    }
  }

  src <- paste(
    readLines(file.path(kiwims_app_root(), "app", "main.R"), warn = FALSE),
    collapse = "\n"
  )
  body_of <- function(pattern) {
    sub(
      paste0("(?s).*?", pattern, "(.*?)\n    \\}\\)?\n.*"),
      "\\1",
      src,
      perl = TRUE
    )
  }
  # Only the save handler counts as "read back": every key also has a
  # *_feedback renderUI that reads its input, so searching all of main.R would
  # pass even with the save branch deleted.
  save_body <- body_of("save_settings_fields <- function\\(profile = NULL\\) \\{")
  expect_match(
    body_of("fill_deconv <- function\\(s, unidec\\) \\{"),
    "names\\(deconv_param_settings\\)"
  )
  # The save handler reads the analysis fields through the shared reader, so
  # that it cannot fall behind the form that wrote them.
  expect_match(save_body, "settings_read_analysis\\(input")
})

# settings_read_analysis() is the other half of settings_analysis_sections():
# whatever the form puts on screen it has to take off again, or a campaign
# records a parameter the operator never set.
test_that("the settings form reads back every analysis field it builds", {
  box::use(
    app / logic / deconvolution_ui[deconv_param_settings],
    app / logic / kinetics_fields[kinetics_fields],
    app / logic / settings_form[settings_read_analysis],
    app / logic / user_settings[get_default_user_settings],
  )

  base <- get_default_user_settings()
  input <- list()
  for (id in names(deconv_param_settings)) {
    input[[paste0("settings_", id)]] <- 7
  }
  input$settings_peak_tol <- 1.25
  input$settings_max_mult <- 3
  input$settings_hit_pref <- "Lowest mass"
  for (f in kinetics_fields) {
    input[[paste0("settings_", f$key)]] <- 0.5
  }

  out <- settings_read_analysis(input, base)
  for (id in names(deconv_param_settings)) {
    expect_identical(
      out[[deconv_param_settings[[id]]]], 7,
      info = paste(id, "is not read back")
    )
  }
  expect_identical(out$peak_tolerance, 1.25)
  expect_identical(out$max_multiples, 3)
  for (f in kinetics_fields) {
    expect_identical(out[[f$key]], 0.5, info = paste(f$key, "is not read back"))
  }
  # Anything the form does not own is carried through untouched
  expect_identical(out$deconv_input_dir, base$deconv_input_dir)
})
