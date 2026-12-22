# Unit tests for the persisted user settings.

box::use(
  app/logic/user_settings[
    DEFAULT_SETTINGS_PROFILE,
    active_settings_profile,
    active_settings_profile_changed,
    delete_settings_profile,
    get_default_user_settings,
    list_settings_profiles,
    migrate_settings,
    read_user_settings,
    rename_settings_profile,
    save_user_settings,
    set_active_settings_profile,
  ],
  app/logic/conversion_constants[hit_preference_rules],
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
  expect_identical(get_default_user_settings()$settings_version, 2L)
  # So a file saved now is not migrated again
  d <- get_default_user_settings()
  expect_equal(migrate_settings(d), d)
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
  expect_equal(migrate_settings(stored), stored)

  stored <- list(deconv_time_start = 0.5, deconv_time_end = 3)
  expect_equal(migrate_settings(stored), stored)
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
  expect_identical(once$settings_version, 2L)
  expect_equal(merged(once), once)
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

# Each default of the Settings modal needs three parts that are written apart
# from each other: the input in the modal, the reset handler, and the branch in
# the save handler. "Sample rate" had only the reset, so the stored value could
# never be changed there (KIWI-127). Checked over the source because the modal
# lives inside main.R's server and has no seam to call.
test_that("every default the Settings modal resets has an input and is saved", {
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
  reset_body <- function(fn) {
    block <- body_of(paste0(fn, " <- function\\(\\) \\{"))
    unique(unlist(regmatches(
      block,
      gregexpr("settings_[A-Za-z0-9_]+", block)
    )))
  }
  # Only the save handler counts as "read back": every key also has a
  # *_feedback renderUI that reads its input, so searching all of main.R would
  # pass even with the save branch deleted.
  save_body <- body_of("shiny\\$observeEvent\\(input\\$save_settings, \\{")
  expect_match(save_body, "current\\$deconv_peakthresh")

  for (fn in c("do_reset_deconv", "do_reset_conv")) {
    keys <- reset_body(fn)
    expect_gt(length(keys), 0)
    for (key in keys) {
      expect_true(
        grepl(paste0('ns\\("', key, '"\\)'), src),
        info = paste(fn, key, "has no input in the modal")
      )
      expect_true(
        grepl(paste0("input\\$", key, "\\b"), save_body),
        info = paste(fn, key, "is never read back when saving")
      )
    }
  }
})
