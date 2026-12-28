# The analysis settings a campaign carries.
#
# Two things are worth protecting. One is that a value survives the trip
# through JSON with the type it went in as -- a logical that comes back as
# the string "TRUE" runs the next analysis on the wrong kind of value, and
# nothing downstream notices. The other is that applying a campaign's
# settings never overwrites the operator's own: it writes a profile of the
# campaign's, which is what makes moving between campaigns reversible.

box::use(
  app / logic / campaign_db[campaign_meta_get, create_campaign_db],
  app / logic / campaign_settings,
  app / logic / user_settings[
    active_settings_profile,
    active_settings_profile_changed,
    DEFAULT_SETTINGS_PROFILE,
    get_default_user_settings,
    list_settings_profiles,
    read_user_settings,
    save_user_settings,
  ],
)

cse <- campaign_settings

new_campaign_file <- function(name, envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  file <- file.path(dir, "campaign.kiwicamp")
  create_campaign_db(file, name = name)
  file
}

test_that("a campaign without settings has no opinion", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  file <- new_campaign_file("Empty")

  expect_null(cse$campaign_settings_read(file))
  expect_false(cse$has_campaign_settings(file))
  expect_null(cse$campaign_settings_table(file))
  # Nothing to apply is not an error; it is a campaign written before this
  # existed, or one created on an older build.
  expect_false(cse$apply_campaign_settings(file))
})

test_that("opening does not apply settings unless that was asked for", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  file <- new_campaign_file("Quiet")

  expect_false(cse$campaign_auto_apply(file))
  cse$campaign_set_auto_apply(file, TRUE)
  expect_true(cse$campaign_auto_apply(file))
  cse$campaign_set_auto_apply(file, FALSE)
  expect_false(cse$campaign_auto_apply(file))
})

test_that("a value comes back as the type it went in as", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  file <- new_campaign_file("Types")

  values <- get_default_user_settings()
  values$peak_tolerance <- 5
  values$max_multiples <- 6L
  values$hit_preference <- "mass"
  values$deconv_keep_raw_output <- TRUE
  values$deconv_time_start <- NA_real_
  cse$campaign_settings_write(file, values)

  stored <- cse$campaign_settings_read(file)
  expect_equal(stored$peak_tolerance, 5)
  expect_true(is.numeric(stored$peak_tolerance))
  expect_equal(stored$max_multiples, 6L)
  expect_identical(stored$hit_preference, "mass")
  # JSON has no logical of its own that survives a round trip untyped, and
  # a "TRUE" here would be read as a path to keep raw output by anything
  # that tests it with isTRUE().
  expect_identical(stored$deconv_keep_raw_output, TRUE)
  expect_true(is.na(stored$deconv_time_start))
  expect_true(is.numeric(stored$deconv_time_start))
})

test_that("only the settings a campaign knows about are stored", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  file <- new_campaign_file("Snapshot")

  values <- get_default_user_settings()
  values$something_the_app_does_not_have <- "ignore me"
  cse$campaign_settings_write(file, values)

  stored <- cse$campaign_settings_read(file)
  expect_false("something_the_app_does_not_have" %in% names(stored))
  expect_true(all(names(stored) %in% names(get_default_user_settings())))
})

test_that("the table lists what differs, and nothing that agrees", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  file <- new_campaign_file("Differences")

  values <- get_default_user_settings()
  values$peak_tolerance <- 5
  values$hit_preference <- "mass"
  cse$campaign_settings_write(file, values)

  diffs <- cse$campaign_settings_table(file, current = get_default_user_settings())
  expect_equal(nrow(diffs), 2L)
  expect_setequal(
    diffs$Setting,
    c(cse$setting_label("peak_tolerance"), cse$setting_label("hit_preference"))
  )
  expect_equal(diffs$Campaign[diffs$Setting == "Peak tolerance [Da]"], "5")

  # A table of twenty-five rows that agree hides the two that do not, so a
  # matching session is an empty table rather than a full one.
  same <- cse$campaign_settings_table(file, current = values)
  expect_equal(nrow(same), 0L)
  expect_named(same, c("Setting", "Campaign", "Session"))

  all_rows <- cse$campaign_settings_table(
    file, current = values, only_differences = FALSE
  )
  expect_gt(nrow(all_rows), nrow(same))
})

test_that("applying writes the campaign's own profile and leaves yours alone", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  # 3.5, not the built-in default of 3, and a second profile of the
  # operator's own. read_settings_store() re-creates a missing "Default",
  # so a Default holding the default value cannot tell a preserved store
  # from one this call wiped and rebuilt.
  save_user_settings(list(peak_tolerance = 3.5), profile = DEFAULT_SETTINGS_PROFILE)
  save_user_settings(list(peak_tolerance = 7.5), profile = "Bench")
  file <- new_campaign_file("RACA fragments")

  values <- get_default_user_settings()
  values$peak_tolerance <- 9
  cse$campaign_settings_write(file, values)

  expect_true(cse$apply_campaign_settings(file))

  profile <- cse$campaign_profile_name("RACA fragments")
  expect_identical(profile, "Campaign: RACA fragments")
  expect_true(profile %in% list_settings_profiles())
  expect_identical(active_settings_profile(), profile)
  expect_equal(read_user_settings()$peak_tolerance, 9)

  # The operator's own profiles still hold what they put in them, which is
  # what makes switching back a matter of picking one again. Asserted on a
  # value the store would not invent and on the profile count, so wiping
  # the store and rebuilding it fails here instead of passing.
  expect_setequal(
    list_settings_profiles(),
    c(DEFAULT_SETTINGS_PROFILE, "Bench", profile)
  )
  expect_equal(read_user_settings(DEFAULT_SETTINGS_PROFILE)$peak_tolerance, 3.5)
  expect_equal(read_user_settings("Bench")$peak_tolerance, 7.5)
})

test_that("applying rebuilds the forms even when the profile is already active", {
  # The bug this pins: save_user_settings() bumps the revision the
  # Conversion and Deconvolution sidebars watch only when the active
  # profile's NAME changes. Applying a campaign that is already active --
  # the case after auto-apply on open, once the operator has edited a value
  # by hand -- wrote the file and left those forms showing the edited
  # values, so the next run was analysed under them while the toast said
  # the campaign's settings were in force.
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  file <- new_campaign_file("Already active")

  values <- get_default_user_settings()
  values$peak_tolerance <- 9
  cse$campaign_settings_write(file, values)

  shiny::reactiveConsole(TRUE)
  on.exit(shiny::reactiveConsole(FALSE), add = TRUE)

  before <- active_settings_profile_changed()
  expect_true(cse$apply_campaign_settings(file))
  first <- active_settings_profile_changed()
  expect_gt(first, before)

  # The second apply is the one that used to be a silent no-op: the
  # campaign's profile is already active, so nothing switched.
  expect_identical(active_settings_profile(), cse$campaign_profile_name("Already active"))
  expect_true(cse$apply_campaign_settings(file))
  expect_gt(active_settings_profile_changed(), first)
})

test_that("settings live in meta, so an older build can still open the file", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  file <- new_campaign_file("Compatibility")
  cse$campaign_settings_write(file, get_default_user_settings())

  # A key is what an older build ignores. A table, or a bumped schema
  # version, is what makes it refuse the file outright.
  expect_true(nzchar(campaign_meta_get(file, "settings_json")))
  expect_equal(campaign_meta_get(file, "schema_version"), "1")
})

test_that("every prompted key has a label an operator can read", {
  for (key in cse$prompted_settings()) {
    label <- cse$setting_label(key)
    expect_true(nzchar(label))
    expect_false(grepl("_", label, fixed = TRUE))
  }
})

# The campaign's history is the one place a mid-campaign parameter change is
# visible beside the experiments it moved, so the line it writes has to name
# what changed and what it changed from.

test_that("a settings change is described by label, from and to", {
  before <- get_default_user_settings()
  after <- before
  after$peak_tolerance <- 2.5
  after$hit_preference <- "mass"

  detail <- cse$settings_change_detail(before, after)
  expect_match(detail, "Peak tolerance", fixed = TRUE)
  expect_match(detail, "3", fixed = TRUE)
  expect_match(detail, "2.5", fixed = TRUE)
  expect_match(detail, "Preferred assignment", fixed = TRUE)
  # Labels, not keys: the history is read by whoever ran the campaign.
  expect_false(grepl("peak_tolerance", detail, fixed = TRUE))
})

test_that("no change describes itself as nothing at all", {
  values <- get_default_user_settings()
  expect_equal(cse$settings_change_detail(values, values), "")
  # The version counter moves on its own and is not a parameter.
  bumped <- values
  bumped$settings_version <- 99L
  expect_equal(cse$settings_change_detail(values, bumped), "")
})

test_that("a wholesale change is cut off rather than filling the column", {
  before <- get_default_user_settings()
  after <- before
  for (key in cse$prompted_settings()) {
    if (is.numeric(before[[key]])) {
      after[[key]] <- before[[key]] + 1
    }
  }
  detail <- cse$settings_change_detail(before, after, max_changes = 3L)
  expect_match(detail, "and \\d+ more")
  expect_lt(length(strsplit(detail, ";", fixed = TRUE)[[1]]), 6L)
})

test_that("every prompted key can be given a field", {
  for (key in cse$prompted_settings()) {
    spec <- cse$setting_field(key)
    expect_named(spec, c("min", "max", "step"))
    if (!identical(key, "hit_preference")) {
      expect_false(is.na(spec$min))
      expect_false(is.na(spec$max))
      expect_false(is.na(spec$step))
      expect_lt(spec$min, spec$max)
    }
  }
})

test_that("the prompted groups cover the prompted keys exactly", {
  from_groups <- unlist(lapply(cse$prompted_groups(), function(g) g$keys))
  expect_setequal(from_groups, cse$prompted_settings())
  expect_equal(length(from_groups), length(cse$prompted_settings()))
  # The first group has no title: it is the one shown without a disclosure.
  expect_null(cse$prompted_groups()[[1]]$title)
})

test_that("a kinetics threshold outside its bounds is refused", {
  expect_null(cse$setting_problem("kinetics_curvature_alpha", 0.05))
  expect_match(cse$setting_problem("kinetics_curvature_alpha", 1), "below 1")
  expect_match(cse$setting_problem("kinetics_bootstrap_n", 150.5),
               "whole number")
  # Deconvolution parameters are clamped on read, so they are not refused.
  expect_null(cse$setting_problem("peak_tolerance", 999))
})

test_that("an experiment's own snapshot reads back like the campaign's", {
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  values <- get_default_user_settings()
  values$peak_tolerance <- 4.5
  raw <- as.character(jsonlite::toJSON(
    values, auto_unbox = TRUE, na = "null", digits = NA
  ))
  parsed <- cse$settings_parse(raw)
  expect_equal(parsed$peak_tolerance, 4.5)
  expect_true(is.character(parsed$hit_preference))
  expect_null(cse$settings_parse(NA_character_))
  expect_null(cse$settings_parse(""))
  expect_null(cse$settings_parse("not json"))
})
