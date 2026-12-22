# app/logic/user_settings.R
# Persistent key-value store for user preferences (LOCALAPPDATA/KiwiMS/settings/user_settings.rds)
# Settings live in named profiles; one of them ("Default") is always present.

box::use(
  app / logic / conversion_constants[kinetics_settings],
  shiny[isolate, reactiveVal],
)

# Resolved per call, not once at load, so a test can point LOCALAPPDATA
# somewhere else without reloading the module.
settings_path <- function() {
  file.path(
    Sys.getenv("LOCALAPPDATA"),
    "KiwiMS",
    "settings",
    "user_settings.rds"
  )
}

#' @export
get_default_user_settings <- function() {
  list(
    peak_tolerance = 3,
    max_multiples = 4,
    # Rule picking the preferred reading of a peak one compound fits in more
    # than one way (conversion_constants$hit_preference_rules)
    hit_preference = "stoichiometry",
    deconv_startz = 1,
    # Max charge must reach max mass / min m/z (60,000 / 710 = 85): below that,
    # the high charge states of a large protein are forced onto wrong masses.
    # At 50, 44 kDa proteins (PROTwt, RACA) showed artifact peaks ~430 Da apart
    # and, over 10-60 kDa, fake half-mass peaks as the tallest; at 100 they were
    # gone, and proteins up to ~30 kDa gave identical peaks.
    deconv_endz = 100,
    deconv_minmz = 710,
    deconv_maxmz = 1100,
    deconv_masslb = 10000,
    deconv_massub = 60000,
    # Elution window [min]. Blank (NA) by default, which reads the whole
    # acquisition. No fixed window is safe across methods: on the test data
    # 0.5-1.5 min held the whole protein peak for the 1.4-min Waters runs but
    # clipped the 2-min runs (peak to ~1.7 min), selected no scans at all on a
    # run acquired from 1.4 min, and cut most of a 10-min Thermo gradient.
    deconv_time_start = NA_real_,
    deconv_time_end = NA_real_,
    deconv_peakwindow = 40,
    deconv_peaknorm = 2,
    # Peak threshold, relative to the tallest point of the mass spectrum. A peak
    # below it counts as zero, so binding snaps to 0 % (complex missed) or
    # 100 % (unbound missed). 0.07, the earlier default, had no documented
    # source (UniDec's own default is 0.1). Over the test corpus 0.05 removed
    # most of that clipping -- MLKL kinact/KI 334 -> 353 (357 at 0.03), COOB
    # fittable at all -- while raising the false-hit rate of decoy compounds by
    # at most 2.5 points; 0.03 raised it by up to 7 and added screen hits at
    # about the rate noise predicts.
    deconv_peakthresh = 0.05,
    deconv_massbins = 0.5,
    deconv_keep_raw_output = FALSE,
    deconv_input_dir = "",
    # Kinetics fitting thresholds (conversion_constants.R documents what each
    # one does). They are heuristic but conservative defaults, not constants of
    # the method, so the analyst can change them; resolve_kinetics_settings()
    # turns them back into the list the fit reads.
    kinetics_curvature_alpha = 0.05,
    kinetics_plateau_min_reached = 0.7,
    kinetics_plateau_max_spread = 10,
    kinetics_ki_max_rel_se = 0.5,
    kinetics_ki_max_over_conc = 2,
    kinetics_bootstrap_n = 999,
    kinetics_bootstrap_min_success = 0.8,
    # Version of the stored defaults; see migrate_settings().
    settings_version = 3L
  )
}

# The thresholds of kinetics_settings the analyst may change, without the
# kinetics_ prefix they carry in the settings file
kinetics_setting_names <- c(
  "curvature_alpha",
  "plateau_min_reached",
  "plateau_max_spread",
  "ki_max_rel_se",
  "ki_max_over_conc",
  "bootstrap_n",
  "bootstrap_min_success"
)

# The kinetics settings in force: the built-in list with the analyst's
# thresholds applied. Non-numeric or missing entries (a settings file written
# by hand, or one too old to carry the key) keep the built-in value.
#' @export
resolve_kinetics_settings <- function(s = read_user_settings()) {
  defaults <- get_default_user_settings()
  out <- kinetics_settings
  for (nm in kinetics_setting_names) {
    key <- paste0("kinetics_", nm)
    v <- s[[key]]
    out[[nm]] <- if (length(v) == 1L && is.numeric(v) && is.finite(v)) {
      v
    } else {
      defaults[[key]]
    }
  }
  out
}

# migrate_settings(): Bring settings saved by an older release up to date ----
# update_user_setting() saves the full merged list, so every default of the
# release that wrote the file was persisted for anyone who ever saved a
# setting, whether they chose it or not. When a default changes, the old value
# still sitting untouched in the file would override the new one; it is
# dropped so the new default applies. A value the operator changed is kept --
# though one that happens to equal the old default can't be told apart.
# settings_version comes in from the defaults on the next save, so each step
# runs only against files written before it.
#   1. 0.7.5: the elution window takes effect. The never-applied 0.5-1.5 min
#      default is dropped (blank = the whole acquisition, as before).
#   2. Max charge 50 -> 100, peak threshold 0.07 -> 0.05.
#   3. The kinetics thresholds became settings. Older files carry no
#      kinetics_ key at all, so they pick the defaults up on merging; there is
#      nothing to drop, and the step only marks where they appeared.
#' @export
migrate_settings <- function(stored) {
  version <- suppressWarnings(as.integer(stored$settings_version))
  if (!length(version) || is.na(version)) {
    # Files of the first 0.7.5 builds mark step 1 with a flag of their own
    version <- if (isTRUE(stored$deconv_time_window_applied)) 1L else 0L
  }
  is_old <- function(key, value) {
    identical(suppressWarnings(as.numeric(stored[[key]])), value)
  }

  if (version < 1L) {
    if (is_old("deconv_time_start", 0.5) && is_old("deconv_time_end", 1.5)) {
      stored$deconv_time_start <- NULL
      stored$deconv_time_end <- NULL
    }
  }
  if (version < 2L) {
    if (is_old("deconv_endz", 50)) {
      stored$deconv_endz <- NULL
    }
    if (is_old("deconv_peakthresh", 0.07)) {
      stored$deconv_peakthresh <- NULL
    }
  }

  stored$deconv_time_window_notice_seen <- NULL
  stored$deconv_time_window_applied <- NULL
  # The log folder is no longer a setting (logging.R)
  stored$log_dir <- NULL
  stored
}

# Settings profiles ----
# The RDS holds either a bare settings list (every release up to 0.8.x) or
# list(profiles = <named settings lists>, active = <profile name>). A bare file
# is read as the always-present default profile, so an existing installation
# keeps its settings without a migration step of its own.
#' @export
DEFAULT_SETTINGS_PROFILE <- "Default"

# The forms that feed a run (deconvolution, conversion sidebar) are built from
# read_user_settings(), a plain file read with no invalidation of its own, so
# switching the active profile would otherwise only repaint the settings modal
# and leave the next run on the old profile's values. Bumped whenever the
# active profile changes; one counter for the process, which serves a single
# local user.
active_profile_revision <- reactiveVal(0L)

#' Reactive dependency on the active profile. Call it inside a reactive context
#' (renderUI) to have that output rebuilt when the profile switches.
#' @export
active_settings_profile_changed <- function() {
  active_profile_revision()
}

bump_active_profile <- function() {
  active_profile_revision(isolate(active_profile_revision()) + 1L)
}

read_settings_store <- function() {
  # Guard with file.exists(): readRDS() emits a "cannot open compressed file"
  # warning before it errors, and tryCatch(error=) swallows only the error - the
  # warning still reaches the log. The file is absent by definition until the
  # first setting is saved, so a fresh install would log it on every read.
  path <- settings_path()
  raw <- if (file.exists(path)) {
    tryCatch(readRDS(path), error = function(e) list())
  } else {
    list()
  }
  store <- if (is.list(raw$profiles) && length(raw$profiles)) {
    raw
  } else {
    p <- list(raw)
    names(p) <- DEFAULT_SETTINGS_PROFILE
    list(profiles = p, active = DEFAULT_SETTINGS_PROFILE)
  }
  # Every profile is a settings list of its own, so each needs migrating
  store$profiles <- lapply(store$profiles, migrate_settings)
  if (!DEFAULT_SETTINGS_PROFILE %in% names(store$profiles)) {
    store$profiles[[DEFAULT_SETTINGS_PROFILE]] <- list()
  }
  if (!isTRUE(store$active %in% names(store$profiles))) {
    store$active <- DEFAULT_SETTINGS_PROFILE
  }
  store
}

write_settings_store <- function(store) {
  path <- settings_path()
  if (!dir.exists(dirname(path))) {
    dir.create(dirname(path), recursive = TRUE)
  }
  saveRDS(store, path)
}

#' @export
list_settings_profiles <- function() {
  names(read_settings_store()$profiles)
}

#' @export
active_settings_profile <- function() {
  read_settings_store()$active
}

#' @export
set_active_settings_profile <- function(name) {
  store <- read_settings_store()
  if (name %in% names(store$profiles)) {
    changed <- !identical(store$active, name)
    store$active <- name
    write_settings_store(store)
    if (changed) {
      bump_active_profile()
    }
  }
}

#' @export
rename_settings_profile <- function(old, new) {
  store <- read_settings_store()
  new <- trimws(new)
  bad <- identical(old, DEFAULT_SETTINGS_PROFILE) ||
    !old %in% names(store$profiles) ||
    !nzchar(new) ||
    new %in% names(store$profiles)
  if (bad) {
    return(FALSE)
  }
  names(store$profiles)[match(old, names(store$profiles))] <- new
  if (identical(store$active, old)) {
    store$active <- new
  }
  write_settings_store(store)
  TRUE
}

#' @export
delete_settings_profile <- function(name) {
  store <- read_settings_store()
  # The default profile is the fallback every other one falls back to
  if (
    identical(name, DEFAULT_SETTINGS_PROFILE) ||
      !name %in% names(store$profiles)
  ) {
    return(FALSE)
  }
  store$profiles[[name]] <- NULL
  was_active <- identical(store$active, name)
  if (was_active) {
    store$active <- DEFAULT_SETTINGS_PROFILE
  }
  write_settings_store(store)
  if (was_active) {
    bump_active_profile()
  }
  TRUE
}

#' @export
read_user_settings <- function(profile = NULL) {
  store <- read_settings_store()
  name <- if (is.null(profile)) store$active else profile
  stored <- store$profiles[[name]]
  if (is.null(stored)) {
    stored <- list()
  }
  # Drop any NA entries so they fall back to the built-in default rather than
  # overriding it (modifyList keeps NAs from stored, which would persist blanks).
  stored <- stored[
    !vapply(
      stored,
      function(v) length(v) == 1L && !is.null(v) && is.na(v),
      logical(1L)
    )
  ]
  utils::modifyList(get_default_user_settings(), stored)
}

#' @export
save_user_settings <- function(s, profile = NULL) {
  store <- read_settings_store()
  name <- trimws(if (is.null(profile)) store$active else profile)
  store$profiles[[name]] <- s
  # Saving under a name makes that profile the active one
  switched <- !identical(store$active, name)
  store$active <- name
  write_settings_store(store)
  if (switched) {
    bump_active_profile()
  }
}

#' @export
update_user_setting <- function(key, value) {
  s <- read_user_settings()
  s[[key]] <- value
  save_user_settings(s)
}

#' @export
clear_user_setting <- function(key) {
  s <- read_user_settings()
  s[[key]] <- get_default_user_settings()[[key]]
  save_user_settings(s)
}
