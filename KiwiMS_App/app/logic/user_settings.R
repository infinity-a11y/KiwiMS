# app/logic/user_settings.R
# Persistent key-value store for user preferences (LOCALAPPDATA/KiwiMS/settings/user_settings.rds)
# Settings live in named profiles; one of them ("Default") is always present.

box::use(
  app / logic / conversion_constants[kinetics_settings],
  app / logic / unidec_params[conf_values],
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
    # Values of further UniDec parameters saved as default, by their key in a
    # conf.dat (unidec_params.R)
    deconv_unidec = list(),
    deconv_keep_raw_output = FALSE,
    deconv_input_dir = "",
    deconv_output_dir = "",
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
    settings_version = 4L
  )
}

# Limits of the numbers above, as in the forms. Applied on reading, for values
# stored by a release that did not check them.
setting_limits <- list(
  peak_tolerance = c(0, 20),
  max_multiples = c(1, 20),
  deconv_startz = c(1, 200),
  deconv_endz = c(1, 200),
  deconv_minmz = c(1, 1e5),
  deconv_maxmz = c(1, 1e5),
  deconv_masslb = c(1, 2e6),
  deconv_massub = c(1, 2e6),
  deconv_time_start = c(0, 100),
  deconv_time_end = c(0, 100),
  deconv_peakwindow = c(1, 500),
  deconv_peakthresh = c(0, 1),
  deconv_massbins = c(0.1, 10)
)

# setting_limit(): the range one of them accepts, NULL when it is unbounded ----
#' @export
setting_limit <- function(key) {
  setting_limits[[key]]
}

within_limits <- function(s) {
  for (key in names(setting_limits)) {
    v <- s[[key]]
    if (is.numeric(v)) {
      s[[key]] <- pmin(pmax(v, setting_limits[[key]][1]), setting_limits[[key]][2])
    }
  }
  s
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

# The default output folder as stored before it was part of the profiles, NULL
# if there is none
shared_output_dir <- function() {
  file <- file.path(dirname(settings_path()), "default_dest_path.rds")
  if (!file.exists(file)) {
    return(NULL)
  }
  path <- tryCatch(suppressWarnings(readRDS(file))$path, error = function(e) NULL)
  if (is.character(path) && length(path) == 1L && !is.na(path)) path
}

# migrate_settings(): Bring settings saved by an older release up to date ----
# update_user_setting() saves the full merged list, so every default of the
# release that wrote the file was persisted for anyone who ever saved a
# setting, whether they chose it or not. When a default changes, the old value
# still sitting untouched in the file would override the new one; it is
# dropped so the new default applies. A value the operator changed is kept --
# though one that happens to equal the old default can't be told apart.
# The profile comes back stamped with the current settings_version, so each
# step runs only against settings written before it.
#   1. 0.7.5: the elution window takes effect. The never-applied 0.5-1.5 min
#      default is dropped (blank = the whole acquisition, as before).
#   2. Max charge 50 -> 100, peak threshold 0.07 -> 0.05.
#   3. The kinetics thresholds became settings. Older files carry no
#      kinetics_ key at all, so they pick the defaults up on merging; there is
#      nothing to drop, and the step only marks where they appeared.
#   4. The default output folder became a setting of the profile. It was one
#      for all profiles, in a file of its own, so each of them takes it over.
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
  if (version < 4L && is.null(stored$deconv_output_dir)) {
    stored$deconv_output_dir <- shared_output_dir()
  }

  stored$deconv_time_window_notice_seen <- NULL
  stored$deconv_time_window_applied <- NULL
  # The log folder is no longer a setting (logging.R)
  stored$log_dir <- NULL
  # The steps above have run, so the profile is current and has to say so
  # itself. A save writes every profile of the store back, the ones not being
  # saved exactly as migrated here: without the version, or with the old one,
  # the steps would run again on the next read and revert a value the operator
  # deliberately set back to an old default (a max charge of 50, say).
  stored$settings_version <- max(
    version,
    get_default_user_settings()$settings_version
  )
  stored
}

# Settings profiles ----
# The RDS holds either a bare settings list (every release up to 0.8.x) or
# list(profiles = <named settings lists>, active = <profile name>). A bare file
# is read as the always-present default profile, so an existing installation
# keeps its settings without a migration step of its own.
#' @export
DEFAULT_SETTINGS_PROFILE <- "Default"

# Value of the "Add new" entry of the profile list. Stored names are trimmed,
# so the leading space keeps it apart from every one of them.
#' @export
ADD_SETTINGS_PROFILE <- " add"
add_profile_label <- "Add new\u2026"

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

#' @export
bump_active_profile <- function() {
  active_profile_revision(isolate(active_profile_revision()) + 1L)
}

# A second counter, bumped by every save rather than only by a switch.
#
# The one above cannot do this job: it moves only when the active profile
# changes, and a save of the profile already active leaves it still. Two
# kinds of reader need the save itself. The forms that were built from the
# settings follow it field by field, writing back only the values that
# really changed, so an edit the operator has not saved yet survives; and a
# reader that is *comparing against* the saved settings, as the campaign's
# settings panel does, has to see the new values or it reports a match that
# is no longer true.
settings_revision <- reactiveVal(0L)

#' Reactive dependency on the stored settings, whichever profile they belong
#' to. For a reader that follows or compares against them rather than one
#' that is built from them once.
#' @export
settings_changed <- function() {
  settings_revision()
}

# The settings file as saved before the current one, see write_settings_store()
settings_backup_path <- function() {
  paste0(settings_path(), ".bak")
}

# read_settings_file(): What a settings file holds, NULL when it is no use ----
# NULL for a file that is missing or truncated, and for one that parses but
# holds something else than settings.
read_settings_file <- function(path) {
  # Guard with file.exists(): readRDS() emits a "cannot open compressed file"
  # warning before it errors, and the file is absent by definition until the
  # first setting is saved, so a fresh install would log it on every read.
  if (!file.exists(path)) {
    return(NULL)
  }
  raw <- tryCatch(suppressWarnings(readRDS(path)), error = function(e) NULL)
  is_named_list <- function(x) {
    is.list(x) && (!length(x) || (!is.null(names(x)) && all(nzchar(names(x)))))
  }
  if (!is_named_list(raw)) {
    return(NULL)
  }
  if ("profiles" %in% names(raw)) {
    profiles <- raw$profiles
    usable <- length(profiles) > 0L &&
      is_named_list(profiles) &&
      all(vapply(profiles, is_named_list, logical(1L)))
    if (!usable) {
      return(NULL)
    }
  }
  raw
}

# Set once an unreadable settings file has been reported: the store is read
# many times over a session, and one line in the log is enough
settings_file_reported <- new.env()
settings_file_reported$done <- FALSE

read_settings_store <- function() {
  path <- settings_path()
  raw <- read_settings_file(path)
  if (is.null(raw) && file.exists(path)) {
    raw <- read_settings_file(settings_backup_path())
    if (!settings_file_reported$done) {
      settings_file_reported$done <- TRUE
      message(
        "The settings file cannot be read; ",
        if (is.null(raw)) {
          "KiwiMS uses its default settings."
        } else {
          "KiwiMS uses the settings saved before it."
        }
      )
    }
  }
  if (is.null(raw)) {
    raw <- list()
  }
  store <- if ("profiles" %in% names(raw)) {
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

# Written to a file of its own and renamed over the settings file, so a crash
# or a full disk while saving leaves the last settings as they were. The file
# replaced is kept as one previous copy - unless it is the damaged one, which
# would take the place of the good copy read_settings_store() fell back to.
#
# R's file.rename() itself retries for some seconds while another program (a
# virus scanner) holds the file. If it stays held, overwriting it in place can
# still work, and the previous copy is there should that be cut short.
write_settings_store <- function(store) {
  path <- settings_path()
  if (!dir.exists(dirname(path))) {
    dir.create(dirname(path), recursive = TRUE)
  }
  tmp <- tempfile("user_settings_", tmpdir = dirname(path), fileext = ".tmp")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(store, tmp)
  # A full disk can cut the file short without an error, so it is read back
  if (is.null(read_settings_file(tmp))) {
    settings_not_saved("is the disk full?")
  }
  if (!is.null(read_settings_file(path))) {
    file.copy(path, settings_backup_path(), overwrite = TRUE)
  }
  if (
    !suppressWarnings(file.rename(tmp, path)) &&
      !suppressWarnings(file.copy(tmp, path, overwrite = TRUE))
  ) {
    settings_not_saved(path, " cannot be replaced.")
  }
  settings_revision(isolate(settings_revision()) + 1L)
  invisible(NULL)
}

# Within the app a failed save is told to the user and stops only the observer
# that saves, silently: an error leaving it would end the session, and with it
# the work on the page.
settings_not_saved <- function(...) {
  text <- paste0("The settings could not be saved: ", ...)
  if (is.null(shiny::getDefaultReactiveDomain())) {
    stop(text, call. = FALSE)
  }
  message(text)
  shinyWidgets::show_toast(
    title = "Settings not saved",
    text = text,
    type = "error",
    timer = 8000,
    timerProgressBar = TRUE
  )
  shiny::req(FALSE)
}

#' @export
list_settings_profiles <- function() {
  union(DEFAULT_SETTINGS_PROFILE, names(read_settings_store()$profiles))
}

#' Choices of the profile list: the default, the entry adding one, the others
#' @export
settings_profile_choices <- function() {
  profiles <- list_settings_profiles()
  stats::setNames(
    append(profiles, ADD_SETTINGS_PROFILE, 1),
    append(profiles, add_profile_label, 1)
  )
}

#' Why a typed profile name cannot be used, "" when it can. Compared without
#' case, as two names differing only there are easily confused in the list.
#' `renaming` is the profile being renamed, which may keep its own name.
#' @export
settings_profile_name_problem <- function(name, renaming = NULL) {
  name <- trimws(if (is.null(name)) "" else name)
  taken <- setdiff(list_settings_profiles(), renaming)
  if (!nzchar(name)) {
    "Enter a name"
  } else if (tolower(name) %in% tolower(taken)) {
    "Already in use"
  } else if (tolower(name) == tolower(add_profile_label)) {
    "Name is reserved"
  } else {
    ""
  }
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
    nzchar(settings_profile_name_problem(new, renaming = old))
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
  within_limits(utils::modifyList(get_default_user_settings(), stored))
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
  settings_revision(isolate(settings_revision()) + 1L)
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

# UniDec base configuration ----
# The settings above cover the dozen UniDec parameters the app's forms expose;
# UniDec itself is driven by a <name>_conf.dat holding its full parameter set.
# An operator who needs one of the remaining parameters supplies such a file,
# which is imported as the base configuration of every sample of a run before
# the app's own parameters are set on top of it (deconvolution_functions.R).
#
# It lives in its own folder rather than in the settings list because it is a
# file, and only one is ever kept: a new upload replaces it. Sanitised on the
# way in, so the file the worker imports is never the uploaded bytes.
#
# Resolved per call, for the same reason settings_path() is.
unidec_conf_dir <- function() {
  file.path(dirname(settings_path()), "unidec_conf")
}

# The keys UniDecConfig.config_import() reads (unidec/modules/unidecstructure.py
# of the shipped environment). Lines with any other key are dropped on upload:
# a conf.dat is untrusted input and UniDec would ignore them anyway.
# Deliberately left out of the list are the keys that name files -- "input",
# "output", "mfile", "manualfile", "kernel" -- since the app's own run layout
# provides those paths, and "doubledec", which is useless without the kernel
# file it needs: run_unidec() returns without deconvolving when it cannot open
# one, so a DoubleDec conf.dat would silently fail every sample.
unidec_conf_keys <- c(
  "CDScanCompress", "CDScanEnd", "CDScanStart", "CDprethresh", "CDres",
  "CDslope", "CDzbins", "FTapodize", "FTend", "FTflatten", "FTsmooth",
  "FTstart", "HTanalysistime", "HTcycleindex", "HTcylctime", "HTksmooth",
  "HTmaskn", "HTmaxscans", "HToutlb", "HToutub", "HTtimepad", "HTtimeshift",
  "HTwin", "HTxaxis", "accvol", "adductmass", "aggressive", "baselineflag",
  "beta", "ccsbins", "ccslb", "ccsub", "cmap", "csig", "datanorm",
  "demultiplexmode", "discreteplot", "dtsig", "endz",
  "filterwidth", "htbit", "integratelb", "integrateub", "intthresh",
  "isotopemode", "linflag", "massbins", "masslb", "massub", "maxdt", "maxmz",
  "mindt", "minmz", "molig", "msig", "mtabsig", "mzbins", "mzsig",
  "nativezlb", "nativezub", "noiseflag", "normthresh", "numit", "numz",
  "orbimode", "peakcmap", "peaknorm", "peakplotthresh", "peakshapeinflate",
  "peakthresh", "peakwindow", "plotsep", "poolflag", "psfun", "psig",
  "publicationmode", "rawflag", "reductionpercent", "smashflag", "smooth",
  "smoothdt", "spectracmap", "startz", "subbufdt", "subbuff", "subtype",
  "temp", "version", "zerolog", "zpsfn", "zzsig"
)

# sanitize_unidec_conf(): Keep only the lines UniDec can act on ----
# UniDec writes one "key value" pair per line and reads the value with
# string_to_value()/string_to_int() or as a bare word, so a genuine value is a
# single plain token. Everything else -- unknown keys, paths, quoted strings,
# anything with whitespace in it -- is dropped rather than passed on.
#' @export
sanitize_unidec_conf <- function(lines) {
  parts <- strsplit(trimws(lines), "[ \t]+")
  keep <- vapply(
    parts,
    function(p) {
      length(p) == 2L &&
        p[1] %in% unidec_conf_keys &&
        grepl("^[-+.0-9A-Za-z_]+$", p[2])
    },
    logical(1L)
  )
  vapply(parts[keep], paste, character(1L), collapse = " ")
}

# read_unidec_conf(): The usable lines of an uploaded conf.dat ----
# None when it is not one, or unreadable. A conf.dat is a few kB of text; anything far larger is refused
# before it is read into memory.
#' @export
read_unidec_conf <- function(src) {
  if (!file.exists(src) || file.size(src) > 1e6) {
    return(character(0))
  }
  tryCatch(
    sanitize_unidec_conf(readLines(src, warn = FALSE)),
    error = function(e) character(0)
  )
}

# unidec_conf_file(): Path of the active base configuration, "" if none ----
#' @export
unidec_conf_file <- function() {
  # all.files: an uploaded file may be named with a leading dot, which
  # list.files() leaves out by default - the run would then use UniDec's
  # defaults while the Settings modal reported the file as applied
  f <- list.files(
    unidec_conf_dir(),
    all.files = TRUE,
    no.. = TRUE,
    full.names = TRUE
  )
  if (length(f)) f[1] else ""
}

# stored_unidec_conf(): The active base configuration, NULL if none ----
#' @export
stored_unidec_conf <- function() {
  file <- unidec_conf_file()
  if (nzchar(file)) {
    list(name = basename(file), lines = readLines(file, warn = FALSE))
  }
}

# Counts the changes of the stored base configuration, for the settings and
# the deconvolution interface to follow each other
unidec_conf_revision <- reactiveVal(0L)

#' @export
unidec_conf_changed <- function() {
  unidec_conf_revision()
}

# save_unidec_conf(): Store an uploaded conf.dat as the base configuration ----
# Returns the stored path, or "" when the file holds nothing usable (not a
# conf.dat, or unreadable) so the caller can report it.
#' @export
save_unidec_conf <- function(src, name = basename(src)) {
  store_unidec_conf(read_unidec_conf(src), name)
}

#' @export
store_unidec_conf <- function(kept, name) {
  if (!length(kept)) {
    return("")
  }
  # What is saved last applies: single parameters saved before give way
  saved <- read_user_settings()$deconv_unidec
  if (any(names(saved) %in% names(conf_values(kept)))) {
    update_user_setting(
      "deconv_unidec",
      saved[!names(saved) %in% names(conf_values(kept))]
    )
  }
  unlink(unidec_conf_dir(), recursive = TRUE)
  dir.create(unidec_conf_dir(), recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(
    unidec_conf_dir(),
    gsub("[^A-Za-z0-9._-]", "_", basename(name))
  )
  writeLines(kept, dest)
  unidec_conf_revision(isolate(unidec_conf_revision()) + 1L)
  dest
}

#' @export
clear_unidec_conf <- function() {
  unlink(unidec_conf_dir(), recursive = TRUE)
  unidec_conf_revision(isolate(unidec_conf_revision()) + 1L)
}
