# The analysis settings a campaign carries.
#
# Every experiment in a campaign is ranked against every other one, so they
# have to have been analysed the same way. A peak tolerance changed halfway
# through does not announce itself in the ranking; it just moves compounds.
# So the campaign stores the parameters it expects, and can hand them to the
# session that opens it.
#
# They live under a key in the campaign's `meta` table rather than in a
# table of their own, and the schema version is deliberately not bumped:
# migrate_campaign_db() refuses a file newer than the build opening it, so a
# bump would make every campaign written here unreadable on an older
# install. A meta key an older build has never heard of is ignored by it.
#
# Opening a campaign does not silently overwrite the operator's own
# settings. The campaign's values become a profile of their own, which the
# operator applies -- or has applied on open, if they asked for that when
# the campaign was created.

box::use(
  jsonlite[fromJSON, toJSON],
)

box::use(
  app / logic / campaign_db[campaign_info, campaign_meta_get,
                            campaign_meta_set],
  app / logic / kinetics_fields[kinetics_fields, kinetics_problem],
  app / logic / user_settings[bump_active_profile, get_default_user_settings,
                              migrate_settings, read_user_settings,
                              save_user_settings, setting_limit],
)

SETTINGS_KEY <- "settings_json"
AUTO_APPLY_KEY <- "settings_auto_apply"

# A campaign's profile is prefixed so it is recognisable in the settings
# list as belonging to a campaign rather than to the operator.
PROFILE_PREFIX <- "Campaign: "

# The settings a campaign settles when it is created, in the groups the
# dialog shows them in. What decides whether a peak is called a hit is asked
# for outright; deconvolution and the kinetics thresholds sit behind a
# disclosure, because a dialog opening on twenty-five fields is one nobody
# fills in honestly and their defaults are the session's own anyway.
# Folders, and anything else that cannot move a result, are recorded with
# the rest of the snapshot but never asked for.
PROMPTED_GROUPS <- list(
  list(title = NULL, keys = c(
    "peak_tolerance", "max_multiples", "hit_preference"
  )),
  list(title = "Deconvolution", keys = c(
    "deconv_startz", "deconv_endz", "deconv_minmz", "deconv_maxmz",
    "deconv_masslb", "deconv_massub", "deconv_peakwindow",
    "deconv_peakthresh", "deconv_massbins"
  )),
  list(title = "Binding kinetics", keys = vapply(
    kinetics_fields, function(f) f$key, character(1)
  ))
)

PROMPTED <- unlist(
  lapply(PROMPTED_GROUPS, function(g) g$keys),
  use.names = FALSE
)

# Step sizes of the numeric fields above. The bounds are not repeated here:
# they come from whoever already owns them -- setting_limit() for the
# deconvolution parameters, kinetics_fields for the thresholds -- so a limit
# has one place to be changed rather than two that can disagree.
PROMPTED_STEPS <- c(
  peak_tolerance = 0.1, max_multiples = 1,
  deconv_startz = 1, deconv_endz = 1, deconv_minmz = 1, deconv_maxmz = 1,
  deconv_masslb = 1, deconv_massub = 1, deconv_peakwindow = 1,
  deconv_peakthresh = 0.01, deconv_massbins = 0.1
)

kinetics_field <- function(key) {
  found <- Filter(function(f) identical(f$key, key), kinetics_fields)
  if (length(found)) found[[1]] else NULL
}

LABELS <- c(
  peak_tolerance = "Peak tolerance [Da]",
  max_multiples = "Max. stoichiometry",
  hit_preference = "Preferred assignment",
  deconv_startz = "Min. charge state",
  deconv_endz = "Max. charge state",
  deconv_minmz = "Lower range [m/z]",
  deconv_maxmz = "Upper range [m/z]",
  deconv_masslb = "Lower mass [Da]",
  deconv_massub = "Upper mass [Da]",
  deconv_peakwindow = "Detection window",
  deconv_peaknorm = "Peak normalization",
  deconv_peakthresh = "Peak threshold",
  deconv_massbins = "Sample rate [Da/bin]",
  deconv_keep_raw_output = "Keep UniDec output files",
  deconv_input_dir = "Default input folder",
  deconv_time_start = "Elution start [min]",
  deconv_time_end = "Elution end [min]",
  kinetics_curvature_alpha = "Curvature alpha",
  kinetics_plateau_min_reached = "Plateau reached",
  kinetics_plateau_max_spread = "Plateau spread [%]",
  kinetics_ki_max_rel_se = "KI max. relative SE",
  kinetics_ki_max_over_conc = "KI over highest conc.",
  kinetics_bootstrap_n = "Bootstrap refits",
  kinetics_bootstrap_min_success = "Bootstrap convergence"
)

# prompted_settings(): the keys offered when a campaign is created ----
#' @export
prompted_settings <- function() {
  PROMPTED
}

# prompted_groups(): the same keys, grouped as the dialog shows them ----
#' @export
prompted_groups <- function() {
  PROMPTED_GROUPS
}

# setting_field(): the bounds and step one prompted field needs ----
#' @export
setting_field <- function(key) {
  kin <- kinetics_field(key)
  if (!is.null(kin)) {
    return(list(min = kin$min, max = kin$max, step = kin$step))
  }
  limit <- setting_limit(key)
  list(
    min = if (length(limit)) limit[[1]] else NA,
    max = if (length(limit)) limit[[2]] else NA,
    step = unname(PROMPTED_STEPS[key])
  )
}

# setting_problem(): what is wrong with a prompted value, NULL if nothing ----
#
# Only the kinetics thresholds are checked. The deconvolution parameters are
# clamped to their limits every time they are read, so a value outside them
# costs nothing; a curvature alpha of 5 or a plateau fraction of 0 is
# carried into the fit exactly as given, so it is refused here instead.
#' @export
setting_problem <- function(key, value) {
  kin <- kinetics_field(key)
  if (is.null(kin)) {
    return(NULL)
  }
  kinetics_problem(kin, value)
}

# setting_label(): a key as it is shown to an operator ----
#' @export
setting_label <- function(key) {
  key <- as.character(key)
  out <- unname(LABELS[key])
  ifelse(is.na(out), gsub("_", " ", key), out)
}

# campaign_profile_name(): the settings profile a campaign owns ----
#' @export
campaign_profile_name <- function(name) {
  paste0(PROFILE_PREFIX, trimws(as.character(name)))
}

# coerce_like(): give a value back the type its default has ----
#
# JSON has one number type and no NA, so a value read back is matched to
# the type of its default. Without this a logical setting returns as the
# string "TRUE" and a numeric one as character, and the analysis quietly
# runs on the wrong kind of value.
coerce_like <- function(value, default) {
  if (is.logical(default)) {
    return(as.logical(value))
  }
  if (is.integer(default)) {
    return(as.integer(value))
  }
  if (is.numeric(default)) {
    return(as.numeric(value))
  }
  as.character(value)
}

# settings_snapshot(): the settings a campaign should record ----
#
# Taken whole rather than cherry-picked. Deconvolution parameters change the
# masses, the conversion parameters change what is called a hit, and the
# kinetics thresholds change which constants are reported separately -- all
# three move a ranking, so all three belong to the campaign.
#' @export
settings_snapshot <- function(values = read_user_settings()) {
  defaults <- get_default_user_settings()
  values[names(values) %in% names(defaults)]
}

# campaign_settings_write(): store a snapshot in the campaign ----
#' @export
campaign_settings_write <- function(path, values) {
  values <- settings_snapshot(values)
  campaign_meta_set(
    path, SETTINGS_KEY,
    as.character(toJSON(values, auto_unbox = TRUE, na = "null", digits = NA))
  )
  invisible(TRUE)
}

# settings_parse(): a stored snapshot, as settings ----
#
# The campaign's own snapshot and the one every experiment carries are
# written by the same code, so they are read by the same code: the
# experiment row is what says how that run was analysed, and it is worth no
# less than the campaign's when the two disagree.
#' @export
settings_parse <- function(raw) {
  if (is.null(raw) || !length(raw) || is.na(raw[1]) || !nzchar(raw[1])) {
    return(NULL)
  }
  stored <- tryCatch(
    fromJSON(raw, simplifyVector = TRUE),
    error = function(e) NULL
  )
  if (!is.list(stored) || !length(stored)) {
    return(NULL)
  }

  # The same migration the operator's own profiles go through: a campaign
  # written by an older build has older keys, and there is no reason for a
  # second set of rules about them.
  stored <- migrate_settings(stored)

  defaults <- get_default_user_settings()
  out <- defaults
  for (key in names(defaults)) {
    if (!key %in% names(stored)) {
      next
    }
    value <- stored[[key]]
    if (is.null(value) || !length(value)) {
      next
    }
    out[[key]] <- coerce_like(value, defaults[[key]])
  }
  out
}

# campaign_settings_read(): the campaign's own snapshot, or NULL ----
#
# A campaign written before this existed simply has no key, which reads as
# "no opinion" rather than as an error.
#' @export
campaign_settings_read <- function(path) {
  settings_parse(campaign_meta_get(path, SETTINGS_KEY))
}

# has_campaign_settings(): does this campaign carry any? ----
#' @export
has_campaign_settings <- function(path) {
  !is.null(campaign_settings_read(path))
}

# format_setting(): one value, as a line of a comparison table ----
format_setting <- function(value) {
  if (is.null(value) || !length(value)) {
    return("")
  }
  if (length(value) > 1L) {
    return(paste(format(value), collapse = ", "))
  }
  if (is.na(value)) {
    return("not set")
  }
  if (is.logical(value)) {
    return(if (value) "yes" else "no")
  }
  if (is.numeric(value)) {
    return(format(value, scientific = FALSE, trim = TRUE))
  }
  as.character(value)
}

same_setting <- function(a, b) {
  if (length(a) != length(b)) {
    return(FALSE)
  }
  if (is.numeric(a) && is.numeric(b)) {
    both_na <- is.na(a) & is.na(b)
    return(all(both_na | (!is.na(a) & !is.na(b) &
                            abs(as.numeric(a) - as.numeric(b)) < 1e-12)))
  }
  identical(as.character(a), as.character(b))
}

# settings_change_detail(): what changed between two snapshots, in a line ----
#
# For the campaign's own history. A parameter changed halfway through moves
# everything registered after it, and the app log is not where somebody
# looks when a ranking stops making sense -- the campaign's history is. Long
# lists are cut off rather than filling the column: the point of the line is
# that something changed and roughly what, not a full diff.
#' @export
settings_change_detail <- function(before, after, max_changes = 6L) {
  keys <- setdiff(union(names(before), names(after)), "settings_version")
  changed <- Filter(
    function(key) !same_setting(before[[key]], after[[key]]), keys
  )
  if (!length(changed)) {
    return("")
  }
  lines <- vapply(changed, function(key) {
    strtrim(sprintf(
      "%s: %s \u2192 %s", setting_label(key),
      format_setting(before[[key]]), format_setting(after[[key]])
    ), 80L)
  }, character(1), USE.NAMES = FALSE)
  if (length(lines) > max_changes) {
    lines <- c(
      lines[seq_len(max_changes)],
      sprintf("and %d more", length(lines) - max_changes)
    )
  }
  paste(lines, collapse = "; ")
}

# campaign_settings_table(): the campaign's settings beside the session's ----
#
# Only the rows that differ when `only_differences`, because a table of
# twenty-five rows that agree hides the two that do not.
#' @export
campaign_settings_table <- function(path, current = read_user_settings(),
                                    only_differences = TRUE) {
  stored <- campaign_settings_read(path)
  if (is.null(stored)) {
    return(NULL)
  }

  keys <- intersect(names(stored), names(current))
  keys <- setdiff(keys, "settings_version")
  rows <- lapply(keys, function(key) {
    a <- stored[[key]]
    b <- current[[key]]
    if (only_differences && same_setting(a, b)) {
      return(NULL)
    }
    data.frame(
      Setting = setting_label(key),
      Campaign = format_setting(a),
      Session = format_setting(b),
      stringsAsFactors = FALSE
    )
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) {
    return(data.frame(
      Setting = character(0), Campaign = character(0),
      Session = character(0), stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, rows)
}

# apply_campaign_settings(): make the campaign's settings the active ones ----
#
# Written as a profile of the campaign's own rather than over the operator's
# current one. save_user_settings() creates it, makes it active and bumps
# the revision the Conversion and Deconvolution sidebars watch, so the forms
# that feed the next run rebuild on their own.
#' @export
apply_campaign_settings <- function(path) {
  stored <- campaign_settings_read(path)
  if (is.null(stored)) {
    return(invisible(FALSE))
  }
  info <- campaign_info(path)
  save_user_settings(stored, profile = campaign_profile_name(info$name))
  # save_user_settings() bumps the revision the Conversion and Deconvolution
  # sidebars watch only when the active profile's *name* changes. Applying a
  # campaign that is already the active profile -- which is exactly the case
  # after auto-apply on open, when the operator has since edited a value by
  # hand and wants the campaign's back -- would otherwise write the file and
  # leave those forms showing the edited values, so the next run would be
  # analysed under them while the toast said the campaign's were in force.
  bump_active_profile()
  invisible(TRUE)
}

# campaign_auto_apply(): should opening this campaign apply them? ----
#
# Off unless the operator asked for it. Opening a file is not a request to
# change the settings every other tab runs on, and a silent change there is
# the kind that costs a day to find.
#' @export
campaign_auto_apply <- function(path) {
  value <- campaign_meta_get(path, AUTO_APPLY_KEY)
  isTRUE(as.logical(value))
}

#' @export
campaign_set_auto_apply <- function(path, value) {
  campaign_meta_set(
    path, AUTO_APPLY_KEY, if (isTRUE(value)) "TRUE" else "FALSE"
  )
  invisible(TRUE)
}
