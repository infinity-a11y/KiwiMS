# app/logic/unidec_params.R

# UniDec parameters beyond the twelve KiwiMS sets itself: editable with
# "Edit advanced settings", and written into the configuration a run imports
# (run_conf()). Each was checked to change the result of an intact-protein
# spectrum with the UniDec version shipped. Left out are the ones that did not
# (noiseflag, baselineflag, filterwidth, zpsfn), those without a documented
# meaning (aggressive, zerolog), and ion mobility, charge detection and plot
# settings; a configuration file can still set them.

number <- function(key, group, label, default, min, max, step, hint, whole = FALSE) {
  list(
    key = key,
    group = group,
    label = label,
    default = default,
    min = min,
    max = max,
    step = step,
    hint = hint,
    whole = whole
  )
}

choice <- function(key, group, label, default, choices, hint) {
  list(
    key = key,
    group = group,
    label = label,
    default = default,
    choices = choices,
    hint = hint
  )
}

on_off <- c("Off" = 0, "On" = 1)

# `key` as in a UniDec conf.dat, `default` UniDec's own. Each group is part of
# a card of the form (deconvolution_ui.R).
unidec_param_list <- list(
  number(
    "zzsig", "charge", "Charge smoothing", 1, 0, 100, 0.5,
    "How strongly neighbouring charge states of a mass are expected to have similar intensities."
  ),
  number(
    "adductmass", "charge", "Adduct mass [Da]", 1.007276467, -1000, 1000, 0.1,
    "Mass of the charge carrier, by default a proton."
  ),
  number(
    "molig", "mass", "Mass difference [Da]", 0, 0, 100000, 1,
    "Spacing the mass smoothing works on, e.g. the mass of a ligand."
  ),
  number(
    "msig", "mass", "Mass smoothing [Da]", 0, 0, 10000, 0.5,
    "Smooths between masses one mass difference apart, which favors evenly spaced masses, real or not; 0 = off."
  ),
  choice(
    "subtype", "mz", "Background", 2,
    c("Minimum" = 0, "Line" = 1, "Curve" = 2, "Constant" = 3),
    "Kind of background subtracted from the spectrum once an amount is set."
  ),
  number(
    "subbuff", "mz", "Background amount", 0, 0, 100000, 1,
    "Amount of background subtracted, by a measure that depends on its kind; 0 = none."
  ),
  number(
    "smooth", "scans", "Smoothing [points]", 0, 0, 1000, 1,
    "Gaussian smoothing of the m/z spectrum, in data points; 0 = none."
  ),
  number(
    "mzbins", "scans", "m/z bin size", 0, 0, 1000, 0.01,
    "Bin width in m/z; on the nonlinear m/z axis the number of data points merged into one. 0 keeps the measured points, which is much slower. Peaks narrower than 0.2 m/z need a smaller width than 0.02."
  ),
  number(
    "mzsig", "resolution", "Peak width [m/z]", 0.85, 0, 100, 0.05,
    "Expected full width at half maximum (FWHM) of a peak in the m/z spectrum."
  ),
  choice(
    "psfun", "resolution", "Peak shape", 0,
    c("Gaussian" = 0, "Lorentzian" = 1, "Split G/L" = 2),
    "Expected shape of a peak in the m/z spectrum."
  ),
  number(
    "numit", "resolution", "Max. iterations", 100, 1, 10000, 10,
    "The deconvolution stops earlier once it has converged.",
    whole = TRUE
  ),
  number(
    "psig", "assignment", "Point smoothing", 1, 0, 1000, 1,
    "How many neighbouring data points on each side are expected to have the same charge."
  ),
  number(
    "beta", "assignment", "Artifact suppression", 0, 0, 10000, 10,
    "Strength of the softmax that favors one charge per data point; 0 = off."
  ),
  number(
    "nativezlb", "assignment", "Native charge offset, low", -1000, -1000, 1000, 1,
    "Lowest charge allowed, relative to the charge expected of a native protein of that mass."
  ),
  number(
    "nativezub", "assignment", "Native charge offset, high", 1000, -1000, 1000, 1,
    "Highest charge allowed, relative to the charge expected of a native protein of that mass."
  ),
  choice(
    "isotopemode", "assignment", "Isotope distributions", 0,
    c("Off" = 0, "Monoisotopic mass" = 1, "Average mass" = 2),
    "Uses isotope distributions, for isotopically resolved spectra, and which mass is reported."
  ),
  choice(
    "orbimode", "assignment", "Charge scaling", 0, on_off,
    "Scales intensities by 1/z, as detectors that measure image charge (Orbitrap) see higher charges more strongly."
  ),
  choice(
    "linflag", "preparation", "m/z axis", 2,
    c(
      "Linear m/z" = 0,
      "Linear resolution" = 1,
      "Nonlinear" = 2,
      "Linear m/z, interpolated" = 3,
      "Linear resolution, interpolated" = 4
    ),
    "How the m/z bin size is applied. Nonlinear with a bin size of 0 is the axis UniDec uses by itself."
  ),
  number(
    "intthresh", "preparation", "Intensity threshold", 0, 0, 1e9, 0.01,
    "Data points below are left out; relative to the tallest while intensities are normalized."
  ),
  number(
    "reductionpercent", "preparation", "Data reduction [%]", 0, 0, 99, 1,
    "Removes this share of the data points, the least intense first."
  ),
  choice(
    "datanorm", "preparation", "Normalize intensities", 1, on_off,
    "Scales the m/z spectrum to a maximum of 1."
  ),
  number(
    "accvol", "preparation", "Acceleration voltage [kV]", 0, 0, 100, 0.1,
    "Corrects for the detector efficiency of a Q-ToF; 0 = no correction."
  ),
  choice(
    "poolflag", "spectrum", "m/z to mass", 2,
    c("Integrate" = 0, "Interpolate" = 1, "Smart" = 2),
    "How the m/z axis is transformed into the mass axis."
  ),
  choice(
    "rawflag", "spectrum", "Peaks of the spectrum", 0,
    c("Profile" = 0, "Centroid" = 1),
    "With the expected peak shape, or as the bare result of the deconvolution."
  ),
  number(
    "peakshapeinflate", "spectrum", "Peak width factor", 1, 0.1, 100, 0.1,
    "Widens the expected peak for the deconvolution only."
  ),
  choice(
    "normthresh", "spectrum", "Relative peak threshold", 1, on_off,
    "Whether the peak threshold is relative to the tallest peak."
  )
)
names(unidec_param_list) <- vapply(unidec_param_list, `[[`, "", "key")

#' @export
unidec_params <- unidec_param_list

#' @export
unidec_defaults <- lapply(unidec_param_list, `[[`, "default")

# The m/z axis and its bin size, which mean something only together. The form
# starts with an even axis of 0.02 m/z instead of UniDec's default, the measured
# points: 42 points across the default peak width of 0.85 m/z, and as fine as a
# 0.5 Da mass bin asks for at charge 25. The measured points of a time-of-flight
# file are 3 to 4 times as many, which makes the deconvolution 15 to 20 times
# slower for the same masses.
# One difference: a signal whose charge state lies right at an end of the m/z
# range comes out stronger than on the finer axis, so weak false peaks there can
# pass the peak threshold. They are weaker with 0.01, and move with the range.
#' @export
unidec_axis <- list(linflag = 0, mzbins = 0.02)

# The parameters above that the lines of a conf.dat set, as named list
#' @export
conf_values <- function(lines) {
  parts <- strsplit(trimws(lines), "[ \t]+")
  parts <- parts[lengths(parts) == 2]
  values <- stats::setNames(
    lapply(parts, function(p) suppressWarnings(as.numeric(p[2]))),
    vapply(parts, `[`, "", 1)
  )
  values <- values[
    names(values) %in% names(unidec_params) & !is.na(unlist(values))
  ]
  # As UniDec reads it: a negative amount is a curved background
  if (isTRUE(values$subbuff < 0)) {
    values$subbuff <- abs(values$subbuff)
    values$subtype <- values$subtype %||% 2
  }
  # A bin size without its axis, or the reverse, is meant for UniDec's default
  axis <- names(unidec_axis)
  if (any(axis %in% names(values))) {
    values[axis] <- utils::modifyList(unidec_defaults[axis], values[axis])
  }
  values
}

# The value of every parameter in the form: what it starts with, unless one of
# the lists in `...` has it; later lists go first
#' @export
unidec_values <- function(...) {
  axis <- names(unidec_axis)
  # One of the two alone, see conf_values()
  start <- if (!any(axis %in% unlist(lapply(list(...), names)))) unidec_axis
  recorded_values(start, ...)
}

# The value of every parameter of a run, from its record of those changed from
# UniDec's default (changed_values()); later lists go first
#' @export
recorded_values <- function(...) {
  values <- unidec_defaults
  for (set in list(...)) {
    known <- intersect(names(set), names(values))
    values[known] <- lapply(set[known], as.numeric)
  }
  values
}

# The parameters to save as default: of `values`, those that differ from `base`,
# the m/z axis and its bin size only together
#' @export
saved_values <- function(values, base) {
  keep <- !mapply(identical, values, base[names(values)])
  axis <- names(values) %in% names(unidec_axis)
  keep[axis] <- any(keep[axis])
  values[keep]
}

# Those that differ from UniDec's default
#' @export
changed_values <- function(values) {
  values[!mapply(identical, values, unidec_defaults[names(values)])]
}

# Settings UniDec knows but unidecr does not have: a run with one of them must
# not start, as its result would ignore it. NULL if there is none.
#' @export
unidec_engine_problem <- function(values) {
  missing <- c(isotopemode = 0, peakshapeinflate = 1)
  for (key in intersect(names(missing), names(values))) {
    if (!isTRUE(as.numeric(values[[key]]) == missing[[key]])) {
      p <- unidec_params[[key]]
      default <- if (is.null(p$choices)) {
        missing[[key]]
      } else {
        names(p$choices)[match(missing[[key]], p$choices)]
      }
      return(sprintf(
        "%s is not available in this version, set it to %s ...",
        p$label,
        default
      ))
    }
  }
  NULL
}

# What is wrong with the values, NULL if nothing is
#' @export
unidec_problem <- function(values) {
  for (p in unidec_params[names(values)]) {
    v <- values[[p$key]]
    if (is.null(p$min)) {
      if (!v %in% p$choices) {
        return(sprintf("%s: unknown choice %s ...", p$label, v))
      }
    } else if (v < p$min || v > p$max) {
      return(sprintf(
        "%s must be between %s and %s ...",
        p$label,
        format(p$min, big.mark = ",", scientific = FALSE),
        format(p$max, big.mark = ",", scientific = FALSE)
      ))
    } else if (p$whole && v != floor(v)) {
      return(sprintf("%s must be a whole number ...", p$label))
    }
  }
  # UniDec stops with an error otherwise
  if (values$linflag == 2 && values$mzbins != floor(values$mzbins)) {
    return("m/z bin size must be 0 or a whole number for the nonlinear m/z axis ...")
  }
  if (values$nativezlb >= values$nativezub) {
    return("High native charge offset must be greater than the low one ...")
  }
  unidec_engine_problem(values)
}

# The configuration a run imports: the lines of the base configuration and the
# parameters above. It is written into the run's own folder, as a run reads it
# for every sample in a detached process while the settings can change.
# tempdir() would not do: every browser tab of the R process shares it.
# Returns "" when UniDec's defaults apply.
#' @export
run_conf <- function(lines, values, run_dir) {
  if (!length(lines) && !length(changed_values(values))) {
    return("")
  }
  key <- sub("[ \t].*", "", trimws(lines))
  file <- file.path(run_dir, "unidec_base_conf.dat")
  writeLines(
    c(
      lines[!key %in% names(values)],
      sprintf("%s %s", names(values), vapply(values, format, "", digits = 15))
    ),
    file
  )
  file
}

# The changed parameters, or `all`, as shown to the user: a named character
# vector
#' @export
unidec_labels <- function(values, all = FALSE) {
  if (!all) {
    values <- changed_values(values)
  }
  shown <- vapply(
    names(values),
    function(key) {
      p <- unidec_params[[key]]
      if (is.null(p$choices)) {
        format(values[[key]], digits = 10)
      } else {
        names(p$choices)[match(values[[key]], p$choices)]
      }
    },
    ""
  )
  stats::setNames(shown, vapply(unidec_params[names(values)], `[[`, "", "label"))
}
