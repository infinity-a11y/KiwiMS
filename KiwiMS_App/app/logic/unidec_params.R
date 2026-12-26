# app/logic/unidec_params.R

# UniDec parameters beyond the twelve KiwiMS sets itself: shown with "Edit
# advanced settings", and written into the configuration a run imports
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

# `key` as in a UniDec conf.dat, `default` UniDec's own. The groups "charge" to
# "resolution" are cards of the main view, the others sections of the dialog.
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
    "Width of the smoothing between masses one mass difference apart. It favors evenly spaced masses, real or not; 0 switches it off."
  ),
  choice(
    "subtype", "mz", "Background", 2,
    c("Minimum" = 0, "Line" = 1, "Curve" = 2, "Constant" = 3),
    "Kind of background subtracted from the spectrum. Without an amount, none is."
  ),
  number(
    "subbuff", "mz", "Background amount", 0, 0, 100000, 1,
    "0 = no subtraction. Minimum: 1 = on. Line: data points averaged at each end. Curve: width of the smoothed background, larger is gentler. Constant: the intensity taken off."
  ),
  number(
    "smooth", "scans", "Smoothing [points]", 0, 0, 1000, 1,
    "Gaussian smoothing of the m/z spectrum, in data points; 0 = none."
  ),
  number(
    "mzbins", "scans", "m/z bin size", 0, 0, 1000, 0.1,
    "0 = as measured. Data points merged into one for the nonlinear m/z axis, else the bin width in m/z (see m/z axis under More parameters)."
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
    "psig", "Charge assignment", "Point smoothing", 1, 0, 1000, 1,
    "How many neighbouring data points on each side are expected to have the same charge."
  ),
  number(
    "beta", "Charge assignment", "Artifact suppression", 0, 0, 10000, 10,
    "Strength of the softmax that favors one charge per data point; 0 = off."
  ),
  number(
    "nativezlb", "Charge assignment", "Native charge offset, low", -1000, -1000, 1000, 1,
    "Lowest charge allowed, relative to the charge expected of a native protein of that mass."
  ),
  number(
    "nativezub", "Charge assignment", "Native charge offset, high", 1000, -1000, 1000, 1,
    "Highest charge allowed, relative to the charge expected of a native protein of that mass."
  ),
  choice(
    "isotopemode", "Charge assignment", "Isotope distributions", 0,
    c("Off" = 0, "Monoisotopic mass" = 1, "Average mass" = 2),
    "Uses isotope distributions, for isotopically resolved spectra, and which mass is reported."
  ),
  choice(
    "orbimode", "Charge assignment", "Charge scaling", 0, on_off,
    "Scales intensities by 1/z, as detectors that measure image charge (Orbitrap) see higher charges more strongly."
  ),
  choice(
    "linflag", "Data preparation", "m/z axis", 2,
    c(
      "Linear m/z" = 0,
      "Linear resolution" = 1,
      "Nonlinear" = 2,
      "Linear m/z, interpolated" = 3,
      "Linear resolution, interpolated" = 4
    ),
    "How the m/z bin size is applied."
  ),
  number(
    "intthresh", "Data preparation", "Intensity threshold", 0, 0, 1e9, 0.01,
    "Data points below are left out; relative to the tallest while intensities are normalized."
  ),
  number(
    "reductionpercent", "Data preparation", "Data reduction [%]", 0, 0, 99, 1,
    "Removes this share of the data points, the least intense first."
  ),
  choice(
    "datanorm", "Data preparation", "Normalize intensities", 1, on_off,
    "Scales the m/z spectrum to a maximum of 1."
  ),
  number(
    "accvol", "Data preparation", "Acceleration voltage [kV]", 0, 0, 100, 0.1,
    "Corrects for the detector efficiency of a Q-ToF; 0 = no correction."
  ),
  choice(
    "poolflag", "Mass spectrum", "m/z to mass", 2,
    c("Integrate" = 0, "Interpolate" = 1, "Smart" = 2),
    "How the m/z axis is transformed into the mass axis."
  ),
  choice(
    "rawflag", "Mass spectrum", "Peaks of the spectrum", 0,
    c("Profile" = 0, "Centroid" = 1),
    "With the expected peak shape, or as the bare result of the deconvolution."
  ),
  number(
    "peakshapeinflate", "Mass spectrum", "Peak width factor", 1, 0.1, 100, 0.1,
    "Widens the expected peak for the deconvolution only."
  ),
  choice(
    "normthresh", "Mass spectrum", "Relative peak threshold", 1, on_off,
    "Whether the peak threshold is relative to the tallest peak."
  )
)
names(unidec_param_list) <- vapply(unidec_param_list, `[[`, "", "key")

#' @export
unidec_params <- unidec_param_list

#' @export
unidec_defaults <- lapply(unidec_param_list, `[[`, "default")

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
  values
}

# The value of every parameter: UniDec's default, unless one of the lists in
# `...` has it; later lists go first
#' @export
unidec_values <- function(...) {
  values <- unidec_defaults
  for (set in list(...)) {
    known <- intersect(names(set), names(values))
    values[known] <- lapply(set[known], as.numeric)
  }
  values
}

#' @export
changed_values <- function(values) {
  values[!mapply(identical, values, unidec_defaults[names(values)])]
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
    return("m/z bin size must be a whole number for the nonlinear m/z axis ...")
  }
  if (values$nativezlb >= values$nativezub) {
    return("High native charge offset must be greater than the low one ...")
  }
  NULL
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

# The changed parameters as shown to the user, a named character vector
#' @export
unidec_labels <- function(values) {
  values <- changed_values(values)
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
