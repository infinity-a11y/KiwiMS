# app/logic/conversion_units.R

# Concentration and time units: factors, labels and the view of a result in
# other units than it was computed in

box::use(
  app / logic / conversion_log[fmt_log],
)

# Concentration conversion
#' @export
get_conversion_factor <- function(from, to) {
  scales <- c("M" = 0, "mM" = -3, "μM" = -6, "nM" = -9, "pM" = -12)

  # Windows and Excel write micromolar with the micro sign (U+00B5), while the
  # table is keyed on Greek mu — the same normalisation canonical_unit() does
  from <- gsub("\u00b5", "\u03bc", from)
  to <- gsub("\u00b5", "\u03bc", to)

  if (!all(from %in% names(scales)) || !all(to %in% names(scales))) {
    stop(
      "Invalid unit. Supported units: ",
      paste(names(scales), collapse = ", ")
    )
  }

  unname(10^(scales[from] - scales[to]))
}

# Time conversion
#' @export
get_time_factor <- function(from, to) {
  scales <- c("s" = 1, "min" = 60)

  if (!all(from %in% names(scales)) || !all(to %in% names(scales))) {
    stop(
      "Invalid unit. Supported units: ",
      paste(names(scales), collapse = ", ")
    )
  }

  unname(scales[from] / scales[to])
}

# Extract the bare unit out of a column label such as "Conc. [M]". A label
# without a bracketed unit yields NA rather than the label itself, which would
# travel on into a unit lookup and fail there, two steps from its cause.
#' @export
unit_symbol <- function(label) {
  ifelse(
    grepl("\\[.+\\]", label),
    gsub(".*\\[(.+)\\].*", "\\1", label),
    NA_character_
  )
}

# Replace the unit inside a column label, keeping the label prefix
swap_unit_symbol <- function(label, unit) {
  sub("\\[.*\\]", paste0("[", unit, "]"), label)
}

# Describes how the results are displayed relative to the units the samples
# were declared in. `units` are the source column labels, e.g.
# c(Concentration = "Conc. [M]", Time = "Time [min]"); `conc_unit`/`time_unit`
# are the units picked in the results interface (NULL = keep source unit).
#' @export
make_unit_view <- function(units, conc_unit = NULL, time_unit = NULL) {
  source_conc <- unit_symbol(units[["Concentration"]])
  source_time <- unit_symbol(units[["Time"]])

  # Say which label carries no unit, instead of letting NA reach the unit
  # lookup below and come back as "Invalid unit"
  missing_unit <- units[c("Concentration", "Time")][
    is.na(c(source_conc, source_time))
  ]
  if (length(missing_unit)) {
    stop(
      "No unit in brackets in column label: ",
      paste(missing_unit, collapse = ", ")
    )
  }

  if (is.null(conc_unit) || !nzchar(conc_unit)) {
    conc_unit <- source_conc
  }
  if (is.null(time_unit) || !nzchar(time_unit)) {
    time_unit <- source_time
  }

  conc_factor <- get_conversion_factor(from = source_conc, to = conc_unit)
  time_factor <- get_time_factor(from = source_time, to = time_unit)

  list(
    source_units = units,
    units = c(
      Concentration = swap_unit_symbol(units[["Concentration"]], conc_unit),
      Time = swap_unit_symbol(units[["Time"]], time_unit)
    ),
    conc_unit = conc_unit,
    time_unit = time_unit,
    conc_factor = conc_factor,
    time_factor = time_factor,
    identity = conc_factor == 1 && time_factor == 1
  )
}

# Concentrations double as list names, factor levels and row names across the
# result objects — convert them the same way everywhere so the keys stay in
# sync with the converted concentration column of the hits table.
#' @export
convert_conc_keys <- function(keys, view) {
  # Nothing to convert: hand back the keys verbatim so they keep matching the
  # untouched result objects, even when they are not in canonical numeric form
  if (view$identity) {
    return(stats::setNames(keys, keys))
  }

  stats::setNames(
    as.character(as.numeric(keys) * view$conc_factor),
    keys
  )
}

# Concentration as shown on screen. Keys stay plain numbers because they are
# parsed back; the ones R writes as "8e-05" (molar units) read as 8×10⁻⁵, the
# style of the plot axes. Everything else passes through unchanged.
#' @export
conc_display <- function(x) {
  x <- as.character(x)
  sci <- !is.na(x) & grepl("^-?[0-9.]+e[-+]?[0-9]+$", x)
  if (!any(sci)) {
    return(x)
  }
  mantissa <- sub("e.*$", "", x[sci])
  exponent <- as.character(as.integer(sub("^.*e", "", x[sci])))
  x[sci] <- paste0(
    mantissa,
    "×10",
    chartr("0123456789-", "⁰¹²³⁴⁵⁶⁷⁸⁹⁻", exponent)
  )
  x
}

# Rescale and relabel the concentration/time columns of a hits table
#' @export
convert_hits_units <- function(hits, units, view) {
  if (is.null(hits) || view$identity) {
    return(hits)
  }

  conc_col <- units[["Concentration"]]
  time_col <- units[["Time"]]

  hits[[conc_col]] <- as.numeric(hits[[conc_col]]) * view$conc_factor
  hits[[time_col]] <- as.numeric(hits[[time_col]]) * view$time_factor

  names(hits)[names(hits) == conc_col] <- view$units[["Concentration"]]
  names(hits)[names(hits) == time_col] <- view$units[["Time"]]

  hits
}

# Rescale the binding/kobs result object. k_obs and v are rates (per unit
# time), the plateau (100 * v / kobs) is dimensionless and stays untouched.
#' @export
convert_kobs_result_units <- function(binding_kobs_result, view) {
  if (is.null(binding_kobs_result) || view$identity) {
    return(binding_kobs_result)
  }

  time_factor <- view$time_factor

  conc_names <- setdiff(
    names(binding_kobs_result),
    c(
      "binding_table",
      "binding_points",
      "binding_plot",
      "kobs_result_table",
      "skipped"
    )
  )

  # Concentrations that were left out of the fit are reported to the user, so
  # their labels follow the selected unit view like every other concentration
  if (
    !is.null(binding_kobs_result$skipped) &&
      nrow(binding_kobs_result$skipped) > 0
  ) {
    binding_kobs_result$skipped$concentration <- unname(convert_conc_keys(
      binding_kobs_result$skipped$concentration,
      view
    ))
  }

  for (i in conc_names) {
    entry <- binding_kobs_result[[i]]
    entry$kobs <- entry$kobs / time_factor
    entry$kobs_se <- entry$kobs_se / time_factor
    entry$v <- entry$v / time_factor
    if (!is.null(entry$predictions)) {
      entry$predictions$time <- entry$predictions$time * time_factor
    }
    if (!is.null(entry$hits)) {
      entry$hits$time <- entry$hits$time * time_factor
    }
    binding_kobs_result[[i]] <- entry
  }

  binding_points <- binding_kobs_result$binding_points
  if (!is.null(binding_points) && nrow(binding_points) > 0) {
    binding_points$time <- binding_points$time * time_factor
    levels(binding_points$concentration) <- unname(convert_conc_keys(
      levels(binding_points$concentration),
      view
    ))
    binding_kobs_result$binding_points <- binding_points
  }

  # Rename the per-concentration entries to the converted keys
  nms <- names(binding_kobs_result)
  nms[nms %in% conc_names] <- unname(convert_conc_keys(
    nms[nms %in% conc_names],
    view
  ))
  names(binding_kobs_result) <- nms

  binding_table <- binding_kobs_result$binding_table
  if (!is.null(binding_table) && nrow(binding_table) > 0) {
    binding_table$time <- binding_table$time * time_factor
    binding_table$kobs <- binding_table$kobs / time_factor
    binding_table$kobs_se <- binding_table$kobs_se / time_factor

    if (is.factor(binding_table$concentration)) {
      levels(binding_table$concentration) <- unname(convert_conc_keys(
        levels(binding_table$concentration),
        view
      ))
    } else {
      binding_table$concentration <- unname(convert_conc_keys(
        as.character(binding_table$concentration),
        view
      ))
    }

    binding_kobs_result$binding_table <- binding_table
  }

  kobs_result_table <- binding_kobs_result$kobs_result_table
  if (!is.null(kobs_result_table) && nrow(kobs_result_table) > 0) {
    kobs_result_table$kobs <- kobs_result_table$kobs / time_factor
    kobs_result_table$kobs_se <- kobs_result_table$kobs_se / time_factor
    kobs_result_table$v <- kobs_result_table$v / time_factor
    rownames(kobs_result_table) <- unname(convert_conc_keys(
      rownames(kobs_result_table),
      view
    ))

    binding_kobs_result$kobs_result_table <- kobs_result_table
  }

  binding_kobs_result
}

# Rescale the kinact/KI parameter matrix: kinact is a rate, KI a
# concentration; t value and Pr(>|t|) are dimensionless.
#' @export
convert_kinact_ki_params <- function(params, view) {
  if (is.null(params) || view$identity) {
    return(params)
  }

  params[1, 1:2] <- params[1, 1:2] / view$time_factor
  params[2, 1:2] <- params[2, 1:2] * view$conc_factor

  params
}

# Rescale the complete kinact/KI result (parameters and fitted kobs curve)
#' @export
convert_kinact_ki_units <- function(kinact_ki_result, view) {
  if (is.null(kinact_ki_result) || view$identity) {
    return(kinact_ki_result)
  }

  kinact_ki_result$Params <- convert_kinact_ki_params(
    kinact_ki_result$Params,
    view
  )

  # kinact/KI is per concentration per time; its t and p values are unitless
  ratio_factor <- view$time_factor * view$conc_factor
  ratio_cols <- c("Estimate", "Std. Error", "CI 2.5%", "CI 97.5%")
  if (!is.null(kinact_ki_result$Ratio)) {
    kinact_ki_result$Ratio[ratio_cols] <- kinact_ki_result$Ratio[ratio_cols] /
      ratio_factor
  }
  if (!is.null(kinact_ki_result$Params_CI)) {
    kinact_ki_result$Params_CI["kinact", ] <-
      kinact_ki_result$Params_CI["kinact", ] / view$time_factor
    kinact_ki_result$Params_CI["KI", ] <-
      kinact_ki_result$Params_CI["KI", ] * view$conc_factor
  }
  if (!is.null(kinact_ki_result$Two_Step)) {
    two_step <- kinact_ki_result$Two_Step
    two_step$ratio <- two_step$ratio / ratio_factor
    two_step$ratio_se <- two_step$ratio_se / ratio_factor
    two_step$kinact <- two_step$kinact / view$time_factor
    two_step$kinact_se <- two_step$kinact_se / view$time_factor
    two_step$KI <- two_step$KI * view$conc_factor
    two_step$KI_se <- two_step$KI_se * view$conc_factor
    kinact_ki_result$Two_Step <- two_step
  }
  if (!is.null(kinact_ki_result$Series)) {
    series <- kinact_ki_result$Series
    series$ratio <- series$ratio / ratio_factor
    series$ratio_se <- series$ratio_se / ratio_factor
    series$kinact <- series$kinact / view$time_factor
    series$KI <- series$KI * view$conc_factor
    kinact_ki_result$Series <- series
  }
  if (!is.null(kinact_ki_result$Fit)) {
    kinact_ki_result$Fit$max_concentration <-
      kinact_ki_result$Fit$max_concentration * view$conc_factor
    kinact_ki_result$Fit$KI_hyperbolic <-
      kinact_ki_result$Fit$KI_hyperbolic * view$conc_factor
    kinact_ki_result$Fit$ratio_hyperbolic <-
      kinact_ki_result$Fit$ratio_hyperbolic / ratio_factor
    kinact_ki_result$Fit$ratio_linear <-
      kinact_ki_result$Fit$ratio_linear / ratio_factor
  }
  if (!is.null(kinact_ki_result$Points)) {
    kinact_ki_result$Points$conc <- kinact_ki_result$Points$conc *
      view$conc_factor
    kinact_ki_result$Points$time <- kinact_ki_result$Points$time *
      view$time_factor
  }
  if (!is.null(kinact_ki_result$Plateaus)) {
    kinact_ki_result$Plateaus$conc <- kinact_ki_result$Plateaus$conc *
      view$conc_factor
  }
  if (!is.null(kinact_ki_result$Bootstrap)) {
    kinact_ki_result$Bootstrap$ratio <- kinact_ki_result$Bootstrap$ratio /
      ratio_factor
    kinact_ki_result$Bootstrap$kinact <- kinact_ki_result$Bootstrap$kinact /
      view$time_factor
    kinact_ki_result$Bootstrap$KI <- kinact_ki_result$Bootstrap$KI *
      view$conc_factor
  }

  kobs_data <- kinact_ki_result$Kobs_Data
  if (!is.null(kobs_data) && nrow(kobs_data) > 0) {
    kobs_data$conc <- kobs_data$conc * view$conc_factor
    kobs_data$kobs <- kobs_data$kobs / view$time_factor
    kobs_data$kobs_se <- kobs_data$kobs_se / view$time_factor
    if ("predicted_kobs" %in% names(kobs_data)) {
      kobs_data$predicted_kobs <- kobs_data$predicted_kobs / view$time_factor
    }

    kinact_ki_result$Kobs_Data <- kobs_data
  }
  # The concentration a warning names
  kinact_ki_result$Warnings <- lapply(kinact_ki_result$Warnings, function(w) {
    if (!is.null(w$conc)) {
      w$detail <- sub(
        paste(fmt_log(w$conc$value), w$conc$unit),
        paste(conc_display(signif(w$conc$value * view$conc_factor, 4)), view$conc_unit),
        w$detail,
        fixed = TRUE
      )
    }
    w
  })

  kinact_ki_result
}

# Rescale every unit-bearing part of a result list
#' @export
convert_result_list_units <- function(result_list, view) {
  if (is.null(result_list) || view$identity) {
    return(result_list)
  }

  result_list$binding_kobs_result <- convert_kobs_result_units(
    result_list$binding_kobs_result,
    view
  )
  result_list$kinact_ki_result <- convert_kinact_ki_units(
    result_list$kinact_ki_result,
    view
  )

  result_list
}
