# app/logic/kinetics_fit.R

# Binding kinetics: k_obs, kinact/KI and the global fit

box::use(
  app / logic / conversion_constants[warning_sym, kinetics_settings],
  app / logic / conversion_labels[kinetic_series_labels, sort_series],
  app /
    logic /
    conversion_log[
      .col_warn,
      close_log_block,
      fmt_log,
      log_binding_kinetics,
      log_concentration,
      log_filtered_concentrations,
      log_filtered_samples,
      log_fit_failed,
      log_kinact_ki_analysis,
      log_kinact_ki_results,
      log_kinact_ki_warning,
      log_kobs_analysis,
      log_kobs_result,
      log_timepoints,
      nest_log_block,
    ],
  app / logic / conversion_run[check_filter_hits],
  app / logic / conversion_tables[sample_compounds],
  app / logic / hit_search[is_complex_row],
  app / logic / ms_formats[ms_sample_base],
  app / logic / proteoforms[has_proteoforms, proteoform_binding],
  app / logic / user_settings[resolve_kinetics_settings],
)

box::use(
  rlang[`%||%`],
)

# Binding kinetics of every proteoform on its own ----
#
# Runs the pooled kinetics - k_obs per concentration, then kinact/KI - on the
# binding of one species at a time, over the same concentrations, so each fit
# compares like for like with the pooled one. Expects the raw hits summary the
# pooled kinetics were fitted on. NULL when there is only one species.
# `settings` are the kinetics thresholds the pooled fit used (its $Settings);
# NULL falls back to the ones in force.
#' @export
proteoform_kinetics <- function(
  hits_summary,
  units,
  conc_time,
  concentrations_select = NULL,
  settings = NULL
) {
  settings <- settings %||% resolve_kinetics_settings()
  binding <- proteoform_binding(hits_summary)

  if (!has_proteoforms(binding)) {
    return(NULL)
  }

  conc_col <- gsub("Conc.", "Concentration", conc_time[["Concentration"]])
  species <- sort(unique(binding$species))

  lapply(stats::setNames(species, as.character(species)), function(s) {
    b <- binding[binding$species == s, , drop = FALSE]

    # One row per sample carrying the species, with its own binding in place of
    # the pooled one
    rows <- hits_summary[
      !is.na(hits_summary$`Mw Protein [Da]`) &
        hits_summary$`Mw Protein [Da]` == s,
      ,
      drop = FALSE
    ]
    rows <- rows[!duplicated(rows$Sample), , drop = FALSE]
    rows$binding <- b$binding[match(rows$Sample, b$sample)]

    # Samples whose complex peak also fits another species have no binding of
    # their own (see proteoform_binding()); they leave the fit but are counted
    shared <- rows[
      b$limit[match(rows$Sample, b$sample)] %in% "shared",
      ,
      drop = FALSE
    ]
    if (!is.null(concentrations_select) && conc_col %in% names(shared)) {
      shared <- shared[
        shared[[conc_col]] %in% concentrations_select,
        ,
        drop = FALSE
      ]
    }
    n_shared <- nrow(shared)

    rows <- rows[!is.na(rows$binding), , drop = FALSE]

    if (!is.null(concentrations_select) && conc_col %in% names(rows)) {
      used <- rows[rows[[conc_col]] %in% concentrations_select, , drop = FALSE]
    } else {
      used <- rows
    }
    limit <- b$limit[match(used$Sample, b$sample)]

    # The pooled fit logs every step; for the comparison only the result counts
    kobs <- tryCatch(
      suppressWarnings(suppressMessages(add_kobs_binding_result(
        rows,
        concentrations_select = concentrations_select,
        units = units,
        conc_time = conc_time
      ))),
      error = function(e) NULL
    )
    if (!is.null(kobs) && nrow(kobs$kobs_result_table) == 0) {
      kobs <- NULL
    }

    kinact_ki <- if (!is.null(kobs)) {
      tryCatch(
        suppressWarnings(suppressMessages(compute_kinact_ki(
          kobs,
          units = units,
          settings = settings
        ))),
        error = function(e) NULL
      )
    }

    # A negative kinact or KI has no physical meaning - it comes from k_obs
    # values too few or too scattered to show the hyperbola - so such a fit
    # is dropped rather than drawn and tabulated. kinact and KI are NA when the
    # data do not saturate; kinact/KI is then the only estimate to check.
    nonphysical <- !is.null(kinact_ki) &&
      any(
        c(kinact_ki$Params[1:2, 1], kinact_ki$Ratio[["Estimate"]]) <= 0,
        na.rm = TRUE
      )
    if (isTRUE(nonphysical)) {
      kinact_ki <- NULL
    }

    # Why a species has no kinact/KI, for the hover of its N/A cells. A
    # species without binding anywhere (e.g. an unbound mass that coincides
    # with a complex, or a form whose complex is never detected) is common
    # enough to be named on its own; its plots leave out the row of zeros.
    n_response <- if (is.null(kobs)) {
      0L
    } else {
      sum(kobs$kobs_result_table$kobs > 0, na.rm = TRUE)
    }
    # Too little data left because samples were not resolvable: that is the
    # reason to name, not the shortage it causes
    short_of_data <- is.null(kobs) || n_response < 3
    reason <- if (!is.null(kinact_ki)) {
      NULL
    } else if (isTRUE(nonphysical)) {
      "The fit yielded a negative parameter"
    } else if (n_shared > 0 && short_of_data) {
      sprintf(
        paste(
          "Its complex peak also fits another proteoform in %d sample%s:",
          "binding not resolvable there"
        ),
        n_shared,
        if (n_shared == 1) "" else "s"
      )
    } else if (is.null(kobs)) {
      "k_obs could not be fitted at any concentration"
    } else if (n_response == 0) {
      "No binding at any concentration"
    } else if (n_response < 3) {
      sprintf(
        "Binding at only %d concentration%s; at least 3 required",
        n_response,
        if (n_response == 1) "" else "s"
      )
    } else {
      "The kinact/KI fit did not converge"
    }

    list(
      species = s,
      binding_kobs_result = kobs,
      kinact_ki_result = kinact_ki,
      nonphysical = isTRUE(nonphysical),
      no_response = !is.null(kobs) && n_response == 0 && n_shared == 0,
      reason = reason,
      n_samples = nrow(used),
      n_limit = sum(!is.na(limit)),
      # Samples left out because the binding is not resolvable
      n_shared = n_shared
    )
  })
}

# Pre-flight check: returns NULL if data is suitable for fitting, or a reason string if not
can_fit_kobs <- function(data) {
  real <- data[data$time > 0 & !is.na(data$binding), ]

  # No binding anywhere is a result rather than a fit failure: it is reported
  # before the time point rule below so such a concentration still reaches the
  # k_obs = 0 branch and stays visible in the result table and plot, however
  # few time points it was measured at.
  if (nrow(real) > 0 && all(real$binding == 0)) {
    return("no response detected (binding = 0% at all time points)")
  }

  # Count distinct time points, not rows: replicates of the same condition
  # share a time and add no information about the shape of the curve, so two
  # rows at one time point cannot identify the two-parameter model.
  n <- length(unique(real$time))
  if (n < 2) {
    tp_label <- if (n == 1) "1 time point" else "0 time points"
    return(sprintf("only %s available (minimum 2 required)", tp_label))
  }

  if (length(unique(real$binding)) < 2) {
    vals <- real$binding
    if (all(vals >= 100)) {
      return("immediate saturation (binding = 100% at all time points)")
    }
    return(sprintf(
      "constant response (binding = %s%% at all time points)",
      round(vals[1], 1)
    ))
  }
  NULL
}

# Function to add binding/kobs results to result list
#' @export
add_kobs_binding_result <- function(
  hits_summary,
  concentrations_select = NULL,
  units,
  conc_time
) {
  # Optional concentration filter
  if (!is.null(concentrations_select)) {
    hits_summary <- dplyr::filter(
      hits_summary,
      !!rlang::sym(gsub(
        "Conc.",
        "Concentration",
        conc_time[["Concentration"]]
      )) %in%
        concentrations_select
    )
  }

  # Rows without a binding value are left out, as check_filter_hits() does
  # before the first fit; the refit after excluding concentrations and the
  # proteoform fits pass unfiltered hits, where such a row would turn its
  # sample point into NaN and fail the whole concentration
  if ("binding" %in% names(hits_summary)) {
    hits_summary <- hits_summary[!is.na(hits_summary$binding), , drop = FALSE]
  }

  # Compute kobs
  binding_kobs_result <- compute_kobs(hits_summary, units = units)

  # Make kobs result table
  # Get measured concentrations
  concentrations <- which(
    !names(binding_kobs_result) %in%
      c("binding_table", "binding_points", "binding_plot", "skipped")
  )

  # Get concentration names
  conc_names <- names(binding_kobs_result[concentrations])

  # Fill kobs result table. Start from a typed zero-row frame so the four
  # columns exist even when no concentration could be fitted — assigning
  # colnames() to a 0x0 data.frame raised
  # "'names' attribute [4] must be the same length as the vector [0]".
  kobs_result_table <- data.frame(
    kobs = numeric(0),
    kobs_se = numeric(0),
    v = numeric(0),
    plateau = numeric(0)
  )
  for (i in conc_names) {
    kobs_result_table <- rbind(
      kobs_result_table,
      data.frame(
        kobs = binding_kobs_result[[i]]$kobs,
        kobs_se = binding_kobs_result[[i]]$kobs_se,
        v = binding_kobs_result[[i]]$v,
        plateau = binding_kobs_result[[i]]$plateau
      )
    )
  }
  rownames(kobs_result_table) <- conc_names

  # Add kobs result table
  binding_kobs_result$kobs_result_table <- kobs_result_table

  return(binding_kobs_result)
}

# Function to add kinact/KI results to result list
#' @export
add_kinact_ki_result <- function(
  result_list,
  units,
  settings = resolve_kinetics_settings()
) {
  # Log (kinact/KI) analysis initiation
  log_kinact_ki_analysis()

  # Calculcate kinact/KI from binding/kobs result
  kinact_ki_result <- compute_kinact_ki(
    result_list[["binding_kobs_result"]],
    units = units,
    settings = settings
  )

  # Log kinact/KI results
  if (!is.null(kinact_ki_result)) {
    log_kinact_ki_results(results = kinact_ki_result, units = units)
  }

  return(kinact_ki_result)
}

# Binding kinetics per protein-compound complex ----
#
# k_obs and kinact/KI describe one compound reacting with one protein, so the
# kinetics are fitted per complex, over the samples declared with both. A
# sample declaring a single compound contributes its total binding, as before;
# one declaring several contributes the binding of the complex's compound only,
# so a second compound binding alongside does not inflate the curve.

# Picker value of a complex
#' @export
complex_key <- function(protein, compound) {
  paste(protein, compound, sep = " + ")
}

# Rows of the raw hits summary belonging to one complex, with `binding` set to
# the binding of its compound
#' @export
complex_hits <- function(hits_summary, sample_table, protein, compound) {
  strip <- ms_sample_base

  cmp_cols <- grep("^Compound", names(sample_table), value = TRUE)
  declared <- lapply(seq_len(nrow(sample_table)), function(i) {
    x <- trimws(as.character(unlist(sample_table[i, cmp_cols])))
    unique(x[!is.na(x) & nzchar(x)])
  })
  has_compound <- vapply(declared, function(x) compound %in% x, logical(1))
  samples <- strip(sample_table$Sample[
    sample_table$Protein %in% protein & has_compound
  ])
  single <- strip(sample_table$Sample[lengths(declared) == 1])

  sample_key <- strip(hits_summary$Sample)
  rows <- hits_summary[
    sample_key %in% samples & hits_summary$Protein %in% protein,
    ,
    drop = FALSE
  ]

  # Complexes of the other compounds of a sample are not this complex's
  # binding; the unbound rows stay
  rows <- rows[is.na(rows$Compound) | rows$Compound == compound, , drop = FALSE]
  if (!nrow(rows) || !"binding" %in% names(rows)) {
    return(rows)
  }

  # The preferred rows of the compound add up to its share of the total, as a
  # peak claimed by several interpretations is split between them
  own <- is_complex_row(rows) & rows$Preferred %in% TRUE
  shares <- tapply(
    ifelse(own, rows$`% Binding`, 0),
    rows$Sample,
    sum,
    na.rm = TRUE
  )
  # A sample without any protein or complex peak stays unmeasured (NA) either way
  rows$binding <- ifelse(
    strip(rows$Sample) %in% single | is.na(rows$binding),
    rows$binding,
    100 * unname(shares[rows$Sample])
  )
  rows
}

# The complexes of a run: every protein-compound pair with a hit and, given the
# sample table, every declared pair
#' @export
run_complexes <- function(hits_summary, sample_table = NULL) {
  hits <- hits_summary[is_complex_row(hits_summary), , drop = FALSE]
  pairs <- data.frame(
    protein = as.character(hits$Protein),
    compound = as.character(hits$Compound)
  )

  # With the sample table, also the declared pairs without any hit, so their
  # samples do not drop out of the kinetics unnoticed
  if (!is.null(sample_table)) {
    st <- sample_table[, names(sample_table) != "Replicate", drop = FALSE]
    cmp_cols <- grep("^Compound", names(st), value = TRUE)
    declared <- sample_compounds(st[, c("Sample", "Protein", cmp_cols)])
    pairs <- rbind(
      pairs,
      data.frame(
        protein = rep(as.character(st$Protein), lengths(declared)),
        compound = unlist(declared)
      )
    )
  }

  pairs <- unique(pairs)
  pairs <- pairs[order(pairs$protein, pairs$compound), , drop = FALSE]
  pairs$key <- complex_key(pairs$protein, pairs$compound)
  rownames(pairs) <- NULL
  pairs
}

# k_obs and kinact/KI of every complex. `settings` are the kinetics thresholds
# of the run (resolve_kinetics_settings()). `reason` says why a complex has no
# k_obs: the prerequisites of check_filter_hits() failed, or no concentration
# could be fitted.
#' @export
complex_kinetics <- function(
  hits_summary,
  sample_table,
  conc_time,
  units,
  settings = resolve_kinetics_settings()
) {
  complexes <- run_complexes(hits_summary, sample_table)
  several <- nrow(complexes) > 1

  out <- lapply(seq_len(nrow(complexes)), function(k) {
    hits <- complex_hits(
      hits_summary,
      sample_table,
      complexes$protein[k],
      complexes$compound[k]
    )

    # The steps log into a block of their own, closed where they stop early
    # and, with several complexes, hung under the complex's branch
    log <- character(0)
    entry <- withCallingHandlers(
      fit_complex(
        hits,
        complexes$protein[k],
        complexes$compound[k],
        conc_time,
        units,
        settings
      ),
      message = function(m) {
        log <<- c(log, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    lines <- close_log_block(strsplit(paste(log, collapse = ""), "\n")[[1]])
    if (several) {
      lines <- nest_log_block(
        lines,
        sprintf(
          "%s (%d samples)",
          complexes$key[k],
          length(unique(hits$Sample))
        ),
        last = k == nrow(complexes),
        first = k == 1
      )
    }
    message(paste(lines, collapse = "\n"))

    entry
  })

  stats::setNames(out, complexes$key)
}

# k_obs and kinact/KI of one complex, logging every step
fit_complex <- function(
  hits,
  protein,
  compound,
  conc_time,
  units,
  settings
) {
  # The design of this complex's own samples
  log_binding_kinetics(
    concentrations = hits[[conc_time[1]]],
    times = hits[[conc_time[2]]],
    units = units
  )
  log_kobs_analysis()

  entry <- list(
    protein = protein,
    compound = compound,
    hits = hits,
    binding_kobs_result = NULL,
    kinact_ki_result = NULL,
    reason = NULL
  )

  # A declared complex whose compound was found in none of its samples
  if (!any(is_complex_row(hits) & hits$Compound %in% compound)) {
    message(sprintf(
      "  │  └─ %s No hits of %s in its samples. Skipping binding kinetics analysis.",
      .col_warn(warning_sym),
      compound
    ))
    entry$reason <- paste("No hits of", compound, "in its samples")
    return(entry)
  }

  filtered <- check_filter_hits(list(hits_summary = hits))
  if (!is.data.frame(filtered)) {
    entry$reason <- "Insufficient concentrations, hits or time points for a k_obs fit"
    return(entry)
  }

  log_filtered_samples(diff = nrow(hits) - nrow(filtered))
  log_filtered_concentrations(
    initial_tbl = hits,
    filtered_tbl = filtered,
    conc_time = conc_time
  )

  kobs <- add_kobs_binding_result(
    filtered,
    conc_time = conc_time,
    units = units
  )
  if (nrow(kobs$kobs_result_table) == 0) {
    message(paste(
      "  │  └─ No concentration could be fitted.",
      "Skipping binding kinetics analysis."
    ))
    entry$reason <- "No concentration could be fitted"
    return(entry)
  }

  entry$binding_kobs_result <- kobs
  entry$kinact_ki_result <- add_kinact_ki_result(
    list(binding_kobs_result = kobs),
    units = units,
    settings = settings
  )
  entry
}

# The result list with the kinetics of one complex in the places the kinetics
# interface reads them from. Without a valid `key` the first complex with a
# k_obs fit is taken.
#' @export
select_complex_kinetics <- function(result_list, key = NULL) {
  kinetics <- result_list$kinetics
  if (!length(kinetics)) {
    return(result_list)
  }

  if (is.null(key) || !key %in% names(kinetics)) {
    fitted <- vapply(
      kinetics,
      function(k) !is.null(k$binding_kobs_result),
      logical(1)
    )
    key <- names(kinetics)[if (any(fitted)) which(fitted)[1] else 1]
  }

  k <- kinetics[[key]]
  result_list$binding_kobs_result <- k$binding_kobs_result
  result_list$kinact_ki_result <- k$kinact_ki_result
  result_list$kinetics_hits <- k$hits
  result_list$proteoform_fit <- k$proteoform_fit
  result_list$kinetics_complex <- k[c("protein", "compound", "reason")]
  result_list$kinetics_complex$key <- key
  result_list
}

# Fits the proteoforms of the selected complex as part of the run, so that its
# Kinetics panel and the report need not. Only of that complex: every further
# one would add seconds to the run, and is fitted once it is picked. Over all
# fitted concentrations, the selection the panel opens with.
#' @export
add_proteoform_fit <- function(result_list, conc_time, units) {
  kobs <- result_list$binding_kobs_result
  if (is.null(kobs)) {
    return(result_list)
  }

  # proteoform_kinetics() takes the column names of the displayed hits
  conc_time <- sub("^Concentration", "Conc.", conc_time)
  names(conc_time) <- names(units)
  key <- result_list$kinetics_complex$key
  # Without a fit here the panel runs its own
  fit <- tryCatch(
    proteoform_kinetics(
      result_list$kinetics_hits,
      units = units,
      conc_time = conc_time,
      concentrations_select = rownames(kobs$kobs_result_table),
      settings = result_list$settings$kinetics
    ),
    error = function(e) NULL
  )
  result_list$kinetics[[key]]$proteoform_fit <- fit
  result_list$proteoform_fit <- fit
  result_list
}

## Binding kinetics ----
#
# Every sample is one measurement. Samples measured at the same concentration
# and time are independent incubations (separate wells, separately quenched),
# so they all enter the fits as individual points; nothing is averaged before
# fitting and the Replicate label never decides what gets merged. Means and
# standard deviations per time point are computed for display only.
#
# Neither model needs an artificial (0, 0) anchor: both pass through the origin
# by construction, so such a row always fits perfectly, changes no estimate and
# only inflates the degrees of freedom (standard errors too small).

# Collapse the hits table to one row per sample. A sample contributes one row
# per compound, mass shift and protein species, all carrying the same total
# binding; those rows are copies of a single measurement, not repeats of the
# experiment. Without this a sample with more hits would weigh more in the
# fits and would shrink the per-timepoint SD.
kinetic_sample_points <- function(raw_data) {
  if (!"Sample" %in% names(raw_data)) {
    raw_data$Sample <- as.character(seq_len(nrow(raw_data)))
  }
  if (!"Replicate" %in% names(raw_data)) {
    raw_data$Replicate <- NA_character_
  }

  raw_data |>
    dplyr::group_by(Sample, time) |>
    dplyr::summarise(
      Replicate = dplyr::first(as.character(Replicate)),
      binding = mean(binding, na.rm = TRUE),
      .groups = "drop"
    ) |>
    as.data.frame()
}

# Standard errors and covariance of a minpack.lm::nls.lm() fit. Parameters
# sitting on a bound are held fixed: they get no standard error and are left
# out of the covariance of the free ones.
nls_lm_covariance <- function(fit, n, lower, upper) {
  p <- length(fit$par)
  vc <- matrix(NA_real_, p, p)
  at_bound <- abs(fit$par - lower) <= 1e-8 * pmax(1, abs(lower)) |
    (is.finite(upper) & abs(fit$par - upper) <= 1e-8 * pmax(1, abs(upper)))
  free <- which(!at_bound)
  df <- n - length(free)

  if (df > 0 && length(free) > 0) {
    inv <- tryCatch(
      solve(fit$hessian[free, free, drop = FALSE]),
      error = function(e) NULL
    )
    if (!is.null(inv)) {
      vc[free, free] <- inv * fit$deviance / df
    }
  }

  list(
    vcov = vc,
    se = sqrt(pmax(diag(vc), 0)),
    df = df,
    at_bound = at_bound
  )
}

# Starting values for the single-exponential binding curve, read off the data
# (so they work in any unit): the highest binding for the plateau and the first
# time the mean binding reaches half of it for the half-life.
binding_start_values <- function(data) {
  real <- data[data$time > 0 & !is.na(data$binding), ]
  # Kept inside the 0-100 % bounds: a start on a bound (e.g. samples reading
  # 100 %) can leave the optimiser stuck there
  plateau <- min(95, max(5, max(real$binding)))

  means <- stats::aggregate(binding ~ time, real, mean)
  means <- means[order(means$time), ]
  reached <- means$time[means$binding >= plateau / 2]
  t_half <- if (length(reached)) reached[1] else max(means$time)

  c(plateau = plateau, kobs = log(2) / t_half)
}

# Fit Binding(t) = plateau * (1 - exp(-kobs * t)) to all sample points of one
# concentration. The plateau is free (bounded to 0-100 %): measured binding
# often levels off below 100 %, and a fixed 100 % plateau misfits such data.
fit_binding_curve <- function(data) {
  start <- binding_start_values(data)
  lower <- c(0, 0)
  upper <- c(100, Inf)

  # A curve that has not levelled off yet leaves plateau and kobs loosely
  # coupled, so the fit is started from a few plateau/half-life combinations
  # and the best one is kept
  starts <- list(
    start,
    c(start[1] * 0.75, start[2]),
    c(min(95, start[1] * 1.2), start[2] / 2)
  )
  fits <- lapply(starts, function(s) {
    tryCatch(
      minpack.lm::nls.lm(
        par = s,
        fn = function(p) data$binding - p[1] * (1 - exp(-p[2] * data$time)),
        lower = lower,
        upper = upper,
        control = minpack.lm::nls.lm.control(maxiter = 500)
      ),
      error = function(e) NULL
    )
  })
  fits <- Filter(Negate(is.null), fits)
  if (length(fits) == 0) {
    stop("the binding curve fit did not converge")
  }
  fit <- fits[[which.min(vapply(fits, function(f) f$deviance, numeric(1)))]]
  cov <- nls_lm_covariance(fit, nrow(data), lower, upper)

  plateau <- unname(fit$par[1])
  kobs <- unname(fit$par[2])

  list(
    kobs = kobs,
    kobs_se = unname(cov$se[2]),
    v = plateau / 100 * kobs,
    plateau = plateau,
    n = nrow(data)
  )
}

# Mean, SD and n of the sample points per time point (display only)
binding_time_summary <- function(data) {
  data |>
    dplyr::group_by(time) |>
    dplyr::summarise(
      binding_sd = if (dplyr::n() > 1) stats::sd(binding) else NA_real_,
      n = dplyr::n(),
      binding = mean(binding),
      .groups = "drop"
    ) |>
    as.data.frame()
}

compute_kobs <- function(hits, units) {
  # Prepare empty objects
  concentration_list <- list()
  binding_table <- data.frame()
  binding_points <- data.frame()
  # Concentrations that carry data but could not be fitted. Collected here so
  # the result interface can say so; without this the only trace of them is
  # the protocol log, and a concentration silently missing from the Binding
  # Curve is easy to overlook.
  skipped <- data.frame(
    concentration = character(0),
    reason = character(0),
    stringsAsFactors = FALSE
  )

  # Observed points of a concentration that is shown but not fitted: the
  # measured means land on the curve grid, with no predicted curve behind them
  unfitted_rows <- function(obs_summary, conc, reason, grid) {
    dplyr::left_join(
      data.frame(time = grid, predicted_binding = NA_real_),
      obs_summary,
      by = "time"
    ) |>
      dplyr::mutate(
        concentration = conc,
        kobs = NA_real_,
        kobs_se = NA_real_,
        skip_reason = reason
      )
  }

  # Concentration and time columns
  conc <- names(hits)[grep("Concentration", names(hits))]
  names(hits)[grep("Time", names(hits))] <- "time"

  # The per-concentration fits are keyed by the concentration as text, and
  # compute_kinact_ki() looks them up by as.character() of the numeric value.
  # Keying on numbers keeps the two spellings of e.g. "2.50" and 2.5 together.
  hits[[conc]] <- suppressWarnings(as.numeric(hits[[conc]]))

  max_time <- max(hits$time, na.rm = TRUE)
  time_grid <- seq(0, max_time, length.out = kinetics_settings$curve_points + 1)

  concentrations <- as.character(unique(hits[[conc]]))

  # Loop over each unique concentration
  for (i in concentrations) {
    last <- i == utils::tail(concentrations, 1)

    # Filter rows for this concentration
    raw_data <- hits |>
      dplyr::filter(!!rlang::sym(conc) == i)

    # Nothing measured at this concentration (e.g. NA concentration slipped
    # through) — there is nothing to fit, so move on instead of building a
    # dummy row out of an empty frame.
    if (nrow(raw_data) == 0) {
      next
    }

    # One point per sample
    data <- kinetic_sample_points(raw_data)
    data$concentration <- i
    data$series <- kinetic_series_labels(data$Sample, data$Replicate)
    obs_summary <- binding_time_summary(data)

    # The untreated control (0 concentration) has no rate to fit; noting it
    # as a warning would flag every correctly designed experiment. It is still
    # drawn in the Binding Curve as the experiment's baseline — a control that
    # does not sit flat at 0 % points at background adduct or carry-over, and
    # the Binding Curve is where that is noticed. It gets no entry in
    # concentration_list, so it stays out of the Per-Concentration Fits table, the
    # concentration tabs and the global fit.
    if (isTRUE(as.numeric(i) == 0)) {
      message(sprintf(
        "  │  %s %s %s: untreated control, not fitted (shown as baseline)",
        if (last) "└─" else "├─",
        fmt_log(0),
        units["Concentration"]
      ))

      binding_table <- rbind(
        binding_table,
        dplyr::left_join(
          data.frame(
            time = sort(unique(c(time_grid, obs_summary$time))),
            predicted_binding = 0
          ),
          obs_summary,
          by = "time"
        ) |>
          dplyr::mutate(
            concentration = i,
            kobs = 0,
            kobs_se = NA_real_,
            skip_reason = NA_character_
          )
      )
      binding_points <- rbind(binding_points, data)
      next
    }

    # Pre-flight: verify data is identifiable before attempting fit
    # Check before logging so skipped concentrations emit a single compact line
    fit_check <- can_fit_kobs(data)
    if (!is.null(fit_check)) {
      branch <- if (last) "└─" else "├─"
      if (grepl("^no response", fit_check)) {
        message(sprintf(
          "  │  %s %s %s %s: no response → k_obs = 0",
          branch,
          .col_warn(warning_sym),
          fmt_log(i),
          units["Concentration"]
        ))
        concentration_list[[i]] <- list(
          kobs = 0,
          kobs_se = NA_real_,
          v = 0,
          plateau = 0,
          hits = data
        )

        binding_table <- rbind(
          binding_table,
          dplyr::left_join(
            data.frame(time = time_grid, predicted_binding = 0),
            obs_summary,
            by = "time"
          ) |>
            dplyr::mutate(
              concentration = i,
              kobs = 0,
              kobs_se = NA_real_,
              skip_reason = NA_character_
            )
        )
        binding_points <- rbind(binding_points, data)
      } else {
        message(sprintf(
          "  │  %s %s %s %s: skipped (%s)",
          branch,
          .col_warn(warning_sym),
          fmt_log(i),
          units["Concentration"],
          fit_check
        ))
        # The measurements are real; only the fit is impossible. Keep the
        # points visible so the concentration does not vanish from the plot
        # without trace, but draw no curve behind them.
        skipped <- rbind(
          skipped,
          data.frame(
            concentration = i,
            reason = fit_check,
            stringsAsFactors = FALSE
          )
        )
        binding_table <- rbind(
          binding_table,
          unfitted_rows(
            obs_summary,
            i,
            fit_check,
            sort(unique(c(time_grid, obs_summary$time)))
          )
        )
        binding_points <- rbind(binding_points, data)
      }
      next
    }

    # Only log the verbose header + timepoints when actually fitting
    log_concentration(
      concentration = i,
      unit = units["Concentration"],
      last = last
    )
    log_timepoints(data = data, unit = units["Time"], last = last)

    fit_error <- NULL
    result <- tryCatch(
      fit_binding_curve(data),
      error = function(e) {
        log_fit_failed(last, conditionMessage(e))
        fit_error <<- conditionMessage(e)
        NULL
      }
    )
    if (is.null(result)) {
      skipped <- rbind(
        skipped,
        data.frame(
          concentration = i,
          reason = if (is.null(fit_error)) {
            "the curve fit did not converge"
          } else {
            fit_error
          },
          stringsAsFactors = FALSE
        )
      )
      binding_table <- rbind(
        binding_table,
        unfitted_rows(
          obs_summary,
          i,
          "the curve fit did not converge",
          sort(unique(c(time_grid, obs_summary$time)))
        )
      )
      binding_points <- rbind(binding_points, data)
      next
    }

    # Predictions on an even grid plus the measured times, so every observed
    # mean lands on a row of the curve table
    grid <- sort(unique(c(time_grid, obs_summary$time)))
    predictions <- data.frame(
      time = grid,
      predicted_binding = result$plateau * (1 - exp(-result$kobs * grid))
    )

    result$predictions <- predictions
    result$hits <- data
    concentration_list[[i]] <- result

    binding_table <- rbind(
      binding_table,
      dplyr::left_join(predictions, obs_summary, by = "time") |>
        dplyr::mutate(
          concentration = i,
          kobs = result$kobs,
          kobs_se = result$kobs_se,
          skip_reason = NA_character_
        )
    )
    binding_points <- rbind(binding_points, data)

    # Log kobs result
    log_kobs_result(
      result = result,
      last = last,
      unit = units["Time"]
    )
  }

  # Reorder concentrations as factor (skip if no concentration was fitted,
  # otherwise binding_table is a zero-column data.frame without `concentration`)
  if ("concentration" %in% names(binding_table)) {
    conc_levels <- sort(
      as.numeric(unique(binding_table$concentration)),
      decreasing = TRUE
    )
    binding_table$concentration <- factor(
      binding_table$concentration,
      levels = conc_levels
    )
    binding_points$concentration <- factor(
      binding_points$concentration,
      levels = conc_levels
    )
  }
  concentration_list[["binding_table"]] <- binding_table
  concentration_list[["binding_points"]] <- binding_points
  concentration_list[["skipped"]] <- skipped

  return(concentration_list)
}

## kinact / KI ----
#
# One global fit of all sample points of all concentrations:
#
#   Binding = P[group] * (1 - exp(-kobs([I]) * t))
#   hyperbolic: kobs = (kinact/KI) * [I] / (1 + [I]/KI)
#   linear:     kobs = (kinact/KI) * [I]
#
# Plateau groups: a concentration whose curve gets close to its plateau within
# the measured time has its own plateau; all other concentrations share one
# (see compute_kinact_ki()). kinact/KI is a fit parameter of its own, so it gets
# a standard error even when kinact and KI cannot be separated. Concentration
# and time are scaled to their maxima inside the fit, which keeps the
# parameters of order one whatever the declared units.

fit_global_kinetics <- function(points, model, groups, start) {
  conc_levels <- sort(unique(points$conc_n))
  np <- max(groups)
  pi_idx <- groups[match(points$conc_n, conc_levels)]
  hyperbolic <- model == "hyperbolic"

  kobs_n <- if (hyperbolic) {
    function(p) p[np + 1] * points$conc_n / (1 + points$conc_n / p[np + 2])
  } else {
    function(p) p[np + 1] * points$conc_n
  }

  lower <- c(rep(0, np), 0, if (hyperbolic) 1e-3)
  upper <- c(rep(100, np), Inf, if (hyperbolic) 1e3)

  fit <- minpack.lm::nls.lm(
    par = start,
    fn = function(p) {
      points$binding - p[pi_idx] * (1 - exp(-kobs_n(p) * points$time_n))
    },
    lower = lower,
    upper = upper,
    control = minpack.lm::nls.lm.control(maxiter = 1000)
  )
  # A fit stopped by the iteration or evaluation limit (or bad input) has not
  # converged; the callers drop it like a fit that failed. 1-4 are the
  # convergence criteria, 6-8 mean no further reduction is possible.
  if (!fit$info %in% c(1:4, 6:8)) {
    stop("global fit did not converge (nls.lm info ", fit$info, ")")
  }
  cov <- nls_lm_covariance(fit, nrow(points), lower, upper)

  list(
    model = model,
    groups = groups,
    par = fit$par,
    vcov = cov$vcov,
    se = cov$se,
    df = cov$df,
    at_bound = cov$at_bound,
    deviance = fit$deviance,
    n = nrow(points),
    np = np,
    conc_levels = conc_levels,
    # Termination code of nls.lm: 1-4 converged, 6-8 no further reduction
    # possible (converged to machine precision); 5/9 hit the evaluation or
    # iteration limit, 0 bad input
    info = fit$info
  )
}

# Fit a model from several starting points and keep the best one.
# - Plateaus: the per-concentration fits averaged per group, plus the plateau
#   of the highest concentration (its curve is the most complete) and a lower
#   variant of it. Low concentrations rarely level off within the measured
#   time, so their own plateau estimates tend to run to 100 %, and a start
#   there can leave the global fit stuck on that bound.
# - kinact/KI: a third of, equal to and three times each initial estimate.
#   Plateau and rate trade off against each other at concentrations whose
#   curve has not levelled off, so a single start can end in a local minimum.
# - KI (hyperbolic model): below, near and above the highest concentration,
#   because the error surface is flat along kinact/KI when the data does not
#   saturate.
fit_global_best <- function(points, model, groups, plateau_start, k2_start) {
  np <- max(groups)
  top <- min(95, max(5, plateau_start[length(plateau_start)]))
  per_group <- vapply(
    seq_len(np),
    function(g) min(95, max(5, mean(plateau_start[groups == g]))),
    numeric(1)
  )
  plateau_starts <- unique(list(per_group, rep(top, np), rep(0.8 * top, np)))
  k2_starts <- unique(as.vector(outer(k2_start, c(1 / 3, 1, 3))))
  ki_starts <- if (model == "hyperbolic") c(0.5, 2, 10) else NA
  combos <- expand.grid(
    p = seq_along(plateau_starts),
    k2 = k2_starts,
    ki = ki_starts
  )

  fits <- lapply(seq_len(nrow(combos)), function(j) {
    start <- c(
      plateau_starts[[combos$p[j]]],
      combos$k2[j],
      if (model == "hyperbolic") combos$ki[j]
    )
    tryCatch(
      fit_global_kinetics(points, model, groups, start),
      error = function(e) NULL
    )
  })
  fits <- Filter(Negate(is.null), fits)
  if (length(fits) == 0) {
    return(NULL)
  }
  # Converged starts often stop in a worse local minimum or on a bound; the
  # best one wins. How many starts reached it is kept as a diagnostic: many
  # independent starts landing in the same minimum is the evidence that it is
  # the global one.
  deviances <- vapply(fits, function(f) f$deviance, numeric(1))
  best <- fits[[which.min(deviances)]]
  best$starts <- nrow(combos)
  best$starts_converged <- length(fits)
  best$starts_at_best <- sum(
    abs(deviances - best$deviance) <= 1e-6 * max(best$deviance, 1e-12)
  )
  best
}

# Extra-sum-of-squares F-test of a nested model pair: p value for the simpler
# fit describing the data as well as the more flexible one
nested_f_test <- function(simple, complex) {
  if (is.null(simple) || is.null(complex)) {
    return(NA_real_)
  }
  extra <- simple$df - complex$df
  if (complex$df <= 0 || extra <= 0) {
    return(NA_real_)
  }
  gain <- max(simple$deviance - complex$deviance, 0)
  f_value <- (gain / extra) / (complex$deviance / complex$df)
  stats::pf(f_value, extra, complex$df, lower.tail = FALSE)
}

# Linear and hyperbolic global fits for one plateau grouping, and the selected
# one: hyperbolic only when it fits significantly better (F-test) and its KI is
# not below the lowest concentration — such a KI would mean every
# concentration is saturated, which a rising kobs contradicts
fit_global_models <- function(
  points,
  groups,
  plateau_start,
  k2_start,
  settings
) {
  linear <- fit_global_best(points, "linear", groups, plateau_start, k2_start)
  if (is.null(linear)) {
    return(NULL)
  }
  hyperbolic <- fit_global_best(
    points,
    "hyperbolic",
    groups,
    plateau_start,
    c(linear$par[linear$np + 1], k2_start)
  )
  p_curvature <- nested_f_test(linear, hyperbolic)
  ki_n <- if (is.null(hyperbolic)) {
    NA_real_
  } else {
    unname(hyperbolic$par[hyperbolic$np + 2])
  }
  significant <- isTRUE(p_curvature < settings$curvature_alpha)
  ki_in_range <- isTRUE(ki_n >= min(points$conc_n))

  list(
    linear = linear,
    hyperbolic = hyperbolic,
    p_curvature = p_curvature,
    ki_n = ki_n,
    significant = significant,
    ki_in_range = ki_in_range,
    selected = if (significant && ki_in_range) hyperbolic else linear
  )
}

# Estimates in declared units from a (scaled) global fit
global_fit_estimates <- function(fit, conc_max, time_max) {
  np <- fit$np
  k2_n <- fit$par[np + 1]
  out <- list(
    ratio = k2_n / (conc_max * time_max),
    ratio_se = fit$se[np + 1] / (conc_max * time_max),
    plateaus = stats::setNames(
      fit$par[fit$groups],
      fit$conc_levels * conc_max
    )
  )

  if (fit$model == "hyperbolic") {
    ki_n <- fit$par[np + 2]
    # kinact = (kinact/KI) * KI; standard error by the delta method
    grad <- c(ki_n, k2_n)
    idx <- c(np + 1, np + 2)
    kinact_var <- as.numeric(t(grad) %*% fit$vcov[idx, idx] %*% grad)
    out$kinact <- k2_n * ki_n / time_max
    out$kinact_se <- sqrt(kinact_var) / time_max
    out$KI <- ki_n * conc_max
    out$KI_se <- fit$se[np + 2] * conc_max
    out$KI_n <- ki_n
    out$KI_at_bound <- fit$at_bound[np + 2]
  }

  out
}

# Fitted binding values of a global fit at the sample points
global_fitted <- function(points, fit) {
  np <- fit$np
  p <- fit$par
  kobs_n <- if (fit$model == "hyperbolic") {
    p[np + 1] * points$conc_n / (1 + points$conc_n / p[np + 2])
  } else {
    p[np + 1] * points$conc_n
  }
  plateau <- p[fit$groups[match(points$conc_n, fit$conc_levels)]]
  plateau * (1 - exp(-kobs_n * points$time_n))
}

# Residual bootstrap: add resampled residuals of the selected fit to its fitted
# values and refit; returns the refitted estimates (one row per resample).
# Residuals are pooled over all samples rather than resampled within each
# concentration x time cell: with two replicates per cell, resampling within
# the cell loses about half of the scatter and gives intervals that are too
# narrow. They are centred and rescaled for the fitted parameters.
bootstrap_global_kinetics <- function(
  points,
  fit,
  conc_max,
  time_max,
  settings
) {
  n_boot <- settings$bootstrap_n
  fitted <- global_fitted(points, fit)
  residuals <- points$binding - fitted
  residuals <- (residuals - mean(residuals)) *
    sqrt(nrow(points) / max(fit$df, 1))

  with_kinetics_seed(kinetics_settings$bootstrap_seed, {
    rows <- lapply(seq_len(n_boot), function(b) {
      boot_points <- points
      boot_points$binding <- fitted +
        residuals[sample.int(length(residuals), replace = TRUE)]
      refit <- tryCatch(
        fit_global_kinetics(boot_points, fit$model, fit$groups, fit$par),
        error = function(e) NULL
      )
      if (is.null(refit)) {
        return(NULL)
      }
      est <- global_fit_estimates(refit, conc_max, time_max)
      data.frame(
        ratio = est$ratio,
        kinact = if (is.null(est$kinact)) NA_real_ else est$kinact,
        KI = if (is.null(est$KI)) NA_real_ else est$KI
      )
    })
    do.call(rbind, rows)
  })
}

# Run expr with a fixed seed without disturbing the session's random stream
with_kinetics_seed <- function(seed, expr) {
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had_seed) {
    old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  }
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  })
  set.seed(seed)
  expr
}

# Early time points that read exactly 0 % while later ones at the same
# concentration show binding: small adduct peaks below the deconvolution peak
# threshold are not reported and turn into 0 %, pulling the early curve down.
early_zero_points <- function(points) {
  flagged <- lapply(split(points, points$conc), function(d) {
    first_positive <- suppressWarnings(min(d$time[d$binding > 0]))
    if (!is.finite(first_positive)) {
      return(NULL)
    }
    d[d$binding == 0 & d$time < first_positive, c("conc", "time")]
  })
  do.call(rbind, flagged)
}

# conc: the concentration the detail names, for convert_kinact_ki_units()
kinact_ki_warning <- function(code, title, detail, conc = NULL) {
  list(code = code, title = title, detail = detail, conc = conc)
}

# Classic two-step fit, shown next to the global fit as a cross-check ----
#
# The textbook route KiwiMS used until September 2026 and most users know from
# general curve-fitting programs: the k_obs of each concentration (the per-concentration
# fits of compute_kobs()) fitted to kobs = kinact * [I] / (KI + [I]),
# unweighted. kinact/KI is the quotient of the two estimates, its standard
# error from the delta method with their covariance. It does not feed any
# result: unweighted, it gives the least precise k_obs (high concentrations,
# curves nearly complete at the first time point) as much say as the precise
# ones, which is why the global fit replaced it. NULL with fewer than three
# concentrations or when the fit fails.
#' @export
classic_two_step <- function(kobs_result) {
  tbl <- kobs_result$kobs_result_table
  if (is.null(tbl) || !nrow(tbl)) {
    return(NULL)
  }
  d <- data.frame(conc = as.numeric(rownames(tbl)), kobs = tbl$kobs)
  d <- d[is.finite(d$conc) & d$conc > 0 & is.finite(d$kobs), , drop = FALSE]
  if (nrow(d) < 3 || max(d$kobs) <= 0) {
    return(NULL)
  }

  # Fitted on scaled values (concentration and k_obs over their maxima), so
  # the parameters are of order one whatever the units
  conc_max <- max(d$conc)
  kobs_max <- max(d$kobs)
  x <- d$conc / conc_max
  y <- d$kobs / kobs_max
  lower <- c(0, 1e-6)
  upper <- c(Inf, 1e6)

  fits <- lapply(c(0.5, 2, 10), function(ki) {
    tryCatch(
      minpack.lm::nls.lm(
        par = c(kinact = 1 + 1 / ki, KI = ki),
        fn = function(p) y - p[1] * x / (p[2] + x),
        lower = lower,
        upper = upper,
        control = minpack.lm::nls.lm.control(maxiter = 1000)
      ),
      error = function(e) NULL
    )
  })
  fits <- Filter(Negate(is.null), fits)
  if (!length(fits)) {
    return(NULL)
  }
  fit <- fits[[which.min(vapply(fits, function(f) f$deviance, numeric(1)))]]
  cov <- nls_lm_covariance(fit, nrow(d), lower, upper)

  kinact_n <- unname(fit$par[1])
  ki_n <- unname(fit$par[2])
  # d(kinact/KI) / d(kinact, KI)
  grad <- c(1 / ki_n, -kinact_n / ki_n^2)
  ratio_var <- as.numeric(t(grad) %*% cov$vcov %*% grad)

  list(
    kinact = kinact_n * kobs_max,
    kinact_se = cov$se[1] * kobs_max,
    KI = ki_n * conc_max,
    KI_se = cov$se[2] * conc_max,
    ratio = kinact_n / ki_n * kobs_max / conc_max,
    ratio_se = if (is.finite(ratio_var)) {
      sqrt(ratio_var) * kobs_max / conc_max
    } else {
      NA_real_
    },
    n_concentrations = nrow(d)
  )
}

compute_kinact_ki <- function(
  kobs_result,
  units,
  settings = resolve_kinetics_settings()
) {
  conc_names <- setdiff(
    names(kobs_result),
    c(
      "binding_table",
      "binding_points",
      "binding_plot",
      "kobs_result_table",
      "skipped"
    )
  )
  warnings <- list()
  add_warning <- function(w) {
    log_kinact_ki_warning(w$title, w$detail)
    warnings[[length(warnings) + 1]] <<- w
  }

  # Sample points of all fitted concentrations. Concentrations without any
  # response carry no information on the rate (their plateau fits 0 %, which
  # makes any kobs fit equally well) and are left out of the global fit.
  points <- do.call(
    rbind,
    lapply(conc_names, function(i) {
      entry <- kobs_result[[i]]
      if (is.null(entry$hits) || isTRUE(entry$kobs == 0)) {
        return(NULL)
      }
      data.frame(
        conc = as.numeric(i),
        time = entry$hits$time,
        binding = entry$hits$binding,
        series = entry$hits$series,
        sample = entry$hits$Sample
      )
    })
  )

  n_conc <- if (is.null(points)) 0 else length(unique(points$conc))
  if (n_conc < 3) {
    log_kinact_ki_warning(sprintf(
      "Fit skipped: %d concentration(s) with a response, at least 3 required",
      n_conc
    ))
    return(NULL)
  }

  conc_max <- max(points$conc)
  time_max <- max(points$time)
  points$conc_n <- points$conc / conc_max
  points$time_n <- points$time / time_max

  # Starting values from the per-concentration fits: their plateaus, and the
  # slope through the origin of kobs against concentration
  conc_levels <- sort(unique(points$conc))
  # (kept inside the 0-100 % bounds, see binding_start_values())
  plateau_start <- vapply(
    conc_levels,
    function(c0) {
      p <- kobs_result[[as.character(c0)]]$plateau
      if (is.null(p) || !is.finite(p)) 50 else min(95, max(5, p))
    },
    numeric(1)
  )
  kobs_n <- vapply(
    conc_levels,
    function(c0) kobs_result[[as.character(c0)]]$kobs * time_max,
    numeric(1)
  )
  cn <- conc_levels / conc_max
  k2_start <- max(sum(cn * kobs_n) / sum(cn^2), 1e-6)

  # A second start that does not rely on the per-concentration fits (which are
  # unreliable when no curve levels off): kobs from the log-linearised binding
  # assuming a 100 % plateau, then the slope through the origin
  early <- points[points$binding > 0 & points$binding < 90, ]
  if (nrow(early) > 0) {
    kobs_lin <- -log(1 - early$binding / 100) / early$time_n
    k2_data <- sum(early$conc_n * kobs_lin) / sum(early$conc_n^2)
    if (is.finite(k2_data) && k2_data > 0) {
      k2_start <- c(k2_start, k2_data)
    }
  }

  # 1) Plateau groups. A plateau can only be estimated from a curve that gets
  #    close to it within the measured time; for a curve that is still rising,
  #    plateau and rate trade off against each other, and free plateaus there
  #    can fake curvature or bias kinact/KI. So: fit with one shared plateau,
  #    then give every concentration whose curve reaches at least
  #    plateau_min_reached of its plateau by the last time point a plateau of
  #    its own; all others keep sharing one.
  alpha <- settings$curvature_alpha
  nc <- length(conc_levels)
  shared_models <- fit_global_models(
    points,
    rep(1L, nc),
    plateau_start,
    k2_start,
    settings
  )
  if (is.null(shared_models)) {
    log_kinact_ki_warning("Fit failed: the global model did not converge")
    return(NULL)
  }

  shared_est <- global_fit_estimates(shared_models$selected, conc_max, time_max)
  kobs_shared <- if (shared_models$selected$model == "hyperbolic") {
    shared_est$ratio * conc_levels / (1 + conc_levels / shared_est$KI)
  } else {
    shared_est$ratio * conc_levels
  }
  reached <- 1 - exp(-kobs_shared * time_max)
  resolved <- reached >= settings$plateau_min_reached
  groups <- if (any(resolved)) {
    # Unresolved concentrations share group 1 (when there are any), resolved
    # ones get consecutive groups of their own. (Tying the unresolved ones to
    # the plateau of the lowest resolved concentration instead biased
    # kinact/KI in simulations where the plateau truly rises with
    # concentration.)
    g <- integer(nc)
    offset <- if (any(!resolved)) 1L else 0L
    g[!resolved] <- 1L
    g[resolved] <- offset + seq_len(sum(resolved))
    g
  } else {
    rep(1L, nc)
  }

  models <- if (max(groups) == 1L) {
    shared_models
  } else {
    fit_global_models(points, groups, plateau_start, k2_start, settings)
  }
  if (is.null(models)) {
    models <- shared_models
    groups <- rep(1L, nc)
  }

  linear_fit <- models$linear
  hyperbolic_fit <- models$hyperbolic
  p_curvature <- models$p_curvature
  ki_n_hyp <- models$ki_n
  significant_curvature <- models$significant
  ki_in_range <- models$ki_in_range
  curved <- identical(models$selected, hyperbolic_fit) &&
    !is.null(hyperbolic_fit)

  selected <- models$selected
  est <- global_fit_estimates(selected, conc_max, time_max)

  # Separate kinact and KI only when KI is actually pinned down by the data
  ki_rel_se <- NA_real_
  determinable <- FALSE
  if (curved) {
    ki_rel_se <- est$KI_se / est$KI
    determinable <- !isTRUE(est$KI_at_bound) &&
      is.finite(ki_rel_se) &&
      ki_rel_se <= settings$ki_max_rel_se &&
      est$KI_n <= settings$ki_max_over_conc
  }

  status <- if (determinable) {
    "saturated"
  } else if (curved) {
    "ki_undetermined"
  } else {
    "linear"
  }

  conc_unit <- units[["Concentration"]]
  time_unit <- units[["Time"]]

  if (significant_curvature && !ki_in_range) {
    add_warning(kinact_ki_warning(
      "curvature_implausible",
      "Curvature not interpretable",
      sprintf(
        paste(
          "The hyperbolic model fits better (p = %s) only with KI (%s %s)",
          "below the lowest concentration; a linear model is used."
        ),
        fmt_log(p_curvature, 2),
        fmt_log(ki_n_hyp * conc_max),
        conc_unit
      ),
      conc = list(value = ki_n_hyp * conc_max, unit = conc_unit)
    ))
  }

  if (status == "linear") {
    add_warning(kinact_ki_warning(
      "no_saturation",
      "Saturation not reached",
      sprintf(
        paste(
          "k_obs increases linearly up to the highest concentration (%s %s%s).",
          "kinact and KI cannot be determined separately; only kinact/KI is",
          "reported."
        ),
        fmt_log(conc_max),
        conc_unit,
        if (is.finite(p_curvature)) {
          paste("; curvature p =", fmt_log(p_curvature, 2))
        } else {
          ""
        }
      ),
      conc = list(value = conc_max, unit = conc_unit)
    ))
  } else if (status == "ki_undetermined") {
    add_warning(kinact_ki_warning(
      "ki_undetermined",
      "KI not determinable",
      sprintf(
        paste(
          "k_obs shows curvature (p = %s), but KI (%s %s) is %s.",
          "kinact and KI are extrapolated; only kinact/KI is reported."
        ),
        fmt_log(p_curvature, 2),
        fmt_log(est$KI),
        conc_unit,
        if (isTRUE(est$KI_at_bound)) {
          "at the limit of the search range"
        } else if (est$KI_n > settings$ki_max_over_conc) {
          sprintf(
            "%s× the highest concentration",
            fmt_log(est$KI_n, 2)
          )
        } else {
          sprintf("subject to an uncertainty of ±%s %%", round(100 * ki_rel_se))
        }
      ),
      conc = list(value = est$KI, unit = conc_unit)
    ))
  }

  # Bootstrap confidence intervals
  boot <- bootstrap_global_kinetics(
    points,
    selected,
    conc_max,
    time_max,
    settings
  )
  n_boot_ok <- if (is.null(boot)) 0L else nrow(boot)
  ci <- function(x) {
    if (n_boot_ok < settings$bootstrap_min_success * settings$bootstrap_n) {
      return(c(NA_real_, NA_real_))
    }
    # Type 6 takes the (B + 1) p-th ordered refit: with 999 refits exactly
    # the 25th and 975th
    unname(stats::quantile(x, c(0.025, 0.975), type = 6, na.rm = TRUE))
  }
  ratio_ci <- if (n_boot_ok > 0) ci(boot$ratio) else c(NA_real_, NA_real_)
  if (all(is.na(ratio_ci))) {
    add_warning(kinact_ki_warning(
      "bootstrap",
      "No confidence interval",
      sprintf(
        "Only %d of %d bootstrap refits converged.",
        n_boot_ok,
        settings$bootstrap_n
      )
    ))
  }

  # Plateaus that differ between concentrations. The kinetic model assumes one
  # maximum occupancy; clearly different plateaus point at effects it does not
  # describe (inhibitor depletion or instability, protein degradation), and
  # kinact/KI can be biased by them.
  group_plateaus <- tapply(unname(est$plateaus), groups, mean)
  if (
    length(group_plateaus) >= 2 &&
      diff(range(group_plateaus)) > settings$plateau_max_spread
  ) {
    add_warning(kinact_ki_warning(
      "plateau_spread",
      "Plateaus differ",
      sprintf(
        paste(
          "Plateaus range from %s %% to %s %% across concentrations, whereas the",
          "model assumes one maximum occupancy. kinact/KI may be biased, e.g. by",
          "inhibitor depletion or instability."
        ),
        round(min(group_plateaus)),
        round(max(group_plateaus))
      )
    ))
  }

  # Low-intensity adducts reported as 0 %
  zeros <- early_zero_points(points)
  if (!is.null(zeros) && nrow(zeros) > 0) {
    add_warning(kinact_ki_warning(
      "early_zero",
      "Early 0 % readings",
      sprintf(
        paste(
          "%d early sample(s) at %d concentration(s) show 0 %% before the onset",
          "of binding. Adduct peaks below the deconvolution peak threshold are",
          "recorded as 0 %%, which lowers the initial curve."
        ),
        nrow(zeros),
        length(unique(zeros$conc))
      )
    ))
  }

  # Parameter table (kinact, KI) — NA where not determinable
  t_p <- function(estimate, se, df) {
    t_value <- estimate / se
    c(t_value, 2 * stats::pt(-abs(t_value), df))
  }
  params <- matrix(
    NA_real_,
    nrow = 2,
    ncol = 4,
    dimnames = list(
      c("kinact", "KI"),
      c("Estimate", "Std. Error", "t value", "Pr(>|t|)")
    )
  )
  if (status == "saturated") {
    params["kinact", ] <- c(
      est$kinact,
      est$kinact_se,
      t_p(est$kinact, est$kinact_se, selected$df)
    )
    params["KI", ] <- c(est$KI, est$KI_se, t_p(est$KI, est$KI_se, selected$df))
  }

  ratio <- c(
    Estimate = est$ratio,
    `Std. Error` = est$ratio_se,
    `t value` = NA_real_,
    `Pr(>|t|)` = NA_real_,
    `CI 2.5%` = ratio_ci[1],
    `CI 97.5%` = ratio_ci[2]
  )
  ratio[c("t value", "Pr(>|t|)")] <- t_p(est$ratio, est$ratio_se, selected$df)

  kinact_ci <- c(NA_real_, NA_real_)
  ki_ci <- c(NA_real_, NA_real_)
  if (status == "saturated" && n_boot_ok > 0) {
    kinact_ci <- ci(boot$kinact)
    ki_ci <- ci(boot$KI)
  }

  # Per-series fits: the same model on each replicate series on its own,
  # showing how much a complete repeat of the experiment varies
  series <- NULL
  labels <- unique(stats::na.omit(points$series))
  if (length(labels) >= 2) {
    series <- do.call(
      rbind,
      lapply(sort_series(labels), function(s) {
        sp <- points[!is.na(points$series) & points$series == s, ]
        if (length(unique(sp$conc)) < 3) {
          return(NULL)
        }
        levels_s <- sort(unique(sp$conc_n))
        pos <- match(levels_s, selected$conc_levels)
        groups_s <- match(groups[pos], sort(unique(groups[pos])))
        sfit <- fit_global_best(
          sp,
          selected$model,
          groups_s,
          unname(est$plateaus[pos]),
          c(selected$par[selected$np + 1], k2_start)
        )
        if (is.null(sfit)) {
          return(NULL)
        }
        sest <- global_fit_estimates(sfit, conc_max, time_max)
        data.frame(
          series = s,
          ratio = sest$ratio,
          ratio_se = sest$ratio_se,
          kinact = if (status == "saturated") sest$kinact else NA_real_,
          KI = if (status == "saturated") sest$KI else NA_real_,
          n = nrow(sp)
        )
      })
    )
    if (!is.null(series) && nrow(series) < 2) {
      series <- NULL
    }
  }

  # Fitted kobs curve of the selected model plus the per-concentration kobs
  conc_grid <- seq(0, conc_max, length.out = kinetics_settings$curve_points + 1)
  predicted_kobs <- if (selected$model == "hyperbolic") {
    est$ratio * conc_grid / (1 + conc_grid / est$KI)
  } else {
    est$ratio * conc_grid
  }
  kobs_table <- kobs_result$kobs_result_table
  kobs_points <- data.frame(
    conc = as.numeric(rownames(kobs_table)),
    kobs = kobs_table$kobs,
    kobs_se = kobs_table$kobs_se
  )
  kobs_data <- dplyr::full_join(
    data.frame(conc = conc_grid, predicted_kobs = predicted_kobs),
    kobs_points,
    by = "conc"
  ) |>
    dplyr::arrange(conc)

  # Per-sample fitted values and residuals of the selected global fit, and the
  # plateau of every concentration (for the diagnostics plots)
  fitted_points <- data.frame(
    conc = points$conc,
    time = points$time,
    binding = points$binding,
    fitted = global_fitted(points, selected),
    series = points$series,
    sample = points$sample
  )
  fitted_points$residual <- fitted_points$binding - fitted_points$fitted

  group_sizes <- tabulate(groups, nbins = max(groups))
  plateau_table <- data.frame(
    conc = conc_levels,
    plateau = unname(est$plateaus),
    plateau_single = vapply(
      conc_levels,
      function(c0) {
        p <- kobs_result[[as.character(c0)]]$plateau
        if (is.null(p)) NA_real_ else p
      },
      numeric(1)
    ),
    reached = reached,
    group = groups,
    # A concentration fits its own plateau when it is alone in its group
    own = group_sizes[groups] == 1L
  )

  hyperbolic_est <- if (is.null(hyperbolic_fit)) {
    NULL
  } else {
    global_fit_estimates(hyperbolic_fit, conc_max, time_max)
  }

  # The classic two-step result for comparison, and whether it lies inside
  # the 95 % interval of the global fit (NA without an interval)
  two_step <- classic_two_step(kobs_result)
  if (!is.null(two_step)) {
    two_step$within_ci <- if (all(is.finite(ratio_ci))) {
      two_step$ratio >= ratio_ci[1] && two_step$ratio <= ratio_ci[2]
    } else {
      NA
    }
  }

  list(
    Params = params,
    Ratio = ratio,
    Params_CI = rbind(kinact = kinact_ci, KI = ki_ci),
    Status = status,
    Model = selected$model,
    Fit = list(
      n_points = nrow(points),
      n_concentrations = n_conc,
      max_concentration = conc_max,
      plateau_groups = stats::setNames(groups, conc_levels),
      plateau_reached = stats::setNames(reached, conc_levels),
      p_curvature = p_curvature,
      KI_hyperbolic = ki_n_hyp * conc_max,
      KI_hyperbolic_at_bound = isTRUE(hyperbolic_est$KI_at_bound),
      ratio_hyperbolic = if (is.null(hyperbolic_est)) {
        NA_real_
      } else {
        hyperbolic_est$ratio
      },
      ratio_linear = global_fit_estimates(linear_fit, conc_max, time_max)$ratio,
      KI_rel_se = ki_rel_se,
      df = selected$df,
      rss_linear = linear_fit$deviance,
      rss_hyperbolic = if (is.null(hyperbolic_fit)) {
        NA_real_
      } else {
        hyperbolic_fit$deviance
      },
      plateaus = est$plateaus,
      bootstrap_n = settings$bootstrap_n,
      bootstrap_ok = n_boot_ok,
      # Multi-start of the selected fit: starts run, converged, and ending in
      # the best minimum
      starts = selected$starts,
      starts_converged = selected$starts_converged,
      starts_at_best = selected$starts_at_best
    ),
    # The thresholds this result was produced with travel with it: a stored
    # result stays readable even after the analyst changes the settings
    Settings = settings,
    Series = series,
    Two_Step = two_step,
    Warnings = warnings,
    Points = fitted_points,
    Plateaus = plateau_table,
    Bootstrap = boot,
    Kobs_Data = kobs_data
  )
}
