# app/logic/conversion_run.R

# Running the conversion over the samples and summarising its hits

box::use(
  app / logic / conversion_constants[warning_sym, hit_preference_rules],
  app / logic / conversion_labels[hit_preference_rule],
  app /
    logic /
    conversion_log[
      .col_err,
      log_alert,
      log_done,
      log_err_binding,
      log_err_cols,
      log_err_no_df,
      log_intensities,
      log_result,
      log_start,
    ],
  app /
    logic /
    hit_search[
      check_hits,
      get_peaks,
      is_complex_row,
      unbound_species,
    ],
  app / logic / ms_formats[ms_sample_base],
)

# Conversion of intensities to fractional % binding
conversion <- function(hits) {
  # Check 'hits' argument validity
  if (!is.data.frame(hits) || nrow(hits) < 1) {
    log_err_no_df()
    return(NULL)
  } else if (ncol(hits) != 16) {
    log_err_cols(ncol(hits))
    return(NULL)
  } else if (all(is.na(hits$intensity))) {
    # Case no complex hits. With an unbound species detected the binding is a
    # measured 0 % (below the adduct detection limit). Without any peak of the
    # declared protein - neither unbound nor complex: a failed acquisition, or
    # a converted protein whose adduct is not declared - it is 0 / 0, not
    # measured. NA rather than 0, which would pull the kinetic fits down (a
    # failed sample is "no data", Resnick et al. 2019, JACS 141, 8951).
    I_total <- sum(unbound_species(hits)$prot_intensity) # Total intensity
    measured <- I_total > 0
    if (!measured) {
      log_alert("No protein or complex peak found, binding not measurable")
    }
    hits <- dplyr::mutate(hits, `%binding` = if (measured) 0 else NA_real_)
    hits <- dplyr::mutate(
      hits,
      `%binding_tot` = if (measured) 0 else NA_real_,
      .before = peak
    )
  } else {
    # Complex signal. Counted per peak, not per row: one peak can carry several
    # interpretations (different compounds, mass shifts or protein species) and
    # must contribute its intensity only once.
    complex_peaks <- hits[!is.na(hits$intensity), c("peak", "intensity")]
    complex_peaks <- complex_peaks[!duplicated(complex_peaks$peak), ]
    I_complex <- sum(complex_peaks$intensity)

    # Unbound signal, summed over all detected protein species. Every declared
    # mass is a proteoform of the same protein, so all of their apo peaks belong
    # to the unbound pool the occupancy is measured against.
    I_prot <- sum(unbound_species(hits)$prot_intensity)

    # Total intensity
    I_total <- I_complex + I_prot

    # Protein only binding
    perc_bind_prot <- I_prot / I_total

    # Adding %Binding values to hit data frame. Rows of an unbound species carry
    # no complex signal and therefore no binding. A peak claimed by several
    # preferred interpretations - complexes of different proteoforms, or of
    # different compounds - is split evenly between them, so the per-row
    # values still add up to the total instead of counting the peak twice.
    # This is bookkeeping for the row values only: the binding of a single
    # proteoform treats such a peak as not resolvable (proteoform_binding()).
    n_claims <- stats::ave(
      as.numeric(hits$preferred %in% TRUE),
      hits$peak,
      FUN = sum
    )
    n_claims[is.na(n_claims) | n_claims < 1] <- 1
    hits <- dplyr::mutate(
      hits,
      `%binding` = dplyr::if_else(
        is.na(intensity),
        0,
        intensity / n_claims / I_total
      )
    )
    hits <- dplyr::mutate(
      hits,
      `%binding_tot` = I_complex / I_total,
      .before = peak
    )

    # Plausibility check
    total_relBinding <- hits$`%binding_tot`[1] + perc_bind_prot
    if (!isTRUE(all.equal(total_relBinding, 1))) {
      log_err_binding()
      return(NULL)
    }

    # Log computed relative binding values
    log_intensities(
      I_total,
      I_prot,
      I_complex
    )
  }

  # Change column names
  colnames(hits) <- c(
    "Well",
    "Sample",
    "Protein",
    "Mw Protein [Da]",
    "Measured Mw Protein [Da]",
    "Delta Mw Protein [Da]",
    "Protein Intensity",
    "Total % Binding",
    "Peak [Da]",
    "Intensity",
    "Compound",
    "Compound Mw [Da]",
    "Delta Mw Compound [Da]",
    "Binding Stoichiometry",
    "Preferred",
    "% Correct",
    "% Unmatched",
    "% Binding"
  )

  return(hits)
}

# Log hits summary
log_hits_summary <- function(hits_summarized) {
  # Quality metrics are sample-level values repeated on every hit row, so they
  # are averaged per sample - otherwise samples with more rows would weigh more
  per_sample <- hits_summarized[!duplicated(hits_summarized$Sample), ]
  unmatched_vals <- as.numeric(per_sample[["% Unmatched"]])
  correct_vals <- as.numeric(per_sample[["% Correct"]])
  mean_unmatched <- mean(unmatched_vals, na.rm = TRUE)
  sd_unmatched <- stats::sd(unmatched_vals, na.rm = TRUE)
  mean_correct <- mean(correct_vals, na.rm = TRUE)
  sd_correct <- stats::sd(correct_vals, na.rm = TRUE)

  message(sprintf(
    "SUMMARIZING HITS\n  │\n  ├─ %s sample(s) screened\n  ├─ %s hit(s) detected in total\n  ├─ Unmatched: %.2f%% (SD: %.2f%%)\n  └─ Correct:   %.2f%% (SD: %.2f%%)\n",
    length(unique(hits_summarized$Sample)),
    sum(is_complex_row(hits_summarized)),
    mean_unmatched,
    sd_unmatched,
    mean_correct,
    sd_correct
  ))
}

# Add screened hits to result list
#' @export
add_hits <- function(
  results,
  sample_table,
  protein_table,
  compound_table,
  peak_tolerance,
  max_multiples,
  session,
  ns,
  kinact_ki = FALSE,
  config = NULL,
  preference = names(hit_preference_rules)[1]
) {
  samples <- names(results$deconvolution)
  preference <- hit_preference_rule(preference)
  compound_mw <- as.matrix(compound_table[, -1])
  rownames(compound_mw) <- compound_table[, 1]

  for (i in seq_along(samples)) {
    log_start(samples[i])

    st_key <- ms_sample_base(sample_table$Sample)
    s_key <- ms_sample_base(samples[i])
    present_protein <- sample_table$Protein[st_key == s_key]
    present_cmp <- sample_table[
      st_key == s_key,
      grep("Compound", names(sample_table))
    ]

    # Determine well position if config is present
    sample_well <- NA
    if (
      !is.null(config) &&
        "Well" %in% names(config) &&
        "Sample" %in% names(config)
    ) {
      cfg_key <- ms_sample_base(config[["Sample"]])
      idx <- match(s_key, cfg_key)
      if (!is.na(idx)) {
        raw_well <- as.character(config[["Well"]][idx])
        if (!is.na(raw_well) && nzchar(trimws(raw_well))) {
          sample_well <- sub("^.*:", "", raw_well)
        }
      }
    }

    peaks <- get_peaks(result_sample = samples[i], results = results)

    # Hit search
    hits_df <- check_hits(
      sample_table = sample_table,
      protein_mw = protein_table[protein_table$Protein == present_protein, ],
      # %in%, not ==: a sample can list several compounds, and comparing the
      # compound column against that one-row frame picked none or a wrong one
      compound_mw = compound_table[
        compound_table$Compound %in% unlist(present_cmp),
      ],
      peaks = peaks,
      peak_tolerance = peak_tolerance,
      max_multiples = max_multiples,
      sample = samples[i],
      well = sample_well,
      preference = preference
    )

    # Calculate quality metrics unmatched[%] and correct[%]
    hits_df <- assess_quality(hits = hits_df, peaks = peaks)

    # Log hit search result
    log_result(
      sum(!is.na(hits_df$cmp_mass)),
      hits_df$unmatched[1],
      hits_df$correct[1]
    )

    # Conversion of relative intensities to Binding [%]
    # Add resulting hits data frame to sample
    results$deconvolution[[samples[i]]][[
      "hits"
    ]] <- conversion(hits_df)

    log_done()
  }

  return(results)
}

# Calculate quality metrics unmatched[%] and correct[%]
assess_quality <- function(hits, peaks) {
  if (nrow(peaks) != 0) {
    total_peak_intensity <- sum(peaks$intensity)
    detected_species <- c(hits$measured_prot, hits$peak)
    known_peak_intensity <- sum(peaks$intensity[
      peaks$mass %in% detected_species
    ])

    # Ratio first: 100 * a / a can land one ulp off 100, which plots that
    # autoscale to the data then zoom into as if it were a real spread
    hits$correct <- correct <- 100 *
      (known_peak_intensity / total_peak_intensity)
    hits$unmatched <- 100 - correct
  } else {
    # Assigned separately so correct precedes unmatched, the column order
    # conversion() relies on when naming the columns
    hits$correct <- NA
    hits$unmatched <- NA
  }

  return(hits)
}

# Concatenate and extract all hits data frames from all samples
#' @export
summarize_hits <- function(result_list, sample_table) {
  # Get samples from result list without session and output elements
  samples <- names(result_list$deconvolution)

  # Prepare empty hits data frame
  hits_summarized <- data.frame()

  for (i in samples) {
    hits_summarized <- rbind(
      hits_summarized,
      result_list$deconvolution[[i]]$hits
    )
  }

  conc_time <- names(sample_table)[unlist(sapply(
    c("Concentration", "Time"),
    grep,
    names(sample_table)
  ))]

  if (length(conc_time) == 2) {
    sample_table_join <- sample_table[, c("Sample", conc_time)]
    sample_table_join$Sample <- ms_sample_base(sample_table_join$Sample)
    # The Samples handsontable keeps these columns as text for display; sorted
    # as text, 10 would come before 2 with the values themselves still right
    sample_table_join[conc_time] <- lapply(
      sample_table_join[conc_time],
      function(x) {
        if (!is.character(x)) {
          return(x)
        }
        num <- suppressWarnings(as.numeric(x))
        # A column that is not numbers after all stays as it is
        if (any(is.na(num) & !is.na(x))) x else num
      }
    )
    hits_summarized$Sample <- ms_sample_base(hits_summarized$Sample)

    hits_summarized <- hits_summarized |>
      dplyr::left_join(sample_table_join, by = "Sample") |>
      dplyr::mutate(binding = `Total % Binding` * 100) |>
      dplyr::arrange(dplyr::across(all_of(conc_time)))
  }

  # Join Replicate from sample_table if available
  if ("Replicate" %in% names(sample_table)) {
    rep_join <- sample_table[, c("Sample", "Replicate"), drop = FALSE]
    rep_join$Sample <- ms_sample_base(rep_join$Sample)
    hs_key <- ms_sample_base(hits_summarized$Sample)
    hits_summarized$Replicate <- rep_join$Replicate[match(
      hs_key,
      rep_join$Sample
    )]
  }

  # Log hits summary
  log_hits_summary(hits_summarized)

  return(hits_summarized)
}

# Function perform checks for kinact/KI analysis prerequisites
#' @export
check_filter_hits <- function(result_list) {
  # Check if hits summary is present and contains hits
  if (
    is.null(result_list$hits_summary) || nrow(result_list$hits_summary) == 0
  ) {
    message(sprintf(
      "  └─ %s No hits detected in any sample. Skipping binding kinetics analysis.",
      .col_err(warning_sym)
    ))
    return(NULL)
  }

  # Filter NA
  hits_summary <- result_list$hits_summary |>
    dplyr::filter(!is.na(binding))

  # Summarize filtered hits by concentration. Counted per sample, not per row:
  # one sample yields one hit row per compound, mass shift and protein species,
  # which would otherwise let a single measurement satisfy the count below.
  tab <- hits_summary |>
    dplyr::group_by(dplyr::pick(dplyr::contains("Concentration"))) |>
    dplyr::summarise(
      count = if ("Sample" %in% names(hits_summary)) {
        dplyr::n_distinct(Sample)
      } else {
        dplyr::n()
      },
      .groups = "drop"
    )

  # Assign concentration column
  conc_col <- names(tab)[1]

  # Check if >= 3 non-zero concentrations are present
  nonzero_conc <- !is.na(tab[[conc_col]]) & tab[[conc_col]] != 0
  if (sum(nonzero_conc) < 3) {
    message(
      "  │  ├─ At least 3 different non-zero concentrations are required.\n",
      "  │  └─ Skipping binding kinetics analysis."
    )
    return(NULL)
  }

  # Check if concentrations have enough data points
  # Requirement: At least 3 non-zero concentrations must have >= 3 hits
  valid_concs <- sum(tab$count[nonzero_conc] >= 3)

  if (valid_concs < 3) {
    message(
      "  │  ├─ 3 hits per concentration are required.\n",
      "  │  ├─ Only ",
      valid_concs,
      " non-zero concentrations meet this threshold.\n",
      "  │  └─ Skipping binding kinetics analysis."
    )
    return(NULL)
  }

  # Check if concentrations cover enough distinct time points
  # Requirement: k_obs is fitted against time with two free parameters, so at
  # least 3 non-zero concentrations must carry >= 2 distinct non-zero times.
  # Without this, a single-time-point design passes the hit count check above
  # and then fails silently for every concentration inside compute_kobs().
  time_col <- grep("^Time", names(hits_summary), value = TRUE)[1]
  if (!is.na(time_col)) {
    timepoints <- hits_summary |>
      dplyr::group_by(dplyr::pick(dplyr::contains("Concentration"))) |>
      dplyr::summarise(
        timepoints = {
          t <- as.numeric(.data[[time_col]])
          dplyr::n_distinct(t[!is.na(t) & t != 0])
        },
        .groups = "drop"
      )
    tab$timepoints <- timepoints$timepoints[match(
      tab[[conc_col]],
      timepoints[[conc_col]]
    )]
    valid_time_concs <- sum(tab$timepoints[nonzero_conc] >= 2, na.rm = TRUE)

    if (valid_time_concs < 3) {
      message(
        "  │  ├─ 2 distinct non-zero time points per concentration are required.\n",
        "  │  ├─ Only ",
        valid_time_concs,
        " non-zero concentrations meet this threshold.\n",
        "  │  └─ Skipping binding kinetics analysis."
      )
      return(NULL)
    }
  }

  return(hits_summary)
}
