# app/logic/hit_search.R

# Hit search: matching the peaks of a sample to the declared proteins and
# compounds, and the ambiguities among the declared masses

box::use(
  app / logic / conversion_constants[hit_preference_rules],
  app / logic / conversion_input[read_xlsx_plain],
  app /
    logic /
    conversion_labels[
      fmt_species_mass,
      hit_preference_rule,
      interpretation_label,
    ],
  app /
    logic /
    conversion_log[
      log_ambiguous_peak,
      log_species_complex_overlap,
      log_status,
    ],
)

# Read in file containing the peaks picked from spectrum
#' @export
get_peaks <- function(peak_file = NULL, result_sample, results) {
  if (
    is.null(peak_file) &
      is.character(result_sample) &
      is.list(results)
  ) {
    peaks <- results$deconvolution[[which(
      result_sample == names(results$deconvolution)
    )]]$peaks
  } else {
    # Check if path valid
    if (!file.exists(peak_file)) {
      warning("File does not exist.")
      return(NULL)
    }

    # Read peaks.dat file
    tryCatch(
      {
        peaks <- read.delim(peak_file, header = FALSE, sep = " ")
      },
      error = function(e) {
        warning("Error reading peaks file: ", e$message)
        return(NULL)
      }
    )
  }

  # Check if data frame valid
  if (ncol(peaks) < 2) {
    warning(
      "Peaks file contains less than 2 fields. Expected: Mass, Intensity."
    )
    return(NULL)
  } else if (ncol(peaks) > 2) {
    warning(
      "Peaks file contains ",
      ncol(peaks),
      " fields. Expected are two fields: Mass, Intensity."
    )
    peaks <- peaks[, 1:2]
  }

  if (!all(sapply(peaks, class) == "numeric")) {
    warning(
      "Wrong data type(s) detected: ",
      paste(sapply(peaks, class), collapse = ", "),
      ". Only numeric is allowed."
    )
    return(NULL)
  }

  # Set names
  names(peaks) <- c("mass", "intensity")

  if (nrow(peaks) != 0) {
    # Normalize peaks
    peaks$intensity <- peaks$intensity / max(peaks$intensity) * 100
  }

  # Message information
  log_status(nrow(peaks), peaks$mass)

  return(peaks)
}

# Read file containing protein Mw
get_protein_mw <- function(mw_file) {
  # Check if path valid
  if (!file.exists(mw_file)) {
    warning("File does not exist.")
    return(NULL)
  }

  # Read Protein MW file
  protein_mw <- readLines(mw_file)

  if (length(protein_mw)) {
    message(
      "-> Protein Mw file contains ",
      length(protein_mw),
      " molecular weight value(s)"
    )
  } else {
    warning("Protein Mw file is empty")
    return(NULL)
  }

  # Return protein mw
  return(as.numeric(protein_mw))
}

# Read file containing compound mass and mass shifts
# Read in compound files in different formats (CSV, TSV, Excel)
# Specify header = TRUE if file contains header and header = FALSE if file has no header
get_compound_matrix <- function(compound_file, header = TRUE) {
  # Check if path valid
  if (!file.exists(compound_file)) {
    warning("File does not exist.")
    return(NULL)
  }

  # Skip header row
  skip <- ifelse(header, 1, 0)

  # Determine file extension
  file_ext <- tolower(tools::file_ext(compound_file))

  # Read file based on extension
  tryCatch(
    {
      if (file_ext == "csv") {
        compounds <- utils::read.csv(
          compound_file,
          header = FALSE,
          skip = skip,
          stringsAsFactors = FALSE,
          strip.white = TRUE,
          na.strings = c("", "NA")
        )
      } else if (file_ext == "tsv" || file_ext == "txt") {
        compounds <- utils::read.delim(
          compound_file,
          header = FALSE,
          skip = skip,
          stringsAsFactors = FALSE,
          strip.white = TRUE,
          na.strings = c("", "NA")
        )
      } else if (file_ext == "xlsx") {
        compounds <- read_xlsx_plain(compound_file, skip = skip)
      } else {
        warning("Unsupported file format: ", file_ext)
        return(NULL)
      }
    },
    error = function(e) {
      warning("Error reading compounds file: ", e$message)
      return(NULL)
    }
  )

  # Check if data frame valid
  if (ncol(compounds) < 2) {
    warning(
      "Compounds file contains just one field. Expected at least two: Compound_Name, Compound_Mass."
    )
    return(NULL)
  } else if (ncol(compounds) > 10) {
    warning(
      "Compounds file contains ",
      ncol(compounds),
      " fields. Only the compound name and nine mass shifts are allowed."
    )
    return(NULL)
  }

  # Check if data types correct
  if (!is.character(compounds[[1]])) {
    warning(
      "First field (compound name) has the data type: ",
      class(compounds[[1]]),
      ". Allowed are only characters."
    )
    return(NULL)
  }

  if (!all(sapply(compounds[-1], function(x) is.numeric(x) || all(is.na(x))))) {
    warning(
      "Mass fields have the data type(s): ",
      paste(unique(sapply(compounds[-1], class)), collapse = ", "),
      ". Allowed are only numeric."
    )
    return(NULL)
  }

  # Fill mass shift names
  field_names <- c("compound")
  for (i in 1:(ncol(compounds) - 1)) {
    field_names[i + 1] <- paste0("mass_", letters[i])
  }
  names(compounds) <- field_names

  # Make matrix
  compounds_matrix <- as.matrix(compounds[, -1])
  row.names(compounds_matrix) <- compounds$compound

  # Inform compound list dimensions
  message(
    "-> ",
    nrow(compounds),
    " compounds with up to ",
    ncol(compounds) - 1,
    " mass shifts imported"
  )
  return(compounds_matrix)
}

# Check if hits present in spectrum i.e. peaks belonging to declared species or adducts
# Peaks the declaration predicts ----
#
# One row per interpretation of a mass: every protein species unbound, and
# every species with every mass shift of every compound at stoichiometry
# 1 .. max_multiples. Ordered species, stoichiometry, mass shift, compound;
# `shift` is the declared position of the mass shift (Mass 1, Mass 2 ..), which
# prefer_hits() sorts on. `compound_mw` is the compound table (name column,
# then Mass 1 ..) restricted to the compounds in question.
#' @export
predict_peaks <- function(prot_masses, compound_mw, max_multiples) {
  prot_masses <- suppressWarnings(as.numeric(prot_masses))
  prot_masses <- unique(prot_masses[!is.na(prot_masses)])

  # Every column is built to the length of prot_masses, so a protein row
  # without a usable mass gives an empty frame of the right shape rather than
  # "arguments imply differing number of rows: 0, 1"
  n <- length(prot_masses)
  unbound <- data.frame(
    mass = prot_masses,
    species = prot_masses,
    type = rep("unbound", n),
    compound = rep(NA_character_, n),
    shift = rep(NA_integer_, n),
    cmp_mass = rep(NA_real_, n),
    multiple = rep(0L, n)
  )

  max_multiples <- suppressWarnings(as.integer(max_multiples))
  if (
    is.null(compound_mw) ||
      !nrow(compound_mw) ||
      ncol(compound_mw) < 2 ||
      !length(prot_masses) ||
      is.na(max_multiples) ||
      max_multiples < 1
  ) {
    return(unbound)
  }

  cmp <- suppressWarnings(apply(
    as.matrix(compound_mw[, -1, drop = FALSE]),
    2,
    as.numeric
  ))
  cmp <- matrix(cmp, nrow = nrow(compound_mw))

  # Compound fastest, then mass shift, then stoichiometry
  grid <- expand.grid(
    row = seq_len(nrow(cmp)),
    shift = seq_len(ncol(cmp)),
    multiple = seq_len(max_multiples)
  )
  cmp_mass <- cmp[cbind(grid$row, grid$shift)]
  keep <- !is.na(cmp_mass)
  grid <- grid[keep, , drop = FALSE]
  cmp_mass <- cmp_mass[keep]

  complexes <- do.call(
    rbind,
    lapply(prot_masses, function(m) {
      data.frame(
        mass = m + cmp_mass * grid$multiple,
        species = m,
        type = rep("complex", nrow(grid)),
        compound = as.character(compound_mw[[1]])[grid$row],
        shift = grid$shift,
        cmp_mass = cmp_mass,
        multiple = grid$multiple
      )
    })
  )

  rbind(unbound, complexes)
}

# Mass assignments a peak cannot tell apart ----
#
# check_hits() assigns a peak to every interpretation whose predicted mass lies
# within the peak tolerance of it, so two interpretations can claim one peak
# once their predicted masses are no more than twice the tolerance apart. One
# row per such pair, classified by what the screening does with it:
#   compounds  - one species with two different compounds. Nothing in the
#                spectrum tells the compounds apart, so the declaration check
#                refuses such a sample.
#   species    - an unbound species and a complex, or two unbound species. The
#                unbound reading wins; the run logs it.
#   proteoform - complexes of two different species. The peak counts once in
#                the pooled binding; per species it is not resolvable (see
#                proteoform_binding()).
# Pairs within one compound on one species - two of its mass shifts or
# stoichiometries - are left out: the preferred assignment resolves those
# (prefer_hits()).
#' @export
mass_ambiguities <- function(
  prot_masses,
  compound_mw,
  max_multiples,
  tolerance
) {
  empty <- data.frame(
    kind = character(0),
    first = character(0),
    second = character(0),
    delta = numeric(0),
    first_compound = character(0),
    second_compound = character(0)
  )

  tolerance <- suppressWarnings(as.numeric(tolerance))
  if (!length(tolerance) || is.na(tolerance) || tolerance < 0) {
    return(empty)
  }

  pred <- predict_peaks(prot_masses, compound_mw, max_multiples)
  if (nrow(pred) < 2) {
    return(empty)
  }
  pred <- pred[order(pred$mass), , drop = FALSE]

  # Neighbours within the window, found on the sorted masses rather than on
  # the full pairwise matrix, which grows with the square of the
  # interpretations (9 masses x 9 shifts x stoichiometry per compound)
  window <- 2 * tolerance + 1e-9 # margin for floating-point sums
  last <- findInterval(pred$mass + window, pred$mass)
  i <- rep(seq_len(nrow(pred)), pmax(last - seq_len(nrow(pred)), 0))
  if (!length(i)) {
    return(empty)
  }
  j <- unlist(lapply(
    seq_len(nrow(pred)),
    function(k) if (last[k] > k) (k + 1):last[k] else integer(0)
  ))

  a <- pred[i, , drop = FALSE]
  b <- pred[j, , drop = FALSE]
  both_complex <- a$type == "complex" & b$type == "complex"
  same_species <- a$species == b$species

  kind <- ifelse(
    !both_complex,
    "species",
    ifelse(
      !same_species,
      "proteoform",
      ifelse(a$compound != b$compound, "compounds", NA_character_)
    )
  )
  keep <- !is.na(kind)

  if (!any(keep)) {
    return(empty)
  }

  out <- data.frame(
    kind = kind[keep],
    first = interpretation_label(a[keep, , drop = FALSE]),
    second = interpretation_label(b[keep, , drop = FALSE]),
    delta = abs(b$mass[keep] - a$mass[keep]),
    # Compound of each side, NA for an unbound reading
    first_compound = a$compound[keep],
    second_compound = b$compound[keep]
  )
  out[!duplicated(out[, c("kind", "first", "second")]), , drop = FALSE]
}

# The same for every protein and compound combination of a sample table ----
#
# Samples sharing a protein and a set of compounds are checked once. `samples`
# counts how many samples a pair concerns.
#' @export
declaration_ambiguities <- function(
  sample_table,
  protein_table,
  compound_table,
  tolerance,
  max_multiples
) {
  empty <- data.frame(
    protein = character(0),
    kind = character(0),
    first = character(0),
    second = character(0),
    delta = numeric(0),
    first_compound = character(0),
    second_compound = character(0),
    samples = integer(0)
  )

  if (
    !is.data.frame(sample_table) ||
      !nrow(sample_table) ||
      !is.data.frame(protein_table) ||
      !is.data.frame(compound_table) ||
      !"Protein" %in% names(sample_table)
  ) {
    return(empty)
  }

  cmp_cols <- grep("^Compound", names(sample_table), value = TRUE)
  compounds <- apply(
    sample_table[, cmp_cols, drop = FALSE],
    1,
    function(x) {
      x <- trimws(as.character(x))
      sort(unique(x[!is.na(x) & nzchar(x)]))
    },
    simplify = FALSE
  )
  key <- paste(
    sample_table$Protein,
    vapply(compounds, paste, character(1), collapse = "\u0001"),
    sep = "\u0002"
  )

  out <- lapply(unique(key), function(k) {
    idx <- which(key == k)
    protein <- as.character(sample_table$Protein[idx[1]])
    prot_row <- protein_table[protein_table[[1]] %in% protein, , drop = FALSE]
    if (!nrow(prot_row) || is.na(protein)) {
      return(NULL)
    }
    cmp_rows <- compound_table[
      compound_table[[1]] %in% compounds[[idx[1]]],
      ,
      drop = FALSE
    ]

    amb <- mass_ambiguities(
      unlist(prot_row[1, -1, drop = FALSE]),
      cmp_rows,
      max_multiples,
      tolerance
    )
    if (!nrow(amb)) {
      return(NULL)
    }
    cbind(protein = protein, amb, samples = length(idx))
  })

  out <- do.call(rbind, out)
  if (is.null(out)) empty else out
}

# Ambiguous pairs for the tooltip of the declaration hints, one line each,
# listing at most `max_listed` pairs
#' @export
format_ambiguities <- function(amb, max_listed = 12) {
  pairs <- unique(sprintf(
    "%s ↔ %s (Δ %.1f Da)",
    amb$first,
    amb$second,
    amb$delta
  ))
  more <- length(pairs) - max_listed
  c(
    utils::head(pairs, max_listed),
    if (more > 0) sprintf("and %d more", more)
  )
}

# The compounds that cannot be told apart, for the one-line declaration hint
#' @export
format_compound_pairs <- function(amb, max_listed = 2) {
  pairs <- unique(vapply(
    seq_len(nrow(amb)),
    function(k) {
      compounds <- c(amb$first_compound[k], amb$second_compound[k])
      paste(sort(compounds), collapse = " ↔ ")
    },
    character(1)
  ))
  more <- length(pairs) - max_listed
  paste0(
    paste(utils::head(pairs, max_listed), collapse = ", "),
    if (more > 0) sprintf(" and %d more", more) else ""
  )
}

# Which readings of one peak are preferred. `hits` holds one row per reading
# (theor_prot, compound, multiple, delta_cmp) and `shift` the declared position
# of each reading's mass shift. Per protein species and compound exactly one
# reading is TRUE: the first after sorting by the criteria of the rule in turn.
# Mass errors are compared rounded to 1e-6 Da, so floating-point noise in the
# predicted sums cannot decide between readings that are equally close, and the
# row order settles whatever the criteria leave tied.
#' @export
prefer_hits <- function(
  hits,
  shift = hits$shift,
  rule = names(hit_preference_rules)[1]
) {
  n <- nrow(hits)
  if (!n) {
    return(logical(0))
  }
  if (length(shift) != n) {
    shift <- rep(NA_real_, n)
  }

  criteria <- list(
    multiple = suppressWarnings(as.numeric(hits$multiple)),
    error = round(suppressWarnings(as.numeric(hits$delta_cmp)), 6),
    shift = suppressWarnings(as.numeric(shift))
  )[hit_preference_rules[[hit_preference_rule(rule)]]$keys]

  group <- paste(hits$theor_prot, hits$compound, sep = "\r")
  ord <- do.call(
    order,
    c(list(group), unname(criteria), list(seq_len(n)))
  )
  preferred <- logical(n)
  preferred[ord] <- !duplicated(group[ord])
  preferred
}

# A protein may be declared with more than one mass (Mass 1 .. Mass 9), e.g. the
# plain protein plus a modified form such as a gluconoylated His-tag. Every
# declared mass is treated as an independent species: it carries its own unbound
# signal and compounds bind to it exactly like they bind to the base mass. Rows
# of the returned hits frame carry the species a hit belongs to in theor_prot /
# measured_prot / delta_prot, while prot_intensity stays a sample-level value -
# the summed intensity of all detected unbound species. `preference` names the
# rule picking the preferred reading of an ambiguous peak (hit_preference_rules).
#' @export
check_hits <- function(
  sample_table,
  protein_mw,
  compound_mw,
  peaks,
  peak_tolerance,
  max_multiples,
  sample,
  well = NA,
  preference = names(hit_preference_rules)[1]
) {
  # Get protein name and its declared mass species
  prot_name <- as.character(protein_mw[1, 1])
  prot_masses <- suppressWarnings(as.numeric(unlist(
    protein_mw[1, -1, drop = FALSE]
  )))
  prot_masses <- unique(prot_masses[!is.na(prot_masses)])

  # Locate each species: closest peak within tolerance, NA if the species has
  # no unbound signal (fully converted or simply absent)
  species_row <- vapply(
    prot_masses,
    function(m) {
      dist <- abs(peaks$mass - m)
      within <- which(dist <= peak_tolerance)
      if (!length(within)) NA_integer_ else within[which.min(dist[within])]
    },
    integer(1)
  )

  species <- data.frame(
    theor = prot_masses,
    measured = peaks$mass[species_row],
    intensity = peaks$intensity[species_row]
  )
  species$delta <- abs(species$theor - species$measured)

  # A peak claimed by more than one species - declared masses closer to each
  # other than the tolerance - is counted for the first species claiming it, so
  # the unbound signal is not inflated. A species without signal contributes
  # nothing but can still carry complexes (fully converted protein).
  species$intensity[duplicated(species_row) & !is.na(species_row)] <- 0
  species$intensity[is.na(species$intensity)] <- 0

  # Every peak the declaration predicts: each species unbound and with every
  # mass shift of every compound at every stoichiometry. The declaration check
  # reads the same table, so both see the same interpretations.
  predicted <- predict_peaks(prot_masses, compound_mw, max_multiples)
  complexes <- predicted[predicted$type == "complex", , drop = FALSE]

  # Keep only peaks at or above the lightest predicted mass: usually the
  # lightest species, lower when a negative mass shift (a compound whose
  # binding loses more than it adds) makes a complex lighter than it
  peaks_valid <- if (length(prot_masses)) {
    peaks$mass >= min(predicted$mass) - peak_tolerance
  } else {
    logical(nrow(peaks))
  }

  # Compounds declared for the sample - the compound table arrives narrowed
  # to them
  declared <- if (is.null(compound_mw) || !nrow(compound_mw)) {
    character(0)
  } else {
    unique(as.character(compound_mw[[1]]))
  }

  # Rows without an adduct, one per given species and declared compound the
  # species carries no complex of (`complexed`, "<species> <compound>"), so
  # every declared protein-compound pair of the sample is listed. A sample
  # declaring no compound - a control - gets rows that name none.
  no_adduct_rows <- function(sp, complexed = character(0)) {
    pairs <- expand.grid(
      s = seq_len(nrow(sp)),
      compound = if (length(declared)) declared else NA_character_,
      stringsAsFactors = FALSE
    )
    pairs <- pairs[
      !paste(sp$theor[pairs$s], pairs$compound) %in% complexed,
      ,
      drop = FALSE
    ]
    if (!nrow(pairs)) {
      return(NULL)
    }
    sp <- sp[pairs$s, , drop = FALSE]

    data.frame(
      well = well,
      sample = sample,
      protein = prot_name,
      theor_prot = sp$theor,
      measured_prot = sp$measured,
      delta_prot = sp$delta,
      prot_intensity = ifelse(is.na(sp$measured), NA_real_, sp$intensity),
      # The species' own signal
      peak = sp$measured,
      intensity = NA,
      compound = pairs$compound,
      cmp_mass = NA,
      delta_cmp = NA,
      multiple = NA,
      preferred = NA
    )
  }

  if (!any(peaks_valid)) {
    return(no_adduct_rows(data.frame(
      theor = if (length(prot_masses)) prot_masses[1] else NA_real_,
      measured = NA_real_,
      delta = NA_real_,
      intensity = NA_real_
    )))
  }

  # A peak read as an unbound species can equally be a complex of another
  # species (its mass offset matches a compound). The species reading wins -
  # there is nothing in one spectrum to decide it otherwise - so it is logged.
  for (s in which(!is.na(species_row) & !duplicated(species_row))) {
    peak_mass <- peaks$mass[species_row[s]]
    alt <- complexes[
      abs(complexes$mass - peak_mass) <= peak_tolerance &
        complexes$species != species$theor[s],
      ,
      drop = FALSE
    ]
    if (nrow(alt)) {
      log_species_complex_overlap(peak_mass, species$theor[s], alt)
    }
  }

  # Peaks already explained as an unbound species must not be re-interpreted as
  # a complex of a lighter species
  peaks_filtered <- as.data.frame(peaks[
    peaks_valid & !(seq_len(nrow(peaks)) %in% stats::na.omit(species_row)),
  ])

  # Initiate empty hits data frame
  hits_df <- data.frame()

  # Fill hits_df
  for (j in seq_len(nrow(peaks_filtered))) {
    upper <- peaks_filtered$mass[j] + peak_tolerance
    lower <- peaks_filtered$mass[j] - peak_tolerance

    # A peak can be a complex of any of the declared species
    matched <- complexes[
      complexes$mass >= lower & complexes$mass <= upper,
      ,
      drop = FALSE
    ]

    if (!nrow(matched)) {
      next
    }

    s <- match(matched$species, species$theor)

    hits_add <- data.frame(
      well = well,
      sample = sample,
      protein = prot_name,
      theor_prot = species$theor[s],
      measured_prot = species$measured[s],
      delta_prot = species$delta[s],
      prot_intensity = species$intensity[s],
      peak = peaks_filtered[j, "mass"],
      intensity = peaks_filtered[j, "intensity"],
      compound = matched$compound,
      cmp_mass = matched$cmp_mass,
      delta_cmp = abs(
        matched$cmp_mass *
          matched$multiple -
          (peaks_filtered[j, "mass"] - species$theor[s])
      ),
      multiple = matched$multiple,
      preferred = TRUE
    )

    # Case multiple matching
    if (nrow(hits_add) > 1) {
      # One reading per species and compound names the peak, picked by the
      # chosen rule. Readings of different species (proteoforms) each stay
      # preferred: nothing tells them apart. conversion() counts the peak once
      # for the sample; proteoform_binding() leaves it unresolved per species.
      hits_add$preferred <- prefer_hits(
        hits_add,
        shift = matched$shift,
        rule = preference
      )

      log_ambiguous_peak(hits_add, preference)
    }

    hits_df <- rbind(hits_df, hits_add)
  }

  # Every species in the spectrum - detected unbound or carrying a complex -
  # lists each declared compound it carries no complex of, so a pair whose
  # adduct was not found is annotated and counted too
  present <- species[
    !is.na(species$measured) | species$theor %in% hits_df$theor_prot,
    ,
    drop = FALSE
  ]
  if (!nrow(present)) {
    # No species detected and no complex found
    present <- species[1, , drop = FALSE]
    present$measured <- NA
    present$delta <- NA
  }

  hits_df <- rbind(
    hits_df,
    no_adduct_rows(present, paste(hits_df$theor_prot, hits_df$compound))
  )

  return(hits_df)
}

# Unbound protein species of one sample, one row per declared mass that carries
# unbound signal. Hits are one row per assignment, so a species with several
# complexes repeats and one without any complex appears as its own
# compound-less row - both collapse to the same single entry here. Accepts the
# hits frame in either its raw or its display column naming.
#' @export
unbound_species <- function(hits) {
  cols <- if ("Mw Protein [Da]" %in% names(hits)) {
    c("Mw Protein [Da]", "Protein Intensity")
  } else if ("Theor. Prot. [Da]" %in% names(hits)) {
    c("Theor. Prot. [Da]", "Int. Prot. [%]")
  } else {
    c("theor_prot", "prot_intensity")
  }

  species <- data.frame(
    theor_prot = suppressWarnings(as.numeric(hits[[cols[1]]])),
    prot_intensity = suppressWarnings(as.numeric(hits[[cols[2]]]))
  )

  species <- species[
    !is.na(species$prot_intensity) & species$prot_intensity > 0,
    ,
    drop = FALSE
  ]
  species <- species[!duplicated(species$theor_prot), , drop = FALSE]

  species[order(species$theor_prot), , drop = FALSE]
}

# Whether each hits row is a complex. A row without an adduct still names the
# compound declared for its sample (see check_hits()), so the name alone does
# not tell - the assigned compound mass does. Accepts the hits frame in its raw
# or its display column naming; a frame without the mass reads a named row as a
# complex.
#' @export
is_complex_row <- function(hits) {
  cols <- if ("Compound" %in% names(hits)) {
    c("Compound", "Compound Mw [Da]")
  } else {
    c("Cmp Name", "Theor. Cmp [Da]")
  }
  named <- !is.na(hits[[cols[1]]])
  if (!cols[2] %in% names(hits)) {
    return(named)
  }
  cmp_mass <- as.character(hits[[cols[2]]])
  named & !is.na(cmp_mass) & cmp_mass != "N/A"
}

# Hits of each sample, counted as the Hits Detected card counts them: one per
# protein species, compound and reading of a peak, so a peak read in two ways
# (see Preferred Assignment) counts once per reading. Samples whose rows hold
# no complex stay in, with a count of 0, so the distribution covers every
# sample of the run. Named by sample, in the order the frame lists them.
# Accepts the hits frame in its raw or its display column naming, as
# is_complex_row() does.
#' @export
hits_per_sample <- function(hits) {
  col <- if ("Sample" %in% names(hits)) "Sample" else "Sample ID"
  if (is.null(hits) || !nrow(hits) || !col %in% names(hits)) {
    return(integer(0))
  }
  samples <- as.character(hits[[col]])
  vapply(
    split(is_complex_row(hits), factor(samples, levels = unique(samples))),
    sum,
    integer(1)
  )
}

# Highest stoichiometry actually assigned in a run, over the preferred
# readings only: a reading that is not preferred is a rival interpretation of
# a peak another reading already names. NA when no complex was assigned.
#' @export
max_observed_stoichiometry <- function(hits) {
  observed <- suppressWarnings(max(
    as.numeric(hits$`Bind. Stoich.`[
      is_complex_row(hits) & hits$Preferred %in% "TRUE"
    ]),
    na.rm = TRUE
  ))
  if (is.finite(observed)) observed else NA_real_
}

# Mass-shift label of one peak, e.g. "[266.0]&#8321;". When the protein was
# declared with more than one mass the label is prefixed with the proteoform the
# adduct sits on - without it two species carrying the same compound produce the
# same text, which reads as a duplicate in a table and is silently merged into
# one sector by a plotly pie.
#' @export
mass_shift_label <- function(
  theor_cmp,
  stoich,
  species_mass = NULL,
  multi_species = FALSE,
  sep = ""
) {
  valid <- !is.na(theor_cmp) & theor_cmp != "N/A"

  label <- if (!any(valid)) {
    "N/A"
  } else {
    paste(
      paste0(
        "[",
        theor_cmp[valid],
        "]",
        sep,
        sapply(stoich[valid], function(x) {
          as.character(htmltools::tags$sub(x))
        })
      ),
      collapse = " + "
    )
  }

  if (isTRUE(multi_species)) {
    # A literal separator, not an HTML entity: plotly text rendering resolves
    # only a small set of entities, a DT cell resolves them all
    paste0(fmt_species_mass(species_mass[1]), " Da · ", label)
  } else {
    label
  }
}

# Unbound-slice label, naming the proteoform when there is more than one
#' @export
unbound_label <- function(species_mass, multi_species = FALSE) {
  if (isTRUE(multi_species)) {
    paste0("Unbound ", fmt_species_mass(species_mass), " Da")
  } else {
    rep("Unbound Protein", length(species_mass))
  }
}
