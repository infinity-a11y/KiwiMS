# app/logic/conversion_colors.R

# Colours, symbols and sort order of a result's samples and compounds

box::use(
  app /
    logic /
    palette[
      concentration_symbols,
      control_symbol,
      level_tier,
      ramp_at,
      sample_colors,
      status_colors,
      tier_symbol,
    ],
)

# Calculate black/white font color depending on background brightness
#' @export
get_contrast_color <- function(hex_codes) {
  rgb_vals <- grDevices::col2rgb(hex_codes)
  # Brightness formula (YIQ)
  brightness <- (299 *
    rgb_vals[1, ] +
    587 * rgb_vals[2, ] +
    114 * rgb_vals[3, ]) /
    1000
  # If brightness > 128 (bright), use Black text, else White
  ifelse(brightness > 128, "#000000", "#ffffff")
}

# Colour key of a conversion result.
#
# The levels of every variable the result views are coloured by, taken once
# from the whole result, so a level keeps its colour however the views filter
# it. Colours are looked up with key_colors(), marker symbols of the
# concentrations with key_symbols(); see app/logic/palette.R for the palettes.
#
# - Proteins and compounds share one sequence (proteins first, then the
#   compounds, each sorted), so a protein and a compound never share a colour
#   where they are shown side by side (batch heatmaps, spectra).
# - Samples follow `sample_order`, the order the result table lists them in
#   (protein, compound, then concentration and time or binding), so a sample
#   gradient runs along the table and the plots ordered like it. Without it,
#   their natural name order ("S2" before "S10").
# - Concentrations and times are numeric and ordered.
# - sample_info holds each sample's protein, compound, concentration and
#   time, so a sample can be coloured by any of them (sample_level_colors()).
#
# Works on the result table as stored (Sample, Compound, Concentration [..])
# and on its display form (Sample ID, Cmp Name, Conc. [..]) alike, which hold
# the same values.
#' @export
color_key <- function(hits_summary, sample_order = NULL) {
  nms <- names(hits_summary)
  pick <- function(cands) intersect(cands, nms)[1]
  col_values <- function(col) {
    if (is.na(col)) {
      return(character(0))
    }
    x <- as.character(hits_summary[[col]])
    unique(x[!is.na(x) & nzchar(x) & x != "N/A"])
  }
  num_values <- function(pattern) {
    col <- nms[grepl(pattern, nms)][1]
    if (is.na(col)) {
      return(numeric(0))
    }
    x <- suppressWarnings(as.numeric(as.character(hits_summary[[col]])))
    sort(unique(x[!is.na(x)]))
  }

  proteins <- sort(col_values(pick("Protein")), method = "radix")
  compounds <- sort(
    col_values(pick(c("Cmp Name", "Compound"))),
    method = "radix"
  )
  sample_col <- pick(c("Sample ID", "Sample"))
  samples <- natural_sort(col_values(sample_col))
  if (length(sample_order)) {
    sample_order <- unique(as.character(sample_order))
    samples <- c(
      sample_order[sample_order %in% samples],
      samples[!samples %in% sample_order]
    )
  }

  # Per sample: its protein, its (first) compound, concentration and time
  value_col <- function(col) {
    if (is.na(col)) {
      return(rep(NA_character_, length(samples)))
    }
    x <- as.character(hits_summary[[col]])
    x[!is.na(x) & x == "N/A"] <- NA
    ids <- as.character(hits_summary[[sample_col]])
    first <- tapply(x, ids, function(v) v[!is.na(v)][1])
    unname(first[samples])
  }
  sample_info <- data.frame(
    sample = samples,
    protein = value_col(pick("Protein")),
    compound = value_col(pick(c("Cmp Name", "Compound"))),
    concentration = suppressWarnings(as.numeric(
      value_col(nms[grepl("^Conc", nms)][1])
    )),
    time = suppressWarnings(as.numeric(value_col(nms[grepl("^Time", nms)][1]))),
    stringsAsFactors = FALSE
  )

  # Short sample IDs, when the table carries them
  sample_labels <- if (!is.na(sample_col) && "truncSample_ID" %in% nms) {
    keep <- !duplicated(hits_summary[[sample_col]]) &
      !is.na(hits_summary[[sample_col]])
    stats::setNames(
      as.character(hits_summary$truncSample_ID[keep]),
      as.character(hits_summary[[sample_col]][keep])
    )
  } else {
    stats::setNames(character(0), character(0))
  }

  list(
    entities = unique(c(proteins, compounds)),
    proteins = proteins,
    compounds = compounds,
    samples = samples,
    sample_labels = sample_labels,
    sample_info = sample_info,
    concentrations = num_values("^Conc"),
    times = num_values("^Time")
  )
}

# Sorts strings with their digit runs compared as numbers
natural_sort <- function(x) {
  if (length(x) < 2) {
    return(x)
  }
  padded <- vapply(
    x,
    function(s) {
      parts <- regmatches(s, gregexpr("[0-9]+|[^0-9]+", s))[[1]]
      num <- grepl("^[0-9]+$", parts)
      parts[num] <- formatC(
        parts[num],
        width = 20,
        flag = "0",
        format = "s"
      )
      parts[num] <- gsub(" ", "0", parts[num], fixed = TRUE)
      paste(parts, collapse = "")
    },
    character(1),
    USE.NAMES = FALSE
  )
  x[order(padded, x, method = "radix")]
}

# Which key variable a view's colour variable or grouping column refers to
#' @export
key_variable <- function(variable) {
  v <- tolower(as.character(variable)[1])
  if (is.na(v)) {
    return(NA_character_)
  }
  if (v %in% c("compounds", "compound", "cmp name")) {
    "compound"
  } else if (v %in% c("proteins", "protein")) {
    "protein"
  } else if (v %in% c("samples", "sample", "sample id", "truncsample_id")) {
    "sample"
  } else if (grepl("^conc", v)) {
    "concentration"
  } else if (grepl("^time", v)) {
    "time"
  } else {
    NA_character_
  }
}

# Position of each level in a key sequence; levels the key does not know are
# appended after it, in order, so they still get colours of their own
key_index <- function(levels, known) {
  idx <- match(levels, known)
  unknown <- unique(levels[is.na(idx) & !is.na(levels)])
  idx[is.na(idx) & !is.na(levels)] <- length(known) +
    match(levels[is.na(idx) & !is.na(levels)], unknown)
  idx
}

# Rank positions (0 to 1) of numeric levels among the key's values
key_ramp_position <- function(values, known) {
  scale <- sort(unique(c(known, values[!is.na(values)])))
  if (length(scale) < 2) {
    return(ifelse(is.na(values), NA_real_, 0.5))
  }
  (match(values, scale) - 1) / (length(scale) - 1)
}

# Colours of the levels of one variable, named by the levels as given
# (as.character). levels defaults to all levels of the key. For samples,
# trunc = TRUE takes and returns the short sample IDs.
#
# - compound / protein: categorical while the result has at most twelve of
#   them together, otherwise spread over the hue gradient in key order.
# - sample: the same, over the samples of the result in key order.
# - concentration: the 0 control in the control grey, the others over the
#   concentration ramp, low to high.
# - time: over the time ramp, early to late.
# Missing levels, and variables the key does not cover, are muted.
#' @export
key_colors <- function(
  key,
  variable,
  levels = NULL,
  theme = "light",
  trunc = FALSE
) {
  var <- key_variable(variable)
  status <- status_colors(theme)

  if (is.null(levels)) {
    levels <- switch(
      if (is.na(var)) "none" else var,
      compound = key$compounds,
      protein = key$proteins,
      sample = if (isTRUE(trunc) && length(key$sample_labels)) {
        unname(key$sample_labels[key$samples])
      } else {
        key$samples
      },
      concentration = key$concentrations,
      time = key$times,
      character(0)
    )
  }
  lvl_names <- as.character(levels)
  out <- rep(status$muted, length(levels))

  if (is.na(var) || !length(levels)) {
    return(stats::setNames(out, lvl_names))
  }

  if (var %in% c("compound", "protein")) {
    lv <- as.character(levels)
    lv[lv %in% "N/A"] <- NA
    idx <- key_index(lv, key$entities)
    ok <- !is.na(idx)
    n_all <- max(c(length(key$entities), idx[ok]))
    out[ok] <- sample_colors(n_all, theme)[idx[ok]]
  } else if (var == "sample") {
    lv <- as.character(levels)
    if (isTRUE(trunc) && length(key$sample_labels)) {
      full <- names(key$sample_labels)[match(lv, key$sample_labels)]
      lv <- ifelse(is.na(full), lv, full)
    }
    idx <- key_index(lv, key$samples)
    ok <- !is.na(idx)
    n_all <- max(c(length(key$samples), idx[ok]))
    out[ok] <- sample_colors(n_all, theme)[idx[ok]]
  } else if (var == "concentration") {
    v <- suppressWarnings(as.numeric(as.character(levels)))
    known <- key$concentrations[key$concentrations != 0]
    control <- !is.na(v) & v == 0
    dosed <- !is.na(v) & v != 0
    out[control] <- status$control
    out[dosed] <- ramp_at(
      key_ramp_position(v[dosed], known),
      "concentration",
      theme
    )
  } else if (var == "time") {
    v <- suppressWarnings(as.numeric(as.character(levels)))
    ok <- !is.na(v)
    out[ok] <- ramp_at(key_ramp_position(v[ok], key$times), "time", theme)
  }

  stats::setNames(out, lvl_names)
}

# Colours of samples by a variable of theirs, named by the samples as given:
# their own colour ("Samples"), or the colour of their protein, compound,
# concentration or time. With trunc = TRUE the samples are short sample IDs.
# This is how a view colours its per-sample marks (bars, spectra, table rows)
# by a property of the sample.
#' @export
sample_level_colors <- function(
  key,
  variable,
  samples,
  theme = "light",
  trunc = FALSE
) {
  var <- key_variable(variable)
  samples <- as.character(samples)
  if (is.na(var) || var == "sample" || is.null(key$sample_info)) {
    return(key_colors(key, "Samples", samples, theme = theme, trunc = trunc))
  }
  ids <- samples
  if (isTRUE(trunc) && length(key$sample_labels)) {
    full <- names(key$sample_labels)[match(ids, key$sample_labels)]
    ids <- ifelse(is.na(full), ids, full)
  }
  values <- key$sample_info[[var]][match(ids, key$sample_info$sample)]
  stats::setNames(
    unname(key_colors(key, variable, values, theme = theme)),
    samples
  )
}

# Colours of the Sample View, one sample: its compounds' colours
# ("Compounds"), or the sample's colour by the variable picked - its own, its
# concentration's, time's or protein's - named by its (short) sample ID
#' @export
sample_view_colors <- function(
  hits_summary,
  key,
  variable,
  sample,
  trunc = FALSE,
  theme = "light"
) {
  rows <- hits_summary[hits_summary$`Sample ID` %in% sample, , drop = FALSE]
  if (identical(variable, "Compounds")) {
    cmps <- as.character(rows$`Cmp Name`)
    cmps <- unique(cmps[!is.na(cmps) & cmps != "N/A"])
    return(key_colors(key, "Compounds", cmps, theme = theme))
  }
  label <- if (isTRUE(trunc) && "truncSample_ID" %in% names(rows)) {
    unique(as.character(rows$truncSample_ID))
  } else {
    as.character(sample)
  }
  sample_level_colors(key, variable, label, theme = theme, trunc = trunc)
}

# The colour variable a view opens with: the experiment's main factor among
# the `roles` it offers ("concentration", "compound", "time", "protein",
# "sample"): the concentration when several were dosed, else the compound
# when there are several, else time, protein - whatever varies - and the
# sample when nothing else does. Returns the role.
#' @export
default_color_role <- function(key, roles) {
  varies <- c(
    concentration = sum(key$concentrations != 0) > 1,
    compound = length(key$compounds) > 1,
    time = sum(key$times != 0) > 1,
    protein = length(key$proteins) > 1
  )
  for (role in names(varies)) {
    if (role %in% roles && varies[[role]]) {
      return(role)
    }
  }
  if ("sample" %in% roles) "sample" else roles[1]
}

# default_color_variable(): The value a colour picker opens with ----
# "Compounds", "Concentration", "Time", "Samples" and, where the picker offers
# it, "Protein"; see default_color_role()
#' @export
default_color_variable <- function(key, units, protein = FALSE) {
  role <- default_color_role(
    key,
    c(
      if (protein) "protein",
      "compound",
      if ("Concentration" %in% names(units)) "concentration",
      if ("Time" %in% names(units)) "time",
      "sample"
    )
  )
  switch(
    role,
    protein = "Protein",
    compound = "Compounds",
    concentration = "Concentration",
    time = "Time",
    "Samples"
  )
}

# stats_groups(): What the statistics of a result can be grouped by ----
# choices: named columns of `hits_summary`, every variable the samples can
# differ in; default: the experiment's main factor, as in every coloured view.
#' @export
stats_groups <- function(hits_summary, key) {
  conc_col <- grep("^Concentration", names(hits_summary), value = TRUE)[1]
  time_col <- grep("^Time", names(hits_summary), value = TRUE)[1]
  role <- default_color_role(
    key,
    c(
      "protein",
      "compound",
      if (!is.na(conc_col)) "concentration",
      if (!is.na(time_col)) "time"
    )
  )
  list(
    choices = c(
      Protein = "Protein",
      Compound = "Compound",
      Concentration = if (!is.na(conc_col)) conc_col,
      Time = if (!is.na(time_col)) time_col
    ),
    default = switch(
      role,
      protein = "Protein",
      concentration = conc_col,
      time = time_col,
      "Compound"
    )
  )
}

# Levels sorted the way the key orders them: numerically for concentrations
# and times, in key order otherwise, with levels the key does not know last
#' @export
key_order <- function(key, variable, levels) {
  var <- key_variable(variable)
  lv <- unique(levels)
  if (var %in% c("concentration", "time")) {
    v <- suppressWarnings(as.numeric(as.character(lv)))
    return(lv[order(is.na(v), v)])
  }
  known <- switch(
    if (is.na(var)) "none" else var,
    compound = key$entities,
    protein = key$entities,
    sample = key$samples,
    character(0)
  )
  lv[order(is.na(lv), key_index(as.character(lv), known))]
}

# Round of twelve of each level (0 within the first twelve),
# for the plots that switch symbol, pattern or dash past the palette.
# Ordered variables and ramp-coloured samples are always round 0.
#' @export
key_tiers <- function(key, variable, levels) {
  var <- key_variable(variable)
  lv <- as.character(levels)
  tiers <- rep(0L, length(lv))
  if (identical(var, "compound") || identical(var, "protein")) {
    idx <- key_index(lv, key$entities)
    tiers[!is.na(idx)] <- level_tier(max(c(idx, 0L), na.rm = TRUE))[
      idx[!is.na(idx)]
    ]
  }
  stats::setNames(tiers, lv)
}

# Marker symbol of each level, named by the levels as given: a circle in the
# first round of colours, another shape in each later one (see level_tier)
#' @export
key_marker_symbols <- function(key, variable, levels) {
  stats::setNames(
    tier_symbol(unname(key_tiers(key, variable, levels))),
    as.character(levels)
  )
}

# Marker symbol of each concentration, named by the levels as given: the
# highest concentration of the result first (circle), the 0 control apart.
# Fixed from all concentrations of the result, so a concentration has the
# same shape in every plot and for every complex.
#' @export
key_symbols <- function(key, levels = NULL) {
  if (is.null(levels)) {
    levels <- key$concentrations
  }
  v <- suppressWarnings(as.numeric(as.character(levels)))
  known <- sort(
    unique(c(key$concentrations, v[!is.na(v)])),
    decreasing = TRUE
  )
  known <- known[known != 0]
  rank <- match(v, known)
  out <- ifelse(
    is.na(rank),
    control_symbol,
    concentration_symbols[(rank - 1L) %% length(concentration_symbols) + 1L]
  )
  stats::setNames(out, as.character(levels))
}
