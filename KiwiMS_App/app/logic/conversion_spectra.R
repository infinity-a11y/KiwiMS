# app/logic/conversion_spectra.R

# Annotated and stacked spectra of the conversion results

box::use(
  app / logic / conversion_colors[color_key, key_colors, sample_level_colors],
  app /
    logic /
    deconvolution_functions[
      bin_spectrum,
      downsample_spectrum,
      slim_spectrum,
      spectrum_focus_range,
      spectrum_x_meta,
      process_plot_data,
      sample_uniscore,
      score_trace,
      uniscore_scale,
      unmatched_marker,
      unmatched_trace_tag,
    ],
  app / logic / hit_search[is_complex_row],
  app /
    logic /
    kinetics_plots[
      ensure_trace,
      legend_key_group,
      scene_axis_titles,
    ],
  app / logic / palette[status_colors],
)

box::use(
  rlang[`%||%`],
)

# Marker traces (the peak symbols and the legend rows that name them) carry
# this tag in their `meta` attribute so a plotlyProxy can find them again in
# the rendered figure without rebuilding it.
#' @export
peaks_trace_tag <- "kiwims-peak-symbols"

# 0-based indices of the tagged traces in a built plotly figure, ready to hand
# to plotlyProxyInvoke("restyle", ...), which indexes traces the JS way. The
# hit markers carry peaks_trace_tag, the unmatched peaks unmatched_trace_tag.
#' @export
peaks_trace_indices <- function(built_plot, tag = peaks_trace_tag) {
  traces <- built_plot$x$data

  if (is.null(traces) || length(traces) == 0) {
    return(integer(0))
  }

  # plotly treats `meta` as arrayOk and recycles a scalar along the trace's
  # points, so the tag comes back as a vector on multi-point traces.
  tagged <- vapply(
    traces,
    function(trace) {
      meta <- as.character(trace$meta)
      length(meta) > 0 && all(meta == tag)
    },
    logical(1)
  )

  which(tagged) - 1L
}

# A 3D scene keeps its full domain when a legend is shown — the legend simply
# overlays the right-hand side — so the camera is nudged left to clear it.
#' @export
spectrum_legend_camera_x <- 0.33

# The marker rows of a spectra legend (name, symbol): each protein by name,
# then each compound by name when the compounds carry the colours. Coloured
# by anything else, every compound's row would show the same uncoloured
# shape - a list as long as the compounds that tells them apart by nothing -
# so compounds sharing a shape share one "Compounds" row instead. A shape
# only one compound has still names it.
spectrum_marker_entries <- function(peaks_data, color_variable) {
  entries <- dplyr::distinct(
    peaks_data[!is.na(peaks_data$name), c("name", "symbol"), drop = FALSE]
  )
  # radix: the C-locale order dplyr::arrange() gives, as elsewhere
  entries <- entries[order(entries$name, method = "radix"), , drop = FALSE]
  proteins <- entries[entries$symbol == "diamond", , drop = FALSE]
  compounds <- entries[entries$symbol != "diamond", , drop = FALSE]
  if (!identical(color_variable, "Compounds") && nrow(compounds)) {
    shared <- names(which(table(compounds$symbol) > 1))
    collapsed <- if (length(shared)) {
      data.frame(
        name = if (length(unique(compounds$symbol)) == 1) {
          "Compounds"
        } else {
          paste0("Compounds (", gsub("-", " ", shared), ")")
        },
        symbol = shared
      )
    }
    compounds <- rbind(
      compounds[!compounds$symbol %in% shared, , drop = FALSE],
      collapsed
    )
  }
  rbind(proteins, compounds)
}

# The three settings below only change how the figure is presented, never the
# data behind it, so they are pushed to the figure that is already on screen
# (plotlyProxy, or plain JS where the legend state matters) rather than costing
# a full rebuild and re-serialization.

# Show or hide the peak symbols and the legend rows that name them. The traces
# are always built, so this only flips their `visible` flag. `tag` picks the
# hit markers or the unmatched peaks.
#
# Markers grouped with a sample follow that sample's line when shown: a sample
# hidden in the legend (or every other one, after a double-click) keeps its
# markers hidden. Only the browser knows the legend state, so the visibility
# is resolved there rather than sent as a flat `visible = TRUE`.
#' @export
restyle_peak_symbols <- function(
  session,
  output_id,
  plot_reactive,
  show,
  tag = peaks_trace_tag
) {
  # The figure is behind bindEvent(), so this returns the last built value and
  # never kicks off a build of its own; before the first render there is no
  # value and nothing to patch.
  indices <- tryCatch(
    peaks_trace_indices(shiny::isolate(plot_reactive()), tag = tag),
    error = function(e) integer(0)
  )

  if (length(indices) == 0) {
    return(invisible(NULL))
  }

  shinyjs::runjs(sprintf(
    paste0(
      "(function() {",
      "  var gd = document.getElementById('%s');",
      "  if (!gd || !gd.data) return;",
      "  var idx = [%s].filter(function(i) { return i < gd.data.length; });",
      "  if (!idx.length) return;",
      "  var show = %s;",
      "  var vis = idx.map(function(i) {",
      "    if (!show) return false;",
      "    var g = gd.data[i].legendgroup;",
      "    if (!g) return true;",
      "    for (var j = 0; j < gd.data.length; j++) {",
      "      var t = gd.data[j];",
      "      if (t.mode === 'lines' && t.legendgroup === g) {",
      "        return (t.visible === 'legendonly' || t.visible === false) ?",
      "          'legendonly' : true;",
      "      }",
      "    }",
      "    return true;",
      "  });",
      "  kiwiShowPeakSymbols(gd, vis, idx);",
      "})();"
    ),
    session$ns(output_id),
    paste(indices, collapse = ","),
    tolower(isTRUE(show))
  ))

  invisible(NULL)
}

# Show or hide the legend, recentring a cubic spectrum once nothing needs
# dodging. Patching center.x alone leaves whatever rotation the user has
# dialled in untouched.
#' @export
relayout_spectrum_legend <- function(session, output_id, show, cubic = TRUE) {
  update <- list(showlegend = isTRUE(show))

  if (isTRUE(cubic)) {
    update[["scene.camera.center.x"]] <- if (isTRUE(show)) {
      spectrum_legend_camera_x
    } else {
      0
    }
  }

  plotly::plotlyProxyInvoke(
    plotly::plotlyProxy(output_id, session),
    "relayout",
    update
  )

  invisible(NULL)
}

# Show or hide the sample tick labels. Only the cubic view has a sample axis;
# the planar view plots every sample against the same two axes. The labels are
# taken off the figure while hidden, see multiple_spectra().
#' @export
relayout_spectrum_labels <- function(
  session,
  output_id,
  plot_reactive,
  show,
  cubic = TRUE
) {
  if (!isTRUE(cubic)) {
    return(invisible(NULL))
  }

  # The last built figure, as in restyle_peak_symbols(); none on a time axis,
  # which keeps its ticks
  labels <- tryCatch(
    shiny::isolate(plot_reactive())$x$layout$meta$sample_labels,
    error = function(e) NULL
  )

  update <- list("scene.zaxis.showticklabels" = isTRUE(show))
  if (length(labels)) {
    update["scene.zaxis.tickvals"] <- list(if (show) I(seq_along(labels)))
    update["scene.zaxis.ticktext"] <- list(if (show) I(labels))
  }
  plotly::plotlyProxyInvoke(
    plotly::plotlyProxy(output_id, session),
    "relayout",
    update
  )

  invisible(NULL)
}

# Order hit rows so that their samples run from least to most bound
#
# This is the order the Compound Distribution plots put their samples in (their
# colours are fixed by the result's colour key, see color_key()). `by_mean` picks
# the Proteins View variant: a sample there carries several compounds, so its
# rank comes from the mean of its total binding rather than from a single row.
#' @export
binding_ordered_hits <- function(
  tbl,
  truncate_names = FALSE,
  by_mean = FALSE
) {
  if (nrow(tbl) == 0) {
    return(tbl)
  }

  if (!isTRUE(by_mean)) {
    return(dplyr::arrange(
      tbl,
      `Tot. Binding [%]`,
      `Binding [%]`,
      `Sample ID`
    ))
  }

  sid <- if (isTRUE(truncate_names) && "truncSample_ID" %in% names(tbl)) {
    tbl$truncSample_ID
  } else {
    tbl$`Sample ID`
  }

  mean_tb <- tapply(
    as.numeric(as.character(tbl$`Tot. Binding [%]`)),
    sid,
    mean,
    na.rm = TRUE
  )
  sample_order <- names(mean_tb)[order(mean_tb, names(mean_tb))]

  tbl[order(match(sid, sample_order)), , drop = FALSE]
}

# Sample order for the Spectrum traces
#
# `hits_summary` is arranged by concentration and time whenever both units are
# available, so the plain row order groups the spectra by concentration. With
# `sort_by_binding = TRUE` that grouping is dropped and the samples are ordered
# the way the Compound Distribution plot and the Table View order them, by
# total and per-hit binding.
#' @export
spectrum_sample_ids <- function(
  hits_summary,
  column,
  value,
  sort_by_binding = FALSE,
  by_mean = FALSE
) {
  keep <- hits_summary[[column]] == value
  keep[is.na(keep)] <- FALSE
  tbl <- hits_summary[keep, , drop = FALSE]

  if (isTRUE(sort_by_binding)) {
    tbl <- binding_ordered_hits(tbl, by_mean = by_mean)
  }

  unique(tbl$`Sample ID`)
}

# Overview tab of the Relative Binding interface ----
#
# The Overview shows one protein with any of the compounds it was declared
# with. The hits list every declared protein-compound pair of a sample, a pair
# without an adduct on a row of its own (see check_hits()), so the pairs are
# read off the hits: the declaration is not needed and results loaded without
# it work the same.

# The proteins of the run and the compounds declared with each, for the
# Overview pickers. `proteins$status` is "hits" when a complex of the protein
# has a hit, "no_hits" when it has complexes but none with a hit, and "none"
# when it was declared without any compound (controls only). The proteins come
# in that order, keeping the order of the hits within each group, so the
# default pick is a protein with hits. The compounds of a protein list those
# with a hit first.
#' @export
overview_choices <- function(hits_summary) {
  prot <- as.character(hits_summary$Protein)
  cmp <- as.character(hits_summary$`Cmp Name`)
  named_prot <- !is.na(prot) & nzchar(trimws(prot))
  named_cmp <- !is.na(cmp) & nzchar(trimws(cmp)) & cmp != "N/A"
  complex <- is_complex_row(hits_summary)

  proteins <- unique(prot[named_prot])
  compounds <- lapply(stats::setNames(proteins, proteins), function(p) {
    rows <- named_prot & prot == p & named_cmp
    cmps <- unique(cmp[rows])
    hit <- cmps %in% cmp[rows & complex]
    data.frame(
      compound = c(cmps[hit], cmps[!hit]),
      hit = c(rep(TRUE, sum(hit)), rep(FALSE, sum(!hit)))
    )
  })

  status <- vapply(
    compounds,
    function(d) {
      if (!nrow(d)) {
        "none"
      } else if (any(d$hit)) {
        "hits"
      } else {
        "no_hits"
      }
    },
    character(1)
  )
  ord <- order(match(status, c("hits", "no_hits", "none")))

  list(
    proteins = data.frame(
      protein = proteins[ord],
      status = unname(status[ord])
    ),
    compounds = compounds
  )
}

# Picker subtext of an Overview protein or compound: empty for one with hits
#' @export
overview_status_note <- function(status) {
  unname(c(hits = "", no_hits = "No hits", none = "No compounds")[status])
}

# A valid Overview selection from overview_choices(): the protein asked for,
# else the default one, with the asked compounds it was declared with, else all
# of them
#' @export
overview_selection <- function(choices, protein = NULL, compounds = NULL) {
  proteins <- choices$proteins$protein
  if (!length(protein) || !protein[1] %in% proteins) {
    protein <- proteins[1]
  }
  protein <- protein[1]

  declared <- if (is.na(protein)) {
    character(0)
  } else {
    choices$compounds[[protein]]$compound
  }
  compounds <- if (is.null(compounds)) {
    declared
  } else {
    declared[declared %in% compounds]
  }

  list(protein = protein, compounds = compounds)
}

# The hits rows of the Overview selection: one protein with the picked
# compounds. Samples declared without any of them (controls) belong to no
# complex and are left out.
#' @export
overview_subset <- function(hits_summary, protein, compounds) {
  hits_summary[
    hits_summary$Protein %in% protein & hits_summary$`Cmp Name` %in% compounds,
    ,
    drop = FALSE
  ]
}

# Colours of the Overview selection, shared by its distribution plot, spectra
# and table: the result's fixed colours (see color_key()) of the picked
# compounds ("Compounds"), or of the selection's samples - their own colour
# ("Samples") or that of their concentration, time or protein (named by the
# samples either way). The protein's other compounds are muted, as their
# peaks still show in the spectra of samples carrying several compounds.
#' @export
overview_colors <- function(
  hits_summary,
  protein,
  compounds,
  variable,
  key = NULL,
  trunc = FALSE,
  theme = "light"
) {
  key <- key %||% color_key(hits_summary)

  if (identical(variable, "Compounds")) {
    cmps <- hits_summary$`Cmp Name`[
      hits_summary$Protein %in% protein & !is.na(hits_summary$`Cmp Name`)
    ]
    cmps <- sort(unique(as.character(cmps)), method = "radix")
    picked <- cmps[cmps %in% compounds]
    rest <- cmps[!cmps %in% compounds]
  } else {
    sub <- binding_ordered_hits(
      overview_subset(hits_summary, protein, compounds),
      truncate_names = trunc,
      by_mean = TRUE
    )
    picked <- unique(as.character(
      if (isTRUE(trunc)) sub$truncSample_ID else sub$`Sample ID`
    ))
    rest <- character(0)
  }

  c(
    if (identical(variable, "Compounds")) {
      key_colors(key, variable, picked, theme = theme, trunc = trunc)
    } else {
      sample_level_colors(key, variable, picked, theme = theme, trunc = trunc)
    },
    stats::setNames(rep(status_colors(theme)$muted, length(rest)), rest)
  )
}

# Generate spectrum with multiple traces
#' @export
multiple_spectra <- function(
  results_list,
  samples,
  cubic = TRUE,
  labels_show = NULL,
  symbols_show = TRUE,
  legend_show = TRUE,
  unmatched_show = FALSE,
  time = FALSE,
  color_cmp = NULL,
  symbol_cmp = NULL,
  truncated = FALSE,
  color_variable = NULL,
  hits_summary = NULL,
  units = NULL,
  # Declared to displayed time unit, for the colour key's times (the
  # spectra's own times come in the displayed unit with `hits_summary`)
  time_factor = 1,
  max_points = NULL,
  theme = "light",
  plot_data = NULL,
  key = NULL,
  # Show the mass range with signal only, see spectrum_focus_range()
  fit_range = TRUE,
  # Fill the peak markers by the UniScore of their sample
  uniscore = FALSE
) {
  # Omit NA in samples
  samples <- samples[!is.na(samples)]

  # Treat unset toggles as enabled
  symbols_show <- !isFALSE(symbols_show)
  spectrum_score <- function(s) {
    if (is.null(plot_data)) {
      sample_uniscore(results_list$deconvolution[[s]])
    } else {
      plot_data[[s]]$uniscore
    }
  }
  legend_show <- !isFALSE(legend_show)

  # Points per spectrum, after the 1 Da display bins: at most 1500, fewer the
  # more spectra share the figure, about 40k in all. Min/max decimation keeps
  # every peak apex. A full plate used to send hundreds of thousands of
  # points (some 8 MB for 108 spectra), slow to build, send and draw.
  if (is.null(max_points)) {
    max_points <- max(250, min(1500, floor(40000 / max(1, length(samples)))))
  }

  # Get spectrum and peaks data. process_plot_data() parses the whole sample,
  # so call it once and take both pieces from the same result. Collecting the
  # per-sample frames in a list and binding once at the end avoids the
  # quadratic reallocation of growing a data.frame with rbind() in a loop.
  spectrum_parts <- vector("list", length(samples))
  peaks_parts <- vector("list", length(samples))
  unmatched_parts <- vector("list", length(samples))

  # Time view: each spectrum's time and replicate as declared in the sample
  # table, from the hits table the caller passes (its time column already in
  # the displayed unit). Nothing is read from sample names.
  if (time) {
    declared <- match(samples, hits_summary$`Sample ID`)
    time_of <- suppressWarnings(
      as.numeric(hits_summary[[units[["Time"]]]][declared])
    )
    replicate_of <- if ("Replicate" %in% names(hits_summary)) {
      as.character(hits_summary$Replicate[declared])
    } else {
      rep(NA_character_, length(samples))
    }
  }

  sample_spectra <- lapply(seq_along(samples), function(i) {
    # A spectrum without a declared time has no place on the time axis
    if (time && is.na(time_of[i])) {
      return(NULL)
    }

    # `plot_data` hands over the spectra ready-made, one per sample and named
    # by it (the deconvolution page reads them from the run database), in
    # place of parsing them from results_list.
    if (!is.null(plot_data)) {
      plot_data[[samples[i]]]
    } else {
      process_plot_data(
        results_list$deconvolution[[samples[i]]],
        result_path = NULL
      )
    }
  })
  focus <- spectrum_focus_range(sample_spectra)
  fit_range <- !isFALSE(fit_range) && !is.null(focus)

  for (i in seq_along(samples)) {
    sample_data <- sample_spectra[[i]]
    if (is.null(sample_data)) {
      next
    }

    z_value <- if (time) time_of[i] else samples[i]

    mass_df <- sample_data$mass
    if (!is.null(mass_df) && nrow(mass_df) > 0) {
      # The per-trace budget first, then at most one point per Da (display
      # resolution): binning the few points left is cheap, binning the full
      # spectrum first was not. Columns are set directly; dplyr::mutate() per
      # sample cost more than the rest of the loop. The peaks the markers
      # mark stay on the line, at their exact mass and height.
      peaks <- c(
        sample_data$highlight_peaks$mass,
        sample_data$unmatched_peaks$mass
      )
      part <- bin_spectrum(
        downsample_spectrum(
          mass_df,
          max_points = max_points,
          peaks = peaks,
          focus = focus
        ),
        peaks = peaks
      )
      part$z <- z_value
      part$sample_key <- samples[i]
      spectrum_parts[[i]] <- part
    }

    peaks_df <- sample_data$highlight_peaks
    if (!is.null(peaks_df) && nrow(peaks_df) > 0) {
      peaks_df$z <- z_value
      peaks_df$sample_key <- samples[i]
      peaks_parts[[i]] <- peaks_df
    }

    unmatched_df <- sample_data$unmatched_peaks
    if (!is.null(unmatched_df) && nrow(unmatched_df) > 0) {
      unmatched_df$z <- z_value
      unmatched_df$sample_key <- samples[i]
      unmatched_parts[[i]] <- unmatched_df
    }
  }

  spectrum_data <- as.data.frame(dplyr::bind_rows(spectrum_parts))
  peaks_data <- as.data.frame(dplyr::bind_rows(peaks_parts))
  unmatched_data <- as.data.frame(dplyr::bind_rows(unmatched_parts))

  # Peaks straight from a deconvolution carry no assignment yet
  if (nrow(peaks_data) > 0) {
    if (!"name" %in% names(peaks_data)) {
      peaks_data$name <- NA_character_
    }
    if (!"mw" %in% names(peaks_data)) peaks_data$mw <- NA_real_
  }

  if (nrow(spectrum_data) == 0 || !("mass" %in% names(spectrum_data))) {
    return(
      plotly::plot_ly() |>
        ensure_trace() |>
        plotly::layout(
          annotations = list(list(
            text = "No spectrum data available",
            xref = "paper",
            yref = "paper",
            x = 0.5,
            y = 0.5,
            showarrow = FALSE,
            font = list(
              size = 14,
              color = if (theme == "light") "black" else "white"
            )
          )),
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)"
        )
    )
  }

  # If truncated active adapt z variable
  if (!isFALSE(truncated)) {
    spectrum_data$z <- truncated$truncated[match(
      spectrum_data$z,
      truncated$original
    )]
  }

  if (time) {
    lvls <- rev(sort(unique(spectrum_data$z)))
  } else {
    lvls <- rev(unique(spectrum_data$z))
  }

  spectrum_data$z <- factor(
    spectrum_data$z,
    levels = if (time) {
      rev(sort(unique(spectrum_data$z)))
    } else {
      rev(unique(spectrum_data$z))
    }
  )

  # If truncated active adapt z variable
  if (!isFALSE(truncated)) {
    peaks_data$z <- truncated$truncated[match(
      peaks_data$z,
      truncated$original
    )]
  }

  # Transform z variable to factor
  peaks_data$z <- factor(
    peaks_data$z,
    levels = if (time) {
      rev(sort(unique(peaks_data$z)))
    } else {
      rev(unique(peaks_data$z))
    }
  )

  # Unmatched peaks share the spectrum's sample levels, so their traces land on
  # the same category of the sample axis as the spectrum they belong to
  if (nrow(unmatched_data) > 0) {
    if (!isFALSE(truncated)) {
      unmatched_data$z <- truncated$truncated[match(
        unmatched_data$z,
        truncated$original
      )]
    }
    unmatched_data$z <- factor(
      unmatched_data$z,
      levels = levels(spectrum_data$z)
    )
  }

  # The cubic view plots each spectrum at its position on the sample axis and
  # names the positions with tick labels. As a category axis, every point
  # carried its sample's name, which made up most of a large figure.
  # A level is a sample, or in the time view a time point; its spectra (the
  # replicates of that time) sit side by side around the level's position,
  # closer to each other than to the next level, in the order of their
  # declared replicates. Each spectrum is a trace of its own.
  spectra <- unique(spectrum_data$sample_key)
  spectrum_level <- as.integer(spectrum_data$z[
    match(spectra, spectrum_data$sample_key)
  ])
  replicate_label <- if (time) {
    replicate_of[match(spectra, samples)]
  } else {
    rep(NA_character_, length(spectra))
  }
  spectrum_order <- order(
    spectrum_level,
    replicate_label,
    match(spectra, samples),
    na.last = TRUE
  )
  spectra <- spectra[spectrum_order]
  spectrum_level <- spectrum_level[spectrum_order]
  replicate_label <- replicate_label[spectrum_order]
  spectrum_pos <- stats::setNames(numeric(length(spectra)), spectra)
  for (lvl in unique(spectrum_level)) {
    in_level <- spectrum_level == lvl
    m <- sum(in_level)
    gap <- if (m > 1) min(0.25, 0.7 / (m - 1)) else 0
    spectrum_pos[in_level] <- lvl + (seq_len(m) - (m + 1) / 2) * gap
  }
  # Named in hovers by their replicate, or their sample without one
  spectrum_suffix <- stats::setNames(
    ifelse(
      !is.na(replicate_label) & nzchar(trimws(replicate_label)),
      paste0(" (", replicate_label, ")"),
      ""
    ),
    spectra
  )
  shared <- spectrum_level %in% spectrum_level[duplicated(spectrum_level)]
  unnamed <- shared & !nzchar(spectrum_suffix)
  spectrum_suffix[unnamed] <- paste0(" (", spectra[unnamed], ")")

  spectrum_data$z_pos <- unname(spectrum_pos[spectrum_data$sample_key])
  if (nrow(peaks_data) > 0) {
    peaks_data$z_pos <- unname(spectrum_pos[peaks_data$sample_key])
  }
  if (nrow(unmatched_data) > 0) {
    unmatched_data$z_pos <- unname(spectrum_pos[unmatched_data$sample_key])
  }
  unmatched_show <- isTRUE(unmatched_show)
  um <- unmatched_marker(theme)

  font_color <- if (theme == "light") "black" else "white"
  inv_color <- if (theme == "light") "white" else "black"
  grid_color <- if (theme == "light") "rgba(0,0,0,0.1)" else "#7f7f7fff"
  zeroline_color <- if (theme == "light") {
    "rgba(0,0,0,0.5)"
  } else {
    "rgba(255,255,255,0.5)"
  }

  # Prepare hit marker symbols
  if (!all(is.na(peaks_data$mass))) {
    prot_peaks <- hits_summary$`Meas. Prot. [Da]`[
      if (time) {
        hits_summary$`Sample ID` %in% samples
      } else if (!isFALSE(truncated)) {
        hits_summary$truncSample_ID %in% peaks_data$z
      } else {
        hits_summary$`Sample ID` %in% peaks_data$z
      }
    ]
    prot_peaks <- prot_peaks[!is.na(prot_peaks)]

    prot_names <- unique(peaks_data$name[peaks_data$mass %in% prot_peaks])

    # Compounds in the shape of their colour round when one is given; the
    # 3D view draws only circles, squares, diamonds and crosses
    cmp_symbol <- if (is.null(symbol_cmp)) {
      rep("circle", nrow(peaks_data))
    } else {
      s <- unname(symbol_cmp[as.character(peaks_data$name)])
      ifelse(is.na(s), "circle", s)
    }
    if (cubic) {
      cmp_symbol <- ifelse(cmp_symbol == "circle", "circle", "square")
    }
    peaks_data <- dplyr::mutate(
      peaks_data,
      symbol = ifelse(mass %in% prot_peaks, "diamond", cmp_symbol),
      linecolor = font_color
    )
  } else {
    # No peak of the samples was assigned: no protein species to mark
    prot_names <- character(0)
    peaks_data <- dplyr::mutate(
      peaks_data,
      symbol = "circle",
      linecolor = font_color
    )
  }

  color_cmp <- color_cmp[!is.na(names(color_cmp))]

  # Prepare compound marker colors and symbols
  if (!is.null(color_cmp) && !is.null(color_variable)) {
    if (color_variable == "Compounds") {
      if (length(color_cmp)) {
        # Adding protein peak marker
        prot_colors <- rep(font_color, length(prot_names))
        names(prot_colors) <- prot_names
        color_cmp <- c(prot_colors, color_cmp)

        # Match colors to peaks data
        peaks_data$color <- color_cmp[match(
          as.character(peaks_data$name),
          names(color_cmp)
        )]

        marker_color <- ~ I(color)
      } else {
        marker_color <- font_color
      }

      peaks_data$mk_color <- if (is.character(marker_color)) {
        marker_color
      } else {
        peaks_data$color
      }
    } else if (color_variable == "Samples") {
      # Match colors to peaks and spectrum data
      peaks_data$z_color <- color_cmp[match(peaks_data$z, names(color_cmp))]
      spectrum_data$z_color <- color_cmp[match(
        spectrum_data$z,
        names(color_cmp)
      )]

      # Protein diamonds use theme fill; compound circles use sample color
      peaks_data <- dplyr::mutate(
        peaks_data,
        z_color = ifelse(symbol == "diamond", font_color, z_color)
      )

      peaks_data$mk_color <- peaks_data$z_color
    }
  } else {
    # Time colours, placed among all times of the result when its colour
    # key is given (z is in the displayed time unit, the key in the declared
    # one), so a time point keeps its colour across concentrations
    color_cmp <- key_colors(
      list(
        times = if (is.null(key)) {
          as.numeric(levels(spectrum_data$z))
        } else {
          key$times * time_factor
        }
      ),
      "Time",
      levels(spectrum_data$z),
      theme = theme
    )

    # Protein peaks in the font colour, compound peaks in the colour of their
    # time point: an inverse (white or black) fill would vanish on the
    # export background of the same shade
    peaks_data <- dplyr::mutate(
      peaks_data,
      color = ifelse(
        symbol == "diamond",
        font_color,
        unname(color_cmp[match(as.character(z), names(color_cmp))])
      )
    )
    peaks_data$mk_color <- peaks_data$color
    marker_color <- ~ I(color)

    # Match colors to spectrum data
    spectrum_data$z_color <- color_cmp[match(
      spectrum_data$z,
      names(color_cmp)
    )]
  }

  # Condition on data size; a sample without a peak has a spectrum all the same
  n_levels <- nlevels(spectrum_data$z)
  if (is.null(labels_show)) {
    labels_show <- (n_levels <= 8 &
      max(nchar(levels(spectrum_data$z))) <= 20) |
      isTRUE(time)
  }

  # Remove NA peaks
  peaks_data <- peaks_data[!is.na(peaks_data$mass), ]

  # Hover of the spectrum lines as a template, not a text string per point:
  # those strings made up most of the figure sent to the browser. The cubic
  # view reads the sample from its z axis, the planar one from the trace name.
  line_hover <- function(sample_ref, suffix = "") {
    paste0(
      "Mass: %{x:.1f} Da<br>Intensity: %{y:.2f}%<br>",
      if (time) {
        paste0(
          "Time: ",
          sample_ref,
          " ",
          gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]])
        )
      } else {
        paste0("Sample: ", sample_ref)
      },
      suffix,
      "<extra></extra>"
    )
  }

  # The per-sample traces -- each sample's spectrum line, then each sample's
  # peak markers -- ready-made, in sample order. They are appended to the
  # figure after plotly_build() (end of function): plotly spends some 20 ms
  # on every trace it builds, two per sample, so a full plate took seconds.
  # They are what plotly would have built; I() keeps the data arrays arrays.
  # The markers carry peaks_trace_tag and stay grouped with their sample, so
  # hiding a sample in the legend still hides its markers.
  # `line_color(lvl, rows)` gives a sample's colour; `marker` the marker trace
  # type, size and outline width.
  time_unit <- if (time) {
    paste0(" ", gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]]))
  } else {
    ""
  }
  sample_traces <- function(type, line_color, line_width, marker) {
    # One legend row per level (a time point's replicates share it, and a
    # click on it hides them all)
    lines <- list()
    rows_by_spectrum <- split(
      seq_len(nrow(spectrum_data)),
      spectrum_data$sample_key
    )
    shown_levels <- character(0)
    for (s in spectra) {
      rows <- spectrum_data[rows_by_spectrum[[s]], , drop = FALSE]
      if (nrow(rows) == 0) {
        next
      }
      lvl <- as.character(rows$z[1])
      trace <- list(
        type = type,
        mode = "lines",
        x = I(round(rows$mass, 2)),
        y = I(round(rows$intensity, 2)),
        name = lvl,
        legendgroup = lvl,
        showlegend = !lvl %in% shown_levels,
        line = c(
          list(color = line_color(lvl, rows)),
          if (!is.null(line_width)) list(width = line_width)
        ),
        hovertemplate = line_hover("%{fullData.name}", spectrum_suffix[[s]])
      )
      shown_levels <- c(shown_levels, lvl)
      if (type == "scatter3d") {
        trace$z <- I(rows$z_pos)
      }
      lines[[length(lines) + 1]] <- score_trace(
        trace,
        spectrum_score(s),
        fill = FALSE
      )
    }

    markers <- list()
    if (nrow(peaks_data) > 0) {
      peaks_by_spectrum <- split(
        seq_len(nrow(peaks_data)),
        peaks_data$sample_key
      )
      for (s in intersect(spectra, names(peaks_by_spectrum))) {
        peaks_lvl <- peaks_data[peaks_by_spectrum[[s]], , drop = FALSE]
        peaks_lvl <- peaks_lvl[!is.na(peaks_lvl$z), , drop = FALSE]
        if (nrow(peaks_lvl) == 0) {
          next
        }
        lvl <- as.character(peaks_lvl$z[1])
        trace <- list(
          type = marker$type,
          mode = "markers",
          x = I(peaks_lvl$mass),
          y = I(peaks_lvl$intensity),
          legendgroup = lvl,
          showlegend = FALSE,
          visible = symbols_show,
          meta = peaks_trace_tag,
          marker = list(
            color = I(peaks_lvl$mk_color),
            symbol = I(peaks_lvl$symbol),
            size = marker$size,
            zindex = 100,
            line = list(color = inv_color, width = marker$line_width)
          ),
          hoverinfo = "text",
          text = I(paste0(
            ifelse(
              is.na(peaks_lvl$name),
              "",
              paste0("Name: ", peaks_lvl$name, "<br>")
            ),
            "Measured: ",
            peaks_lvl$mass,
            " Da<br>Intensity: ",
            round(peaks_lvl$intensity, 2),
            if (time) "%<br>Time: " else "%<br>Sample: ",
            lvl,
            time_unit,
            spectrum_suffix[[s]],
            ifelse(
              is.na(peaks_lvl$mw),
              "",
              paste0("<br>Theor. Mw: ", peaks_lvl$mw)
            )
          ))
        )
        if (marker$type == "scatter3d") {
          trace$z <- I(peaks_lvl$z_pos)
        }
        markers[[length(markers) + 1]] <- score_trace(
          trace,
          spectrum_score(s),
          fill = isTRUE(uniscore)
        )
      }
    }

    c(lines, markers)
  }

  # Built and trimmed for the browser at the end (slim_spectrum())
  group_title <- NULL
  fig <- if (cubic) {
    # The sample's colour, or the font colour when the compounds carry it.
    # 3D markers are sized on a different scale than 2D ones.
    per_sample <- sample_traces(
      "scatter3d",
      function(lvl, rows) {
        if ("z_color" %in% names(rows)) rows$z_color[1] else font_color
      },
      line_width = 1,
      marker = list(type = "scatter3d", size = 5, line_width = 3)
    )
    plot <- plotly::plot_ly()

    per_sample <- c(
      per_sample,
      unmatched_sample_traces(
        unmatched_data,
        spectra = spectra,
        suffix = spectrum_suffix,
        cubic = TRUE,
        visible = unmatched_show,
        um = um,
        inv_color = inv_color,
        time = time,
        units = units,
        score = spectrum_score
      )
    )
    plot <- add_unmatched_traces(
      plot,
      unmatched_data,
      cubic = TRUE,
      visible = unmatched_show,
      um = um,
      legend = !time
    )

    if (nrow(peaks_data) > 0 && !time) {
      name_entries <- spectrum_marker_entries(peaks_data, color_variable)

      # Marker symbols are listed without group titles: the symbol and name
      # say what each one marks, and a "Compounds" title would also seem to
      # claim the "Unmatched" row listed after it
      for (i in seq_len(nrow(name_entries))) {
        entry_name <- name_entries$name[i]
        sym <- name_entries$symbol[i]
        is_protein <- sym == "diamond"
        lg <- legend_key_group(if (is_protein) "proteins" else "compounds")
        # Coloured by compound, a compound's row shows its colour and shape:
        # the legend is where the colours are named. Otherwise it shows the
        # shape in the font colour, filled and outlined like the peaks.
        chip_color <- if (
          !is_protein &&
            identical(color_variable, "Compounds") &&
            entry_name %in% names(color_cmp)
        ) {
          unname(color_cmp[[entry_name]])
        }

        args <- list(
          p = plot,
          inherit = FALSE,
          type = "scatter",
          mode = "markers",
          x = 0,
          y = 0,
          name = entry_name,
          legendgroup = lg,
          marker = list(
            color = chip_color %||% font_color,
            symbol = sym,
            size = 8,
            line = list(color = inv_color, width = 1)
          ),
          visible = symbols_show,
          meta = peaks_trace_tag,
          showlegend = TRUE,
          legendrank = i,
          hoverinfo = "skip"
        )
        plot <- do.call(plotly::add_trace, args)
      }
    }
    if (!time) {
      # The spectra are the time points of one concentration in time
      # mode; the marker rows above them need no title of their own.
      # Set on the first trace after the final build (end of function).
      group_title <- list(
        text = if (time) {
          paste0(
            "Time [",
            gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]]),
            "]"
          )
        } else {
          "Samples"
        },
        font = list(color = font_color)
      )
    }

    plot |>
      plotly::layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        font = list(size = 14, color = font_color),
        showlegend = legend_show,
        xaxis = list(
          visible = FALSE,
          showgrid = FALSE,
          zeroline = FALSE,
          range = c(1, 2)
        ),
        yaxis = list(
          visible = FALSE,
          showgrid = FALSE,
          zeroline = FALSE,
          range = c(1, 2)
        ),
        legend = list(
          bgcolor = "rgba(0,0,0,0)",
          bordercolor = "rgba(0,0,0,0)",
          font = list(size = 11, color = font_color),
          itemsizing = "constant",
          tracegroupgap = 4,
          title = list(text = "", color = font_color)
        ),
        # 3D Scene Styling
        scene = list(
          aspectmode = "manual",
          aspectratio = list(
            x = 1,
            y = 1,
            z = ifelse(n_levels <= 3, 0.3, 1.0)
          ),
          xaxis = list(
            title = "Mass [Da]",
            titlefont = list(size = 14, color = font_color),
            tickfont = list(size = 12, color = font_color),
            gridcolor = grid_color,
            showgrid = TRUE,
            showline = FALSE,
            linecolor = "rgba(0,0,0,0)",
            showzeroline = FALSE,
            zerolinecolor = "rgba(0,0,0,0)",
            showticklabels = TRUE,
            showspikes = FALSE,
            showbackground = FALSE
          ),
          yaxis = list(
            title = "Intensity [%]",
            titlefont = list(size = 14, color = font_color),
            tickfont = list(size = 12, color = font_color),
            gridcolor = grid_color,
            showgrid = TRUE,
            showline = FALSE,
            linecolor = "rgba(0,0,0,0)",
            showzeroline = FALSE,
            zerolinecolor = "rgba(0,0,0,0)",
            showticklabels = TRUE,
            showspikes = FALSE,
            showbackground = FALSE
          ),
          zaxis = list(
            title = ifelse(
              time,
              paste0(
                "Time [",
                gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]]),
                "]"
              ),
              ""
            ),
            titlefont = list(size = 14, color = font_color),
            tickfont = list(size = 12, color = font_color),
            gridcolor = grid_color,
            showgrid = ifelse(time, TRUE, FALSE),
            showline = FALSE,
            linecolor = "rgba(0,0,0,0)",
            showzeroline = FALSE,
            zerolinecolor = "rgba(0,0,0,0)",
            showticklabels = labels_show,
            showspikes = FALSE,
            showbackground = FALSE,
            # Sample positions (z_pos), named by their samples
            tickvals = seq_along(levels(spectrum_data$z)),
            ticktext = levels(spectrum_data$z)
          ),
          camera = list(
            # center = list(x = 0.33, y = -0.05, z = 0.05),
            center = list(
              # With no legend there is nothing to dodge and the spectrum sits
              # centred; see spectrum_legend_camera_x.
              x = if (legend_show) spectrum_legend_camera_x else 0,
              y = ifelse(n_levels < 4, 0.075, -0.05),
              z = 0.05
            ),
            # Far enough for the axis titles to fit into a small card
            eye = if (n_levels <= 3) {
              list(
                x = 1 +
                  n_levels / 20 +
                  ifelse(labels_show, 0.2, 0),
                y = 0.7 +
                  n_levels / 20 +
                  ifelse(labels_show, 0.2, 0),
                z = 1 +
                  n_levels / 20 +
                  ifelse(labels_show, 0.2, 0)
              )
            } else {
              list(x = 1.30, y = 0.85, z = 1.82)
            },
            up = list(x = -0.28, y = 0.9, z = -0.33)
          )
        )
      )
  } else {
    planar_colors <- if (
      !is.null(color_variable) && color_variable == "Samples"
    ) {
      color_cmp
    } else if (!is.null(color_variable) && color_variable == "Compounds") {
      # Lines all same color; compound markers handle the coloring
      z_levels <- levels(spectrum_data$z)
      stats::setNames(rep(font_color, length(z_levels)), z_levels)
    } else {
      color_cmp
    }

    # Lines as WebGL rather than SVG: a spectrum runs to thousands of points
    # per sample, which the SVG renderer draws one path node at a time.
    # Markers as SVG, in front of the lines (see unmatched_marker()).
    per_sample <- sample_traces(
      "scattergl",
      function(lvl, rows) {
        col <- unname(planar_colors[lvl])
        if (length(col) == 1 && !is.na(col)) col else font_color
      },
      line_width = NULL,
      marker = list(type = "scatter", size = 10, line_width = 1.5)
    )
    plot_2d <- plotly::plot_ly()

    per_sample <- c(
      per_sample,
      unmatched_sample_traces(
        unmatched_data,
        spectra = spectra,
        suffix = spectrum_suffix,
        cubic = FALSE,
        visible = unmatched_show,
        um = um,
        inv_color = inv_color,
        time = time,
        units = units,
        score = spectrum_score
      )
    )
    plot_2d <- add_unmatched_traces(
      plot_2d,
      unmatched_data,
      cubic = FALSE,
      visible = unmatched_show,
      um = um,
      legend = TRUE
    )

    if (nrow(peaks_data) > 0) {
      name_entries <- spectrum_marker_entries(peaks_data, color_variable)

      # Marker symbols are listed without group titles: the symbol and name
      # say what each one marks, and a "Compounds" title would also seem to
      # claim the "Unmatched" row listed after it
      for (i in seq_len(nrow(name_entries))) {
        entry_name <- name_entries$name[i]
        sym <- name_entries$symbol[i]
        is_protein <- sym == "diamond"
        lg <- legend_key_group(if (is_protein) "proteins" else "compounds")
        # As in the cubic branch: the compound's colour when it has one,
        # otherwise the font colour, always filled and outlined like the peaks
        chip_color <- if (
          !is_protein &&
            identical(color_variable, "Compounds") &&
            entry_name %in% names(color_cmp)
        ) {
          unname(color_cmp[[entry_name]])
        }

        args <- list(
          p = plot_2d,
          inherit = FALSE,
          type = "scatter",
          mode = "markers",
          x = 0,
          y = 0,
          xaxis = "x2",
          yaxis = "y2",
          name = entry_name,
          legendgroup = lg,
          marker = list(
            color = chip_color %||% font_color,
            symbol = sym,
            size = 8,
            line = list(color = inv_color, width = 1)
          ),
          visible = symbols_show,
          meta = peaks_trace_tag,
          showlegend = TRUE,
          legendrank = i,
          hoverinfo = "skip"
        )
        plot_2d <- do.call(plotly::add_trace, args)
      }
    }
    if (nrow(peaks_data) > 0 || !time) {
      # As in the cubic branch: set after the final build
      group_title <- list(
        text = if (time) {
          paste0(
            "Time [",
            gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]]),
            "]"
          )
        } else {
          "Samples"
        },
        font = list(color = font_color)
      )
    }

    plot_2d |>
      plotly::layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        font = list(size = 14, color = font_color),
        showlegend = legend_show,
        xaxis = list(
          title = "Mass [Da]",
          color = font_color,
          gridcolor = grid_color,
          zerolinecolor = zeroline_color
        ),
        yaxis = list(
          title = "Intensity [%]",
          color = font_color,
          gridcolor = grid_color,
          zerolinecolor = zeroline_color
        ),
        xaxis2 = list(
          visible = FALSE,
          showgrid = FALSE,
          zeroline = FALSE,
          range = c(1, 2),
          overlaying = "x"
        ),
        yaxis2 = list(
          visible = FALSE,
          showgrid = FALSE,
          zeroline = FALSE,
          range = c(1, 2),
          overlaying = "y"
        ),
        legend = list(
          bgcolor = "rgba(0,0,0,0)",
          bordercolor = "rgba(0,0,0,0)",
          font = list(size = 11, color = font_color),
          itemsizing = "constant",
          tracegroupgap = 4,
          title = list(text = "", color = font_color)
        )
      )
  }

  # One build for the rest of the figure (legend rows, unmatched peaks,
  # layout), then the per-sample traces in front of it, as plotly would have
  # ordered them. The first spectrum titles the legend group (plotly::style()
  # built the whole figure once more just for that).
  # Without legend rows or unmatched peaks the rest has no trace of its own,
  # and plotly would build a placeholder one (and warn) from the bare
  # plot_ly(); only that bare entry is left in attrs then.
  if (length(fig$x$attrs) <= 1) {
    fig$x$attrs <- fig$x$attrs[0]
  }
  fig <- slim_spectrum(fig)
  # A build without traces counts as parcoords to plotly, which drops the top
  # margin then; plotly.js falls back to 100 px, and the legend hanging from
  # the plot area lost that much height and scrolled
  if (is.null(fig$x$layout$margin$t)) {
    fig$x$layout$margin$t <- 25
  }
  if (length(per_sample) > 0 && !is.null(group_title)) {
    per_sample[[1]]$legendgrouptitle <- group_title
  }
  fig$x$data <- c(per_sample, fig$x$data)

  if (fit_range) {
    if (cubic) {
      fig$x$layout$scene$xaxis$range <- focus
    } else {
      fig$x$layout$xaxis$range <- focus
    }
  }
  fig$x$layout$meta <- spectrum_x_meta(
    focus,
    fit_range,
    axis = if (cubic) "scene.xaxis" else "xaxis"
  )

  # TRIAL: how the axes are named (scene_axis_titles())
  if (cubic && nrow(spectrum_data) > 0) {
    z_levels <- levels(spectrum_data$z)
    time_unit <- if (time) gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]])
    titled <- scene_axis_titles(
      fig$x$layout$scene,
      list(
        xaxis = list(
          title = "Mass [Da]",
          unit = "Da",
          lim = if (fit_range) {
            focus
          } else {
            range(spectrum_data$mass, na.rm = TRUE)
          },
          thousands = TRUE,
          at = c(0.5, 0, 1),
          shift = c(-74, -42)
        ),
        yaxis = list(
          title = "Intensity [%]",
          unit = "%",
          lim = c(0, max(spectrum_data$intensity, na.rm = TRUE)),
          n = 2,
          at = c(0, 0.5, 1),
          shift = c(-72, 0),
          angle = -90
        ),
        zaxis = list(
          title = if (time) paste0("Time [", time_unit, "]") else "",
          unit = time_unit,
          lim = c(1, max(1, length(z_levels))),
          tickvals = seq_along(z_levels),
          ticktext = z_levels,
          key_range = z_levels[c(1, length(z_levels))],
          at = c(1, 0, 0.5),
          shift = c(60, -30)
        )
      ),
      font_color
    )
    fig$x$layout$scene <- titled$scene
    fig$x$layout$annotations <- c(fig$x$layout$annotations, titled$annotations)
    # plotly.js lays the sample labels out even when they are hidden, which
    # for a full plate took most of the time the browser needed to draw. Kept
    # aside for relayout_spectrum_labels(), which shows them on demand. (On a
    # time axis the grid follows the ticks, so they stay.)
    if (!time) {
      fig$x$layout$meta$sample_labels <- I(z_levels)
      if (!labels_show) {
        fig$x$layout$scene$zaxis[c("tickvals", "ticktext")] <- NULL
      }
    }
  }

  scored <- vapply(
    fig$x$data,
    function(t) !is.null(t$marker$coloraxis),
    logical(1)
  )
  if (any(scored)) {
    fig$x$layout <- uniscore_scale(
      fig$x$layout,
      offset = if (cubic) 8 else 50,
      show = symbols_show
    )
    # The legend names the shapes of the compounds only, not their colours
    names <- setdiff(peaks_trace_indices(fig) + 1L, which(scored))
    for (i in names) {
      fig$x$data[[i]]$marker$color <- font_color
    }
  }
  fig
}

# Unmatched peak markers of multiple_spectra() ----
#
# One trace per sample, grouped with that sample's spectrum so hiding it in the
# legend hides its unmatched peaks too, plus a single legend row naming the
# symbol. Every trace carries unmatched_trace_tag, so the peaks are toggled on
# the rendered figure rather than by a rebuild.
#
# unmatched_sample_traces() gives the per-sample traces ready-made, appended
# with the other per-sample traces after plotly_build() (see multiple_spectra()
# for why); add_unmatched_traces() adds the legend row through plotly.
unmatched_sample_traces <- function(
  unmatched_data,
  spectra,
  suffix,
  cubic,
  visible,
  um,
  inv_color,
  time = FALSE,
  units = NULL,
  # The UniScore of a spectrum
  score = function(s) NA
) {
  if (is.null(unmatched_data) || nrow(unmatched_data) == 0) {
    return(list())
  }

  time_unit <- if (time) {
    paste0(" ", gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]]))
  } else {
    ""
  }

  # One trace per spectrum (`spectra`, in their order), grouped with its
  # level; `suffix` names a spectrum among the replicates of its level
  traces <- list()
  by_spectrum <- split(seq_len(nrow(unmatched_data)), unmatched_data$sample_key)
  for (s in intersect(spectra, names(by_spectrum))) {
    um_lvl <- unmatched_data[by_spectrum[[s]], , drop = FALSE]
    um_lvl <- um_lvl[!is.na(um_lvl$z), , drop = FALSE]

    if (nrow(um_lvl) == 0) {
      next
    }
    lvl <- as.character(um_lvl$z[1])

    trace <- list(
      # SVG in 2D, as WebGL draws the symbol garbled on some GPUs; see
      # unmatched_marker()
      type = if (cubic) "scatter3d" else "scatter",
      mode = "markers",
      x = I(um_lvl$mass),
      y = I(um_lvl$intensity),
      legendgroup = lvl,
      visible = visible,
      meta = unmatched_trace_tag,
      # 3D markers are sized in a different scale than 2D ones. The 2D cross
      # is line-only and drawn by its line colour; the solid 3D one gets an
      # outline like the hit markers of that view.
      marker = list(
        color = if (cubic) um$color else um$fill,
        symbol = if (cubic) um$symbol_3d else um$symbol,
        size = if (cubic) 3 else 8,
        line = list(
          color = if (cubic) inv_color else um$fill,
          width = if (cubic) 2 else um$width
        )
      ),
      hoverinfo = "text",
      text = I(paste0(
        "Unmatched Peak",
        "<br>Measured: ",
        um_lvl$mass,
        " Da<br>Intensity: ",
        round(um_lvl$intensity, 2),
        if (time) "%<br>Time: " else "%<br>Sample: ",
        lvl,
        time_unit,
        suffix[[s]]
      )),
      showlegend = FALSE
    )
    if (cubic) {
      trace$z <- I(um_lvl$z_pos)
    }
    traces[[length(traces) + 1]] <- score_trace(trace, score(s), fill = FALSE)
  }
  traces
}

add_unmatched_traces <- function(
  plot,
  unmatched_data,
  cubic,
  visible,
  um,
  legend = TRUE
) {
  if (is.null(unmatched_data) || nrow(unmatched_data) == 0 || !legend) {
    return(plot)
  }

  args <- list(
    p = plot,
    inherit = FALSE,
    type = "scatter",
    mode = "markers",
    x = 0,
    y = 0,
    name = "Unmatched",
    legendgroup = legend_key_group("unmatched"),
    marker = list(
      color = um$fill,
      symbol = um$symbol,
      size = 8,
      line = list(color = um$fill, width = um$width)
    ),
    visible = visible,
    meta = unmatched_trace_tag,
    showlegend = TRUE,
    # After the protein and compound rows (ranked 1..n), ahead of the
    # sample rows (plotly's default rank of 1000)
    legendrank = 999,
    hoverinfo = "skip"
  )

  if (!cubic) {
    args$xaxis <- "x2"
    args$yaxis <- "y2"
  }

  do.call(plotly::add_trace, args)
}
