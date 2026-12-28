# app/logic/kinetics_plots.R

# Plots of the binding kinetics

box::use(
  app / logic / conversion_colors[key_symbols],
  app / logic / conversion_labels[fmt_species_mass, sort_series],
  app / logic / conversion_units[conc_display],
  app / logic / palette[concentration_symbols, control_symbol],
)

box::use(
  rlang[`%||%`],
)

# k_obs points and fitted hyperbola of every entry of `entries` (see
# proteoform_kobs_plot()). Shared by the Proteoforms tab and the k_obs curve of
# the Binding tab; `group_title` puts the proteoform rows under a legend
# heading of their own when they join another legend.
#
# Entries named in `subtle` are context rather than the subject of the plot and
# are drawn in the background: thin dotted line, small open markers, no error
# bars, faded. The Binding tab passes the proteoforms, the Proteoforms tab the
# pooled fit.
#
# With `extrapolate_to` the fitted curve of every entry is continued as a
# dashed line from its highest concentration to that concentration.
#' @export
add_proteoform_kobs_traces <- function(
  plot,
  entries,
  colors,
  font_color,
  conc_unit,
  time_unit,
  group_title = NULL,
  subtle = character(0),
  extrapolate_to = NULL
) {
  # Entries with k_obs points, and of those the ones without binding at any
  # concentration (drawn hidden, see below)
  has_points <- function(label) {
    tbl <- entries[[label]]$kobs
    !is.null(tbl) && nrow(tbl) > 0
  }
  no_binding <- function(label) {
    tbl <- entries[[label]]$kobs
    k <- tbl$kobs[as.numeric(rownames(tbl)) > 0 & !is.na(tbl$kobs)]
    label != "Pooled" && length(k) > 0 && all(k == 0)
  }
  # A species with more than half of its values at a detection limit (its
  # `limit_share`) has k_obs that describe the limit, not the proteoform: a
  # form read at 100 % from the first time point gets a k_obs only bounded by
  # that time point, often far above all others, and the axis it stretches
  # flattens every real curve. It is drawn hidden as well.
  pinned <- function(label) {
    label != "Pooled" && isTRUE(entries[[label]]$limit_share > 0.5)
  }
  hidden <- function(label) no_binding(label) || pinned(label)
  drawn <- Filter(has_points, names(entries))
  # Hidden species come last: plotly draws a legend group title in the style
  # of the group's first row, and a hidden first row greys it out. The title
  # goes on the first visible trace.
  ordered <- c(
    Filter(Negate(hidden), names(entries)),
    Filter(hidden, names(entries))
  )
  title_label <- c(Filter(Negate(hidden), drawn), drawn)[1]

  for (label in ordered) {
    kobs_tbl <- entries[[label]]$kobs
    if (is.null(kobs_tbl) || !nrow(kobs_tbl)) {
      next
    }
    background <- label %in% subtle
    color <- if (label == "Pooled") font_color else unname(colors[label])
    name <- if (label == "Pooled") {
      "Pooled"
    } else {
      paste0(fmt_species_mass(label), " Da")
    }
    group <- if (is.null(group_title)) name else "proteoforms"
    symbol <- if (label == "Pooled") "diamond" else "circle"

    points <- data.frame(
      conc = as.numeric(rownames(kobs_tbl)),
      kobs = kobs_tbl$kobs,
      kobs_se = kobs_tbl$kobs_se
    )
    points <- points[!is.na(points$kobs) & points$conc > 0, , drop = FALSE]
    points$kobs_se[is.na(points$kobs_se)] <- 0

    # A species without binding at any concentration would draw a row of
    # zeros, exactly on top of any other such species, so that all but the
    # last stay hidden. Its legend row says so, and its zeros start hidden: a
    # click on the row shows them.
    if (no_binding(label)) {
      args <- list(
        p = plot,
        data = points,
        x = ~conc,
        y = ~kobs,
        visible = "legendonly",
        name = paste0(name, " · no binding"),
        legendgroup = group,
        opacity = if (background) 0.5 else 1,
        marker = list(
          size = if (background) 6 else 10,
          color = "rgba(0,0,0,0)",
          symbol = paste0(symbol, "-open"),
          line = list(width = 1, color = color)
        ),
        hovertemplate = paste0(
          "<b>",
          name,
          "</b><br>No binding at ",
          "%{x} ",
          conc_unit,
          "<extra></extra>"
        ),
        showlegend = TRUE,
        inherit = FALSE
      )
      if (!is.null(group_title) && identical(label, title_label)) {
        args$legendgrouptitle <- list(
          text = group_title,
          font = list(color = font_color)
        )
      }
      plot <- do.call(plotly::add_markers, args)
      next
    }

    # Mostly limit values: hidden until its legend row is clicked
    visible <- if (pinned(label)) "legendonly" else TRUE
    legend_name <- if (pinned(label)) {
      paste0(name, " · limit values")
    } else {
      name
    }

    kinact_ki <- entries[[label]]$kinact_ki
    kd <- kinact_ki$Kobs_Data
    if (!is.null(kd) && nrow(kd) > 0) {
      kd <- kd[!is.na(kd$predicted_kobs), , drop = FALSE]
      plot <- plotly::add_lines(
        plot,
        data = kd,
        x = ~conc,
        y = ~predicted_kobs,
        visible = visible,
        name = name,
        legendgroup = group,
        opacity = if (background) 0.5 else 1,
        line = list(
          width = if (background) 1 else 1.5,
          color = color,
          dash = if (background) "dot" else "solid"
        ),
        hoverinfo = "skip",
        showlegend = FALSE,
        inherit = FALSE
      )

      fit_end <- if (nrow(kd)) max(kd$conc) else NA_real_
      if (
        !is.null(extrapolate_to) &&
          is.finite(fit_end) &&
          extrapolate_to > fit_end
      ) {
        grid_out <- seq(fit_end, extrapolate_to, length.out = 200)
        kobs_out <- kobs_model_at(kinact_ki, grid_out)
        if (length(kobs_out) == length(grid_out) && all(is.finite(kobs_out))) {
          plot <- plotly::add_lines(
            plot,
            x = grid_out,
            y = kobs_out,
            visible = visible,
            name = name,
            legendgroup = group,
            opacity = if (background) 0.5 else 1,
            line = list(
              width = if (background) 1 else 1.5,
              color = color,
              dash = "dash"
            ),
            hoverinfo = "skip",
            showlegend = FALSE,
            inherit = FALSE
          )
        }
      }
    }

    args <- list(
      p = plot,
      data = points,
      x = ~conc,
      y = ~kobs,
      visible = visible,
      name = legend_name,
      legendgroup = group,
      opacity = if (background) 0.5 else 1,
      marker = if (background) {
        list(
          size = 6,
          color = color,
          symbol = paste0(symbol, "-open"),
          line = list(width = 1, color = color)
        )
      } else {
        list(
          size = 10,
          color = color,
          symbol = symbol,
          line = list(width = 1, color = font_color)
        )
      },
      hovertemplate = paste0(
        "<b>",
        name,
        "</b><br>Concentration: %{x} ",
        conc_unit,
        "<br>k<sub>obs</sub>: %{y:.4g} ",
        time_unit,
        "⁻¹<extra></extra>"
      ),
      showlegend = TRUE,
      inherit = FALSE
    )
    if (!background) {
      args$error_y <- list(
        type = "data",
        array = ~kobs_se,
        visible = TRUE,
        thickness = 1.5,
        width = 4,
        color = color
      )
    }
    if (!is.null(group_title) && identical(label, title_label)) {
      args$legendgrouptitle <- list(
        text = group_title,
        font = list(color = font_color)
      )
    }
    plot <- do.call(plotly::add_markers, args)
  }

  plot
}

# Tick formatting shared by the kinetics plot axes. Plotly's default renders
# magnitudes as SI prefixes ("5µ", "3.6k"), which reads as a unit on axes that
# already carry one. Powers of ten instead, matching how the result cards
# render values via format_scientific().
#' @export
sci_axis_ticks <- list(
  exponentformat = "power",
  showexponent = "all"
)

# A number for plot annotations in the style of those ticks: 1.06×10⁻⁴ as
# HTML, three significant digits. Powers of ten from the same magnitudes as
# format_scientific(); in between a plain number.
#' @export
fmt_sci_html <- function(x, digits = 3) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x)) {
    return("N/A")
  }
  exponent <- if (x == 0) 0 else floor(log10(abs(signif(x, digits))))
  if (exponent > -3 && exponent < 4) {
    return(trimws(formatC(x, digits = digits, format = "g")))
  }
  mantissa <- signif(x / 10^exponent, digits)
  paste0(
    sub("-", "−", format(mantissa, digits = digits)),
    "×10<sup>",
    sub("-", "−", exponent),
    "</sup>"
  )
}

# Marker symbol per concentration, highest concentration first. Built once
# from all analysed concentrations and handed to every plot that shows
# concentrations, so a concentration keeps its shape whatever subset a plot
# draws (a single concentration tab, excluded concentrations).
#' @export
concentration_symbol_map <- function(concentrations) {
  conc <- unique(as.character(concentrations))
  conc <- conc[order(as.numeric(conc), decreasing = TRUE)]
  key_symbols(
    list(concentrations = suppressWarnings(as.numeric(conc))),
    conc
  )
}

# The given symbol map, extended by any concentration it does not know;
# without a map, symbols follow the plotted concentrations
resolve_symbol_map <- function(symbol_map, concentrations) {
  if (is.null(symbol_map)) {
    return(concentration_symbol_map(concentrations))
  }
  missing <- setdiff(unique(as.character(concentrations)), names(symbol_map))
  if (length(missing) > 0) {
    # The control keeps its own symbol; other unknown concentrations take
    # the symbols that follow the map's
    is_control <- suppressWarnings(as.numeric(missing)) %in% 0
    used <- sum(names(symbol_map) != "0" & symbol_map != control_symbol)
    extra <- concentration_symbols[
      (used + cumsum(!is_control) - 1L) %% length(concentration_symbols) + 1L
    ]
    extra[is_control] <- control_symbol
    symbol_map <- c(symbol_map, stats::setNames(extra, missing))
  }
  symbol_map
}

# Replicate series of single samples ----
#
# Shared by the plots that draw every sample (Global Fit Residuals, Binding
# Curve, its 3D view): colour and shape give the concentration, the fill the
# replicate series - filled, open, dotted, open with dot. 3D markers know
# fewer symbols, so there it is filled and open circle, filled and open square.
series_fill_variants <- function(series) {
  levels <- sort_series(series)
  variants <- c("", "-open", "-dot", "-open-dot")
  stats::setNames(variants[(seq_along(levels) - 1) %% length(variants) + 1], levels)
}

series_symbols_3d <- function(series) {
  levels <- sort_series(series)
  symbols <- c("circle", "circle-open", "square", "square-open")
  stats::setNames(symbols[(seq_along(levels) - 1) %% length(symbols) + 1], levels)
}

# Legend group naming the series by their fill, in shape-neutral circles of
# the text colour. `symbols` maps series to the full symbol name. Each entry
# carries one missing point: plotly.js leaves traces without any point out of
# the legend, and a missing value draws nothing. It is wrapped in a list since
# plotly_build() drops plain NA values together with the whole trace.
add_series_legend <- function(p, symbols, font_color, scene = FALSE) {
  # A filled dotted marker draws its dot in the line colour, which therefore
  # has to stand off the filled text colour
  contrast <- if (mean(grDevices::col2rgb(font_color)) < 128) "white" else "black"
  for (i in seq_along(symbols)) {
    s <- names(symbols)[i]
    open <- grepl("open", symbols[[s]])
    filled_dot <- !open && grepl("dot", symbols[[s]])
    marker <- list(
      size = if (scene) 6 else 10,
      color = font_color,
      symbol = symbols[[s]],
      line = if (filled_dot) {
        list(width = 1, color = contrast)
      } else {
        list(width = if (open) 2 else 0, color = font_color)
      }
    )
    group_title <- if (i == 1) {
      list(text = "Replicate series", font = list(color = font_color))
    }
    p <- if (scene) {
      plotly::add_trace(
        p,
        type = "scatter3d",
        mode = "markers",
        x = list(NA),
        y = list(NA),
        z = list(NA),
        name = s,
        legendgroup = legend_key_group("series"),
        legendgrouptitle = group_title,
        marker = marker,
        hoverinfo = "skip",
        inherit = FALSE
      )
    } else {
      plotly::add_markers(
        p,
        x = list(NA),
        y = list(NA),
        name = s,
        legendgroup = legend_key_group("series"),
        legendgrouptitle = group_title,
        marker = marker,
        hoverinfo = "skip",
        inherit = FALSE
      )
    }
  }
  p
}

# Legend group naming the curve styles of the Binding Curve in the text
# colour. `styles` maps the entry name to its line dash. Legend-only entries as
# in add_series_legend().
add_fit_legend <- function(p, styles, font_color) {
  for (i in seq_along(styles)) {
    group_title <- if (i == 1) {
      list(text = "Fits", font = list(color = font_color))
    }
    p <- plotly::add_lines(
      p,
      x = list(NA),
      y = list(NA),
      name = names(styles)[i],
      legendgroup = legend_key_group("fits"),
      legendgrouptitle = group_title,
      line = list(
        width = if (styles[[i]] == "dash") 1.2 else 2,
        dash = styles[[i]],
        color = font_color
      ),
      hoverinfo = "skip",
      inherit = FALSE
    )
  }
  p
}

# Curves of the global fit for the Binding Curve: per fitted concentration
# Plateau * (1 - exp(-kobs * t)) with the plateau and k_obs([I]) of the global
# kinact/KI fit, keyed by the concentration labels of `binding_table` (matched
# numerically, the labels follow the unit view). NULL without a global fit.
#' @export
global_binding_curves <- function(kinact_ki_result, binding_table, n = 201) {
  plateaus <- kinact_ki_result$Plateaus
  if (is.null(plateaus) || !nrow(plateaus) || !nrow(binding_table)) {
    return(NULL)
  }
  keys <- unique(as.character(binding_table$concentration))
  key_num <- suppressWarnings(as.numeric(keys))
  grid <- seq(0, max(binding_table$time, na.rm = TRUE), length.out = n)

  curves <- lapply(seq_len(nrow(plateaus)), function(i) {
    conc <- plateaus$conc[i]
    hit <- which(abs(key_num - conc) <= 1e-9 * max(abs(conc), 1e-300))
    if (!length(hit)) {
      return(NULL)
    }
    kobs <- kobs_model_at(kinact_ki_result, conc)
    data.frame(
      time = grid,
      predicted_binding = plateaus$plateau[i] * (1 - exp(-kobs * grid)),
      concentration = keys[hit[1]],
      kobs = kobs,
      plateau = plateaus$plateau[i]
    )
  })
  curves <- do.call(rbind, curves)
  if (is.null(curves)) {
    return(NULL)
  }
  curves$concentration <- factor(curves$concentration, levels = keys)
  curves
}

# Function to generate and display binding plot
#
# With `kinact_ki_result` the curves are those of the global fit, the model
# kinact/KI and KI come from; concentrations outside it (excluded or without
# response) keep their own fit. The untreated control gets no curve: it is not
# fitted, and its samples show any background binding by themselves.
# `show_single` adds the fit of every concentration on its own as a dashed
# line, for comparison.
#' @export
make_binding_plot <- function(
  kobs_result,
  filter_conc = NULL,
  colors = NULL,
  units = NULL,
  theme = "light",
  points = c("samples", "mean", "both"),
  symbol_map = NULL,
  kinact_ki_result = NULL,
  show_single = FALSE
) {
  # Which observations to draw: the individual samples (what the global fit
  # sees), mean ± SD per time point, or both
  points <- match.arg(points)
  show_means <- points != "samples"

  # Individual sample points (every sample enters the fit on its own)
  sample_points <- if (points != "mean") kobs_result$binding_points

  # Filter for specified concentration
  if (!is.null(filter_conc)) {
    kobs_result$binding_table <- dplyr::filter(
      kobs_result$binding_table,
      concentration == filter_conc
    )
    if (!is.null(sample_points)) {
      sample_points <- dplyr::filter(
        sample_points,
        concentration == filter_conc
      )
    }
  }

  # Mean per time point (rows of the curve table that carry observations)
  df_points <- kobs_result$binding_table[
    kobs_result$binding_table$time > 0 &
      !is.na(kobs_result$binding_table$binding),
  ]

  # Identify concentrations with no observed data (e.g. kobs=0 no-response)
  all_conc_chr <- unique(as.character(kobs_result$binding_table$concentration))
  obs_conc_chr <- unique(as.character(df_points$concentration))
  missing_conc <- setdiff(all_conc_chr, obs_conc_chr)

  # Sort df_points so legend order follows descending concentration
  all_conc_sorted <- sort(as.numeric(all_conc_chr), decreasing = TRUE)
  df_points$concentration <- factor(
    as.character(df_points$concentration),
    levels = as.character(all_conc_sorted)
  )
  df_points <- df_points[order(df_points$concentration), ]

  # Symbols fixed per concentration (see concentration_symbol_map())
  symbol_map <- resolve_symbol_map(symbol_map, all_conc_chr)

  font_color <- if (theme == "light") "black" else "white"
  grid_color <- if (theme == "light") {
    "rgba(0,0,0,0.1)"
  } else {
    "rgba(255,255,255,0.2)"
  }
  zeroline_color <- if (theme == "light") {
    "rgba(0,0,0,0.5)"
  } else {
    "rgba(255,255,255,0.5)"
  }

  has_replicates <- "binding_sd" %in%
    names(df_points) &&
    !all(is.na(df_points$binding_sd))

  df_points$sd_label <- ifelse(
    is.na(df_points$binding_sd),
    "n.a.",
    sprintf("%.2f", df_points$binding_sd)
  )

  time_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]])

  curve_hover <- paste(
    "<b>%{text}</b><br>",
    paste("Time: %{x}", time_unit, "<br>"),
    "Binding [%]: %{y:.2f}<br>",
    paste0("k<sub>obs</sub>: %{customdata:.3~g} ", time_unit, "⁻¹"),
    "<extra></extra>"
  )

  # Curves: the global fit where it covers a concentration, otherwise the
  # concentration's own fit (excluded, no response)
  global <- if (!is.null(kinact_ki_result)) {
    global_binding_curves(kinact_ki_result, kobs_result$binding_table)
  }
  if (!is.null(global) && !is.null(filter_conc)) {
    global <- global[global$concentration == filter_conc, , drop = FALSE]
  }
  if (!is.null(global) && !nrow(global)) {
    global <- NULL
  }
  in_global <- if (is.null(global)) {
    character(0)
  } else {
    unique(as.character(global$concentration))
  }
  single <- kobs_result$binding_table
  # The untreated control is not fitted and gets no curve; a flat line at 0 %
  # would only look like a fit, its samples show any binding themselves
  is_control <- suppressWarnings(
    as.numeric(as.character(single$concentration))
  ) %in%
    0
  own <- single[
    !as.character(single$concentration) %in% in_global & !is_control,
  ]
  own$label <- rep(
    if (is.null(global)) "Fit" else "Fitted alone (not in the global fit)",
    nrow(own)
  )

  binding_plot <- plotly::plot_ly()
  if (!is.null(global)) {
    global$label <- "Global fit"
    binding_plot <- plotly::add_lines(
      binding_plot,
      data = global,
      x = ~time,
      y = ~predicted_binding,
      color = ~concentration,
      legendgroup = ~concentration,
      colors = colors,
      symbols = symbol_map,
      line = list(width = 2),
      text = ~label,
      customdata = ~kobs,
      hovertemplate = curve_hover,
      showlegend = FALSE
    )
  }
  if (nrow(own)) {
    binding_plot <- plotly::add_lines(
      binding_plot,
      data = own,
      x = ~time,
      y = ~predicted_binding,
      color = ~concentration,
      legendgroup = ~concentration,
      colors = colors,
      symbols = symbol_map,
      line = list(width = 2, dash = if (is.null(global)) "solid" else "dot"),
      text = ~label,
      customdata = ~kobs,
      hovertemplate = curve_hover,
      showlegend = FALSE
    )
  }
  # Each concentration fitted on its own, for comparison with the global fit
  if (isTRUE(show_single) && !is.null(global)) {
    alone <- single[as.character(single$concentration) %in% in_global, ]
    alone$label <- "Fitted alone (for comparison)"
    binding_plot <- plotly::add_lines(
      binding_plot,
      data = alone,
      x = ~time,
      y = ~predicted_binding,
      color = ~concentration,
      legendgroup = ~concentration,
      colors = colors,
      symbols = symbol_map,
      line = list(width = 1.2, dash = "dash"),
      text = ~label,
      customdata = ~kobs,
      hovertemplate = curve_hover,
      showlegend = FALSE
    )
  }

  if (show_means) {
    binding_plot <- binding_plot |>
      # Mean ± SD per time point
      plotly::add_markers(
        data = dplyr::filter(df_points, !is.na(kobs)),
        x = ~time,
        y = ~binding,
        color = ~concentration,
        legendgroup = ~concentration,
        # Legend label as shown on screen, in the order of the levels
        name = ~ factor(
          conc_display(concentration),
          levels = unique(conc_display(
            if (is.factor(concentration)) levels(concentration) else concentration
          ))
        ),
        colors = colors,
        symbol = ~concentration,
        marker = list(
          size = 12,
          opacity = 0.8,
          line = list(width = 1, color = font_color)
        ),
        legendgroup = ~concentration,
        error_y = if (has_replicates) {
          list(
            type = "data",
            array = ~binding_sd,
            visible = TRUE,
            thickness = 1.5,
            width = 4
          )
        } else {
          list(visible = FALSE)
        },
        text = ~ paste0("n = ", n, " · SD ", sd_label),
        hovertemplate = ~ paste(
          "<b>Mean ± SD</b> (%{text}) · display only, the fit uses every sample<br>",
          paste(
            "Time: %{x}",
            gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]]),
            "<br>"
          ),
          "Binding [%]: %{y:.2f}",
          "<extra></extra>"
        ),
        showlegend = ifelse(is.null(filter_conc), TRUE, FALSE)
      )
  }

  # Individual samples: these are the points the curves were fitted to.
  if (!is.null(sample_points) && nrow(sample_points) > 0) {
    sample_points$concentration <- factor(
      as.character(sample_points$concentration),
      levels = as.character(all_conc_sorted)
    )
    sample_points <- sample_points[!is.na(sample_points$concentration), ]
    sample_points <- sample_points[order(sample_points$concentration), ]
    ring_colors <- unname(colors[as.character(sample_points$concentration)])
    ring_colors[is.na(ring_colors)] <- font_color
    sample_hover <- paste0(
      "<b>Sample</b><br>%{text}<br>",
      "Time: %{x} ",
      time_unit,
      "<br>",
      "Binding [%]: %{y:.2f}",
      "<extra></extra>"
    )
  }

  # Key to the replicate series fills, added with the other keys at the end
  series_key <- NULL
  if (!is.null(sample_points) && nrow(sample_points) > 0 && !show_means) {
    # Samples alone, as the global fit sees them: colour and shape give the
    # concentration, the fill the replicate series (as in Global Fit
    # Residuals). The first series of a concentration carries its legend
    # entry in place of the means.
    series <- if ("series" %in% names(sample_points)) {
      as.character(sample_points$series)
    } else {
      rep(NA_character_, nrow(sample_points))
    }
    series[is.na(series) | series == ""] <- "–"
    sample_points$series_label <- series
    variants <- series_fill_variants(series)
    multi_series <- length(variants) > 1

    for (conc_name in levels(droplevels(sample_points$concentration))) {
      conc_color <- unname(colors[conc_name])
      if (is.na(conc_color)) {
        conc_color <- font_color
      }
      first <- TRUE
      for (s in names(variants)) {
        sub <- sample_points[
          as.character(sample_points$concentration) == conc_name &
            sample_points$series_label == s,
          ,
          drop = FALSE
        ]
        if (!nrow(sub)) {
          next
        }
        open <- grepl("open", variants[[s]])
        binding_plot <- plotly::add_markers(
          binding_plot,
          x = sub$time,
          y = sub$binding,
          name = conc_display(conc_name),
          legendgroup = conc_name,
          showlegend = first && is.null(filter_conc),
          marker = list(
            size = 10,
            opacity = 1,
            color = conc_color,
            symbol = paste0(symbol_map[[conc_name]], variants[[s]]),
            line = if (open) {
              list(width = 2)
            } else {
              list(width = 1.5, color = font_color)
            }
          ),
          text = paste0(
            sub$Sample,
            if (multi_series) paste0("<br>Series: ", s) else ""
          ),
          hovertemplate = sample_hover,
          inherit = FALSE
        )
        first <- FALSE
      }
    }
    if (multi_series) {
      series_key <- stats::setNames(paste0("circle", variants), names(variants))
    }
  } else if (!is.null(sample_points) && nrow(sample_points) > 0) {
    # Samples on top of the means: solid in the text colour of the theme
    # (white on dark, black on light) with a ring in the concentration colour,
    # so they read against the coloured means in both export themes.
    binding_plot <- binding_plot |>
      plotly::add_markers(
        data = sample_points,
        x = ~time,
        y = ~binding,
        legendgroup = ~concentration,
        marker = list(
          size = 7,
          opacity = 1,
          color = font_color,
          symbol = unname(symbol_map[as.character(
            sample_points$concentration
          )]),
          line = list(width = 1.5, color = ring_colors)
        ),
        text = ~Sample,
        hovertemplate = paste0(
          "<b>Sample</b><br>%{text}<br>",
          "Time: %{x} ",
          time_unit,
          "<br>",
          "Binding [%]: %{y:.2f}",
          "<extra></extra>"
        ),
        showlegend = FALSE,
        inherit = FALSE
      )
  }

  # Concentrations that were measured but could not be fitted: their means are
  # drawn in a neutral open marker with no curve behind them, so real data
  # never disappears from the plot without trace. The hover carries the reason.
  unfitted <- if ("skip_reason" %in% names(df_points)) {
    df_points[!is.na(df_points$skip_reason), ]
  } else {
    df_points[0, ]
  }
  if (nrow(unfitted) > 0) {
    binding_plot <- binding_plot |>
      plotly::add_markers(
        data = unfitted,
        x = ~time,
        y = ~binding,
        name = ~ paste0(conc_display(concentration), " (not fitted)"),
        legendgroup = ~concentration,
        marker = list(
          size = 11,
          color = "rgba(0,0,0,0)",
          symbol = unname(symbol_map[as.character(unfitted$concentration)]),
          line = list(width = 2, color = font_color)
        ),
        text = ~skip_reason,
        hovertemplate = paste0(
          "<b>Measured, not fitted</b><br>",
          "Time: %{x} ",
          time_unit,
          "<br>",
          "Binding [%]: %{y:.2f}<br>",
          "%{text}",
          "<extra></extra>"
        ),
        # In Mean ± SD mode this trace is the concentration's only legend
        # entry, because the coloured mean markers exclude it. In Samples mode
        # the sample trace already carries one, so a second would duplicate it.
        showlegend = is.null(filter_conc) && show_means,
        inherit = FALSE
      )
  }

  # Add explicit legend-only entries for no-response concentrations (no observed
  # points). In Samples mode a concentration whose samples are drawn (the
  # untreated control at t = 0) already has its entry.
  if (!show_means && !is.null(sample_points)) {
    missing_conc <- setdiff(
      missing_conc,
      unique(as.character(sample_points$concentration))
    )
  }
  if (is.null(filter_conc) && length(missing_conc) > 0) {
    for (conc_name in as.character(sort(
      as.numeric(missing_conc),
      decreasing = TRUE
    ))) {
      binding_plot <- binding_plot |>
        plotly::add_markers(
          x = 0,
          y = 0,
          name = conc_display(conc_name),
          legendgroup = legend_key_group(conc_name),
          marker = list(
            size = 12,
            color = unname(colors[conc_name]),
            symbol = unname(symbol_map[conc_name]),
            opacity = 0,
            line = list(width = 0)
          ),
          showlegend = TRUE,
          hoverinfo = "skip",
          inherit = FALSE
        )
    }
  }

  # The style keys go last: the legend lists groups in the order they are
  # added, and every concentration belongs under the legend title above them
  if (!is.null(series_key)) {
    binding_plot <- add_series_legend(binding_plot, series_key, font_color)
  }
  # Key to the curve styles, once there is more than the one fit
  if (!is.null(global)) {
    fit_styles <- c("Global fit" = "solid")
    if (isTRUE(show_single)) {
      fit_styles <- c(fit_styles, "Fitted alone" = "dash")
    }
    if (nrow(own)) {
      fit_styles <- c(fit_styles, "Not in the global fit" = "dot")
    }
    binding_plot <- add_fit_legend(binding_plot, fit_styles, font_color)
  }

  binding_plot <- binding_plot |>
    plotly::layout(
      hovermode = "closest",
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(size = 14, color = font_color),
      legend = list(
        # One concentration (Concentrations tab) has no concentration entries,
        # so no title over them either
        title = if (is.null(filter_conc)) {
          list(
            text = paste0(
              "Concentration [",
              gsub(".*\\[(.+)\\].*", "\\1", units[["Concentration"]]),
              "]  "
            ),
            font = list(color = font_color)
          )
        },
        bgcolor = "rgba(0,0,0,0)",
        bordercolor = "rgba(0,0,0,0)",
        font = list(size = 12, color = font_color),
        # Each concentration is a group of its own
        tracegroupgap = 4
      ),
      xaxis = c(
        list(
          title = paste0(
            "Time [",
            gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]]),
            "]"
          ),
          color = font_color,
          showgrid = TRUE,
          gridcolor = grid_color,
          zerolinecolor = zeroline_color
        ),
        sci_axis_ticks
      ),
      yaxis = list(
        title = "Binding [%]",
        color = font_color,
        showgrid = TRUE,
        gridcolor = grid_color,
        zerolinecolor = zeroline_color
      )
    )

  # Return plot
  return(binding_plot)
}

# k_obs of the selected model (linear or hyperbolic) of a kinact/KI result at
# `conc`, with the reported kinact/KI
#' @export
kobs_model_at <- function(kinact_ki_result, conc) {
  ratio <- kinact_ki_result$Ratio[["Estimate"]]
  if (identical(kinact_ki_result$Model, "hyperbolic")) {
    ratio * conc / (1 + conc / kinact_ki_result$Fit$KI_hyperbolic)
  } else {
    ratio * conc
  }
}

# Function to generate and display kobs plot
#
# `proteoforms` optionally overlays the per-proteoform k_obs and fits on the
# pooled ones: entries as in proteoform_kobs_plot(), without the pooled entry,
# coloured by `proteoform_palette`.
#' @export
make_kobs_plot <- function(
  kinact_ki_result,
  colors,
  units,
  theme = "light",
  show_extrapolation = FALSE,
  show_constants = FALSE,
  show_two_step = FALSE,
  symbol_map = NULL,
  proteoforms = NULL,
  proteoform_palette = NULL,
  kobs_table = NULL,
  log_conc = FALSE
) {
  # Without a kinact/KI fit the k_obs values of `kobs_table` are drawn alone
  fit_failed <- is.null(kinact_ki_result)
  if (fit_failed) {
    if (is.null(kobs_table) || !nrow(kobs_table)) {
      return(NULL)
    }
    kinact_ki_result <- list(
      Kobs_Data = data.frame(
        conc = as.numeric(rownames(kobs_table)),
        predicted_kobs = NA_real_,
        kobs = kobs_table$kobs,
        kobs_se = kobs_table$kobs_se
      )
    )
  }

  # Get predicted/modeled kobs
  df <- kinact_ki_result$Kobs_Data[
    !is.na(kinact_ki_result$Kobs_Data$predicted_kobs),
  ]

  # Get observed kobs data points (include kobs=0 for no-response; exclude dummy anchor at conc=0)
  df_points <- kinact_ki_result$Kobs_Data[
    !is.na(kinact_ki_result$Kobs_Data$kobs) &
      kinact_ki_result$Kobs_Data$conc > 0,
  ]
  ordered_levels <- sort(
    unique(as.numeric(as.character(df_points$conc))),
    decreasing = TRUE
  )
  df_points$conc <- factor(
    as.character(df_points$conc),
    levels = as.character(ordered_levels)
  )
  # Sort so legend order matches factor level order (first appearance drives plotly legend)
  df_points <- df_points[order(df_points$conc), ]
  df_points$kobs_se_label <- ifelse(
    is.na(df_points$kobs_se),
    "N/A",
    formatC(df_points$kobs_se, digits = 3, format = "g")
  )

  # Set symbols to corresponding concentration (descending, matching binding curve)
  ordered_conc <- as.character(ordered_levels)

  symbol_map <- resolve_symbol_map(symbol_map, ordered_conc)

  font_color <- if (theme == "light") "black" else "white"
  grid_color <- if (theme == "light") {
    "rgba(0,0,0,0.1)"
  } else {
    "rgba(255,255,255,0.2)"
  }
  zeroline_color <- if (theme == "light") {
    "rgba(0,0,0,0.5)"
  } else {
    "rgba(255,255,255,0.5)"
  }

  conc_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Concentration"]])
  time_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]])

  # Log concentration axis: the origin is not on it, so lines start at the
  # left edge, a bit below the lowest concentration. On a log axis plotly
  # takes annotation positions as log10 but shape positions as data values:
  # lx() places annotations, sx() shapes, on either axis.
  log_conc <- isTRUE(log_conc) && nrow(df_points) > 0
  conc_measured <- sort(unique(as.numeric(as.character(df_points$conc))))
  x_left <- if (log_conc) min(conc_measured) / 1.6 else 0
  sx <- function(x) if (log_conc) pmax(x, x_left) else x
  lx <- function(x) if (log_conc) log10(sx(x)) else x

  # Line styles, one per kind of line so none is mistaken for another: the
  # global fit solid, continued dashed beyond the measured range; the two-step
  # fit dash-dot; the guides to the constants thin, faded and dotted. The
  # proteoform fits are coloured.
  extrap_line <- list(width = 1.5, color = font_color, dash = "dash")

  # Legend in two titled groups (plus the proteoforms' own): the fits and the
  # concentrations of the points. The title goes on the group's first row.
  fit_group <- "kobs_fits"
  conc_group <- "kobs_concentrations"
  group_title <- function(text) {
    list(text = text, font = list(color = font_color))
  }

  two_step <- kinact_ki_result$Two_Step
  draw_two_step <- isTRUE(show_two_step) && !fit_failed &&
    !is.null(two_step) && nrow(df_points) > 0

  # Generate plot
  kobs_plot <- plotly::plot_ly()
  if (nrow(df)) {
    # kobs curve of the global fit (linear or hyperbolic model)
    kobs_plot <- plotly::add_lines(
      kobs_plot,
      data = df,
      x = ~conc,
      y = ~predicted_kobs,
      colors = colors,
      symbols = symbol_map,
      line = list(width = 2.5, color = font_color),
      name = "Global fit",
      legendgroup = fit_group,
      legendgrouptitle = group_title("Fit"),
      hovertemplate = paste(
        paste0("<b>Global fit (", kinact_ki_result$Model, ")</b><br>"),
        paste0(
          "Concentration: %{x} ",
          gsub(".*\\[(.+)\\].*", "\\1", units[["Concentration"]]),
          "<br>"
        ),
        paste0(
          "k<sub>obs</sub>: %{y:.3~g} ",
          gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]]),
          "⁻¹"
        ),
        "<extra></extra>"
      ),
      showlegend = TRUE
    )
  }

  # Collected here and set in the single layout() call at the end, so the
  # fit-failed note and the extrapolation shading cannot overwrite each other
  shapes <- list()
  annotations <- list()
  if (fit_failed) {
    annotations <- c(
      annotations,
      list(list(
        text = "k<sub>inact</sub>/K<sub>I</sub> fit failed",
        xref = "paper",
        yref = "paper",
        x = 0,
        y = 1,
        xanchor = "left",
        yanchor = "bottom",
        showarrow = FALSE,
        font = list(color = font_color, size = 13)
      ))
    )
  }

  for (conc_name in ordered_conc) {
    sub <- df_points[as.character(df_points$conc) == conc_name, , drop = FALSE]
    kobs_plot <- plotly::add_markers(
      kobs_plot,
      data = sub,
      x = ~ as.numeric(as.character(conc)),
      y = ~kobs,
      name = conc_display(conc_name),
      legendgroup = conc_group,
      legendgrouptitle = if (identical(conc_name, ordered_conc[1])) {
        group_title(paste0("Concentration [", conc_unit, "]"))
      },
      marker = list(
        size = 10,
        opacity = 0.85,
        color = unname(colors[conc_name]),
        symbol = unname(symbol_map[conc_name]),
        line = list(width = 1, color = font_color)
      ),
      customdata = ~kobs_se_label,
      error_y = list(
        type = "data",
        array = ~kobs_se,
        visible = TRUE,
        thickness = 1.2,
        width = 3,
        color = font_color
      ),
      hovertemplate = paste0(
        "<b>Fitted alone</b> (for comparison, not used by the fit)<br>",
        "Concentration: ",
        conc_display(conc_name),
        " ",
        conc_unit,
        "<br>",
        "k<sub>obs</sub>: %{y:.3~g} ± %{customdata} ",
        time_unit,
        "⁻¹",
        "<extra></extra>"
      ),
      showlegend = TRUE,
      inherit = FALSE
    )
  }

  # Classic two-step fit through the k_obs points, for comparison only. Drawn
  # only when switched on in the settings, so the global fit stays the curve
  # the plot shows.
  if (draw_two_step) {
    conc_top <- max(as.numeric(as.character(df_points$conc)), na.rm = TRUE)
    grid_classic <- if (log_conc) {
      exp(seq(log(x_left), log(conc_top), length.out = 200))
    } else {
      seq(0, conc_top, length.out = 200)
    }
    kobs_plot <- plotly::add_lines(
      kobs_plot,
      x = grid_classic,
      y = two_step$kinact * grid_classic / (two_step$KI + grid_classic),
      name = "Two-step (classic)",
      legendgroup = fit_group,
      legendgrouptitle = if (!nrow(df)) group_title("Fit"),
      line = list(width = 1.5, color = font_color, dash = "dashdot"),
      hovertemplate = paste0(
        "<b>Two-step (classic), for comparison</b><br>",
        "Unweighted hyperbola through the k<sub>obs</sub> points<br>",
        "Concentration: %{x:.3~g} ",
        conc_unit,
        "<br>k<sub>obs</sub>: %{y:.3~g} ",
        time_unit,
        "⁻¹<extra></extra>"
      ),
      showlegend = TRUE,
      inherit = FALSE
    )
  }

  # Optional view past the measured range: the selected model continued as a
  # dashed line and the measured range shaded. The proteoform fits are
  # continued to the same end.
  extrapolate <- isTRUE(show_extrapolation) && nrow(df) > 0
  if (extrapolate) {
    max_conc <- max(df$conc, na.rm = TRUE)
    ki <- kinact_ki_result$Fit$KI_hyperbolic
    extrap_max <- 5 * max_conc
    if (kinact_ki_result$Model == "hyperbolic" && is.finite(ki)) {
      extrap_max <- max(extrap_max, 3 * ki)
    }
  }

  if (length(proteoforms)) {
    kobs_plot <- add_proteoform_kobs_traces(
      kobs_plot,
      proteoforms,
      colors = proteoform_palette,
      font_color = font_color,
      conc_unit = conc_unit,
      time_unit = time_unit,
      group_title = "Proteoforms",
      subtle = names(proteoforms),
      extrapolate_to = if (extrapolate) extrap_max
    )
  }

  if (extrapolate) {
    grid_out <- if (log_conc) {
      exp(seq(log(max_conc), log(extrap_max), length.out = 200))
    } else {
      seq(max_conc, extrap_max, length.out = 200)
    }
    kobs_plot <- kobs_plot |>
      plotly::add_lines(
        x = grid_out,
        y = kobs_model_at(kinact_ki_result, grid_out),
        line = extrap_line,
        hovertemplate = paste0(
          "<b>Global fit (",
          kinact_ki_result$Model,
          "), extrapolated</b><br>Concentration: %{x:.3~g} ",
          conc_unit,
          "<br>k<sub>obs</sub>: %{y:.3~g} ",
          time_unit,
          "⁻¹<extra></extra>"
        ),
        showlegend = FALSE,
        inherit = FALSE
      )

    shapes <- c(
      shapes,
      list(list(
        type = "rect",
        xref = "x",
        yref = "paper",
        x0 = sx(0),
        x1 = sx(max_conc),
        y0 = 0,
        y1 = 1,
        fillcolor = if (theme == "light") {
          "rgba(0,0,0,0.07)"
        } else {
          "rgba(255,255,255,0.09)"
        },
        line = list(width = 0),
        layer = "below"
      ))
    )
    annotations <- c(
      annotations,
      list(list(
        x = lx(max_conc),
        y = 1,
        xref = "x",
        yref = "paper",
        text = "measured",
        showarrow = FALSE,
        xanchor = "right",
        yanchor = "top",
        font = list(size = 12, color = font_color)
      ))
    )
  }

  x_end <- NULL
  # Optional guide to the constants: kinact as the level the curve approaches,
  # KI where it reaches half of it, kinact/KI as its initial slope. Without
  # saturation only the slope is defined, and a note says so.
  if (isTRUE(show_constants) && !fit_failed && nrow(df)) {
    ratio <- kinact_ki_result$Ratio[["Estimate"]]
    saturated <- identical(kinact_ki_result$Status, "saturated")
    measured_max <- max(as.numeric(as.character(df_points$conc)), na.rm = TRUE)
    kinact <- if (saturated) kinact_ki_result$Params["kinact", 1] else NA_real_
    ki <- if (saturated) kinact_ki_result$Params["KI", 1] else NA_real_
    x_end <- if (extrapolate) {
      extrap_max
    } else if (saturated) {
      max(measured_max, 1.25 * ki)
    } else {
      measured_max
    }
    # Reference lines, set apart from the curves by being thin and faded; the
    # labels tell them apart
    guide <- list(color = font_color, width = 1, dash = "dot")
    guide_opacity <- 0.7

    # The model beyond the measured range, dashed, when KI lies beyond it
    if (saturated && !extrapolate && x_end > measured_max) {
      grid_beyond <- if (log_conc) {
        exp(seq(log(measured_max), log(x_end), length.out = 100))
      } else {
        seq(measured_max, x_end, length.out = 100)
      }
      kobs_plot <- plotly::add_lines(
        kobs_plot,
        x = grid_beyond,
        y = kobs_model_at(kinact_ki_result, grid_beyond),
        line = extrap_line,
        hoverinfo = "skip",
        showlegend = FALSE,
        inherit = FALSE
      )
    }

    # Initial slope: kobs = (kinact/KI) * [I] from the origin. It meets the
    # kinact level exactly at [I] = KI, which the drawing shows.
    # A linear fit is that slope itself, and the guide on top of it (and on
    # its dashed extrapolation) would only blur the line.
    # On the log axis the straight slope bends, so it is drawn as a line.
    if (!identical(kinact_ki_result$Model, "linear")) {
      x_slope <- if (saturated) ki else x_end
      if (log_conc) {
        grid_slope <- exp(seq(log(x_left), log(x_slope), length.out = 100))
        kobs_plot <- plotly::add_lines(
          kobs_plot,
          x = grid_slope,
          y = ratio * grid_slope,
          line = guide,
          opacity = guide_opacity,
          hoverinfo = "skip",
          showlegend = FALSE,
          inherit = FALSE
        )
      } else {
        shapes <- c(shapes, list(list(
          type = "line", xref = "x", yref = "y",
          x0 = 0, y0 = 0, x1 = x_slope, y1 = ratio * x_slope,
          line = guide, opacity = guide_opacity
        )))
      }
    }
    slope_text <- paste0(
      "initial slope k<sub>inact</sub>/K<sub>I</sub> = ", fmt_sci_html(ratio), " ",
      conc_unit, "⁻¹ ", time_unit, "⁻¹"
    )

    if (saturated) {
      # Labelled below the kinact line at the left, where the plot is empty
      annotations <- c(annotations, list(list(
        x = lx(0), y = kinact, xref = "x", yref = "y",
        text = slope_text,
        showarrow = FALSE, xanchor = "left", yanchor = "top", xshift = 4,
        font = list(size = 12, color = font_color)
      )))
      shapes <- c(
        shapes,
        list(
          # kinact: the level k_obs approaches at saturation
          list(
            type = "line", xref = "x", yref = "y",
            x0 = sx(0), x1 = sx(x_end), y0 = kinact, y1 = kinact,
            line = guide, opacity = guide_opacity
          ),
          # KI: the concentration at half of kinact
          list(
            type = "line", xref = "x", yref = "y",
            x0 = sx(ki), x1 = sx(ki), y0 = 0, y1 = kinact / 2,
            line = guide, opacity = guide_opacity
          ),
          list(
            type = "line", xref = "x", yref = "y",
            x0 = sx(0), x1 = sx(ki), y0 = kinact / 2, y1 = kinact / 2,
            line = guide, opacity = guide_opacity
          )
        )
      )
      annotations <- c(
        annotations,
        list(
          list(
            x = lx(x_end), y = kinact, xref = "x", yref = "y",
            text = paste0("k<sub>inact</sub> = ", fmt_sci_html(kinact), " ", time_unit, "⁻¹"),
            showarrow = FALSE, xanchor = "right", yanchor = "bottom",
                        font = list(size = 12, color = font_color)
          ),
          list(
            x = lx(ki), y = 0, xref = "x", yref = "y",
            text = paste0("K<sub>I</sub> = ", fmt_sci_html(ki), " ", conc_unit),
            showarrow = FALSE, xanchor = "left", yanchor = "bottom",
            xshift = 4, font = list(size = 12, color = font_color)
          ),
          list(
            x = lx(0), y = kinact / 2, xref = "x", yref = "y",
            text = "½ k<sub>inact</sub>",
            showarrow = FALSE, xanchor = "left", yanchor = "bottom",
            xshift = 4, font = list(size = 11, color = font_color)
          )
        )
      )
      # The half-maximum point
      kobs_plot <- plotly::add_markers(
        kobs_plot,
        x = ki,
        y = kinact / 2,
        marker = list(
          size = 9,
          symbol = "circle-open",
          color = font_color,
          line = list(width = 2, color = font_color)
        ),
        hovertemplate = paste0(
          "K<sub>I</sub>: %{x:.3~g} ", conc_unit,
          "<br>½ k<sub>inact</sub>: %{y:.3~g} ", time_unit, "⁻¹<extra></extra>"
        ),
        showlegend = FALSE,
        inherit = FALSE
      )
      # Invisible point keeping kinact and its label inside the axis range
      kobs_plot <- plotly::add_markers(
        kobs_plot,
        x = x_end,
        y = 1.08 * kinact,
        marker = list(size = 1, opacity = 0),
        hoverinfo = "skip",
        showlegend = FALSE,
        inherit = FALSE
      )
    } else {
      # Slope and note in the top left corner, which a curve without
      # saturation leaves empty (its points rise to the right). Two labels
      # with fixed gaps, below the "measured" label of the shading, which
      # also sits at the top; the note set apart in italics.
      top <- if (extrapolate) -26 else -2
      corner_label <- function(text, yshift, size) {
        list(
          text = text,
          xref = "paper", yref = "paper", x = 0, y = 1,
          xanchor = "left", yanchor = "top", align = "left",
          xshift = 6, yshift = yshift,
          showarrow = FALSE,
          font = list(size = size, color = font_color)
        )
      }
      annotations <- c(annotations, list(
        corner_label(slope_text, top, 12),
        corner_label(
          paste0(
            "<i>k<sub>inact</sub> and K<sub>I</sub> not determinable: ",
            "the data define the initial slope only</i>"
          ),
          top - 24,
          11
        )
      ))
    }
  }

  # A failed fit without any usable kobs point leaves no trace
  kobs_plot <- ensure_trace(kobs_plot) |>
    plotly::layout(
      shapes = shapes,
      annotations = annotations,
      hovermode = "closest",
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(size = 14, color = font_color),
      legend = list(
        bgcolor = "rgba(0,0,0,0)",
        bordercolor = "rgba(0,0,0,0)",
        font = list(size = 12, color = font_color),
        # Hiding single traces breaks the curve/point pairing of this plot
        itemclick = FALSE,
        itemdoubleclick = FALSE
      ),
      xaxis = c(
        list(
          title = paste0(
            "Compound [",
            gsub(".*\\[(.+)\\].*", "\\1", units[["Concentration"]]),
            "]"
          ),
          color = font_color,
          showgrid = TRUE,
          gridcolor = grid_color,
          zerolinecolor = zeroline_color
        ),
        if (log_conc) {
          # The measured concentrations as ticks, labelled like the legend
          x_right <- max(conc_measured, if (extrapolate) extrap_max, x_end)
          list(
            type = "log",
            tickmode = "array",
            tickvals = conc_measured,
            ticktext = conc_display(conc_measured),
            range = log10(c(x_left, 1.15 * x_right))
          )
        } else {
          sci_axis_ticks
        }
      ),
      yaxis = c(
        list(
          title = paste0("k<sub>obs</sub> [", time_unit, "⁻¹]"),
          color = font_color,
          showgrid = TRUE,
          gridcolor = grid_color,
          zerolinecolor = zeroline_color
        ),
        sci_axis_ticks
      )
    )

  # Return plot
  return(kobs_plot)
}

## 3D axis titles (TRIAL) ----
#
# TRIAL, to be cut down to the variant chosen. plotly.js draws a 3D tick
# label at its font size squared over 12 but an axis title at its plain size
# (gl-axes3d builds tick glyphs at fontSize / 12, then scales them by the
# font size again; titles are built at 12), so the export, which enlarges
# both, left the titles far behind the ticks. The ways of naming the axes on
# trial, picked by the environment variable KIWIMS_AXIS_TITLES:
#   native  plotly's own titles; the export enlarges them to match (main.R)
#   annot   the titles as scene annotations beside the axes
#   units   no titles; the unit on the last tick label of each axis
#   key     no titles; a key naming each axis with its range, bottom right
scene_title_mode <- function() {
  mode <- tolower(Sys.getenv("KIWIMS_AXIS_TITLES", "native"))
  if (mode %in% c("native", "annot", "units", "key")) mode else "native"
}

# Tick label of a value, 21000 as 21k on the axes that read in thousands
tick_label <- function(v, thousands = FALSE) {
  if (thousands) {
    ifelse(
      abs(v) >= 1000,
      paste0(format(v / 1000, trim = TRUE, drop0trailing = TRUE), "k"),
      format(v, trim = TRUE, drop0trailing = TRUE)
    )
  } else {
    vapply(v, function(x) format(signif(x, 6), trim = TRUE, drop0trailing = TRUE), "")
  }
}

# scene_axis_titles(): Names the axes of a 3D scene by the trial's mode ----
# `spec` per axis ("xaxis", "yaxis", "zaxis"): title, unit, lim (the axis's
# data range, c(lo, hi)), log (TRUE on a log axis), at (where the title sits,
# as fractions of the three axis ranges, may lie outside 0..1), angle (text
# angle of that title), tickvals/ticktext (the axis's ticks when it sets them
# itself), thousands (ticks read 21k). Returns the scene and the paper
# annotations to add to the layout.
#' @export
scene_axis_titles <- function(scene, spec, font_color, mode = scene_title_mode()) {
  annotations <- list()
  if (mode == "native") {
    return(list(scene = scene, annotations = annotations))
  }
  # A fraction of the ranges as a point of the scene. It has to lie inside
  # the cube: plotly hides a 3D annotation outside a fixed range and widens
  # an automatic one to take it in, so a title is pinned to its axis's edge
  # and moved off it in pixels (shift). A log axis takes the log10 value.
  at_point <- function(f) {
    axes <- c("xaxis", "yaxis", "zaxis")
    stats::setNames(
      lapply(seq_along(axes), function(i) {
        s <- spec[[axes[i]]] %||% scene_axis_lim(scene[[axes[i]]])
        lim <- s$lim
        if (isTRUE(s$log)) {
          log10(lim[1]) + f[i] * diff(log10(lim))
        } else {
          lim[1] + f[i] * diff(lim)
        }
      }),
      c("x", "y", "z")
    )
  }
  key_rows <- character(0)
  for (ax in names(spec)) {
    s <- spec[[ax]]
    if (is.null(s$title) || !nzchar(s$title)) {
      next
    }
    scene[[ax]]$title <- list(text = "", font = list(size = 14, color = font_color))
    scene[[ax]]$titlefont <- NULL
    if (mode == "annot") {
      scene$annotations <- c(
        scene$annotations,
        list(c(
          at_point(s$at),
          list(
            text = s$title,
            showarrow = FALSE,
            xshift = s$shift[1] %||% 0,
            yshift = s$shift[2] %||% 0,
            textangle = s$angle %||% 0,
            font = list(size = 14, color = font_color),
            name = "kiwims-axis-title"
          )
        ))
      )
    } else if (mode == "units") {
      vals <- s$tickvals
      text <- s$ticktext
      if (is.null(vals)) {
        vals <- pretty(s$lim, n = s$n %||% 4)
        vals <- vals[vals >= s$lim[1] - 1e-9 & vals <= s$lim[2] + 1e-9]
      }
      if (is.null(text)) {
        text <- tick_label(vals, isTRUE(s$thousands))
      }
      last <- which.max(vals)
      text[last] <- paste(text[last], s$unit)
      scene[[ax]]$tickmode <- "array"
      scene[[ax]]$tickvals <- vals
      scene[[ax]]$ticktext <- text
    } else if (mode == "key") {
      ends <- s$key_range %||% s$lim
      key_rows <- c(
        key_rows,
        paste0(
          s$title,
          ":  ",
          paste(
            if (is.character(ends)) ends else tick_label(signif(ends, 3), isTRUE(s$thousands)),
            collapse = " – "
          )
        )
      )
    }
  }
  if (length(key_rows)) {
    annotations <- list(list(
      text = paste(key_rows, collapse = "<br>"),
      x = 1,
      y = 0,
      xref = "paper",
      yref = "paper",
      xanchor = "right",
      yanchor = "bottom",
      align = "left",
      showarrow = FALSE,
      font = list(size = 11, color = font_color),
      name = "kiwims-axis-key"
    ))
  }
  list(scene = scene, annotations = annotations)
}

scene_axis_lim <- function(axis) {
  list(lim = axis$range %||% c(0, 1), log = identical(axis$type, "log"))
}

## Kinetics diagnostics plots ----
#
# Four views on how well the data support the global fit. All of them take
# the theme so exports stay readable on light and dark backgrounds.

# Binding surface: the global fit as one model over time and concentration ----
#
# Binding(t, [I]) = P([I]) * (1 - exp(-kobs([I]) * t)), with kobs([I]) of the
# fitted model, drawn as a surface; the curves at the measured concentrations
# (the Binding Curve) lie on it, the samples around it. Between measured
# concentrations the plateau is interpolated linearly (held constant beyond
# them), which is display only: the fit has plateaus at the measured
# concentrations alone. `log_conc` puts the concentration axis on a log scale
# and leaves out the untreated control.
#' @export
make_binding_surface_plot <- function(
  kinact_ki_result,
  kobs_result,
  colors,
  units,
  theme = "light",
  log_conc = FALSE
) {
  pl <- kinact_ki_result$Plateaus
  if (is.null(pl) || !nrow(pl) || is.null(kobs_result$binding_points)) {
    return(kinetics_message_plot("No global fit to show", theme))
  }
  pl <- pl[order(pl$conc), , drop = FALSE]
  pal <- kinetics_plot_colors(theme)
  conc_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Concentration"]])
  time_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]])

  pts <- kobs_result$binding_points
  pts$conc_num <- suppressWarnings(as.numeric(as.character(pts$concentration)))
  pts <- pts[!is.na(pts$binding) & !is.na(pts$conc_num), , drop = FALSE]
  if (isTRUE(log_conc)) {
    pts <- pts[pts$conc_num > 0, , drop = FALSE]
  }

  conc_grid <- if (isTRUE(log_conc)) {
    exp(seq(log(min(pl$conc)), log(max(pl$conc)), length.out = 60))
  } else {
    seq(0, max(pl$conc), length.out = 60)
  }
  time_grid <- seq(0, max(pts$time, na.rm = TRUE), length.out = 80)
  plateau_at <- stats::approx(pl$conc, pl$plateau, xout = conc_grid, rule = 2)$y
  kobs_at <- kobs_model_at(kinact_ki_result, conc_grid)
  z <- plateau_at * (1 - exp(-outer(kobs_at, time_grid)))

  # Neutral surface, so the concentration colours of curves and samples stand
  # out on it
  scale <- if (theme == "light") {
    list(c(0, "#e3e6eb"), c(1, "#3f4b63"))
  } else {
    list(c(0, "#3f4b63"), c(1, "#e3e6eb"))
  }

  p <- plotly::plot_ly() |>
    plotly::add_surface(
      x = time_grid,
      y = conc_grid,
      z = z,
      colorscale = scale,
      showscale = FALSE,
      opacity = 0.55,
      name = "Global fit",
      hovertemplate = paste0(
        "<b>Global fit</b><br>Time: %{x:.3~g} ",
        time_unit,
        "<br>Compound: %{y:.3~g} ",
        conc_unit,
        "<br>Binding: %{z:.1f} %<extra></extra>"
      )
    )

  # Label of a measured concentration as the plots key it (the points' level)
  key_of <- function(conc) {
    levels_chr <- unique(as.character(pts$concentration))
    num <- suppressWarnings(as.numeric(levels_chr))
    hit <- which(abs(num - conc) <= 1e-9 * max(abs(conc), 1e-300))
    if (length(hit)) levels_chr[hit[1]] else as.character(conc)
  }

  # The global curve of every fitted concentration, on the surface
  for (i in seq_len(nrow(pl))) {
    key <- key_of(pl$conc[i])
    curve <- pl$plateau[i] *
      (1 - exp(-kobs_model_at(kinact_ki_result, pl$conc[i]) * time_grid))
    p <- plotly::add_trace(
      p,
      type = "scatter3d",
      mode = "lines",
      x = time_grid,
      y = rep(pl$conc[i], length(time_grid)),
      z = curve,
      line = list(width = 6, color = unname(colors[key])),
      name = conc_display(key),
      legendgroup = key,
      showlegend = FALSE,
      hovertemplate = paste0(
        "<b>Global fit, ",
        conc_display(key),
        " ",
        conc_unit,
        "</b><br>Time: %{x:.3~g} ",
        time_unit,
        "<br>Binding: %{z:.1f} %<extra></extra>"
      )
    )
  }

  # The samples, highest concentration first in the legend; the symbol tells
  # the replicate series apart (filled / open circle, filled / open square)
  series <- if ("series" %in% names(pts)) as.character(pts$series) else NA
  series[is.na(series) | series == ""] <- "–"
  pts$series_label <- series
  symbols <- series_symbols_3d(series)
  multi_series <- length(symbols) > 1
  keys <- unique(as.character(pts$concentration[order(-pts$conc_num)]))
  for (key in keys) {
    first <- TRUE
    for (s in names(symbols)) {
      d <- pts[
        as.character(pts$concentration) == key & pts$series_label == s,
        ,
        drop = FALSE
      ]
      if (!nrow(d)) {
        next
      }
      p <- plotly::add_trace(
        p,
        type = "scatter3d",
        mode = "markers",
        x = d$time,
        y = d$conc_num,
        z = d$binding,
        marker = list(
          size = 3.5,
          color = unname(colors[key]),
          symbol = symbols[[s]],
          line = list(width = 0.5, color = pal$font)
        ),
        text = paste0(d$Sample, if (multi_series) paste0("<br>Series: ", s) else ""),
        name = conc_display(key),
        legendgroup = key,
        showlegend = first,
        hovertemplate = paste0(
          "<b>Sample</b><br>%{text}<br>Time: %{x:.3~g} ",
          time_unit,
          "<br>Binding: %{z:.1f} %<extra></extra>"
        )
      )
      first <- FALSE
    }
  }
  if (multi_series) {
    p <- add_series_legend(p, symbols, pal$font, scene = TRUE)
  }

  # Scene axes as the cubic spectrum sets them (multiple_spectra()): explicit
  # tick and title sizes, which the plot export reads to scale 3D labels on
  # their own, shallower ladder and to keep them clear of each other; no
  # backgrounds or spikes
  axis <- function(title, extra = list()) {
    c(
      list(
        title = list(text = title, font = list(size = 14, color = pal$font)),
        tickfont = list(size = 12, color = pal$font),
        color = pal$font,
        gridcolor = pal$grid,
        showgrid = TRUE,
        showline = FALSE,
        zerolinecolor = pal$zero,
        showspikes = FALSE,
        showbackground = FALSE
      ),
      extra
    )
  }

  # Time, compound and binding all start at 0, so their 0 labels would meet
  # at the corner the axes share and run into each other, whichever way the
  # scene is turned. Time and a linear compound axis start a little below 0,
  # which moves their 0 off that corner, and binding leaves out its 0 label.
  below_zero <- function(top) c(-0.04 * top, top)
  time_max <- max(time_grid)

  scene <- list(
        xaxis = axis(
          paste0("Time [", time_unit, "]"),
          list(range = below_zero(time_max))
        ),
        # On the log axis plotly's own ticks (digits between the decades)
        # crowd and overlap; tick the measured concentrations instead,
        # labelled like the legend
        yaxis = axis(
          paste0("Compound [", conc_unit, "]"),
          if (isTRUE(log_conc)) {
            ticks <- unique(pts[, c("conc_num", "concentration")])
            ticks <- ticks[order(ticks$conc_num), , drop = FALSE]
            list(
              type = "log",
              tickmode = "array",
              tickvals = ticks$conc_num,
              ticktext = conc_display(ticks$concentration)
            )
          } else {
            list(range = below_zero(max(conc_grid)))
          }
        ),
        zaxis = axis(
          "Binding [%]",
          list(
            range = c(0, 105),
            tickmode = "array",
            tickvals = seq(20, 100, by = 20)
          )
        ),
        aspectmode = "manual",
        aspectratio = list(x = 1.15, y = 1, z = 0.7),
        camera = list(eye = list(x = 2.24, y = -2.36, z = 1.21))
      )

  # TRIAL: how the axes are named (scene_axis_titles())
  conc_lim <- if (isTRUE(log_conc)) range(conc_grid) else below_zero(max(conc_grid))
  titled <- scene_axis_titles(
    scene,
    list(
      xaxis = list(
        title = paste0("Time [", time_unit, "]"),
        unit = time_unit,
        lim = c(0, time_max),
        at = c(0.5, 0, 0),
        shift = c(-50, -34)
      ),
      yaxis = list(
        title = paste0("Compound [", conc_unit, "]"),
        unit = conc_unit,
        lim = conc_lim,
        log = isTRUE(log_conc),
        tickvals = scene$yaxis$tickvals,
        ticktext = scene$yaxis$ticktext,
        key_range = range(pl$conc),
        at = c(1, 0.5, 0),
        shift = c(78, -46)
      ),
      zaxis = list(
        title = "Binding [%]",
        unit = "%",
        lim = c(0, 105),
        tickvals = seq(20, 100, by = 20),
        key_range = c(0, 100),
        at = c(0, 0, 0.5),
        shift = c(-62, 0),
        angle = -90
      )
    ),
    pal$font
  )
  scene <- titled$scene

  p |>
    plotly::layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(size = 14, color = pal$font),
      legend = list(
        title = list(
          text = paste0("Concentration [", conc_unit, "]  "),
          font = list(color = pal$font)
        ),
        bgcolor = "rgba(0,0,0,0)",
        bordercolor = "rgba(0,0,0,0)",
        font = list(size = 11, color = pal$font),
        itemsizing = "constant",
        tracegroupgap = 4
      ),
      scene = scene,
      annotations = titled$annotations
    )
}

kinetics_plot_colors <- function(theme) {
  light <- theme == "light"
  list(
    font = if (light) "black" else "white",
    grid = if (light) "rgba(0,0,0,0.1)" else "rgba(255,255,255,0.2)",
    zero = if (light) "rgba(0,0,0,0.5)" else "rgba(255,255,255,0.5)",
    shade = if (light) "rgba(0,0,0,0.07)" else "rgba(255,255,255,0.09)",
    muted = if (light) "rgba(0,0,0,0.45)" else "rgba(255,255,255,0.55)"
  )
}

kinetics_axis <- function(title, pal, extra = list()) {
  c(
    list(
      title = title,
      color = pal$font,
      showgrid = TRUE,
      gridcolor = pal$grid,
      zerolinecolor = pal$zero
    ),
    extra
  )
}

kinetics_layout <- function(p, pal, units, xaxis, yaxis, legend = TRUE, ...) {
  plotly::layout(
    p,
    hovermode = "closest",
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor = "rgba(0,0,0,0)",
    font = list(size = 14, color = pal$font),
    showlegend = legend,
    legend = list(
      title = list(
        text = paste0(
          "Concentration [",
          gsub(".*\\[(.+)\\].*", "\\1", units[["Concentration"]]),
          "]  "
        ),
        font = list(color = pal$font)
      ),
      bgcolor = "rgba(0,0,0,0)",
      bordercolor = "rgba(0,0,0,0)",
      font = list(size = 12, color = pal$font),
      # Each concentration is a group of its own
      tracegroupgap = 4
    ),
    xaxis = xaxis,
    yaxis = yaxis,
    ...
  )
}

# Horizontal legend above the plot area, so it never runs into the x axis title
kinetics_top_legend <- function(p, pal) {
  plotly::layout(
    p,
    legend = list(
      title = list(text = ""),
      orientation = "h",
      x = 0,
      xanchor = "left",
      y = 1.02,
      yanchor = "bottom",
      font = list(color = pal$font)
    )
  )
}

# plotly_build() warns "No trace type specified and no positional attributes
# specified" for a plot_ly() root that never got a trace, as in message-only
# placeholders or a trace loop over empty data. An empty, typed trace keeps
# such plots quiet without drawing anything.
#' @export
ensure_trace <- function(p) {
  attrs <- p$x$attrs
  if (length(attrs) > 1 || !is.null(attrs[[1]]$type)) {
    return(p)
  }
  plotly::add_trace(
    p,
    type = "scatter",
    mode = "markers",
    x = numeric(0),
    y = numeric(0),
    showlegend = FALSE,
    hoverinfo = "skip"
  )
}

# Empty plot carrying a message (e.g. when a diagnostic does not apply)
kinetics_message_plot <- function(message, theme = "light") {
  pal <- kinetics_plot_colors(theme)
  plotly::plot_ly() |>
    ensure_trace() |>
    plotly::layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE),
      annotations = list(list(
        text = message,
        showarrow = FALSE,
        xref = "paper",
        yref = "paper",
        x = 0.5,
        y = 0.5,
        font = list(size = 14, color = pal$font)
      ))
    )
}

# Residuals of the global fit against time, per concentration. Scatter around
# zero without a trend means the model describes the time courses; a run of
# same-signed residuals (e.g. early points all below zero) points at
# something the model does not capture.
#' @export
make_kinetics_residual_plot <- function(
  kinact_ki_result,
  colors,
  units,
  theme = "light",
  symbol_map = NULL,
  label_sd = TRUE
) {
  pts <- kinact_ki_result$Points
  if (is.null(pts) || nrow(pts) == 0) {
    return(kinetics_message_plot("No global fit available", theme))
  }
  pal <- kinetics_plot_colors(theme)
  time_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]])
  conc_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Concentration"]])

  levels_desc <- as.character(sort(unique(pts$conc), decreasing = TRUE))
  pts$concentration <- factor(as.character(pts$conc), levels = levels_desc)
  pts$series[is.na(pts$series) | pts$series == ""] <- "–"
  pts <- pts[order(pts$concentration, pts$series, pts$time), ]
  symbol_map <- resolve_symbol_map(symbol_map, levels_desc)
  spread <- 2 * stats::sd(pts$residual)
  time_max <- max(pts$time)

  # Replicate series share the concentration's colour and shape and differ in
  # fill: filled, open, dotted, open with dot. The thin line joins the points
  # of one series over time, so a replicate that drifts away shows as a run.
  series_levels <- sort_series(pts$series)
  variants <- c("", "-open", "-dot", "-open-dot")
  series_variant <- stats::setNames(
    variants[(seq_along(series_levels) - 1) %% length(variants) + 1],
    series_levels
  )
  multi_series <- length(series_levels) > 1

  pts$hover <- paste0(
    "<b>",
    pts$sample,
    "</b>",
    if (multi_series) paste0("<br>Series: ", pts$series) else "",
    "<br>Concentration: ",
    conc_display(pts$concentration),
    " ",
    conc_unit,
    "<br>Time: ",
    signif(pts$time, 4),
    " ",
    time_unit,
    "<br>Observed: ",
    sprintf("%.2f", pts$binding),
    " %",
    "<br>Fitted: ",
    sprintf("%.2f", pts$fitted),
    " %",
    "<br>Residual: ",
    sprintf("%+.2f", pts$residual),
    " %"
  )

  p <- plotly::plot_ly()
  for (conc_name in levels_desc) {
    conc_color <- unname(colors[conc_name])
    if (is.na(conc_color)) {
      conc_color <- pal$muted
    }
    first <- TRUE
    for (s in series_levels) {
      sub <- pts[
        as.character(pts$concentration) == conc_name & pts$series == s,
        ,
        drop = FALSE
      ]
      if (nrow(sub) == 0) {
        next
      }
      variant <- series_variant[[s]]
      open <- grepl("open", variant)

      if (multi_series && nrow(sub) > 1) {
        p <- plotly::add_lines(
          p,
          x = sub$time,
          y = sub$residual,
          line = list(color = conc_color, width = 1),
          opacity = 0.45,
          legendgroup = conc_name,
          showlegend = FALSE,
          hoverinfo = "skip",
          inherit = FALSE
        )
      }

      p <- plotly::add_markers(
        p,
        x = sub$time,
        y = sub$residual,
        name = conc_display(conc_name),
        legendgroup = conc_name,
        showlegend = first,
        marker = list(
          size = 10,
          color = conc_color,
          symbol = paste0(symbol_map[[conc_name]], variant),
          line = if (open) {
            list(width = 2)
          } else {
            list(width = 1, color = pal$font)
          }
        ),
        text = sub$hover,
        hovertemplate = "%{text}<extra></extra>",
        inherit = FALSE
      )
      first <- FALSE
    }
  }

  # Legend entries explaining the fill of each series
  if (multi_series) {
    p <- add_series_legend(
      p,
      stats::setNames(paste0("circle", series_variant), names(series_variant)),
      pal$font
    )
  }

  guide <- function(y, dash) {
    list(
      type = "line",
      xref = "paper",
      x0 = 0,
      x1 = 1,
      y0 = y,
      y1 = y,
      line = list(color = pal$zero, width = 1, dash = dash)
    )
  }

  kinetics_layout(
    p,
    pal,
    units,
    xaxis = kinetics_axis(
      paste0("Time [", time_unit, "]"),
      pal,
      c(list(range = c(-0.03 * time_max, 1.03 * time_max)), sci_axis_ticks)
    ),
    yaxis = kinetics_axis("Residual [% Binding]", pal),
    shapes = list(
      guide(0, "solid"),
      guide(spread, "dot"),
      guide(-spread, "dot")
    ),
    annotations = if (label_sd) list(list(
      x = 1,
      y = spread,
      xref = "paper",
      yref = "y",
      text = "±2 SD",
      showarrow = FALSE,
      xanchor = "right",
      yanchor = "bottom",
      font = list(size = 11, color = pal$muted)
    ))
  ) |>
    plotly::layout(legend = list(tracegroupgap = 4))
}

# Plateau per concentration, all in % binding. For each concentration the
# binding observed at its last time point (the concentration's symbol) is
# joined by a dotted stem to the plateau of its single-concentration fit (the
# tick, as in the Per-Concentration Fits table): a long stem means the curve was
# still rising when measurement stopped, so that plateau is extrapolated. The
# bar is the plateau the global fit used; one bar across several
# concentrations means they share it because none of them got close enough to
# define its own. `fit_y` narrows the binding axis to the values drawn, with
# some room around them, instead of the full 0 – 105 %.
#' @export
make_kinetics_plateau_plot <- function(
  kinact_ki_result,
  colors,
  units,
  theme = "light",
  symbol_map = NULL,
  fit_y = TRUE
) {
  tab <- kinact_ki_result$Plateaus
  if (is.null(tab) || nrow(tab) == 0) {
    return(kinetics_message_plot("No global fit available", theme))
  }
  pal <- kinetics_plot_colors(theme)
  conc_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Concentration"]])
  time_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]])

  tab <- tab[order(tab$conc), ]
  tab$label <- as.character(tab$conc)
  tab$x <- seq_len(nrow(tab))
  symbol_map <- resolve_symbol_map(symbol_map, tab$label)

  # Mean observed binding at each concentration's last time point
  pts <- kinact_ki_result$Points
  last_obs <- vapply(
    seq_len(nrow(tab)),
    function(i) {
      sub <- pts[pts$conc == tab$conc[i], , drop = FALSE]
      if (nrow(sub) == 0) {
        return(c(NA_real_, NA_real_))
      }
      t_last <- max(sub$time)
      c(mean(sub$binding[sub$time == t_last]), t_last)
    },
    numeric(2)
  )
  tab$last_binding <- last_obs[1, ]
  tab$last_time <- last_obs[2, ]

  point_colors <- unname(colors[tab$label])
  point_colors[is.na(point_colors)] <- pal$muted

  # NA-separated segments drawn as one trace each
  segments <- function(x0, x1, y0, y1) {
    list(
      x = as.vector(rbind(x0, x1, NA)),
      y = as.vector(rbind(y0, y1, NA))
    )
  }

  # Stems from the observed value to the single-fit plateau
  stems <- segments(tab$x, tab$x, tab$last_binding, tab$plateau_single)

  # Global plateau: one bar per plateau group across its concentrations
  groups <- split(tab, tab$group)
  group_tab <- data.frame(
    x0 = vapply(groups, function(g) min(g$x) - 0.38, numeric(1)),
    x1 = vapply(groups, function(g) max(g$x) + 0.38, numeric(1)),
    plateau = vapply(groups, function(g) g$plateau[1], numeric(1)),
    text = vapply(
      groups,
      function(g) {
        if (nrow(g) == 1) {
          "Individual plateau"
        } else {
          paste0(
            "Shared by ",
            paste(g$label, collapse = ", "),
            " ",
            conc_unit
          )
        }
      },
      character(1)
    )
  )
  bars <- segments(
    group_tab$x0,
    group_tab$x1,
    group_tab$plateau,
    group_tab$plateau
  )

  hover_head <- paste0("<b>", conc_display(tab$label), " ", conc_unit, "</b><br>")

  # Binding axis: the full scale, or only the span of the values drawn. The
  # room around them (a fifth of the span, at least 5 percentage points)
  # keeps symbols, ticks and bars clear of the plot edge and gives a near
  # flat set of values a readable scale rather than one blown up to fill it.
  y_range <- c(0, 105)
  if (isTRUE(fit_y)) {
    y_values <- c(tab$last_binding, tab$plateau_single, group_tab$plateau)
    y_values <- y_values[is.finite(y_values)]
    if (length(y_values)) {
      pad <- max(0.2 * diff(range(y_values)), 5)
      y_range <- c(max(min(y_values) - pad, 0), max(y_values) + pad)
    }
  }

  p <- plotly::plot_ly() |>
    plotly::add_lines(
      x = bars$x,
      y = bars$y,
      line = list(color = pal$muted, width = 5),
      text = as.vector(rbind(group_tab$text, group_tab$text, NA)),
      hovertemplate = "<b>Global fit plateau</b>: %{y:.2f} %<br>%{text}<extra></extra>",
      name = "Plateau, global fit",
      legendrank = 3,
      inherit = FALSE
    ) |>
    plotly::add_lines(
      x = stems$x,
      y = stems$y,
      line = list(color = pal$font, width = 1.5, dash = "dot"),
      hoverinfo = "skip",
      name = "Last observation vs. plateau",
      legendrank = 4,
      inherit = FALSE
    ) |>
    plotly::add_markers(
      x = tab$x,
      y = tab$plateau_single,
      marker = list(
        symbol = "line-ew-open",
        size = 24,
        color = pal$font,
        line = list(width = 3, color = pal$font)
      ),
      text = paste0(
        hover_head,
        "Single-concentration fit plateau: ",
        sprintf("%.2f", tab$plateau_single),
        " %"
      ),
      hovertemplate = "%{text}<extra></extra>",
      name = "Plateau, single-concentration fit",
      legendrank = 2,
      inherit = FALSE
    ) |>
    plotly::add_markers(
      x = tab$x,
      y = tab$last_binding,
      marker = list(
        symbol = unname(symbol_map[tab$label]),
        size = 13,
        color = point_colors,
        opacity = 1,
        line = list(width = 1, color = pal$font)
      ),
      text = paste0(
        hover_head,
        "Mean observed at last time point (",
        signif(tab$last_time, 4),
        " ",
        time_unit,
        "): ",
        sprintf("%.2f", tab$last_binding),
        " %<br>Observed − single-fit plateau: ",
        sprintf("%+.2f", tab$last_binding - tab$plateau_single),
        " percentage points<br>Model: curve reached ",
        sprintf("%.2f", 100 * tab$reached),
        " % of its plateau"
      ),
      hovertemplate = "%{text}<extra></extra>",
      showlegend = FALSE,
      inherit = FALSE
    ) |>
    # Legend entry for the observed values in neutral colour; the points
    # themselves carry the concentration's colour and symbol
    plotly::add_markers(
      x = numeric(0),
      y = numeric(0),
      marker = list(
        symbol = "circle",
        size = 11,
        color = pal$muted,
        line = list(width = 1, color = pal$font)
      ),
      name = "Mean observed at last time point",
      legendgroup = legend_key_group("observed"),
      legendrank = 1,
      inherit = FALSE
    )

  kinetics_layout(
    p,
    pal,
    units,
    xaxis = kinetics_axis(
      paste0("Compound [", conc_unit, "]"),
      pal,
      list(
        tickmode = "array",
        tickvals = tab$x,
        ticktext = conc_display(tab$label),
        range = c(0.4, nrow(tab) + 0.6),
        showgrid = FALSE,
        zeroline = FALSE
      )
    ),
    yaxis = kinetics_axis("Binding [%]", pal, list(range = y_range))
  ) |>
    kinetics_top_legend(pal)
}

# kinact/KI of each replicate series fitted on its own next to the result of
# all samples. Series that agree within their error bars mean a repeat of the
# experiment gives the same answer.
#' @export
make_kinetics_series_plot <- function(
  kinact_ki_result,
  units,
  theme = "light"
) {
  series <- kinact_ki_result$Series
  if (is.null(series) || nrow(series) < 2) {
    return(kinetics_message_plot(
      "Fewer than two replicate series with ≥ 3 concentrations",
      theme
    ))
  }
  pal <- kinetics_plot_colors(theme)
  conc_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Concentration"]])
  time_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]])
  ratio_unit <- paste0(conc_unit, "⁻¹ ", time_unit, "⁻¹")
  ratio <- kinact_ki_result$Ratio

  all_label <- "All samples"
  lvls <- c(rev(series$series), all_label)
  has_ci <- !any(is.na(ratio[c("CI 2.5%", "CI 97.5%")]))

  p <- plotly::plot_ly() |>
    plotly::add_markers(
      x = series$ratio,
      y = factor(series$series, levels = lvls),
      name = "Series fit ± SE",
      marker = list(
        size = 12,
        color = pal$font,
        line = list(width = 1, color = pal$font)
      ),
      error_x = list(
        type = "data",
        array = series$ratio_se,
        color = pal$font,
        thickness = 1.5,
        width = 6
      ),
      text = paste0("n = ", series$n, " samples"),
      hovertemplate = paste0(
        "<b>%{y}</b><br>k<sub>inact</sub>/K<sub>I</sub>: %{x:.4~g} ",
        ratio_unit,
        "<br>%{text}<extra></extra>"
      ),
      inherit = FALSE
    ) |>
    plotly::add_markers(
      x = ratio[["Estimate"]],
      y = factor(all_label, levels = lvls),
      name = if (has_ci) "All samples, 95 % CI" else "All samples ± SE",
      marker = list(
        size = 14,
        symbol = "diamond",
        color = "#7777f9",
        line = list(width = 1.5, color = pal$font)
      ),
      error_x = if (has_ci) {
        list(
          type = "data",
          symmetric = FALSE,
          array = ratio[["CI 97.5%"]] - ratio[["Estimate"]],
          arrayminus = ratio[["Estimate"]] - ratio[["CI 2.5%"]],
          color = pal$font,
          thickness = 1.5,
          width = 6
        )
      } else {
        list(
          type = "data",
          array = ratio[["Std. Error"]],
          color = pal$font,
          thickness = 1.5,
          width = 6
        )
      },
      hovertemplate = paste0(
        "<b>All samples</b><br>k<sub>inact</sub>/K<sub>I</sub>: %{x:.4~g} ",
        ratio_unit,
        "<extra></extra>"
      ),
      inherit = FALSE
    )

  kinetics_layout(
    p,
    pal,
    units,
    xaxis = kinetics_axis(
      paste0("k<sub>inact</sub>/K<sub>I</sub> [", ratio_unit, "]"),
      pal,
      sci_axis_ticks
    ),
    yaxis = kinetics_axis("", pal, list(type = "category", showgrid = FALSE)),
    shapes = list(list(
      type = "line",
      yref = "paper",
      y0 = 0,
      y1 = 1,
      x0 = ratio[["Estimate"]],
      x1 = ratio[["Estimate"]],
      line = list(color = pal$zero, width = 1, dash = "dot")
    ))
  ) |>
    kinetics_top_legend(pal)
}

# Saturation coverage: the fraction of the maximal rate, [I] / (KI + [I]),
# reached at each measured concentration according to the curved fit's KI.
# Values far below 50 % mean the bend of the curve — and with it kinact and
# KI separately — lies outside the measured range.
#' @export
make_kinetics_saturation_plot <- function(
  kinact_ki_result,
  colors,
  units,
  theme = "light",
  symbol_map = NULL
) {
  fit <- kinact_ki_result$Fit
  pal <- kinetics_plot_colors(theme)
  ki <- fit$KI_hyperbolic
  if (is.null(fit) || !is.finite(ki) || isTRUE(fit$KI_hyperbolic_at_bound)) {
    return(kinetics_message_plot(
      paste(
        "No K<sub>I</sub> within the search range:",
        "k<sub>obs</sub> increases linearly over the whole range",
        sep = "<br>"
      ),
      theme
    ))
  }
  conc_unit <- gsub(".*\\[(.+)\\].*", "\\1", units[["Concentration"]])
  max_conc <- fit$max_concentration
  x_max <- max(5 * max_conc, 3 * ki)
  frac <- function(c) 100 * c / (ki + c)

  tab <- kinact_ki_result$Plateaus
  concs <- sort(tab$conc)
  labels <- as.character(concs)
  point_colors <- unname(colors[labels])
  point_colors[is.na(point_colors)] <- pal$font
  symbol_map <- resolve_symbol_map(symbol_map, labels)

  grid <- seq(0, x_max, length.out = 400)
  selected_label <- if (kinact_ki_result$Status == "saturated") {
    "K<sub>I</sub> determined"
  } else {
    "K<sub>I</sub> not determinable; hyperbolic fit estimate"
  }

  p <- plotly::plot_ly() |>
    plotly::add_lines(
      x = grid,
      y = frac(grid),
      line = list(width = 2, color = pal$font),
      hovertemplate = paste0(
        "Concentration: %{x:.3~g} ",
        conc_unit,
        "<br>%{y:.2f} % of k<sub>inact</sub><extra></extra>"
      ),
      showlegend = FALSE,
      inherit = FALSE
    ) |>
    plotly::add_markers(
      x = concs,
      y = frac(concs),
      marker = list(
        size = 12,
        color = point_colors,
        symbol = unname(symbol_map[labels]),
        line = list(width = 1, color = pal$font)
      ),
      text = labels,
      hovertemplate = paste0(
        "<b>%{text} ",
        conc_unit,
        "</b><br>%{y:.2f} % of k<sub>inact</sub><extra></extra>"
      ),
      showlegend = FALSE,
      inherit = FALSE
    )

  kinetics_layout(
    p,
    pal,
    units,
    legend = FALSE,
    xaxis = kinetics_axis(
      paste0("Compound [", conc_unit, "]"),
      pal,
      c(list(range = c(0, x_max)), sci_axis_ticks)
    ),
    yaxis = kinetics_axis(
      "k<sub>obs</sub> / k<sub>inact</sub> [%]",
      pal,
      list(range = c(0, 100))
    ),
    shapes = list(
      list(
        type = "rect",
        xref = "x",
        yref = "paper",
        x0 = 0,
        x1 = max_conc,
        y0 = 0,
        y1 = 1,
        fillcolor = pal$shade,
        line = list(width = 0),
        layer = "below"
      ),
      list(
        type = "line",
        xref = "x",
        yref = "y",
        x0 = ki,
        x1 = ki,
        y0 = 0,
        y1 = 50,
        line = list(color = pal$zero, width = 1, dash = "dot")
      ),
      list(
        type = "line",
        xref = "x",
        yref = "y",
        x0 = 0,
        x1 = ki,
        y0 = 50,
        y1 = 50,
        line = list(color = pal$zero, width = 1, dash = "dot")
      )
    ),
    annotations = list(
      list(
        x = max_conc,
        # Clear of the curve, which leaves the measured range at this height
        y = if (frac(max_conc) > 50) 0 else 1,
        xref = "x",
        yref = "paper",
        text = sprintf("measured range: up to %.0f %%", frac(max_conc)),
        showarrow = FALSE,
        xanchor = "left",
        yanchor = if (frac(max_conc) > 50) "bottom" else "top",
        font = list(size = 12, color = pal$font)
      ),
      list(
        x = ki,
        y = 50,
        xref = "x",
        yref = "y",
        text = sprintf(
          "K<sub>I</sub> ≈ %s %s<br>%s",
          conc_display(signif(ki, 3)),
          conc_unit,
          selected_label
        ),
        showarrow = FALSE,
        xanchor = "left",
        yanchor = "top",
        xshift = 6,
        font = list(size = 11, color = pal$muted)
      )
    )
  )
}

# Legend group of a legend row that only explains a symbol or colour and draws
# no data of its own. A click on such a row would hide nothing but the row, and
# a double click would hide every trace with data, leaving an empty figure, so
# the app-wide legend guard (main.R) ignores clicks on rows in these groups.
# The prefix is what the guard checks.
#' @export
legend_key_group <- function(id) {
  paste0("kiwims-key-", id)
}
