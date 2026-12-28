# app/logic/distribution_plots.R

# Compound distribution plots

box::use(
  app / logic / conversion_colors[color_key, get_contrast_color, key_colors],
  app / logic / conversion_spectra[overview_colors, overview_subset],
  app /
    logic /
    hit_search[
      is_complex_row,
      mass_shift_label,
      unbound_label,
      unbound_species,
    ],
  app / logic / palette[status_colors],
)

box::use(
  rlang[`%||%`],
)

# Unmatched [%] of the rows' samples as numbers (NA without the column): the
# share of the spectrum no protein or complex peak explains, one value per
# sample repeated on its rows
row_unmatched <- function(tbl) {
  if (!"Unmatched [%]" %in% names(tbl)) {
    return(rep(NA_real_, nrow(tbl)))
  }
  suppressWarnings(as.numeric(as.character(tbl$`Unmatched [%]`)))
}

# The compound distribution's hover line of a bar: the binding, or why a
# sample has none to show
distribution_binding_text <- function(binding) {
  binding <- suppressWarnings(as.numeric(as.character(binding)))
  ifelse(
    is.na(binding),
    "N/A (no protein or complex peak)",
    paste0(sprintf("%.2f", binding), "%")
  )
}

# Markers of the samples' Unmatched [%] over their bars in the compound
# distribution. A sample with a high share unmatched - an unexpected mass
# shift, say - stands out whatever its binding, also one without any.
# `sample` is the name shown, `sample_id` the full ID a click opens.
# The markers get a right-hand axis of their own (`yaxis`), always 0 - 100:
# Unmatched [%] is a share of the whole spectrum, binding one of the protein,
# so the bars' axis can follow the Range setting without them.
add_unmatched_markers <- function(
  plot,
  x,
  y,
  sample,
  compound,
  theme,
  sample_id = sample,
  yaxis = "y2"
) {
  keep <- !is.na(y)
  if (!any(keep)) {
    return(plot)
  }
  outline <- if (theme == "light") "black" else "#ffffff"
  axis <- list(
    title = list(text = "Unmatched [%]"),
    overlaying = "y",
    side = "right",
    anchor = "x",
    range = c(0, 101),
    dtick = 20,
    tick0 = 0,
    showgrid = FALSE,
    zeroline = FALSE,
    color = outline,
    automargin = TRUE
  )
  plot <- plotly::add_trace(
    plot,
    x = x[keep],
    y = y[keep],
    yaxis = yaxis,
    customdata = I(as.character(sample_id[keep])),
    type = "scatter",
    mode = "markers",
    name = "Unmatched [%]",
    marker = list(
      symbol = "circle",
      size = 9,
      color = status_colors(theme)$unmatched,
      line = list(color = outline, width = 1)
    ),
    cliponaxis = FALSE,
    hovertemplate = paste0(
      "<span style='opacity: 0.8'>Unmatched [%]:</span> <b>",
      sprintf("%.2f", y[keep]),
      "%</b>",
      "<extra><div style='text-align: left;'>",
      "<span style='opacity: 0.8;'>Cmp Name: </span><b>",
      compound[keep],
      "</b><br>",
      "<span style='opacity: 0.8;'>Sample ID: </span><b>",
      sample[keep],
      "</b>",
      "</div></extra>"
    ),
    hoverlabel = list(align = "left", valign = "middle"),
    showlegend = TRUE,
    inherit = FALSE
  )

  layout_args <- list(
    plot,
    # The bars keep theirs hidden, so the markers' key is the only entry
    showlegend = TRUE,
    legend = list(
      orientation = "h",
      x = 1,
      xanchor = "right",
      y = 1.02,
      yanchor = "bottom",
      bgcolor = "rgba(0,0,0,0)"
    )
  )
  layout_args[[sub("^y", "yaxis", yaxis)]] <- axis
  do.call(plotly::layout, layout_args)
}

# Samples or compounds up to which a compound distribution names each one on
# its axis. At the usual width of the card, more leave the bars no room.
#' @export
distribution_max_labels <- 40

# Whether a compound distribution opens with its axis labels: `names` are what
# the axis shows, the samples of one compound or, with `compounds`, the
# compounds. Those are written along the axis and have to be short as well.
#' @export
distribution_labels_default <- function(names, compounds = FALSE) {
  names <- unique(as.character(stats::na.omit(names)))
  length(names) <= distribution_max_labels &&
    (!compounds || max(nchar(names), 0) <= 22)
}

# Make compound distribution plot for proteins tab. Samples a compound was
# declared for but not found in keep their place in its group, with an empty
# bar at 0 % (none if nothing was measured); show_unmatched marks every
# sample's Unmatched [%].
#' @export
prot_compound_distribution <- function(
  hits_summary,
  protein,
  color_variable,
  truncate_names,
  key = NULL,
  distribution_scale,
  distribution_labels = NULL,
  theme = "light",
  colors = NULL,
  sample_order = NULL,
  show_unmatched = FALSE
) {
  rows <- hits_summary[
    hits_summary$Protein %in% protein & !is.na(hits_summary$`Cmp Name`),
  ]
  rows$.unmatched <- row_unmatched(rows)
  complex <- is_complex_row(rows)
  tbl <- rows[complex, ]

  # A sample of a compound without its complex: one row for the empty bar
  pair <- paste(rows$`Cmp Name`, rows$`Sample ID`, sep = "\r")
  empty <- rows[!pair %in% pair[complex] & !duplicated(pair), ]

  # Adducts of different proteoforms are separate bar segments and need labels
  # that tell them apart
  multi_species <- length(unique(tbl$`Theor. Prot. [Da]`)) > 1

  if (color_variable == "Compounds") {
    color <- ~`Cmp Name`
  } else if (color_variable == "Samples") {
    color <- ~`Sample ID`
  }

  # Merge non-preferred hits (same peak) into their preferred counterpart
  tbl <- if (nrow(tbl)) {
    tbl |>
      dplyr::group_by(`Cmp Name`, `Sample ID`, `Peak Signal [Da]`) |>
      dplyr::reframe(
        `Protein` = `Protein`[1],
        `Tot. Binding [%]` = suppressWarnings(as.numeric(as.character(
          `Tot. Binding [%]`[1]
        ))),
        `truncSample_ID` = `truncSample_ID`[1],
        .unmatched = .unmatched[1],
        mass_stoich_raw = mass_shift_label(
          `Theor. Cmp [Da]`,
          `Bind. Stoich.`,
          species_mass = `Theor. Prot. [Da]`[1],
          multi_species = multi_species
        ),
        `Theor. Cmp [Da]` = `Theor. Cmp [Da]`[Preferred == "TRUE"][1],
        `Bind. Stoich.` = `Bind. Stoich.`[Preferred == "TRUE"][1],
        `Binding [%]` = {
          pref <- `Binding [%]`[Preferred == "TRUE"]
          suppressWarnings(as.numeric(as.character(
            if (length(pref) > 0) pref[1] else `Binding [%]`[1]
          )))
        }
      ) |>
      dplyr::select(-`Peak Signal [Da]`)
  }

  if (nrow(empty)) {
    tot <- suppressWarnings(as.numeric(as.character(empty$`Tot. Binding [%]`)))
    tbl <- dplyr::bind_rows(
      tbl,
      tibble::tibble(
        `Cmp Name` = empty$`Cmp Name`,
        `Sample ID` = empty$`Sample ID`,
        `Protein` = empty$Protein,
        `Tot. Binding [%]` = tot,
        `truncSample_ID` = empty$truncSample_ID,
        .unmatched = empty$.unmatched,
        mass_stoich_raw = "",
        `Binding [%]` = ifelse(is.na(tot), NA_real_, 0)
      )
    )
  }

  tbl <- tbl |>
    dplyr::arrange(`Cmp Name`, `Tot. Binding [%]`, `Binding [%]`, `Sample ID`)

  .sid_raw <- if (truncate_names) tbl$truncSample_ID else tbl$`Sample ID`
  global_sample_order <- tbl |>
    dplyr::mutate(.sid = .sid_raw) |>
    dplyr::group_by(.sid) |>
    dplyr::summarize(
      .mean_tb = mean(
        as.numeric(as.character(`Tot. Binding [%]`)),
        na.rm = TRUE
      ),
      .groups = "drop"
    ) |>
    dplyr::arrange(.mean_tb, .sid) |>
    dplyr::pull(.sid)

  # A given sample order (the Overview's) replaces the ranking by binding
  if (length(sample_order)) {
    given <- if (truncate_names) {
      tbl$truncSample_ID[match(sample_order, tbl$`Sample ID`)]
    } else {
      sample_order
    }
    given <- unique(given[!is.na(given) & given %in% global_sample_order])
    global_sample_order <- c(given, setdiff(global_sample_order, given))
  }

  # Colours handed in are shared with the other cards of a view
  if (is.null(colors)) {
    colors <- key_colors(
      key %||% color_key(hits_summary),
      color_variable,
      if (color_variable == "Compounds") {
        sort(unique(as.character(tbl$`Cmp Name`)), method = "radix")
      } else {
        global_sample_order
      },
      theme = theme,
      trunc = truncate_names
    )
  }

  # The full ID goes with every bar and marker, so a click can open the sample
  tbl$.sid <- as.character(tbl$`Sample ID`)
  tbl <- tbl |>
    dplyr::group_by(`Cmp Name`) |>
    dplyr::mutate(
      `Sample ID` = if (truncate_names) {
        `truncSample_ID`
      } else {
        `Sample ID`
      },
      Group = match(as.character(`Sample ID`), global_sample_order),
      `Cmp Name` = factor(
        `Cmp Name`,
        levels = if (color_variable == "Compounds") {
          names(colors)[names(colors) %in% unique(`Cmp Name`)]
        } else {
          unique(`Cmp Name`)
        }
      ),
      `Sample ID` = factor(
        `Sample ID`,
        levels = global_sample_order
      ),
      `Binding [%]` = factor(
        `Binding [%]`,
        levels = unique(`Binding [%]`)
      ),
      bg_hex = if (color_variable == "Compounds") {
        colors[as.character(`Cmp Name`)]
      } else if (color_variable == "Samples") {
        colors[as.character(`Sample ID`)]
      },
      label_color = get_contrast_color(bg_hex),
      mass_stoich = paste0(
        "<span style='color:",
        label_color,
        "'>",
        mass_stoich_raw,
        "</span>"
      )
    ) |>
    dplyr::ungroup()

  # The Unmatched [%] markers have an axis of their own
  range <- c(0, max(tbl$`Tot. Binding [%]`, 0, na.rm = TRUE) + 10)

  if (!is.null(distribution_scale) && distribution_scale == "100") {
    range <- c(0, 101)
  }
  # Steps of 20 on the full scale, finer on a short Maximum range
  dtick <- diff(pretty(range))[1]

  multi_compound <- length(levels(tbl$`Cmp Name`)) > 1
  showticklabels <- distribution_labels %||%
    distribution_labels_default(
      levels(tbl[[if (multi_compound) "Cmp Name" else "Sample ID"]]),
      compounds = multi_compound
    )

  axis_color <- if (theme == "light") "black" else "#ffffff"
  grid_color <- if (theme == "light") "rgba(0,0,0,0.2)" else "#7f7f7fff"

  if (length(unique(tbl$`Cmp Name`)) > 1) {
    # Compounds at 0, 1, ... on a linear axis rather than as categories, so
    # the Unmatched [%] markers can sit over the bars within a compound
    cmp_levels <- levels(tbl$`Cmp Name`)
    layout_list <- list(
      barmode = "relative",
      font = list(size = 12, color = axis_color),
      paper_bgcolor = 'rgba(0,0,0,0)',
      plot_bgcolor = 'rgba(0,0,0,0)',
      xaxis = list(
        type = "linear",
        tickmode = "array",
        tickvals = seq_along(cmp_levels) - 1,
        ticktext = cmp_levels,
        range = c(-0.5, length(cmp_levels) - 0.5),
        showgrid = FALSE,
        zeroline = FALSE,
        color = axis_color,
        showticklabels = showticklabels
      ),
      yaxis = list(
        range = range,
        title = list(text = "Binding [%]"),
        zeroline = FALSE,
        gridcolor = grid_color,
        color = axis_color,
        dtick = dtick,
        tick0 = 0
      )
    )

    # Bars of a compound side by side around its position, in sample order
    local_i_map <- tbl |>
      dplyr::distinct(`Cmp Name`, Group) |>
      dplyr::arrange(`Cmp Name`, Group) |>
      dplyr::group_by(`Cmp Name`) |>
      dplyr::mutate(
        local_i = dplyr::row_number() - 1L,
        local_n = dplyr::n()
      ) |>
      dplyr::ungroup()

    max_local_n <- max(local_i_map$local_n)
    bar_width <- min(0.3, 0.85 / (max_local_n + max(0, max_local_n - 1) * 0.15))
    group_gap <- bar_width * 0.15

    place <- local_i_map[
      match(
        paste(tbl$`Cmp Name`, tbl$Group),
        paste(local_i_map$`Cmp Name`, local_i_map$Group)
      ),
    ]
    cluster_width <- place$local_n * bar_width + (place$local_n - 1) * group_gap
    tbl$.x <- match(as.character(tbl$`Cmp Name`), cmp_levels) - 1 -
      cluster_width / 2 +
      place$local_i * (bar_width + group_gap) +
      bar_width / 2
    tbl$.y <- as.numeric(as.character(tbl$`Binding [%]`))

    bar_chart <- plotly::plot_ly(showlegend = FALSE)

    # Nothing measured: no bar, the marker says what there is to say.
    # All bars are one trace: each sample of a compound has its own x, where
    # its segments stack in row order.
    bars <- tbl[!is.na(tbl$.y), , drop = FALSE]
    if (nrow(bars)) {
      bar_col <- unname(bars$bg_hex)
      bar_col[is.na(bar_col)] <- status_colors(theme)$muted

      bar_chart <- plotly::add_trace(
        bar_chart,
        type = "bar",
        x = bars$.x,
        y = bars$.y,
        width = bar_width,
        text = bars$mass_stoich,
        textposition = 'inside',
        insidetextanchor = 'middle',
        textfont = list(size = 12),
        hovertemplate = paste0(
          "<span style='opacity: 0.8'>Mass Shift:</span> <b>",
          ifelse(
            nzchar(bars$mass_stoich_raw),
            bars$mass_stoich_raw,
            "No complex found"
          ),
          "</b><br>",
          "<span style='opacity: 0.8'>Binding [%]:</span> <b>",
          distribution_binding_text(bars$.y),
          "</b>",
          "<extra><div style='text-align: left;'>",
          "<span style='opacity: 0.8;;'>Cmp Name: </span><b>",
          bars$`Cmp Name`,
          "</b><br>",
          "<span style='opacity: 0.8;'>Sample ID: </span><b>",
          bars$`Sample ID`,
          "</b>",
          "</div></extra>"
        ),
        hoverlabel = list(align = "left", valign = "middle"),
        marker = list(
          color = bar_col,
          line = list(color = axis_color, width = 1)
        ),
        customdata = I(bars$.sid),
        showlegend = FALSE
      )
    }

    bar_chart <- do.call(plotly::layout, c(list(bar_chart), layout_list)) |>
      plotly::layout(xaxis = list(title = list(text = NULL)))

    # One Unmatched [%] marker per sample of a compound, over its bar
    if (show_unmatched) {
      first <- !duplicated(tbl$.x)
      bar_chart <- add_unmatched_markers(
        bar_chart,
        x = tbl$.x[first],
        y = tbl$.unmatched[first],
        sample = as.character(tbl$`Sample ID`[first]),
        compound = as.character(tbl$`Cmp Name`[first]),
        theme = theme,
        sample_id = tbl$.sid[first]
      )
    }
  } else {
    bar_chart <- plotly::plot_ly(data = tbl) |>
      plotly::add_trace(
        x = ~`Sample ID`,
        y = ~ as.numeric(as.character(`Binding [%]`)),
        color = color,
        colors = colors,
        type = 'bar',
        name = ~mass_stoich,
        hovertemplate = ~ paste0(
          "<span style='opacity: 0.8'>Mass Shift / Stoich.:</span> <b>",
          mass_stoich_raw,
          "</b><br>",
          "<span style='opacity: 0.8'>Binding [%]:</span> <b>",
          sprintf("%.2f", as.numeric(as.character(`Binding [%]`))),
          "%</b>",
          "<extra><div style='text-align: left;'>",
          "<span style='opacity: 0.8;;'>Cmp Name: </span><b>",
          `Cmp Name`,
          "</b><br>",
          "<span style='opacity: 0.8;'>Sample ID: </span><b>",
          `Sample ID`,
          "</b>",
          "</div></extra>"
        ),
        hoverlabel = list(align = "left", valign = "middle"),
        text = ~mass_stoich,
        textposition = 'inside',
        textfont = list(size = 12),
        marker = list(line = list(color = axis_color, width = 1)),
        showlegend = FALSE
      )

    bar_chart <- bar_chart |>
      plotly::layout(
        barmode = 'stack',
        bargap = 0.5,
        font = list(size = 12, color = axis_color),
        paper_bgcolor = 'rgba(0,0,0,0)',
        plot_bgcolor = 'rgba(0,0,0,0)',
        xaxis = list(
          title = list(text = NULL),
          showgrid = FALSE,
          zeroline = FALSE,
          color = axis_color,
          showticklabels = showticklabels
        ),
        yaxis = list(
          range = range,
          title = list(text = "Binding [%]"),
          zeroline = FALSE,
          gridcolor = grid_color,
          color = axis_color
        )
      )
  }

  return(bar_chart)
}

# Make compound distribution plot for compounds tab
#' @export
cmp_compound_distribution <- function(
  hits_summary,
  compound,
  color_variable,
  truncate_names,
  key = NULL,
  distribution_scale,
  distribution_labels = NULL,
  theme = "light",
  colors = NULL,
  sample_order = NULL,
  show_unmatched = FALSE
) {
  # Every sample of the compound. One without any protein or complex peak has
  # no binding to show, but keeps its place for its Unmatched [%].
  tbl <- hits_summary |>
    dplyr::filter(`Cmp Name` == compound)
  tbl$.unmatched <- row_unmatched(tbl)

  # A sample the compound was declared for but not found in stays in the plot
  # with one empty bar at 0 %. Next to adducts, its rows without one (unbound
  # proteoforms) would only add empty segments.
  complex <- is_complex_row(tbl)
  bound <- tbl$`Sample ID`[complex]
  tbl <- tbl[
    complex | (!tbl$`Sample ID` %in% bound & !duplicated(tbl$`Sample ID`)),
  ]

  # Adducts of different proteoforms are separate bar segments and need labels
  # that tell them apart
  multi_species <- length(unique(
    tbl$`Theor. Prot. [Da]`[is_complex_row(tbl)]
  )) >
    1

  # Merge non-preferred hits (same peak) into their preferred counterpart
  tbl <- tbl |>
    dplyr::arrange(
      `Sample ID`,
      `Peak Signal [Da]`,
      dplyr::desc(Preferred == "TRUE"),
      dplyr::desc(suppressWarnings(as.numeric(`Theor. Cmp [Da]`)))
    ) |>
    dplyr::group_by(`Sample ID`, `Peak Signal [Da]`) |>
    dplyr::reframe(
      `Cmp Name` = `Cmp Name`[1],
      `Tot. Binding [%]` = `Tot. Binding [%]`[1],
      `truncSample_ID` = `truncSample_ID`[1],
      .unmatched = .unmatched[1],
      # The empty bar of a sample without an adduct carries no label
      mass_stoich_raw = if (all(`Theor. Cmp [Da]` %in% c(NA, "N/A"))) {
        ""
      } else {
        mass_shift_label(
          `Theor. Cmp [Da]`,
          `Bind. Stoich.`,
          species_mass = `Theor. Prot. [Da]`[1],
          multi_species = multi_species
        )
      },
      `Theor. Cmp [Da]` = `Theor. Cmp [Da]`[Preferred == "TRUE"][1],
      `Bind. Stoich.` = `Bind. Stoich.`[Preferred == "TRUE"][1],
      `Binding [%]` = {
        pref <- `Binding [%]`[Preferred == "TRUE"]
        if (length(pref) > 0) pref[1] else `Binding [%]`[1]
      }
    ) |>
    dplyr::select(-`Peak Signal [Da]`) |>
    dplyr::arrange(`Tot. Binding [%]`, `Binding [%]`, `Sample ID`)

  # A given sample order (the Overview's) replaces the ranking by binding
  if (length(sample_order)) {
    tbl <- tbl[order(match(tbl$`Sample ID`, sample_order)), , drop = FALSE]
  }
  # The full ID goes with every bar and marker, so a click can open the sample
  tbl$.sid <- as.character(tbl$`Sample ID`)
  tbl <- dplyr::mutate(
    tbl,
    `Sample ID` = if (truncate_names) `truncSample_ID` else `Sample ID`
  )

  tbl$`Sample ID` <- factor(
    tbl$`Sample ID`,
    levels = unique(tbl$`Sample ID`)
  )

  # Colours handed in are shared with the other cards of a view
  if (is.null(colors)) {
    colors <- key_colors(
      key %||% color_key(hits_summary),
      color_variable,
      if (color_variable == "Compounds") {
        unique(as.character(tbl$`Cmp Name`))
      } else {
        levels(tbl$`Sample ID`)
      },
      theme = theme,
      trunc = truncate_names
    )
  }

  tbl <- tbl |>
    dplyr::mutate(
      bg_hex = if (color_variable == "Compounds") {
        colors[as.character(`Cmp Name`)]
      } else if (color_variable == "Samples") {
        colors[as.character(`Sample ID`)]
      },
      label_color = get_contrast_color(bg_hex),
      mass_stoich = paste0(
        "<span style='color:",
        label_color,
        "'>",
        mass_stoich_raw,
        "</span>"
      )
    )

  axis_color <- if (theme == "light") "black" else "#ffffff"
  grid_color <- if (theme == "light") "rgba(0,0,0,0.2)" else "#7f7f7fff"

  # A sample without a measured binding has no bar; it keeps its place on the
  # axis through the levels of Sample ID
  bars <- tbl[!is.na(tbl$`Binding [%]`), , drop = FALSE]
  # All bars are one trace with a colour each: the segments of a sample stack
  # in row order. Mapped through `color` and `name`, every sample and label
  # became a trace of its own, some 240 for a plate, slow to build and draw.
  bars <- bars[order(bars$mass_stoich), , drop = FALSE]
  bar_chart <- if (!nrow(bars)) {
    plotly::plot_ly()
  } else {
    plotly::plot_ly(data = bars) |>
      plotly::add_trace(
        x = ~`Sample ID`,
        y = ~`Binding [%]`,
        type = 'bar',
        hovertemplate = ~ paste0(
          "<span style='opacity: 0.8'>Mass Shift:</span> <b>",
          ifelse(nzchar(mass_stoich_raw), mass_stoich_raw, "No complex found"),
          "</b><br>",
          "<span style='opacity: 0.8'>Binding [%]:</span> <b>",
          distribution_binding_text(`Binding [%]`),
          "</b>",
          "<extra><div style='text-align: left;'>",
          "<span style='opacity: 0.8;;'>Cmp Name: </span><b>",
          `Cmp Name`,
          "</b><br>",
          "<span style='opacity: 0.8;'>Sample ID: </span><b>",
          `Sample ID`,
          "</b>",
          "</div></extra>"
        ),
        hoverlabel = list(align = "left", valign = "middle"),
        text = ~mass_stoich,
        textposition = 'inside',
        textfont = list(size = 12),
        marker = list(
          color = ~ unname(bg_hex),
          line = list(color = axis_color, width = 1)
        ),
        customdata = ~.sid,
        showlegend = FALSE
      )
  }

  if (length(tbl$`Sample ID`) <= 20 && nrow(bars)) {
    # A sample without a measured binding gets no total
    totals <- dplyr::group_by(bars, `Sample ID`) |>
      dplyr::summarize(
        total_val = sum(`Binding [%]`)
      ) |>
      dplyr::filter(!is.na(total_val))
    bar_chart <- bar_chart |>
      plotly::add_trace(
        data = totals,
        x = ~`Sample ID`,
        y = ~total_val,
        type = 'scatter',
        mode = 'text',
        text = ~ paste0(round(total_val, 2), "%"),
        textposition = 'top center',
        showlegend = FALSE,
        hoverinfo = 'none',
        inherit = FALSE,
        textfont = list(
          color = axis_color,
          size = if (length(tbl$`Sample ID`) <= 8) {
            16
          } else if (length(tbl$`Sample ID`) <= 16) {
            14
          } else {
            12
          }
        )
      )
  }

  if (show_unmatched) {
    first <- !duplicated(tbl$`Sample ID`)
    bar_chart <- add_unmatched_markers(
      bar_chart,
      # The factor keeps the bars' sample order on the axis
      x = tbl$`Sample ID`[first],
      y = tbl$.unmatched[first],
      sample = as.character(tbl$`Sample ID`[first]),
      compound = as.character(tbl$`Cmp Name`[first]),
      theme = theme,
      sample_id = tbl$.sid[first]
    )
  }

  # The Unmatched [%] markers have an axis of their own
  range <- c(0, max(tbl$`Tot. Binding [%]`, 0, na.rm = TRUE) + 10)

  if (!is.null(distribution_scale) && distribution_scale == "100") {
    range <- c(0, 101)
  }

  bar_chart |>
    plotly::layout(
      barmode = 'stack',
      bargap = 0.5,
      font = list(size = 12, color = axis_color),
      paper_bgcolor = 'rgba(0,0,0,0)',
      plot_bgcolor = 'rgba(0,0,0,0)',
      xaxis = list(
        title = list(text = NULL),
        showgrid = FALSE,
        zeroline = FALSE,
        color = axis_color,
        showticklabels = distribution_labels %||%
          distribution_labels_default(levels(tbl$`Sample ID`))
      ),
      yaxis = list(
        range = range,
        title = list(text = "Binding [%]"),
        zeroline = FALSE,
        gridcolor = grid_color,
        color = axis_color
      )
    )
}

# Whether the Overview selection has anything for its compound distribution:
# a sample with a binding (0 % included) or an Unmatched [%] to show
#' @export
overview_has_distribution <- function(hits_summary, protein, compounds) {
  tbl <- overview_subset(hits_summary, protein, compounds)
  binding <- suppressWarnings(as.numeric(as.character(tbl$`Tot. Binding [%]`)))
  any(!is.na(binding) | !is.na(row_unmatched(tbl)))
}

# Compound distribution of the Overview selection: one protein with the picked
# compounds. A single compound gets the per-sample bars of its samples, the
# ones it was declared for but not found in at 0 %; several are grouped by
# compound, the ones without a hit included. Every sample stays in the plot,
# also one without a protein or complex peak: show_unmatched marks its
# Unmatched [%], which is what makes a sample with an unexpected mass shift
# stand out. NULL when the selection has nothing to show.
#' @export
overview_compound_distribution <- function(
  hits_summary,
  protein,
  compounds,
  color_variable,
  truncate_names,
  key = NULL,
  distribution_scale,
  distribution_labels = NULL,
  theme = "light",
  colors = NULL,
  sample_order = NULL,
  show_unmatched = TRUE
) {
  tbl <- overview_subset(hits_summary, protein, compounds)
  if (!overview_has_distribution(hits_summary, protein, compounds)) {
    return(NULL)
  }

  if (is.null(colors)) {
    colors <- overview_colors(
      hits_summary,
      protein,
      compounds,
      variable = color_variable,
      key = key,
      trunc = truncate_names,
      theme = theme
    )
  }

  # The plots colour compounds or samples; a sample's colour may stand for
  # its concentration, time or protein (see overview_colors())
  mode <- if (identical(color_variable, "Compounds")) "Compounds" else "Samples"

  # Compounds without a hit stay in the plot: their samples' 0 % and
  # Unmatched [%] are results too
  cmps <- unique(tbl$`Cmp Name`)

  if (length(cmps) == 1) {
    cmp_compound_distribution(
      hits_summary = tbl,
      compound = cmps,
      color_variable = mode,
      truncate_names = truncate_names,
      key = key,
      distribution_scale = distribution_scale,
      distribution_labels = distribution_labels,
      theme = theme,
      colors = colors,
      sample_order = sample_order,
      show_unmatched = show_unmatched
    )
  } else {
    prot_compound_distribution(
      hits_summary = tbl,
      protein = protein,
      color_variable = mode,
      truncate_names = truncate_names,
      key = key,
      distribution_scale = distribution_scale,
      distribution_labels = distribution_labels,
      theme = theme,
      colors = colors,
      sample_order = sample_order,
      show_unmatched = show_unmatched
    )
  }
}

# Text in place of the Overview distribution plot when it has nothing to show
#' @export
overview_distribution_note <- function(hits_summary, protein, compounds) {
  if (!length(compounds)) {
    return("No compound selected")
  }
  tbl <- overview_subset(hits_summary, protein, compounds)
  # Without any protein or complex peak there was nothing to measure, which is
  # not the same as no binding
  if (nrow(tbl) && all(is.na(tbl$`Tot. Binding [%]`))) {
    "No protein or complex peak detected"
  } else {
    "No samples available"
  }
}

# Make compound distribution pie chart for samples tab
#' @export
smpl_compound_distribution <- function(
  hits_summary,
  sample,
  color_variable,
  truncate_names,
  key = NULL,
  theme = "light",
  colors = NULL
) {
  tbl <- hits_summary |>
    dplyr::filter(`Sample ID` == sample)

  # Binding events only - a protein species without any complex sits in the
  # table as a row without an adduct and is accounted for in the unbound slices
  adducts <- tbl[is_complex_row(tbl), ]

  if (nrow(adducts) == 0) {
    return(NULL)
  }

  # A protein may be declared with several masses (proteoforms). Each of them
  # binds on its own, so every (proteoform, peak) pair is a separate slice and
  # its label has to name the proteoform - plotly merges pie sectors that share
  # a label, which would silently fold the species into one another.
  species <- unbound_species(tbl)
  multi_species <- length(unique(tbl$`Theor. Prot. [Da]`)) > 1

  # Group by protein species + compound + peak: multiple stoichiometry
  # interpretations of the same peak are merged into one slice with a combined
  # [x]xN + [y]xM label. Only the Preferred hit's binding value counts.
  cmp_table <- adducts |>
    dplyr::arrange(
      `Cmp Name`,
      `Theor. Prot. [Da]`,
      `Peak Signal [Da]`,
      dplyr::desc(Preferred == "TRUE"),
      dplyr::desc(suppressWarnings(as.numeric(`Theor. Cmp [Da]`)))
    ) |>
    dplyr::group_by(`Cmp Name`, `Theor. Prot. [Da]`, `Peak Signal [Da]`) |>
    dplyr::reframe(
      `Cmp Name` = `Cmp Name`[1],
      `Sample ID` = if (truncate_names) `truncSample_ID`[1] else `Sample ID`[1],
      total_bind = `Tot. Binding [%]`[1],
      mass_stoich = mass_shift_label(
        `Theor. Cmp [Da]`,
        `Bind. Stoich.`,
        species_mass = `Theor. Prot. [Da]`[1],
        multi_species = multi_species
      ),
      relBinding = {
        pref <- `Binding [%]`[Preferred == "TRUE"]
        (if (length(pref) > 0) pref[1] else `Binding [%]`[1]) / 100
      }
    ) |>
    dplyr::select(-`Peak Signal [Da]`, -`Theor. Prot. [Da]`) |>
    dplyr::mutate(
      `Binding [%]` = paste0(sprintf("%.2f", relBinding * 100), "%")
    )

  # Unbound slice per proteoform, splitting the unbound remainder by the share
  # each apo peak holds of the total unbound signal
  unbound_rel <- 1 - tbl$`Tot. Binding [%]`[1] / 100
  if (nrow(species) > 0 && unbound_rel > 0) {
    shares <- species$prot_intensity / sum(species$prot_intensity)
    cmp_table <- rbind(
      cmp_table,
      data.frame(
        "Cmp Name" = "Unbound",
        "Sample ID" = "Unbound",
        total_bind = 100 - tbl$`Tot. Binding [%]`[1],
        mass_stoich = unbound_label(species$theor_prot, multi_species),
        relBinding = unbound_rel * shares,
        "Binding [%]" = paste0(
          sprintf("%.2f", unbound_rel * shares * 100),
          "%"
        ),
        check.names = FALSE
      )
    )
  }

  colors <- colors %||%
    key_colors(
      key %||% color_key(hits_summary),
      color_variable,
      if (color_variable == "Compounds") {
        unique(as.character(cmp_table$`Cmp Name`))
      } else {
        unique(as.character(cmp_table$`Sample ID`))
      },
      theme = theme,
      trunc = truncate_names
    )

  if (color_variable == "Compounds") {
    cmp_table$color <- colors[match(cmp_table$`Cmp Name`, names(colors))]
  } else {
    cmp_table$color <- colors[match(cmp_table$`Sample ID`, names(colors))]
  }
  cmp_table$color[cmp_table$`Cmp Name` == "Unbound"] <- status_colors(
    theme
  )$unbound

  font_color <- if (theme == "light") "black" else "white"

  plotly::plot_ly(
    data = cmp_table,
    labels = ~mass_stoich,
    values = ~relBinding,
    sort = FALSE,
    type = 'pie',
    hole = 0.4,
    text = ~`Binding [%]`,
    texttemplate = "%{label}<br>%{text}",
    textposition = 'outside',
    hovertemplate = ~ paste0(
      "<span style='opacity: 0.8'>Compound:</span> <b>",
      `Cmp Name`,
      "</b><br>",
      "<span style='opacity: 0.8'>Mass Shift:</span> <b>",
      `mass_stoich`,
      "</b><br>",
      "<span style='opacity: 0.8'>Binding [%]:</span> <b>",
      `Binding [%]`,
      "<extra></extra>"
    ),
    outsidetextfont = list(color = font_color, size = 12),
    marker = list(
      colors = ~ I(color),
      line = list(color = '#e5e5e5', width = 1)
    )
  ) |>
    plotly::layout(
      showlegend = FALSE,
      autosize = TRUE,
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      uniformtext = list(minsize = 8, mode = "hide"),
      margin = list(l = 90, r = 90, t = 60, b = 60),
      annotations = list(
        list(
          x = 0.5,
          y = 0.5,
          text = paste0(
            "<b>",
            sprintf("%.2f", cmp_table$total_bind[1]),
            "%</b><br>Bound"
          ),
          xref = "paper",
          yref = "paper",
          xanchor = "center",
          yanchor = "middle",
          showarrow = FALSE,
          font = list(
            size = 15,
            color = font_color
          )
        )
      )
    )
}
