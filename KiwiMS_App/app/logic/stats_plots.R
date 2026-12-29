# app/logic/stats_plots.R

# Statistics and Batch Control plots of the Summary

box::use(
  app /
    logic /
    conversion_colors[
      color_key,
      get_contrast_color,
      key_colors,
      key_order,
      key_tiers,
      key_variable,
    ],
  app / logic / deconvolution_functions[parse_wells, plate_format],
  app / logic / hit_search[is_complex_row],
  app / logic / kinetics_plots[ensure_trace, legend_key_group],
  app /
    logic /
    palette[
      categorical_palette,
      color_alpha,
      empty_well_color,
      ramp_at,
      ramp_colorscale,
      status_colors,
      tier_symbol,
    ],
)

box::use(
  rlang[`%||%`],
)

hex_to_rgba <- function(hex, alpha) {
  rgb <- grDevices::col2rgb(hex)
  sprintf("rgba(%d,%d,%d,%.2f)", rgb[1], rgb[2], rgb[3], alpha)
}

#' @export
stats_histogram <- function(
  hits_summary,
  theme = "light",
  show = "Correct"
) {
  df <- dplyr::distinct(hits_summary, Sample, .keep_all = TRUE)

  # A sample without any protein or complex peak has no value to count
  # (plotly warns about every NA it is handed)
  metric_col <- if (show == "Unmatched") "% Unmatched" else "% Correct"
  df <- df[!is.na(df[[metric_col]]), , drop = FALSE]

  x_col <- df[[metric_col]]
  bin_counts <- tabulate(floor(x_col) + 1L)
  max_count <- if (length(bin_counts) > 0) max(bin_counts) else 1L
  y_dtick <- max(1L, ceiling(max_count / 8))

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

  hex_correct <- status_colors(theme)$correct
  hex_unmatched <- status_colors(theme)$unmatched
  col <- hex_to_rgba(
    if (show == "Unmatched") hex_unmatched else hex_correct,
    0.7
  )
  colb <- hex_to_rgba(
    if (show == "Unmatched") hex_unmatched else hex_correct,
    1
  )

  p <- plotly::plot_ly()
  if (show == "Unmatched") {
    p <- plotly::add_histogram(
      p,
      data = df,
      x = ~`% Unmatched`,
      name = "Unmatched [%]",
      marker = list(color = col, line = list(color = colb, width = 0.5)),
      xbins = list(start = 0, end = 101, size = 1)
    )
  } else {
    p <- plotly::add_histogram(
      p,
      data = df,
      x = ~`% Correct`,
      name = "Correct [%]",
      marker = list(color = col, line = list(color = colb, width = 0.5)),
      xbins = list(start = 0, end = 101, size = 1)
    )
  }
  p |>
    plotly::layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(size = 14, color = font_color),
      legend = list(
        bgcolor = "rgba(0,0,0,0)",
        font = list(color = font_color)
      ),
      xaxis = list(
        title = paste(show, "[%]"),
        range = c(-2, 102),
        color = font_color,
        gridcolor = grid_color,
        zerolinecolor = zeroline_color,
        hoverformat = ".0f"
      ),
      yaxis = list(
        title = "Count",
        color = font_color,
        gridcolor = grid_color,
        zerolinecolor = zeroline_color,
        tick0 = 0,
        dtick = y_dtick,
        hoverformat = "d"
      )
    )
}

# Axis range fitted to the data: 5% of the spread on either side, at least half
# a percentage point so a box of identical values is not stretched over noise
data_axis_range <- function(vals) {
  vals <- vals[is.finite(vals)]
  if (length(vals) == 0) {
    return(c(-5, 105))
  }
  pad <- max(diff(range(vals)) * 0.05, 0.5)
  range(vals) + c(-pad, pad)
}

# Label heights for values on a vertical axis: each label sits at its value
# unless it would come closer than min_gap to a neighbour, in which case the
# crowded labels are spread evenly around their mean value. Order is kept, and
# the labels stay within lower/upper (half a gap from either end)
spread_label_positions <- function(vals, min_gap, lower = -Inf, upper = Inf) {
  n <- length(vals)
  if (n == 0) {
    return(numeric(0))
  }
  ord <- order(vals)
  target <- vals[ord]
  lo <- lower + min_gap / 2
  hi <- upper - min_gap / 2
  # Clusters of neighbouring labels, each placed as one block
  clusters <- as.list(seq_len(n))
  place <- function(idx) {
    k <- length(idx)
    centre <- mean(target[idx])
    first <- centre - (k - 1) * min_gap / 2
    first <- min(max(first, lo), hi - (k - 1) * min_gap)
    first + (seq_len(k) - 1) * min_gap
  }
  repeat {
    pos <- unlist(lapply(clusters, place))
    tops <- cumsum(lengths(clusters))
    gaps <- diff(pos)[tops[-length(tops)]]
    clash <- which(gaps < min_gap - 1e-9)
    if (length(clash) == 0) {
      break
    }
    i <- clash[1]
    clusters[[i]] <- c(clusters[[i]], clusters[[i + 1]])
    clusters[[i + 1]] <- NULL
  }
  out <- numeric(n)
  out[ord] <- pos
  out
}

#' @export
stats_boxplot <- function(
  hits_summary,
  theme = "light",
  show_points = TRUE,
  show = "Correct",
  fit_box = FALSE
) {
  df <- dplyr::distinct(hits_summary, Sample, .keep_all = TRUE)

  # A sample without any protein or complex peak (NA values) is not drawn, and
  # would turn the whisker fences below into NA
  df <- df[
    !is.na(df[[if (show == "Unmatched") "% Unmatched" else "% Correct"]]),
    ,
    drop = FALSE
  ]

  font_color <- if (theme == "light") "black" else "white"
  grid_color <- if (theme == "light") {
    "rgba(0,0,0,0.1)"
  } else {
    "rgba(255,255,255,0.2)"
  }
  dot_border_color <- if (theme == "light") {
    "rgba(0,0,0,0.5)"
  } else {
    "rgba(255,255,255,0.5)"
  }

  hex_base <- if (show == "Unmatched") {
    status_colors(theme)$unmatched
  } else {
    status_colors(theme)$correct
  }
  show_unmatched <- show == "Unmatched"
  show_correct <- show == "Correct"
  box_col <- hex_to_rgba(hex_base, 1)
  box_fill <- hex_to_rgba(hex_base, 0.15)
  box_y <- if (show_unmatched) ~`% Unmatched` else ~`% Correct`
  box_name <- if (show_unmatched) "Unmatched [%]" else "Correct [%]"
  hover_tmpl <- if (show_unmatched) {
    "<b>%{text}</b><br>Unmatched [%]: %{y:.2f}<extra></extra>"
  } else {
    "<b>%{text}</b><br>Correct [%]: %{y:.2f}<extra></extra>"
  }

  # box_half_width = 0.3 gives box width = 0.6, which is exactly 50% of x range c(-0.4, 0.8)
  box_half_width <- 0.3
  metric_vals_bp <- if (show_unmatched) df$`% Unmatched` else df$`% Correct`

  # Pre-compute with R's quantile() for the annotations and box shapes
  q1_bp <- unname(stats::quantile(metric_vals_bp, 0.25, na.rm = TRUE))
  med_bp <- stats::median(metric_vals_bp, na.rm = TRUE)
  mean_bp <- mean(metric_vals_bp, na.rm = TRUE)
  q3_bp <- unname(stats::quantile(metric_vals_bp, 0.75, na.rm = TRUE))
  iqr_bp <- q3_bp - q1_bp
  lo_fence_bp <- min(metric_vals_bp[metric_vals_bp >= q1_bp - 1.5 * iqr_bp])
  hi_fence_bp <- max(metric_vals_bp[metric_vals_bp <= q3_bp + 1.5 * iqr_bp])

  # Box is drawn as layout shapes so Plotly's quartile algorithm is bypassed entirely
  whisk_half <- box_half_width * 0.5
  box_shapes <- list(
    list(
      type = "rect",
      xref = "x",
      yref = "y",
      x0 = -box_half_width,
      x1 = box_half_width,
      y0 = q1_bp,
      y1 = q3_bp,
      fillcolor = box_fill,
      line = list(color = box_col, width = 1.5)
    ),
    list(
      type = "line",
      xref = "x",
      yref = "y",
      x0 = -box_half_width,
      x1 = box_half_width,
      y0 = med_bp,
      y1 = med_bp,
      line = list(color = box_col, width = 2)
    ),
    list(
      type = "line",
      xref = "x",
      yref = "y",
      x0 = -box_half_width,
      x1 = box_half_width,
      y0 = mean_bp,
      y1 = mean_bp,
      line = list(color = box_col, width = 1.5, dash = "dot")
    ),
    list(
      type = "line",
      xref = "x",
      yref = "y",
      x0 = 0,
      x1 = 0,
      y0 = q3_bp,
      y1 = hi_fence_bp,
      line = list(color = box_col, width = 1.5)
    ),
    list(
      type = "line",
      xref = "x",
      yref = "y",
      x0 = -whisk_half,
      x1 = whisk_half,
      y0 = hi_fence_bp,
      y1 = hi_fence_bp,
      line = list(color = box_col, width = 1.5)
    ),
    list(
      type = "line",
      xref = "x",
      yref = "y",
      x0 = 0,
      x1 = 0,
      y0 = lo_fence_bp,
      y1 = q1_bp,
      line = list(color = box_col, width = 1.5)
    ),
    list(
      type = "line",
      xref = "x",
      yref = "y",
      x0 = -whisk_half,
      x1 = whisk_half,
      y0 = lo_fence_bp,
      y1 = lo_fence_bp,
      line = list(color = box_col, width = 1.5)
    )
  )

  # Without Show Points the samples beyond the whiskers are still drawn, as
  # outliers on the box's centre line (Tukey's box plot); the axis spans them,
  # and was left empty below the whisker while they were hidden
  is_outlier <- metric_vals_bp < lo_fence_bp | metric_vals_bp > hi_fence_bp
  pt_idx <- if (show_points) seq_len(nrow(df)) else which(is_outlier)
  if (length(pt_idx) > 0) {
    x_pts <- if (show_points) {
      stats::runif(length(pt_idx), -box_half_width, box_half_width)
    } else {
      rep(0, length(pt_idx))
    }
    p <- plotly::plot_ly(
      type = "scatter",
      mode = "markers",
      x = x_pts,
      y = metric_vals_bp[pt_idx],
      # I(): a single outlier would otherwise go out as a scalar, which the
      # hover showed as a literal "%{text}"
      text = I(df$Sample[pt_idx]),
      customdata = I(df$Sample[pt_idx]),
      hovertemplate = hover_tmpl,
      showlegend = FALSE,
      hoverlabel = list(
        bgcolor = if (theme == "dark") {
          "rgba(50,52,60,0.95)"
        } else {
          "rgba(255,255,255,0.9)"
        },
        bordercolor = if (theme == "dark") {
          "rgba(200,200,200,0.4)"
        } else {
          "rgba(0,0,0,0.2)"
        },
        font = list(
          color = if (theme == "dark") "#ffffff" else "#000000",
          size = 12
        )
      ),
      marker = list(
        color = "rgba(0,0,0,0)",
        size = 8,
        line = list(color = dot_border_color, width = 1.5)
      )
    )
  } else {
    p <- plotly::plot_ly(
      type = "scatter",
      mode = "markers",
      x = numeric(0),
      y = numeric(0),
      showlegend = FALSE,
      hoverinfo = "none"
    )
  }

  # The axis spans the data (box, whiskers and outliers), or with Fit to Box
  # only the whiskers and the mean; the label spacing below is a share of it
  y_range_bp <- if (fit_box && is.finite(lo_fence_bp)) {
    data_axis_range(c(lo_fence_bp, hi_fence_bp, mean_bp))
  } else {
    data_axis_range(metric_vals_bp)
  }

  # Samples the fitted axis leaves out are counted in the margin above or
  # below the plot, so a zoomed box does not pass for the whole data
  off_scale_annots <- list()
  if (fit_box) {
    below <- metric_vals_bp[metric_vals_bp < y_range_bp[1]]
    above <- metric_vals_bp[metric_vals_bp > y_range_bp[2]]
    off_scale_note <- function(vals, side) {
      if (length(vals) == 0) {
        return(NULL)
      }
      list(
        x = 1,
        xref = "paper",
        xanchor = "right",
        y = if (side == "below") 0 else 1,
        yref = "paper",
        yanchor = if (side == "below") "top" else "bottom",
        text = sprintf(
          "%s %d sample%s %s the axis (%s %.2f%%)",
          if (side == "below") "▾" else "▴",
          length(vals),
          if (length(vals) == 1) "" else "s",
          side,
          if (side == "below") "lowest" else "highest",
          if (side == "below") min(vals) else max(vals)
        ),
        showarrow = FALSE,
        font = list(color = font_color, size = 10)
      )
    }
    off_scale_annots <- Filter(
      Negate(is.null),
      list(off_scale_note(below, "below"), off_scale_note(above, "above"))
    )
  }

  # Statistics beside the box, each at the height of the line it describes.
  # Statistics equal at the shown precision share one label ("Median = Q3").
  # Only labels too close to be read apart are moved, and only those get a
  # short connector back to their line.
  stat_vals <- c(Q1 = q1_bp, Median = med_bp, Mean = mean_bp, Q3 = q3_bp)
  stat_vals <- stat_vals[is.finite(stat_vals)]
  stat_txt <- sprintf("%.2f", stat_vals)
  label_groups <- split(names(stat_vals), factor(stat_txt, unique(stat_txt)))
  label_vals <- vapply(
    label_groups,
    function(nm) mean(stat_vals[nm]),
    numeric(1)
  )
  label_text <- vapply(
    names(label_groups),
    function(txt) {
      nm <- label_groups[[txt]]
      if (length(nm) == 4 && diff(range(metric_vals_bp)) < 0.005) {
        sprintf("All values: %s%%", txt)
      } else {
        # A shared label takes two lines: the card can be narrow
        sprintf(
          "%s:%s%s%%",
          paste(nm, collapse = " = "),
          if (length(nm) > 1) "<br>" else " ",
          txt
        )
      }
    },
    character(1)
  )
  min_gap_bp <- (if (any(lengths(label_groups) > 1)) 0.12 else 0.075) *
    diff(y_range_bp)
  label_ys <- spread_label_positions(
    label_vals,
    min_gap = min_gap_bp,
    lower = y_range_bp[1],
    upper = y_range_bp[2]
  )
  moved <- abs(label_ys - label_vals) > 0.1 * min_gap_bp

  # The gap between box and label is in pixels (xshift, pixel-sized shapes),
  # which the image export scales along with the label text. Connectors are
  # shapes rather than annotation arrows, whose tails ran into enlarged text.
  label_shift_px <- 16
  connector_shapes <- unname(Map(
    function(val, lab_y) {
      list(
        type = "line",
        xref = "x",
        yref = "y",
        xsizemode = "pixel",
        xanchor = box_half_width,
        x0 = 1,
        x1 = label_shift_px - 4,
        y0 = val,
        y1 = lab_y,
        line = list(color = hex_to_rgba(hex_base, 0.6), width = 1)
      )
    },
    label_vals[moved],
    label_ys[moved]
  ))

  sa_font <- list(color = font_color, size = 10)
  bp_annots <- unname(Map(
    function(lab_y, txt) {
      list(
        x = box_half_width,
        y = lab_y,
        xref = "x",
        yref = "y",
        xshift = label_shift_px,
        text = txt,
        showarrow = FALSE,
        align = "left",
        xanchor = "left",
        yanchor = "middle",
        font = sa_font
      )
    },
    label_ys,
    label_text
  ))
  bp_annots <- c(bp_annots, off_scale_annots)

  p |>
    plotly::layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(size = 14, color = font_color),
      legend = list(bgcolor = "rgba(0,0,0,0)", font = list(color = font_color)),
      hoverlabel = if (theme == "dark") {
        list(
          bgcolor = "rgba(50,52,60,0.95)",
          bordercolor = "rgba(200,200,200,0.4)",
          font = list(color = "#ffffff", size = 12)
        )
      } else {
        list()
      },
      xaxis = list(
        showticklabels = FALSE,
        color = font_color,
        range = c(-0.4, 0.8),
        gridcolor = "rgba(0,0,0,0)",
        zerolinecolor = "rgba(0,0,0,0)"
      ),
      yaxis = list(
        title = paste(show, "[%]"),
        range = y_range_bp,
        color = font_color,
        gridcolor = grid_color,
        # Now that the axis ends at the data, a zero line would sit on the
        # lower whisker of a box reaching 0%
        zeroline = FALSE,
        hoverformat = ".2f"
      ),
      # The x axis has no labels and the statistics sit inside the plot, so
      # plotly's default margins (80-100 px) would only shrink the box
      margin = list(l = 70, r = 10, t = 20, b = 20),
      annotations = if (length(bp_annots) > 0) bp_annots else NULL,
      shapes = c(box_shapes, connector_shapes)
    )
}

# Whether the entries of a legend go in a row below the plot: few and short
# ones do. More would take the height of the plot, so they are listed beside it.
legend_below <- function(entries) {
  length(entries) <= 10 && sum(nchar(entries) + 6) <= 120
}

#' @export
stats_scatter <- function(
  hits_summary,
  full_scale = FALSE,
  group_by = NULL,
  key = NULL,
  theme = "light",
  show = "Correct",
  # Points are moved by up to this much, so that equal ones show
  jitter = 0.6
) {
  metric_col <- if (show == "Unmatched") "% Unmatched" else "% Correct"
  metric_label <- if (show == "Unmatched") "Unmatched [%]" else "Correct [%]"

  # Every sample with a hit rate. One without any protein or complex peak has
  # no binding; it is drawn at 0 % with an open marker, as its hit rate is what
  # shows it up - most of its spectrum unmatched, e.g. an unexpected mass shift.
  df <- dplyr::distinct(hits_summary, Sample, .keep_all = TRUE)
  df <- df[!is.na(df[[metric_col]]), , drop = FALSE]
  df$.unmeasured <- is.na(df$`Total % Binding`)
  df$`Total % Binding` <- ifelse(
    df$.unmeasured,
    0,
    df$`Total % Binding` * 100
  )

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
  dot_border_color <- if (theme == "light") {
    "rgba(0,0,0,0.5)"
  } else {
    "rgba(255,255,255,0.5)"
  }

  metric_vals <- df[[metric_col]]
  correct_mean <- mean(metric_vals, na.rm = TRUE)
  correct_sd <- stats::sd(metric_vals, na.rm = TRUE)
  correct_upper <- correct_mean + correct_sd
  correct_lower <- correct_mean - correct_sd
  show_sd <- !is.na(correct_sd) && correct_sd >= 0.005

  y_range <- if (full_scale) {
    c(-5, 105)
  } else {
    pad <- max(
      (max(metric_vals, na.rm = TRUE) - min(metric_vals, na.rm = TRUE)) *
        0.08,
      3
    )
    c(
      max(-5, floor(min(metric_vals, na.rm = TRUE) - pad)),
      min(105, ceiling(max(metric_vals, na.rm = TRUE) + pad))
    )
  }

  group_by <- if (
    is.null(group_by) || !nzchar(group_by) || !group_by %in% names(df)
  ) {
    if ("Protein" %in% names(df)) "Protein" else names(df)[1]
  } else {
    group_by
  }

  df <- df[!is.na(df[[group_by]]), ]
  key <- key %||% color_key(hits_summary)
  groups <- as.character(key_order(key, group_by, unique(df[[group_by]])))
  df[[group_by]] <- as.character(df[[group_by]])
  color_map <- key_colors(key, group_by, groups, theme = theme)
  # Past the twelfth colour the marker shape tells groups apart
  symbol_map <- tier_symbol(key_tiers(key, group_by, groups))
  names(symbol_map) <- groups

  p <- plotly::plot_ly()
  for (grp in groups) {
    sub_df <- dplyr::filter(df, .data[[group_by]] == grp)
    sub_df <- sub_df |>
      dplyr::mutate(
        x_plot = `Total % Binding` + stats::runif(dplyr::n(), -jitter, jitter),
        y_plot = .data[[metric_col]] + stats::runif(dplyr::n(), -jitter, jitter),
        tooltip = paste0(
          Sample,
          "<br>",
          "Tot. Binding [%]: ",
          ifelse(
            .unmeasured,
            "N/A (no protein or complex peak)",
            round(`Total % Binding`, 2)
          ),
          "<br>",
          metric_label,
          ": ",
          round(.data[[metric_col]], 2)
        )
      )
    p <- plotly::add_markers(
      p,
      data = sub_df,
      x = ~x_plot,
      y = ~y_plot,
      name = grp,
      showlegend = TRUE,
      customdata = I(sub_df$Sample),
      text = I(sub_df$tooltip),
      hovertemplate = "%{text}<extra></extra>",
      marker = list(
        color = color_map[[grp]],
        # Per point only where the group has an open one
        symbol = if (any(sub_df$.unmeasured)) {
          I(ifelse(
            sub_df$.unmeasured,
            paste0(symbol_map[[grp]], "-open"),
            symbol_map[[grp]]
          ))
        } else {
          symbol_map[[grp]]
        },
        size = 8,
        opacity = 0.8,
        line = list(
          color = dot_border_color,
          width = if (any(sub_df$.unmeasured)) {
            I(ifelse(sub_df$.unmeasured, 2, 1))
          } else {
            1
          }
        )
      )
    )
  }

  # Key to the open markers, only when there are some
  if (any(df$.unmeasured)) {
    p <- plotly::add_markers(
      p,
      x = list(NA),
      y = list(NA),
      name = "No protein or complex peak",
      showlegend = TRUE,
      hoverinfo = "skip",
      marker = list(
        color = font_color,
        symbol = "circle-open",
        size = 8,
        line = list(width = 2)
      )
    )
  }

  ref_color <- if (theme == "light") {
    "rgba(0,0,0,0.7)"
  } else {
    "rgba(255,255,255,0.7)"
  }
  sd_color <- if (theme == "light") {
    "rgba(0,0,0,0.7)"
  } else {
    "rgba(255,255,255,0.7)"
  }

  legend_names <- c(groups, if (any(df$.unmeasured)) "No protein or complex peak")
  below <- legend_below(legend_names)
  # First-draw estimate of the labels plus the legend beside the plot;
  # stat_margin_js measures
  stat_margin_guess <- 90 + if (below) 0 else 7 * max(nchar(legend_names), 1) + 40

  # No groups left (e.g. no sample has a value for the metric)
  ensure_trace(p) |>
    plotly::layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(size = 14, color = font_color),
      showlegend = TRUE,
      # The legend below the plot, or at the figure's right edge with the
      # Mean / SD labels in the gap between it and the plot area (margin sized
      # by stat_margin_js)
      legend = c(
        list(
          title = list(
            text = paste0(group_by, "  "),
            # On the left plotly leaves it out when it wraps the row
            side = if (below) "top",
            font = list(color = font_color)
          ),
          bgcolor = "rgba(0,0,0,0)",
          font = list(color = font_color, size = if (below) 12 else 14)
        ),
        if (below) {
          list(
            orientation = "h",
            xref = "container",
            x = 0.5,
            xanchor = "center",
            yref = "container",
            y = 0,
            yanchor = "bottom"
          )
        } else {
          list(xref = "container", x = 1, xanchor = "right")
        }
      ),
      margin = list(r = stat_margin_guess),
      xaxis = list(
        title = "Tot. Binding [%]",
        color = font_color,
        gridcolor = grid_color,
        zerolinecolor = zeroline_color,
        hoverformat = ".2f"
      ),
      yaxis = list(
        title = metric_label,
        range = y_range,
        color = font_color,
        gridcolor = grid_color,
        zerolinecolor = zeroline_color,
        hoverformat = ".2f"
      ),
      shapes = c(
        list(list(
          type = "line",
          x0 = 0,
          x1 = 1,
          xref = "paper",
          y0 = correct_mean,
          y1 = correct_mean,
          line = list(color = ref_color, width = 1.5, dash = "dash")
        )),
        if (show_sd) {
          list(
            list(
              type = "line",
              x0 = 0,
              x1 = 1,
              xref = "paper",
              y0 = correct_upper,
              y1 = correct_upper,
              line = list(color = sd_color, width = 1, dash = "dot")
            ),
            list(
              type = "line",
              x0 = 0,
              x1 = 1,
              xref = "paper",
              y0 = correct_lower,
              y1 = correct_lower,
              line = list(color = sd_color, width = 1, dash = "dot")
            )
          )
        } else {
          list()
        }
      ),
      # Outside the plot area, so they never cover a point
      annotations = c(
        list(list(
          x = 1,
          xref = "paper",
          xshift = 4,
          y = correct_mean,
          yref = "y",
          text = sprintf("<b>Mean</b> %.2f%%", correct_mean),
          showarrow = FALSE,
          xanchor = "left",
          yanchor = "middle",
          font = list(color = font_color, size = 11)
        )),
        if (show_sd) {
          list(
            list(
              x = 1,
              xref = "paper",
              xshift = 4,
              y = correct_upper,
              yref = "y",
              text = sprintf("+1 SD %.2f%%", correct_upper),
              showarrow = FALSE,
              xanchor = "left",
              yanchor = "bottom",
              font = list(color = font_color, size = 10)
            ),
            list(
              x = 1,
              xref = "paper",
              xshift = 4,
              y = correct_lower,
              yref = "y",
              text = sprintf("−1 SD %.2f%%", correct_lower),
              showarrow = FALSE,
              xanchor = "left",
              yanchor = "top",
              font = list(color = font_color, size = 10)
            )
          )
        } else {
          list()
        }
      )
    ) |>
    htmlwidgets::onRender(group_highlight_js) |>
    htmlwidgets::onRender(stat_margin_js)
}

# Sizes the right margin of stats_scatter() to hold the Mean / SD labels and
# a legend beside the plot, measured once drawn (0 while the tab is hidden, so
# it waits for the next draw).
stat_margin_js <- "
function(el) {
  var fit = function() {
    var leg = el.querySelector('.legend');
    var notes = el.querySelectorAll('.annotation');
    var below = (el.layout.legend || {}).orientation === 'h';
    var lw = leg && !below ? leg.getBBox().width : 0;
    var aw = 0;
    notes.forEach(function(n) { aw = Math.max(aw, n.getBBox().width); });
    if (!aw) return;
    var r = Math.ceil(lw + aw + 4);
    if (Math.abs((el.layout.margin && el.layout.margin.r || 0) - r) > 1) {
      Plotly.relayout(el, {'margin.r': r});
    }
  };
  el.on('plotly_afterplot', fit);
  fit();
}
"

# Fades every other group while a point is hovered, so a group stays easy to
# pick out when the colours repeat. Opacity only: the traces stay as built.
group_highlight_js <- "
function(el) {
  var base = null;
  el.on('plotly_hover', function(d) {
    if (!d || !d.points || !d.points.length || el.data.length < 2) return;
    if (base === null) {
      base = el.data.map(function(t) {
        return (t.marker && t.marker.opacity !== undefined) ? t.marker.opacity : 1;
      });
    }
    var cn = d.points[0].curveNumber;
    Plotly.restyle(el, {'marker.opacity': base.map(function(o, i) {
      return i === cn ? 1 : 0.12;
    })});
  });
  el.on('plotly_unhover', function() {
    if (base !== null) Plotly.restyle(el, {'marker.opacity': base});
  });
}
"

#' @export
stats_violin <- function(
  hits_summary,
  group_by = "Protein",
  theme = "light",
  key = NULL,
  show_points = FALSE,
  show = "Correct"
) {
  metric_col <- if (show == "Unmatched") "% Unmatched" else "% Correct"
  metric_label <- if (show == "Unmatched") "Unmatched [%]" else "Correct [%]"
  hover_label <- if (show == "Unmatched") "Unmatched [%]" else "Correct [%]"

  # A sample without any protein or complex peak (NA value) is not drawn
  df <- dplyr::distinct(hits_summary, Sample, .keep_all = TRUE)
  df <- df[!is.na(df[[metric_col]]), , drop = FALSE]
  df[[group_by]] <- ifelse(
    is.na(df[[group_by]]),
    "Unknown",
    as.character(df[[group_by]])
  )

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
  dot_border_color <- if (theme == "light") {
    "rgba(0,0,0,0.5)"
  } else {
    "rgba(255,255,255,0.5)"
  }

  y_range <- NULL
  # Autoscale would stretch a float-noise spread across the whole axis
  y_vals <- df[[metric_col]]
  if (length(y_vals) > 0 && diff(range(y_vals)) < 0.01) {
    y_range <- mean(range(y_vals)) + c(-1, 1)
  }

  # Groups in key order, the ones without a value ("Unknown") last and muted
  key <- key %||% color_key(hits_summary)
  groups <- unique(df[[group_by]])
  known <- groups[groups != "Unknown"]
  groups <- c(key_order(key, group_by, known), groups[groups == "Unknown"])
  color_map <- key_colors(
    key,
    group_by,
    ifelse(groups == "Unknown", NA, groups),
    theme = theme
  )
  names(color_map) <- groups

  p <- plotly::plot_ly()
  for (i in seq_along(groups)) {
    grp <- groups[[i]]
    cat_idx <- i - 1L
    sub_df <- dplyr::filter(df, .data[[group_by]] == grp)
    col <- hex_to_rgba(color_map[[grp]], 1)
    col_f <- hex_to_rgba(color_map[[grp]], 0.2)
    grp_sd <- stats::sd(sub_df[[metric_col]], na.rm = TRUE)
    # Under three samples there are no quartiles to show: Plotly would
    # interpolate a box body between the two values, over a range that holds
    # no sample at all (90 % and 112 % give a box from 95.5 % to 106.5 %)
    is_degenerate <- nrow(sub_df) < 3 || is.na(grp_sd) || grp_sd < 0.005
    hover_tmpl_v <- paste0(
      "<b>%{text}</b><br>",
      hover_label,
      ": %{y:.2f}<extra></extra>"
    )
    if (is_degenerate) {
      # Single-member groups stay centered; multi-member degenerate groups get jitter
      x_jit <- if (nrow(sub_df) == 1) {
        cat_idx
      } else {
        cat_idx + stats::runif(nrow(sub_df), -0.25, 0.25)
      }
      p <- plotly::add_trace(
        p,
        type = "scatter",
        mode = "markers",
        x = x_jit,
        y = sub_df[[metric_col]],
        text = I(sub_df$Sample),
        customdata = I(sub_df$Sample),
        hovertemplate = hover_tmpl_v,
        name = grp,
        showlegend = FALSE,
        marker = list(
          color = col,
          size = 8,
          opacity = 0.9,
          line = list(color = dot_border_color, width = 1)
        )
      )
    } else {
      # Box shape: visual only, excluded from hit detection. A box ends at
      # real quartiles/extremes, so it never suggests values the data has
      # not got (a smoothed violin tail ran past 100 % Correct).
      p <- suppressWarnings(plotly::add_trace(
        p,
        data = sub_df,
        type = "box",
        x = rep(cat_idx, nrow(sub_df)),
        y = sub_df[[metric_col]],
        name = grp,
        hoverinfo = "skip",
        fillcolor = col_f,
        line = list(color = col, width = 1),
        boxmean = TRUE,
        # Outliers come as their own scatter trace below: a box point would
        # inherit this trace's hoverinfo = "skip" and be dead to hover/click
        boxpoints = FALSE,
        showlegend = FALSE
      ))
      if (!show_points) {
        # Without the point overlay these are the only thing left drawing a
        # far-off value; same fences Plotly ends the whiskers at
        v <- sub_df[[metric_col]]
        q <- unname(stats::quantile(v, c(0.25, 0.75), na.rm = TRUE))
        fence <- 1.5 * (q[[2]] - q[[1]])
        out <- which(v < q[[1]] - fence | v > q[[2]] + fence)
        if (length(out) > 0) {
          p <- plotly::add_trace(
            p,
            type = "scatter",
            mode = "markers",
            x = rep(cat_idx, length(out)),
            y = v[out],
            text = I(sub_df$Sample[out]),
            customdata = I(sub_df$Sample[out]),
            hovertemplate = hover_tmpl_v,
            name = grp,
            showlegend = FALSE,
            marker = list(
              color = col,
              size = 8,
              opacity = 0.9,
              line = list(color = dot_border_color, width = 1)
            )
          )
        }
      }
      if (show_points) {
        # Scatter: manually jittered — visual AND hit targets
        x_jit <- cat_idx + stats::runif(nrow(sub_df), -0.25, 0.25)
        p <- plotly::add_trace(
          p,
          type = "scatter",
          mode = "markers",
          x = x_jit,
          y = sub_df[[metric_col]],
          text = sub_df$Sample,
          customdata = sub_df$Sample,
          hovertemplate = hover_tmpl_v,
          showlegend = FALSE,
          marker = list(
            color = col,
            size = 7,
            opacity = 0.9,
            line = list(color = dot_border_color, width = 1)
          )
        )
      }
    }
  }

  # No groups when no sample has a value for the metric
  ensure_trace(p) |>
    plotly::layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(size = 14, color = font_color),
      xaxis = list(
        title = group_by,
        tickmode = "array",
        tickvals = as.list(seq_along(groups) - 1L),
        ticktext = as.list(groups),
        range = c(-0.5, length(groups) - 0.5),
        color = font_color,
        gridcolor = grid_color,
        zeroline = FALSE
      ),
      yaxis = list(
        title = metric_label,
        range = y_range,
        color = font_color,
        gridcolor = grid_color,
        zerolinecolor = zeroline_color,
        hoverformat = ".2f"
      )
    )
}

# batch_plate_heatmap(): Interactive well plate heatmap for batch control ----
#' @export
batch_plate_heatmap <- function(
  hits_summary,
  variable = "Total % Binding",
  key = NULL,
  scale_mode = "minmax",
  theme = "light"
) {
  # Only Total % Binding is stored as 0-1 fraction; % Correct / % Unmatched are 0-100
  fraction_vars <- c("Total % Binding")
  pct_vars <- c("Total % Binding", "% Correct", "% Unmatched")
  numeric_vars <- c("Total % Binding", "% Correct", "% Unmatched")
  # Continuous fill of each numeric variable; the others (compound, protein,
  # concentration, time) take the result's fixed colours
  numeric_ramps <- c(
    "Total % Binding" = "binding",
    "% Correct" = "correct",
    "% Unmatched" = "unmatched"
  )
  key <- key %||% color_key(hits_summary)

  font_color <- if (theme == "light") "black" else "white"
  paper_bg <- if (theme == "light") "#f0f0f5" else "#23252e"
  tile_bg <- empty_well_color(theme)

  df <- dplyr::distinct(hits_summary, Sample, .keep_all = TRUE)
  # Concentration and time columns carry their unit in the name
  if (variable %in% c("Concentration", "Time") && !variable %in% names(df)) {
    unit_col <- names(df)[startsWith(names(df), paste0(variable, " ["))][1]
    if (!is.na(unit_col)) {
      df[[variable]] <- df[[unit_col]]
    }
  }
  if (!variable %in% names(df)) {
    return(ensure_trace(plotly::plotly_empty()))
  }

  if (
    !"Well" %in% names(df) ||
      all(is.na(df[["Well"]])) ||
      all(trimws(as.character(df[["Well"]])) %in% c("", "NA", "N/A"))
  ) {
    return(ensure_trace(plotly::plotly_empty()))
  }

  # Classify each sample's well state. Evaluated over all rows of a sample
  # rather than its first one: a sample contributes one row per compound and
  # per protein species, and a row without an adduct is no binding event.
  prot_seen <- tapply(
    !is.na(hits_summary$`Measured Mw Protein [Da]`),
    hits_summary$Sample,
    any
  )
  cmp_seen <- tapply(
    is_complex_row(hits_summary),
    hits_summary$Sample,
    any
  )
  # as.logical() drops the 1D-array dim from tapply(); case_when() rejects arrays
  no_prot_flag <- as.logical(!prot_seen[df$Sample] & !cmp_seen[df$Sample])
  no_hit_flag <- as.logical(prot_seen[df$Sample] & !cmp_seen[df$Sample])
  well_state <- dplyr::case_when(
    no_prot_flag ~ "no_prot",
    no_hit_flag ~ "no_hit",
    TRUE ~ "normal"
  )

  raw_vals <- df[[variable]]
  is_numeric_var <- variable %in% numeric_vars

  cat_levels <- NULL
  if (!is_numeric_var) {
    cat_levels <- as.character(key_order(
      key,
      variable,
      unique(stats::na.omit(as.character(raw_vals)))
    ))
    values <- as.numeric(factor(as.character(raw_vals), levels = cat_levels))
    display_vals <- as.character(raw_vals)
  } else {
    values <- as.numeric(raw_vals)
    if (variable %in% fraction_vars) {
      values <- values * 100
    }
    # No-hit wells have 0 binding for numeric variables
    values[no_hit_flag & is.na(values)] <- 0
    display_vals <- if (variable %in% pct_vars) {
      sprintf("%.2f%%", values)
    } else {
      sprintf("%.2f", values)
    }
  }

  # Normalize well IDs: "A01" → "A1", "B12" → "B12" (as the deconvolution's
  # Sample Distribution reads them)
  norm_wells <- parse_wells(df[["Well"]])$well_id

  data <- data.frame(
    well_id = norm_wells,
    value = values,
    display = display_vals,
    sample = df[["Sample"]],
    well_state = well_state,
    stringsAsFactors = FALSE
  )

  rows <- LETTERS[1:16]
  cols <- 1:24
  plate_layout <- expand.grid(
    row = rows,
    col = cols,
    stringsAsFactors = FALSE
  ) |>
    dplyr::mutate(well_id = paste0(row, col))
  plate_data <- dplyr::left_join(plate_layout, data, by = "well_id")

  z_mat <- matrix(
    NA_real_,
    nrow = 16,
    ncol = 24,
    dimnames = list(rows, as.character(cols))
  )
  text_mat <- matrix(
    "",
    nrow = 16,
    ncol = 24,
    dimnames = list(rows, as.character(cols))
  )
  presence_mat <- matrix(
    FALSE,
    nrow = 16,
    ncol = 24,
    dimnames = list(rows, as.character(cols))
  )
  no_prot_col_vals <- integer(0)
  no_prot_row_vals <- character(0)
  no_hit_col_vals <- integer(0)
  no_hit_row_vals <- character(0)

  for (r in rows) {
    for (c in cols) {
      wid <- paste0(r, c)
      d <- plate_data[plate_data$well_id == wid, ]
      ws <- if (!is.na(d$well_state[1])) d$well_state[1] else "empty"

      if (ws != "empty") {
        presence_mat[r, as.character(c)] <- TRUE
      }

      if (!is.na(d$value[1])) {
        if (ws != "no_prot") {
          z_mat[r, as.character(c)] <- d$value[1]
        }
        hover_txt <- paste0(
          "Well: ",
          wid,
          "<br>Sample: ",
          d$sample[1],
          "<br>",
          variable,
          ": ",
          d$display[1]
        )
        if (ws == "no_prot") {
          hover_txt <- paste0(hover_txt, "<br>No protein peak detected")
          no_prot_col_vals <- c(no_prot_col_vals, c)
          no_prot_row_vals <- c(no_prot_row_vals, r)
        } else if (ws == "no_hit") {
          hover_txt <- paste0(hover_txt, "<br>No compound binding")
          no_hit_col_vals <- c(no_hit_col_vals, c)
          no_hit_row_vals <- c(no_hit_row_vals, r)
        }
        text_mat[r, as.character(c)] <- hover_txt
      } else if (ws == "no_prot") {
        hover_txt <- paste0(
          "Well: ",
          wid,
          "<br>Sample: ",
          d$sample[1],
          "<br>No protein peak detected"
        )
        text_mat[r, as.character(c)] <- hover_txt
        no_prot_col_vals <- c(no_prot_col_vals, c)
        no_prot_row_vals <- c(no_prot_row_vals, r)
      } else if (ws == "no_hit") {
        hover_txt <- paste0(
          "Well: ",
          wid,
          "<br>Sample: ",
          d$sample[1],
          "<br>No compound binding"
        )
        text_mat[r, as.character(c)] <- hover_txt
        no_hit_col_vals <- c(no_hit_col_vals, c)
        no_hit_row_vals <- c(no_hit_row_vals, r)
      } else {
        text_mat[r, as.character(c)] <- paste0("Well: ", wid, "<br>Empty")
      }
    }
  }

  # The whole plate the wells belong to, 96 or 384 wells (plate_format(), as
  # the deconvolution's Sample Distribution), with all its row and column
  # labels. Cropping to the occupied wells drew a single row for a run that
  # used only a few wells.
  has_empty_in_rect <- FALSE
  if (any(presence_mat)) {
    format <- plate_format(data$well_id)
    row_range <- format$rows
    col_range <- format$cols
    display_rows <- rows[row_range]
    display_cols <- cols[col_range]
    z_mat <- z_mat[row_range, col_range, drop = FALSE]
    text_mat <- text_mat[row_range, col_range, drop = FALSE]
    has_empty_in_rect <- any(!presence_mat[row_range, col_range])
    keep_np <- no_prot_row_vals %in%
      display_rows &
      no_prot_col_vals %in% display_cols
    no_prot_row_vals <- no_prot_row_vals[keep_np]
    no_prot_col_vals <- no_prot_col_vals[keep_np]
    keep_nh <- no_hit_row_vals %in%
      display_rows &
      no_hit_col_vals %in% display_cols
    no_hit_row_vals <- no_hit_row_vals[keep_nh]
    no_hit_col_vals <- no_hit_col_vals[keep_nh]
    rows <- display_rows
    cols <- display_cols
  }

  tick_vals <- NULL
  tick_text <- NULL

  if (is_numeric_var) {
    full_scale <- variable %in% pct_vars && scale_mode == "min100"
    zmin <- if (full_scale) 0 else min(z_mat, na.rm = TRUE)
    zmax <- if (full_scale) 100 else max(z_mat, na.rm = TRUE)
    if (!is.finite(zmin) || !is.finite(zmax)) {
      zmin <- 0
      zmax <- 1
    } else if (zmin == zmax) {
      # One value in all wells: a scale that has it
      zmin <- if (variable %in% pct_vars) 0 else zmin - 1
      zmax <- if (variable %in% pct_vars) 100 else zmax + 1
    }
    cs <- ramp_colorscale(numeric_ramps[[variable]], theme)
    show_scale <- TRUE
    cb_title <- variable
  } else {
    n_cats <- length(cat_levels)
    pal <- unname(key_colors(key, variable, cat_levels, theme = theme))
    zmin <- 1
    zmax <- max(n_cats, 2)
    show_scale <- FALSE
    cb_title <- variable
  }

  # The well states go in a row under the plate (legend2), after the levels
  # when these are few, or the colorbar. Beside the plate only many levels take
  # room.
  levels_below <- !is_numeric_var && legend_below(cat_levels)
  has_well_states <- length(no_prot_row_vals) > 0 ||
    length(no_hit_row_vals) > 0 ||
    has_empty_in_rect

  # Rows by their position (1 = A), labelled by letter: plotly keeps the
  # tiles square (scaleanchor) only between axes of the same type, and a
  # category axis of row letters against the linear columns stretched the
  # tiles to the card's shape
  row_pos <- seq_along(rows)
  big_plate <- length(cols) > 12

  # Text for the tiles of a Batch Control card, about 25 px on a 96-well and
  # 12 px on a 384-well plate (the marks follow the tiles, being in plate units)
  label_size <- if (big_plate) 8 else 10
  tick_size <- if (big_plate) 10 else 12
  x_ticks <- if (big_plate) cols[cols %% 2 == 1] else cols
  tile_codes <- NULL

  # Every well as a tile underneath, in the colour of the "Empty" legend chip,
  # so an empty well looks like a well and the whole plate reads as one (as
  # the deconvolution's Sample Distribution); the gaps between the tiles show
  # the card through. Empty wells used to merge into one grey block.
  tile_gap <- if (big_plate) 2 else 3
  empty_plate <- plotly::plot_ly() |>
    plotly::add_trace(
      type = "heatmap",
      z = matrix(0, nrow = length(rows), ncol = length(cols)),
      x = cols,
      y = row_pos,
      colorscale = list(list(0, tile_bg), list(1, tile_bg)),
      showscale = FALSE,
      xgap = tile_gap,
      ygap = tile_gap,
      hoverinfo = "skip"
    )

  if (is_numeric_var) {
    p <- plotly::add_trace(
      empty_plate,
      z = z_mat,
      x = cols,
      y = row_pos,
      type = "heatmap",
      colorscale = cs,
      showscale = show_scale,
      zmin = zmin,
      zmax = zmax,
      xgap = tile_gap,
      ygap = tile_gap,
      text = text_mat,
      hoverinfo = "text",
      # Under the plate, which has the whole width of the card
      # (static/js/plate_heatmap.js fits its place and length to the plate)
      colorbar = list(
        orientation = "h",
        tickfont = list(color = font_color, size = 11),
        outlinecolor = font_color,
        outlinewidth = 0,
        thickness = 12,
        x = 0.35,
        xanchor = "left",
        xpad = 0,
        y = -0.03,
        yanchor = "top",
        ypad = 0,
        len = 0.45
      )
    )
  } else {
    # Labels on the tiles once colour alone no longer tells the levels apart:
    # past the categorical colours a number, named in the legend; concentrations
    # and times by their value, when that is short enough for a tile (a
    # 96-well one: a 384-well tile holds a number, not a value of four digits)
    ordered_var <- key_variable(variable) %in% c("concentration", "time")
    if (n_cats > 0) {
      if (!ordered_var && n_cats > length(categorical_palette$light)) {
        tile_codes <- as.character(seq_len(n_cats))
      } else if (
        ordered_var &&
          !big_plate &&
          n_cats > 8 &&
          all(nchar(cat_levels) <= 4)
      ) {
        tile_codes <- cat_levels
      }
    }
    legend_names <- if (!is.null(tile_codes) && !ordered_var) {
      paste0(tile_codes, " · ", cat_levels)
    } else {
      cat_levels
    }

    # The plate in a faded grey underneath. It carries the hover text and the
    # clicks, and shows where a level is hidden from the legend.
    faded <- color_alpha(status_colors(theme)$muted, 0.3)
    p <- plotly::add_trace(
      empty_plate,
      z = ifelse(is.na(z_mat), NA_real_, 1),
      x = cols,
      y = row_pos,
      type = "heatmap",
      colorscale = list(list(0, faded), list(1, faded)),
      showscale = FALSE,
      xgap = tile_gap,
      ygap = tile_gap,
      text = text_mat,
      hoverinfo = "text"
    )

    # One trace per level, in a legend group with its legend chip: a click on
    # the chip hides the level's wells, a double click shows them alone
    for (i in seq_len(n_cats)) {
      group <- paste0("level-", i)
      is_level <- !is.na(z_mat) & z_mat == i
      p <- p |>
        plotly::add_trace(
          type = "heatmap",
          z = ifelse(is_level, 1, NA_real_),
          x = cols,
          y = row_pos,
          colorscale = list(list(0, pal[i]), list(1, pal[i])),
          showscale = FALSE,
          xgap = tile_gap,
          ygap = tile_gap,
          name = cat_levels[i],
          legendgroup = group,
          legend = if (levels_below) "legend2",
          showlegend = FALSE,
          hoverinfo = "skip",
          # A literal template would print on every cell of the trace, the
          # gaps included: the label goes into the level's own cells only
          text = if (!is.null(tile_codes)) ifelse(is_level, tile_codes[i], ""),
          texttemplate = if (!is.null(tile_codes)) "%{text}",
          textfont = list(
            size = label_size,
            color = unname(get_contrast_color(pal[i]))
          ),
          inherit = FALSE
        ) |>
        plotly::add_trace(
          type = "scatter",
          x = min(cols) - 10000,
          y = 1,
          mode = "markers",
          visible = TRUE,
          marker = list(
            symbol = "square",
            color = pal[i],
            size = 10,
            line = list(width = 0)
          ),
          name = legend_names[i],
          legendgroup = group,
          legend = if (levels_below) "legend2",
          showlegend = TRUE,
          inherit = FALSE,
          hoverinfo = "skip",
          legendrank = i,
          legendgrouptitle = if (i == 1 && !levels_below) {
            list(text = cb_title, font = list(color = font_color, size = 12))
          }
        )
    }
  }

  # Well-state marks in black or white, whichever stands out on their tile;
  # a tile without a value shows the light empty-tile grey
  mark_color <- function(row, col) {
    v <- suppressWarnings(as.numeric(z_mat[row, as.character(col)]))
    if (!length(v) || is.na(v)) {
      return(if (theme == "light") "#000000" else "#ffffff")
    }
    tile <- if (is_numeric_var) {
      ramp_at((v - zmin) / (zmax - zmin), numeric_ramps[[variable]], theme)
    } else {
      pal[min(max(1L, as.integer(v)), length(pal))]
    }
    unname(get_contrast_color(tile))
  }

  # The marks in plate units, so they keep to their tile at any card size;
  # sized in pixels for an assumed tile, they spilled over the tiles of a
  # short card and of a 384-well plate. Around a label the ring is wider.
  has_no_prot <- length(no_prot_row_vals) > 0
  mark_width <- if (big_plate) 1.5 else 2
  r_np <- 0.24
  r_nh <- if (is.null(tile_codes)) 0.3 else 0.4
  np_shapes <- if (has_no_prot) {
    unlist(
      lapply(seq_along(no_prot_col_vals), function(i) {
        cx <- no_prot_col_vals[i]
        cy <- which(rows == no_prot_row_vals[i])
        col <- mark_color(no_prot_row_vals[i], cx)
        cross_line <- function(dy) {
          list(
            type = "line",
            xref = "x",
            yref = "y",
            x0 = cx - r_np,
            y0 = cy - dy,
            x1 = cx + r_np,
            y1 = cy + dy,
            line = list(color = col, width = mark_width + 0.5)
          )
        }
        list(cross_line(r_np), cross_line(-r_np))
      }),
      recursive = FALSE
    )
  } else {
    list()
  }
  # A key of the well states in the row under the plate (legend2), with
  # short names: the long ones made the legend beside the plate wide. Each in
  # a group of its own, as a horizontal legend stacks a group's entries.
  well_state_key <- function(p, name, marker, rank) {
    plotly::add_trace(
      p,
      type = "scatter",
      mode = "markers",
      x = min(cols) - 10000,
      y = 1,
      visible = TRUE,
      marker = marker,
      name = name,
      legend = "legend2",
      showlegend = TRUE,
      inherit = FALSE,
      hoverinfo = "skip",
      legendrank = rank,
      legendgroup = legend_key_group(paste0("well_states-", rank))
    )
  }
  # What the numbers of the levels are, as an entry without a mark: plotly
  # leaves a title out when it wraps the row
  if (levels_below && key_variable(variable) %in% c("concentration", "time")) {
    p <- well_state_key(
      p,
      paste0(cb_title, ":"),
      list(size = 1, color = "rgba(0,0,0,0)"),
      rank = 0
    )
  }
  if (has_no_prot) {
    p <- well_state_key(
      p,
      "No Protein",
      list(
        symbol = "x-thin",
        size = 9,
        color = "rgba(0,0,0,0)",
        line = list(color = font_color, width = 2.5)
      ),
      rank = 102
    )
  }

  has_no_hit <- length(no_hit_col_vals) > 0
  nh_shapes <- if (has_no_hit) {
    lapply(seq_along(no_hit_col_vals), function(i) {
      cx <- no_hit_col_vals[i]
      cy <- which(rows == no_hit_row_vals[i])
      list(
        type = "circle",
        xref = "x",
        yref = "y",
        x0 = cx - r_nh,
        y0 = cy - r_nh,
        x1 = cx + r_nh,
        y1 = cy + r_nh,
        fillcolor = "rgba(0,0,0,0)",
        line = list(
          color = mark_color(no_hit_row_vals[i], cx),
          width = mark_width
        )
      )
    })
  } else {
    list()
  }
  if (has_no_hit) {
    p <- well_state_key(
      p,
      "No Binding",
      list(
        symbol = "circle-open",
        size = 9,
        color = font_color,
        line = list(color = font_color, width = 2)
      ),
      rank = 101
    )
  }
  if (has_empty_in_rect) {
    p <- well_state_key(
      p,
      "Empty",
      list(
        symbol = "square",
        size = 10,
        color = tile_bg,
        line = list(color = "rgba(130,132,140,0.6)", width = 1)
      ),
      rank = 103
    )
  }

  show_legend_any <- !is_numeric_var || has_well_states
  # Plot margins, the row labels left and the column labels on top; below,
  # the row of well states
  plate_margin <- list(
    l = if (big_plate) 22 else 26,
    t = 20,
    b = (if (has_well_states || levels_below) 28 else 8) +
      (if (is_numeric_var) 34 else 0)
  )

  p_out <- p |>
    plotly::layout(
      shapes = c(np_shapes, nh_shapes),
      # The colorbar's name, left of it: as its title, plotly took the room
      # off the bar and failed where none was left
      annotations = if (is_numeric_var) {
        list(list(
          text = cb_title,
          showarrow = FALSE,
          xref = "paper",
          yref = "paper",
          x = 0.33,
          xanchor = "right",
          y = -0.03,
          yanchor = "top",
          borderpad = 0,
          font = list(color = font_color, size = 12)
        ))
      },
      dragmode = "zoom",
      showlegend = show_legend_any,
      legend = list(
        # Numbered names ("12 · COM-3818744") a size smaller, they set the
        # width of the legend beside the plate
        font = list(
          color = font_color,
          size = if (is.null(tile_codes)) 11 else 10
        ),
        bgcolor = "rgba(0,0,0,0)",
        y = 1,
        yanchor = "top",
        # Every level is a legend group of its own (chip + tiles); keep
        # them packed like one list
        tracegroupgap = 2
      ),
      legend2 = list(
        orientation = "h",
        font = list(color = font_color, size = 11),
        bgcolor = "rgba(0,0,0,0)",
        x = if (levels_below || is_numeric_var) 0.5 else 0,
        xanchor = if (levels_below || is_numeric_var) "center" else "left",
        y = if (is_numeric_var) -0.15 else 0,
        yanchor = "top",
        itemwidth = 30,
        tracegroupgap = 2
      ),
      hoverlabel = list(
        bgcolor = "rgba(56, 56, 124, 0.86)",
        font = list(size = 14, color = "white"),
        bordercolor = "white"
      ),
      # Square tiles, the plot area shrunk to the plate (as the deconvolution's
      # Sample Distribution) and kept at the top, level with the legend. The
      # 384-well plate labels every other column, its numbers ran together.
      # In the app, plate_heatmap.js takes over the plate's geometry: plotly
      # kept the domain of a first drawing made while the tab was hidden,
      # which left the plate a fraction of its card.
      xaxis = list(
        side = "top",
        tickmode = "array",
        tickvals = x_ticks,
        ticktext = as.character(x_ticks),
        tickfont = list(color = font_color, size = tick_size),
        tickangle = 0,
        ticklen = 0,
        showgrid = FALSE,
        zeroline = FALSE,
        automargin = FALSE,
        range = c(min(cols) - 0.5, max(cols) + 0.5),
        constrain = "domain"
      ),
      yaxis = list(
        tickmode = "array",
        tickvals = row_pos,
        ticktext = rows,
        range = c(length(rows) + 0.5, 0.5),
        tickfont = list(color = font_color, size = tick_size),
        ticklen = 0,
        showgrid = FALSE,
        zeroline = FALSE,
        scaleanchor = "x",
        scaleratio = 1,
        constrain = "domain",
        constraintoward = "top",
        automargin = FALSE
      ),
      # Room under the plate for half of the last row's label, which plotly
      # hid once the plate filled the plot's height
      margin = list(
        t = plate_margin$t,
        r = 0,
        b = plate_margin$b,
        l = plate_margin$l
      ),
      # The empty wells are tiles of their own now (empty_plate), so the gaps
      # between all tiles show the card
      plot_bgcolor = "rgba(0,0,0,0)",
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    plotly::config(
      displayModeBar = "hover",
      scrollZoom = FALSE,
      modeBarButtons = list(list(
        "zoom2d",
        "toImage",
        "autoScale2d",
        "resetScale2d",
        "zoomIn2d",
        "zoomOut2d"
      )),
      toImageButtonOptions = list(
        filename = paste0(Sys.Date(), "_Batch_Heatmap")
      )
    )
  # A no-op where the script is not loaded (an exported HTML page): there the
  # constraints above size the plate, drawn once at its final size
  htmlwidgets::onRender(
    p_out,
    "function(el, x, data) {
      if (window.kiwiMS_fitPlate) window.kiwiMS_fitPlate(el, data);
    }",
    data = c(list(cols = length(cols), rows = length(rows)), plate_margin)
  )
}
