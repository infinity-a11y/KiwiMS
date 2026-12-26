# app/logic/campaign_plots.R
#
# Comparing compounds across the experiments of a campaign.
#
# A single run's result interface answers "what happened on this plate". These
# answer the campaign's question instead -- "of everything we have tested so
# far, what is worth taking forward" -- which no per-plate view can, because
# the comparison is between plates.
#
# Three views carry most of that weight:
#
#   rank_plot()       compounds ordered by kinact/KI with their confidence
#                     intervals. The triage list.
#   kinact_ki_plot()  kinact against KI on log axes, with lines of constant
#                     kinact/KI running through them. Two compounds of equal
#                     potency sit on the same diagonal while differing by
#                     orders of magnitude in how they got there -- one binds
#                     tightly and reacts slowly, the other the reverse -- and
#                     that distinction decides which is worth optimising.
#                     A ranking alone hides it completely.
#   coverage_plot()   compound against experiment, coloured by maximum
#                     binding. Shows what has been measured, what has been
#                     repeated, and where replicates disagree.
#
# Why kinact/KI and not percent binding: occupancy at a single time and
# concentration is a function of both the incubation and the compound, so it
# ranks compounds differently depending on when the plate was quenched.
# kinact/KI is the second-order rate constant of the whole covalent reaction
# and is the quantity that is comparable between plates run differently. The
# campaign therefore ranks on it wherever a fit exists, and falls back to
# binding only to say that something was tested and did not react.
#
# Everything here takes plain data frames out of the campaign database and
# returns a plotly object. No database access, no Shiny, so each plot can be
# built and checked on its own.

box::use(
  plotly,
  rlang[`%||%`],
  stats[median, setNames],
)

box::use(
  app /
    logic /
    palette[categorical_colors, dark_background, status_colors],
)

# Plot surfaces follow the result interface: transparent, so the card behind
# shows through, with the font and grid colours chosen per theme.
plot_palette <- function(theme = "light") {
  if (identical(theme, "dark")) {
    list(
      font = "#E5E7EB", grid = "#2A2A2E", zero = "#3F3F46",
      surface = dark_background
    )
  } else {
    list(
      font = "#1F2937", grid = "#E5E7EB", zero = "#D1D5DB",
      surface = "transparent"
    )
  }
}

campaign_layout <- function(p, pal, xaxis, yaxis, legend = TRUE, ...) {
  plotly::layout(
    p,
    hovermode = "closest",
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor = "rgba(0,0,0,0)",
    font = list(size = 13, color = pal$font),
    showlegend = legend,
    legend = list(
      bgcolor = "rgba(0,0,0,0)",
      bordercolor = "rgba(0,0,0,0)",
      font = list(color = pal$font)
    ),
    xaxis = xaxis,
    yaxis = yaxis,
    ...
  )
}

campaign_axis <- function(title, pal, extra = list()) {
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

# Every plot has to survive being asked for before any data exists -- a
# campaign is created empty, and the results tab is reachable immediately.
empty_plot <- function(message, pal) {
  plotly::layout(
    plotly::plot_ly(type = "scatter", mode = "markers"),
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor = "rgba(0,0,0,0)",
    xaxis = list(visible = FALSE),
    yaxis = list(visible = FALSE),
    annotations = list(
      list(
        text = message,
        showarrow = FALSE,
        font = list(size = 15, color = pal$font),
        xref = "paper", yref = "paper", x = 0.5, y = 0.5
      )
    )
  )
}

# fmt_sci(): a rate constant as text a chemist reads without counting zeros ----
#' @export
fmt_sci <- function(x, digits = 2) {
  vapply(
    x,
    function(v) {
      if (!is.finite(v)) {
        return("n/a")
      }
      if (v == 0) {
        return("0")
      }
      exponent <- floor(log10(abs(v)))
      if (exponent >= -2 && exponent <= 4) {
        return(formatC(v, format = "fg", digits = digits + 1))
      }
      mantissa <- v / 10^exponent
      sprintf("%.*f\u00d710%s", digits, mantissa, superscript(exponent))
    },
    character(1L)
  )
}

superscript <- function(n) {
  digits <- c("\u2070", "\u00b9", "\u00b2", "\u00b3", "\u2074",
              "\u2075", "\u2076", "\u2077", "\u2078", "\u2079")
  sign <- if (n < 0) "\u207b" else ""
  paste0(sign, paste(digits[as.integer(strsplit(as.character(abs(n)), "")[[1]]) + 1L],
                     collapse = ""))
}

# campaign_ranking(): one row per compound, best estimate across experiments ----
#
# A compound measured on several plates has several estimates. They are
# combined by the median rather than the mean: a single failed fit can be
# orders of magnitude out, and with two or three repeats a mean would follow
# it while the median does not. `n_experiments` and the spread are kept
# alongside so the interface can show how well-supported each number is.
#
# `fits` is the result_kinetics table, optionally joined to experiment.
#' @export
campaign_ranking <- function(fits) {
  if (is.null(fits) || !nrow(fits)) {
    return(ranking_template())
  }

  keys <- paste(fits$protein, fits$compound, sep = "\r")
  split_rows <- split(seq_len(nrow(fits)), keys)

  rows <- lapply(split_rows, function(idx) {
    sub <- fits[idx, , drop = FALSE]
    ratio <- sub$ratio[is.finite(sub$ratio)]
    kinact <- sub$kinact[is.finite(sub$kinact)]
    ki <- sub$ki_m[is.finite(sub$ki_m)]
    binding <- sub$max_binding[is.finite(sub$max_binding)]

    data.frame(
      protein = sub$protein[1],
      compound = sub$compound[1],
      compound_id = if ("compound_id" %in% names(sub)) {
        sub$compound_id[1]
      } else {
        NA_integer_
      },
      n_experiments = nrow(sub),
      n_fits = length(ratio),
      ratio = if (length(ratio)) median(ratio) else NA_real_,
      ratio_min = if (length(ratio)) min(ratio) else NA_real_,
      ratio_max = if (length(ratio)) max(ratio) else NA_real_,
      ratio_se = if (length(ratio) == 1L) sub$ratio_se[is.finite(sub$ratio)][1] else NA_real_,
      kinact = if (length(kinact)) median(kinact) else NA_real_,
      ki_m = if (length(ki)) median(ki) else NA_real_,
      max_binding = if (length(binding)) max(binding) else NA_real_,
      warnings = paste(
        unique(sub$warnings[!is.na(sub$warnings)]),
        collapse = " | "
      ),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  out$warnings[!nzchar(out$warnings)] <- NA_character_
  # Best first; compounds without a fit fall to the bottom but stay listed,
  # because "tested, did not react" is a campaign result.
  out[order(-replace_na(out$ratio, -Inf), -replace_na(out$max_binding, -Inf)), ]
}

replace_na <- function(x, value) {
  x[is.na(x)] <- value
  x
}

ranking_template <- function() {
  data.frame(
    protein = character(0), compound = character(0),
    compound_id = integer(0), n_experiments = integer(0), n_fits = integer(0),
    ratio = numeric(0), ratio_min = numeric(0), ratio_max = numeric(0),
    ratio_se = numeric(0), kinact = numeric(0), ki_m = numeric(0),
    max_binding = numeric(0), warnings = character(0),
    stringsAsFactors = FALSE
  )
}

# rank_plot(): compounds ordered by kinact/KI ----
#
# Horizontal bars, because compound names are long and a vertical axis reads
# them without rotation. The whiskers are the range over experiments where a
# compound was measured more than once, and the bootstrap interval where it
# was measured once -- in both cases "how much would I bet on this order".
#' @export
rank_plot <- function(ranking, theme = "light", top_n = 30) {
  pal <- plot_palette(theme)
  status <- status_colors(theme)

  if (is.null(ranking) || !nrow(ranking)) {
    return(empty_plot("No results in this campaign yet", pal))
  }
  fitted <- ranking[is.finite(ranking$ratio), , drop = FALSE]
  if (!nrow(fitted)) {
    return(empty_plot(
      "No compound in this campaign has a kinact/KI fit yet", pal
    ))
  }

  fitted <- utils::head(fitted[order(-fitted$ratio), , drop = FALSE], top_n)
  # plotly draws the first category at the bottom, so the strongest compound
  # ends up at the top only if the order is reversed here.
  fitted <- fitted[rev(seq_len(nrow(fitted))), , drop = FALSE]

  # A ranking row is one compound against one target, so the same compound
  # appears once per target it was screened against -- and in a campaign with
  # more than one target it is normal for two of its rows to both reach the
  # top. The bar labels are factor levels, and duplicated levels are an error
  # rather than a merge, so a compound that is doing well on two targets would
  # take the whole plot down with it. Name the target only where it is needed
  # to tell two bars apart; a single-target campaign keeps bare compound names.
  label <- fitted$compound
  clash <- label %in% label[duplicated(label)]
  label[clash] <- paste0(label[clash], " (", fitted$protein[clash], ")")
  fitted$label <- factor(label, levels = label)

  lo <- ifelse(
    is.finite(fitted$ratio_min) & fitted$n_fits > 1L,
    fitted$ratio - fitted$ratio_min,
    ifelse(is.finite(fitted$ratio_se), 1.96 * fitted$ratio_se, 0)
  )
  hi <- ifelse(
    is.finite(fitted$ratio_max) & fitted$n_fits > 1L,
    fitted$ratio_max - fitted$ratio,
    ifelse(is.finite(fitted$ratio_se), 1.96 * fitted$ratio_se, 0)
  )

  p <- plotly::plot_ly(
    x = fitted$ratio,
    y = fitted$label,
    type = "bar",
    orientation = "h",
    marker = list(color = categorical_colors(1, theme)),
    error_x = list(
      type = "data",
      symmetric = FALSE,
      array = hi,
      arrayminus = lo,
      color = status$muted,
      thickness = 1.2,
      width = 3
    ),
    hovertemplate = paste0(
      "<b>%{y}</b><br>kinact/KI %{x:.3g} M\u207b\u00b9s\u207b\u00b9",
      "<extra></extra>"
    )
  )

  campaign_layout(
    p,
    pal,
    xaxis = campaign_axis(
      "k<sub>inact</sub>/K<sub>I</sub>  [M\u207b\u00b9 s\u207b\u00b9]",
      pal,
      list(type = "log")
    ),
    yaxis = campaign_axis("", pal, list(automargin = TRUE)),
    legend = FALSE,
    margin = list(l = 10, r = 20, t = 30, b = 40)
  )
}

# kinact_ki_plot(): the plot that separates reactivity from affinity ----
#
# KI on x, kinact on y, both logarithmic. Compounds of equal kinact/KI lie on
# a diagonal of slope 1, so the grey diagonals are iso-potency lines: moving
# along one trades binding affinity for chemical reactivity at constant
# potency, moving between them changes potency. Fragment campaigns usually
# want to move up-left -- more affinity, less intrinsic reactivity, because
# reactivity without affinity is what makes a compound promiscuous.
#
# Only compounds whose fit actually saturated appear: without saturation KI is
# unidentifiable and only the ratio is known, so plotting such a compound
# would place it at an invented KI.
#' @export
kinact_ki_plot <- function(ranking, theme = "light") {
  pal <- plot_palette(theme)
  status <- status_colors(theme)

  if (is.null(ranking) || !nrow(ranking)) {
    return(empty_plot("No results in this campaign yet", pal))
  }
  ok <- is.finite(ranking$kinact) & is.finite(ranking$ki_m) & ranking$ki_m > 0
  pts <- ranking[ok, , drop = FALSE]
  if (!nrow(pts)) {
    return(empty_plot(
      paste(
        "No compound has both k<sub>inact</sub> and K<sub>I</sub> resolved.",
        "<br>A fit that did not saturate gives only k<sub>inact</sub>/K<sub>I</sub>."
      ),
      pal
    ))
  }

  p <- plotly::plot_ly()

  # Iso-potency diagonals, spanning the data with a decade of margin.
  ki_range <- range(pts$ki_m, na.rm = TRUE)
  kinact_range <- range(pts$kinact, na.rm = TRUE)
  x_lo <- 10^(floor(log10(ki_range[1])) - 1)
  x_hi <- 10^(ceiling(log10(ki_range[2])) + 1)
  ratios <- iso_ratios(pts$ratio)

  for (r in ratios) {
    p <- plotly::add_trace(
      p,
      x = c(x_lo, x_hi),
      y = c(r * x_lo, r * x_hi),
      type = "scatter",
      mode = "lines",
      line = list(color = status$muted, width = 1, dash = "dot"),
      hoverinfo = "text",
      text = paste0("k<sub>inact</sub>/K<sub>I</sub> = ", fmt_sci(r)),
      showlegend = FALSE
    )
  }

  p <- plotly::add_trace(
    p,
    x = pts$ki_m,
    y = pts$kinact,
    type = "scatter",
    mode = "markers+text",
    text = pts$compound,
    textposition = "top center",
    textfont = list(size = 10, color = pal$font),
    marker = list(
      size = 11,
      color = categorical_colors(1, theme),
      line = list(width = 1, color = pal$surface)
    ),
    customdata = cbind(pts$compound, fmt_sci(pts$ratio), pts$n_experiments),
    hovertemplate = paste0(
      "<b>%{customdata[0]}</b><br>",
      "K<sub>I</sub> %{x:.3g} M<br>",
      "k<sub>inact</sub> %{y:.3g} s\u207b\u00b9<br>",
      "k<sub>inact</sub>/K<sub>I</sub> %{customdata[1]} M\u207b\u00b9s\u207b\u00b9<br>",
      "%{customdata[2]} experiment(s)<extra></extra>"
    ),
    showlegend = FALSE
  )

  campaign_layout(
    p,
    pal,
    xaxis = campaign_axis(
      "K<sub>I</sub>  [M]", pal,
      list(type = "log", range = log10(c(x_lo, x_hi)))
    ),
    yaxis = campaign_axis(
      "k<sub>inact</sub>  [s\u207b\u00b9]", pal,
      list(
        type = "log",
        range = log10(c(
          10^(floor(log10(kinact_range[1])) - 0.5),
          10^(ceiling(log10(kinact_range[2])) + 0.5)
        ))
      )
    ),
    legend = FALSE
  )
}

# The decades the data actually spans, so the diagonals frame the compounds
# rather than running off the panel.
iso_ratios <- function(ratios) {
  ratios <- ratios[is.finite(ratios) & ratios > 0]
  if (!length(ratios)) {
    return(10^(0:3))
  }
  lo <- floor(log10(min(ratios)))
  hi <- ceiling(log10(max(ratios)))
  10^seq(lo, hi)
}

# coverage_plot(): what has been measured, and whether it agreed ----
#
# Compound against experiment, coloured by the highest binding seen. The point
# is as much the gaps as the colours: a campaign is a grid that fills in, and
# the empty cells are the plan's remaining work.
#' @export
coverage_plot <- function(fits, theme = "light", max_compounds = 60) {
  pal <- plot_palette(theme)

  if (is.null(fits) || !nrow(fits)) {
    return(empty_plot("No experiments registered yet", pal))
  }

  experiments <- unique(fits$experiment)
  compounds <- unique(fits$compound)
  if (length(compounds) > max_compounds) {
    # Keep the compounds that reacted: a campaign of several thousand is
    # unreadable as a grid, and the ones worth looking at are the hits.
    strength <- vapply(
      compounds,
      function(cmp) {
        vals <- fits$max_binding[fits$compound == cmp]
        vals <- vals[is.finite(vals)]
        if (!length(vals)) -Inf else max(vals)
      },
      numeric(1L)
    )
    compounds <- names(sort(strength, decreasing = TRUE))[seq_len(max_compounds)]
    fits <- fits[fits$compound %in% compounds, , drop = FALSE]
  }

  z <- matrix(
    NA_real_,
    nrow = length(compounds),
    ncol = length(experiments),
    dimnames = list(compounds, experiments)
  )
  for (i in seq_len(nrow(fits))) {
    z[fits$compound[i], fits$experiment[i]] <- fits$max_binding[i]
  }

  p <- plotly::plot_ly(
    x = experiments,
    y = compounds,
    z = z,
    type = "heatmap",
    colorscale = "Viridis",
    zmin = 0,
    zmax = 100,
    hoverongaps = FALSE,
    colorbar = list(
      title = list(text = "Max<br>binding %", font = list(color = pal$font)),
      tickfont = list(color = pal$font),
      outlinewidth = 0
    ),
    hovertemplate = paste0(
      "<b>%{y}</b><br>%{x}<br>max binding %{z:.1f} %<extra></extra>"
    )
  )

  campaign_layout(
    p,
    pal,
    xaxis = campaign_axis("", pal, list(automargin = TRUE, tickangle = -40)),
    yaxis = campaign_axis("", pal, list(automargin = TRUE)),
    legend = FALSE,
    margin = list(l = 10, r = 10, t = 30, b = 60)
  )
}

# replicate_plot(): the same compound measured more than once ----
#
# One trace per compound across the experiments that measured it. Replicate
# scatter is the campaign's own error bar: a compound whose kinact/KI moves by
# a factor of five between plates is telling the analyst something the single
# -plate confidence interval never did.
#' @export
replicate_plot <- function(fits, theme = "light", min_experiments = 2L) {
  pal <- plot_palette(theme)

  if (is.null(fits) || !nrow(fits)) {
    return(empty_plot("No experiments registered yet", pal))
  }

  usable <- fits[is.finite(fits$ratio), , drop = FALSE]
  if (!nrow(usable)) {
    return(empty_plot("No kinact/KI fits to compare yet", pal))
  }

  counts <- table(usable$compound)
  repeated <- names(counts)[counts >= min_experiments]
  if (!length(repeated)) {
    return(empty_plot(
      "No compound has been measured on more than one plate yet", pal
    ))
  }
  usable <- usable[usable$compound %in% repeated, , drop = FALSE]

  colors <- categorical_colors(length(repeated), theme)
  p <- plotly::plot_ly()
  for (i in seq_along(repeated)) {
    sub <- usable[usable$compound == repeated[i], , drop = FALSE]
    p <- plotly::add_trace(
      p,
      x = sub$experiment,
      y = sub$ratio,
      type = "scatter",
      mode = "markers+lines",
      name = repeated[i],
      marker = list(size = 9, color = colors[i]),
      line = list(color = colors[i], width = 1.5),
      hovertemplate = paste0(
        "<b>", repeated[i], "</b><br>%{x}<br>",
        "k<sub>inact</sub>/K<sub>I</sub> %{y:.3g} M\u207b\u00b9s\u207b\u00b9",
        "<extra></extra>"
      )
    )
  }

  campaign_layout(
    p,
    pal,
    xaxis = campaign_axis("", pal, list(automargin = TRUE, tickangle = -40)),
    yaxis = campaign_axis(
      "k<sub>inact</sub>/K<sub>I</sub>  [M\u207b\u00b9 s\u207b\u00b9]",
      pal, list(type = "log")
    ),
    margin = list(l = 10, r = 10, t = 30, b = 60)
  )
}

# progress_plot(): how much of the planned campaign is done ----
#
# Compounds, not plates: a campaign is defined by how much of its library has
# been through the assay, and plates are only the unit it is delivered in.
#' @export
progress_plot <- function(progress, theme = "light") {
  pal <- plot_palette(theme)
  status <- status_colors(theme)

  total <- progress$library_compounds %||% 0L
  tested <- progress$compounds_tested %||% 0L
  if (!total && !tested) {
    return(empty_plot(
      "Import a compound library to track progress", pal
    ))
  }

  remaining <- max(0L, total - tested)
  # The height belongs on plot_ly(), not layout(): plotly deprecated setting
  # it in layout() and warns on every redraw otherwise.
  p <- plotly::plot_ly(
    height = 90,
    x = c(tested, remaining),
    y = c("Compounds", "Compounds"),
    type = "bar",
    orientation = "h",
    marker = list(color = c(status$correct, status$unassigned)),
    name = "",
    text = c(
      paste(tested, "tested"),
      if (remaining) paste(remaining, "remaining") else ""
    ),
    textposition = "inside",
    insidetextfont = list(color = "#FFFFFF"),
    hovertemplate = "%{x} compound(s)<extra></extra>"
  )

  campaign_layout(
    p,
    pal,
    xaxis = campaign_axis("", pal, list(showgrid = FALSE)),
    yaxis = campaign_axis("", pal, list(showticklabels = FALSE)),
    legend = FALSE,
    barmode = "stack",
    margin = list(l = 10, r = 10, t = 10, b = 10)
  )
}
