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

  # Column at a time, not group at a time. A thousand compounds on eight
  # targets is twelve thousand groups, and building twelve thousand one-row
  # data frames and rbind-ing them took thirteen seconds -- longer than every
  # query behind this put together, and all of it with the interface frozen.
  key <- factor(paste(fits$protein, fits$compound, sep = "\r"))
  finite_by <- function(x) lapply(split(x, key), function(v) v[is.finite(v)])
  agg <- function(parts, f) {
    vapply(parts, function(v) if (length(v)) f(v) else NA_real_,
           numeric(1), USE.NAMES = FALSE)
  }

  ratio <- finite_by(fits$ratio)
  n_fits <- lengths(ratio)
  first <- vapply(split(seq_len(nrow(fits)), key), `[`, integer(1), 1L,
                  USE.NAMES = FALSE)

  # The bootstrap interval only means anything where there is a single
  # estimate; with more than one, the range across them says more, and
  # rank_plot draws that instead.
  se_parts <- split(fits$ratio_se, key)
  finite_ratio <- split(is.finite(fits$ratio), key)
  ratio_se <- vapply(seq_along(se_parts), function(i) {
    v <- se_parts[[i]][finite_ratio[[i]]]
    if (length(v) == 1L) as.numeric(v[1]) else NA_real_
  }, numeric(1), USE.NAMES = FALSE)

  out <- data.frame(
    protein = fits$protein[first],
    compound = fits$compound[first],
    compound_id = if ("compound_id" %in% names(fits)) {
      fits$compound_id[first]
    } else {
      rep(NA_integer_, length(first))
    },
    n_experiments = unname(tabulate(key)),
    n_fits = n_fits,
    ratio = agg(ratio, median),
    ratio_min = agg(ratio, min),
    ratio_max = agg(ratio, max),
    ratio_se = ratio_se,
    kinact = agg(finite_by(fits$kinact), median),
    ki_m = agg(finite_by(fits$ki_m), median),
    max_binding = agg(finite_by(fits$max_binding), max),
    warnings = vapply(split(fits$warnings, key), function(v) {
      v <- unique(v[!is.na(v) & nzchar(v)])
      if (length(v)) paste(v, collapse = " | ") else NA_character_
    }, character(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )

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
kinact_ki_plot <- function(ranking, theme = "light", label_n = 15L) {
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

  # Each diagonal carries its own value, at the end where it leaves the plot.
  # A dotted line with nothing written on it is decoration; the whole reason
  # the line is there is that everything on it has the same kinact/KI, and
  # that only helps if the figure says which.
  #
  # They are not at 45 degrees and should not be: the axes span different
  # numbers of decades, and a line of slope 1 in decade space is drawn at
  # whatever angle that makes.
  for (r in ratios) {
    p <- plotly::add_trace(
      p,
      x = c(x_lo, x_hi),
      y = c(r * x_lo, r * x_hi),
      type = "scatter",
      mode = "lines+text",
      text = c("", fmt_sci(r)),
      textposition = "top left",
      textfont = list(size = 9, color = status$muted),
      line = list(color = status$muted, width = 1, dash = "dot"),
      hoverinfo = "text",
      hovertext = paste0("k<sub>inact</sub>/K<sub>I</sub> = ", fmt_sci(r),
                         " M\u207b\u00b9s\u207b\u00b9"),
      showlegend = FALSE
    )
  }

  # Only the strongest few are named on the plot itself. A campaign of any
  # size writes its labels over each other -- a hundred compounds on three
  # targets is three hundred of them in one cloud -- and the point of this
  # view is where a compound sits relative to the diagonals, which the
  # marker already says. Everything else is on hover.
  #
  # Named once each: a ranking row is one compound against one target, so
  # the same compound appears once per target it was screened against, and
  # the first of its rows is its best one because the ranking arrives
  # best-first. Three copies of one name stacked on each other is how this
  # looked before.
  best_row <- !duplicated(pts$compound)
  named <- utils::head(which(best_row), label_n)
  label <- rep("", nrow(pts))
  label[named] <- pts$compound[named]

  # One ready-made string per point rather than customdata indexing: plotly
  # flattens a matrix handed to customdata, and the template then has
  # nothing to index, so the hover box showed "%{customdata[0]}" literally.
  hover <- paste0(
    "<b>", pts$compound, "</b>",
    if (length(unique(pts$protein)) > 1L) {
      paste0("  \u00b7  ", pts$protein)
    } else {
      ""
    },
    "<br>K<sub>I</sub> ", fmt_sci(pts$ki_m), " M",
    "<br>k<sub>inact</sub> ", fmt_sci(pts$kinact), " s\u207b\u00b9",
    "<br>k<sub>inact</sub>/K<sub>I</sub> ", fmt_sci(pts$ratio),
    " M\u207b\u00b9s\u207b\u00b9",
    "<br>", pts$n_experiments, " experiment(s)"
  )

  p <- plotly::add_trace(
    p,
    x = pts$ki_m,
    y = pts$kinact,
    # WebGL above a couple of thousand markers, as the spectra do --
    # webgl.js turns it back into SVG on a machine without it.
    type = if (nrow(pts) > 2000L) "scattergl" else "scatter",
    mode = "markers+text",
    text = label,
    textposition = "top center",
    textfont = list(size = 10, color = pal$font),
    marker = list(
      size = 11,
      color = categorical_colors(1, theme),
      line = list(width = 1, color = pal$surface)
    ),
    hovertext = hover,
    hovertemplate = "%{hovertext}<extra></extra>",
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
    title = if (sum(best_row) > length(named)) {
      list(
        text = sprintf(
          "%d strongest of %d compounds named; the rest on hover",
          length(named), sum(best_row)
        ),
        font = list(size = 12, color = pal$font),
        x = 0, xanchor = "left"
      )
    } else {
      NULL
    },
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

  # A row is one compound on one target. Keying the grid on the compound
  # alone gave the same cell to every target it was screened against, and
  # the last one written silently won -- a counter-screen could overwrite
  # the primary target's binding and nothing said so.
  fits$series <- if (length(unique(fits$protein)) > 1L) {
    paste0(fits$compound, " \u00b7 ", fits$protein)
  } else {
    fits$compound
  }
  compounds <- unique(fits$series)

  if (length(compounds) > max_compounds) {
    # Keep what reacted: a campaign of several thousand is unreadable as a
    # grid, and the rows worth looking at are the hits.
    strength <- vapply(
      compounds,
      function(cmp) {
        vals <- fits$max_binding[fits$series == cmp]
        vals <- vals[is.finite(vals)]
        if (!length(vals)) -Inf else max(vals)
      },
      numeric(1L)
    )
    compounds <- names(sort(strength, decreasing = TRUE))[seq_len(max_compounds)]
    fits <- fits[fits$series %in% compounds, , drop = FALSE]
  }

  z <- matrix(
    NA_real_,
    nrow = length(compounds),
    ncol = length(experiments),
    dimnames = list(compounds, experiments)
  )
  # Highest binding seen, so a repeat of the same cell raises it rather than
  # replacing it: the caption says "max binding", and a second plate that
  # happened to be quenched earlier should not erase the first.
  for (i in seq_len(nrow(fits))) {
    cell <- z[fits$series[i], fits$experiment[i]]
    value <- fits$max_binding[i]
    if (is.finite(value) && (is.na(cell) || value > cell)) {
      z[fits$series[i], fits$experiment[i]] <- value
    }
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

# replicate_plot(): the same measurement made more than once ----
#
# One trace per compound on one target, across the experiments that measured
# it. Replicate scatter is the campaign's own error bar: a compound whose
# kinact/KI moves by a factor of five between plates is telling the analyst
# something the single-plate confidence interval never did.
#
# Per compound AND target, not per compound. A compound screened against
# three targets has three fits in every experiment, usually orders of
# magnitude apart, and joining them into one line drew a trace that crossed
# the whole panel between plates -- which reads as wild irreproducibility
# when what it actually showed was selectivity.
#' @export
replicate_plot <- function(fits, theme = "light", min_experiments = 2L,
                           top_n = 25L) {
  pal <- plot_palette(theme)

  if (is.null(fits) || !nrow(fits)) {
    return(empty_plot("No experiments registered yet", pal))
  }

  usable <- fits[is.finite(fits$ratio), , drop = FALSE]
  if (!nrow(usable)) {
    return(empty_plot("No kinact/KI fits to compare yet", pal))
  }

  # One target: the compound's name is enough, and naming the target on
  # every legend entry of a single-target campaign is noise.
  usable$series <- if (length(unique(usable$protein)) > 1L) {
    paste0(usable$compound, " \u00b7 ", usable$protein)
  } else {
    usable$compound
  }

  counts <- table(usable$series)
  repeated <- names(counts)[counts >= min_experiments]
  if (!length(repeated)) {
    return(empty_plot(
      "No compound has been measured on more than one plate yet", pal
    ))
  }
  usable <- usable[usable$series %in% repeated, , drop = FALSE]

  # One trace and one legend entry per series, so a library-sized campaign
  # would draw thousands of each: megabytes of figure and a legend nobody
  # can read. This plot is asked one question -- where do repeats disagree
  # -- so it answers it with the ones that disagree most, and the title says
  # how many of how many that is.
  spread <- vapply(repeated, function(name) {
    v <- usable$ratio[usable$series == name]
    log10(max(v) / min(v))
  }, numeric(1), USE.NAMES = FALSE)
  shown <- repeated[order(-spread)]
  capped <- length(shown) > top_n
  if (capped) {
    shown <- shown[seq_len(top_n)]
    usable <- usable[usable$series %in% shown, , drop = FALSE]
  }
  repeated <- shown

  colors <- categorical_colors(length(repeated), theme)
  p <- plotly::plot_ly()
  for (i in seq_along(repeated)) {
    sub <- usable[usable$series == repeated[i], , drop = FALSE]
    # In the order the experiments were registered, not the order the rows
    # happen to sit in: the line joins one plate to the next.
    sub <- sub[order(match(sub$experiment, unique(fits$experiment))), ,
               drop = FALSE]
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
    title = if (capped) {
      list(
        text = sprintf(
          "%d of %d repeated measurements, widest spread first",
          length(repeated), length(counts[counts >= min_experiments])
        ),
        font = list(size = 12, color = pal$font),
        x = 0, xanchor = "left"
      )
    } else {
      NULL
    },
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
    marker = list(color = c(status$brand, status$unassigned)),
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
    # The axis counts compounds, so it is stepped in whole ones. Left to
    # plotly a short library gets ticks at 0.5, and half a compound is not a
    # thing. The step keeps the label count near five whatever the size.
    xaxis = campaign_axis("", pal, list(
      showgrid = FALSE,
      tickformat = "d",
      dtick = max(1, ceiling(max(total, tested) / 5))
    )),
    yaxis = campaign_axis("", pal, list(showticklabels = FALSE)),
    legend = FALSE,
    barmode = "stack",
    margin = list(l = 10, r = 10, t = 10, b = 10)
  )
}
