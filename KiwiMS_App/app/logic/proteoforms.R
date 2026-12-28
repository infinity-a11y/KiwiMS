# app/logic/proteoforms.R

# Relative binding and k_obs of the proteoforms of a protein

box::use(
  app / logic / conversion_labels[fmt_species_mass, format_scientific],
  app / logic / hit_search[is_complex_row],
  app /
    logic /
    kinetics_plots[
      add_proteoform_kobs_traces,
      ensure_trace,
      legend_key_group,
      sci_axis_ticks,
    ],
  app / logic / palette[categorical_palette],
)

# Binding of every protein species on its own ----
#
# Total % Binding is the occupancy of the whole protein, all declared masses
# pooled. Split by species it is the complex signal of one species over that
# species' unbound plus complex signal. Proteoforms that react alike show the
# same binding, so the split is the check on the pooled value.
#
# `limit` flags a value pinned to 0 or 100 % because one form of the species was
# not detected: a minor proteoform's peaks drop below the deconvolution peak
# threshold well before the main species' do, and its binding then snaps to an
# end of the scale instead of being measured. Accepts the hits frame in its raw
# or its display column naming.
#
# A complex peak that fits complexes of several species (their masses plus the
# mass shifts coincide) cannot be attributed to any one of them: nothing in the
# spectrum says how much of it belongs to which. The binding of every species
# claiming it is then not resolvable in that sample - NA, `limit` "shared" -
# rather than resting on an assumed share. The pooled Total % Binding counts
# the peak once either way.
#' @export
proteoform_binding <- function(hits) {
  cols <- if ("Mw Protein [Da]" %in% names(hits)) {
    c(
      sample = "Sample",
      species = "Mw Protein [Da]",
      unbound = "Protein Intensity",
      peak = "Peak [Da]",
      complex = "Intensity",
      compound = "Compound"
    )
  } else {
    c(
      sample = "Sample ID",
      species = "Theor. Prot. [Da]",
      unbound = "Int. Prot. [%]",
      peak = "Peak Signal [Da]",
      complex = "Int. Cmp [%]",
      compound = "Cmp Name"
    )
  }

  empty <- data.frame(
    sample = character(0),
    protein = character(0),
    species = numeric(0),
    unbound = numeric(0),
    complex = numeric(0),
    binding = numeric(0),
    limit = character(0),
    shared = logical(0)
  )

  if (!is.data.frame(hits) || !nrow(hits) || !all(cols %in% names(hits))) {
    return(empty)
  }

  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  compound <- as.character(hits[[cols[["compound"]]]])

  df <- data.frame(
    sample = as.character(hits[[cols[["sample"]]]]),
    protein = if ("Protein" %in% names(hits)) {
      as.character(hits$Protein)
    } else {
      NA_character_
    },
    species = num(hits[[cols[["species"]]]]),
    unbound = num(hits[[cols[["unbound"]]]]),
    peak = num(hits[[cols[["peak"]]]]),
    complex = num(hits[[cols[["complex"]]]]),
    is_complex = is_complex_row(hits)
  )
  df <- df[!is.na(df$species), , drop = FALSE]

  if (!nrow(df)) {
    return(empty)
  }

  # Complex peaks claimed by more than one species: not attributable
  claimed <- df$is_complex & !is.na(df$complex)
  peak_key <- paste(df$sample, df$peak)
  n_species <- tapply(
    df$species[claimed],
    peak_key[claimed],
    function(x) length(unique(x))
  )
  df$shared <- FALSE
  df$shared[claimed] <- n_species[peak_key[claimed]] > 1

  out <- df |>
    dplyr::group_by(sample, protein, species) |>
    dplyr::summarise(
      # Repeated on every row of the species; 0 when it was not detected
      unbound = {
        u <- unbound[!is.na(unbound)]
        if (length(u)) u[1] else 0
      },
      # The species' own complex signal. A peak carrying several readings of
      # the species (compounds, mass shifts) contributes its intensity once; a
      # peak shared with another species is left out (see `shared`).
      complex = {
        keep <- is_complex & !is.na(complex) & !shared
        x <- complex[keep]
        sum(x[!duplicated(peak[keep])])
      },
      shared = any(shared),
      .groups = "drop"
    ) |>
    as.data.frame()

  total <- out$unbound + out$complex
  out$binding <- ifelse(
    out$shared | total <= 0,
    NA_real_,
    100 * out$complex / total
  )
  out$limit <- ifelse(
    out$shared,
    "shared",
    ifelse(
      total <= 0,
      NA_character_,
      ifelse(
        out$unbound <= 0,
        "unbound",
        ifelse(out$complex <= 0, "complex", NA_character_)
      )
    )
  )

  out[, c(names(empty)), drop = FALSE]
}

# Whether any protein of the proteoform binding table carries several species
#' @export
has_proteoforms <- function(binding) {
  if (!nrow(binding)) {
    return(FALSE)
  }
  protein <- ifelse(is.na(binding$protein), "", binding$protein)
  any(tapply(binding$species, protein, function(x) length(unique(x))) > 1)
}

# Hover note for a proteoform binding value pinned by an undetected peak, or
# not resolvable because its complex peak also fits another proteoform
#' @export
proteoform_limit_note <- function(limit) {
  ifelse(
    is.na(limit),
    NA_character_,
    ifelse(
      limit == "shared",
      "Complex peak also fits another proteoform: binding not resolvable",
      ifelse(
        limit == "unbound",
        "Unbound peak not detected: binding may be overestimated",
        "No complex detected: binding may be underestimated"
      )
    )
  )
}

# Colours of the proteoforms in the comparison plots, keyed by species mass;
# the pooled fit is drawn in the font colour. The categorical colours are
# taken cool ones first: the proteoforms are drawn over the k_obs curve,
# whose concentrations run from violet to orange.
#' @export
proteoform_colors <- function(species, theme = "light") {
  cool_first <- c(1L, 6L, 4L, 9L, 11L, 8L, 7L, 3L, 10L, 12L, 5L, 2L)
  palette <- categorical_palette[[
    if (identical(theme, "dark")) {
      "dark"
    } else {
      "light"
    }
  ]][cool_first]
  species <- sort(unique(species))
  stats::setNames(
    palette[(seq_along(species) - 1) %% length(palette) + 1],
    as.character(species)
  )
}

# Main species of each protein, the reference of the paired comparisons: the
# one carrying the most signal on average. The declared mass order does not
# survive the hit screening, and the native form is the dominant one in any
# usable preparation. Only species whose binding is measured (not pinned to a
# detection limit) in at least one sample qualify, as long as one does: when an
# unbound mass coincides with a complex, the complex peak makes it the
# strongest species, yet its binding sits at 0 % in every sample and every
# pair with it would be pinned.
#' @export
main_proteoform <- function(binding) {
  binding$total <- binding$unbound + binding$complex
  binding$protein[is.na(binding$protein)] <- ""
  share <- binding |>
    dplyr::group_by(sample, protein) |>
    dplyr::mutate(share = total / sum(total)) |>
    dplyr::group_by(protein, species) |>
    dplyr::summarise(
      share = mean(share, na.rm = TRUE),
      measured = sum(is.na(limit) & !is.na(binding)),
      .groups = "drop"
    ) |>
    dplyr::group_by(protein) |>
    dplyr::mutate(
      main = seq_along(species) == order(-(measured > 0), -share)[1]
    ) |>
    dplyr::ungroup() |>
    as.data.frame()
  share
}

# Comparison table of the pooled and the per-proteoform kinetics ----
#
# `kinetics` from proteoform_kinetics(), `pooled` the pooled kinact/KI
# result, both already in the displayed units; `binding` from
# proteoform_binding(). Δ Binding is the mean paired difference to the main
# species over the samples where both values are measured, which isolates a
# difference in reactivity from the detection-limit artefacts of the fits.
#' @export
proteoform_comparison_table <- function(kinetics, pooled, binding, view) {
  fmt <- function(x) {
    if (is.null(x) || !length(x) || is.na(x)) {
      return("N/A")
    }
    as.character(format_scientific(x))
  }
  # The global fit reports kinact/KI on its own (Ratio), also when the data do
  # not saturate and kinact and KI are not determinable
  ratio_of <- function(result) {
    if (is.null(result)) {
      return(NA_real_)
    }
    if (!is.null(result$Ratio)) {
      return(unname(result$Ratio[["Estimate"]]))
    }
    result$Params[1, 1] / result$Params[2, 1]
  }

  pooled_ratio <- ratio_of(pooled)
  pooled_params <- pooled$Params
  shares <- main_proteoform(binding)
  main <- shares$species[shares$main][1]
  main_b <- binding[binding$species == main, , drop = FALSE]

  species_rows <- lapply(kinetics, function(k) {
    params <- k$kinact_ki_result$Params
    ratio <- ratio_of(k$kinact_ki_result)
    share <- shares$share[shares$species == k$species][1]

    # Fitted mostly on values pinned by an undetected peak, the parameters
    # describe the detection limit rather than the proteoform
    unreliable <- k$n_samples > 0 && k$n_limit / k$n_samples > 0.5
    # The fitted value is not shown at all: it would describe the detection
    # limit (e.g. a form read at 100 % from the first time point gets an
    # arbitrarily high rate), and a number invites reading it anyway
    flag <- function(x) {
      if (x == "N/A" || !unreliable) {
        return(x)
      }
      sprintf(
        "<span class=\"value-warn\" data-bs-toggle=\"tooltip\" title=\"%s\">not meaningful</span>",
        paste(
          "More than half of the values are at a detection limit; the fit",
          "reflects the limit, not the proteoform"
        )
      )
    }
    # Say why a proteoform has no fit when the reason is known
    not_fitted <- function(x) {
      if (x != "N/A" || is.null(k$reason)) {
        return(x)
      }
      sprintf(
        "<span data-bs-toggle=\"tooltip\" title=\"%s\">N/A</span>",
        k$reason
      )
    }

    delta <- if (identical(k$species, main)) {
      "Reference"
    } else {
      b <- binding[binding$species == k$species, , drop = FALSE]
      paired <- merge(
        b[, c("sample", "binding", "limit")],
        main_b[, c("sample", "binding", "limit")],
        by = "sample",
        suffixes = c("", "_main")
      )
      paired <- paired[
        is.na(paired$limit) &
          is.na(paired$limit_main) &
          !is.na(paired$binding) &
          !is.na(paired$binding_main),
        ,
        drop = FALSE
      ]
      if (!nrow(paired)) {
        sprintf(
          "<span data-bs-toggle=\"tooltip\" title=\"%s\">N/A</span>",
          "No sample with both species measured"
        )
      } else {
        d <- paired$binding - paired$binding_main
        sprintf(
          "%+.1f%s (n = %d)",
          mean(d),
          if (length(d) > 1) sprintf(" ± %.1f", stats::sd(d)) else "",
          length(d)
        )
      }
    }

    data.frame(
      Proteoform = paste0(fmt_species_mass(k$species), " Da"),
      Signal = sprintf("%.1f", 100 * share),
      kinact = not_fitted(flag(fmt(if (!is.null(params)) params[1, 1]))),
      KI = not_fitted(flag(fmt(if (!is.null(params)) params[2, 1]))),
      ratio = not_fitted(flag(fmt(ratio))),
      vs_pooled = if (is.na(ratio) || is.na(pooled_ratio)) {
        "N/A"
      } else {
        flag(sprintf("%+.1f", 100 * (ratio / pooled_ratio - 1)))
      },
      delta = delta,
      # Flagged on its own as well, so the warning also shows when there is
      # no fitted value to flag
      limit = paste0(
        if (unreliable) {
          sprintf(
            "<span class=\"value-warn\" data-bs-toggle=\"tooltip\" title=\"%s\">%d / %d</span>",
            "More than half of the values are at a detection limit",
            k$n_limit,
            k$n_samples
          )
        } else {
          sprintf("%d / %d", k$n_limit, k$n_samples)
        },
        # Samples left out of the fit as not resolvable
        if (isTRUE(k$n_shared > 0)) {
          sprintf(
            " · <span class=\"value-warn\" data-bs-toggle=\"tooltip\" title=\"%s\">%d not resolvable</span>",
            "Samples whose complex peak also fits another proteoform; excluded from this fit",
            k$n_shared
          )
        }
      )
    )
  })

  pooled_row <- data.frame(
    Proteoform = "Pooled",
    Signal = "100.0",
    kinact = fmt(if (!is.null(pooled_params)) pooled_params[1, 1]),
    KI = fmt(if (!is.null(pooled_params)) pooled_params[2, 1]),
    ratio = fmt(pooled_ratio),
    vs_pooled = "",
    delta = "",
    limit = ""
  )

  # The reference species first, right under the pooled fit
  is_main <- vapply(
    kinetics,
    function(k) identical(k$species, main),
    logical(1)
  )
  species_rows <- c(species_rows[is_main], species_rows[!is_main])

  tbl <- do.call(rbind, c(list(pooled_row), unname(species_rows)))

  names(tbl) <- c(
    "Proteoform",
    "Signal [%]",
    paste0("k<sub> inact</sub> [", view$time_unit, "⁻¹]"),
    paste0("K<sub>&thinsp;I</sub> [", view$conc_unit, "]"),
    paste0(
      "k<sub> inact</sub>/K<sub>&thinsp;I</sub> [",
      view$conc_unit,
      "⁻¹ ",
      view$time_unit,
      "⁻¹]"
    ),
    paste0(
      "<span data-bs-toggle=\"tooltip\" title=\"Relative difference of the proteoform's kinact/KI ",
      "to the pooled kinact/KI\">Δ vs Pooled [%]</span>"
    ),
    paste0(
      "<span data-bs-toggle=\"tooltip\" title=\"Mean difference in binding to the reference ",
      "proteoform, in percentage points, over the samples with both measured ",
      "(± SD, n = samples). Negative: weaker binding.\">Δ Binding vs Reference [pp]</span>"
    ),
    "Limit Values"
  )

  tbl
}

# k_obs per proteoform ----
#
# Observed k_obs with standard errors and the fitted hyperbola of every
# proteoform over the pooled fit. `entries` is a named list, the pooled entry
# named "Pooled" and the others by species mass, each holding `kobs` (the
# k_obs result table) and `kinact_ki` (the kinact/KI result), in the displayed
# units. The k_obs points come from the table, so a proteoform whose hyperbola
# could not be fitted still shows them.
#' @export
proteoform_kobs_plot <- function(entries, colors, units, theme = "light") {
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

  plotly::plot_ly() |>
    add_proteoform_kobs_traces(
      entries,
      colors = colors,
      font_color = font_color,
      conc_unit = conc_unit,
      time_unit = time_unit,
      subtle = "Pooled"
    ) |>
    ensure_trace() |>
    plotly::layout(
      hovermode = "closest",
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(size = 14, color = font_color),
      legend = list(
        title = list(text = "Proteoform  ", font = list(color = font_color)),
        bgcolor = "rgba(0,0,0,0)",
        bordercolor = "rgba(0,0,0,0)",
        font = list(size = 12, color = font_color)
      ),
      xaxis = c(
        list(
          title = paste0("Compound [", conc_unit, "]"),
          color = font_color,
          showgrid = TRUE,
          gridcolor = grid_color,
          zerolinecolor = zeroline_color
        ),
        sci_axis_ticks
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
}

# Paired binding of the proteoforms ----

# Binding of species `s` against the main species' (`main_b`) in every sample
# where both are measured. A pair is pinned when either value sits at a
# detection limit; `note` then says which.
proteoform_pairs <- function(binding, s, main_b) {
  paired <- merge(
    binding[binding$species == s, c("sample", "binding", "limit")],
    main_b[, c("sample", "binding", "limit")],
    by = "sample",
    suffixes = c("", "_main")
  )
  paired <- paired[
    !is.na(paired$binding) & !is.na(paired$binding_main),
    ,
    drop = FALSE
  ]

  paired$note <- ifelse(
    !is.na(paired$limit),
    proteoform_limit_note(paired$limit),
    proteoform_limit_note(paired$limit_main)
  )
  paired$pinned <- !is.na(paired$note)
  paired
}

# Whether proteoform_paired_plot() has any pinned pair, i.e. anything for its
# `show_limits` to show
#' @export
proteoform_paired_has_limits <- function(binding) {
  shares <- main_proteoform(binding)
  main <- shares$species[shares$main][1]
  main_b <- binding[binding$species == main, , drop = FALSE]
  others <- setdiff(unique(binding$species), main)

  any(vapply(
    others,
    function(s) any(proteoform_pairs(binding, s, main_b)$pinned),
    logical(1)
  ))
}

# Every other species' binding against the main species', one point per sample.
# Proteoforms that react alike sit on the diagonal.
#
# Values pinned to 0 or 100 % by an undetected peak are left out unless
# `show_limits`: they say nothing about reactivity, and with several minor
# proteoforms they stack on the 0 and 100 % lines and hide the measured points.
# The species are named in the legend; the y axis only names the mass when a
# single minor proteoform has points, as more would not fit on it.
#' @export
proteoform_paired_plot <- function(
  binding,
  colors,
  theme = "light",
  show_limits = FALSE
) {
  font_color <- if (theme == "light") "black" else "white"
  grid_color <- if (theme == "light") {
    "rgba(0,0,0,0.1)"
  } else {
    "rgba(255,255,255,0.2)"
  }

  shares <- main_proteoform(binding)
  main <- shares$species[shares$main][1]
  main_b <- binding[binding$species == main, , drop = FALSE]
  main_label <- paste0(fmt_species_mass(main), " Da")
  others <- setdiff(sort(unique(binding$species)), main)

  plot <- plotly::plot_ly() |>
    plotly::add_lines(
      x = c(0, 100),
      y = c(0, 100),
      line = list(color = font_color, width = 1, dash = "dot"),
      hovertemplate = paste(
        "Equal binding of both species;",
        "<br>below the line: weaker binding of the other proteoform<extra></extra>"
      ),
      showlegend = FALSE,
      inherit = FALSE
    )

  any_pinned <- FALSE
  # Species that end up with points; one with only limit values drops out
  shown <- numeric(0)
  # Species left without points because all their pairs are pinned
  hidden_limits <- 0

  for (s in others) {
    paired <- proteoform_pairs(binding, s, main_b)
    label <- paste0(fmt_species_mass(s), " Da")
    color <- unname(colors[as.character(s)])

    # A species with no measured pair keeps its legend row and says why it
    # has no points (or, with the limits shown, only open ones that may lie
    # under another species' open points)
    limits_only <- nrow(paired) > 0 && all(paired$pinned)
    if (limits_only) {
      label <- paste0(label, " · limits only")
    }
    if (!show_limits) {
      paired <- paired[!paired$pinned, , drop = FALSE]
    }
    if (!nrow(paired)) {
      if (limits_only) {
        hidden_limits <- hidden_limits + 1
        plot <- plotly::add_markers(
          plot,
          x = -100,
          y = -100,
          name = label,
          legendgroup = legend_key_group(label),
          marker = list(
            size = 7,
            color = "rgba(0,0,0,0)",
            symbol = "circle",
            line = list(width = 1, color = color)
          ),
          hoverinfo = "skip",
          inherit = FALSE
        )
      }
      next
    }
    shown <- c(shown, s)
    paired$hover <- paste0(
      paired$sample,
      "<br>",
      main_label,
      ": ",
      sprintf("%.2f", paired$binding_main),
      "%<br>",
      label,
      ": ",
      sprintf("%.2f", paired$binding),
      "%",
      ifelse(paired$pinned, paste0("<br><i>", paired$note, "</i>"), "")
    )

    # Measured points first, so the legend row of the species shows its fill
    for (pinned in c(FALSE, TRUE)) {
      pts <- paired[paired$pinned == pinned, , drop = FALSE]
      if (!nrow(pts)) {
        next
      }
      any_pinned <- any_pinned || pinned
      plot <- plotly::add_markers(
        plot,
        data = pts,
        x = ~binding_main,
        y = ~binding,
        name = label,
        legendgroup = label,
        # A species with only limit values still needs its legend row
        showlegend = !pinned || all(paired$pinned),
        # Translucent, so that points of several proteoforms lying on top of
        # each other still show through
        opacity = if (pinned) 0.6 else 0.8,
        marker = list(
          size = 7,
          color = if (pinned) "rgba(0,0,0,0)" else color,
          symbol = "circle",
          line = list(width = 1, color = if (pinned) color else font_color)
        ),
        text = ~hover,
        hoverinfo = "text",
        inherit = FALSE
      )
    }
  }

  # One legend row explains the open symbol for every proteoform
  if (any_pinned) {
    plot <- plotly::add_markers(
      plot,
      x = -100,
      y = -100,
      name = "Detection limit",
      legendgroup = legend_key_group("limit"),
      marker = list(
        size = 7,
        color = "rgba(0,0,0,0)",
        symbol = "circle",
        line = list(width = 1, color = font_color)
      ),
      hoverinfo = "skip",
      inherit = FALSE
    )
  }

  axis <- function(title) {
    list(
      title = title,
      range = c(-3, 103),
      color = font_color,
      showgrid = TRUE,
      gridcolor = grid_color,
      zeroline = FALSE
    )
  }

  plot |>
    plotly::layout(
      hovermode = "closest",
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(size = 14, color = font_color),
      legend = list(
        title = list(text = "Proteoform  ", font = list(color = font_color)),
        bgcolor = "rgba(0,0,0,0)",
        bordercolor = "rgba(0,0,0,0)",
        font = list(size = 12, color = font_color)
      ),
      # x: the reference species, y: each other proteoform, in the same sample
      xaxis = axis(paste0("Binding of ", main_label, " (reference) [%]")),
      yaxis = axis(
        if (length(shown) == 1) {
          paste0("Binding of ", fmt_species_mass(shown), " Da [%]")
        } else {
          "Binding of other proteoform [%]"
        }
      ),
      # Without any point the plot would be an unexplained diagonal
      annotations = if (!length(shown)) {
        list(list(
          text = paste0(
            "No sample with both the reference and<br>",
            "another proteoform measured",
            if (hidden_limits > 0 && !show_limits) {
              "<br><i>Show Limit Values (settings) shows the pinned values</i>"
            } else {
              ""
            }
          ),
          x = 50,
          y = 50,
          xref = "x",
          yref = "y",
          showarrow = FALSE,
          bgcolor = if (theme == "light") {
            "rgba(255,255,255,0.8)"
          } else {
            "rgba(0,0,0,0.6)"
          },
          font = list(size = 13, color = font_color)
        ))
      }
    )
}
