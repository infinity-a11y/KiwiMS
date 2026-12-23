# app/logic/report_conversion.R
#
# Content of the Protein Conversion report; the report file and its dialog are
# in report.R. Every element is built from the run's result list through the
# same functions the result interface uses, so the report does not depend on
# which interface was opened.

box::use(
  app /
    logic /
    conversion_functions[
      batch_plate_heatmap,
      compound_mass_entries,
      conc_display,
      convert_conc_keys,
      convert_kinact_ki_units,
      convert_kobs_result_units,
      convert_result_list_units,
      declared_masses,
      fmt_sci_html,
      has_proteoforms,
      hits_col_choices,
      hits_view_table,
      is_complex_row,
      key_colors,
      key_marker_symbols,
      key_symbols,
      hits_per_sample,
      make_binding_plot,
      make_kinetics_plateau_plot,
      make_kinetics_residual_plot,
      make_kinetics_saturation_plot,
      make_kinetics_series_plot,
      make_kobs_plot,
      max_observed_stoichiometry,
      multiple_spectra,
      overview_choices,
      overview_colors,
      overview_compound_distribution,
      overview_distribution_note,
      overview_subset,
      proteoform_binding,
      proteoform_colors,
      proteoform_comparison_table,
      proteoform_kinetics,
      proteoform_kobs_plot,
      proteoform_limit_note,
      proteoform_paired_plot,
      protein_mass_entries,
      select_complex_kinetics,
      spectrum_sample_ids,
      stats_boxplot,
      stats_histogram,
      stats_scatter,
      stats_violin,
      transform_per_adduct,
    ],
  app / logic / deconvolution_functions[decon_param_rows, spectrum_plot],
  app / logic / conversion_constants[hit_preference_rules],
  app /
    logic /
    report[
      esc,
      report_elements,
      report_figure,
      report_notes,
      report_table,
      report_terms,
      report_tiles,
      report_values
    ],
)

box::use(
  rlang[`%||%`],
)

#' @export
conv_report_elements <- report_elements(
  list("summary", "Results", "Summary", "Key figures, alerts and what to watch out for", TRUE),
  list("hits_unified_tab", "Results", "Hits table", "One row per sample with all assignments", TRUE),
  list("overview_cmp_dist", "Binding", "Compound distribution", "Binding per sample, one plot per protein", TRUE),
  list("overview_spectrum", "Binding", "Annotated spectra", "All samples of a protein in one figure", TRUE),
  list("kinetics", "Kinetics", "Constants and fit notes", "kinact, KI, kinact/KI with their warnings", TRUE),
  list("binding", "Kinetics", "Binding curve", "Binding over time per concentration", TRUE),
  list("kobs", "Kinetics", "k_obs curve", "k_obs over concentration with the global fit", TRUE),
  list("kobs_result", "Kinetics", "Per-concentration fits", "k_obs and plateau of every concentration", TRUE),
  list("diag_residuals", "Fit diagnostics", "Global fit residuals", NA, FALSE),
  list("diag_plateaus", "Fit diagnostics", "Plateau per concentration", NA, FALSE),
  list("diag_series", "Fit diagnostics", "kinact/KI by replicate series", NA, FALSE),
  list("diag_saturation", "Fit diagnostics", "Saturation coverage", NA, FALSE),
  list("proteoform_paired", "Proteoforms", "Paired binding", "Binding of every protein species", TRUE),
  list("proteoform_kobs", "Proteoforms", "k_obs per proteoform", "Each species fitted on its own; adds a few seconds", FALSE),
  list("proteoform_table", "Proteoforms", "Proteoform kinetics", "Constants per species; adds a few seconds", FALSE),
  list("stats_histogram", "Data quality", "Hit rate distribution", NA, TRUE),
  list("stats_scatter", "Data quality", "Binding vs. hit rate", NA, TRUE),
  list("stats_boxplot", "Data quality", "Hit rate summary", NA, FALSE),
  list("stats_violin", "Data quality", "Hit rate by group", NA, FALSE),
  list("batch_heatmap_total_pct", "Plate maps", "Total binding", NA, TRUE),
  list("batch_heatmap_pct_cmp", "Plate maps", "Hit rate", NA, TRUE),
  list("batch_heatmap_compound", "Plate maps", "Compound", NA, FALSE),
  list("batch_heatmap_protein", "Plate maps", "Protein", NA, FALSE),
  list("batch_heatmap_concentration", "Plate maps", "Concentration", NA, FALSE),
  list("batch_heatmap_time", "Plate maps", "Time", NA, FALSE),
  list("parameters", "Method", "Analysis settings", "What the run was started with", TRUE),
  list("masses", "Method", "Declared masses", "Proteins and mass shifts, found or not", TRUE),
  list("terms", "Method", "Explanation of terms", "How to read the values", TRUE),
  list("log", "Method", "Protocol log", "Everything the run reported", FALSE)
)

# conv_report_unavailable(): Elements this result cannot show, with the reason
#' @export
conv_report_unavailable <- function(ctx) {
  out <- character(0)
  mark <- function(ids, reason) {
    out[ids] <<- reason
  }
  kinetics_ids <- c(
    "kinetics", "binding", "kobs", "kobs_result",
    "diag_residuals", "diag_plateaus", "diag_series", "diag_saturation"
  )
  proteoform_ids <- c("proteoform_paired", "proteoform_kobs", "proteoform_table")
  if (!length(conv_kinetic_complexes(ctx))) {
    mark(
      kinetics_ids,
      if (!length(ctx$result_list$kinetics)) {
        "This run has no kinetics"
      } else {
        "No complex has a k_obs fit"
      }
    )
    mark(proteoform_ids, "No kinetics")
  } else if (!any(vapply(
    conv_kinetic_complexes(ctx),
    # The proteoform parts are built from the hits of a fitted complex, not
    # from those of the whole run
    function(key) {
      has_proteoforms(proteoform_binding(
        select_complex_kinetics(ctx$result_list, key)$kinetics_hits
      ))
    },
    logical(1)
  ))) {
    mark(proteoform_ids, "No protein was declared with several masses")
  }
  if (!conv_has_wells(ctx$hits)) {
    mark(grep("^batch_heatmap", conv_report_elements$id, value = TRUE), "The samples have no wells")
  } else if (!length(ctx$units)) {
    mark(c("batch_heatmap_concentration", "batch_heatmap_time"), "No concentration or time declared")
  }
  if (!length(ctx$log)) {
    mark("log", "The run left no log")
  }
  out
}

#' @export
conv_has_wells <- function(hits) {
  "Well" %in% names(hits) &&
    any(!trimws(as.character(hits$Well)) %in% c("", "NA", "N/A", NA))
}

# The complexes that were fitted, in the order of the picker
#' @export
conv_kinetic_complexes <- function(ctx) {
  kinetics <- ctx$result_list$kinetics
  if (!length(kinetics)) {
    return(character(0))
  }
  names(kinetics)[vapply(
    kinetics,
    function(k) !is.null(k$binding_kobs_result),
    logical(1)
  )]
}

# conv_report(): The steps of the report, for report_server() ----
# ctx is assembled by conversion_main.R (conv_report_context()).
#' @export
conv_report <- function(ctx, selected, complexes = NULL, samples = character(0)) {
  has <- function(id) id %in% selected
  hits <- ctx$hits
  complexes <- intersect(complexes %||% character(0), conv_kinetic_complexes(ctx))
  samples <- intersect(samples, unique(hits$`Sample ID`))
  choices <- overview_choices(hits)
  proteins <- choices$proteins$protein

  steps <- list()
  add <- function(section, title, label, run) {
    steps[[length(steps) + 1]] <<- list(
      section = section, title = title, label = label, run = run
    )
  }

  add("summary", "Summary", "Summary", function() {
    paste0(
      if (has("summary")) conv_tiles(ctx),
      if (has("summary")) conv_summary_notes(ctx, choices)
    )
  })

  # Kinetics, one section per complex
  for (key in complexes) {
    local({
      key <- key
      title <- if (length(complexes) > 1) paste("Kinetics –", key) else "Binding kinetics"
      id <- paste0("kinetics_", match(key, complexes))
      kin <- NULL
      prepare <- function() {
        if (is.null(kin)) {
          kin <<- conv_kinetics(ctx, key)
        }
        kin
      }
      if (has("kinetics")) {
        add(id, title, paste("Kinetics,", key), function() {
          conv_kinetics_summary(prepare(), key, length(complexes) > 1)
        })
      }
      for (el in c("binding", "kobs", "kobs_result")) {
        local({
          el <- el
          if (has(el)) {
            add(id, title, paste("Kinetics,", key), function() {
              conv_kinetics_part(prepare(), el)
            })
          }
        })
      }
      diagnostics <- intersect(
        c("diag_residuals", "diag_plateaus", "diag_series", "diag_saturation"),
        selected
      )
      if (length(diagnostics)) {
        add(id, title, paste("Fit diagnostics,", key), function() {
          conv_diagnostics(prepare(), diagnostics)
        })
      }
      proteoforms <- intersect(
        c("proteoform_paired", "proteoform_kobs", "proteoform_table"),
        selected
      )
      if (length(proteoforms)) {
        add(id, title, paste("Proteoforms,", key), function() {
          conv_proteoforms(ctx, prepare(), proteoforms)
        })
      }
    })
  }

  # Binding, one section per protein
  if (has("overview_cmp_dist") || has("overview_spectrum")) {
    for (protein in proteins) {
      local({
        protein <- protein
        id <- paste0("binding_", match(protein, proteins))
        title <- if (length(proteins) > 1) paste("Binding –", protein) else "Relative binding"
        cmps <- choices$compounds[[protein]]$compound
        if (has("overview_cmp_dist")) {
          add(id, title, paste("Binding,", protein), function() {
            conv_distribution(ctx, protein, cmps)
          })
        }
        if (has("overview_spectrum")) {
          add(id, title, paste("Spectra,", protein), function() {
            conv_overview_spectra(ctx, protein, cmps, single = length(samples) > 0)
          })
        }
      })
    }
  }

  if (length(samples)) {
    for (chunk in split(samples, (seq_along(samples) - 1) %/% 4)) {
      local({
        part <- chunk
        add("samples", "Spectra of single samples", "Sample spectra", function() {
          conv_sample_spectra(ctx, part)
        })
      })
    }
  }

  quality <- intersect(
    c("stats_histogram", "stats_scatter", "stats_boxplot", "stats_violin"),
    selected
  )
  if (length(quality)) {
    add("quality", "Data quality", "Data quality", function() {
      conv_quality(ctx, quality)
    })
  }

  maps <- intersect(grep("^batch_heatmap", conv_report_elements$id, value = TRUE), selected)
  if (length(maps) && conv_has_wells(hits)) {
    add("plates", "Plate maps", "Plate maps", function() {
      conv_plate_maps(ctx, maps)
    })
  }

  if (has("hits_unified_tab")) {
    add("hits", "Hits table", "Hits table", function() conv_hits_table(ctx))
  }
  if (has("parameters") || has("masses") || has("terms")) {
    add("method", "Method", "Method", function() {
      paste0(
        if (has("parameters")) conv_settings(ctx),
        if (has("masses")) conv_masses(ctx, choices),
        if (has("terms")) conv_terms(ctx)
      )
    })
  }
  if (has("log")) {
    add("log", "Protocol log", "Protocol log", function() {
      paste0(
        "<p>What the analysis reported while it ran.</p><div class=\"log\">",
        log_html(ctx$log),
        "</div>"
      )
    })
  }

  n_samples <- length(unique(hits$`Sample ID`))
  list(
    kind = "Protein Conversion Report",
    meta = c(
      Samples = as.character(n_samples),
      Proteins = as.character(length(proteins)),
      Hits = as.character(sum(is_complex_row(hits))),
      if (length(ctx$settings$run_time)) {
        c(Analysed = format(ctx$settings$run_time, "%Y-%m-%d %H:%M"))
      }
    ),
    steps = steps
  )
}

# The log is HTML for the spans that colour its alerts and warnings, but names
# are in it as they were declared: any other markup is shown, not run
log_html <- function(log) {
  gsub(
    '<(?!/span>|span class="log-(warn|err)"( style="font-weight: bold;")?>)',
    "&lt;",
    gsub("<br>", "\n", log, fixed = TRUE),
    perl = TRUE
  )
}

# Summary ----

conv_tiles <- function(ctx) {
  hits <- ctx$hits
  per_sample <- hits_per_sample(hits)
  n_samples <- length(per_sample)
  one_row <- hits[!duplicated(hits$`Sample ID`), , drop = FALSE]
  mean_sd <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    x <- x[!is.na(x)]
    if (!length(x)) {
      return(c("–", ""))
    }
    c(
      sprintf("%.1f %%", mean(x)),
      if (length(x) > 1) sprintf("± %.1f SD", stats::sd(x)) else ""
    )
  }
  correct <- mean_sd(one_row$`Correct [%]`)
  unmatched <- mean_sd(one_row$`Unmatched [%]`)
  detected_cmp <- unique(hits$`Cmp Name`[is_complex_row(hits)])
  declared_cmp <- unique(stats::na.omit(ctx$compound_table[[1]]))
  stoich <- max_observed_stoichiometry(hits)
  report_tiles(list(
    c("Samples", n_samples, sprintf("%d with at least one hit", sum(per_sample > 0))),
    c("Hits", sum(is_complex_row(hits)), "assignments of a complex peak"),
    c(
      "Compounds found",
      length(detected_cmp),
      sprintf("of %d declared", length(declared_cmp))
    ),
    c("Correct", correct[1], correct[2]),
    c("Unmatched", unmatched[1], unmatched[2]),
    c(
      "Max. stoichiometry",
      if (is.na(stoich)) "–" else stoich,
      sprintf("of %s searched for", ctx$result_list$max_multiples %||% "–")
    )
  ))
}

# What the reader needs in order not to overread the results
conv_summary_notes <- function(ctx, choices) {
  hits <- ctx$hits
  notes <- character(0)
  nd <- sum(is.na(suppressWarnings(as.numeric(
    hits$`Tot. Binding [%]`[!duplicated(hits$`Sample ID`)]
  ))))
  if (nd > 0) {
    notes <- c(notes, sprintf(
      paste(
        "%d sample(s) show no protein and no complex peak. Their binding is",
        "not measured, which is not the same as no binding."
      ),
      nd
    ))
  }
  # A compound may miss one protein and bind another
  no_hit <- setdiff(
    unlist(lapply(choices$compounds, function(d) d$compound[!d$hit])),
    unlist(lapply(choices$compounds, function(d) d$compound[d$hit]))
  )
  if (length(no_hit)) {
    notes <- c(notes, paste0(
      "Declared without a single hit: ",
      paste0("<b class=\"name\">", esc(no_hit), "</b>", collapse = ", "),
      "."
    ))
  }
  excluded <- ctx$excluded_samples
  if (length(excluded)) {
    notes <- c(notes, paste0(
      length(excluded),
      " sample(s) were excluded from the analysis: ",
      paste(esc(excluded), collapse = ", "),
      "."
    ))
  }
  without_kinetics <- Filter(
    function(k) is.null(k$binding_kobs_result),
    ctx$result_list$kinetics
  )
  if (length(without_kinetics)) {
    notes <- c(notes, paste0(
      "No kinetics for ",
      paste(
        vapply(
          names(without_kinetics),
          function(key) {
            paste0(
              "<b>", esc(key), "</b> (",
              esc(without_kinetics[[key]]$reason %||% "no k_obs could be fitted"),
              ")"
            )
          },
          character(1)
        ),
        collapse = ", "
      ),
      "."
    ))
  }
  if (any(hits$Preferred %in% "FALSE")) {
    notes <- c(notes, paste(
      "Some peaks fit more than one assignment. The run's preference rule",
      "picked one of them; the others are in the hits table, marked as not",
      "preferred."
    ))
  }
  counts <- ctx$log_counts
  if (length(counts) && (counts$n_err > 0 || counts$n_warn > 0)) {
    notes <- c(notes, sprintf(
      "The analysis reported %d alert(s) and %d warning(s); the protocol log has them in full.",
      counts$n_err,
      counts$n_warn
    ))
  }
  report_notes(notes, "What to keep in mind", "warn")
}

# Kinetics ----

# Everything one complex's figures need, in the units of the report
conv_kinetics <- function(ctx, key) {
  rl <- select_complex_kinetics(ctx$result_list, key)
  view <- ctx$unit_view
  excluded <- character(0)
  # Concentrations the analyst excluded by hand, for the complex that was open
  if (identical(key, ctx$current_complex) && !is.null(ctx$modified_results)) {
    excluded <- setdiff(
      rownames(rl$binding_kobs_result$kobs_result_table),
      rownames(ctx$modified_results$binding_kobs_result$kobs_result_table)
    )
    shown <- ctx$modified_results
  } else {
    shown <- rl
  }
  levels <- unique(c(
    rownames(rl$binding_kobs_result$kobs_result_table),
    as.character(ctx$key$concentrations)
  ))
  rename <- function(x) {
    stats::setNames(x, unname(convert_conc_keys(names(x), view)))
  }
  list(
    key = key,
    original = convert_result_list_units(rl, view),
    results = convert_result_list_units(shown, view),
    hits = rl$kinetics_hits,
    excluded = excluded,
    units = view$units,
    view = view,
    colors = rename(key_colors(ctx$key, "Concentration", levels)),
    symbols = rename(key_symbols(ctx$key, levels))
  )
}

conv_kinetics_summary <- function(kin, key, name_complex) {
  res <- kin$results$kinact_ki_result
  view <- kin$view
  fmt <- function(x) if (is.null(x) || is.na(x)) "–" else fmt_sci_html(x)
  tiles <- if (is.null(res)) {
    report_tiles(list(c(
      "k<sub>inact</sub>/K<sub>I</sub>", "–", "the fit failed"
    )))
  } else {
    ratio <- res$Ratio
    nd <- function(row, unit) {
      if (!identical(res$Status, "saturated") || is.na(res$Params[row, 1])) {
        return(c(
          if (row == "kinact") "k<sub>inact</sub>" else "K<sub>I</sub>",
          "n.d.",
          "not determinable"
        ))
      }
      c(
        if (row == "kinact") "k<sub>inact</sub>" else "K<sub>I</sub>",
        conv_with_unit(fmt(res$Params[row, 1]), unit),
        paste0("± ", fmt(res$Params[row, 2]), conv_ci(res$Params_CI[row, ]))
      )
    }
    report_tiles(list(
      nd("kinact", paste0(view$time_unit, "⁻¹")),
      nd("KI", view$conc_unit),
      c(
        "k<sub>inact</sub>/K<sub>I</sub>",
        conv_with_unit(
          fmt(ratio[["Estimate"]]),
          paste0(view$time_unit, "⁻¹ ", view$conc_unit, "⁻¹")
        ),
        paste0(
          if (!is.na(ratio[["Std. Error"]])) paste("±", fmt(ratio[["Std. Error"]])),
          conv_ci(ratio[c("CI 2.5%", "CI 97.5%")])
        )
      ),
      c(
        "Model",
        if (identical(res$Model, "hyperbolic")) "Hyperbolic" else "Linear",
        sprintf(
          "%d samples at %d concentrations",
          res$Fit$n_points,
          res$Fit$n_concentrations
        )
      )
    ))
  }
  paste0(
    if (name_complex) "" else paste0("<p>", esc(key), "</p>"),
    tiles,
    conv_kinetics_notes(kin)
  )
}

conv_with_unit <- function(value, unit) {
  paste0(value, " <em>", unit, "</em>")
}

conv_ci <- function(ci) {
  if (any(is.na(ci))) {
    return("")
  }
  paste0("<br>95% CI ", fmt_sci_html(ci[1]), " – ", fmt_sci_html(ci[2]))
}

conv_kinetics_notes <- function(kin) {
  res <- kin$results$kinact_ki_result
  notes <- character(0)
  if (is.null(res)) {
    notes <- c(notes, paste(
      "The k<sub>inact</sub>/K<sub>I</sub> fit failed. The k<sub>obs</sub> of",
      "the single concentrations below are unaffected."
    ))
  } else {
    notes <- c(notes, vapply(
      res$Warnings,
      function(w) paste0("<b>", esc(w$title), "</b> ", esc(w$detail)),
      character(1)
    ))
    if (isFALSE(res$Two_Step$within_ci)) {
      notes <- c(notes, paste(
        "<b>Two-step fit</b> The classic two-step fit lies outside the 95 % CI",
        "of the global fit, which the least certain high concentrations can cause."
      ))
    }
  }
  skipped <- kin$original$binding_kobs_result$skipped
  if (!is.null(skipped) && nrow(skipped)) {
    notes <- c(notes, paste0(
      "<b>Concentrations not fitted</b> ",
      paste(
        sprintf(
          "%s %s (%s)",
          conc_display(skipped$concentration),
          kin$view$conc_unit,
          esc(skipped$reason)
        ),
        collapse = "; "
      )
    ))
  }
  if (length(kin$excluded)) {
    notes <- c(notes, paste0(
      "<b>Excluded by the analyst</b> ",
      paste(
        conc_display(unname(convert_conc_keys(kin$excluded, kin$view))),
        kin$view$conc_unit
      ) |>
        paste(collapse = ", "),
      ". The figures and constants above are the fit without them."
    ))
  }
  notes <- c(notes, paste(
    "Confidence intervals assume every sample is its own incubation;",
    "repeated injections of one incubation make them too narrow."
  ))
  report_notes(notes, "Fit notes", "warn")
}

conv_kinetics_part <- function(kin, element) {
  res <- kin$results
  switch(
    element,
    binding = report_figure(
      make_binding_plot(
        kobs_result = res$binding_kobs_result,
        colors = kin$colors,
        symbol_map = kin$symbols,
        units = kin$units,
        points = "samples",
        kinact_ki_result = res$kinact_ki_result
      ),
      "Binding curve",
      paste(
        "Binding over time, one curve per concentration, from the global fit.",
        "Points are the single samples."
      ),
      height = 460
    ),
    kobs = report_figure(
      make_kobs_plot(
        kinact_ki_result = res$kinact_ki_result,
        colors = kin$colors,
        symbol_map = kin$symbols,
        units = kin$units,
        kobs_table = res$binding_kobs_result$kobs_result_table
      ),
      "k<sub>obs</sub> curve",
      "k<sub>obs</sub> of every concentration against the global fit.",
      height = 440
    ),
    kobs_result = conv_kobs_table(kin)
  )
}

conv_kobs_table <- function(kin) {
  tbl <- kin$results$binding_kobs_result$kobs_result_table
  if (is.null(tbl) || !nrow(tbl)) {
    return("")
  }
  unit <- kin$view
  out <- data.frame(
    conc = conc_display(rownames(tbl)),
    kobs = signif(tbl$kobs, 3),
    se = signif(tbl$kobs_se, 3),
    plateau = round(tbl$plateau, 1),
    check.names = FALSE
  )
  report_table(
    out,
    "Per-concentration fits",
    paste(
      "k<sub>obs</sub> and binding plateau of each concentration, fitted on",
      "its own. Concentrations left out of the fit are not listed."
    ),
    labels = c(
      paste0("Conc. [", unit$conc_unit, "]"),
      paste0("k<sub>obs</sub> [", unit$time_unit, "⁻¹]"),
      paste0("SE [", unit$time_unit, "⁻¹]"),
      "Plateau [%]"
    ),
    # Three significant digits of the smallest value: a rate per second is
    # thousandths of one per minute
    digits = c(0, significant_decimals(out$kobs), significant_decimals(out$se), 1)
  )
}

significant_decimals <- function(x) {
  x <- abs(x[is.finite(x) & x != 0])
  if (!length(x)) 2 else min(max(2 - floor(log10(min(x))), 0), 10)
}

conv_diagnostics <- function(kin, elements) {
  res <- kin$results$kinact_ki_result
  if (is.null(res)) {
    return(report_notes("No fit to diagnose.", type = "warn"))
  }
  figure <- function(el) {
    spec <- switch(
      el,
      diag_residuals = list(
        "Global fit residuals",
        "Measured minus fitted binding, ±2 SD dotted. A trend means a poor fit.",
        function() make_kinetics_residual_plot(res, kin$colors, kin$units, "light", kin$symbols, label_sd = FALSE)
      ),
      diag_plateaus = list(
        "Plateau per concentration",
        "How far each concentration reached its plateau; low values are extrapolated.",
        function() make_kinetics_plateau_plot(res, kin$colors, kin$units, "light", kin$symbols)
      ),
      diag_series = list(
        "k<sub>inact</sub>/K<sub>I</sub> by replicate series",
        "Each replicate series fitted on its own.",
        function() if (!is.null(res$Series)) make_kinetics_series_plot(res, kin$units, "light")
      ),
      diag_saturation = list(
        "Saturation coverage",
        "How far the concentrations cover the saturating range.",
        function() make_kinetics_saturation_plot(res, kin$colors, kin$units, "light", kin$symbols)
      )
    )
    report_figure(spec[[3]](), spec[[1]], spec[[2]], height = 360)
  }
  figures <- vapply(elements, figure, character(1))
  paste0(
    "<h3 class=\"group\">Fit diagnostics</h3>",
    '<div class="grid2">', paste(figures, collapse = "\n"), "</div>"
  )
}

conv_proteoforms <- function(ctx, kin, elements) {
  binding <- proteoform_binding(kin$hits)
  if (!has_proteoforms(binding)) {
    return("")
  }
  colors <- proteoform_colors(binding$species)
  fits <- NULL
  entries <- function() {
    if (is.null(fits)) {
      fits <<- if (
        identical(kin$key, ctx$current_complex) && !is.null(ctx$proteoform_fit)
      ) {
        ctx$proteoform_fit
      } else {
        proteoform_kinetics(
          kin$hits,
          units = c(
            Concentration = kin$view$source_units[["Concentration"]],
            Time = kin$view$source_units[["Time"]]
          ) |>
            (\(u) vapply(u, function(x) gsub(".*\\[(.+)\\].*", "\\1", x), ""))(),
          conc_time = kin$view$source_units,
          settings = kin$original$kinact_ki_result$Settings
        )
      }
      fits <<- lapply(fits, function(k) {
        k$binding_kobs_result <- convert_kobs_result_units(k$binding_kobs_result, kin$view)
        k$kinact_ki_result <- convert_kinact_ki_units(k$kinact_ki_result, kin$view)
        k
      })
    }
    fits
  }
  parts <- character(0)
  if ("proteoform_paired" %in% elements) {
    parts <- c(parts, report_figure(
      proteoform_paired_plot(binding, colors = colors, show_limits = TRUE),
      "Paired binding per proteoform",
      paste(
        "Binding of every declared protein species in the same sample.",
        "Marked values sit at a detection limit."
      ),
      height = 400
    ))
  }
  if ("proteoform_kobs" %in% elements) {
    pooled <- kin$results
    parts <- c(parts, report_figure(
      proteoform_kobs_plot(
        c(
          list(Pooled = list(
            kobs = pooled$binding_kobs_result$kobs_result_table,
            kinact_ki = pooled$kinact_ki_result
          )),
          lapply(entries(), function(k) {
            list(
              kobs = k$binding_kobs_result$kobs_result_table,
              kinact_ki = k$kinact_ki_result,
              limit_share = if (k$n_samples > 0) k$n_limit / k$n_samples
            )
          })
        ),
        colors = colors,
        units = kin$units
      ),
      "k<sub>obs</sub> per proteoform",
      "Every species fitted on its own, against the pooled fit.",
      height = 400
    ))
  }
  if ("proteoform_table" %in% elements) {
    tbl <- proteoform_comparison_table(
      entries(),
      pooled = kin$results$kinact_ki_result,
      binding = binding,
      view = kin$view
    )
    parts <- c(parts, report_table(
      tbl,
      "Proteoform kinetics",
      "Each species against the pooled fit of the whole protein.",
      html = names(tbl),
      labels = gsub(" ?<sub>(&thinsp;| )?", "<sub>", names(tbl))
    ))
  }
  limits <- unique(stats::na.omit(proteoform_limit_note(binding$limit)))
  paste0(
    "<h3 class=\"group\">Proteoforms</h3>",
    paste(parts, collapse = "\n"),
    report_notes(esc(limits), type = "warn")
  )
}

# Binding ----

conv_distribution <- function(ctx, protein, compounds) {
  shown <- ctx$hits$Protein %in% protein & ctx$hits$`Cmp Name` %in% compounds
  plot <- overview_compound_distribution(
    hits_summary = ctx$hits,
    protein = protein,
    compounds = compounds,
    color_variable = "Samples",
    truncate_names = TRUE,
    key = ctx$key,
    # The full scale lines up with the axis of the unmatched signal; weak
    # binding would be flat on it
    distribution_scale = if (
      max(ctx$hits$`Tot. Binding [%]`[shown], 0, na.rm = TRUE) > 50
    ) {
      "100"
    },
    distribution_labels = length(unique(ctx$hits$`Sample ID`)) <= 40,
    sample_order = ctx$key$samples,
    colors = overview_colors(
      ctx$hits, protein, compounds,
      variable = "Samples", key = ctx$key, trunc = TRUE
    ),
    show_unmatched = TRUE
  )
  if (is.null(plot)) {
    return(report_notes(
      esc(overview_distribution_note(ctx$hits, protein, compounds)),
      type = "warn"
    ))
  }
  # Bars too small for a readable text go without
  plot <- plotly::plotly_build(
    plotly::layout(plot, uniformtext = list(minsize = 9, mode = "hide"))
  )
  # The total of a full bar stands above the plot, below the legend
  plot$x$layout$legend$y <- 1.08
  plot$x$data <- lapply(plot$x$data, function(trace) {
    if (identical(trace$mode, "text")) {
      trace$cliponaxis <- FALSE
    }
    trace
  })
  # The outline of a bar a few pixels wide covers its colour
  if (length(unique(ctx$hits$`Sample ID`[shown])) > 100) {
    plot$x$data <- lapply(plot$x$data, function(trace) {
      if (identical(trace$type, "bar")) {
        trace$marker$line$width <- 0
      } else {
        trace$marker$size <- 5
      }
      trace
    })
  }
  report_figure(
    plot,
    "Binding per sample",
    paste(
      "Stacked by stoichiometry. A circle marks the share of the signal no",
      "declared mass explains."
    ),
    height = 420,
    built = TRUE
  )
}

conv_overview_spectra <- function(ctx, protein, compounds, single = FALSE) {
  hits <- ctx$hits
  subset <- overview_subset(hits, protein, compounds)
  samples <- spectrum_sample_ids(subset, "Protein", protein, by_mean = TRUE)
  samples <- samples[order(match(samples, ctx$key$samples))]
  if (!length(samples)) {
    return("")
  }
  colors <- overview_colors(
    hits, protein, compounds,
    variable = "Compounds", key = ctx$key
  )
  symbols <- key_marker_symbols(ctx$key, "Compounds", names(colors))
  if (length(samples) == 1) {
    return(report_figure(
      spectrum_plot(
        sample = ctx$result_list$deconvolution[[samples]],
        color_cmp = colors,
        symbol_cmp = symbols,
        color_variable = "Compounds",
        show_mass_diff = FALSE
      ),
      "Annotated spectrum",
      esc(samples),
      height = 420,
      built = TRUE
    ))
  }
  report_figure(
    multiple_spectra(
      results_list = ctx$result_list,
      samples = samples,
      cubic = FALSE,
      color_cmp = colors,
      symbol_cmp = symbols,
      color_variable = "Compounds",
      hits_summary = hits,
      # A legend of more than a dozen sample names takes the width the
      # spectra need, and a printed page cuts it off.
      legend_show = length(samples) <= 12
    ),
    "Annotated spectra",
    sprintf(
      "%d samples of %s on the same axes; markers name the species found%s.",
      length(samples),
      esc(protein),
      if (single && length(samples) > 12) " (see the single spectra below)" else ""
    ),
    height = 480,
    built = TRUE
  )
}

conv_sample_spectra <- function(ctx, samples) {
  figures <- vapply(
    samples,
    function(s) {
      tbl <- ctx$hits[ctx$hits$`Sample ID` == s, , drop = FALSE]
      plot <- spectrum_plot(
        sample = ctx$result_list$deconvolution[[s]],
        color_cmp = overview_colors(
          ctx$hits,
          unique(tbl$Protein)[1],
          unique(stats::na.omit(tbl$`Cmp Name`)),
          variable = "Compounds",
          key = ctx$key
        ),
        symbol_cmp = key_marker_symbols(
          ctx$key, "Compounds", unique(stats::na.omit(tbl$`Cmp Name`))
        ),
        color_variable = "Compounds",
        show_mass_diff = TRUE,
        # Room for the label of each
        diff_spacing = 13
      )
      # The brackets stand above 100 %
      plot$x$layout$yaxis$tickvals <- seq(0, 100, 20)
      report_figure(
        plot,
        esc(s),
        height = 300,
        built = TRUE
      )
    },
    character(1)
  )
  paste0('<div class="grid2">', paste(figures, collapse = "\n"), "</div>")
}

# Data quality, plates, hits ----

conv_quality <- function(ctx, elements) {
  raw <- ctx$result_list$hits_summary
  figure <- function(el) {
    spec <- switch(
      el,
      stats_histogram = list(
        "Hit rate distribution",
        "How many samples reach which share of explained signal.",
        function() stats_histogram(raw, show = "Correct")
      ),
      stats_scatter = list(
        "Binding vs. hit rate",
        "A sample with high binding and a low hit rate deserves a look at its spectrum.",
        # The legend above the plot: beside it, long names take half the figure
        function() {
          stats_scatter(
            raw,
            group_by = "Protein", key = ctx$key, show = "Correct", jitter = 0
          ) |>
            plotly::layout(
              legend = list(
                orientation = "h", xref = "paper",
                x = 0, xanchor = "left", y = 1.02, yanchor = "bottom"
              ),
              margin = list(r = 95)
            )
        }
      ),
      stats_boxplot = list(
        "Hit rate summary",
        "Median and spread over all samples.",
        function() stats_boxplot(raw, show_points = length(unique(raw$Sample)) <= 100, show = "Correct")
      ),
      stats_violin = list(
        "Hit rate by group",
        "Distribution per protein.",
        function() stats_violin(raw, group_by = "Protein", key = ctx$key, show = "Correct")
      )
    )
    report_figure(spec[[3]](), spec[[1]], spec[[2]], height = 340)
  }
  paste0(
    '<div class="grid2">',
    paste(vapply(elements, figure, character(1)), collapse = "\n"),
    "</div>",
    report_notes(
      paste(
        "Correct is the share of the deconvoluted signal the declared masses",
        "explain. A low value, or a high Unmatched, points at an undeclared",
        "species, a peak tolerance that is too tight, or noise."
      )
    )
  )
}

conv_plate_maps <- function(ctx, elements) {
  raw <- ctx$result_list$hits_summary
  variables <- c(
    batch_heatmap_total_pct = "Total % Binding",
    batch_heatmap_pct_cmp = "% Correct",
    batch_heatmap_compound = "Compound",
    batch_heatmap_protein = "Protein",
    batch_heatmap_concentration = "Concentration",
    batch_heatmap_time = "Time"
  )
  labels <- c(
    batch_heatmap_total_pct = "Total binding",
    batch_heatmap_pct_cmp = "Hit rate (Correct)",
    batch_heatmap_compound = "Compound",
    batch_heatmap_protein = "Protein",
    batch_heatmap_concentration = "Concentration",
    batch_heatmap_time = "Time"
  )
  keys <- character(0)
  figures <- vapply(
    elements,
    function(el) {
      plot <- plotly::plotly_build(
        batch_plate_heatmap(raw, variable = variables[[el]], key = ctx$key)
      )
      # The wells carry numbers when there are many names. A legend longer
      # than the plate is high is a list under the maps instead.
      numbered <- vapply(
        plot$x$data,
        function(t) isTRUE(t$showlegend) && grepl("^[0-9]+ \u00b7 ", t$name %||% ""),
        logical(1)
      )
      if (sum(numbered) > 12) {
        names <- vapply(plot$x$data[numbered], function(t) t$name, "")
        keys <<- c(keys, paste0(
          '<div class="key"><h3>', labels[[el]], " by number</h3>",
          '<ul style="columns:', ceiling(min(max(nchar(names)), 60) * 0.9), 'ch">',
          paste0("<li>", esc(names), "</li>", collapse = ""),
          "</ul></div>"
        ))
        plot$x$data[numbered] <- lapply(plot$x$data[numbered], function(t) {
          t$showlegend <- FALSE
          t
        })
      }
      report_figure(plot, labels[[el]], height = 330, built = TRUE)
    },
    character(1)
  )
  paste0(
    "<p>Every sample on its well, so a position effect stands out.</p>",
    '<div class="grid2">', paste(figures, collapse = "\n"), "</div>",
    paste(keys, collapse = "\n")
  )
}

conv_hits_table <- function(ctx) {
  cols <- hits_col_choices(ctx$hits, ctx$units)$selected
  # transform_per_adduct() turns the intensity of the protein into one column
  # per species, so that column has to survive the selection the Sample View
  # makes - without it the Int. PF columns are missing from the report
  if (has_proteoforms(proteoform_binding(ctx$hits))) {
    cols <- union(cols, "Int. Prot. [%]")
  }
  tbl <- transform_per_adduct(
    hits_view_table(ctx$hits, cols, ctx$units),
    ctx$protein_table,
    ctx$compound_table,
    ctx$sample_table,
    ctx$result_list$max_multiples
  )
  tbl$truncSample_ID <- NULL
  report_table(
    tbl,
    caption = paste(
      "One row per sample, as the Sample View shows it. Binding values are",
      "percentages of the protein signal."
    ),
    # Concentrations and times as declared
    digits = ifelse(names(tbl) %in% ctx$units, NA, 2),
    wide = TRUE
  )
}

# Method ----

conv_settings <- function(ctx) {
  s <- ctx$settings
  rule <- hit_preference_rules[[s$hit_preference %||% "stoichiometry"]]$label
  rows <- data.frame(
    Parameter = c(
      "Peak Tolerance [Da]",
      "Max. Stoichiometry",
      "Preferred Assignment",
      "Binding Kinetics",
      if (length(ctx$units) == 2) "Units of the report",
      if (length(s$config_filename)) "Sample Configuration"
    ),
    Value = c(
      as.character(s$peak_tolerance %||% "–"),
      as.character(ctx$result_list$max_multiples %||% "–"),
      rule,
      if (length(ctx$result_list$kinetics)) "Yes" else "No",
      if (length(ctx$units) == 2) {
        paste(ctx$unit_view$conc_unit, "·", ctx$unit_view$time_unit)
      },
      if (length(s$config_filename)) basename(s$config_filename)
    )
  )
  paste0(
    report_values(rows, "Analysis settings"),
    report_values(ctx$decon_params, "Deconvolution of the spectra")
  )
}

conv_masses <- function(ctx, choices) {
  entries <- function(df, caption) {
    if (!nrow(df)) {
      return("")
    }
    report_table(
      data.frame(
        Mass = sub("&nbsp;", " ", df$label),
        Found = ifelse(df$present, "yes", "no"),
        Samples = df$count,
        check.names = FALSE
      ),
      caption,
      html = "Mass"
    )
  }
  parts <- lapply(choices$proteins$protein, function(protein) {
    rows <- ctx$hits[ctx$hits$Protein %in% protein, , drop = FALSE]
    paste0(
      "<h3 class=\"group\">", esc(protein), "</h3>",
      entries(
        protein_mass_entries(rows, declared_masses(ctx$protein_table, protein)),
        "Protein masses"
      ),
      entries(
        compound_mass_entries(
          rows,
          choices$compounds[[protein]]$compound,
          ctx$compound_table
        ),
        "Mass shifts of the compounds"
      )
    )
  })
  paste0(
    "<h3 class=\"group\">Declared masses</h3>",
    "<p>What was searched for, and in how many samples it was found.</p>",
    paste(unlist(parts), collapse = "\n")
  )
}

conv_terms <- function(ctx) {
  kinetics <- length(conv_kinetic_complexes(ctx)) > 0
  paste0(
    "<h3 class=\"group\">Explanation of terms</h3>",
    report_terms(c(
      "Binding [%]" = paste(
        "Share of a protein species carrying a compound, from the intensities",
        "of the deconvoluted peaks. It assumes the protein and its complexes",
        "ionise alike."
      ),
      "Tot. Binding [%]" = paste(
        "Binding of a sample's protein over all its complexes. Empty means no",
        "protein and no complex peak was found, which is not 0 %."
      ),
      "Correct [%]" = "Share of the deconvoluted signal the declared masses explain.",
      "Unmatched [%]" = "Share of the signal no declared mass explains.",
      "Stoichiometry" = "Number of compound molecules bound to one protein molecule.",
      if (kinetics) {
        c(
          "k<sub>obs</sub>" = "Rate at which the binding of one concentration approaches its plateau.",
          "k<sub>inact</sub>" = "Rate of the reaction step at saturating compound concentration.",
          "K<sub>I</sub>" = "Concentration at which half of k<sub>inact</sub> is reached.",
          "k<sub>inact</sub>/K<sub>I</sub>" = paste(
            "Second-order efficiency of the compound. It is determined even",
            "when the data do not saturate and the two constants on their own",
            "are not."
          ),
          "n.d." = "Not determinable from these data; the fit notes say why."
        )
      }
    ))
  )
}

# conv_decon_params(): The deconvolution settings the spectra came from ----
# They are in the UniDec configuration stored per sample; the retention-time
# window is not among them, so that row is left out rather than stated wrongly.
#' @export
conv_decon_params <- function(result_list) {
  config <- result_list$deconvolution[[1]]$config
  if (is.null(config) || !is.data.frame(config) || !nrow(config)) {
    return(NULL)
  }
  rows <- decon_param_rows(config)
  rows[rows$Parameter != "Retention Time [min]", , drop = FALSE]
}
