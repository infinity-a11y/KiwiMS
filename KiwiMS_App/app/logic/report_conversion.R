# app/logic/report_conversion.R
#
# Content of the Protein Conversion report; the report file and its dialog are
# in report.R. Every element is built from the run's result list through the
# same functions the result interface uses, so the report does not depend on
# which interface was opened.

box::use(
  app /
    logic /
    conversion_colors[
      default_color_variable,
      key_colors,
      key_marker_symbols,
      key_symbols,
      sample_level_colors,
      sample_view_colors,
      stats_groups,
    ],
  app / logic / conversion_labels[kinetic_symbols_html],
  app /
    logic /
    conversion_spectra[
      multiple_spectra,
      overview_choices,
      overview_colors,
      overview_subset,
      spectrum_sample_ids,
    ],
  app /
    logic /
    conversion_units[
      conc_display,
      convert_conc_keys,
      convert_kinact_ki_units,
      convert_kobs_result_units,
      convert_result_list_units,
    ],
  app /
    logic /
    distribution_plots[
      distribution_max_labels,
      overview_compound_distribution,
      overview_distribution_note,
    ],
  app /
    logic /
    hit_search[
      is_complex_row,
      hits_per_sample,
      max_observed_stoichiometry,
    ],
  app /
    logic /
    hits_tables[
      filter_hits_table,
      hits_col_choices,
      hits_view_table,
      sample_view_columns,
      sort_hits_table,
      transform_per_adduct,
    ],
  app / logic / kinetics_fit[proteoform_kinetics, select_complex_kinetics],
  app /
    logic /
    kinetics_plots[
      fmt_sci_html,
      make_binding_plot,
      make_binding_surface_plot,
      make_kinetics_plateau_plot,
      make_kinetics_residual_plot,
      make_kinetics_saturation_plot,
      make_kinetics_series_plot,
      make_kobs_plot,
    ],
  app /
    logic /
    mass_shifts[
      compound_mass_entries,
      declared_masses,
      protein_mass_entries,
    ],
  app /
    logic /
    proteoforms[
      has_proteoforms,
      proteoform_binding,
      proteoform_colors,
      proteoform_comparison_table,
      proteoform_kobs_plot,
      proteoform_limit_note,
      proteoform_paired_has_limits,
      proteoform_paired_plot,
    ],
  app /
    logic /
    stats_plots[
      batch_plate_heatmap,
      stats_boxplot,
      stats_histogram,
      stats_scatter,
      stats_violin,
    ],
  app /
    logic /
    deconvolution_functions[
      decon_param_rows,
      sample_uniscore,
      scale_spectrum,
      spectrum_plot
    ],
  app / logic / conversion_constants[hit_preference_rules],
  app / logic / unidec_params[conf_values],
  app /
    logic /
    report[
      esc,
      report_elements,
      report_figure,
      report_notes,
      report_params,
      report_parts,
      report_table,
      report_terms,
      report_tiles,
      report_values
    ],
  app /
    logic /
    report_deconvolution[
      chunks,
      decon_metrics,
      decon_overlay,
      decon_peaks_table,
      decon_results_table,
      decon_tables,
      decon_terms,
      decon_tiles,
      scene_beside_legend,
      thin_spectrum
    ],
)

box::use(
  rlang[`%||%`],
)

#' @export
conv_report_elements <- report_elements(
  list(
    "summary",
    "Results",
    "Summary",
    "Key figures and notes on interpretation",
    TRUE
  ),
  list(
    "hits_unified_tab",
    "Results",
    "Hits table",
    "All assignments of the run",
    TRUE
  ),
  list(
    "overview_cmp_dist",
    "Binding",
    "Compound distribution",
    "Binding per sample, one plot per protein",
    TRUE
  ),
  list(
    "overview_spectrum",
    "Binding",
    "Annotated spectra",
    "All samples of a protein in one figure",
    TRUE
  ),
  list(
    "kinetics",
    "Kinetics",
    "Constants and fit notes",
    "k<sub>inact</sub>, K<sub>I</sub> and k<sub>inact</sub>/K<sub>I</sub> with fit warnings",
    TRUE
  ),
  list(
    "binding",
    "Kinetics",
    "Binding curve",
    "Binding over time per concentration",
    TRUE
  ),
  list(
    "kobs",
    "Kinetics",
    "k<sub>obs</sub> curve",
    "k<sub>obs</sub> vs. concentration with the global fit",
    TRUE
  ),
  list(
    "kobs_result",
    "Kinetics",
    "Per-concentration fits",
    "k<sub>obs</sub> and plateau of each concentration",
    TRUE
  ),
  list("diag_residuals", "Fit diagnostics", "Global fit residuals", NA, FALSE),
  list(
    "diag_plateaus",
    "Fit diagnostics",
    "Plateau per concentration",
    NA,
    FALSE
  ),
  list(
    "diag_series",
    "Fit diagnostics",
    "k<sub>inact</sub>/K<sub>I</sub> by replicate series",
    NA,
    FALSE
  ),
  list("diag_saturation", "Fit diagnostics", "Saturation coverage", NA, FALSE),
  list(
    "proteoform_paired",
    "Proteoforms",
    "Paired binding",
    "Binding of every protein species",
    TRUE
  ),
  list(
    "proteoform_kobs",
    "Proteoforms",
    "k<sub>obs</sub> per proteoform",
    "Separate fit of each species; longer processing time",
    FALSE
  ),
  list(
    "proteoform_table",
    "Proteoforms",
    "Proteoform kinetics",
    "Constants per species; longer processing time",
    FALSE
  ),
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
  list(
    "decon_results",
    "Deconvolution",
    "Sample results",
    "Peaks and fit quality per sample",
    FALSE
  ),
  list(
    "decon_metrics",
    "Deconvolution",
    "Average metrics",
    "Mean and SD of the fit statistics",
    FALSE
  ),
  list(
    "decon_peaks",
    "Deconvolution",
    "Peak list",
    "Mass and intensity of every detected peak",
    FALSE
  ),
  list(
    "decon_planar",
    "Deconvolution",
    "All spectra, planar",
    "All samples on common axes",
    FALSE
  ),
  list(
    "decon_cubic",
    "Deconvolution",
    "All spectra, cubic",
    "All samples in a 3D view",
    FALSE
  ),
  list(
    "parameters",
    "Method",
    "Analysis settings",
    "Parameters of the run",
    TRUE
  ),
  list(
    "masses",
    "Method",
    "Declared masses",
    "Proteins and mass shifts with detection status",
    TRUE
  ),
  list(
    "terms",
    "Method",
    "Definitions",
    "Definitions of the reported quantities",
    TRUE
  ),
  list("log", "Method", "Protocol log", "Complete log of the run", FALSE)
)

# conv_report_view(): How the app draws the elements ----
# One rule for all of them: an element looks as its card does, with the card's
# settings or, where its interface was not opened yet (the input is NULL), with
# those it opens with. Not taken over is what only selects what is on screen
# (protein, compounds, sample, table rows), as the report covers everything.
# The report itself only switches things off a page has no room for: the names
# and the legend of many samples.
#
# `input` are the inputs of the result interfaces; `raw` is the hits table as
# it was calculated, whose columns the statistics are grouped by.
#' @export
conv_report_view <- function(input, hits, units, key, raw) {
  # Switches that are on, and off, when their card opens
  on <- function(id) !isFALSE(input[[id]])
  off <- function(id) isTRUE(input[[id]])
  groups <- stats_groups(raw, key)
  group <- function(id) {
    if (isTRUE(input[[id]] %in% groups$choices)) input[[id]] else groups$default
  }
  scale <- function(id) if (off(id)) "min100" else "minmax"
  sample_view <- identical(input$hits_per_adduct, "Sample View")

  list(
    color = input$color_variable %||% default_color_variable(key, units),
    truncate = on("truncate_names"),
    # Two switches the app sets anew for every protein
    protein = input$overview_protein_picker,
    compounds = input$overview_compound_picker,
    distribution = list(
      scale = input$overview_distribution_scale,
      labels = input$overview_distribution_labels,
      unmatched = on("overview_distribution_unmatched"),
      by_binding = off("overview_distribution_sort_binding")
    ),
    spectra = list(
      cubic = !identical(input$overview_spectrum_kind, "Planar"),
      by_binding = off("overview_spectrum_sort_binding"),
      labels = input$overview_spectrum_labels,
      symbols = input$overview_spectrum_symbols,
      legend = on("overview_spectrum_legend"),
      unmatched = off("overview_spectrum_unmatched"),
      uniscore = off("overview_spectrum_uniscore"),
      fit = on("overview_spectrum_fit")
    ),
    sample = list(
      labels = off("sample_view_spectrum_annotation"),
      shifts = on("sample_view_spectrum_diff"),
      unmatched = off("sample_view_spectrum_unmatched"),
      uniscore = off("sample_view_spectrum_uniscore"),
      fit = on("sample_view_spectrum_fit")
    ),
    binding = list(
      surface = identical(input$binding_view, "3d"),
      log_conc = off("surface_log_conc"),
      points = if (identical(input$binding_points, "mean")) {
        "mean"
      } else {
        "samples"
      },
      single = off("binding_show_single")
    ),
    kobs = list(
      extrapolation = off("kobs_show_extrapolation"),
      constants = off("kobs_show_constants"),
      two_step = off("kobs_show_two_step"),
      log_conc = off("kobs_log_conc"),
      proteoforms = on("kobs_show_proteoforms")
    ),
    plateaus_fit_y = on("diag_plateaus_fit_y"),
    paired_limits = on("paired_show_limits"),
    stats = list(
      metric = input$stats_show_metric %||% "Correct",
      scatter_group = group("stats_scatter_groupby"),
      scatter_full = off("stats_scatter_full_scale"),
      violin_group = group("stats_violin_groupby"),
      violin_points = off("stats_violin_show_points"),
      box_points = input$stats_boxplot_show_points %||% (nrow(hits) <= 100),
      box_fit = off("stats_boxplot_fit_box")
    ),
    plates = list(
      hit_rate = input$batch_heatmap_pct_cmp_var_select %||% "% Correct",
      scales = c(
        batch_heatmap_total_pct = scale(
          "batch_heatmap_total_pct_pct_scale_100"
        ),
        batch_heatmap_pct_cmp = scale("batch_heatmap_pct_cmp_pct_scale_100")
      )
    ),
    hits = list(
      sample_view = sample_view,
      columns = if (is.null(input$hits_per_adduct)) {
        hits_col_choices(hits, units)$selected
      } else {
        # NULL once every column was deselected
        input$hits_tab_col_select %||% character(0)
      }
    )
  )
}

# conv_report_unavailable(): Elements this result cannot show, with the reason
#' @export
conv_report_unavailable <- function(ctx) {
  out <- character(0)
  mark <- function(ids, reason) {
    out[ids] <<- reason
  }
  kinetics_ids <- c(
    "kinetics",
    "binding",
    "kobs",
    "kobs_result",
    "diag_residuals",
    "diag_plateaus",
    "diag_series",
    "diag_saturation"
  )
  proteoform_ids <- c(
    "proteoform_paired",
    "proteoform_kobs",
    "proteoform_table"
  )
  if (!length(conv_kinetic_complexes(ctx))) {
    mark(
      kinetics_ids,
      if (!length(ctx$result_list$kinetics)) {
        "No kinetics in this run"
      } else {
        "No complex with a k<sub>obs</sub> fit"
      }
    )
    mark(proteoform_ids, "No kinetics")
  } else if (
    !any(vapply(
      conv_kinetic_complexes(ctx),
      # The proteoform parts are built from the hits of a fitted complex, not
      # from those of the whole run
      function(key) {
        has_proteoforms(proteoform_binding(
          select_complex_kinetics(ctx$result_list, key)$kinetics_hits
        ))
      },
      logical(1)
    ))
  ) {
    mark(proteoform_ids, "No protein declared with multiple masses")
  }
  if (!conv_has_wells(ctx$hits)) {
    mark(
      grep("^batch_heatmap", conv_report_elements$id, value = TRUE),
      "No well positions assigned"
    )
  } else if (!length(ctx$units)) {
    mark(
      c("batch_heatmap_concentration", "batch_heatmap_time"),
      "No concentration or time declared"
    )
  }
  if (!length(ctx$log)) {
    mark("log", "No log available")
  }
  if (length(ctx$result_list$deconvolution) < 2) {
    mark(c("decon_planar", "decon_cubic"), "Requires at least two samples")
  }
  if (
    !any(vapply(
      ctx$result_list$deconvolution,
      function(d) NROW(d$error) > 0,
      NA
    ))
  ) {
    mark("decon_metrics", "No fit statistics available")
  }
  out
}

#' @export
conv_has_wells <- function(hits) {
  "Well" %in%
    names(hits) &&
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
conv_report <- function(
  ctx,
  selected,
  complexes = NULL,
  samples = character(0)
) {
  has <- function(id) id %in% selected
  hits <- ctx$hits
  complexes <- intersect(
    complexes %||% character(0),
    conv_kinetic_complexes(ctx)
  )
  samples <- intersect(samples, unique(hits$`Sample ID`))
  choices <- overview_choices(hits)
  proteins <- choices$proteins$protein

  parts <- report_parts(conv_report_elements, selected)
  part <- parts$part
  steps <- list()
  add <- function(section, title, label, run) {
    steps[[length(steps) + 1]] <<- list(
      section = section,
      title = title,
      label = label,
      run = run
    )
  }

  add("summary", "Summary", "Summary", function() {
    if (!has("summary")) {
      return("")
    }
    hits_view <- ctx$view$hits
    part(
      "summary",
      paste0(
        conv_tiles(ctx, log = has("log")),
        conv_summary_notes(
          ctx,
          choices,
          marked = has("hits_unified_tab") &&
            (hits_view$sample_view || "Preferred" %in% hits_view$columns)
        )
      )
    )
  })

  # Kinetics, one section per complex
  for (key in complexes) {
    local({
      key <- key
      title <- if (length(complexes) > 1) {
        paste("Kinetics –", key)
      } else {
        "Binding kinetics"
      }
      id <- paste0("kinetics_", match(key, complexes))
      # An element may be there for one complex and not for another
      where <- if (length(complexes) > 1) key
      part <- function(id, html) parts$part(id, html, where)
      kin <- NULL
      prepare <- function() {
        if (is.null(kin)) {
          kin <<- conv_kinetics(ctx, key)
        }
        kin
      }
      if (has("kinetics")) {
        add(id, title, paste("Kinetics,", key), function() {
          part(
            "kinetics",
            conv_kinetics_summary(prepare(), key, length(complexes) > 1)
          )
        })
      }
      for (el in c("binding", "kobs", "kobs_result")) {
        local({
          el <- el
          if (has(el)) {
            add(id, title, paste("Kinetics,", key), function() {
              part(el, conv_kinetics_part(prepare(), el, ctx$view))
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
          conv_diagnostics(prepare(), diagnostics, ctx$view, part)
        })
      }
      proteoforms <- intersect(
        c("proteoform_paired", "proteoform_kobs", "proteoform_table"),
        selected
      )
      if (length(proteoforms)) {
        add(id, title, paste("Proteoforms,", key), function() {
          conv_proteoforms(prepare(), proteoforms, ctx$view, part)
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
        title <- if (length(proteins) > 1) {
          paste("Binding –", protein)
        } else {
          "Relative binding"
        }
        where <- if (length(proteins) > 1) protein
        cmps <- choices$compounds[[protein]]$compound
        if (has("overview_cmp_dist")) {
          add(id, title, paste("Binding,", protein), function() {
            part(
              "overview_cmp_dist",
              conv_distribution(ctx, protein, cmps),
              where
            )
          })
        }
        if (has("overview_spectrum")) {
          add(id, title, paste("Spectra,", protein), function() {
            part(
              "overview_spectrum",
              conv_overview_spectra(
                ctx,
                protein,
                cmps,
                single = length(samples) > 0
              ),
              where
            )
          })
        }
      })
    }
  }

  if (length(samples)) {
    for (chunk in split(samples, (seq_along(samples) - 1) %/% 4)) {
      local({
        ids <- chunk
        add(
          "samples",
          "Individual sample spectra",
          "Sample spectra",
          function() {
            conv_sample_spectra(ctx, ids)
          }
        )
      })
    }
  }

  quality <- intersect(
    c("stats_histogram", "stats_scatter", "stats_boxplot", "stats_violin"),
    selected
  )
  if (length(quality)) {
    add("quality", "Data quality", "Data quality", function() {
      conv_quality(ctx, quality, part)
    })
  }

  maps <- intersect(
    grep("^batch_heatmap", conv_report_elements$id, value = TRUE),
    selected
  )
  if (length(maps) && conv_has_wells(hits)) {
    add("plates", "Plate maps", "Plate maps", function() {
      conv_plate_maps(ctx, maps, part)
    })
  }

  if (has("hits_unified_tab")) {
    add("hits", "Hits table", "Hits table", function() {
      part("hits_unified_tab", conv_hits_table(ctx))
    })
  }

  decon <- intersect(
    grep("^decon_", conv_report_elements$id, value = TRUE),
    selected
  )
  if (length(decon)) {
    conv_decon_steps(
      ctx,
      decon,
      function(label, run) add("deconvolution", "Deconvolution", label, run),
      part
    )
  }

  if (has("parameters") || has("masses") || has("terms")) {
    add("method", "Method", "Method", function() {
      paste0(
        if (has("parameters")) part("parameters", conv_settings(ctx)),
        if (has("masses")) part("masses", conv_masses(ctx, choices)),
        if (has("terms")) {
          part(
            "terms",
            conv_terms(
              ctx,
              decon = length(decon) > 0,
              sample_view = has("hits_unified_tab") && ctx$view$hits$sample_view
            )
          )
        }
      )
    })
  }
  if (has("log")) {
    add("log", "Protocol log", "Protocol log", function() {
      part(
        "log",
        paste0(
          "<p>Messages recorded during the analysis.</p><div class=\"log\">",
          log_html(ctx$log),
          "</div>"
        )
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
    steps = steps,
    missing = parts$missing
  )
}

# The log is HTML for the spans that colour its alerts and warnings, but names
# are in it as they were declared: any other markup is shown, not run
#' @export
log_html <- function(log) {
  log <- gsub(
    '<(?!/span>|span class="log-(warn|err)"( style="font-weight: bold;")?>)',
    "&lt;",
    gsub("<br>", "\n", log, fixed = TRUE),
    perl = TRUE
  )
  # The rate constants with their subscripts; a "KI" in a name stays as it is
  log <- gsub(
    "(?<=kinact/|kinact, )KI\\b|\\bKI(?= [±≤=])",
    "K<sub>I</sub>",
    log,
    perl = TRUE
  )
  gsub("\\bkinact\\b", "k<sub>inact</sub>", log, perl = TRUE)
}

# Summary ----

# The cards of the app's Protocol tab, with the same figures
conv_tiles <- function(ctx, log = FALSE) {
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
      if (length(x) > 1) sprintf("± %.1f %% SD", stats::sd(x)) else ""
    )
  }
  named <- function(x) {
    x <- trimws(as.character(x))
    length(unique(x[!is.na(x) & nzchar(x)]))
  }
  counts <- ctx$log_counts
  messages <- function(n) {
    if (isTRUE(n > 0)) {
      if (log) "see the protocol log" else "in the protocol log of the run"
    } else if (length(n)) {
      "none reported"
    } else {
      "no log available"
    }
  }
  stoich <- max_observed_stoichiometry(hits)
  tolerance <- ctx$settings$peak_tolerance
  limit <- ctx$result_list$max_multiples
  report_tiles(list(
    c(
      "Samples",
      n_samples,
      sprintf("%d with at least one hit", sum(per_sample > 0))
    ),
    c("Hits", sum(is_complex_row(hits)), "assigned complex peaks"),
    c(
      "Hits per sample",
      max(per_sample),
      if (length(unique(per_sample)) == 1) {
        "in each sample"
      } else {
        sprintf("maximum, range %d – %d", min(per_sample), max(per_sample))
      }
    ),
    c(
      "Proteins detected",
      # Not one whose samples have no protein or complex peak
      named(hits$Protein[
        !is.na(suppressWarnings(as.numeric(hits$`Tot. Binding [%]`)))
      ]),
      sprintf("of %d declared", named(ctx$protein_table[[1]]))
    ),
    c(
      "Compounds detected",
      named(hits$`Cmp Name`[is_complex_row(hits)]),
      sprintf("of %d declared", named(ctx$compound_table[[1]]))
    ),
    c("Correct", mean_sd(one_row$`Correct [%]`)),
    c("Unmatched", mean_sd(one_row$`Unmatched [%]`)),
    c(
      "Peak tolerance",
      if (length(tolerance)) paste(esc(format(tolerance)), "Da") else "–",
      "maximum mass deviation"
    ),
    c(
      "Max. stoichiometry",
      if (is.na(stoich)) "–" else stoich,
      if (length(limit)) {
        paste("search limit:", esc(limit))
      } else {
        "highest assigned"
      }
    ),
    c("Alerts", counts$n_err %||% "–", messages(counts$n_err)),
    c("Warnings", counts$n_warn_total %||% "–", messages(counts$n_warn_total))
  ))
}

# What the reader needs in order not to overread the results. `marked`:
# whether the report has a hits table that marks the preferred assignments.
conv_summary_notes <- function(ctx, choices, marked = TRUE) {
  hits <- ctx$hits
  notes <- character(0)
  nd <- sum(is.na(suppressWarnings(as.numeric(
    hits$`Tot. Binding [%]`[!duplicated(hits$`Sample ID`)]
  ))))
  if (nd > 0) {
    notes <- c(
      notes,
      sprintf(
        paste(
          "%d sample(s) without a protein or complex peak. Their binding is",
          "undetermined, not zero."
        ),
        nd
      )
    )
  }
  # A compound may miss one protein and bind another
  no_hit <- setdiff(
    unlist(lapply(choices$compounds, function(d) d$compound[!d$hit])),
    unlist(lapply(choices$compounds, function(d) d$compound[d$hit]))
  )
  if (length(no_hit)) {
    notes <- c(
      notes,
      paste0(
        "Declared compounds without hits: ",
        paste0("<b class=\"name\">", esc(no_hit), "</b>", collapse = ", "),
        "."
      )
    )
  }
  excluded <- ctx$excluded_samples
  if (length(excluded)) {
    notes <- c(
      notes,
      paste0(
        length(excluded),
        " sample(s) excluded from the analysis: ",
        paste(esc(excluded), collapse = ", "),
        "."
      )
    )
  }
  without_kinetics <- Filter(
    function(k) is.null(k$binding_kobs_result),
    ctx$result_list$kinetics
  )
  if (length(without_kinetics)) {
    notes <- c(
      notes,
      paste0(
        "No kinetics for ",
        paste(
          vapply(
            names(without_kinetics),
            function(key) {
              paste0(
                "<b>",
                esc(key),
                "</b> (",
                kinetic_symbols_html(
                  without_kinetics[[key]]$reason %||% "k_obs fit not possible"
                ),
                ")"
              )
            },
            character(1)
          ),
          collapse = ", "
        ),
        "."
      )
    )
  }
  if (any(hits$Preferred %in% "FALSE")) {
    notes <- c(
      notes,
      paste(
        "Some peaks match several assignments. One was selected by the preference",
        if (marked) {
          "rule; the others are marked as not preferred in the hits table."
        } else {
          "rule."
        }
      )
    )
  }
  report_notes(notes, "Notes on interpretation", "warn")
}

# Kinetics ----

# Everything one complex's figures need, in the units of the report
conv_kinetics <- function(ctx, key) {
  rl <- select_complex_kinetics(ctx$result_list, key)
  view <- ctx$unit_view
  # The units come from the column names of the table that was loaded. All that
  # is made of them here is HTML; the figures and the conversion take `view`.
  html_view <- view
  html_view[c("conc_unit", "time_unit")] <- list(
    esc(view$conc_unit),
    esc(view$time_unit)
  )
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
  original <- convert_result_list_units(rl, view)
  # Every protein species fitted on its own: takes seconds, so once and only
  # when an element shows it
  species <- proteoform_binding(rl$kinetics_hits)
  fits <- NULL
  species_fits <- function() {
    if (is.null(fits)) {
      fit <- if (identical(key, ctx$current_complex)) ctx$proteoform_fit
      if (!length(excluded)) {
        fit <- fit %||% rl$proteoform_fit
      }
      fit <- fit %||%
        proteoform_kinetics(
          rl$kinetics_hits,
          units = vapply(
            view$source_units[c("Concentration", "Time")],
            function(x) gsub(".*\\[(.+)\\].*", "\\1", x),
            ""
          ),
          conc_time = view$source_units,
          settings = original$kinact_ki_result$Settings
        )
      fits <<- lapply(fit, function(k) {
        k$binding_kobs_result <- convert_kobs_result_units(
          k$binding_kobs_result,
          view
        )
        k$kinact_ki_result <- convert_kinact_ki_units(k$kinact_ki_result, view)
        k
      })
    }
    fits
  }
  list(
    key = key,
    species = species,
    species_fits = species_fits,
    # As the k_obs figures take them
    species_kobs = function() {
      lapply(species_fits(), function(k) {
        list(
          kobs = k$binding_kobs_result$kobs_result_table,
          kinact_ki = k$kinact_ki_result,
          limit_share = if (k$n_samples > 0) k$n_limit / k$n_samples
        )
      })
    },
    original = original,
    results = convert_result_list_units(shown, view),
    excluded = excluded,
    units = view$units,
    view = html_view,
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
      "k<sub>inact</sub>/K<sub>I</sub>",
      "–",
      "fit failed"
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
          paste0(view$conc_unit, "⁻¹ ", view$time_unit, "⁻¹")
        ),
        paste0(
          if (!is.na(ratio[["Std. Error"]])) {
            paste("±", fmt(ratio[["Std. Error"]]))
          },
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
  paste0("<br>95 % CI ", fmt_sci_html(ci[1]), " – ", fmt_sci_html(ci[2]))
}

conv_kinetics_notes <- function(kin) {
  res <- kin$results$kinact_ki_result
  notes <- character(0)
  if (is.null(res)) {
    notes <- c(
      notes,
      paste(
        "The k<sub>inact</sub>/K<sub>I</sub> fit failed. The k<sub>obs</sub>",
        "values of the individual concentrations are unaffected."
      )
    )
  } else {
    notes <- c(
      notes,
      vapply(
        res$Warnings,
        function(w) {
          paste0(
            "<b>",
            kinetic_symbols_html(w$title),
            "</b> ",
            kinetic_symbols_html(w$detail)
          )
        },
        character(1)
      )
    )
    if (isFALSE(res$Two_Step$within_ci)) {
      notes <- c(
        notes,
        paste(
          "<b>Two-step fit</b> The classic two-step estimate lies outside the 95 %",
          "CI of the global fit, possibly due to uncertain values at high",
          "concentrations."
        )
      )
    }
  }
  skipped <- kin$original$binding_kobs_result$skipped
  if (!is.null(skipped) && nrow(skipped)) {
    notes <- c(
      notes,
      paste0(
        "<b>Concentrations not fitted</b> ",
        paste(
          sprintf(
            "%s %s (%s)",
            esc(conc_display(skipped$concentration)),
            kin$view$conc_unit,
            kinetic_symbols_html(skipped$reason)
          ),
          collapse = "; "
        )
      )
    )
  }
  if (length(kin$excluded)) {
    notes <- c(
      notes,
      paste0(
        "<b>Excluded by the analyst</b> ",
        paste(
          esc(conc_display(unname(convert_conc_keys(kin$excluded, kin$view)))),
          kin$view$conc_unit
        ) |>
          paste(collapse = ", "),
        ". Figures and constants are based on the remaining concentrations."
      )
    )
  }
  notes <- c(
    notes,
    paste(
      "Confidence intervals assume independent incubations; repeated injections",
      "of one incubation lead to underestimated intervals."
    )
  )
  report_notes(notes, "Fit notes", "warn")
}

conv_kinetics_part <- function(kin, element, view) {
  res <- kin$results
  switch(
    element,
    binding = conv_binding_curve(kin, view$binding),
    kobs = {
      proteoforms <- view$kobs$proteoforms && has_proteoforms(kin$species)
      report_figure(
        make_kobs_plot(
          kinact_ki_result = res$kinact_ki_result,
          colors = kin$colors,
          symbol_map = kin$symbols,
          units = kin$units,
          show_extrapolation = view$kobs$extrapolation,
          show_constants = view$kobs$constants,
          show_two_step = view$kobs$two_step,
          log_conc = view$kobs$log_conc,
          proteoforms = if (proteoforms) kin$species_kobs(),
          proteoform_palette = if (proteoforms) {
            proteoform_colors(kin$species$species)
          },
          kobs_table = res$binding_kobs_result$kobs_result_table
        ),
        "k<sub>obs</sub> curve",
        paste0(
          "k<sub>obs</sub> of each concentration",
          if (!is.null(res$kinact_ki_result)) " with the global fit",
          if (proteoforms) {
            paste(
              if (is.null(res$kinact_ki_result)) " with" else " and",
              "the separate fit of each proteoform"
            )
          },
          "."
        ),
        height = 440
      )
    },
    kobs_result = conv_kobs_table(kin)
  )
}

conv_binding_curve <- function(kin, view) {
  res <- kin$results
  if (view$surface && !is.null(res$kinact_ki_result)) {
    plot <- plotly::plotly_build(make_binding_surface_plot(
      res$kinact_ki_result,
      res$binding_kobs_result,
      kin$colors,
      kin$units,
      log_conc = view$log_conc
    ))
    # Closer than in the app's cards, which are less wide
    plot$x$layout$scene$camera$eye <- list(x = 1.4, y = -1.48, z = 0.76)
    return(report_figure(
      plot,
      "Binding surface",
      "Global fit over time and concentration. Points: individual samples.",
      height = 520,
      built = TRUE
    ))
  }
  report_figure(
    make_binding_plot(
      kobs_result = res$binding_kobs_result,
      colors = kin$colors,
      symbol_map = kin$symbols,
      units = kin$units,
      points = view$points,
      kinact_ki_result = res$kinact_ki_result,
      show_single = view$single
    ),
    "Binding curve",
    paste(
      if (is.null(res$kinact_ki_result)) {
        "Binding over time with a separate fit of each concentration."
      } else {
        "Binding over time with the global fit per concentration."
      },
      if (view$points == "mean") {
        "Points: mean ± SD."
      } else {
        "Points: individual samples."
      }
    ),
    height = 460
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
      "k<sub>obs</sub> and binding plateau from separate fits of each",
      "concentration. Excluded concentrations are not listed."
    ),
    labels = c(
      paste0("Conc. [", unit$conc_unit, "]"),
      paste0("k<sub>obs</sub> [", unit$time_unit, "⁻¹]"),
      paste0("SE [", unit$time_unit, "⁻¹]"),
      "Plateau [%]"
    ),
    # Three significant digits of the smallest value: a rate per second is
    # thousandths of one per minute
    digits = c(
      0,
      significant_decimals(out$kobs),
      significant_decimals(out$se),
      1
    )
  )
}

significant_decimals <- function(x) {
  x <- abs(x[is.finite(x) & x != 0])
  if (!length(x)) 2 else min(max(2 - floor(log10(min(x))), 0), 10)
}

conv_diagnostics <- function(kin, elements, view, part) {
  res <- kin$results$kinact_ki_result
  if (is.null(res)) {
    return(report_notes(
      "Fit diagnostics not available: the global fit failed.",
      type = "warn"
    ))
  }
  figure <- function(el) {
    spec <- switch(
      el,
      diag_residuals = list(
        "Global fit residuals",
        "Measured minus fitted binding, ±2 SD dotted. Trends indicate misfit.",
        function() {
          make_kinetics_residual_plot(
            res,
            kin$colors,
            kin$units,
            "light",
            kin$symbols,
            label_sd = FALSE
          )
        }
      ),
      diag_plateaus = list(
        "Plateau per concentration",
        "Observed binding vs. fitted plateau; large gaps imply extrapolation.",
        function() {
          make_kinetics_plateau_plot(
            res,
            kin$colors,
            kin$units,
            "light",
            kin$symbols,
            fit_y = view$plateaus_fit_y
          )
        }
      ),
      diag_series = list(
        "k<sub>inact</sub>/K<sub>I</sub> by replicate series",
        "Separate fit of each replicate series.",
        function() {
          if (!is.null(res$Series)) {
            make_kinetics_series_plot(res, kin$units, "light")
          }
        }
      ),
      diag_saturation = list(
        "Saturation coverage",
        "Coverage of the saturating range by the measured concentrations.",
        function() {
          make_kinetics_saturation_plot(
            res,
            kin$colors,
            kin$units,
            "light",
            kin$symbols
          )
        }
      )
    )
    part(el, report_figure(spec[[3]](), spec[[1]], spec[[2]], height = 360))
  }
  figures <- vapply(elements, figure, character(1))
  paste0(
    "<h3 class=\"group\">Fit diagnostics</h3>",
    '<div class="grid2">',
    paste(figures, collapse = "\n"),
    "</div>"
  )
}

conv_proteoforms <- function(kin, elements, view, part) {
  binding <- kin$species
  if (!has_proteoforms(binding)) {
    for (el in elements) {
      part(el, "")
    }
    return("")
  }
  colors <- proteoform_colors(binding$species)
  parts <- character(0)
  if ("proteoform_paired" %in% elements) {
    show_limits <- view$paired_limits && proteoform_paired_has_limits(binding)
    parts <- c(
      parts,
      part(
        "proteoform_paired",
        report_figure(
          proteoform_paired_plot(
            binding,
            colors = colors,
            show_limits = show_limits
          ),
          "Paired binding per proteoform",
          paste0(
            "Binding of each declared protein species in the same sample.",
            if (show_limits) " Open symbols: value at a detection limit."
          ),
          height = 400
        )
      )
    )
  }
  if ("proteoform_kobs" %in% elements) {
    pooled <- kin$results
    parts <- c(
      parts,
      part(
        "proteoform_kobs",
        report_figure(
          proteoform_kobs_plot(
            c(
              list(
                Pooled = list(
                  kobs = pooled$binding_kobs_result$kobs_result_table,
                  kinact_ki = pooled$kinact_ki_result
                )
              ),
              kin$species_kobs()
            ),
            colors = colors,
            units = kin$units
          ),
          "k<sub>obs</sub> per proteoform",
          "Separate fit of each species, compared with the pooled fit.",
          height = 400
        )
      )
    )
  }
  if ("proteoform_table" %in% elements) {
    tbl <- proteoform_comparison_table(
      kin$species_fits(),
      pooled = kin$results$kinact_ki_result,
      binding = binding,
      view = kin$view
    )
    parts <- c(
      parts,
      part(
        "proteoform_table",
        report_table(
          tbl,
          "Proteoform kinetics",
          paste(
            "Constants of each species compared with the pooled fit of the protein.",
            "Δ vs Pooled: relative difference in k<sub>inact</sub>/K<sub>I</sub>.",
            "Δ Binding vs Reference: mean difference in binding to the reference",
            "species in the same samples (± SD, n = samples). Limit Values: values",
            "at a detection limit / all values."
          ),
          html = names(tbl),
          labels = gsub(" ?<sub>(&thinsp;| )?", "<sub>", names(tbl))
        )
      )
    )
  }
  limits <- unique(stats::na.omit(proteoform_limit_note(binding$limit)))
  paste0(
    "<h3 class=\"group\">Proteoforms</h3>",
    paste(parts, collapse = "\n"),
    report_notes(esc(limits), type = "warn")
  )
}

# Binding ----

# The app sets the label and symbol switches anew for what is picked. They only
# apply to a figure of the same protein with all of its compounds.
conv_on_screen <- function(ctx, protein, compounds) {
  picked <- ctx$view$compounds
  identical(protein, ctx$view$protein) &&
    (is.null(picked) || setequal(picked, compounds))
}

conv_distribution <- function(ctx, protein, compounds) {
  shown <- ctx$hits$Protein %in% protein & ctx$hits$`Cmp Name` %in% compounds
  view <- ctx$view$distribution
  plot <- overview_compound_distribution(
    hits_summary = ctx$hits,
    protein = protein,
    compounds = compounds,
    color_variable = ctx$view$color,
    truncate_names = ctx$view$truncate,
    key = ctx$key,
    distribution_scale = view$scale,
    # The names of many samples leave the bars no room
    distribution_labels = if (
      length(compounds) == 1 &&
        length(unique(ctx$hits$`Sample ID`[shown])) > distribution_max_labels
    ) {
      FALSE
    } else if (conv_on_screen(ctx, protein, compounds)) {
      view$labels
    },
    sample_order = if (!view$by_binding) ctx$key$samples,
    show_unmatched = view$unmatched
  )
  if (is.null(plot)) {
    return(report_notes(
      if (length(compounds)) {
        esc(overview_distribution_note(ctx$hits, protein, compounds))
      } else {
        "No compound declared for the samples of this protein."
      },
      type = if (length(compounds)) "warn" else "info"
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
    paste0(
      "Stacked by stoichiometry.",
      if (view$unmatched) " Circles: signal not explained by a declared mass."
    ),
    height = 420,
    built = TRUE
  )
}

conv_overview_spectra <- function(ctx, protein, compounds, single = FALSE) {
  hits <- ctx$hits
  view <- ctx$view$spectra
  color <- ctx$view$color
  subset <- overview_subset(hits, protein, compounds)
  samples <- spectrum_sample_ids(
    subset,
    "Protein",
    protein,
    sort_by_binding = view$by_binding,
    by_mean = TRUE
  )
  if (!view$by_binding) {
    samples <- samples[order(match(samples, ctx$key$samples))]
  }
  n <- length(samples)
  if (!n) {
    return("")
  }
  colors <- overview_colors(
    hits,
    protein,
    compounds,
    variable = color,
    key = ctx$key,
    trunc = ctx$view$truncate
  )
  symbols <- if (color == "Compounds") {
    key_marker_symbols(ctx$key, "Compounds", names(colors))
  }
  if (n == 1) {
    return(report_figure(
      spectrum_plot(
        sample = ctx$result_list$deconvolution[[samples]],
        color_cmp = colors,
        symbol_cmp = symbols,
        color_variable = color_mode(color),
        show_mass_diff = FALSE,
        show_unmatched = view$unmatched,
        fit_range = view$fit,
        uniscore = if (view$uniscore) {
          sample_uniscore(ctx$result_list$deconvolution[[samples]])
        }
      ),
      "Spectrum",
      esc(samples),
      height = 420,
      built = TRUE
    ))
  }
  own <- conv_on_screen(ctx, protein, compounds)
  short <- unique(hits[c("Sample ID", "truncSample_ID")])
  names(short) <- c("original", "truncated")
  plot <- multiple_spectra(
    results_list = ctx$result_list,
    samples = samples,
    cubic = view$cubic,
    color_cmp = colors,
    symbol_cmp = symbols,
    truncated = if (ctx$view$truncate) short else FALSE,
    color_variable = color_mode(color),
    hits_summary = hits,
    labels_show = if (own) view$labels,
    symbols_show = (if (own) view$symbols) %||% (n <= 20),
    # A legend of more than a dozen sample names takes the width the
    # spectra need, and a printed page cuts it off.
    legend_show = view$legend && n <= 12,
    unmatched_show = view$unmatched,
    fit_range = view$fit,
    uniscore = view$uniscore
  )
  report_figure(
    if (view$cubic) scene_beside_legend(plot) else plot,
    "Annotated spectra",
    sprintf(
      "%d samples of %s %s, coloured by %s%s.",
      n,
      esc(protein),
      if (view$cubic) "in a 3D view" else "on common axes",
      esc(sub("s$", "", tolower(color))),
      if (single && n > 12) " (see the individual spectra)" else ""
    ),
    height = if (view$cubic) 680 else 480,
    built = TRUE
  )
}

# The spectra colour either compounds or samples; a sample's colour may stand
# for its concentration or time
color_mode <- function(variable) {
  if (variable == "Compounds") "Compounds" else "Samples"
}

conv_sample_spectra <- function(ctx, samples) {
  view <- ctx$view$sample
  color <- ctx$view$color
  figures <- vapply(
    samples,
    function(s) {
      colors <- sample_view_colors(ctx$hits, ctx$key, color, s)
      plot <- spectrum_plot(
        sample = ctx$result_list$deconvolution[[s]],
        color_cmp = colors,
        symbol_cmp = if (color == "Compounds") {
          key_marker_symbols(ctx$key, "Compounds", names(colors))
        },
        color_variable = color_mode(color),
        show_peak_labels = view$labels,
        show_mass_diff = view$shifts,
        show_unmatched = view$unmatched,
        fit_range = view$fit,
        uniscore = if (view$uniscore) {
          sample_uniscore(ctx$result_list$deconvolution[[s]])
        },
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

conv_quality <- function(ctx, elements, part) {
  raw <- ctx$result_list$hits_summary
  view <- ctx$view$stats
  metric <- view$metric
  hit_rate <- metric != "Unmatched"
  rate <- if (hit_rate) "Hit rate" else "Unmatched signal"
  # "protein", "concentration [µM]": the unit is whatever the loaded table had
  # in its column name
  group_name <- function(column) {
    esc(paste0(tolower(substr(column, 1, 1)), substring(column, 2)))
  }
  figure <- function(el) {
    spec <- switch(
      el,
      stats_histogram = list(
        paste(rate, "distribution"),
        sprintf(
          "Number of samples per share of %s signal.",
          if (hit_rate) "explained" else "unmatched"
        ),
        function() stats_histogram(raw, show = metric)
      ),
      stats_scatter = list(
        paste(
          "Binding vs.",
          tolower(rate),
          "by",
          group_name(view$scatter_group)
        ),
        sprintf(
          paste(
            "High binding at a %s may be unreliable, as much of the signal is",
            "not explained by the declared masses."
          ),
          if (hit_rate) "low hit rate" else "high unmatched share"
        ),
        # The legend above the plot: beside it, long names take half the figure.
        # What it lists is in the title of the figure.
        function() {
          stats_scatter(
            raw,
            full_scale = view$scatter_full,
            group_by = view$scatter_group,
            key = ctx$key,
            show = metric,
            jitter = 0
          ) |>
            plotly::layout(
              legend = list(
                orientation = "h",
                title = list(text = ""),
                xref = "paper",
                x = 0,
                xanchor = "left",
                yref = "paper",
                y = 1.02,
                yanchor = "bottom"
              ),
              margin = list(r = 95)
            )
        }
      ),
      stats_boxplot = list(
        paste(rate, "summary"),
        "Median and spread over all samples.",
        function() {
          stats_boxplot(
            raw,
            show_points = view$box_points,
            show = metric,
            fit_box = view$box_fit
          )
        }
      ),
      stats_violin = list(
        paste(rate, "by", group_name(view$violin_group)),
        "Distribution of the samples of each group.",
        function() {
          stats_violin(
            raw,
            group_by = view$violin_group,
            key = ctx$key,
            show_points = view$violin_points,
            show = metric
          )
        }
      )
    )
    part(el, report_figure(spec[[3]](), spec[[1]], spec[[2]], height = 340))
  }
  paste0(
    '<div class="grid2">',
    paste(vapply(elements, figure, character(1)), collapse = "\n"),
    "</div>",
    report_notes(
      paste(
        "Hit rate (Correct): share of the deconvoluted signal explained by the",
        "declared masses; Unmatched: the remainder. Low Correct or high",
        "Unmatched values indicate undeclared species, an insufficient peak",
        "tolerance or noise."
      )
    )
  )
}

conv_plate_maps <- function(ctx, elements, part) {
  raw <- ctx$result_list$hits_summary
  view <- ctx$view$plates
  variables <- c(
    batch_heatmap_total_pct = "Total % Binding",
    batch_heatmap_pct_cmp = view$hit_rate,
    batch_heatmap_compound = "Compound",
    batch_heatmap_protein = "Protein",
    batch_heatmap_concentration = "Concentration",
    batch_heatmap_time = "Time"
  )
  labels <- c(
    batch_heatmap_total_pct = "Total binding",
    batch_heatmap_pct_cmp = if (view$hit_rate == "% Unmatched") {
      "Unmatched signal"
    } else {
      "Hit rate (Correct)"
    },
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
        batch_plate_heatmap(
          raw,
          variable = variables[[el]],
          key = ctx$key,
          scale_mode = if (el %in% names(view$scales)) {
            view$scales[[el]]
          } else {
            "minmax"
          }
        )
      )
      # The wells carry numbers when there are many names. A legend longer
      # than the plate is high is a list under the maps instead.
      numbered <- vapply(
        plot$x$data,
        function(t) {
          isTRUE(t$showlegend) && grepl("^[0-9]+ \u00b7 ", t$name %||% "")
        },
        logical(1)
      )
      if (sum(numbered) > 12) {
        names <- vapply(plot$x$data[numbered], function(t) t$name, "")
        keys <<- c(
          keys,
          paste0(
            '<div class="key"><h3>Key: ',
            labels[[el]],
            "</h3>",
            '<ul style="columns:',
            ceiling(min(max(nchar(names)), 60) * 0.9),
            'ch">',
            paste0("<li>", esc(names), "</li>", collapse = ""),
            "</ul></div>"
          )
        )
        plot$x$data[numbered] <- lapply(plot$x$data[numbered], function(t) {
          t$showlegend <- FALSE
          t
        })
      }
      part(el, report_figure(plot, labels[[el]], height = 330, built = TRUE))
    },
    character(1)
  )
  paste0(
    "<p>Samples by well position, for the detection of positional effects.</p>",
    '<div class="grid2">',
    paste(figures, collapse = "\n"),
    "</div>",
    paste(keys, collapse = "\n")
  )
}

conv_hits_table <- function(ctx) {
  view <- ctx$view$hits
  tbl <- if (view$sample_view) {
    transform_per_adduct(
      filter_hits_table(
        sort_hits_table(ctx$hits, ctx$units),
        selected_cols = names(ctx$hits),
        units = ctx$units
      ),
      ctx$protein_table,
      ctx$compound_table,
      ctx$sample_table,
      ctx$result_list$max_multiples
    ) |>
      sample_view_columns(view$columns, ctx$units)
  } else {
    hits_view_table(ctx$hits, view$columns, ctx$units)
  }
  tbl$truncSample_ID <- NULL
  report_table(
    tbl,
    caption = paste(
      if (view$sample_view) {
        "One row per sample."
      } else {
        "One row per assigned peak."
      },
      "Binding values in % of the protein signal."
    ),
    # Concentrations and times as declared
    digits = ifelse(
      names(tbl) %in% ctx$units,
      NA,
      ifelse(endsWith(names(tbl), "[%]"), 1, 2)
    ),
    wide = TRUE
  )
}

# Deconvolution ----

# The elements of the Deconvolution report for the samples of this result, from
# the result itself: the run's database may have moved or changed since.
# `add(label, run)` adds a step of the report, `part` is that of report_parts().
conv_decon_steps <- function(ctx, elements, add, part) {
  has <- function(id) id %in% elements
  runs <- ctx$result_list$deconvolution
  samples <- intersect(ctx$key$samples, names(runs))
  bind <- function(field, columns) {
    rows <- lapply(samples, function(s) {
      d <- runs[[s]][[field]]
      if (NROW(d)) cbind(d[columns], sample = s)
    })
    do.call(rbind, rows) %||%
      data.frame(
        sample = character(0),
        mass = numeric(0),
        intensity = numeric(0)
      )
  }
  statistics <- function() {
    d <- bind("error", c("Key", "Value"))
    d$Value <- suppressWarnings(as.numeric(d$Value))
    d
  }

  if (has("decon_results") || has("decon_peaks")) {
    add("Deconvolution results", function() {
      res <- decon_tables(
        bind("peaks", c("mass", "intensity")),
        statistics(),
        samples,
        done = samples
      )
      paste0(
        sprintf(
          "<p>Deconvolution of the %d converted sample%s.</p>",
          length(samples),
          if (length(samples) == 1) "" else "s"
        ),
        if (has("decon_results")) {
          part(
            "decon_results",
            paste0(
              decon_tiles(res$table),
              decon_results_table(res$table, title = "Sample results")
            )
          )
        },
        if (has("decon_peaks")) {
          part("decon_peaks", decon_peaks_table(res$peaks))
        }
      )
    })
  }
  if (has("decon_metrics")) {
    add("Average metrics", function() {
      part("decon_metrics", decon_metrics(statistics(), length(samples)))
    })
  }
  kinds <- c("planar", "cubic")[c(has("decon_planar"), has("decon_cubic"))]
  if (!length(kinds)) {
    return(invisible())
  }
  spectra <- new.env(parent = emptyenv())
  # A few at a time, so the progress moves and Cancel works
  for (chunk in chunks(samples, 24)) {
    local({
      ids <- chunk
      add("Reading the spectra", function() {
        for (s in ids) {
          d <- scale_spectrum(runs[[s]]$mass, runs[[s]]$peaks)
          if (!is.null(d)) {
            spectra[[s]] <- thin_spectrum(d, 4000)
          }
        }
        ""
      })
    })
  }
  for (kind in kinds) {
    local({
      kind <- kind
      add(paste("All spectra,", kind), function() {
        data <- mget(samples, spectra, ifnotfound = list(NULL))
        part(
          paste0("decon_", kind),
          decon_overlay(
            data,
            kind,
            # A sample has one colour in the whole report
            colors = sample_level_colors(ctx$key, "Samples", samples)
          )
        )
      })
    })
  }
}

# Method ----

# The ampersand last: "&amp;lt;" is the text "&lt;"
html_entities <- c(
  "&nbsp;" = " ",
  "&middot;" = "\u00b7",
  "&lt;" = "<",
  "&gt;" = ">",
  "&amp;" = "&"
)

conv_settings <- function(ctx) {
  s <- ctx$settings
  rule <- hit_preference_rules[[s$hit_preference %||% "stoichiometry"]]$label
  rows <- data.frame(
    Parameter = c(
      "Peak Tolerance [Da]",
      "Max. Stoichiometry",
      "Preferred Assignment",
      "Binding Kinetics",
      if (length(ctx$units) == 2) "Report Units",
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
    report_params(
      ctx$decon_params$rows,
      ctx$decon_params$values,
      "Deconvolution parameters"
    )
  )
}

conv_masses <- function(ctx, choices) {
  # The labels are HTML, of a name and a mass
  plain <- function(html) {
    for (i in seq_along(html_entities)) {
      html <- gsub(
        names(html_entities)[i],
        html_entities[[i]],
        html,
        fixed = TRUE
      )
    }
    html
  }
  entries <- function(df, title) {
    if (!nrow(df)) {
      return("")
    }
    report_table(
      data.frame(
        Mass = plain(df$label),
        Detected = ifelse(df$present, "yes", "no"),
        Samples = df$count
      ),
      title,
      even = TRUE
    )
  }
  parts <- lapply(choices$proteins$protein, function(protein) {
    rows <- ctx$hits[ctx$hits$Protein %in% protein, , drop = FALSE]
    paste0(
      "<h3 class=\"group\">",
      esc(protein),
      "</h3>",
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
        "Compound mass shifts"
      )
    )
  })
  if (!length(parts)) {
    return("")
  }
  paste0(
    "<h3 class=\"group\">Declared masses</h3>",
    "<p>Declared masses and the number of samples in which each was detected.</p>",
    paste(unlist(parts), collapse = "\n")
  )
}

conv_terms <- function(ctx, decon = FALSE, sample_view = FALSE) {
  kinetics <- length(conv_kinetic_complexes(ctx)) > 0
  paste0(
    "<h3 class=\"group\">Definitions</h3>",
    report_terms(c(
      "Binding [%]" = paste(
        "Share of a protein species carrying a compound, calculated from the",
        "deconvoluted peak intensities. Assumes equal ionisation of the",
        "protein and its complexes."
      ),
      "Tot. Binding [%]" = paste(
        "Binding summed over all complexes of the protein in a sample. Missing",
        "values: no protein or complex peak detected (not equivalent to 0 %)."
      ),
      "Correct [%]" = "Share of the deconvoluted signal explained by the declared masses.",
      "Unmatched [%]" = "Share of the deconvoluted signal not explained by a declared mass.",
      "Stoichiometry" = "Number of compound molecules bound per protein molecule.",
      if (sample_view) {
        c(
          "PF1, PF2, …" = "Declared masses (proteoforms) of the protein.",
          "Mass 1, Mass 2, …" = paste(
            "Declared mass shifts of the compound. An asterisk marks an",
            "assignment that is not preferred."
          )
        )
      },
      if (decon) decon_terms(),
      if (kinetics) {
        c(
          "k<sub>obs</sub>" = paste(
            "Observed rate constant at which binding approaches its plateau at a",
            "given concentration."
          ),
          "k<sub>inact</sub>" = "Rate constant of the reaction at saturating compound concentration.",
          "K<sub>I</sub>" = paste(
            "Compound concentration at which k<sub>obs</sub> is half of",
            "k<sub>inact</sub>."
          ),
          "k<sub>inact</sub>/K<sub>I</sub>" = paste(
            "Second-order rate constant of the reaction. Determinable without",
            "saturation, when k<sub>inact</sub> and K<sub>I</sub> individually",
            "are not."
          ),
          "n.d." = "Not determinable from the data; see the fit notes."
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
  list(
    rows = rows[rows$Parameter != "Retention Time [min]", , drop = FALSE],
    values = conf_values(paste(names(config), unlist(config[1, ])))
  )
}
