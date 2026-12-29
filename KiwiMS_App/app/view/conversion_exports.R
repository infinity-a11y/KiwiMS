# app/view/conversion_exports.R

# Export handlers of the conversion results: protocol, plots and tables
# Called once by the server of conversion_main.R, with its input, output and
# session.

box::use(
  app / logic / conversion_colors[key_marker_symbols, sample_view_colors],
  app / logic / conversion_labels[label_smart_clean],
  app /
    logic /
    conversion_spectra[
      multiple_spectra,
      spectrum_sample_ids,
      overview_subset,
      overview_colors,
    ],
  app /
    logic /
    distribution_plots[
      overview_compound_distribution,
      smpl_compound_distribution,
    ],
  app /
    logic /
    stats_plots[
      stats_histogram,
      stats_boxplot,
      stats_scatter,
      stats_violin,
    ],
  app / logic / deconvolution_functions[sample_uniscore, spectrum_plot],
  app /
    logic /
    plot_download[
      setup_plot_dl,
      setup_table_dl,
      prepare_hits_export,
    ],
  app / logic / logging[get_session_prefix],
)

#' @export
setup_exports <- function(
  input,
  output,
  session,
  ns,
  conversion_sidebar_vars,
  overview_protein,
  overview_compounds,
  conversion_vars,
  samples_table_view_raw,
  overview_table_view_raw,
  kobs_result_raw,
  color_mode
) {
  ## Conversion Log Copy/Save handlers ----
  shiny::observeEvent(input$copy_protocol_log, {
    shinyjs::runjs(sprintf(
      "var el = document.getElementById('%s');
         if (el) navigator.clipboard.writeText(el.innerText);",
      ns("protocol_log")
    ))
    shinyWidgets::show_toast(
      "Protocol copied to clipboard",
      text = NULL,
      type = "success",
      timer = 3000,
      timerProgressBar = TRUE
    )
  })

  shiny::observeEvent(
    input$save_protocol_log,
    {
      fname <- paste0(get_session_prefix(), "_Protocol.txt")
      shinyjs::runjs(sprintf(
        "var el = document.getElementById('%s');
           if (el) {
             var a = document.createElement('a');
             a.setAttribute('href', 'data:text/plain;charset=utf-8,' + encodeURIComponent(el.innerText));
             a.setAttribute('download', '%s');
             a.style.display = 'none';
             document.body.appendChild(a);
             a.click();
             document.body.removeChild(a);
           }",
        ns("protocol_log"),
        fname
      ))
    },
    ignoreInit = TRUE,
    label = "Conversion Log Saver"
  )

  ## Plot download handlers ----

  setup_plot_dl(
    input,
    output,
    session,
    "samples_spectrum",
    plot_id = "samples_annotated_spectrum",
    build_fn = function(theme) {
      result_list <- conversion_sidebar_vars$result_list()
      selected_sample <- input$conversion_sample_picker
      shiny::req(result_list, selected_sample)
      tbl <- conversion_vars$hits_summary |>
        dplyr::filter(`Sample ID` == selected_sample)
      spectrum_plot(
        sample = result_list$deconvolution[[selected_sample]],
        color_cmp = sample_view_colors(
          conversion_vars$hits_summary,
          conversion_vars$color_key,
          input$color_variable,
          selected_sample,
          theme = theme
        ),
        symbol_cmp = if (identical(input$color_variable, "Compounds")) {
          key_marker_symbols(
            conversion_vars$color_key,
            "Compounds",
            unique(stats::na.omit(tbl$`Cmp Name`))
          )
        },
        color_variable = color_mode(input$color_variable),
        show_peak_labels = isTRUE(input$sample_view_spectrum_annotation),
        show_mass_diff = !isFALSE(input$sample_view_spectrum_diff),
        show_unmatched = isTRUE(input$sample_view_spectrum_unmatched),
        fit_range = !isFALSE(input$sample_view_spectrum_fit),
        uniscore = if (isTRUE(input$sample_view_spectrum_uniscore)) {
          sample_uniscore(result_list$deconvolution[[selected_sample]])
        },
        theme = theme
      )
    },
    filename_fn = function() {
      paste0(get_session_prefix(), "_Annotated_Spectrum")
    }
  )

  setup_plot_dl(
    input,
    output,
    session,
    "samples_cmp_dist",
    plot_id = "samples_compound_distribution",
    build_fn = function(theme) {
      shiny::req(
        conversion_vars$hits_summary,
        input$conversion_sample_picker,
        input$color_variable,
        !is.null(input$truncate_names)
      )
      smpl_compound_distribution(
        hits_summary = conversion_vars$hits_summary,
        sample = input$conversion_sample_picker,
        color_variable = color_mode(input$color_variable),
        truncate_names = input$truncate_names,
        key = conversion_vars$color_key,
        theme = theme,
        colors = sample_view_colors(
          conversion_vars$hits_summary,
          conversion_vars$color_key,
          input$color_variable,
          input$conversion_sample_picker,
          trunc = input$truncate_names,
          theme = theme
        )
      )
    },
    filename_fn = function() {
      paste0(get_session_prefix(), "_Compound_Distribution")
    }
  )

  setup_plot_dl(
    input,
    output,
    session,
    "overview_spectrum",
    plot_id = "overview_annotated_spectrum",
    build_fn = function(theme) {
      hits_summary <- conversion_vars$hits_summary
      protein <- overview_protein()
      compounds <- overview_compounds()
      shiny::req(
        hits_summary,
        length(compounds),
        !is.null(input$truncate_names),
        input$color_variable
      )
      result_list <- conversion_sidebar_vars$result_list()
      colors <- overview_colors(
        hits_summary,
        protein,
        compounds,
        variable = input$color_variable,
        key = conversion_vars$color_key,
        trunc = input$truncate_names,
        theme = theme
      )
      ov_symbols <- if (identical(input$color_variable, "Compounds")) {
        key_marker_symbols(
          conversion_vars$color_key,
          "Compounds",
          names(colors)
        )
      }
      samples <- spectrum_sample_ids(
        overview_subset(hits_summary, protein, compounds),
        "Protein",
        protein,
        sort_by_binding = isTRUE(input$overview_spectrum_sort_binding),
        by_mean = TRUE
      )
      if (!isTRUE(input$overview_spectrum_sort_binding)) {
        samples <- samples[order(match(samples, conversion_vars$color_key$samples))]
      }
      shiny::req(length(samples))
      if (length(samples) == 1) {
        spectrum_plot(
          sample = result_list$deconvolution[[samples]],
          color_cmp = colors,
          symbol_cmp = ov_symbols,
          color_variable = color_mode(input$color_variable),
          show_peak_labels = TRUE,
          show_mass_diff = FALSE,
          show_unmatched = isTRUE(input$overview_spectrum_unmatched),
          fit_range = !isFALSE(input$overview_spectrum_fit),
          uniscore = if (isTRUE(input$overview_spectrum_uniscore)) {
            sample_uniscore(result_list$deconvolution[[samples]])
          },
          theme = theme
        )
      } else {
        id_mapping <- data.frame(
          original = unique(hits_summary$`Sample ID`),
          truncated = label_smart_clean(unique(hits_summary$`Sample ID`))
        )
        multiple_spectra(
          results_list = result_list,
          samples = samples,
          cubic = is.null(input$overview_spectrum_kind) ||
            input$overview_spectrum_kind == "Cubic",
          color_cmp = colors,
          symbol_cmp = ov_symbols,
          truncated = if (input$truncate_names) id_mapping else FALSE,
          color_variable = color_mode(input$color_variable),
          hits_summary = hits_summary,
          labels_show = input$overview_spectrum_labels,
          symbols_show = input$overview_spectrum_symbols,
          legend_show = input$overview_spectrum_legend,
          unmatched_show = isTRUE(input$overview_spectrum_unmatched),
          fit_range = !isFALSE(input$overview_spectrum_fit),
          uniscore = isTRUE(input$overview_spectrum_uniscore),
          theme = theme
        )
      }
    },
    filename_fn = function() {
      paste0(get_session_prefix(), "_Annotated_Spectrum")
    }
  )

  setup_plot_dl(
    input,
    output,
    session,
    "overview_cmp_dist",
    plot_id = "overview_compound_distribution",
    build_fn = function(theme) {
      shiny::req(
        conversion_vars$hits_summary,
        length(overview_compounds()),
        input$color_variable,
        !is.null(input$truncate_names)
      )
      plot <- overview_compound_distribution(
        hits_summary = conversion_vars$hits_summary,
        protein = overview_protein(),
        compounds = overview_compounds(),
        color_variable = input$color_variable,
        truncate_names = input$truncate_names,
        key = conversion_vars$color_key,
        distribution_scale = input$overview_distribution_scale,
        distribution_labels = input$overview_distribution_labels,
        theme = theme,
        sample_order = if (!isTRUE(input$overview_distribution_sort_binding)) {
          conversion_vars$color_key$samples
        },
        show_unmatched = !isFALSE(input$overview_distribution_unmatched)
      )
      shiny::req(plot)
      plot
    },
    filename_fn = function() {
      paste0(get_session_prefix(), "_Compound_Distribution")
    }
  )

  setup_plot_dl(
    input,
    output,
    session,
    "stats_histogram",
    plot_id = "stats_histogram",
    build_fn = function(theme) {
      rl <- conversion_sidebar_vars$result_list()
      shiny::req(rl, rl$hits_summary)
      stats_histogram(
        rl$hits_summary,
        theme = theme,
        show = input$stats_show_metric %||% "Correct"
      )
    },
    filename_fn = function() {
      paste0(get_session_prefix(), "_Statistics_Histogram")
    }
  )

  setup_plot_dl(
    input,
    output,
    session,
    "stats_boxplot",
    plot_id = "stats_boxplot",
    build_fn = function(theme) {
      rl <- conversion_sidebar_vars$result_list()
      shiny::req(rl, rl$hits_summary)
      stats_boxplot(
        rl$hits_summary,
        theme = theme,
        show_points = isTRUE(input$stats_boxplot_show_points),
        show = input$stats_show_metric %||% "Correct",
        fit_box = isTRUE(input$stats_boxplot_fit_box)
      )
    },
    filename_fn = function() {
      paste0(get_session_prefix(), "_Statistics_BoxPlot")
    }
  )

  setup_plot_dl(
    input,
    output,
    session,
    "stats_scatter",
    plot_id = "stats_scatter",
    build_fn = function(theme) {
      rl <- conversion_sidebar_vars$result_list()
      shiny::req(rl, rl$hits_summary)
      fs <- isTRUE(input$stats_scatter_full_scale)
      grp <- if (is.null(input$stats_scatter_groupby)) {
        "Protein"
      } else {
        input$stats_scatter_groupby
      }
      stats_scatter(
        rl$hits_summary,
        full_scale = fs,
        group_by = grp,
        key = conversion_vars$color_key,
        theme = theme,
        show = input$stats_show_metric %||% "Correct"
      )
    },
    filename_fn = function() {
      paste0(get_session_prefix(), "_Statistics_Scatter")
    }
  )

  setup_plot_dl(
    input,
    output,
    session,
    "stats_violin",
    plot_id = "stats_violin",
    build_fn = function(theme) {
      rl <- conversion_sidebar_vars$result_list()
      shiny::req(rl, rl$hits_summary)
      grp <- if (is.null(input$stats_violin_groupby)) {
        "Protein"
      } else {
        input$stats_violin_groupby
      }
      stats_violin(
        rl$hits_summary,
        group_by = grp,
        theme = theme,
        key = conversion_vars$color_key,
        show_points = isTRUE(input$stats_violin_show_points),
        show = input$stats_show_metric %||% "Correct"
      )
    },
    filename_fn = function() {
      paste0(get_session_prefix(), "_Statistics_Violin")
    }
  )

  setup_table_dl(
    input,
    output,
    session,
    "samples_table_view",
    data_fn = function() prepare_hits_export(samples_table_view_raw()),
    filename_fn = function() {
      paste0(get_session_prefix(), "_Table_View_Samples")
    }
  )

  setup_table_dl(
    input,
    output,
    session,
    "overview_table_view",
    data_fn = function() prepare_hits_export(overview_table_view_raw()),
    filename_fn = function() {
      paste0(get_session_prefix(), "_Table_View_Overview")
    }
  )

  setup_table_dl(
    input,
    output,
    session,
    "kobs_result",
    data_fn = function() {
      tbl <- kobs_result_raw()
      tbl$Included <- unname(conversion_vars$select_concentration)
      tbl
    },
    filename_fn = function() paste0(get_session_prefix(), "_Per_Concentration_Fits")
  )
}
