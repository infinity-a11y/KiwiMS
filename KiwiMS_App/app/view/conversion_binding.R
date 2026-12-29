# app/view/conversion_binding.R

# Relative Binding interface: its Sample View and Overview tabs.
# Called by the results observer of conversion_main.R, which passes the state it
# shares with the other interfaces.

box::use(
  app / logic / conversion_ui[binding_results_ui],
  app /
    logic /
    conversion_colors[
      key_marker_symbols,
      default_color_variable,
      sample_view_colors,
    ],
  app / logic / conversion_labels[collapse_species, sample_info_rows],
  app /
    logic /
    conversion_spectra[
      multiple_spectra,
      spectrum_sample_ids,
      restyle_peak_symbols,
      relayout_spectrum_legend,
      relayout_spectrum_labels,
      overview_choices,
      overview_selection,
      overview_subset,
      overview_colors,
    ],
  app /
    logic /
    distribution_plots[
      distribution_labels_default,
      overview_compound_distribution,
      overview_distribution_note,
      overview_has_distribution,
      smpl_compound_distribution,
    ],
  app / logic / hit_search[is_complex_row],
  app / logic / hits_tables[render_hits_view, hits_view_table],
  app /
    logic /
    mass_shifts[
      declared_masses,
      compound_mass_entries,
      protein_mass_entries,
      mass_shift_card,
    ],
  app / logic / proteoforms[proteoform_binding, proteoform_limit_note],
  app /
    logic /
    deconvolution_functions[
      relayout_spectrum_marks,
      spectrum_plot,
      unmatched_trace_tag,
    ],
  app / logic / ui_components[with_spinner, plot_placeholder],
)

#' @export
render_binding_interface <- function(
  input,
  output,
  session,
  ns,
  render_trigger,
  manual_render_spectrum,
  overview_protein,
  overview_compounds,
  spectrum_cache,
  fit_spectrum,
  protein_table_data,
  compound_table_data,
  hits_pending_nav,
  samples_table_view_raw,
  overview_table_view_raw,
  iface_state,
  track_iface_observer,
  table_view_cols,
  color_mode,
  render_result_interface,
  update_overview_compound_picker,
  result_list,
  hits_summary,
  units,
  mapping,
  ckey,
  has_concentration,
  run_kinact_ki
) {
  # The Overview opens on the default protein with all of its
  # compounds, or on what a click in the Hits table asked for
  ov_choices <- overview_choices(hits_summary)
  ov_nav <- iface_state$overview_nav
  iface_state$overview_nav <- NULL
  ov_initial <- overview_selection(
    ov_choices,
    protein = ov_nav$protein,
    compounds = ov_nav$compounds
  )
  overview_protein(ov_initial$protein)
  overview_compounds(ov_initial$compounds)

  # Identifies this build in the spectrum cache keys
  iface_state$binding_build <- (iface_state$binding_build %||% 0L) +
    1L
  binding_build <- iface_state$binding_build

  render_result_interface(
    "binding",
    binding_results_ui(
      ns,
      hits_summary,
      units = units,
      show_sort_binding = has_concentration || isTRUE(run_kinact_ki),
      overview = ov_initial
    )
  )

  ##### Sample view tab ----

  ###### Selected protein info ----
  output$samples_selected_protein <- shiny::renderUI(
    {
      shiny::req(
        hits_summary,
        input$conversion_sample_picker
      )
      selected <- input$conversion_sample_picker

      sample_rows <- hits_summary[
        hits_summary$`Sample ID` == selected,
      ]

      protein <- unique(sample_rows$Protein)

      # One entry per declared protein species — a protein may carry
      # several masses (e.g. a modified form), so theoretical and
      # measured mass are read as pairs
      species <- sample_rows[
        !duplicated(sample_rows$`Theor. Prot. [Da]`),
        c("Theor. Prot. [Da]", "Meas. Prot. [Da]")
      ]

      # Convert to numeric (columns may be character after display formatting)
      theor_protein_mw <- suppressWarnings(as.numeric(
        species$`Theor. Prot. [Da]`
      ))
      measured_protein_mw <- suppressWarnings(as.numeric(
        species$`Meas. Prot. [Da]`
      ))
      species_order <- order(theor_protein_mw)
      theor_protein_mw <- theor_protein_mw[species_order]
      measured_protein_mw <- measured_protein_mw[species_order]

      fmt_mw <- function(x, nsmall = 0) {
        vapply(
          x,
          function(v) {
            format(
              v,
              big.mark = ",",
              nsmall = nsmall,
              scientific = FALSE
            )
          },
          character(1)
        )
      }

      # Every row lists one value per species; past two species the
      # rest moves into the hover text of a trailing ellipsis
      if (all(is.na(measured_protein_mw))) {
        signal_average <- "No signal"
      } else {
        signal_average <- collapse_species(ifelse(
          is.na(measured_protein_mw),
          "No signal",
          paste0(fmt_mw(round(measured_protein_mw, 1), 1), "&nbsp;Da")
        ))
      }

      # Binding of each species on its own, in the order of the
      # masses above. A value pinned by an undetected peak, or not
      # resolvable because its complex fits another species, is
      # marked and explained on hover.
      species_binding <- proteoform_binding(sample_rows)
      sb <- species_binding[
        match(
          theor_protein_mw,
          species_binding$species
        ),
      ]
      binding_text <- collapse_species(ifelse(
        sb$limit %in% "shared",
        sprintf(
          "<span class=\"value-warn\" data-bs-toggle=\"tooltip\" title=\"%s\">N/A</span>",
          proteoform_limit_note("shared")
        ),
        ifelse(
          is.na(sb$binding),
          "N/A",
          ifelse(
            is.na(sb$limit),
            sprintf("%.1f%%", sb$binding),
            sprintf(
              "<span class=\"value-warn\" data-bs-toggle=\"tooltip\" title=\"%s\">%.1f%%</span>",
              proteoform_limit_note(sb$limit),
              sb$binding
            )
          )
        )
      ))

      sample_info_rows(
        c("Name", "Mw", "Signal", "Binding"),
        c(
          htmltools::htmlEscape(paste(protein, collapse = ", ")),
          collapse_species(paste0(
            fmt_mw(theor_protein_mw),
            "&nbsp;Da"
          )),
          signal_average,
          binding_text
        )
      )
    }
  )

  ###### Quality metrics ----
  output$samples_quality <- shiny::renderUI({
    shiny::req(
      hits_summary,
      input$conversion_sample_picker
    )

    selected_sample <- input$conversion_sample_picker
    tbl <- hits_summary[
      hits_summary$`Sample ID` == selected_sample,
    ]

    # Sample-level values, repeated on every hit row of the sample
    correct <- suppressWarnings(as.numeric(tbl$`Correct [%]`[1]))
    unmatched <- suppressWarnings(as.numeric(
      tbl$`Unmatched [%]`[1]
    ))

    if (!nrow(tbl) || (is.na(correct) && is.na(unmatched))) {
      return(shiny::div(class = "stat-text", "N/A"))
    }

    # Peak count behind the metrics: assigned are the protein
    # species and complexes, as in the metric itself
    sample <- result_list$deconvolution[[selected_sample]]
    peak_mass <- sample$peaks$mass
    assigned <- c(
      sample$hits$`Measured Mw Protein [Da]`,
      sample$hits$`Peak [Da]`
    )
    n_peaks <- length(peak_mass)
    n_matched <- sum(peak_mass %in% assigned)

    # Same warning levels as the Protocol tab's quality cards
    fmt_metric <- function(value, warn, err) {
      if (is.na(value)) {
        return("N/A")
      }
      cls <- if (err(value)) {
        "value-err"
      } else if (warn(value)) {
        "value-warn"
      }
      as.character(shiny::span(
        class = cls,
        sprintf("%.1f%%", value)
      ))
    }

    sample_info_rows(
      c("Correct", "Unmatched", "Peaks"),
      c(
        fmt_metric(
          correct,
          warn = function(x) x < 50,
          err = function(x) x < 10
        ),
        fmt_metric(
          unmatched,
          warn = function(x) x > 50,
          err = function(x) x > 90
        ),
        sprintf("%d / %d matched", n_matched, n_peaks)
      )
    )
  })

  ###### Compound distribution ----
  output$samples_compound_distribution_ui <- shiny::renderUI({
    shiny::req(
      hits_summary,
      input$conversion_sample_picker
    )

    # A sample can hold rows without an adduct for protein species
    # that carry no complex, so the chart is empty only when the
    # sample has no binding event at all
    tbl <- hits_summary[
      hits_summary$`Sample ID` %in%
        input$conversion_sample_picker &
        is_complex_row(hits_summary),
    ]

    if (nrow(tbl) < 1) {
      plot_placeholder(
        shiny::textOutput(ns("samples_present_compounds_na"))
      )
    } else {
      with_spinner(plotly::plotlyOutput(
        ns("samples_compound_distribution"),
        height = "100%"
      ))
    }
  })

  output$samples_present_compounds_na <- shiny::renderText({
    # Without any protein or complex peak there was nothing to
    # measure, which is not the same as no binding
    sample_total <- hits_summary$`Tot. Binding [%]`[
      hits_summary$`Sample ID` %in% input$conversion_sample_picker
    ]
    if (length(sample_total) && all(is.na(sample_total))) {
      "No protein or complex peak detected"
    } else {
      "No binding events"
    }
  })

  output$samples_compound_distribution <- plotly::renderPlotly({
    shiny::req(
      hits_summary,
      input$conversion_sample_picker,
      input$color_variable,
      !is.null(input$truncate_names)
    )

    smpl_compound_distribution(
      hits_summary = hits_summary,
      sample = input$conversion_sample_picker,
      color_variable = color_mode(input$color_variable),
      truncate_names = input$truncate_names,
      key = ckey,
      colors = sample_view_colors(
        hits_summary,
        ckey,
        input$color_variable,
        input$conversion_sample_picker,
        trunc = input$truncate_names
      )
    )
  }) |>
    shiny::bindEvent(
      render_trigger(),
      input$conversion_sample_picker,
      input$truncate_names
    )

  # Settings-menu inputs are inside bslib::popover (display:none until opened).
  # Shiny suspends hidden outputs, so their inputs fire NULL→value on first
  # open. Using observeEvent(ignoreInit=TRUE) + reactiveVal ensures those
  # initialization events never trigger a re-render.
  ov_dist_settings <- shiny::reactiveVal(0L)

  track_iface_observer(shiny::observeEvent(
    list(
      input$overview_distribution_scale,
      input$overview_distribution_sort_binding,
      input$overview_distribution_unmatched
    ),
    ov_dist_settings(ov_dist_settings() + 1L),
    ignoreInit = TRUE,
    ignoreNULL = TRUE
  ))

  # Columns of the Sample View's Table View: the rows of the
  # selected sample
  smpl_table_cols <- table_view_cols(
    "samples_table_col_select",
    hits_summary,
    units,
    shiny::reactive(
      hits_summary[
        hits_summary$`Sample ID` %in% input$conversion_sample_picker,
        ,
        drop = FALSE
      ]
    )
  )

  ###### Spectrum ----
  sample_spectrum <- function() {
    color_variable <- input$color_variable
    selected_sample <- input$conversion_sample_picker

    # Filter table for selected sample
    tbl <- hits_summary |>
      dplyr::filter(
        `Sample ID` == selected_sample
      )

    spectrum_plot(
      sample = result_list$deconvolution[[
        selected_sample
      ]],
      color_cmp = sample_view_colors(
        hits_summary,
        ckey,
        color_variable,
        selected_sample
      ),
      symbol_cmp = if (color_variable == "Compounds") {
        key_marker_symbols(
          ckey,
          "Compounds",
          unique(stats::na.omit(tbl$`Cmp Name`))
        )
      },
      color_variable = color_mode(color_variable),
      show_peak_labels = isTRUE(
        input$sample_view_spectrum_annotation
      ),
      show_mass_diff = !isFALSE(input$sample_view_spectrum_diff),
      show_unmatched = isTRUE(input$sample_view_spectrum_unmatched),
      fit_range = !isFALSE(input$sample_view_spectrum_fit),
      uniscore = isTRUE(input$sample_view_spectrum_uniscore)
    )
  }

  output$samples_annotated_spectrum <- plotly::renderPlotly({
    shiny::req(
      hits_summary,
      input$color_variable,
      input$conversion_sample_picker,
      !is.null(input$truncate_names)
    )
    sample_spectrum()
  }) |>
    shiny::bindEvent(
      render_trigger(),
      input$conversion_sample_picker,
      input$truncate_names,
      input$sample_view_spectrum_uniscore
    )

  # The settings change the labels, brackets and unmatched peaks of
  # the figure on screen; its spectrum stays as it is
  track_iface_observer(shiny::observeEvent(
    list(
      input$sample_view_spectrum_annotation,
      input$sample_view_spectrum_diff,
      input$sample_view_spectrum_unmatched
    ),
    {
      shiny::req(
        input$color_variable,
        input$conversion_sample_picker
      )
      figure <- sample_spectrum()
      relayout_spectrum_marks(
        session,
        "samples_annotated_spectrum",
        figure
      )
      restyle_peak_symbols(
        session,
        "samples_annotated_spectrum",
        function() figure,
        isTRUE(input$sample_view_spectrum_unmatched),
        tag = unmatched_trace_tag
      )
    },
    ignoreInit = TRUE
  ))
  track_iface_observer(shiny::observeEvent(
    input$sample_view_spectrum_fit,
    fit_spectrum(
      "samples_annotated_spectrum",
      input$sample_view_spectrum_fit
    ),
    ignoreInit = TRUE
  ))

  ###### Samples view table ----
  # The hits table of the selected sample
  output$samples_table_view <- DT::renderDataTable(
    {
      shiny::req(
        hits_summary,
        input$conversion_sample_picker,
        input$color_variable,
        !is.null(input$truncate_names)
      )
      tbl <- hits_view_table(
        hits_summary,
        smpl_table_cols(),
        units = units,
        samples = input$conversion_sample_picker
      )

      # Assign filtered table to reactive for eventual export
      samples_table_view_raw(tbl)

      render_hits_view(
        tbl,
        colors = sample_view_colors(
          hits_summary,
          ckey,
          input$color_variable,
          input$conversion_sample_picker,
          trunc = input$truncate_names
        ),
        color_variable = color_mode(input$color_variable),
        truncate_names = input$truncate_names,
        units = units
      )
    },
    server = FALSE
  ) |>
    shiny::bindEvent(
      input$conversion_sample_picker,
      render_trigger(),
      input$truncate_names,
      smpl_table_cols()
    )

  ##### Overview tab ----
  # One protein with the compounds picked for it. The selection is
  # held in overview_protein() / overview_compounds(); the pickers
  # write to it, so a new protein brings its compounds along at once
  # instead of after the compound picker has come back updated.
  iface_state$overview_choices <- ov_choices

  ov_selection <- shiny::reactive({
    list(
      protein = overview_protein(),
      compounds = overview_compounds()
    )
  })

  ov_subset <- shiny::reactive({
    overview_subset(
      hits_summary,
      overview_protein(),
      overview_compounds()
    )
  })

  # Columns of the Overview's Table View: the rows of the selected
  # protein and compounds
  ov_table_cols <- table_view_cols(
    "overview_table_col_select",
    hits_summary,
    units,
    ov_subset
  )

  ov_n_samples <- shiny::reactive({
    length(unique(stats::na.omit(ov_subset()$`Sample ID`)))
  })

  ###### Pickers ----
  # A new protein: its compounds, all of them picked
  track_iface_observer(shiny::observeEvent(
    input$overview_protein_picker,
    {
      protein <- input$overview_protein_picker
      shiny::req(!identical(protein, overview_protein()))

      sel <- overview_selection(ov_choices, protein = protein)
      overview_protein(sel$protein)
      overview_compounds(sel$compounds)
      update_overview_compound_picker(ov_choices, sel)
    },
    ignoreInit = TRUE
  ))

  # Compounds picked for the current protein. One left over from the
  # previous protein, sent before its picker was updated, is dropped.
  track_iface_observer(shiny::observeEvent(
    input$overview_compound_picker,
    {
      protein <- overview_protein()
      declared <- if (is.null(protein) || is.na(protein)) {
        character(0)
      } else {
        ov_choices$compounds[[protein]]$compound
      }
      overview_compounds(
        declared[declared %in% input$overview_compound_picker]
      )
    },
    ignoreNULL = FALSE,
    ignoreInit = TRUE
  ))

  ###### Protein mass shifts ----
  output$overview_protein_mass_shifts <- shiny::renderUI({
    protein <- overview_protein()
    if (is.null(protein) || is.na(protein)) {
      return(shiny::div(class = "stat-text", "N/A"))
    }

    mass_shift_card(protein_mass_entries(
      hits_summary[hits_summary$Protein %in% protein, ],
      declared = declared_masses(protein_table_data(), protein)
    ))
  })

  ###### Compound mass shifts ----
  output$overview_compound_mass_shifts <- shiny::renderUI({
    compounds <- overview_compounds()
    if (!length(compounds)) {
      protein <- overview_protein()
      declared <- !is.null(protein) &&
        !is.na(protein) &&
        nrow(ov_choices$compounds[[protein]]) > 0
      return(shiny::div(
        class = "stat-text",
        if (declared) "No compound selected" else "No compounds declared"
      ))
    }

    mass_shift_card(compound_mass_entries(
      ov_subset(),
      compounds,
      compound_table = compound_table_data()
    ))
  })

  ###### Compound distribution ----
  # Kept apart from the selection, so the plot output is only
  # replaced when there starts or stops being something to plot:
  # a sample with a binding, 0 % included, or an Unmatched [%]
  ov_has_binding <- shiny::reactiveVal(NA)
  track_iface_observer(shiny::observe({
    sel <- ov_selection()
    ov_has_binding(overview_has_distribution(
      hits_summary,
      sel$protein,
      sel$compounds
    ))
  }))

  output$overview_distribution_ui <- shiny::renderUI({
    shiny::req(!is.na(ov_has_binding()))

    if (!ov_has_binding()) {
      plot_placeholder(
        shiny::textOutput(ns("overview_distribution_na"))
      )
    } else {
      with_spinner(plotly::plotlyOutput(
        ns("overview_compound_distribution"),
        height = "100%"
      ))
    }
  })

  output$overview_distribution_na <- shiny::renderText({
    overview_distribution_note(
      hits_summary,
      overview_protein(),
      overview_compounds()
    )
  })

  output$overview_compound_distribution <- plotly::renderPlotly({
    shiny::req(
      input$color_variable,
      !is.null(input$truncate_names)
    )
    sel <- ov_selection()

    plot <- overview_compound_distribution(
      hits_summary = hits_summary,
      protein = sel$protein,
      compounds = sel$compounds,
      color_variable = input$color_variable,
      truncate_names = input$truncate_names,
      key = ckey,
      distribution_scale = input$overview_distribution_scale,
      distribution_labels = shiny::isolate(
        ov_dist_labels() %||% input$overview_distribution_labels
      ),
      # The order of the table and the sample colours, unless
      # ranked by binding
      sample_order = if (!isTRUE(input$overview_distribution_sort_binding)) {
        ckey$samples
      },
      # On until switched off (NULL before the popover is opened)
      show_unmatched = !isFALSE(input$overview_distribution_unmatched)
    )
    shiny::req(plot)
    plot
  }) |>
    shiny::bindEvent(
      ov_selection(),
      render_trigger(),
      input$truncate_names,
      ov_dist_settings()
    )

  # A click on a bar or an Unmatched [%] marker opens the sample in
  # the Sample View (the plot carries the full ID as customdata)
  session$sendCustomMessage(
    "kiwiMS_attachScatterClicks",
    list(
      inputId = session$ns("overview_distribution_click"),
      plotElId = session$ns("overview_compound_distribution")
    )
  )
  track_iface_observer(shiny::observeEvent(
    input$overview_distribution_click,
    {
      click <- input$overview_distribution_click
      shiny::req(
        !is.null(click$sample),
        nzchar(trimws(as.character(click$sample)))
      )
      hits_pending_nav(list(
        type = "sample",
        value = as.character(click$sample)
      ))
    },
    ignoreNULL = TRUE,
    ignoreInit = TRUE
  ))

  ####### Show labels (update static switch) ----
  # Compound names are the axis labels once several compounds are
  # plotted, sample names otherwise. Set ahead of the figure
  # (priority), which is rebuilt with the value; the switch following
  # it changes nothing, the user's flip is applied to the figure on
  # screen.
  ov_dist_labels <- shiny::reactiveVal(NULL)
  track_iface_observer(shiny::observeEvent(
    ov_selection(),
    {
      tbl <- ov_subset()
      # Every picked compound is plotted, with a hit or without
      cmps <- unique(stats::na.omit(tbl$`Cmp Name`))
      ov_dist_labels(
        if (length(cmps) > 1) {
          distribution_labels_default(cmps, compounds = TRUE)
        } else {
          distribution_labels_default(tbl$`Sample ID`)
        }
      )
      bslib::update_switch(
        "overview_distribution_labels",
        value = ov_dist_labels(),
        session = session
      )
    },
    ignoreInit = TRUE,
    priority = 10
  ))
  track_iface_observer(shiny::observeEvent(
    input$overview_distribution_labels,
    {
      show <- input$overview_distribution_labels
      shiny::req(!identical(show, ov_dist_labels()))
      ov_dist_labels(show)
      if (isTRUE(ov_has_binding())) {
        plotly::plotlyProxyInvoke(
          plotly::plotlyProxy("overview_compound_distribution", session),
          "relayout",
          list(xaxis.showticklabels = show)
        )
      }
    },
    ignoreInit = TRUE
  ))

  ###### Spectrum ----

  # Spectra stack in the order of the table and the sample colours
  # unless ranked by binding (switch offered with concentrations)
  ov_sort_binding <- shiny::reactive({
    isTRUE(input$overview_spectrum_sort_binding)
  })

  # Sample labels and peak symbols the figure is built with. A new
  # selection resets them to what suits its number of spectra, and
  # the figure is rebuilt with them; the switches change them on the
  # figure on screen.
  ov_view_defaults <- function(tbl, truncate_names) {
    ids <- if (isTRUE(truncate_names)) {
      tbl$truncSample_ID
    } else {
      tbl$`Sample ID`
    }
    ids <- unique(as.character(stats::na.omit(ids)))
    list(
      labels = length(ids) < 2 ||
        (length(ids) <= 8 && max(nchar(ids)) <= 20),
      symbols = length(ids) <= 20
    )
  }

  ov_initial_view <- ov_view_defaults(
    overview_subset(
      hits_summary,
      ov_initial$protein,
      ov_initial$compounds
    ),
    truncate_names = TRUE
  )
  ov_labels_val <- shiny::reactiveVal(ov_initial_view$labels)
  ov_symbols_val <- shiny::reactiveVal(ov_initial_view$symbols)

  # What the card shows: nothing to draw, the prompt of a large
  # selection, or the figure. The figure's output is only replaced
  # when this changes, so another selection is redrawn in place.
  ov_spectrum_mode <- shiny::reactiveVal(NULL)
  track_iface_observer(shiny::observe({
    n_samples <- ov_n_samples()
    ov_spectrum_mode(
      if (!n_samples) {
        "none"
      } else if (n_samples < 30 || manual_render_spectrum() > 0L) {
        "plot"
      } else {
        "prompt"
      }
    )
  }))

  # Proxy updates need the figure on screen
  ov_spectrum_on_screen <- function() {
    identical(shiny::isolate(ov_spectrum_mode()), "plot")
  }

  track_iface_observer(shiny::observeEvent(
    ov_selection(),
    {
      manual_render_spectrum(0L)
    },
    ignoreInit = TRUE
  ))

  track_iface_observer(shiny::observeEvent(
    input$render_overview_spectrum_btn,
    {
      manual_render_spectrum(manual_render_spectrum() + 1L)
    }
  ))

  track_iface_observer(shiny::observeEvent(
    list(
      input$truncate_names,
      input$color_variable
    ),
    {
      if (ov_n_samples() >= 30) manual_render_spectrum(0L)
    },
    ignoreInit = TRUE
  ))

  output$overview_spectrum_na <- shiny::renderText({
    if (length(overview_compounds())) "N/A" else "No compound selected"
  })

  output$overview_spectrum_prompt <- shiny::renderText({
    sprintf(
      "Auto-render disabled for large datasets (%d samples). Click to render manually (Processing can take a while).",
      ov_n_samples()
    )
  })

  output$overview_spectrum_container <- shiny::renderUI({
    mode <- ov_spectrum_mode()
    shiny::req(mode)

    switch(
      mode,
      none = plot_placeholder(
        shiny::textOutput(ns("overview_spectrum_na"))
      ),
      plot = with_spinner(plotly::plotlyOutput(
        ns("overview_annotated_spectrum"),
        height = "100%"
      )),
      prompt = plot_placeholder(
        shiny::p(shiny::textOutput(
          ns("overview_spectrum_prompt"),
          inline = TRUE
        )),
        shiny::actionButton(
          ns("render_overview_spectrum_btn"),
          label = "Render Spectrum",
          icon = shiny::icon("chart-line"),
          class = "btn-outline-primary btn-sm"
        )
      )
    )
  })

  # Built figure kept in its own reactive so the proxy observers
  # below can look up the peak-symbol trace indices without
  # rebuilding, and so the result can be cached.
  overview_spectrum_plot <- shiny::reactive({
    shiny::req(
      !is.null(input$truncate_names),
      input$color_variable
    )

    sel <- ov_selection()
    samples <- spectrum_sample_ids(
      ov_subset(),
      "Protein",
      sel$protein,
      sort_by_binding = ov_sort_binding(),
      by_mean = TRUE
    )
    if (!ov_sort_binding()) {
      samples <- samples[order(match(samples, ckey$samples))]
    }
    shiny::req(
      length(samples),
      length(samples) < 30 || manual_render_spectrum() > 0L
    )

    color_variable <- input$color_variable
    truncate_names <- input$truncate_names

    # Shared with the distribution plot and the table, so a sample
    # or compound has the same colour on all three
    colors <- overview_colors(
      hits_summary,
      sel$protein,
      sel$compounds,
      variable = color_variable,
      key = ckey,
      trunc = truncate_names
    )
    # Past the colours, compound peaks change shape
    ov_symbols <- if (identical(color_variable, "Compounds")) {
      key_marker_symbols(ckey, "Compounds", names(colors))
    }

    if (length(samples) == 1) {
      plot <- spectrum_plot(
        sample = result_list$deconvolution[[samples]],
        color_cmp = colors,
        symbol_cmp = ov_symbols,
        color_variable = color_mode(color_variable),
        show_peak_labels = TRUE,
        show_mass_diff = FALSE,
        show_unmatched = isTRUE(shiny::isolate(
          input$overview_spectrum_unmatched
        )),
        fit_range = !isFALSE(shiny::isolate(
          input$overview_spectrum_fit
        )),
        uniscore = isTRUE(input$overview_spectrum_uniscore)
      )
    } else {
      plot <- multiple_spectra(
        results_list = result_list,
        samples = samples,
        cubic = is.null(input$overview_spectrum_kind) ||
          input$overview_spectrum_kind == "Cubic",
        color_cmp = colors,
        symbol_cmp = ov_symbols,
        truncated = if (truncate_names) mapping else FALSE,
        color_variable = color_mode(color_variable),
        hits_summary = hits_summary,
        # View-only settings are isolated: they are applied to the
        # live figure by the proxy observers below, so reading them
        # here must not schedule a rebuild. They are still read, so
        # that a rebuild triggered by something else starts from the
        # view the user is currently looking at.
        labels_show = shiny::isolate(ov_labels_val()),
        symbols_show = shiny::isolate(ov_symbols_val()),
        legend_show = shiny::isolate(input$overview_spectrum_legend),
        unmatched_show = isTRUE(shiny::isolate(
          input$overview_spectrum_unmatched
        )),
        fit_range = !isFALSE(shiny::isolate(
          input$overview_spectrum_fit
        )),
        uniscore = isTRUE(input$overview_spectrum_uniscore)
      )
    }

    # Build here rather than letting renderPlotly do it, so the proxy
    # observers can address traces by index without a second build.
    plotly::plotly_build(plot)
  }) |>
    # The key has to name everything the body reads, not just what
    # triggers it — color_variable in particular changes the figure
    # without being an event trigger.
    shiny::bindCache(
      binding_build,
      ov_selection(),
      render_trigger(),
      input$truncate_names,
      input$color_variable,
      input$overview_spectrum_kind,
      isTRUE(input$overview_spectrum_uniscore),
      ov_sort_binding(),
      manual_render_spectrum(),
      shiny::isolate(ov_labels_val()),
      shiny::isolate(ov_symbols_val()),
      shiny::isolate(input$overview_spectrum_legend),
      shiny::isolate(input$overview_spectrum_unmatched),
      shiny::isolate(!isFALSE(input$overview_spectrum_fit)),
      cache = spectrum_cache
    ) |>
    shiny::bindEvent(
      ov_selection(),
      render_trigger(),
      input$truncate_names,
      input$overview_spectrum_kind,
      isTRUE(input$overview_spectrum_uniscore),
      ov_sort_binding(),
      manual_render_spectrum()
    )

  output$overview_annotated_spectrum <- plotly::renderPlotly({
    # Block the UI while the figure is built and drawn. Lifted by
    # static/js/deconvolution.js once plotly has painted it, not when
    # the server is done with it: a stacked spectrum of many samples
    # is still seconds from the screen then, and releasing early let
    # the user click into a page that was still drawing. Raised here
    # rather than in the reactive above, so that a cache hit (the
    # repeat view, where the server does no work at all but the
    # browser still has to paint) is blocked too, and so a reactive
    # read by the proxy observers never blocks without a render.
    busy <- list(output = ns("overview_annotated_spectrum"))
    session$sendCustomMessage(
      "kiwi-plot-busy",
      c(busy, list(block = TRUE))
    )
    # A render that ends without a figure (req()) never draws, and an
    # errored one is lifted by shiny:error; neither may leave the
    # page blocked.
    drawn <- FALSE
    on.exit(
      if (!drawn) {
        session$sendCustomMessage(
          "kiwi-plot-busy",
          c(busy, list(off = TRUE))
        )
      }
    )
    figure <- overview_spectrum_plot()
    drawn <- TRUE
    figure
  })

  ####### View defaults of a new selection ----
  # Runs ahead of the figure (priority), which a new selection
  # rebuilds with these values, so they need no proxy update
  track_iface_observer(shiny::observeEvent(
    list(ov_selection(), input$truncate_names),
    {
      view <- ov_view_defaults(ov_subset(), input$truncate_names)
      ov_labels_val(view$labels)
      ov_symbols_val(view$symbols)

      bslib::update_switch(
        "overview_spectrum_symbols",
        value = view$symbols,
        session = session
      )
      bslib::update_switch(
        "overview_spectrum_labels",
        value = view$labels,
        session = session
      )

      # A single spectrum is drawn flat, without sample labels
      if (ov_n_samples() < 2) {
        shinyjs::disable("overview_spectrum_labels")
      } else {
        shinyjs::enable("overview_spectrum_labels")
      }
    },
    ignoreInit = TRUE,
    priority = 10
  ))

  ####### Switches on the figure on screen ----
  # A switch only set to the selection's default (above) changes
  # nothing; the user's flip is applied to the live figure.
  track_iface_observer(shiny::observeEvent(
    input$overview_spectrum_labels,
    {
      shiny::req(
        !identical(
          input$overview_spectrum_labels,
          ov_labels_val()
        )
      )
      ov_labels_val(input$overview_spectrum_labels)
      if (ov_spectrum_on_screen()) {
        relayout_spectrum_labels(
          session,
          "overview_annotated_spectrum",
          overview_spectrum_plot,
          input$overview_spectrum_labels,
          cubic = is.null(input$overview_spectrum_kind) ||
            input$overview_spectrum_kind == "Cubic"
        )
      }
    },
    ignoreInit = TRUE
  ))

  # The UniScore colours need the peaks. Ahead of the figure (priority), which
  # is rebuilt for the colours, so it shows them without a second update.
  track_iface_observer(shiny::observeEvent(
    input$overview_spectrum_uniscore,
    {
      shiny::req(input$overview_spectrum_uniscore, !ov_symbols_val())
      ov_symbols_val(TRUE)
      bslib::update_switch(
        "overview_spectrum_symbols",
        value = TRUE,
        session = session
      )
    },
    ignoreInit = TRUE,
    priority = 10
  ))

  # Show/hide the peak symbols and their legend rows on the figure
  # that is already on screen. The traces are always built; only
  # their visibility changes, so this never touches the data.
  track_iface_observer(shiny::observeEvent(
    input$overview_spectrum_symbols,
    {
      shiny::req(
        !identical(
          input$overview_spectrum_symbols,
          ov_symbols_val()
        )
      )
      ov_symbols_val(input$overview_spectrum_symbols)
      if (ov_spectrum_on_screen()) {
        restyle_peak_symbols(
          session,
          "overview_annotated_spectrum",
          overview_spectrum_plot,
          input$overview_spectrum_symbols
        )
      }
    },
    ignoreInit = TRUE
  ))

  track_iface_observer(shiny::observeEvent(
    input$overview_spectrum_unmatched,
    {
      shiny::req(ov_spectrum_on_screen())
      restyle_peak_symbols(
        session,
        "overview_annotated_spectrum",
        overview_spectrum_plot,
        input$overview_spectrum_unmatched,
        tag = unmatched_trace_tag
      )
    },
    ignoreInit = TRUE
  ))

  track_iface_observer(shiny::observeEvent(
    input$overview_spectrum_fit,
    fit_spectrum(
      "overview_annotated_spectrum",
      input$overview_spectrum_fit
    ),
    ignoreInit = TRUE
  ))

  track_iface_observer(shiny::observeEvent(
    input$overview_spectrum_legend,
    {
      shiny::req(ov_spectrum_on_screen())
      relayout_spectrum_legend(
        session,
        "overview_annotated_spectrum",
        input$overview_spectrum_legend,
        cubic = is.null(input$overview_spectrum_kind) ||
          input$overview_spectrum_kind == "Cubic"
      )
    },
    ignoreInit = TRUE
  ))

  ###### Overview table ----
  # The hits table of the selected protein and compounds
  output$overview_table_view <- DT::renderDataTable(
    {
      shiny::req(
        input$color_variable,
        !is.null(input$truncate_names)
      )
      sel <- ov_selection()
      tbl <- hits_view_table(ov_subset(), ov_table_cols(), units)

      # Assign filtered table to reactive for eventual export
      overview_table_view_raw(tbl)

      render_hits_view(
        tbl,
        colors = overview_colors(
          hits_summary,
          sel$protein,
          sel$compounds,
          variable = input$color_variable,
          key = ckey,
          trunc = input$truncate_names
        ),
        color_variable = color_mode(input$color_variable),
        truncate_names = input$truncate_names,
        units = units,
        # Nothing picked, or a protein declared without compounds
        empty_message = if (!length(sel$compounds)) {
          "No compound selected"
        }
      )
    },
    server = FALSE
  ) |>
    shiny::bindEvent(
      ov_selection(),
      render_trigger(),
      input$truncate_names,
      ov_table_cols()
    )

  ##### Color variable UI ----
  output$color_variable_ui <- shiny::renderUI({
    shiny::req(hits_summary)

    # Every variable the samples here can differ in (one protein
    # at a time); opens on the experiment's main factor
    choices <- c(
      Compound = "Compounds",
      Concentration = if ("Concentration" %in% names(units)) {
        "Concentration"
      },
      Time = if ("Time" %in% names(units)) "Time",
      Sample = "Samples"
    )
    bslib::tooltip(
      shiny::selectInput(
        ns("color_variable"),
        label = NULL,
        choices = choices,
        selected = default_color_variable(ckey, units)
      ),
      "Color mapping",
      placement = "top"
    )
  })
}
