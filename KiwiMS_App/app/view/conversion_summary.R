# app/view/conversion_summary.R

# Summary interface: protocol, statistics and Batch Control.
# Called by the results observer of conversion_main.R, which passes the state it
# shares with the other interfaces.

box::use(
  app / logic / conversion_ui[summary_results_ui],
  app / logic / report_conversion[log_html],
  app / logic / conversion_colors[color_key, stats_groups],
  app / logic / conversion_labels[kinetic_symbols_html, parse_log_lines],
  app / logic / conversion_tables[set_selected_tab],
  app /
    logic /
    hit_search[
      is_complex_row,
      hits_per_sample,
      max_observed_stoichiometry,
    ],
  app / logic / mass_shifts[tip_item],
  app /
    logic /
    stats_plots[
      stats_histogram,
      stats_boxplot,
      stats_scatter,
      stats_violin,
      batch_plate_heatmap,
    ],
  app / logic / plot_download[setup_plot_dl, plot_dl_popover],
  app / logic / ui_components[card_grid, result_card, with_spinner, stat_value],
  app / logic / logging[get_session_prefix],
)

#' @export
render_summary_interface <- function(
  input,
  output,
  session,
  ns,
  conversion_sidebar_vars,
  heatmap_pending_sample,
  stats_scatter_pending_sample,
  stats_boxplot_pending_sample,
  stats_violin_pending_sample,
  protein_table_data,
  compound_table_data,
  conversion_vars,
  track_iface_observer,
  render_result_interface,
  result_list,
  hits_summary
) {
  render_result_interface(
    "summary",
    summary_results_ui(
      ns,
      batch_control = "Well" %in%
        names(hits_summary) &&
        !all(is.na(hits_summary$Well)) &&
        !all(
          trimws(as.character(hits_summary$Well)) %in%
            c("", "NA", "N/A")
        )
    )
  )

  output$summary_protocol <- shiny::renderUI({
    snapshot <- conversion_sidebar_vars$console_log_snapshot()
    shiny::req(!is.null(snapshot))
    shiny::tags$pre(
      id = ns("protocol_log"),
      # Its messages hold sample and compound names as they are
      shiny::HTML(log_html(snapshot))
    )
  })

  output$stats_histogram <- plotly::renderPlotly({
    rl <- conversion_sidebar_vars$result_list()
    shiny::req(rl, rl$hits_summary)
    stats_histogram(
      rl$hits_summary,
      theme = "light",
      show = input$stats_show_metric %||% "Correct"
    )
  })

  output$stats_boxplot <- plotly::renderPlotly({
    rl <- conversion_sidebar_vars$result_list()
    shiny::req(rl, rl$hits_summary)

    stats_boxplot(
      rl$hits_summary,
      theme = "light",
      show_points = isTRUE(input$stats_boxplot_show_points),
      show = input$stats_show_metric %||% "Correct",
      fit_box = isTRUE(input$stats_boxplot_fit_box)
    )
  })

  output$stats_scatter <- plotly::renderPlotly({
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
      theme = "light",
      show = input$stats_show_metric %||% "Correct"
    )
  })

  output$stats_violin <- plotly::renderPlotly({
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
      theme = "light",
      key = conversion_vars$color_key,
      show_points = isTRUE(input$stats_violin_show_points),
      show = input$stats_show_metric %||% "Correct"
    )
  })

  batch_heatmap_var_map <- list(
    list(
      value = "Total % Binding",
      label = "Total % Binding",
      id = "batch_heatmap_total_pct",
      is_pct = TRUE,
      is_combined = FALSE
    ),
    list(
      value = NULL,
      values = c("% Correct", "% Unmatched"),
      var_labels = c(
        "Correct" = "% Correct",
        "Unmatched" = "% Unmatched"
      ),
      label = "Hit Rate",
      id = "batch_heatmap_pct_cmp",
      is_pct = TRUE,
      is_combined = TRUE
    ),
    list(
      value = "Compound",
      label = "Compound",
      id = "batch_heatmap_compound",
      is_pct = FALSE,
      is_combined = FALSE
    ),
    list(
      value = "Protein",
      label = "Protein",
      id = "batch_heatmap_protein",
      is_pct = FALSE,
      is_combined = FALSE
    ),
    list(
      value = "Concentration",
      label = "Concentration",
      id = "batch_heatmap_concentration",
      is_pct = FALSE,
      is_combined = FALSE
    ),
    list(
      value = "Time",
      label = "Time",
      id = "batch_heatmap_time",
      is_pct = FALSE,
      is_combined = FALSE
    )
  )

  output$batch_heatmap_cards <- shiny::renderUI({
    rl <- conversion_sidebar_vars$result_list()
    shiny::req(rl, rl$hits_summary)
    hs <- rl$hits_summary
    available <- c(
      "Total % Binding",
      "% Correct",
      "% Unmatched",
      "Compound",
      "Protein"
    )
    # Concentration and time columns carry their unit
    if (any(startsWith(names(hs), "Concentration"))) {
      available <- c(available, "Concentration")
    }
    if (any(startsWith(names(hs), "Time"))) {
      available <- c(available, "Time")
    }

    cards <- lapply(batch_heatmap_var_map, function(vm) {
      is_avail <- if (isTRUE(vm$is_combined)) {
        any(vm$values %in% available)
      } else {
        vm$value %in% available
      }
      if (!is_avail) {
        return(NULL)
      }

      result_card(
        ns,
        vm$label,
        with_spinner(plotly::plotlyOutput(
          ns(vm$id),
          height = "100%"
        )),
        help = paste0(vm$id, "_help"),
        # Only the variable cards without a setting go without the
        # settings menu
        settings = if (isTRUE(vm$is_combined) || isTRUE(vm$is_pct)) {
          shiny::tagList(
            if (isTRUE(vm$is_combined)) {
              shinyWidgets::radioGroupButtons(
                ns(paste0(vm$id, "_var_select")),
                label = NULL,
                choices = vm$var_labels[vm$var_labels %in% available],
                selected = vm$values[1],
                size = "sm",
                justified = TRUE
              )
            },
            if (isTRUE(vm$is_pct)) {
              bslib::input_switch(
                ns(paste0(vm$id, "_pct_scale_100")),
                "Full Scale (0–100%)"
              )
            }
          )
        },
        export = plot_dl_popover(ns, vm$id)
      )
    })
    cards <- Filter(Negate(is.null), cards)
    # Six cards go three by two on a wide screen, four two by two
    do.call(
      card_grid,
      c(
        cards,
        list(
          col_widths = if (length(cards) == 4) {
            bslib::breakpoints(md = 6)
          } else {
            bslib::breakpoints(md = 6, xxl = 4)
          },
          class = "batch-heatmap-grid"
        )
      )
    )
  })

  lapply(batch_heatmap_var_map, function(vm) {
    local({
      v <- vm$value
      combined_values <- vm$values
      plot_id <- vm$id
      pct <- isTRUE(vm$is_pct)
      is_combined <- isTRUE(vm$is_combined)

      build_heatmap <- function(theme) {
        rl <- conversion_sidebar_vars$result_list()
        shiny::req(rl, rl$hits_summary)
        hs <- rl$hits_summary
        active_v <- if (is_combined) {
          radio_val <- input[[paste0(plot_id, "_var_select")]]
          if (is.null(radio_val)) combined_values[1] else radio_val
        } else {
          v
        }
        if (active_v %in% c("Concentration", "Time")) {
          shiny::req(any(startsWith(names(hs), active_v)))
        }
        sm <- if (
          pct && isTRUE(input[[paste0(plot_id, "_pct_scale_100")]])
        ) {
          "min100"
        } else {
          "minmax"
        }
        batch_plate_heatmap(
          hs,
          variable = active_v,
          key = conversion_vars$color_key,
          scale_mode = sm,
          theme = theme
        )
      }

      output[[plot_id]] <- plotly::renderPlotly(build_heatmap("light"))

      setup_plot_dl(
        input,
        output,
        session,
        plot_id,
        plot_id = plot_id,
        build_fn = build_heatmap,
        filename_fn = function() {
          active_v <- if (is_combined) {
            radio_val <- input[[paste0(plot_id, "_var_select")]]
            if (is.null(radio_val)) combined_values[1] else radio_val
          } else {
            v
          }
          paste0(
            get_session_prefix(),
            "_Batch_Heatmap_",
            gsub(
              "_+",
              "_",
              gsub("[^A-Za-z0-9]+", "_", trimws(active_v))
            )
          )
        }
      )
    })
  })

  # Start polling JS to bind click handlers to rendered plotly tiles
  session$sendCustomMessage(
    "kiwiMS_attachHeatmapClicks",
    list(inputId = session$ns("heatmap_well_click"))
  )
  session$sendCustomMessage(
    "kiwiMS_attachScatterClicks",
    list(
      inputId = session$ns("stats_scatter_click"),
      plotElId = session$ns("stats_scatter")
    )
  )
  session$sendCustomMessage(
    "kiwiMS_attachScatterClicks",
    list(
      inputId = session$ns("stats_boxplot_click"),
      plotElId = session$ns("stats_boxplot")
    )
  )
  session$sendCustomMessage(
    "kiwiMS_attachScatterClicks",
    list(
      inputId = session$ns("stats_violin_click"),
      plotElId = session$ns("stats_violin")
    )
  )

  # Well click → navigate to Relative Binding / Sample View.
  # ignoreInit = TRUE prevents the newly-created observer from firing
  # with a stale heatmap_well_click value left over from a previous
  # click (which would immediately re-navigate every time results_observer
  # re-runs with analysis_select == 1).
  track_iface_observer(shiny::observeEvent(
    input$heatmap_well_click,
    {
      click <- input$heatmap_well_click
      shiny::req(!is.null(click))
      rl <- conversion_sidebar_vars$result_list()
      shiny::req(rl, rl$hits_summary)
      hs <- rl$hits_summary
      # result_list()$hits_summary is raw (untransformed): column is
      # "Sample", but after transform_hits it becomes "Sample ID".
      # Picker choices come from the transformed version; values are identical.
      sample_col <- if ("Sample ID" %in% names(hs)) {
        "Sample ID"
      } else {
        "Sample"
      }
      shiny::req("Well" %in% names(hs), sample_col %in% names(hs))
      # The heatmaps place the rows by position, 1 = A
      well_id <- paste0(
        LETTERS[as.integer(click$y)],
        as.integer(click$x)
      )
      norm_wells <- gsub(
        "^([A-Z]+)0*(\\d+)$",
        "\\1\\2",
        toupper(as.character(hs[["Well"]]))
      )
      idx <- match(well_id, norm_wells)
      shiny::req(!is.na(idx))
      sample_id <- hs[[sample_col]][idx]
      shiny::req(
        !is.na(sample_id),
        nzchar(trimws(as.character(sample_id)))
      )
      heatmap_pending_sample(as.character(sample_id))
      shinyjs::runjs(
        "document.querySelector('#app-conversion_sidebar-analysis_select input[value=\"2\"]').click();"
      )
    },
    ignoreNULL = TRUE,
    ignoreInit = TRUE
  ))

  # Apply pending sample once Relative Binding interface is active
  # and the picker has been rendered (req on picker avoids racing the renderUI)
  track_iface_observer(shiny::observe({
    pending <- heatmap_pending_sample()
    shiny::req(!is.null(pending))
    shiny::req(conversion_sidebar_vars$analysis_select() == 2)
    shiny::req(!is.null(input$conversion_sample_picker))
    shinyWidgets::updatePickerInput(
      session,
      "conversion_sample_picker",
      selected = pending
    )
    set_selected_tab("Sample View", session)
    heatmap_pending_sample(NULL)
  }))

  # Scatter click → navigate to Relative Binding / Sample View
  track_iface_observer(shiny::observeEvent(
    input$stats_scatter_click,
    {
      click <- input$stats_scatter_click
      shiny::req(
        !is.null(click),
        !is.null(click$sample),
        nzchar(trimws(as.character(click$sample)))
      )
      stats_scatter_pending_sample(as.character(click$sample))
      shinyjs::runjs(
        "document.querySelector('#app-conversion_sidebar-analysis_select input[value=\"2\"]').click();"
      )
    },
    ignoreNULL = TRUE,
    ignoreInit = TRUE
  ))

  track_iface_observer(shiny::observe({
    pending <- stats_scatter_pending_sample()
    shiny::req(!is.null(pending))
    shiny::req(conversion_sidebar_vars$analysis_select() == 2)
    shiny::req(!is.null(input$conversion_sample_picker))
    shinyWidgets::updatePickerInput(
      session,
      "conversion_sample_picker",
      selected = pending
    )
    set_selected_tab("Sample View", session)
    stats_scatter_pending_sample(NULL)
  }))

  # Boxplot point click → navigate to Relative Binding / Sample View
  track_iface_observer(shiny::observeEvent(
    input$stats_boxplot_click,
    {
      click <- input$stats_boxplot_click
      shiny::req(
        !is.null(click),
        !is.null(click$sample),
        nzchar(trimws(as.character(click$sample)))
      )
      stats_boxplot_pending_sample(as.character(click$sample))
      shinyjs::runjs(
        "document.querySelector('#app-conversion_sidebar-analysis_select input[value=\"2\"]').click();"
      )
    },
    ignoreNULL = TRUE,
    ignoreInit = TRUE
  ))

  track_iface_observer(shiny::observe({
    pending <- stats_boxplot_pending_sample()
    shiny::req(!is.null(pending))
    shiny::req(conversion_sidebar_vars$analysis_select() == 2)
    shiny::req(!is.null(input$conversion_sample_picker))
    shinyWidgets::updatePickerInput(
      session,
      "conversion_sample_picker",
      selected = pending
    )
    set_selected_tab("Sample View", session)
    stats_boxplot_pending_sample(NULL)
  }))

  # Violin point click → navigate to Relative Binding / Sample View
  track_iface_observer(shiny::observeEvent(
    input$stats_violin_click,
    {
      click <- input$stats_violin_click
      shiny::req(
        !is.null(click),
        !is.null(click$sample),
        nzchar(trimws(as.character(click$sample)))
      )
      stats_violin_pending_sample(as.character(click$sample))
      shinyjs::runjs(
        "document.querySelector('#app-conversion_sidebar-analysis_select input[value=\"2\"]').click();"
      )
    },
    ignoreNULL = TRUE,
    ignoreInit = TRUE
  ))

  track_iface_observer(shiny::observe({
    pending <- stats_violin_pending_sample()
    shiny::req(!is.null(pending))
    shiny::req(conversion_sidebar_vars$analysis_select() == 2)
    shiny::req(!is.null(input$conversion_sample_picker))
    shinyWidgets::updatePickerInput(
      session,
      "conversion_sample_picker",
      selected = pending
    )
    set_selected_tab("Sample View", session)
    stats_violin_pending_sample(NULL)
  }))

  output$pstat_n_samples <- shiny::renderUI({
    stat_value(
      length(unique(hits_summary$`Sample ID`)),
      "samples subjected to analysis"
    )
  })

  output$pstat_n_hits <- shiny::renderUI({
    rl <- conversion_sidebar_vars$result_list()
    shiny::req(rl, rl$hits_summary)

    stat_value(
      sum(is_complex_row(rl$hits_summary)),
      "binding compounds observed"
    )
  })

  # Max. hits of a single sample. When the samples do not all carry
  # the same number, the spread is named in the sub-line and the
  # full distribution listed on hover, as the Alerts card lists
  # its messages.
  output$pstat_hits_per_sample <- shiny::renderUI({
    rl <- conversion_sidebar_vars$result_list()
    shiny::req(rl, rl$hits_summary)

    per_sample <- hits_per_sample(rl$hits_summary)
    shiny::req(length(per_sample) > 0)

    if (length(unique(per_sample)) == 1) {
      return(stat_value(
        max(per_sample),
        sprintf("in each of %d samples", length(per_sample))
      ))
    }
    bslib::tooltip(
      shiny::div(
        class = "has-hint",
        stat_value(
          max(per_sample),
          sprintf(
            "%d-%d over %d samples",
            min(per_sample),
            max(per_sample),
            length(per_sample)
          )
        )
      ),
      make_pstat_tooltip(
        sprintf(
          "%d hit%s",
          per_sample,
          ifelse(per_sample == 1, "", "s")
        ),
        "warn"
      ),
      placement = "auto"
    )
  })

  # Mean of a quality metric over all samples; `warn` and `err` say
  # whether it calls for a warning colour
  quality_stat <- function(col, warn, err) {
    hs <- dplyr::distinct(hits_summary, `Sample ID`, .keep_all = TRUE)
    vals <- suppressWarnings(as.numeric(hs[[col]]))
    m <- mean(vals, na.rm = TRUE)
    stat_value(
      sprintf("%.1f%%", m),
      sprintf("+/- %.1f%% SD", stats::sd(vals, na.rm = TRUE)),
      class = if (isTRUE(err(m))) {
        "value-err"
      } else if (isTRUE(warn(m))) {
        "value-warn"
      }
    )
  }
  # Shown in the Protocol and in the Statistics tab
  output$pstat_correct <- output$pstat_correct_stat <-
    shiny::renderUI(quality_stat(
      "Correct [%]",
      warn = function(m) m < 50,
      err = function(m) m < 10
    ))
  output$pstat_unmatched <- output$pstat_unmatched_stat <-
    shiny::renderUI(quality_stat(
      "Unmatched [%]",
      warn = function(m) m > 50,
      err = function(m) m > 90
    ))

  # Shared helpers for Alerts / Warnings cards; the messages come
  # from parse_log_lines()
  # The card only shows the count; the messages are listed in a
  # tooltip, each with its title (the text before the first ": ")
  # in bold, the explanation below it and how often it occurred.
  make_pstat_tooltip <- function(msgs, state) {
    tbl <- sort(table(msgs), decreasing = TRUE)
    items <- lapply(seq_along(tbl), function(i) {
      txt <- names(tbl)[i]
      cnt <- as.integer(tbl[[i]])
      # Counts folded into the message ("... ×3")
      folded <- regmatches(txt, regexpr("\\s*×\\d+$", txt))
      if (length(folded) > 0) {
        cnt <- cnt * as.integer(sub("^\\s*×", "", folded))
        txt <- sub("\\s*×\\d+$", "", txt)
      }
      split_at <- regexpr(": ", txt, fixed = TRUE)
      title <- if (split_at > 0) substr(txt, 1, split_at - 1) else txt
      detail <- if (split_at > 0) {
        substr(txt, split_at + 2, nchar(txt))
      }
      tip_item(
        state,
        shiny::HTML(kinetic_symbols_html(title)),
        if (!is.null(detail)) {
          shiny::HTML(kinetic_symbols_html(detail))
        },
        count = if (cnt > 1) cnt
      )
    })
    shiny::div(class = "tip-list", items)
  }

  pstat_count_card <- function(n, msgs, state) {
    if (n == 0) {
      return(stat_value(n, "No alerts"))
    }
    bslib::tooltip(
      shiny::div(
        class = "has-hint",
        stat_value(
          n,
          shiny::tagList(
            shiny::icon("circle-info"),
            "Hover for details"
          ),
          class = "value-warn"
        )
      ),
      make_pstat_tooltip(msgs, state),
      placement = "auto"
    )
  }

  output$pstat_alerts <- shiny::renderUI({
    shiny::req(conversion_sidebar_vars$console_log_snapshot())
    parsed <- parse_log_lines(conversion_sidebar_vars$console_log_snapshot())
    pstat_count_card(parsed$n_err, parsed$err_msgs, "err")
  })

  output$pstat_warnings <- shiny::renderUI({
    shiny::req(conversion_sidebar_vars$console_log_snapshot())
    parsed <- parse_log_lines(conversion_sidebar_vars$console_log_snapshot())
    pstat_count_card(parsed$n_warn_total, parsed$warn_msgs, "warn")
  })

  output$pstat_peak_tol <- shiny::renderUI({
    val <- conversion_sidebar_vars$peak_tolerance()
    stat_value(
      sprintf("%g Da", if (is.null(val)) 3 else val),
      "maximum acceptable mass deviation"
    )
  })

  output$pstat_max_stoich <- shiny::renderUI({
    # The cap the displayed run was executed with, not the current
    # sidebar value (which may have been changed since the run)
    cap <- result_list$max_multiples
    observed <- max_observed_stoichiometry(hits_summary)
    stat_value(
      if (is.na(observed)) "N/A" else observed,
      if (is.null(cap)) {
        "highest stoichiometry assigned in the run"
      } else {
        sprintf("of %s searched for", cap)
      }
    )
  })

  output$pstat_n_proteins <- shiny::renderUI({
    # Not one whose samples have no protein or complex peak
    detected <- length(unique(stats::na.omit(
      hits_summary$Protein[!is.na(suppressWarnings(as.numeric(
        hits_summary$`Tot. Binding [%]`
      )))]
    )))
    declared <- sum(
      !is.na(protein_table_data()$Protein) &
        nzchar(trimws(as.character(protein_table_data()$Protein)))
    )
    stat_value(
      detected,
      sprintf("of %d declared", declared),
      class = if (detected < declared) "value-warn"
    )
  })

  output$pstat_n_compounds <- shiny::renderUI({
    # Counted from the adducts: a declared compound that was not
    # found still names its rows without one
    cmp_vals <- as.character(hits_summary$`Cmp Name`[
      is_complex_row(hits_summary)
    ])
    detected <- length(unique(cmp_vals[nzchar(trimws(cmp_vals))]))
    declared <- sum(
      !is.na(compound_table_data()$Compound) &
        nzchar(trimws(as.character(compound_table_data()$Compound)))
    )
    stat_value(
      detected,
      sprintf("of %d declared", declared),
      class = if (detected < declared) "value-warn"
    )
  })

  track_iface_observer(shiny::observe({
    rl <- conversion_sidebar_vars$result_list()
    shiny::req(rl, rl$hits_summary)
    hs <- rl$hits_summary
    groups <- stats_groups(hs, conversion_vars$color_key %||% color_key(hs))
    choices <- groups$choices
    default_grp <- groups$default
    # Isolated: reacting to the inputs updated below would re-trigger
    # this observer with every selection it sends
    cur_violin <- shiny::isolate(input$stats_violin_groupby)
    cur_scatter <- shiny::isolate(input$stats_scatter_groupby)
    sel_violin <- if (
      !is.null(cur_violin) && cur_violin %in% choices
    ) {
      cur_violin
    } else {
      default_grp
    }
    sel_scatter <- if (
      !is.null(cur_scatter) && cur_scatter %in% choices
    ) {
      cur_scatter
    } else {
      default_grp
    }

    shiny::updateSelectInput(
      session,
      "stats_violin_groupby",
      choices = choices,
      selected = sel_violin
    )
    shiny::updateSelectInput(
      session,
      "stats_scatter_groupby",
      choices = choices,
      selected = sel_scatter
    )
  }))

  # The Batch Control tab is built only when the samples have wells
  # (summary_results_ui()) and Protocol is the first tab, so the
  # panel needs no tab commands - sent with the panel's first render
  # they reach the browser before the tabs exist.
}
