# app/view/conversion_kinetics.R

# Kinetics interface: results, proteoforms, diagnostics and concentrations.
# Called by the results observer of conversion_main.R, which passes the state it
# shares with the other interfaces. FALSE when the complex has no kinetics to
# show.

box::use(
  app / logic / conversion_ui[kinact_ki_results_ui],
  app / logic / conversion_colors[get_contrast_color, key_colors, key_symbols],
  app / logic / conversion_labels[format_scientific, kinetic_symbols_html],
  app / logic / conversion_spectra[multiple_spectra],
  app / logic / conversion_tables[checkboxColumn],
  app /
    logic /
    conversion_units[
      make_unit_view,
      conc_display,
      convert_conc_keys,
      convert_hits_units,
      convert_kobs_result_units,
      convert_kinact_ki_units,
      convert_result_list_units,
    ],
  app / logic / hit_search[is_complex_row],
  app / logic / hits_tables[js_code_gen, render_table_view, filter_table_view],
  app / logic / kinetics_fit[proteoform_kinetics],
  app /
    logic /
    kinetics_plots[
      make_binding_plot,
      make_binding_surface_plot,
      kobs_model_at,
      make_kobs_plot,
      make_kinetics_residual_plot,
      make_kinetics_plateau_plot,
      make_kinetics_series_plot,
      make_kinetics_saturation_plot,
    ],
  app / logic / mass_shifts[tip_item],
  app /
    logic /
    proteoforms[
      has_proteoforms,
      proteoform_binding,
      proteoform_comparison_table,
      proteoform_kobs_plot,
      proteoform_paired_plot,
      proteoform_paired_has_limits,
      proteoform_colors,
    ],
  app /
    logic /
    plot_download[
      setup_plot_dl,
      setup_table_dl,
      prepare_hits_export,
    ],
  app / logic / ui_components[panel, stat_value],
  app / logic / logging[get_session_prefix],
  app / logic / palette[tint],
)

#' @export
render_kinetics_interface <- function(
  input,
  output,
  session,
  ns,
  fit_spectrum,
  conversion_vars,
  kobs_result_raw,
  kobs_selection_pending,
  kinact_ki_result,
  iface_state,
  track_iface_observer,
  render_result_interface,
  result_list,
  hits_summary,
  units,
  ckey
) {
  # Reset any prior concentration exclusions so plots match the table
  conversion_vars$modified_results <- NULL

  # The observers of a previous build of this panel (another
  # complex) would keep writing their stale values
  lapply(iface_state$kinetics_observers, function(o) o$destroy())
  iface_state$kinetics_observers <- NULL

  # Kinetics of the complex picked in the Results Menu: its samples,
  # with the hits of its compound only
  kinetics_complex <- result_list$kinetics_complex
  if (!is.null(kinetics_complex)) {
    result_list$hits_summary <- result_list$kinetics_hits
    hits_summary <- hits_summary[
      hits_summary$`Sample ID` %in%
        result_list$kinetics_hits$Sample &
        hits_summary$Protein %in% kinetics_complex$protein &
        hits_summary$`Cmp Name` %in%
          c(NA, "N/A", kinetics_complex$compound),
      ,
      drop = FALSE
    ]
  }

  # A click on a concentration in the Hits table opens the panel on
  # it, once the panel is built for the complex the click asked for.
  # Left unused for long, it is dropped rather than catch a later
  # visit by surprise.
  kinetics_nav <- iface_state$kinetics_nav
  if (
    !is.null(kinetics_nav) &&
      difftime(Sys.time(), kinetics_nav$time, units = "secs") > 30
  ) {
    kinetics_nav <- iface_state$kinetics_nav <- NULL
  }
  if (
    !is.null(kinetics_nav) &&
      !is.null(kinetics_nav$complex) &&
      !identical(kinetics_nav$complex, kinetics_complex$key)
  ) {
    kinetics_nav <- NULL
  }
  if (!is.null(kinetics_nav)) {
    iface_state$kinetics_nav <- NULL
  }
  iface_state$kinetics_fitted_conc <- character(0)

  # A complex without k_obs has nothing to show but the reason
  if (is.null(result_list$binding_kobs_result)) {
    render_result_interface(
      "kinetics",
      panel(
        shiny::h4(kinetics_complex$key),
        shiny::p(shiny::HTML(kinetic_symbols_html(paste0(
          "No binding kinetics for this complex: ",
          if (is.null(kinetics_complex$reason)) {
            "no k_obs could be fitted"
          } else {
            kinetics_complex$reason
          },
          ". The protocol log has the details."
        ))))
      )
    )
    return(FALSE)
  }

  # Assign formatted hits to reactive variable
  conversion_vars$formatted_hits <- hits_summary

  # Concentration colours, fixed from all concentrations of the
  # result (see color_key()); everything keyed by concentration
  # (curves, tables, cards) reads from here. A function of the theme,
  # as the dark export draws the dark variant.
  conc_levels <- unique(hits_summary[[units[["Concentration"]]]])

  build_concentration_colors <- function(theme = "light") {
    key_colors(ckey, "Concentration", conc_levels, theme = theme)
  }
  iface_state$kinetics_observers <- list()

  # Assign concentrations to reactive variable
  conversion_vars$concentrations <- concentrations <- hits_summary[
    is_complex_row(hits_summary),
  ] |>
    dplyr::count(
      !!rlang::sym(units[[
        "Concentration"
      ]])
    ) |>
    dplyr::filter(n > 2) |>
    dplyr::select(1) |>
    unlist() |>
    unname() |>
    as.character()

  all_fitted_conc <- rownames(
    result_list$binding_kobs_result$kobs_result_table
  )
  iface_state$kinetics_fitted_conc <- all_fitted_conc

  # Concentration the panel opens on (see kinetics_nav above)
  nav_conc <- if (
    !is.null(kinetics_nav) && kinetics_nav$conc %in% all_fitted_conc
  ) {
    kinetics_nav$conc
  }

  conc_selected <- rep(TRUE, length(all_fitted_conc))
  names(conc_selected) <- all_fitted_conc
  conversion_vars$select_concentration <- conc_selected
  kobs_selection_pending(NULL)

  ##### Unit view ----
  # The "Unit View" pickers let the user read the results in units
  # other than the ones the samples were declared in. The fitted
  # result objects stay in the declared units; everything rendered
  # below goes through these converted views.
  unit_view <- shiny::reactive({
    make_unit_view(
      units,
      conc_unit = input$conc_unit_results,
      time_unit = input$time_unit_results
    )
  })

  view_units <- shiny::reactive(unit_view()$units)

  view_hits <- shiny::reactive({
    convert_hits_units(hits_summary, units, unit_view())
  })

  # The function is what the export builders call with their theme,
  # the reactive is what the on-screen renders read.
  build_view_colors <- function(theme = "light") {
    conc_colors <- build_concentration_colors(theme)

    stats::setNames(
      conc_colors,
      unname(convert_conc_keys(
        names(conc_colors),
        unit_view()
      ))
    )
  }

  view_colors <- shiny::reactive(build_view_colors())

  view_fitted_conc <- shiny::reactive({
    convert_conc_keys(all_fitted_conc, unit_view())
  })

  # Marker symbol per concentration, fixed from all concentrations
  # of the result so every plot (Binding, concentration tabs, fit
  # diagnostics) and every complex shows a concentration with the
  # same shape
  view_symbols <- shiny::reactive({
    sym <- key_symbols(
      ckey,
      unique(c(all_fitted_conc, as.character(ckey$concentrations)))
    )
    stats::setNames(
      sym,
      unname(convert_conc_keys(names(sym), unit_view()))
    )
  })

  # Results currently on display: the recomputed ones when
  # concentrations were excluded, otherwise the original fit
  view_results <- shiny::reactive({
    convert_result_list_units(
      if (is.null(conversion_vars$modified_results)) {
        result_list
      } else {
        conversion_vars$modified_results
      },
      unit_view()
    )
  })

  # Per-proteoform kinetics are offered when the complex's protein
  # was declared with several masses, the condition
  # proteoform_kinetics() fits them under
  proteoform_species_binding <- proteoform_binding(
    result_list$hits_summary
  )
  show_proteoforms <- has_proteoforms(proteoform_species_binding)
  if (!show_proteoforms) {
    proteoform_species_binding <- NULL
  }

  # Call function to render kinact/KI results interface
  render_result_interface(
    "kinetics",
    kinact_ki_results_ui(
      ns,
      hits_summary,
      all_fitted_conc,
      units = units,
      proteoforms = show_proteoforms,
      paired_limits = show_proteoforms &&
        proteoform_paired_has_limits(proteoform_species_binding),
      selected_conc = nav_conc
    )
  )

  ##### Binding tab ----

  ###### Result cards ----
  # The cards read the global fit. kinact and KI are only shown when
  # the data saturates; otherwise their cards say why they are not
  # determinable, and the fit warnings (also listed under Warnings
  # in the Summary Statistics) appear in the cards they concern.
  view_kinact_ki <- shiny::reactive({
    convert_kinact_ki_units(kinact_ki_result(), unit_view())
  })

  # format_scientific() returns a tag list for powers of ten; render it
  # to one HTML string so it can be pasted into labels
  fmt_num <- function(x) as.character(format_scientific(x))

  # Wherever a short label needs an on-hover explanation, instead of
  # the native title attribute, which browsers render as a plain
  # unstyled system tooltip
  hover_info <- function(trigger, detail) {
    bslib::tooltip(trigger, detail, placement = "auto")
  }

  # Badge naming a warning, explained on hover
  warning_badge <- function(label, detail) {
    hover_info(
      shiny::div(
        class = "result-warning has-hint",
        shiny::icon("triangle-exclamation"),
        shiny::span(label)
      ),
      detail
    )
  }

  # Concentrations that carried data but could not be fitted. They
  # are absent from the Per-Concentration Fits table and from the global
  # fit, so without this chip the only trace would be the protocol
  # log — and a missing concentration silently narrows the measured
  # range the saturation diagnostics are read against.
  skipped_conc_warning <- function(skipped, conc_unit) {
    if (is.null(skipped) || nrow(skipped) == 0) {
      return(NULL)
    }
    n <- nrow(skipped)
    detail <- paste(
      vapply(
        seq_len(n),
        function(i) {
          paste0(
            "<b>",
            skipped$concentration[i],
            " ",
            conc_unit,
            "</b> — ",
            kinetic_symbols_html(skipped$reason[i])
          )
        },
        character(1)
      ),
      collapse = "<br>"
    )
    shiny::div(
      class = "result-warnings",
      warning_badge(
        sprintf(
          "%d concentration%s excluded",
          n,
          if (n == 1) "" else "s"
        ),
        tip_item("warn", "Not included in the fit", shiny::HTML(detail))
      )
    )
  }

  card_warnings <- function(res, codes = NULL, exclude = NULL) {
    warnings <- res$Warnings
    if (!is.null(codes)) {
      warnings <- Filter(function(w) w$code %in% codes, warnings)
    }
    if (!is.null(exclude)) {
      warnings <- Filter(function(w) !w$code %in% exclude, warnings)
    }
    if (length(warnings) == 0) {
      return(NULL)
    }
    shiny::div(
      class = "result-warnings",
      lapply(warnings, function(w) {
        warning_badge(
          shiny::HTML(kinetic_symbols_html(w$title)),
          shiny::HTML(kinetic_symbols_html(w$detail))
        )
      })
    )
  }

  ci_text <- function(ci) {
    if (any(is.na(ci))) {
      return(NULL)
    }
    paste0("95% CI ", fmt_num(ci[1]), " – ", fmt_num(ci[2]))
  }

  kinetic_line <- function(html, title) {
    if (length(html) == 0) {
      return(NULL)
    }
    hover_info(
      shiny::div(class = "stat-sub has-hint", shiny::HTML(html)),
      title
    )
  }

  kinetic_value <- function(value, unit_label) {
    stat_value(shiny::HTML(paste0(
      value,
      " <small>",
      unit_label,
      "</small>"
    )))
  }

  # Statistics as inline items (± SE, CI) that share lines
  kinetic_stats <- function(...) {
    items <- Filter(function(x) length(x) > 0, list(...))
    if (length(items) == 0) {
      return(NULL)
    }
    shiny::div(
      class = paste(
        "stat-sub d-flex flex-wrap justify-content-center",
        "column-gap-3"
      ),
      lapply(items, function(item) {
        shiny::span(shiny::HTML(item))
      })
    )
  }

  # Card content when the kinact/KI fit failed; the k_obs table and
  # plots below still show what was measured
  fit_failed_card <- function() {
    stat_value(
      class = "opacity-50",
      "N/A",
      shiny::HTML(paste0(
        "The k<sub>inact</sub>/K<sub>I</sub> fit failed - ",
        "see the protocol log"
      ))
    )
  }

  param_card <- function(res, row, unit_label) {
    params <- res$Params
    if (res$Status != "saturated" || is.na(params[row, 1])) {
      # The warnings say why (saturation not reached / KI not
      # determinable), so the value itself only reads n.d.
      return(shiny::tagList(
        hover_info(
          shiny::div(
            class = "stat-value opacity-50 has-hint",
            "n.d."
          ),
          "not determinable"
        ),
        card_warnings(res, c("no_saturation", "ki_undetermined")) %||%
          kinetic_stats("not determinable")
      ))
    }

    # No t / p: they test the constant against zero, which any
    # binding data passes and which reads like a quality measure;
    # the confidence interval answers how well it is determined
    shiny::tagList(
      kinetic_value(fmt_num(params[row, 1]), unit_label),
      kinetic_stats(
        paste0("± ", fmt_num(params[row, 2])),
        ci_text(res$Params_CI[row, ])
      )
    )
  }

  ###### Calculated kinact value ----
  output$kinact <- shiny::renderUI({
    res <- view_kinact_ki()
    if (is.null(res)) {
      return(fit_failed_card())
    }
    param_card(res, "kinact", paste0(unit_view()$time_unit, "⁻¹"))
  })

  ###### Calculated KI value ----
  output$Ki <- shiny::renderUI({
    res <- view_kinact_ki()
    if (is.null(res)) {
      return(fit_failed_card())
    }
    param_card(res, "KI", unit_view()$conc_unit)
  })

  ###### Calculated kinact/KI value ----
  output$Kinact_Ki <- shiny::renderUI({
    res <- view_kinact_ki()
    if (is.null(res)) {
      return(fit_failed_card())
    }
    ratio <- res$Ratio

    model_label <- if (res$Model == "hyperbolic") {
      "hyperbolic fit"
    } else {
      "linear fit (no saturation)"
    }

    series_text <- if (!is.null(res$Series)) {
      paste0(
        "<b>Series</b> ",
        paste(
          vapply(
            seq_len(nrow(res$Series)),
            function(i) {
              paste(
                htmltools::htmlEscape(res$Series$series[i]),
                fmt_num(res$Series$ratio[i])
              )
            },
            character(1)
          ),
          collapse = " · "
        )
      )
    }

    shiny::tagList(
      kinetic_value(
        fmt_num(ratio[["Estimate"]]),
        paste0(
          unit_view()$conc_unit,
          "⁻¹ ",
          unit_view()$time_unit,
          "⁻¹"
        )
      ),
      kinetic_stats(
        if (!is.na(ratio[["Std. Error"]])) {
          paste0("± ", fmt_num(ratio[["Std. Error"]]))
        },
        ci_text(ratio[c("CI 2.5%", "CI 97.5%")])
      ),
      kinetic_line(
        paste0("<b>Model</b> ", model_label),
        title = sprintf(
          "Global fit of %d samples at %d concentrations; curvature p = %s",
          res$Fit$n_points,
          res$Fit$n_concentrations,
          signif(res$Fit$p_curvature, 2)
        )
      ),
      kinetic_line(
        series_text,
        title = "kinact/KI fitted to each replicate series on its own"
      ),
      # Cross-check against the classic two-step fit
      if (!is.null(res$Two_Step)) {
        outside <- isFALSE(res$Two_Step$within_ci)
        kinetic_line(
          paste0(
            "<b>Two-step (classic)</b> ",
            fmt_num(res$Two_Step$ratio)
          ),
          title = paste0(
            "For comparison only: the k_obs of each concentration ",
            "fitted to a hyperbola without weights; kinact/KI is ",
            "the quotient of the two fitted constants. Shown ",
            "dash-dotted in the k_obs Curve (enable in the plot ",
            "settings). ",
            if (outside) {
              paste0(
                "Outside the 95 % CI of the global fit: the least ",
                "certain k_obs at high concentrations dominate it."
              )
            } else {
              "It agrees with the global fit within its 95 % CI."
            }
          )
        )
      },
      # Saturation is already stated by the model line and shown
      # in the kinact and KI cards
      card_warnings(
        res,
        exclude = c("no_saturation", "ki_undetermined")
      ),
      skipped_conc_warning(
        convert_kobs_result_units(
          result_list$binding_kobs_result,
          unit_view()
        )$skipped,
        unit_view()$conc_unit
      )
    )
  })

  ###### Kobs result table ----
  output$kobs_result <- DT::renderDT(
    {
      shiny::req(
        result_list
      )

      view <- unit_view()

      # Get results - always the full fit, exclusions are applied
      # through the checkbox column
      kobs_results <- convert_kobs_result_units(
        result_list$binding_kobs_result,
        view
      )$kobs_result_table

      conc_col <- paste0("Conc. [", view$conc_unit, "]")

      # The global fit with all concentrations (the table always
      # shows the full fit; the ticks below drive the refit)
      full_kin <- convert_kinact_ki_units(
        result_list$kinact_ki_result,
        view
      )
      conc_num <- as.numeric(rownames(kobs_results))
      pl <- full_kin$Plateaus
      pl_row <- if (is.null(pl)) {
        rep(NA_integer_, length(conc_num))
      } else {
        vapply(
          conc_num,
          function(c0) {
            i <- which(abs(pl$conc - c0) <= 1e-9 * max(abs(c0), 1e-300))
            if (length(i)) i[1] else NA_integer_
          },
          integer(1)
        )
      }
      kobs_global <- ifelse(
        is.na(pl_row),
        NA_real_,
        kobs_model_at(full_kin, conc_num)
      )
      plateau_global <- ifelse(
        is.na(pl_row),
        "\u2013",
        paste0(
          format(round(pl$plateau[pl_row], 1), nsmall = 1),
          ifelse(pl$own[pl_row] %in% TRUE, "", " (shared)")
        )
      )

      kobs_results <- data.frame(
        concentration = conc_num,
        kobs = as.numeric(format(kobs_results$kobs, digits = 3)),
        kobs_se = ifelse(
          is.na(kobs_results$kobs_se),
          "N/A",
          as.character(signif(kobs_results$kobs_se, 3))
        ),
        kobs_global = ifelse(
          is.na(kobs_global),
          "\u2013",
          as.character(signif(kobs_global, 3))
        ),
        plateau = as.numeric(format(kobs_results$plateau, digits = 3)),
        plateau_global = plateau_global
      ) |>
        stats::setNames(c(
          conc_col,
          paste0("kobs alone [", view$time_unit, "\u207b\u00b9]"),
          paste0("SE [", view$time_unit, "\u207b\u00b9]"),
          paste0("kobs global [", view$time_unit, "\u207b\u00b9]"),
          "Plateau alone [%]",
          "Plateau global [%]"
        ))

      kobs_result_raw(kobs_results)

      # On screen the concentration reads like the plots (8×10⁻⁵ in
      # molar units); the export above keeps the number
      conc_key <- as.character(kobs_results[[conc_col]])
      kobs_results[[conc_col]] <- conc_display(conc_key)

      kobs_results[["Plateau alone [%]"]] <- ifelse(
        is.na(kobs_results[["Plateau alone [%]"]]),
        "N/A",
        sprintf("%.1f", kobs_results[["Plateau alone [%]"]])
      )

      # Preserve the current exclusions across a re-render (e.g. when
      # the displayed unit changes), including ticks not yet applied
      included <- shiny::isolate(
        kobs_selection_pending()$select %||%
          conversion_vars$select_concentration
      )
      included <- if (is.null(included)) {
        rep(TRUE, nrow(kobs_results))
      } else {
        selected <- unname(included[all_fitted_conc])
        ifelse(is.na(selected), TRUE, selected)
      }

      kobs_results <- kobs_results |>
        dplyr::mutate(
          Included = checkboxColumn(
            nrow(kobs_results),
            7,
            value = included
          )
        )

      # Kobs present concentrations
      kobs_conc <- kobs_results[[conc_col]]
      # Rows in a light tint of the curves' colours, read in black
      conc_colors <- tint(view_colors())

      DT::datatable(
        data = kobs_results,
        rownames = FALSE,
        selection = "none",
        escape = FALSE,
        class = "order-column",
        options = list(
          dom = "t",
          paging = FALSE,
          # The rows already read in ascending concentration, and
          # half the columns are display strings ("8×10⁻⁵", "N/A",
          # an en-dash) that a click would order alphabetically
          # (KIWI-122), so the headers do not sort at all - like
          # the other result tables of the app
          ordering = FALSE,
          scrollX = TRUE,
          scrollY = TRUE,
          scrollCollapse = TRUE,
          fixedHeader = TRUE,
          stripe = FALSE,
          # Full card width: the columns are sized once the table
          # is laid out, not fixed while its tab may still be hidden
          initComplete = htmlwidgets::JS(
            "function(settings, json) {",
            "  var api = this.api();",
            "  setTimeout(function() { api.columns.adjust(); }, 50);",
            "}"
          ),
          columnDefs = list(
            list(targets = "_all", className = 'dt-center'),
            list(targets = -1, className = 'dt-last-col dt-center')
          )
        ),
        editable = FALSE,
        callback = htmlwidgets::JS(js_code_gen(
          "kobs_result",
          which(names(kobs_results) == "Included"),
          ns = session$ns
        ))
      ) |>
        DT::formatStyle(
          columns = conc_col,
          target = 'row',
          backgroundColor = DT::styleEqual(
            levels = as.character(kobs_conc),
            values = unname(conc_colors[match(
              conc_key,
              names(conc_colors)
            )])
          ),
          color = DT::styleEqual(
            levels = as.character(kobs_conc),
            values = unname(get_contrast_color(conc_colors[match(
              conc_key,
              names(conc_colors)
            )]))
          )
        ) |>
        DT::formatStyle(
          1:6,
          `border-right` = "solid 1px #0000005c"
        )
    },
    server = FALSE
  )

  ###### Binding plot ----
  # Mean ± SD or the individual samples (both together clutter the
  # full plot); the export follows the same choice
  binding_points_mode <- shiny::reactive({
    if (identical(input$binding_points, "mean")) {
      "mean"
    } else {
      "samples"
    }
  })

  # Settings of the other view are greyed out and disabled: the
  # log axis is 3D only, data points and single fits 2D only
  shiny::observeEvent(input$binding_view, {
    is_3d <- identical(input$binding_view, "3d")
    shinyjs::toggleClass(
      "surface_log_conc_wrap",
      "setting-off",
      condition = !is_3d
    )
    shinyjs::toggleState("surface_log_conc", condition = is_3d)
    shinyjs::toggleClass(
      "binding_2d_settings",
      "setting-off",
      condition = is_3d
    )
    shinyjs::toggleState("binding_points", condition = !is_3d)
    shinyjs::toggleState("binding_show_single", condition = !is_3d)
  })

  # 2D: one curve per concentration; 3D: the same global fit as one
  # surface over time and concentration. Screen and export share it.
  build_binding <- function(colors, theme) {
    res <- view_results()
    if (identical(input$binding_view, "3d")) {
      shiny::req(res$kinact_ki_result)
      return(make_binding_surface_plot(
        res$kinact_ki_result,
        res$binding_kobs_result,
        colors,
        view_units(),
        theme,
        log_conc = isTRUE(input$surface_log_conc)
      ))
    }
    make_binding_plot(
      kobs_result = res$binding_kobs_result,
      colors = colors,
      symbol_map = view_symbols(),
      units = view_units(),
      theme = theme,
      points = binding_points_mode(),
      kinact_ki_result = res$kinact_ki_result,
      show_single = isTRUE(input$binding_show_single)
    )
  }

  output$binding_plot <- plotly::renderPlotly({
    shiny::req(result_list)
    build_binding(view_colors(), "light")
  })

  ###### Kobs plot ----
  # Proteoform overlay of the k_obs curve: on by default whenever
  # proteoforms exist (the setting reads NULL until its popover is
  # first opened). proteoform_entries() is defined with the
  # Proteoforms tab below and only exists when show_proteoforms is.
  kobs_overlay <- function() {
    if (show_proteoforms && !isFALSE(input$kobs_show_proteoforms)) {
      proteoform_entries()
    }
  }

  # Fitting every proteoform takes seconds, and Shiny sends the outputs
  # of a flush together: the panel is shown with the pooled fit first
  # and the curve redrawn with the overlay once it is on screen. Not
  # needed for the complex fitted during the run.
  kobs_overlay_due <- shiny::reactiveVal(
    !show_proteoforms || !is.null(result_list$proteoform_fit)
  )

  output$kobs_plot <- plotly::renderPlotly({
    shiny::req(result_list)
    if (!kobs_overlay_due()) {
      session$onFlushed(function() kobs_overlay_due(TRUE))
    }

    make_kobs_plot(
      kinact_ki_result = view_results()$kinact_ki_result,
      colors = view_colors(),
      symbol_map = view_symbols(),
      units = view_units(),
      show_extrapolation = isTRUE(input$kobs_show_extrapolation),
      show_constants = isTRUE(input$kobs_show_constants),
      show_two_step = isTRUE(input$kobs_show_two_step),
      log_conc = isTRUE(input$kobs_log_conc),
      proteoforms = if (kobs_overlay_due()) kobs_overlay(),
      proteoform_palette = if (show_proteoforms) proteoform_palette,
      kobs_table = view_results()$binding_kobs_result$kobs_result_table
    )
  })

  setup_plot_dl(
    input,
    output,
    session,
    "binding",
    build_fn = function(theme) {
      shiny::req(result_list)
      build_binding(build_view_colors(theme), theme)
    },
    filename_fn = function() {
      paste0(
        get_session_prefix(),
        if (identical(input$binding_view, "3d")) {
          "_Binding_Surface"
        } else {
          "_Binding_Curve"
        }
      )
    }
  )

  setup_plot_dl(
    input,
    output,
    session,
    "kobs",
    build_fn = function(theme) {
      shiny::req(result_list)
      make_kobs_plot(
        kinact_ki_result = view_results()$kinact_ki_result,
        colors = build_view_colors(theme),
        symbol_map = view_symbols(),
        units = view_units(),
        theme = theme,
        show_extrapolation = isTRUE(input$kobs_show_extrapolation),
        show_constants = isTRUE(input$kobs_show_constants),
        show_two_step = isTRUE(input$kobs_show_two_step),
        log_conc = isTRUE(input$kobs_log_conc),
        proteoforms = kobs_overlay(),
        proteoform_palette = if (show_proteoforms) {
          proteoform_colors(proteoform_species_binding$species, theme)
        },
        kobs_table = view_results()$binding_kobs_result$kobs_result_table
      )
    },
    filename_fn = function() {
      paste0(get_session_prefix(), "_kobs_Curve")
    }
  )

  ##### Proteoforms tab ----
  if (show_proteoforms) {
    proteoform_palette <- proteoform_colors(
      proteoform_species_binding$species
    )

    # Every proteoform fitted on its own, over the concentrations the
    # pooled fit currently includes, so both compare like for like
    proteoform_fit <- shiny::reactive({
      select <- conversion_vars$select_concentration
      # Fitted during the run (add_proteoform_fit())
      if (
        !is.null(result_list$proteoform_fit) &&
          is.null(conversion_vars$modified_results) &&
          all(select)
      ) {
        return(result_list$proteoform_fit)
      }
      proteoform_kinetics(
        result_list$hits_summary,
        units = c(
          Concentration = gsub(
            ".*\\[(.+)\\].*",
            "\\1",
            units[["Concentration"]]
          ),
          Time = gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]])
        ),
        conc_time = units,
        concentrations_select = if (!is.null(select)) {
          names(select)[which(select)]
        },
        # The thresholds the pooled fit used, not the ones in force:
        # the settings may have changed since it ran
        settings = view_results()$settings$kinetics
      )
    })

    # The report reuses this fit for the complex on display rather
    # than running it again (it refits every species)
    iface_state$proteoform_fit <- proteoform_fit
    iface_state$proteoform_complex <- kinetics_complex$key

    # The same in the displayed units
    proteoform_view <- shiny::reactive({
      view <- unit_view()
      lapply(proteoform_fit(), function(k) {
        k$binding_kobs_result <- convert_kobs_result_units(
          k$binding_kobs_result,
          view
        )
        k$kinact_ki_result <- convert_kinact_ki_units(
          k$kinact_ki_result,
          view
        )
        k
      })
    })

    # k_obs table and fit of every proteoform, as the k_obs plots
    # take them; also read by the k_obs curve of the Binding tab
    proteoform_entries <- function() {
      lapply(proteoform_view(), function(k) {
        list(
          kobs = k$binding_kobs_result$kobs_result_table,
          kinact_ki = k$kinact_ki_result,
          # Share of limit values; above half the species is drawn
          # hidden (see add_proteoform_kobs_traces())
          limit_share = if (k$n_samples > 0) {
            k$n_limit / k$n_samples
          }
        )
      })
    }

    build_proteoform_kobs_plot <- function(theme = "light") {
      pooled <- view_results()
      entries <- c(
        list(
          Pooled = list(
            kobs = pooled$binding_kobs_result$kobs_result_table,
            kinact_ki = pooled$kinact_ki_result
          )
        ),
        proteoform_entries()
      )
      proteoform_kobs_plot(
        entries,
        colors = proteoform_colors(
          proteoform_species_binding$species,
          theme
        ),
        units = view_units(),
        theme = theme
      )
    }

    build_proteoform_table <- function() {
      proteoform_comparison_table(
        proteoform_view(),
        pooled = view_kinact_ki(),
        binding = proteoform_species_binding,
        view = unit_view()
      )
    }

    output$proteoform_kobs_plot <- plotly::renderPlotly({
      shiny::req(result_list)
      build_proteoform_kobs_plot()
    })

    output$proteoform_paired_plot <- plotly::renderPlotly({
      proteoform_paired_plot(
        proteoform_species_binding,
        colors = proteoform_palette,
        show_limits = isTRUE(input$paired_show_limits)
      )
    })

    output$proteoform_table <- DT::renderDT({
      tbl <- build_proteoform_table()
      DT::datatable(
        tbl,
        escape = FALSE,
        rownames = FALSE,
        selection = "none",
        class = "order-column",
        # Scrolling, header and cell layout as in the Binding
        # Analysis table (kobs_result), which shares its styles
        options = list(
          dom = "t",
          paging = FALSE,
          ordering = FALSE,
          scrollX = TRUE,
          scrollY = TRUE,
          scrollCollapse = TRUE,
          fixedHeader = TRUE,
          stripe = FALSE,
          initComplete = htmlwidgets::JS(
            "function(settings, json) {",
            "  var api = this.api();",
            "  setTimeout(function() { api.columns.adjust(); }, 50);",
            "}"
          ),
          columnDefs = list(
            list(targets = "_all", className = "dt-center"),
            list(targets = -1, className = "dt-last-col dt-center")
          )
        )
      ) |>
        # The table has no row colouring of its own and would inherit
        # the dark card's text colour; light rows as in the Hits
        # table, the pooled fit set apart as the reference row
        DT::formatStyle(
          columns = "Proteoform",
          target = "row",
          color = "black",
          backgroundColor = DT::styleEqual(
            "Pooled",
            "#d4d4d4",
            default = "#f2f2f2"
          ),
          fontWeight = DT::styleEqual("Pooled", "bold")
        )
    })

    setup_plot_dl(
      input,
      output,
      session,
      "proteoform_kobs",
      build_fn = function(theme) {
        shiny::req(result_list)
        build_proteoform_kobs_plot(theme)
      },
      filename_fn = function() {
        paste0(get_session_prefix(), "_kobs_per_Proteoform")
      }
    )

    setup_plot_dl(
      input,
      output,
      session,
      "proteoform_paired",
      build_fn = function(theme) {
        proteoform_paired_plot(
          proteoform_species_binding,
          colors = proteoform_colors(
            proteoform_species_binding$species,
            theme
          ),
          theme = theme,
          show_limits = isTRUE(input$paired_show_limits)
        )
      },
      filename_fn = function() {
        paste0(get_session_prefix(), "_Paired_Binding")
      }
    )

    setup_table_dl(
      input,
      output,
      session,
      "proteoform_table",
      data_fn = function() {
        # Plain-text headers and values for the file
        strip <- function(x) {
          x <- gsub("<sup>(-?[0-9]+)</sup>", "^\\1", x)
          x <- gsub("&thinsp;", "", x, fixed = TRUE)
          trimws(gsub("\\s+", " ", gsub("<[^>]+>", "", x)))
        }
        tbl <- build_proteoform_table()
        names(tbl) <- strip(names(tbl))
        tbl[] <- lapply(tbl, strip)
        tbl
      },
      filename_fn = function() {
        paste0(get_session_prefix(), "_Proteoform_Kinetics")
      }
    )
  }

  ##### Fit diagnostics tab ----
  # Each diagnostics plot is rendered on screen and exported with the
  # same builder, so the export follows the chosen theme
  diagnostics_plots <- list(
    diag_residuals = list(
      build = function(res, colors, units, theme) {
        make_kinetics_residual_plot(
          res,
          colors,
          units,
          theme,
          view_symbols()
        )
      },
      file = "_Fit_Residuals"
    ),
    diag_plateaus = list(
      build = function(res, colors, units, theme) {
        make_kinetics_plateau_plot(
          res,
          colors,
          units,
          theme,
          view_symbols(),
          # NULL until the settings popover first opens: on
          fit_y = !isFALSE(input$diag_plateaus_fit_y)
        )
      },
      file = "_Plateaus"
    ),
    diag_series = list(
      build = function(res, colors, units, theme) {
        make_kinetics_series_plot(res, units, theme)
      },
      file = "_kinact_Ki_Series"
    ),
    diag_saturation = list(
      build = function(res, colors, units, theme) {
        make_kinetics_saturation_plot(
          res,
          colors,
          units,
          theme,
          view_symbols()
        )
      },
      file = "_Saturation_Coverage"
    )
  )

  lapply(names(diagnostics_plots), function(id) {
    spec <- diagnostics_plots[[id]]

    output[[paste0(id, "_plot")]] <- plotly::renderPlotly({
      res <- view_results()$kinact_ki_result
      shiny::req(res)
      spec$build(res, view_colors(), view_units(), "light")
    })

    setup_plot_dl(
      input,
      output,
      session,
      id,
      build_fn = function(theme) {
        res <- view_results()$kinact_ki_result
        shiny::req(res)
        spec$build(res, build_view_colors(theme), view_units(), theme)
      },
      filename_fn = function() {
        paste0(get_session_prefix(), spec$file)
      }
    )
  })

  ##### Concentrations tab ----
  # One concentration at a time, picked in the tab. The picker values
  # are the declared concentration keys, so the selection survives a
  # change of the displayed unit; only the labels follow it.
  conc_tab_conc <- shiny::reactive({
    conc <- input$conc_tab_select
    shiny::req(conc, conc %in% all_fitted_conc)
    conc
  })

  conc_tab_result <- shiny::reactive({
    result_list$binding_kobs_result[[conc_tab_conc()]]
  })

  # Same concentration expressed in the displayed unit
  conc_tab_view_conc <- shiny::reactive({
    unname(view_fitted_conc()[conc_tab_conc()])
  })

  # Samples measured at the selected concentration
  conc_tab_samples <- shiny::reactive({
    conc_sample_ids <- unique(hits_summary$`Sample ID`[
      hits_summary[[units["Concentration"]]] == conc_tab_conc()
    ])
    names(result_list$deconvolution)[
      names(result_list$deconvolution) %in% conc_sample_ids
    ]
  })

  # The first update keeps the concentration the panel was opened
  # on; the input may still hold the pick of the previous panel
  conc_picker_selected <- nav_conc
  conc_picker_observer <- track_iface_observer(shiny::observe({
    view_conc <- view_fitted_conc()
    selected <- if (is.null(conc_picker_selected)) {
      shiny::isolate(input$conc_tab_select)
    } else {
      conc_picker_selected
    }
    conc_picker_selected <<- NULL
    shinyWidgets::updatePickerInput(
      session,
      "conc_tab_select",
      choices = stats::setNames(
        all_fitted_conc,
        paste(
          conc_display(unname(view_conc[all_fitted_conc])),
          unit_view()$conc_unit
        )
      ),
      selected = selected
    )
  }))
  iface_state$kinetics_observers <- c(
    iface_state$kinetics_observers,
    list(conc_picker_observer)
  )

  # The selected concentration in the global fit (current
  # exclusions applied): k_obs of the model, its plateau, whether the
  # plateau is its own and how far the curve gets. NULL when the
  # concentration is not part of the global fit.
  conc_tab_global <- shiny::reactive({
    kin <- view_results()$kinact_ki_result
    pl <- kin$Plateaus
    conc <- suppressWarnings(as.numeric(conc_tab_view_conc()))
    if (is.null(pl) || !length(conc) || is.na(conc)) {
      return(NULL)
    }
    i <- which(abs(pl$conc - conc) <= 1e-9 * max(abs(conc), 1e-300))
    if (!length(i)) {
      return(NULL)
    }
    list(
      kobs = kobs_model_at(kin, pl$conc[i[1]]),
      plateau = pl$plateau[i[1]],
      own = isTRUE(pl$own[i[1]]),
      reached = pl$reached[i[1]]
    )
  })

  # Value cards: the global fit as the main value, the concentration
  # fitted on its own beneath it for comparison
  conc_card <- function(...) {
    do.call(stat_value, lapply(list(...), shiny::HTML))
  }
  # Power-of-ten notation with 3 significant digits; a standard
  # error shares the exponent of the value: (9.59 ± 0.69) × 10⁻⁴
  sci_num <- function(x, se = NA) {
    if (!is.finite(x)) {
      return("N/A")
    }
    e <- if (x == 0) 0 else floor(log10(abs(x)))
    m <- signif(x / 10^e, 3)
    if (abs(m) >= 10) {
      m <- m / 10
      e <- e + 1
    }
    fmt <- function(v) format(v, scientific = FALSE, drop0trailing = TRUE)
    mant <- fmt(m)
    if (isTRUE(is.finite(se))) {
      mant <- paste0(mant, " ± ", fmt(signif(se / 10^e, 2)))
      if (e != 0) mant <- paste0("(", mant, ")")
    }
    if (e == 0) {
      return(mant)
    }
    paste0(mant, " × 10<sup>", sub("-", "−", e), "</sup>")
  }

  ###### Calculated kobs value ----
  output$conc_tab_kobs_value <- shiny::renderUI({
    view <- unit_view()
    conc_result <- conc_tab_result()
    kobs <- conc_result$kobs / view$time_factor
    kobs_se <- conc_result$kobs_se / view$time_factor
    alone <- sci_num(kobs, kobs_se)
    global <- conc_tab_global()
    unit <- paste0(" ", view$time_unit, "⁻¹")

    if (is.null(global)) {
      conc_card(paste0(sci_num(kobs), unit), "fitted alone · not in the global fit")
    } else {
      conc_card(
        paste0(sci_num(global$kobs), unit),
        "global fit",
        paste0("fitted alone: ", alone)
      )
    }
  })

  ###### Binding plateau value ----
  output$conc_tab_plateau_value <- shiny::renderUI({
    global <- conc_tab_global()
    alone <- paste0(round(conc_tab_result()$plateau, 1), " %")
    if (is.null(global)) {
      conc_card(alone, "fitted alone · not in the global fit")
    } else {
      conc_card(
        paste0(round(global$plateau, 1), " %"),
        if (global$own) "global fit · own plateau" else "global fit · shared plateau",
        paste0("fitted alone: ", alone)
      )
    }
  })

  ###### Curve completion ----
  # Share of its plateau the curve reaches by the last time point in
  # the global fit; at least plateau_min_reached gives the
  # concentration a plateau of its own
  output$conc_tab_reached_value <- shiny::renderUI({
    global <- conc_tab_global()
    if (is.null(global)) {
      return(conc_card("N/A", "not in the global fit"))
    }
    conc_card(
      paste0(round(100 * global$reached), " %"),
      "of the plateau reached",
      "by the last time point"
    )
  })

  ###### Table view ----
  conc_tbl_raw <- shiny::reactiveVal()

  output$conc_tab_hits <- DT::renderDT({
    view_units_local <- view_units()

    tbl <- view_hits() |>
      dplyr::filter(
        !!rlang::sym(view_units_local["Concentration"]) ==
          conc_tab_view_conc()
      )

    # Summarize inputs
    inputs <- list(
      truncate_names = TRUE,
      color_variable = view_units_local["Concentration"],
      binding_bar = input$conc_tab_table_view_binding_bar,
      tot_binding_bar = input$conc_tab_table_view_tot_binding_bar
    )

    # Prefiltering of table
    tbl <- filter_table_view(
      table = tbl,
      colors = view_colors(),
      inputs = inputs,
      units = view_units_local
    ) |>
      dplyr::arrange(
        as.numeric(!!rlang::sym(view_units_local[["Time"]]))
      )

    # Assign filtered table to reactive for eventual export
    conc_tbl_raw(tbl)

    # Create DT table
    render_table_view(
      table = tbl,
      colors = view_colors(),
      tab = "Concentration",
      inputs = inputs,
      units = view_units_local
    )
  }) |>
    shiny::bindEvent(
      conc_tab_conc(),
      input$conc_tab_table_view_binding_bar,
      input$conc_tab_table_view_tot_binding_bar,
      unit_view(),
      view_colors()
    )

  ###### Concentration table export ----
  setup_table_dl(
    input,
    output,
    session,
    "conc_tab_hits",
    data_fn = function() prepare_hits_export(conc_tbl_raw()),
    filename_fn = function() {
      paste0(
        get_session_prefix(),
        "_Table_View_",
        conc_tab_conc()
      )
    }
  )

  ###### Binding plot ----
  conc_tab_binding_points_mode <- shiny::reactive({
    if (identical(input$conc_tab_binding_points, "mean")) {
      "mean"
    } else {
      "samples"
    }
  })

  output$conc_tab_binding_plot <- plotly::renderPlotly({
    make_binding_plot(
      kobs_result = convert_kobs_result_units(
        result_list$binding_kobs_result,
        unit_view()
      ),
      filter_conc = conc_tab_view_conc(),
      colors = view_colors(),
      symbol_map = view_symbols(),
      units = view_units(),
      points = conc_tab_binding_points_mode(),
      kinact_ki_result = view_results()$kinact_ki_result,
      show_single = !isFALSE(input$conc_tab_binding_show_single)
    )
  })

  setup_plot_dl(
    input,
    output,
    session,
    "conc_tab_binding",
    build_fn = function(theme) {
      make_binding_plot(
        kobs_result = convert_kobs_result_units(
          result_list$binding_kobs_result,
          unit_view()
        ),
        filter_conc = conc_tab_view_conc(),
        colors = build_view_colors(theme),
        symbol_map = view_symbols(),
        units = view_units(),
        theme = theme,
        points = conc_tab_binding_points_mode(),
        kinact_ki_result = view_results()$kinact_ki_result,
        show_single = !isFALSE(input$conc_tab_binding_show_single)
      )
    },
    filename_fn = function() {
      paste0(get_session_prefix(), "_Binding_Curve")
    }
  )

  ###### Multiple spectra plot ----
  conc_tab_cubic <- function() {
    is.null(input$conc_tab_kind) || input$conc_tab_kind == "Cubic"
  }

  output$conc_tab_spectra <- plotly::renderPlotly({
    multiple_spectra(
      results_list = result_list,
      samples = conc_tab_samples(),
      cubic = conc_tab_cubic(),
      time = TRUE,
      hits_summary = view_hits(),
      units = view_units(),
      time_factor = unit_view()$time_factor,
      key = ckey,
      fit_range = !isFALSE(input$conc_tab_fit),
      uniscore = isTRUE(input$conc_tab_uniscore)
    )
  }) |>
    shiny::bindEvent(
      conc_tab_conc(),
      input$conc_tab_kind,
      input$conc_tab_uniscore,
      unit_view()
    )

  track_iface_observer(shiny::observeEvent(
    input$conc_tab_fit,
    fit_spectrum("conc_tab_spectra", input$conc_tab_fit),
    ignoreInit = TRUE
  ))

  setup_plot_dl(
    input,
    output,
    session,
    "conc_tab_spectra",
    plot_id = "conc_tab_spectra",
    build_fn = function(theme) {
      multiple_spectra(
        results_list = result_list,
        samples = conc_tab_samples(),
        cubic = conc_tab_cubic(),
        time = TRUE,
        hits_summary = view_hits(),
        units = view_units(),
        time_factor = unit_view()$time_factor,
        key = ckey,
        fit_range = !isFALSE(input$conc_tab_fit),
        uniscore = isTRUE(input$conc_tab_uniscore),
        theme = theme
      )
    },
    filename_fn = function() {
      paste0(get_session_prefix(), "_Mass_Spectra")
    }
  )
}
