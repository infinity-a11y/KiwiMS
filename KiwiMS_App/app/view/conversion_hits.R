# app/view/conversion_hits.R

# Hits interface: the table of all hits and the navigation out of it.
# Called by the results observer of conversion_main.R, which passes the state it
# shares with the other interfaces.

box::use(
  app / logic / conversion_ui[hits_results_ui],
  app / logic / conversion_colors[key_colors, sample_level_colors],
  app / logic / conversion_spectra[overview_choices],
  app /
    logic /
    hits_tables[
      render_hits_table,
      filter_hits_table,
      hits_bar_cols,
      hits_base_col,
      hits_col_choices,
      hits_view_table,
      sample_view_columns,
      sort_hits_table,
      transform_per_adduct,
      sample_view_col_kind,
    ],
  app / logic / kinetics_fit[complex_key],
  app / logic / plot_download[setup_table_dl, prepare_hits_export],
  app / logic / logging[get_session_prefix],
)

#' @export
render_hits_interface <- function(
  input,
  output,
  session,
  ns,
  conversion_sidebar_vars,
  declaration_vars,
  protein_table_data,
  compound_table_data,
  hits_unified_current,
  hits_unified_raw,
  hits_pending_nav,
  track_iface_observer,
  picked_cols,
  color_mode,
  render_result_interface,
  navigate_overview,
  navigate_kinetics,
  result_list,
  hits_summary,
  units,
  ckey
) {
  render_result_interface(
    "hits",
    hits_results_ui(ns, hits_summary, units, key = ckey)
  )

  ##### Hits unified table ----
  hits_col_selection <- picked_cols(
    "hits_tab_col_select",
    hits_col_choices(hits_summary, units)$selected
  )

  # Sample View of the picked samples and compounds, one row per
  # sample (transform_per_adduct()). Filtered before the rows are
  # combined, so Cmp Name and the compound columns follow the
  # compound selection.
  sample_view_table <- function(compounds = NULL, samples = NULL) {
    transform_per_adduct(
      filter_hits_table(
        sort_hits_table(hits_summary, units),
        selected_cols = names(hits_summary),
        compounds = compounds,
        samples = samples,
        units = units
      ),
      proteins_table = protein_table_data(),
      compounds_table = compound_table_data(),
      samples_table = declaration_vars$sample_table,
      max_multiples = shiny::isolate(
        conversion_sidebar_vars$result_list()
      )$max_multiples
    )
  }

  # The table has its own colour settings: the Relative Binding
  # colour kick (render_trigger) is not one of its events, so it is
  # not rebuilt while the other panels are used. The Display is one
  # of them, so a switch always renders (and releases the overlay
  # its click put up, see hits_results_ui()).
  hits_tab_trigger <- shiny::reactive({
    list(
      per_adduct = input$hits_per_adduct,
      color_variable = input$hits_color_variable,
      cols = hits_col_selection(),
      compounds = input$hits_tab_compound_select,
      samples = input$hits_tab_sample_select
    )
  }) |>
    shiny::debounce(200)

  output$hits_unified_tab <- DT::renderDT({
    # Waits for the debounced pickers, not only the inputs: the
    # output's first run comes once the pickers are bound but before
    # the debounce has passed them on, and its table was built again
    # 200 ms later. That run leaves the output (and its spinner) as
    # it is rather than clearing it.
    tab_inputs <- hits_tab_trigger()
    shiny::req(
      hits_summary,
      tab_inputs$samples,
      tab_inputs$compounds,
      tab_inputs$color_variable,
      cancelOutput = TRUE
    )
    if (isTRUE(input$hits_per_adduct == "Sample View")) {
      hits_table <- sample_view_table(
        compounds = input$hits_tab_compound_select,
        samples = input$hits_tab_sample_select
      )
      hits_table <- sample_view_columns(
        hits_table,
        hits_col_selection(),
        units = units
      )
    } else {
      hits_table <- hits_view_table(
        hits_summary,
        hits_col_selection(),
        units = units,
        compounds = input$hits_tab_compound_select,
        samples = input$hits_tab_sample_select
      )
    }

    hits_unified_raw(hits_table)

    clickable_cols <- c("Sample ID", "Protein", "Cmp Name")
    if ("Concentration" %in% names(units)) {
      clickable_cols <- c(clickable_cols, units[["Concentration"]])
    }

    hits_datatable <- render_hits_table(
      hits_table = hits_table,
      concentration_colors = if (
        input$hits_color_variable == "Concentration" &&
          "Concentration" %in% names(units)
      ) {
        key_colors(
          ckey,
          "Concentration",
          unique(hits_table[[units[["Concentration"]]]])
        )
      } else {
        NULL
      },
      # Every percentage as a bar in its cell
      bar_chart = hits_bar_cols(hits_table),
      # Compounds by their row's compound; samples by their own
      # colour, their protein's or their time's
      colors = if (input$hits_color_variable == "Compounds") {
        key_colors(ckey, "Compounds", unique(hits_table$`Cmp Name`))
      } else if (
        input$hits_color_variable %in% c("Samples", "Protein", "Time")
      ) {
        sample_level_colors(
          ckey,
          input$hits_color_variable,
          unique(hits_table$`Sample ID`)
        )
      } else {
        NULL
      },
      color_variable = color_mode(input$hits_color_variable),
      truncated = FALSE,
      clickable = clickable_cols,
      per_adduct = input$hits_per_adduct,
      units = units
    )

    hits_unified_current(hits_datatable)
    return(hits_datatable)
  }) |>
    shiny::bindEvent(hits_tab_trigger(), ignoreNULL = FALSE)

  ##### Hits unified table export ----
  setup_table_dl(
    input,
    output,
    session,
    "hits_unified_tab",
    data_fn = function() prepare_hits_export(hits_unified_raw()),
    filename_fn = function() {
      paste0(get_session_prefix(), "_Hits_Table")
    }
  )

  ##### Update column selector when display mode changes ----
  track_iface_observer(shiny::observeEvent(
    input$hits_per_adduct,
    {
      always_excluded <- c(
        "Sample ID",
        "Protein",
        "Cmp Name",
        "truncSample_ID",
        "Tot. Binding [%]",
        if ("Concentration" %in% names(units)) {
          units[["Concentration"]]
        } else {
          NULL
        },
        if ("Time" %in% names(units)) units[["Time"]] else NULL
      )

      if (input$hits_per_adduct == "Sample View") {
        # A proteoform's columns are picked by their plain name
        adduct_cols <- unique(hits_base_col(names(
          sample_view_table()
        )))
        kind <- sample_view_col_kind(adduct_cols)
        adduct_binding_cols <- adduct_cols[
          kind %in% c("binding", "total", "complex")
        ]
        adduct_mass_cols <- adduct_cols[kind %in% "mass"]
        new_choices <- adduct_cols[
          !adduct_cols %in%
            c(always_excluded, adduct_binding_cols, adduct_mass_cols)
        ]
        adduct_selected <- new_choices[
          new_choices %in%
            c(
              "Theor. Prot. [Da]",
              "Int. Prot. [%]",
              "Theor. Cmp [Da]",
              "Bind. Stoich.",
              "Binding [%]",
              "Correct [%]"
            )
        ]
        hits_col_selection(adduct_selected)
        shinyWidgets::updatePickerInput(
          session,
          "hits_tab_col_select",
          choices = new_choices,
          selected = adduct_selected
        )
      } else {
        per_hit <- hits_col_choices(hits_summary, units)
        hits_col_selection(per_hit$selected)
        shinyWidgets::updatePickerInput(
          session,
          "hits_tab_col_select",
          choices = per_hit$choices,
          selected = per_hit$selected
        )
      }
    },
    ignoreInit = TRUE
  ))

  ##### Hits unified table clicking observer ----
  track_iface_observer(shiny::observeEvent(
    input$hits_unified_tab_cell_clicked,
    {
      shiny::req(
        input$hits_unified_tab_cell_clicked,
        hits_unified_current()
      )

      cell_clicked <- input$hits_unified_tab_cell_clicked

      if (
        !is.null(cell_clicked) &&
          length(cell_clicked) &&
          !is.na(hits_unified_current()$x$data[
            cell_clicked$row,
            cell_clicked$col + 1
          ])
      ) {
        data <- hits_unified_current()$x$data
        cols <- names(data)
        sample_col <- which(cols == "Sample ID") - 1
        prot_col <- which(cols == "Protein") - 1
        cmp_col <- which(cols == "Cmp Name") - 1
        conc_col <- if ("Concentration" %in% names(units)) {
          which(cols == units[["Concentration"]]) - 1
        } else {
          integer(0)
        }

        # The protein and compound of the clicked row: a compound
        # opens with the protein it was found on, a concentration
        # with the kinetics of the row's complex
        row_value <- function(col) {
          if (!col %in% cols) {
            return(NA_character_)
          }
          as.character(data[[col]][cell_clicked$row])
        }
        # A Sample View row lists every compound of its sample
        # ("A, B"); it opens with the first one
        first_compound <- function(value) {
          known <- unique(stats::na.omit(hits_summary$`Cmp Name`))
          if (is.na(value) || value %in% known) {
            return(value)
          }
          listed <- known[startsWith(value, paste0(known, ", "))]
          if (length(listed)) {
            listed[which.max(nchar(listed))]
          } else {
            value
          }
        }
        row_protein <- row_value("Protein")
        row_compound <- first_compound(row_value("Cmp Name"))

        select_interface <- function(value) {
          shinyjs::runjs(sprintf(
            "document.querySelector('#%s input[value=\"%s\"]').click();",
            sub(
              "conversion_main",
              "conversion_sidebar",
              ns("analysis_select"),
              fixed = TRUE
            ),
            value
          ))
        }

        if (length(sample_col) && cell_clicked$col == sample_col) {
          hits_pending_nav(list(
            type = "sample",
            value = cell_clicked$value
          ))
          select_interface(2)
        } else if (length(prot_col) && cell_clicked$col == prot_col) {
          navigate_overview(as.character(cell_clicked$value))
          select_interface(2)
        } else if (length(cmp_col) && cell_clicked$col == cmp_col) {
          compound <- row_compound
          protein <- row_protein
          # Without the row's protein, the first protein the
          # compound was declared with
          if (is.na(protein)) {
            choices <- overview_choices(hits_summary)
            with_cmp <- vapply(
              choices$compounds,
              function(d) compound %in% d$compound,
              logical(1)
            )
            protein <- choices$proteins$protein[
              choices$proteins$protein %in% names(with_cmp)[with_cmp]
            ][1]
          }
          navigate_overview(protein, compound)
          select_interface(2)
        } else if (length(conc_col) && cell_clicked$col == conc_col) {
          shiny::req(length(result_list$kinetics) > 0)
          navigate_kinetics(
            as.character(cell_clicked$value),
            key = if (!is.na(row_protein) && !is.na(row_compound)) {
              complex_key(row_protein, row_compound)
            }
          )
          select_interface(3)
        }
      }
    },
    ignoreNULL = TRUE,
    ignoreInit = TRUE
  ))
}
