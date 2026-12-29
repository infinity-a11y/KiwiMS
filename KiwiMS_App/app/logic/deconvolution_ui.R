# app/logic/deconvolution_ui.R
box::use(
  bslib[as_fill_carrier, card, card_body, input_switch, tooltip],
  DT[DTOutput, datatable, formatStyle, JS],
  plotly[plotlyOutput],
  shiny,
  shinyjs[disabled, hidden],
  shinyWidgets[progressBar, radioGroupButtons],
  waiter[spin_wave, withWaiter],
)

box::use(
  app / logic / plot_download[plot_dl_popover, table_dl_popover],
  app / logic / report[report_toggle],
  app /
    logic /
    ui_components[
      card_grid,
      number_field,
      result_card,
      save_button,
    ],
  app / logic / unidec_params[unidec_params],
  app / logic / user_settings[read_user_settings],
)

# The parameter inputs of the initiation card, each with the user setting it
# starts from. Also drives the "Reset to default" button and the per-session
# memory of entered values in deconvolution_main.R.
#' @export
deconv_param_settings <- c(
  startz = "deconv_startz",
  endz = "deconv_endz",
  minmz = "deconv_minmz",
  maxmz = "deconv_maxmz",
  masslb = "deconv_masslb",
  massub = "deconv_massub",
  time_start = "deconv_time_start",
  time_end = "deconv_time_end",
  peakwindow = "deconv_peakwindow",
  peaknorm = "deconv_peaknorm",
  peakthresh = "deconv_peakthresh",
  massbins = "deconv_massbins"
)

# What each of them is, shown on hover
#' @export
deconv_param_hints <- c(
  startz = "Lowest charge state a peak may be assigned to.",
  endz = "Highest charge state a peak may be assigned to.",
  minmz = "Lower end of the m/z range that is deconvoluted.",
  maxmz = "Upper end of the m/z range that is deconvoluted.",
  masslb = "Lowest mass the deconvoluted spectrum may contain.",
  massub = "Highest mass the deconvoluted spectrum may contain.",
  time_start = "Start of the retention time window whose scans are summed; blank = from the first scan.",
  time_end = "End of the retention time window whose scans are summed; blank = to the last scan.",
  peakwindow = "A peak is picked only if it is the tallest point within this distance on both sides.",
  peaknorm = "Scale of the reported peak intensities: as is, tallest = 100, or sum = 100; binding ratios do not depend on it.",
  peakthresh = "Lowest intensity of a picked peak, as a fraction of the tallest one.",
  massbins = "Distance between two data points of the deconvoluted spectrum."
)

# The values the parameter inputs start from: the stored user settings, with
# anything in `values` (keyed by input id) taking precedence.
#' @export
deconv_param_defaults <- function(values = NULL) {
  s <- read_user_settings()
  defs <- lapply(deconv_param_settings, function(key) s[[key]])
  for (id in intersect(names(values), names(defs))) {
    defs[[id]] <- values[[id]]
  }
  defs
}

# Configuration ----

# A parameter of the initiation card: its label, field and save button.
# `advanced` ones are locked until "Edit advanced settings" is ticked.
param_row <- function(ns, id, label, field, advanced = FALSE, hint = NULL) {
  shiny$div(
    class = "param-row",
    if (is.null(hint)) {
      shiny$span(label)
    } else {
      tooltip(shiny$span(label), hint, placement = "left")
    },
    if (advanced) {
      shiny$div(class = "deconv-param-input-adv", disabled(field))
    } else {
      field
    },
    save_button(ns, paste0("save_", id, "_btn"))
  )
}

# Further UniDec parameters (unidec_params.R): those of one group, each with
# its value from `values`. Native selects, as the list of a selectize one is cut
# off at the edge of the card.
unidec_rows <- function(ns, group, values) {
  lapply(
    Filter(function(p) p$group == group, unidec_params),
    function(p) {
      id <- paste0("ud_", p$key)
      field <- if (is.null(p$choices)) {
        # Blank is UniDec's default
        number_field(
          ns(id),
          NULL,
          value = values[[p$key]],
          min = p$min,
          max = p$max,
          step = p$step,
          whole = p$whole,
          optional = TRUE
        )
      } else {
        shiny$selectInput(
          ns(id),
          NULL,
          choices = p$choices,
          selected = values[[p$key]],
          selectize = FALSE
        )
      }
      param_row(
        ns,
        id,
        p$label,
        field,
        advanced = TRUE,
        hint = sprintf("%s (UniDec: %s)", p$hint, p$key)
      )
    }
  )
}

# The Start button, fixed at the end of the sidebar. It belongs to the main
# module.
#' @export
deconvolution_start_ui <- function(ns) {
  shiny$div(
    class = "start-section",
    shiny$uiOutput(ns("deconvolute_start_ui"))
  )
}

# A card of parameters; `hint` explains its title on hover
param_card <- function(ns, title, hint, help, ...) {
  result_card(
    ns,
    tooltip(shiny$span(title), hint, placement = "bottom"),
    ...,
    help = help,
    class = "param-card",
    full_screen = FALSE
  )
}

# Deconvolution initiation interface
# `values`: the parameters as last entered in this session, so that a
# re-render (reset, end of a run) does not throw the user's input away.
# `unidec`: the values of the further parameters.
#' @export
deconvolution_init_ui <- function(ns, values = NULL, unidec) {
  defaults <- deconv_param_defaults(values)
  number <- function(id, label, min, max, step, advanced = FALSE) {
    param_row(
      ns,
      id,
      label,
      number_field(
        ns(id),
        NULL,
        value = defaults[[id]],
        min = min,
        max = max,
        step = step,
        whole = id %in% c("startz", "endz", "peakwindow"),
        optional = id %in% c("time_start", "time_end")
      ),
      advanced = advanced,
      hint = deconv_param_hints[[id]]
    )
  }

  card(
    class = "main-card deconvolution-init",
    card_body(
      padding = 0,
      gap = 0,
      shiny$div(
        class = "toolbar",
        shiny$checkboxInput(ns("show_advanced"), "Edit advanced settings"),
        tooltip(
          shiny$actionButton(
            ns("reset_params"),
            "Reset to default",
            icon = shiny$icon("rotate-left")
          ),
          "Put every parameter and the folders back to their saved defaults",
          placement = "top"
        ),
        # The next step, or what is wrong with the input
        shiny$uiOutput(ns("start_hint"), class = "hint-slot"),
        shiny$uiOutput(ns("conf_ui"), class = "conf-picker")
      ),
      card_grid(
        col_widths = c(4, 4, 4),
        param_card(
          ns,
          "Charge state [z]",
          "The charge states UniDec may assign to the peaks of the m/z spectrum.",
          "charge_range_tooltip_bttn",
          number("startz", "Low", 1, 200, 1),
          number("endz", "High", 1, 200, 1),
          unidec_rows(ns, "charge", unidec)
        ),
        param_card(
          ns,
          "Mass range [Da]",
          "The masses the deconvoluted spectrum may contain.",
          "mass_range_tooltip_bttn",
          number("masslb", "Low", 1, 2000000, 1),
          number("massub", "High", 1, 2000000, 1),
          unidec_rows(ns, "mass", unidec)
        ),
        param_card(
          ns,
          "Peak parameters",
          "How peaks are picked from the deconvoluted spectrum.",
          "peak_parameter_tooltip_bttn",
          number("peakwindow", "Detection window [Da]", 1, 500, 1, TRUE),
          param_row(
            ns,
            "peaknorm",
            "Peak normalization",
            shiny$selectInput(
              ns("peaknorm"),
              NULL,
              choices = c(
                "None" = 0,
                "Maximum" = 1,
                "Sum" = 2
              ),
              selected = as.character(defaults$peaknorm),
              selectize = FALSE
            ),
            advanced = TRUE,
            hint = deconv_param_hints[["peaknorm"]]
          ),
          number("peakthresh", "Threshold", 0, 1, 0.01, TRUE)
        ),
        param_card(
          ns,
          "Deconvolution range [m/z]",
          "The m/z window of the measured spectrum that is deconvoluted.",
          "mz_range_tooltip_bttn",
          number("minmz", "Low", 1, 100000, 0.1),
          number("maxmz", "High", 1, 100000, 0.1),
          unidec_rows(ns, "mz", unidec)
        ),
        param_card(
          ns,
          "Retention time and data preparation",
          paste(
            "Scans within this window are summed for deconvolution. Leave a",
            "field blank to read from the first or to the last scan; both blank",
            "uses the whole acquisition."
          ),
          "retention_time_tooltip_bttn",
          number("time_start", "Start [min]", 0, 100, 0.05),
          number("time_end", "End [min]", 0, 100, 0.05),
          unidec_rows(ns, "scans", unidec)
        ),
        param_card(
          ns,
          "Resolution and peak shape",
          "The mass axis of the deconvoluted spectrum, and the peaks expected in the m/z spectrum.",
          "sample_rate_tooltip_bttn",
          number("massbins", "Sample rate [Da]", 0.1, 10, 0.1, TRUE),
          unidec_rows(ns, "resolution", unidec)
        ),
        param_card(
          ns,
          "Charge assignment",
          "How the data points of the m/z spectrum are assigned to charge states.",
          "charge_assignment_tooltip_bttn",
          unidec_rows(ns, "assignment", unidec)
        ),
        param_card(
          ns,
          "m/z axis and intensities",
          "How the m/z spectrum is prepared before the deconvolution.",
          "mz_axis_tooltip_bttn",
          unidec_rows(ns, "preparation", unidec)
        ),
        param_card(
          ns,
          "Mass spectrum",
          "How the deconvoluted spectrum and its peaks are calculated.",
          "mass_spectrum_tooltip_bttn",
          unidec_rows(ns, "spectrum", unidec)
        )
      )
    )
  )
}

# Run and results ----

# Deconvolution result controls interface. `state` draws them as a run left
# them (a page reloaded after a dropped connection): `icon` the status icon
# shown ("processing", "processing_fin", "processing_error",
# "processing_stop"), `value` and `title` of the progress bar, `reset` for the
# Reset button in place of Abort, `report` and `forward` to enable Report and
# Conversion. Without it, as a run starts.
deconvolution_status_controls <- function(ns, state = NULL) {
  # The status icons are hidden but the one the state shows
  status_icon <- function(id, icon, class = NULL) {
    tag <- shiny$div(
      id = ns(id),
      class = paste(c("run-status", class), collapse = " "),
      icon
    )
    if (identical(state$icon, id)) tag else hidden(tag)
  }
  report_button <- shiny$actionButton(
    ns("deconvolution_report"),
    "Report",
    icon = shiny$icon("square-poll-vertical"),
    `data-hold` = "report"
  )
  conversion_button <- shiny$actionButton(
    ns("forward_deconvolution"),
    "Conversion",
    icon = shiny$icon("forward-fast")
  )

  shiny$div(
    class = "toolbar run-controls",
    status_icon("processing", shiny$icon("spinner", class = "fa-spin")),
    status_icon("processing_stop", shiny$icon("circle-stop")),
    status_icon(
      "processing_error",
      shiny$icon("circle-exclamation"),
      class = "status-err"
    ),
    status_icon("processing_fin", shiny$icon("circle-check")),
    progressBar(
      id = ns("progressBar"),
      value = state$value %||% 0,
      title = state$title %||% "Initiating Deconvolution",
      display_pct = TRUE
    ),
    shiny$uiOutput(ns("result_picker_ui"), class = "run-sample"),
    shiny$uiOutput(ns("running_dest_ui")),
    if (Sys.getenv("KIWIMS_DEV_MODE") == "TRUE") {
      shiny$actionButton(ns("show_log"), NULL, icon = shiny$icon("code"))
    },
    if (isTRUE(state$reset)) {
      shiny$actionButton(
        ns("deconvolute_end"),
        "Reset",
        icon = shiny$icon("repeat")
      )
    } else {
      shiny$actionButton(
        ns("deconvolute_end"),
        "Abort",
        icon = shiny$icon("circle-stop")
      )
    },
    # One text for both states of the button: the tooltip is built once, while
    # the button is enabled when the run ends
    tooltip(
      shiny$span(
        if (isTRUE(state$report)) report_button else disabled(report_button)
      ),
      "Create a report of the finished run",
      placement = "top"
    ),
    if (isTRUE(state$forward)) {
      conversion_button
    } else {
      disabled(conversion_button)
    }
  )
}

# Settings of the Spectrum card. Which ones apply depends on whether one sample
# or "Show All" is selected; see the decon-show-all body class toggled in
# deconvolution_main.R and the matching rules in _deconvolution.scss.
spectrum_settings <- function(ns) {
  shiny$div(
    class = "decon-spectrum-settings",
    shiny$div(
      class = "decon-settings-all",
      radioGroupButtons(
        ns("spectrum_kind"),
        "View",
        choices = c("Cubic", "Planar"),
        size = "sm",
        justified = TRUE
      )
    ),
    shiny$div(
      class = "decon-settings-single",
      shiny$radioButtons(
        ns("toggle_result"),
        NULL,
        choiceNames = list("Deconvoluted", "Raw m/z"),
        choiceValues = list(FALSE, TRUE)
      ),
      input_switch(ns("spectrum_annotation"), "Annotate Mass", TRUE),
      input_switch(ns("spectrum_symbols"), "Show Symbols", TRUE)
    ),
    # This and the view start by the number of spectra, see refresh_results()
    shiny$div(
      class = "decon-settings-all",
      input_switch(ns("spectrum_symbols_all"), "Show Symbols")
    ),
    # No effect on the raw m/z view
    input_switch(ns("spectrum_uniscore"), "Color Peaks by UniScore", TRUE),
    input_switch(ns("spectrum_fit"), "Fit Mass Range", TRUE)
  )
}

# value_table(): A name and a value per row, styled as the app's other tables
#' @export
value_table <- function(rows, empty = "No data") {
  datatable(
    rows,
    rownames = FALSE,
    selection = "none",
    class = "order-column value-table",
    options = list(
      dom = "t",
      paging = FALSE,
      ordering = FALSE,
      scrollX = TRUE,
      scrollY = TRUE,
      scrollCollapse = TRUE,
      language = list(emptyTable = empty),
      # The columns are sized once the table is laid out
      initComplete = JS(
        "function(settings, json) {",
        "  var api = this.api();",
        "  setTimeout(function() { api.columns.adjust(); }, 50);",
        "}"
      ),
      columnDefs = list(list(targets = "_all", className = "dt-center"))
    )
  ) |>
    # Light rows, as in the Hits table
    formatStyle(names(rows), color = "black", backgroundColor = "#f2f2f2")
}

# Deconvolution running interface (no batch mode); `state` as for
# deconvolution_status_controls()
#' @export
deconvolution_results_ui <- function(ns, state = NULL) {
  card(
    class = "main-card",
    card_body(
      padding = 0,
      gap = 0,
      deconvolution_status_controls(ns, state),
      card_grid(
        col_widths = c(5, 7),
        card_grid(
          col_widths = c(12, 6, 6),
          row_heights = c("minmax(0, 3fr)", "minmax(0, 2fr)"),
          result_card(
            ns,
            "Sample Distribution",
            withWaiter(plotlyOutput(ns("heatmap"), height = "100%")),
            settings = shiny$radioButtons(
              ns("plate_color"),
              "Tile Color",
              c("Number of Peaks" = "peaks", "UniScore" = "uniscore")
            ),
            export = plot_dl_popover(ns, "plate"),
            help = "well_plate_tooltip_bttn"
          ),
          # The selected sample's metrics, or their mean and SD for "Show All"
          result_card(
            ns,
            "Metrics",
            DTOutput(ns("metrics_table")),
            # The ids of the two tables in the report (decon_report_elements)
            export = table_dl_popover(ns, "metrics"),
            help = "decon_metrics_tooltip_bttn"
          ),
          # The run's deconvolution settings, the same for every spectrum
          result_card(
            ns,
            "Parameters",
            DTOutput(ns("params_table")),
            settings = input_switch(
              ns("params_advanced"),
              "Show Advanced Settings",
              FALSE
            ),
            export = table_dl_popover(ns, "params"),
            help = "decon_params_tooltip_bttn"
          )
        ),
        result_card(
          ns,
          "Spectrum",
          as_fill_carrier(shiny$div(
            id = ns("spectrum_plot"),
            class = "spectrum-plot",
            # Holds either the plot or the failure message, never both -- see
            # output$spectrum_container in deconvolution_main.R for why.
            shiny$uiOutput(ns("spectrum_container"), fill = TRUE),
            # Shown while a spectrum is drawn, see spectrum_busy() in
            # deconvolution_main.R. Outside spectrum_container, so a re-render
            # of that does not take the spinner with it.
            shiny$div(class = "spectrum-busy", spin_wave())
          )),
          settings = spectrum_settings(ns),
          export = shiny$tagList(
            shiny$uiOutput(ns("spectrum_report_toggle"), inline = TRUE),
            plot_dl_popover(ns, "decon_spectrum")
          ),
          help = "mass_spectra_tooltip_bttn"
        )
      )
    )
  )
}
