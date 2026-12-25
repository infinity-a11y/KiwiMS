# app/logic/deconvolution_ui.R
box::use(
  bslib[card, card_body, card_header, tooltip],
  plotly[event_data, event_register, plotlyOutput, renderPlotly],
  processx[process],
  shiny,
  shinyjs[delay, disable, disabled, enable, hide, show, hidden, runjs],
  shinyWidgets[
    pickerInput,
    progressBar,
    updateProgressBar
  ],
  clipr[write_clip],
  utils[head, tail],
  waiter[useWaiter, spin_wave, waiter_show, waiter_hide, withWaiter],
)

box::use(
  app / logic / user_settings[read_user_settings],
  app /
    logic /
    plot_download[card_settings_popover, plot_dl_popover],
  app / logic / report[report_toggle],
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

# Deconvolution initiation interface
# `values`: the parameters as last entered in this session, so that a
# re-render (reset, end of a run) does not throw the user's input away.
#' @export
deconvolution_init_ui <- function(
  ns,
  analysis_name_default = "",
  values = NULL
) {
  s <- deconv_param_defaults(values)
  startz_def <- s$startz
  endz_def <- s$endz
  minmz_def <- s$minmz
  maxmz_def <- s$maxmz
  masslb_def <- s$masslb
  massub_def <- s$massub
  time_start_def <- s$time_start
  time_end_def <- s$time_end
  peakwindow_def <- s$peakwindow
  peaknorm_def <- as.character(s$peaknorm)
  peakthresh_def <- s$peakthresh
  massbins_def <- s$massbins

  card(
    card_header(
      shiny$div(
        class = "deconvolution-title",
        "Configure Spectrum Deconvolution"
      )
    ),
    card_body(
      class = "deconvolution-init-card",
      shiny$div(
        class = "deconvolution-init-ui-wrapper",
        shiny$column(
          width = 12,
          shiny$fluidRow(
            shiny$column(
              width = 8,
              shiny$div(
                class = "instruction-info",
                shiny$HTML(
                  paste(
                    "1. Use the sidebar to select the sample(s) for processing &mdash; Thermo .raw files, Waters .raw folders, mzML or mzXML.",
                    "<br/>",
                    "2. Check and configure parameters in the main panel and start deconvolution."
                  )
                )
              ),
              shiny$br()
            ),
            shiny$column(
              width = 4,
              shiny$div(
                class = "show-advanced-ui",
                shiny$checkboxInput(
                  ns("show_advanced"),
                  "Edit advanced settings",
                  value = FALSE
                ),
                tooltip(
                  shiny$actionButton(
                    ns("reset_params"),
                    "Reset to default",
                    icon = shiny$icon("rotate-left"),
                    class = "btn btn-sm btn-default"
                  ),
                  "Put every parameter back to its saved default",
                  placement = "top"
                )
              )
            )
          ),
          shiny$fluidRow(
            shiny$column(
              width = 4,
              shiny$div(
                class = "card-custom",
                card(
                  card_header(
                    class = "bg-dark help-header",
                    tooltip(
                      "Charge state [z]",
                      "The charge states UniDec may assign to the peaks of the m/z spectrum.",
                      placement = "bottom"
                    ),
                    tooltip(
                      shiny$div(
                        class = "tooltip-bttn",
                        shiny$actionButton(
                          ns("charge_range_tooltip_bttn"),
                          label = NULL,
                          icon = shiny$icon("circle-question")
                        )
                      ),
                      "Help",
                      placement = "top"
                    )
                  ),
                  card_body(
                    shiny$fluidRow(
                      shiny$column(
                        width = 4,
                        shiny$h6("Low", style = "margin-top: 8px;")
                      ),
                      shiny$column(
                        width = 7,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input",
                            shiny$numericInput(
                              ns("startz"),
                              "",
                              min = 1,
                              max = 200,
                              value = startz_def,
                              step = 1
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_startz_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    ),
                    shiny$fluidRow(
                      shiny$column(
                        width = 4,
                        shiny$h6("High", style = "margin-top: 8px;")
                      ),
                      shiny$column(
                        width = 7,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input",
                            shiny$numericInput(
                              ns("endz"),
                              "",
                              min = 1,
                              max = 200,
                              value = endz_def,
                              step = 1
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_endz_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    )
                  )
                )
              ),
              shiny$div(
                class = "card-custom",
                card(
                  card_header(
                    class = "bg-dark help-header",
                    tooltip(
                      "Deconvolution range [m/z]",
                      "The m/z window of the measured spectrum that is deconvoluted.",
                      placement = "bottom"
                    ),
                    tooltip(
                      shiny$div(
                        class = "tooltip-bttn",
                        shiny$actionButton(
                          ns("mz_range_tooltip_bttn"),
                          label = NULL,
                          icon = shiny$icon("circle-question")
                        )
                      ),
                      "Help",
                      placement = "top"
                    )
                  ),
                  card_body(
                    shiny$fluidRow(
                      shiny$column(
                        width = 4,
                        shiny$h6("Low", style = "margin-top: 8px;")
                      ),
                      shiny$column(
                        width = 7,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input",
                            shiny$numericInput(
                              ns("minmz"),
                              "",
                              min = 1,
                              max = 100000,
                              value = minmz_def,
                              step = 0.1
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_minmz_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    ),
                    shiny$fluidRow(
                      shiny$column(
                        width = 4,
                        shiny$h6("High", style = "margin-top: 8px;")
                      ),
                      shiny$column(
                        width = 7,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input",
                            shiny$numericInput(
                              ns("maxmz"),
                              "",
                              min = 1,
                              max = 100000,
                              value = maxmz_def,
                              step = 0.1
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_maxmz_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )
            ),
            shiny$column(
              width = 4,
              shiny$div(
                class = "card-custom",
                card(
                  card_header(
                    class = "bg-dark help-header",
                    tooltip(
                      "Mass range [Da]",
                      "The masses the deconvoluted spectrum may contain.",
                      placement = "bottom"
                    ),
                    tooltip(
                      shiny$div(
                        class = "tooltip-bttn",
                        shiny$actionButton(
                          ns("mass_range_tooltip_bttn"),
                          label = NULL,
                          icon = shiny$icon("circle-question")
                        )
                      ),
                      "Help",
                      placement = "top"
                    )
                  ),
                  card_body(
                    shiny$fluidRow(
                      shiny$column(
                        width = 4,
                        shiny$h6("Low", style = "margin-top: 8px;")
                      ),
                      shiny$column(
                        width = 7,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input",
                            shiny$numericInput(
                              ns("masslb"),
                              "",
                              min = 1,
                              max = 2000000,
                              value = masslb_def,
                              step = 1
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_masslb_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    ),
                    shiny$fluidRow(
                      shiny$column(
                        width = 4,
                        shiny$h6("High", style = "margin-top: 8px;")
                      ),
                      shiny$column(
                        width = 7,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input",
                            shiny$numericInput(
                              ns("massub"),
                              "",
                              min = 1,
                              max = 2000000,
                              value = massub_def,
                              step = 1
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_massub_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    )
                  )
                )
              ),
              shiny$div(
                class = "card-custom",
                card(
                  card_header(
                    class = "bg-dark help-header",
                    tooltip(
                      "Retention time [min]",
                      "Scans within this window are summed for deconvolution. Leave a field blank to read from the first or to the last scan; both blank uses the whole acquisition.",
                      placement = "bottom"
                    ),
                    tooltip(
                      shiny$div(
                        class = "tooltip-bttn",
                        shiny$actionButton(
                          ns("retention_time_tooltip_bttn"),
                          label = NULL,
                          icon = shiny$icon("circle-question")
                        )
                      ),
                      "Help",
                      placement = "top"
                    )
                  ),
                  card_body(
                    shiny$fluidRow(
                      shiny$column(
                        width = 4,
                        shiny$h6("Start", style = "margin-top: 8px;")
                      ),
                      shiny$column(
                        width = 7,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input",
                            shiny$numericInput(
                              ns("time_start"),
                              "",
                              min = 0,
                              max = 100,
                              value = time_start_def,
                              step = 0.05
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_time_start_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    ),
                    shiny$fluidRow(
                      shiny$column(
                        width = 4,
                        shiny$h6("End", style = "margin-top: 8px;")
                      ),
                      shiny$column(
                        width = 7,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input",
                            shiny$numericInput(
                              ns("time_end"),
                              "",
                              min = 0,
                              max = 100,
                              value = time_end_def,
                              step = 0.05
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_time_end_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )
            ),
            shiny$column(
              width = 4,
              shiny$div(
                class = "card-custom",
                card(
                  style = "overflow: visible !important;",
                  card_header(
                    class = "bg-dark help-header",
                    tooltip(
                      "Peak parameters",
                      "How peaks are picked from the deconvoluted spectrum.",
                      placement = "bottom"
                    ),
                    tooltip(
                      shiny$div(
                        class = "tooltip-bttn",
                        shiny$actionButton(
                          ns("peak_parameter_tooltip_bttn"),
                          label = NULL,
                          icon = shiny$icon("circle-question")
                        )
                      ),
                      "Help",
                      placement = "top"
                    )
                  ),
                  card_body(
                    style = "overflow: visible !important;",
                    shiny$fluidRow(
                      shiny$column(
                        width = 6,
                        shiny$h6(
                          "Detection\n window [Da]",
                          style = "margin-top: 8px;"
                        )
                      ),
                      shiny$column(
                        width = 6,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input-adv",
                            disabled(
                              shiny$numericInput(
                                ns("peakwindow"),
                                "",
                                min = 1,
                                max = 500,
                                value = peakwindow_def,
                                step = 1
                              )
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_peakwindow_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    ),
                    shiny$fluidRow(
                      shiny$column(
                        width = 6,
                        tooltip(
                          shiny$h6(
                            "Peak\n normalization",
                            style = "margin-top: 8px;"
                          ),
                          shiny$HTML(
                            "How the reported peak intensities are scaled: kept as is, tallest peak = 100, or all peaks summing to 100. Binding ratios do not depend on it."
                          ),
                          placement = "left"
                        )
                      ),
                      shiny$column(
                        width = 6,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input-adv peaknorm-selector",
                            disabled(
                              shiny$selectInput(
                                ns("peaknorm"),
                                "",
                                choices = c(
                                  "No normalization" = 0,
                                  "Max Normalization" = 1,
                                  "Normalization to Sum" = 2
                                ),
                                selected = peaknorm_def
                              )
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_peaknorm_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    ),
                    shiny$fluidRow(
                      shiny$column(
                        width = 6,
                        shiny$h6(
                          "Threshold",
                          style = "font-size: 1vw; margin-top: 8px;"
                        )
                      ),
                      shiny$column(
                        width = 6,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input-adv",
                            disabled(
                              shiny$numericInput(
                                ns("peakthresh"),
                                "",
                                min = 0,
                                max = 1,
                                value = peakthresh_def,
                                step = 0.01
                              )
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_peakthresh_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    )
                  )
                )
              ),
              shiny$div(
                class = "card-custom",
                card(
                  card_header(
                    class = "bg-dark help-header",
                    tooltip(
                      "Sample Rate (Resolution)",
                      "Spacing of the mass axis of the deconvoluted spectrum.",
                      placement = "bottom"
                    ),
                    tooltip(
                      shiny$div(
                        class = "tooltip-bttn",
                        shiny$actionButton(
                          ns("sample_rate_tooltip_bttn"),
                          label = NULL,
                          icon = shiny$icon("circle-question")
                        )
                      ),
                      "Help",
                      placement = "top"
                    )
                  ),
                  card_body(
                    shiny$fluidRow(
                      shiny$column(
                        width = 6,
                        shiny$h6("Size [Da]", style = "margin-top: 8px;")
                      ),
                      shiny$column(
                        width = 6,
                        shiny$div(
                          class = "save-default-button",
                          shiny$div(
                            class = "deconv-param-input-adv mass-bin-input",
                            disabled(
                              shiny$numericInput(
                                ns("massbins"),
                                "",
                                min = 0.1,
                                max = 10,
                                value = massbins_def,
                                step = 0.1
                              )
                            )
                          ),
                          shiny::div(
                            style = "height: -webkit-fill-available;",
                            tooltip(
                              shiny$div(
                                class = "save-button",
                                shiny$actionButton(
                                  ns("save_massbins_btn"),
                                  NULL,
                                  icon = shiny$icon("floppy-disk"),
                                  class = "btn-default"
                                )
                              ),
                              "Save Setting",
                              placement = "top"
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )
            )
          )
        ),
        shiny$div(
          class = "analysis-init-wrapper",
          shiny$column(
            width = 12,
            shiny$fluidRow(
              shiny$column(
                width = 4,
                shiny$div(
                  class = "analysis-name-ui",
                  shiny$textInput(
                    ns("analysis_name"),
                    "Analysis Name",
                    placeholder = analysis_name_default,
                    value = analysis_name_default
                  )
                )
              ),
              shiny$column(
                width = 4,
                shiny$uiOutput(ns("analysis_name_feedback"))
              ),
              shiny$column(
                width = 4,
                shiny$uiOutput(ns("deconvolute_start_ui"))
              )
            )
          )
        )
      )
    )
  )
}

# Deconvolution result controls interface. `state` draws them as a run left
# them (a page reloaded after a dropped connection): `icon` the status icon
# shown ("processing", "processing_fin", "processing_error",
# "processing_stop"), `value` and `title` of the progress bar, `reset` for the
# Reset button in place of Abort, `forward` to enable Conversion. Without it,
# as a run starts.
deconvolution_status_controls <- function(ns, state = NULL) {
  # The status icons are hidden but the one the state shows
  status_icon <- function(id, tag) {
    if (identical(state$icon, id)) tag else shinyjs::hidden(tag)
  }
  shiny$fluidRow(
    shiny$column(
      width = 6,
      card(
        class = "deconvolution-running-control-card",
        shiny$fluidRow(
          shiny$column(
            width = 3,
            align = "center",
            status_icon(
              "processing",
              shiny$div(
                id = ns("processing"),
                shiny$HTML(
                  paste0(
                    '<i class="fa fa-spinner fa-spin fa-fw fa-2x" style="color: ',
                    '#7777f9;"></i>'
                  )
                )
              )
            ),
            status_icon(
              "processing_stop",
              shiny$div(
                id = ns("processing_stop"),
                shiny$HTML(
                  paste0(
                    '<i class="fa-solid fa-spinner fa-2x" style="color: ',
                    '#7777f9;"></i>'
                  )
                )
              )
            ),
            status_icon(
              "processing_error",
              shiny$div(
                id = ns("processing_error"),
                shiny$HTML(
                  paste0(
                    '<i class="fa-solid fa-circle-exclamation fa-2x" style="color: ',
                    '#D17050;"></i>'
                  )
                )
              )
            ),
            status_icon(
              "processing_fin",
              shiny$div(
                id = ns("processing_fin"),
                shiny$HTML(
                  paste0(
                    '<i class="fa-solid fa-circle-check fa-2x" style="color: ',
                    '#7777f9;"></i>'
                  )
                )
              )
            )
          ),
          shiny$column(
            width = 7,
            progressBar(
              id = ns("progressBar"),
              value = if (is.null(state$value)) 0 else state$value,
              title = if (is.null(state$title)) {
                "Initiating Deconvolution"
              } else {
                state$title
              },
              display_pct = TRUE
            )
          ),
          if (Sys.getenv("KIWIMS_DEV_MODE") == "TRUE") {
            shiny$column(
              width = 1,
              shiny$div(
                class = "decon-btn",
                shiny$actionButton(
                  ns("show_log"),
                  "",
                  icon = shiny$icon("code"),
                  width = "100%"
                )
              )
            )
          }
        )
      )
    ),
    shiny$column(
      width = 6,
      card(
        class = "deconvolution-running-control-card",
        shiny$column(
          width = 12,
          shiny$fluidRow(
            shiny$column(
              width = 4,
              if (isTRUE(state$reset)) {
                shiny$actionButton(
                  ns("deconvolute_end"),
                  "Reset",
                  icon = shiny$icon("repeat"),
                  width = "100%"
                )
              } else {
                shiny$actionButton(
                  ns("deconvolute_end"),
                  "Abort",
                  icon = shiny$icon("circle-stop"),
                  width = "100%"
                )
              }
            ),
            shiny$column(
              width = 4,
              bslib::tooltip(
                shiny::div(
                  class = "decon-btn",
                  (if (isTRUE(state$report)) identity else shinyjs::disabled)(
                    shiny::actionButton(
                      ns("deconvolution_report"),
                      "Report",
                      icon = shiny::icon("square-poll-vertical"),
                      width = "100%"
                    )
                  )
                ),
                # One text for both states: the tooltip is built once, while
                # the button is enabled when the run ends
                "Create a report of the finished run",
                placement = "top"
              )
            ),
            shiny$column(
              width = 4,
              shiny$div(
                class = "decon-btn",
                (if (isTRUE(state$forward)) identity else disabled)(
                  shiny$actionButton(
                    ns("forward_deconvolution"),
                    "Conversion",
                    icon = shiny$icon("forward-fast"),
                    width = "100%"
                  )
                )
              )
            )
          )
        )
      )
    )
  )
}


# Deconvolution running interface (no batch mode); `state` as for
# deconvolution_status_controls()
#' @export
deconvolution_results_ui <- function(ns, state = NULL) {
  # Deliberate delay to show spinner
  Sys.sleep(1)

  spectrum_card <- shiny::div(
    class = "deconvolution-spectrum-card card-custom",
    bslib::card(
      bslib::card_header(
        class = "bg-dark help-header d-flex justify-content-between",
        "Spectrum",
        shiny::div(
          class = "box-header-settings-help",
          shiny::uiOutput(ns("spectrum_report_toggle"), inline = TRUE),
          card_settings_popover(
            # Which settings apply depends on whether one sample or "Show All"
            # is selected; see the decon-show-all body class toggled in
            # deconvolution_main.R and the matching rules in main.scss.
            shiny::div(
              class = "decon-spectrum-settings",
              shiny::div(
                class = "spectrum-radio-button decon-settings-all",
                shinyWidgets::radioGroupButtons(
                  ns("spectrum_kind"),
                  choices = c("Cubic", "Planar")
                )
              ),
              shiny::div(
                class = "decon-settings-single",
                shiny::div(
                  class = "spectrum-radio-button",
                  shiny::radioButtons(
                    ns("toggle_result"),
                    label = NULL,
                    choiceNames = list("Deconvoluted", "Raw m/z"),
                    choiceValues = list(FALSE, TRUE)
                  )
                ),
                shinyWidgets::materialSwitch(
                  ns("spectrum_annotation"),
                  label = "Annotate Mass",
                  value = TRUE,
                  right = TRUE
                ),
                shinyWidgets::materialSwitch(
                  ns("spectrum_symbols"),
                  label = "Show Symbols",
                  value = TRUE,
                  right = TRUE
                )
              ),
              # Off to begin with: the peaks of a whole run cover its spectra
              shiny::div(
                class = "decon-settings-all",
                shinyWidgets::materialSwitch(
                  ns("spectrum_symbols_all"),
                  label = "Show Symbols",
                  value = FALSE,
                  right = TRUE
                )
              ),
              # No effect on the raw m/z view
              shinyWidgets::materialSwitch(
                ns("spectrum_fit"),
                label = "Fit Mass Range",
                value = TRUE,
                right = TRUE
              ),
              # The sample's metrics, or their mean and SD for "Show All"
              shinyWidgets::materialSwitch(
                ns("spectrum_metrics"),
                label = "Show Metrics",
                value = TRUE,
                right = TRUE
              ),
              # The run's deconvolution settings, the same for every spectrum
              shinyWidgets::materialSwitch(
                ns("spectrum_params"),
                label = "Show Parameters",
                value = TRUE,
                right = TRUE
              ),
              style = "padding-right: 20px;"
            )
          ),
          plot_dl_popover(ns, "decon_spectrum"),
          tooltip(
            shiny::div(
              class = "tooltip-bttn",
              shiny::actionButton(
                ns("mass_spectra_tooltip_bttn"),
                label = NULL,
                icon = shiny::icon("circle-question")
              )
            ),
            "Help",
            placement = "top"
          )
        )
      ),
      shiny$div(
        id = ns("spectrum_plot"),
        class = "spectrum-plot",
        # Holds either the plot or the failure message, never both -- see
        # output$spectrum_container in deconvolution_main.R for why.
        shiny$uiOutput(ns("spectrum_container"), style = "height: 100%;"),
        # Shown while a spectrum is drawn, see spectrum_busy() in
        # deconvolution_main.R. Outside spectrum_container, so a re-render of
        # that does not take the spinner with it.
        shiny$div(class = "spectrum-busy", spin_wave())
      ),
      full_screen = TRUE
    )
  )

  heatmap_card <- shiny::div(
    class = "deconvolution-heatmap-card card-custom",
    bslib::card(
      bslib::card_header(
        class = "bg-dark help-header d-flex justify-content-between",
        "Sample Distribution",
        shiny::div(
          class = "box-header-settings-help",
          report_toggle(ns, "plate"),
          tooltip(
            shiny::div(
              class = "tooltip-bttn",
              shiny::actionButton(
                ns("well_plate_tooltip_bttn"),
                label = NULL,
                icon = shiny::icon("circle-question")
              )
            ),
            "Help",
            placement = "top"
          )
        )
      ),
      shiny$div(
        class = "heatmap-plot",
        withWaiter(plotlyOutput(ns("heatmap"), height = "100%"))
      ),
      full_screen = TRUE
    )
  )

  card(
    class = "deconvolution-parent-card",
    shiny$div(
      class = "deconvolution-running-interface",
      deconvolution_status_controls(ns, state),
      card(
        class = "deconvolution-running-result-card",
        shiny$div(
          class = "deconvolution-result-content",
          shiny$div(
            class = "deconvolution-result-controls",
            shiny::div(
              shiny$uiOutput(ns("running_dest_ui")),
              shiny::div(
                class = "deconvolution-sample-picker",
                shiny$uiOutput(ns("result_picker_ui"))
              )
            ),
            heatmap_card
          ),
          spectrum_card
        )
      )
    )
  )
}
