# app/view/upload_spectra.R

box::use(
  bslib[card, card_body, card_header, sidebar, tooltip],
  shiny[actionButton, fileInput, NS, textInput, moduleServer, reactive],
)

box::use(
  app /
    logic /
    conversion_functions[
      add_hits,
      summarize_hits,
      complex_kinetics,
      select_complex_kinetics,
      add_proteoform_fit,
      run_complexes,
      declaration_ambiguities,
      log_mass_ambiguities,
      hit_preference_rule,
      hit_preference_choices,
      shift_multiples,
      shift_multiples_message,
    ],
  app / logic / conversion_constants[hit_preference_rules],
  app / logic / help_modal[bind_help],
  app / logic / help_pages[conversion_sidebar_help],
  app /
    logic /
    helper_functions[
      config_badge,
      config_icon,
    ],
  app /
    logic /
    logging[
      write_log,
      get_session_id,
    ],
  app /
    logic /
    user_settings[
      active_settings_profile_changed,
      read_user_settings,
      update_user_setting
    ],
  app / logic / session_restore[when_bound],
)

#' @export
ui <- function(id) {
  ns <- NS(id)

  bslib::sidebar(
    class = "conversion-sidebar",
    width = "18%",
    shinyjs::useShinyjs(),
    shiny::uiOutput(ns("conversion_sidebar_ui"))
  )
}

#' @export
server <- function(
  id,
  conversion_main_vars,
  deconvolution_main_vars,
  config_file,
  config_filename = shiny::reactive(NULL),
  restore = NULL
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Declare reactive vars ----
    # A page reloaded after a dropped connection starts from the state its
    # last session parked (`restore`, see park() below and session_restore.R)
    result_list <- shiny::reactiveVal(restore$result_list)
    complexes <- shiny::reactiveVal(restore$complexes)
    complex_default <- shiny::reactiveVal(restore$complex)
    analysis_status <- shiny::reactiveVal(
      if (is.null(restore$analysis_status)) "pending" else restore$analysis_status
    )
    kinact_ki_available <- shiny::reactiveVal(isTRUE(
      restore$kinact_ki_available
    ))
    console_log_snapshot <- shiny::reactiveVal(restore$console_log_snapshot)
    analysis_running <- shiny::reactiveVal(FALSE)
    select_once <- restore$analysis_select

    shiny::observeEvent(input$console_log_snapshot, {
      console_log_snapshot(input$console_log_snapshot)
    })

    # Render sidebar UI ----
    output$conversion_sidebar_ui <- shiny::renderUI({
      shiny::div(
        class = "conversion-sidebar-ui",
        shiny::uiOutput(ns("conversion_analysis_controls_ui")),
        shiny::uiOutput(ns("conversion_result_controls_ui"))
      )
    })

    ## Analysis controls UI ----
    opened_revision <- shiny::isolate(active_settings_profile_changed())
    output$conversion_analysis_controls_ui <- shiny::renderUI({
      # Rebuilt on a profile switch, so the next analysis uses its values
      switched <- active_settings_profile_changed() != opened_revision
      saved <- read_user_settings()
      # The settings of a restored run over the saved defaults, until a profile
      # is picked
      if (switched) {
        restore <- NULL
      }
      pt_default <- restore$peak_tolerance %||% saved$peak_tolerance
      mm_default <- restore$max_multiples %||% saved$max_multiples
      hp_default <- hit_preference_rule(
        restore$hit_preference %||% saved$hit_preference
      )

      shiny::div(
        class = "sidebar-section",
        shiny::div(
          class = "sidebar-title custom-sidebar-title",
          "Binding Analysis"
        ),
        shiny::numericInput(
          ns("peak_tolerance"),
          shiny::div(
            class = "label-tooltip",
            shiny::tags$label("Peak Tolerance [Da]"),
            shiny::div(
              class = "label-save-button",
              tooltip(
                shiny::div(
                  class = "save-button",
                  shiny::actionButton(
                    ns("save_peak_tol_btn"),
                    label = NULL,
                    icon = shiny::icon("floppy-disk"),
                    class = "btn-default"
                  )
                ),
                "Save Setting",
                placement = "top"
              ),
              tooltip(
                shiny::div(
                  class = "tooltip-bttn",
                  shiny::actionButton(
                    ns("peak_tol_tooltip_bttn"),
                    label = NULL,
                    icon = shiny::icon("circle-question")
                  )
                ),
                "Help",
                placement = "top"
              )
            )
          ),
          value = pt_default,
          min = 0,
          max = 20,
          step = 0.1,
          width = "100%"
        ),
        shiny::numericInput(
          ns("max_multiples"),
          shiny::div(
            class = "label-tooltip",
            shiny::tags$label("Max. Stoichiometry"),

            shiny::div(
              class = "label-save-button",
              tooltip(
                shiny::div(
                  class = "save-button",
                  shiny::actionButton(
                    ns("save_max_mult_btn"),
                    label = NULL,
                    icon = shiny::icon("floppy-disk"),
                    class = "btn-default"
                  )
                ),
                "Save Setting",
                placement = "top"
              ),
              tooltip(
                shiny::div(
                  class = "tooltip-bttn",
                  shiny::actionButton(
                    ns("max_mult_tooltip_bttn"),
                    label = NULL,
                    icon = shiny::icon("circle-question")
                  )
                ),
                "Help",
                placement = "top"
              )
            )
          ),
          value = mm_default,
          min = 1,
          max = 20,
          step = 1,
          width = "100%"
        ),
        # Same bootstrap-select picker as the unit selectors of the Samples
        # table (conc_unit_input_ui())
        shinyWidgets::pickerInput(
          inputId = ns("hit_preference"),
          label = shiny::div(
            class = "label-tooltip",
            shiny::tags$label("Preferred Assignment"),

            shiny::div(
              class = "label-save-button",
              tooltip(
                shiny::div(
                  class = "save-button",
                  shiny::actionButton(
                    ns("save_hit_pref_btn"),
                    label = NULL,
                    icon = shiny::icon("floppy-disk"),
                    class = "btn-default"
                  )
                ),
                "Save Setting",
                placement = "top"
              ),
              tooltip(
                shiny::div(
                  class = "tooltip-bttn",
                  shiny::actionButton(
                    ns("hit_pref_tooltip_bttn"),
                    label = NULL,
                    icon = shiny::icon("circle-question")
                  )
                ),
                "Help",
                placement = "top"
              )
            )
          ),
          choices = hit_preference_choices(),
          selected = hp_default,
          width = "100%",
          options = shinyWidgets::pickerOptions(size = 10)
        ),
        shiny::checkboxInput(
          ns("run_kinact_ki"),
          tooltip(
            shiny::span(
              class = "settings-label-tooltip",
              "Run Kinetics Analysis"
            ),
            paste(
              "Fits binding over time and kinact/KI. Every sample then needs",
              "a concentration and an incubation time: at least three non-zero",
              "concentrations, each with three samples at two or more time",
              "points."
            ),
            placement = "top"
          ),
          value = isTRUE(restore$run_kinact_ki)
        ),
        shiny::uiOutput(ns("run_button_wrapper"))
      )
    })

    ## Result controls UI ----
    # Switches between Experiment Configuration (analysis pending) and
    # Results Menu (analysis done) based on analysis_status().
    output$conversion_result_controls_ui <- shiny::renderUI({
      if (analysis_status() == "pending") {
        shiny::div(
          class = "sidebar-section",
          shiny::div(
            class = "sidebar-title custom-sidebar-title",
            "Experiment Configuration"
          ),
          shiny::uiOutput(ns("conversion_config_status_ui"))
        )
      } else {
        shiny::div(
          class = "sidebar-section",
          shiny::div(
            class = "sidebar-title custom-sidebar-title",
            "Results Menu"
          ),
          shiny::div(
            class = "result-interface-selector-ui",
            shiny::uiOutput(ns("analysis_select_ui")),
            shiny::div(
              class = "complex-picker-ui",
              shiny::div(id = "complex-picker-connector"),
              shiny::div(
                # class = "complex-picker custom-disable",
                class = "complex-picker",
                shinyWidgets::pickerInput(
                  ns("complex"),
                  NULL,
                  choices = complexes(),
                  selected = complex_default()
                )
              )
            )
          ),
          bslib::tooltip(
            shiny::div(
              class = "report-sidebar-btn",
              shiny::actionButton(
                ns("report_conversion_results"),
                "Report",
                icon = shiny::icon("square-poll-vertical"),
                width = "100%"
              )
            ),
            "Create a report of these results",
            placement = "top"
          )
        )
      }
    })

    ## Experiment Configuration status panel ----
    output$conversion_config_status_ui <- shiny::renderUI({
      active <- !is.null(config_file())
      badge <- if (active) {
        config_badge("ok", "Active", config_filename())
      } else {
        config_badge("err", "Not loaded")
      }
      shiny::div(
        class = "sidebar-config-status sidebar-config-status--conversion",
        shiny::tags$p(
          class = "sidebar-config-description",
          "Maps samples to experimental metadata to auto-fill the samples table."
        ),
        badge,
        shiny::actionButton(
          ns("open_config_btn"),
          "Configuration",
          icon = config_icon(),
          class = "btn btn-sm btn-default"
        ),
        bslib::tooltip(
          shiny::actionButton(
            ns("magic_fill_btn"),
            "Magic Fill",
            icon = shiny::icon("wand-magic-sparkles"),
            class = "btn btn-sm btn-default"
          ),
          paste(
            "Fills what is still empty: the protein and compound tables from",
            "the mass columns of the config, and the protein and compounds of",
            "a sample from names found in its sample name. Nothing already",
            "filled in is changed."
          ),
          placement = "top"
        )
      )
    })

    # Activate kinact_ki from config autofill signal ----
    shiny::observeEvent(
      conversion_main_vars$activate_kinact_ki(),
      {
        shiny::req(conversion_main_vars$activate_kinact_ki() > 0)
        shiny::updateCheckboxInput(session, "run_kinact_ki", value = TRUE)
      },
      ignoreInit = TRUE,
      label = "Activate kinact/KI from Config"
    )

    # Analysis launch UI ----
    ## Idle checkbox ----
    # Temporarily blocking UI and wait for conversion main module server answer to allow Start button to react
    shiny::observeEvent(
      input$run_kinact_ki,
      {
        # Block UI
        shinyjs::runjs(paste0(
          'document.getElementById("blocking-overlay").style.display ',
          '= "block";'
        ))

        # Unblock UI
        shinyjs::delay(
          500,
          shinyjs::runjs(paste0(
            'document.getElementById("blocking-overlay").style.display ',
            '= "none";'
          ))
        )
      },
      ignoreInit = TRUE,
      label = "Checkbox Idle"
    )

    ## Checkbox Toggle ----
    # shiny::observeEvent(
    #   conversion_main_vars$samples_confirmed(),
    #   {
    #     shinyjs::toggleState("run_kinact_ki")
    #     shinyjs::toggleClass(selector = ".checkbox", class = "checkbox-disable")
    #   },
    #   ignoreInit = TRUE,
    #   label = "Checkbox Toggle"
    # )

    ## Conditional tooltip for launch button ----
    # The overlay goes up in the browser at click time: the run is computed
    # in a single observer and Shiny only delivers its runjs() messages once
    # that observer returns, so a server-side block would arrive together
    # with the unblock. Without it the app looks idle for the whole run, and
    # a second click queued meanwhile is processed afterwards as "Reset".
    # The blur keeps Enter/Space from re-triggering the focused button.
    block_on_click <- paste0(
      "document.getElementById('blocking-overlay').style.display = 'block';",
      " this.blur();"
    )
    output$run_button_wrapper <- shiny::renderUI({
      if (isTRUE(conversion_main_vars$conversion_ready())) {
        return(
          shiny::div(
            class = "start-button",
            shiny::actionButton(
              ns("run_binding_analysis"),
              "Start",
              icon = shiny::icon("circle-play"),
              width = "100%",
              class = "btn-highlight",
              onclick = block_on_click
            )
          )
        )
      } else {
        return(
          bslib::tooltip(
            shiny::div(
              class = "start-button",
              shinyjs::disabled(
                shiny::actionButton(
                  ns("run_binding_analysis"),
                  "Start",
                  icon = shiny::icon("circle-play"),
                  width = "100%",
                  onclick = block_on_click
                )
              )
            ),
            "Confirm all tables first",
            placement = "bottom"
          )
        )
      }
    })

    # The picker is a bootstrap-select: besides the input, its visible button
    # is greyed out, as for the unit selectors of the Samples table
    toggle_hit_preference <- function(enabled) {
      selector <- paste0(
        ".shiny-input-container:has(#",
        ns("hit_preference"),
        ") .bootstrap-select"
      )
      if (enabled) {
        shinyjs::enable("hit_preference")
        shinyjs::removeClass(selector = selector, class = "custom-disable")
      } else {
        shinyjs::disable("hit_preference")
        shinyjs::addClass(selector = selector, class = "custom-disable")
      }
    }

    # A restored run locks its settings and turns Start into Reset, as the
    # run did; applied once the inputs are on the page
    if (identical(restore$analysis_status, "done")) {
      when_bound(input, "peak_tolerance", function() {
        shinyjs::disable("peak_tolerance")
        shinyjs::disable("max_multiples")
        shinyjs::disable("run_kinact_ki")
        shinyjs::addClass(selector = ".checkbox", class = "checkbox-disable")
      })
      when_bound(input, "hit_preference", function() {
        toggle_hit_preference(FALSE)
      })
      when_bound(input, "run_binding_analysis", function() {
        shiny::updateActionButton(
          session = session,
          "run_binding_analysis",
          label = "Reset",
          icon = shiny::icon("repeat")
        )
      })
    }

    # Update UI on reset results event ----
    shiny::observeEvent(
      deconvolution_main_vars$continue_conversion(),
      {
        shiny::updateActionButton(
          session = session,
          "run_binding_analysis",
          label = "Start",
          icon = shiny::icon("play")
        )
        # Enable kinact/KI analysis checkbox
        shinyjs::enable("run_kinact_ki")
        shinyjs::removeClass(
          selector = ".checkbox",
          class = "checkbox-disable"
        )
        shinyjs::enable("peak_tolerance")
        shinyjs::enable("max_multiples")
        toggle_hit_preference(TRUE)
        analysis_status("pending")

        # New deconvolution results invalidate any prior conversion run —
        # without this, result_list() stays populated with the previous
        # dataset's results and kinact_ki_available() stays TRUE, so the
        # Results Menu keeps offering (and rendering) stale interfaces,
        # including KI/kinact when the new dataset was never run with it.
        result_list(NULL)
        kinact_ki_available(FALSE)
      },
      ignoreInit = TRUE,
      label = "Results Resetter"
    )

    # Analysis run event ----

    ## Conditional processing ----
    shiny::observeEvent(
      input$run_binding_analysis,
      {
        # Release the overlay the button's onclick put up, on every way out
        # (refused run, no hits, results, reset, error)
        on.exit(shinyjs::runjs(
          'document.getElementById("blocking-overlay").style.display = "none";'
        ))

        if (analysis_status() == "pending") {
          # The peak tolerance and the maximum stoichiometry can have changed
          # since the sample table was checked, so the mass ambiguities are
          # checked again for the settings the run uses. Compounds of one
          # sample that cannot be told apart stop the run: their binding could
          # not be attributed.
          declared <- conversion_main_vars$input_list()
          ambiguities <- declaration_ambiguities(
            declared$Samples_Table,
            declared$Protein_Table,
            declared$Compound_Table,
            tolerance = input$peak_tolerance,
            max_multiples = input$max_multiples
          )
          if (any(ambiguities$kind == "compounds")) {
            write_log(
              "Conversion refused - compounds of one sample not distinguishable",
              level = "WARN"
            )
            shinyWidgets::show_toast(
              "Compounds not distinguishable",
              text = paste0(
                "Two compounds of one sample give the same peaks within ",
                "2 × peak tolerance. Lower the peak tolerance or the ",
                "maximum stoichiometry, or revise the sample declaration."
              ),
              type = "error",
              timer = 6000
            )
            return(invisible(NULL))
          }

          # Mass shifts that are multiples of each other, refused by the
          # Compounds table already; checked again for a table that reached
          # the run without passing it
          multiples <- shift_multiples(declared$Compound_Table)
          if (nrow(multiples)) {
            write_log(
              "Conversion refused - mass shifts that are multiples of each other",
              level = "WARN"
            )
            shinyWidgets::show_toast(
              "Mass shift multiples",
              text = paste(
                as.character(shift_multiples_message(multiples)),
                "Remove the multiple in the Compounds table."
              ),
              type = "error",
              timer = 6000
            )
            return(invisible(NULL))
          }

          # Rule for peaks one compound fits in more than one way
          preference <- hit_preference_rule(input$hit_preference)

          write_log("Conversion initiated")
          write_log(paste(
            "Conversion parameters:\n",
            paste(
              c(
                paste("kinact/KI =", isTRUE(input$run_kinact_ki)),
                paste("Peak Tolerance =", input$peak_tolerance, "Da"),
                paste("Max. Stoichiometry =", input$max_multiples),
                paste(
                  "Preferred Assignment =",
                  hit_preference_rules[[preference]]$label
                )
              ),
              collapse = "\n "
            )
          ))
          # Disable kinact/KI analysis checkbox
          shinyjs::disable("run_kinact_ki")
          shinyjs::addClass(selector = ".checkbox", class = "checkbox-disable")

          # Show spinner on conversion_ui while computation runs
          analysis_running(TRUE)

          # Preset logical flags
          kinact_ki_check <- FALSE
          no_hits_found <- FALSE

          # Clear any kinact/KI availability left over from a previous run —
          # it is only ever set back to TRUE below when this run both
          # requests and successfully computes it, so an unchecked run must
          # not inherit an earlier "available" state.
          kinact_ki_available(FALSE)

          # Accumulate messages for protocol log snapshot
          log_lines <- character(0)

          # Anything the run throws would otherwise escape the observer and
          # tear the session down, leaving the spinner turning on a dead page.
          run_error <- NULL

          # Add hits
          tryCatch(
            withCallingHandlers(
              expr = {
                # Ambiguities the run resolves by rule, stated up front
                log_mass_ambiguities(ambiguities, input$peak_tolerance)

                result_with_hits <- add_hits(
                  conversion_main_vars$input_list()$result,
                  sample_table = conversion_main_vars$input_list()$Samples_Table,
                  protein_table = conversion_main_vars$input_list()$Protein_Table,
                  compound_table = conversion_main_vars$input_list()$Compound_Table,
                  peak_tolerance = input$peak_tolerance,
                  max_multiples = input$max_multiples,
                  session = session,
                  ns = ns,
                  kinact_ki = isTRUE(input$run_kinact_ki),
                  config = config_file(),
                  preference = preference
                )
                # The Sample View has a column for every stoichiometry searched
                result_with_hits$max_multiples <- input$max_multiples

                # What the run was started with. The inputs can be changed
                # afterwards (a settings profile re-renders them), so the report
                # and every later reader take the settings from here.
                result_with_hits$settings <- list(
                  peak_tolerance = input$peak_tolerance,
                  max_multiples = input$max_multiples,
                  hit_preference = preference,
                  kinact_ki = isTRUE(input$run_kinact_ki),
                  config_filename = config_filename(),
                  run_time = Sys.time()
                )

                result_with_hits$hits_summary <- summarize_hits(
                  result_with_hits,
                  sample_table = conversion_main_vars$input_list()$Samples_Table
                )

                if (sum(!is.na(result_with_hits$hits_summary$Compound)) == 0) {
                  no_hits_found <- TRUE
                  message(
                    "No hits detected — result interface will not be loaded.\n"
                  )
                }

                # If kinact/KI analysis is set to be performed
                if (!no_hits_found && input$run_kinact_ki) {
                  message(paste("COMPUTING BINDING KINETICS\n  │"))

                  # Get concentration and time units
                  conc_time <- names(
                    result_with_hits$hits_summary
                  )[unlist(sapply(
                    c("Concentration", "Time"),
                    grep,
                    names(result_with_hits$hits_summary)
                  ))]
                  units <- gsub("Concentration |Time |\\[|\\]", "", conc_time)
                  names(units) <- c("Concentration", "Time")

                  # k_obs and kinact/KI per protein-compound complex, each
                  # logged with the concentrations and time points of its own
                  # samples; the complex picker of the Results Menu chooses the
                  # one shown
                  result_with_hits$kinetics <- complex_kinetics(
                    result_with_hits$hits_summary,
                    sample_table = conversion_main_vars$input_list()$Samples_Table,
                    conc_time = conc_time,
                    units = units
                  )

                  # Every concentration of a complex skipped or failed to
                  # converge leaves it without k_obs; the reason was logged above
                  kinact_ki_check <- any(vapply(
                    result_with_hits$kinetics,
                    function(k) !is.null(k$binding_kobs_result),
                    logical(1)
                  ))
                  kinact_ki_available(kinact_ki_check)
                  result_with_hits <- add_proteoform_fit(
                    select_complex_kinetics(result_with_hits),
                    conc_time = conc_time,
                    units = units
                  )
                }

                # Distinct protein - compound combinations/complexes, the
                # declared ones without hits included (their kinetics show why
                # they have no fit). Worked out here, so that all of the run
                # that can fail does so before any of its result is shown.
                if (!no_hits_found) {
                  complex_df <- run_complexes(
                    result_with_hits$hits_summary,
                    sample_table = conversion_main_vars$input_list()$Samples_Table
                  )
                }
              },
              message = function(m) {
                clean_msg <- gsub("\n", "<br>", m$message)
                log_lines <<- c(log_lines, clean_msg)
                invokeRestart("muffleMessage")
              }
            ),
            error = function(e) run_error <<- e
          )

          if (!is.null(run_error)) {
            # req() and validate() stop the run without a message to show
            silent <- inherits(run_error, "shiny.silent.error")
            run_error <- conditionMessage(run_error)
            # Failed run: back to where Start was pressed, with the protocol
            # log of what did run kept for download
            if (!silent) {
              write_log(paste("Conversion failed -", run_error), level = "ERROR")
            }
            console_log_snapshot(paste(log_lines, collapse = ""))
            # A half-computed kinetics is no result to offer
            kinact_ki_available(FALSE)

            shinyjs::enable("run_kinact_ki")
            shinyjs::removeClass(
              selector = ".checkbox",
              class = "checkbox-disable"
            )
            shinyjs::enable("peak_tolerance")
            shinyjs::enable("max_multiples")
            toggle_hit_preference(TRUE)
            shiny::updateActionButton(
              session = session,
              "run_binding_analysis",
              label = "Start",
              icon = shiny::icon("play"),
              disabled = FALSE
            )
            analysis_running(FALSE)
            if (!silent) {
              shinyWidgets::show_toast(
                title = "Conversion failed",
                text = run_error,
                type = "error",
                timer = 8000,
                timerProgressBar = TRUE
              )
            }
            return(invisible(NULL))
          }

          if (no_hits_found) {
            # No hits — log, re-enable inputs, stay in declaration
            write_log("Conversion finalized — no hits detected")

            shinyjs::enable("run_kinact_ki")
            shinyjs::removeClass(
              selector = ".checkbox",
              class = "checkbox-disable"
            )
            shinyjs::enable("peak_tolerance")
            shinyjs::enable("max_multiples")
            toggle_hit_preference(TRUE)
            shiny::updateActionButton(
              session = session,
              "run_binding_analysis",
              label = "Start",
              icon = shiny::icon("play"),
              disabled = FALSE
            )
            analysis_running(FALSE)
            shinyWidgets::show_toast(
              title = "No hits detected",
              text = "Please review your parameters.",
              type = "warning",
              timer = 5000,
              timerProgressBar = TRUE
            )
          } else {
            # Assign result list and hits table to reactive vars
            write_log(paste(
              "Conversion finalized —",
              sum(!is.na(result_with_hits$hits_summary$Compound)),
              "hit(s)"
            ))
            # The Results Menu is rendered anew and opens on Summary. Until it
            # reports that, the server would still hold the interface open at
            # the last reset, and build that one first.
            session$manageInputs(
              stats::setNames(list("1"), ns("analysis_select")),
              now = TRUE
            )
            result_list(result_with_hits)

            # Choices of the complex picker: the value names the complex, the
            # label is the compound under its protein's heading
            choice_values <- stats::setNames(
              complex_df$key,
              complex_df$compound
            )

            complexes <- split(choice_values, complex_df$protein)

            complexes(complexes)
            complex_default(result_with_hits$kinetics_complex$key)

            # Update sidebar control inputs
            shiny::updateActionButton(
              session = session,
              "run_binding_analysis",
              label = "Reset",
              icon = shiny::icon("repeat")
            )
            shinyjs::disable("peak_tolerance")
            shinyjs::disable("max_multiples")
            toggle_hit_preference(FALSE)

            console_log_snapshot(paste(log_lines, collapse = ""))
            analysis_running(FALSE)
            analysis_status("done")
          }
        } else {
          write_log("Conversion reset")
          result_list(NULL)
          console_log_snapshot(NULL)
          kinact_ki_available(FALSE)
          analysis_status("pending")

          # Enable kinact/KI analysis checkbox
          shinyjs::enable("run_kinact_ki")
          shinyjs::removeClass(
            selector = ".checkbox",
            class = "checkbox-disable"
          )

          # Disable result interface radio buttons
          shinyjs::addClass(
            selector = paste(
              "#app-conversion_sidebar-analysis_select .radio:nth-child(1),",
              "#app-conversion_sidebar-analysis_select .radio:nth-child(2),",
              "#app-conversion_sidebar-analysis_select .radio:nth-child(3)"
            ),
            class = "custom-disable"
          )
          if (input$run_kinact_ki) {
            shinyjs::addClass(
              selector = "#app-conversion_sidebar-analysis_select .radio:nth-child(4)",
              class = "custom-disable"
            )
          }

          # Disable complex picker
          shinyjs::addClass(
            selector = ".complex-picker .form-group .bootstrap-select",
            class = "custom-disable"
          )
          shinyjs::removeClass(
            id = "complex-picker-connector",
            class = "complex-picker-connector-color",
            asis = TRUE
          )

          # Reenable conversion parameter inputs
          shinyjs::enable("peak_tolerance")
          shinyjs::enable("max_multiples")
          toggle_hit_preference(TRUE)

          shiny::updateActionButton(
            session = session,
            "run_binding_analysis",
            label = "Start",
            icon = shiny::icon("play"),
            disabled = FALSE
          )
        }
      },
      ignoreInit = TRUE,
      label = "Conversion Processing"
    )

    ## Render analysis select input element ----
    output$analysis_select_ui <- shiny::renderUI({
      ki <- kinact_ki_available()
      shiny::tagList(
        shiny::radioButtons(
          inputId = ns("analysis_select"),
          label = NULL,
          choiceNames = list(
            "Summary",
            "Hits Table",
            "Relative Binding",
            "Kinetic Analysis"
          ),
          choiceValues = list(1, 4, 2, 3),
          # The interface open before the connection dropped, at the first
          # rendering only
          selected = {
            selected <- select_once
            select_once <<- NULL
            selected
          }
        ),
        if (!ki) {
          shiny::tags$script(shiny::HTML(paste0(
            "(function() {",
            "  $('#",
            ns("analysis_select"),
            " .radio:nth-child(4)')",
            "    .addClass('custom-disable');",
            "})()"
          )))
        }
      )
    })

    # Analysis select UI conditional rendering ----
    ## Toggle classes ----
    shiny::observe(
      {
        shiny::req(input$analysis_select)

        # Block UI
        # shinyjs::runjs(paste0(
        #   'document.getElementById("blocking-overlay").style.display ',
        #   '= "block";'
        # ))

        if (input$analysis_select %in% c(1, 2, 4)) {
          shinyjs::addClass(
            selector = ".complex-picker .form-group .bootstrap-select",
            class = "custom-disable"
          )
          shinyjs::removeClass(
            id = "complex-picker-connector",
            class = "complex-picker-connector-color",
            asis = TRUE
          )
        } else {
          shinyjs::removeClass(
            selector = ".complex-picker .form-group .bootstrap-select",
            class = "custom-disable"
          )
          shinyjs::addClass(
            id = "complex-picker-connector",
            class = "complex-picker-connector-color",
            asis = TRUE
          )
        }
      },
      label = "Toggle Converion Sidebar Inputs"
    )

    shiny::observeEvent(input$run_binding_analysis, {
      shinyjs::addClass(
        selector = ".complex-picker .form-group .bootstrap-select",
        class = "custom-disable"
      )
      shinyjs::removeClass(
        id = "complex-picker-connector",
        class = "complex-picker-connector-color",
        asis = TRUE
      )
    })

    # Save default value buttons ----
    shiny::observeEvent(input$save_peak_tol_btn, {
      val <- input$peak_tolerance
      if (!is.null(val) && !is.na(val)) {
        update_user_setting("peak_tolerance", val)
        shinyWidgets::show_toast(
          paste0("Peak Tolerance default set to ", val, " Da"),
          text = NULL,
          type = "success",
          timer = 3000,
          timerProgressBar = TRUE
        )
      }
    })

    shiny::observeEvent(input$save_max_mult_btn, {
      val <- input$max_multiples
      if (!is.null(val) && !is.na(val)) {
        update_user_setting("max_multiples", val)
        shinyWidgets::show_toast(
          paste0("Max. Stoichiometry default set to ", val),
          text = NULL,
          type = "success",
          timer = 3000,
          timerProgressBar = TRUE
        )
      }
    })

    shiny::observeEvent(input$save_hit_pref_btn, {
      val <- input$hit_preference
      if (!is.null(val) && val %in% names(hit_preference_rules)) {
        update_user_setting("hit_preference", val)
        shinyWidgets::show_toast(
          paste0(
            "Preferred Assignment default set to ",
            hit_preference_rules[[val]]$label
          ),
          text = NULL,
          type = "success",
          timer = 3000,
          timerProgressBar = TRUE
        )
      }
    })

    # Help modals ----
    bind_help(input, conversion_sidebar_help)

    # Eagerly render all sidebar outputs that are visible on first tab visit so
    # they are computed in the first reactive flush alongside waiter_hide().
    shiny::outputOptions(
      output,
      "conversion_sidebar_ui",
      suspendWhenHidden = FALSE
    )
    shiny::outputOptions(
      output,
      "conversion_analysis_controls_ui",
      suspendWhenHidden = FALSE
    )
    shiny::outputOptions(
      output,
      "conversion_result_controls_ui",
      suspendWhenHidden = FALSE
    )
    shiny::outputOptions(
      output,
      "conversion_config_status_ui",
      suspendWhenHidden = FALSE
    )
    shiny::outputOptions(
      output,
      "run_button_wrapper",
      suspendWhenHidden = FALSE
    )
    shiny::outputOptions(
      output,
      "analysis_select_ui",
      suspendWhenHidden = FALSE
    )

    # State of the module for a page reloaded after a dropped connection
    # (session_restore.R): the run, its results and settings, and the result
    # interface shown
    park <- function() {
      shiny::isolate(list(
        result_list = result_list(),
        complexes = complexes(),
        complex = input$complex %||% complex_default(),
        analysis_status = analysis_status(),
        kinact_ki_available = kinact_ki_available(),
        console_log_snapshot = console_log_snapshot(),
        peak_tolerance = input$peak_tolerance,
        max_multiples = input$max_multiples,
        hit_preference = input$hit_preference,
        run_kinact_ki = input$run_kinact_ki,
        analysis_select = input$analysis_select
      ))
    }

    # Server return values ----
    return(
      shiny::reactiveValues(
        park = park,
        result_list = shiny::reactive(result_list()),
        complex = shiny::reactive(input$complex),
        run_analysis = shiny::reactive(input$run_binding_analysis),
        peak_tolerance = shiny::reactive(input$peak_tolerance),
        max_multiples = shiny::reactive(input$max_multiples),
        hit_preference = shiny::reactive(input$hit_preference),
        run_kinact_ki = shiny::reactive(input$run_kinact_ki),
        analysis_select = shiny::reactive(input$analysis_select),
        open_config_clicked = shiny::reactive(input$open_config_btn),
        magic_fill_clicked = shiny::reactive(input$magic_fill_btn),
        console_log_snapshot = shiny::reactive(console_log_snapshot()),
        report_clicked = shiny::reactive(input$report_conversion_results),
        analysis_running = shiny::reactive(analysis_running())
      )
    )
  })
}
