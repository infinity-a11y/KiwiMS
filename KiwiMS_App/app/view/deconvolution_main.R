# app/view/deconvolution_main.R

box::use(
  bslib[as_fill_carrier, tooltip, update_switch],
  DBI[dbConnect, dbDisconnect, dbExistsTable, dbGetQuery],
  DT[renderDT],
  RSQLite[SQLite, SQLITE_RO],
  plotly[
    event_data,
    event_register,
    plotlyOutput,
    plotlyProxy,
    plotlyProxyInvoke,
    renderPlotly
  ],
  processx[process],
  shiny,
  shinyjs[delay, disable, disabled, enable, hide, runjs, show],
  shinyWidgets[
    pickerInput,
    pickerOptions,
    updatePickerInput,
    updateProgressBar,
    updateRadioGroupButtons
  ],
  clipr[write_clip],
  utils[tail],
  waiter[spin_wave, waiter_hide, waiter_show, withWaiter],
)

box::use(
  app /
    logic /
    deconvolution_functions[
      decon_param_rows,
      format_metric,
      plate_heatmap,
      plate_highlight,
      plate_layout,
      plate_sample_at,
      read_decon_metrics,
      read_decon_peak_counts,
      relayout_spectrum_marks,
      spectrum_plot,
      summarise_decon_metrics,
      uniscore_bar,
      analysis_name_problem,
      decon_clear_previous,
      decon_exit_failed,
      decon_failed_samples,
      decon_is_complete,
      decon_log_reader,
      decon_poll_status,
      decon_failure_detail,
      decon_planned_samples,
      decon_sample_cap_message,
      decon_samples_with_state,
      process_plot_data_db,
      cleanup_wal
    ],
  app /
    logic /
    helper_functions[config_mass_range, get_kiwims_version],
  app / logic / help_modal[bind_help],
  app / logic / folder_picker[open_folder],
  app / logic / ms_readers[converter_missing],
  app / logic / raw_converter[find_msconvert],
  app / logic / help_pages[deconvolution_help],
  app / logic / plot_download[setup_plot_dl, setup_table_dl],
  app / logic / report[report_server, report_toggle],
  app /
    logic /
    report_deconvolution[
      decon_raw_samples,
      decon_report,
      decon_report_elements
    ],
  app /
    logic /
    logging[
      write_log,
      get_log,
      get_session_dir,
      get_session_id,
      get_session_prefix,
      log_tail
    ],
  app /
    logic /
    user_settings[
      active_settings_profile_changed,
      update_user_setting,
      read_user_settings,
      read_unidec_conf,
      store_unidec_conf,
      stored_unidec_conf,
      unidec_conf_changed
    ],
  app /
    logic /
    unidec_params[
      changed_values,
      conf_values,
      run_conf,
      unidec_axis,
      unidec_defaults,
      unidec_params,
      unidec_problem,
      unidec_values
    ],
  app / logic / conversion_spectra[multiple_spectra],
  app / logic / palette[sample_colors],
  app /
    logic /
    deconvolution_ui[
      deconvolution_results_ui,
      deconvolution_init_ui,
      deconv_param_defaults,
      deconv_param_settings,
      value_table
    ],
  app /
    logic /
    ms_formats[
      is_ms_input,
      list_ms_inputs,
      ms_result_dirname,
      ms_sample_base,
      ms_sample_in,
      ms_duplicate_samples,
      describe_duplicate_samples
    ],
  app /
    logic /
    ui_components[
      asset_url,
      key,
      save_button,
      shortcut,
      status_line,
      with_spinner
    ]
)

#' @export
ui <- function(id) {
  ns <- shiny$NS(id)

  shiny$tagList(
    shiny$tags$head(
      shiny$tags$script(src = asset_url("static/js/deconvolution.js"))
    ),
    as_fill_carrier(shiny$div(
      id = ns("deconvolution_ui_container"),
      class = "conversion-main-spinner deconv-pre-init",
      as_fill_carrier(with_spinner(
        shiny$uiOutput(ns("deconvolution_ui"), fill = TRUE)
      ))
    ))
  )
}

# Deconvolution processes of this R process, by PID - list(proc, db) - which
# no longer end with the session that started them (see onSessionEnded in
# server()), but with KiwiMS
active_runs <- new.env()

register_active_run <- function(proc, db) {
  for (key in ls(active_runs)) {
    if (!active_runs[[key]]$proc$is_alive()) {
      rm(list = key, envir = active_runs)
    }
  }
  active_runs[[as.character(proc$get_pid())]] <- list(proc = proc, db = db)
}

# Ends the deconvolutions still running, as KiwiMS stops
#' @export
stop_active_runs <- function() {
  for (key in ls(active_runs)) {
    run <- active_runs[[key]]
    if (run$proc$is_alive()) {
      write_log("Deconvolution cancelled as KiwiMS closes")
      run$proc$kill_tree()
      Sys.sleep(0.75) # let the OS release file handles before connecting
    }
    cleanup_wal(run$db)
    rm(list = key, envir = active_runs)
  }
  invisible(NULL)
}

#' @export
server <- function(
  id,
  deconvolution_sidebar_vars,
  conversion_main_vars,
  reset_button,
  config_file,
  restore = NULL
) {
  shiny$moduleServer(id, function(input, output, session) {
    Sys.setenv(CONDA_DLL_SEARCH_MODIFICATION_ENABLE = "1")

    ns <- session$ns

    # Define log location
    log_path <- get_log()

    # Folder of this session's run configuration (config.rds and the base
    # UniDec configuration), created when a run starts. tempdir() itself is
    # shared by every tab of KiwiMS, so two tabs would overwrite each other's.
    temp <- file.path(tempdir(), paste0("session_", session$token))

    # deconv-pre-init is removed from inside renderUI so the JS fires in the
    # same WebSocket message as the rendered HTML — by the time the class is
    # removed the output is already in the DOM and no spinner flash occurs.

    ### Reactive variables declaration ----
    reactVars <- shiny$reactiveValues(
      is_running = FALSE,
      completed_files = 0,
      expected_files = 0,
      current_total_files = 0,
      initial_file_count = 0,
      last_check = 0,
      results_last_check = 0,
      count = 0,
      # Sample Distribution: tile layout of the run (plate_layout()) and the detected
      # peak count of every sample done so far
      plate = NULL,
      peak_counts = data.frame(sample = character(0), n_peaks = integer(0)),
      # Drawings of the plate; a page reloaded after a run starts from here too
      heatmap_ready = 0L,
      # Samples drawn by "Show All" once the run is finished
      show_all_samples = character(0),
      # Progress bar title and status icon of a finished run, held back until
      # its "Show All" spectra are on screen (see input$spectrum_drawn)
      pending_finish = NULL,
      failed_samples = character(0),
      logs = "",
      continue_conversion = NULL,
      stale_unidec_output = character(0),
      overwrite = character(0),
      duplicated = "Skip Samples"
    )

    # Observers created anew on every deconvolution start, one slot per role.
    # Re-creating a role destroys its predecessor so repeated runs in a session
    # do not stack copies that handle the same events several times.
    run_observers <- new.env(parent = emptyenv())
    set_run_observer <- function(name, observer) {
      if (!is.null(run_observers[[name]])) {
        run_observers[[name]]$destroy()
      }
      run_observers[[name]] <- observer
      invisible(observer)
    }

    result_files_sel <- shiny$reactiveVal(NULL)
    target_selector_sel <- shiny$reactiveVal()

    # Picker value of the "Show All" entry; no sample name looks like this
    show_all_value <- "__show_all__"
    is_show_all <- function(sel = result_files_sel()) {
      identical(sel, show_all_value)
    }

    shiny$observe({
      if (!is.null(input$result_picker)) {
        result_files_sel(input$result_picker)
      }
      if (!is.null(input$target_selector)) {
        target_selector_sel(input$target_selector)
      }
    })

    # The sample inputs (vendor files or folders, mzML, mzXML)
    # the current run targets.
    #
    # With a config attached the targets come from its Sample column and the
    # target selector is never filled in — so anything that reads
    # target_selector_sel() to find the run's samples comes up empty in config
    # mode, however many samples the engine actually finished.
    run_target_files <- function() {
      dir_path <- deconvolution_sidebar_vars$dir()

      if (!length(dir_path) || !nzchar(dir_path)) {
        return(character(0))
      }

      if (is_ms_input(dir_path)) {
        return(dir_path)
      }

      if (!dir.exists(dir_path)) {
        return(character(0))
      }

      if (
        isTRUE(deconvolution_sidebar_vars$use_config()) &&
          length(config_file()) &&
          "Sample" %in% names(config_file())
      ) {
        # Matched on sample name, so a config listing "A1" finds A1.raw (or
        # A1.mzML); return the inputs themselves, in config order.
        inputs <- list_ms_inputs(dir_path)
        hit <- match(
          ms_sample_base(config_file()[["Sample"]]),
          ms_sample_base(inputs)
        )
        return(inputs[hit[!is.na(hit)]])
      }

      file.path(dir_path, target_selector_sel())
    }

    decon_process_data <- shiny$reactiveVal(NULL)

    # The input files the run would queue, by the rules the start handler
    # applies: the single selected sample, the config's samples found in the
    # folder, or the picker's selection (everything while it is empty).
    planned_inputs <- function() {
      dir_path <- deconvolution_sidebar_vars$dir()
      if (!length(dir_path) || !nzchar(dir_path)) {
        return(character(0))
      }
      # A Thermo .raw or an mzML is a file, so dir.exists() alone would treat a
      # single selected sample as nothing selected.
      if (is_ms_input(dir_path)) {
        return(dir_path)
      }
      if (!dir.exists(dir_path)) {
        return(character(0))
      }
      raw_dirs <- list_ms_inputs(dir_path)
      if (
        isTRUE(deconvolution_sidebar_vars$use_config()) &&
          length(config_file())
      ) {
        return(raw_dirs[ms_sample_in(raw_dirs, config_file()[["Sample"]])])
      }
      # The live selection of the start dialog's picker, so the checks follow
      # every tick; the persisted one while the picker is still rendering
      sel <- input$target_selector %||% target_selector_sel()
      if (length(sel) > 0) raw_dirs[basename(raw_dirs) %in% sel] else raw_dirs
    }

    # One line for the start dialog when two queued inputs share a sample name
    duplicate_sample_message <- function(inputs) {
      dups <- ms_duplicate_samples(inputs)
      if (!length(dups)) {
        return(NULL)
      }
      paste0(
        "<b>",
        length(dups),
        "</b> sample name(s) belong to more than one file: ",
        htmltools::htmlEscape(describe_duplicate_samples(dups)),
        ". Each sample needs a unique name &mdash; rename or move one of the",
        " files",
        if (
          isTRUE(deconvolution_sidebar_vars$use_config()) &&
            length(config_file())
        ) {
          "."
        } else {
          ", or deselect it."
        }
      )
    }

    # Samples the run would leave in its analysis database (see
    # decon_planned_samples()): the queried inputs plus those already done in
    # the database the analysis name points at
    planned_db_samples <- function() {
      dest_dir <- effective_dest() %||% deconvolution_sidebar_vars$targetpath()
      name <- analysis_name()
      db_path <- if (
        !is.null(dest_dir) && is.null(analysis_name_problem(name))
      ) {
        file.path(dest_dir, paste0(name, ".db"))
      }
      decon_planned_samples(planned_inputs(), db_path)
    }

    # One line for the start dialog when the run would exceed the sample cap
    sample_cap_message <- decon_sample_cap_message

    ### Analysis name ----
    # The name of the database file: what is checked, shown and run with
    analysis_name <- function() {
      deconvolution_sidebar_vars$analysis_name()
    }

    # Tentative destination (live) = targetpath / analysis_name
    effective_dest <- shiny$reactive({
      target <- deconvolution_sidebar_vars$targetpath()
      if (is.null(target) || length(target) == 0 || !nzchar(target)) {
        return(NULL)
      }
      target
    })

    # Locked destination — set once when deconvolute_start_conf fires
    analysis_dest <- shiny$reactiveVal(NULL)
    # Locked analysis name (the run's database is <name>.db), set with it.
    # The sidebar goes on to the next free name.
    run_name <- shiny$reactiveVal(NULL)
    run_db_file <- function() {
      file.path(analysis_dest(), paste0(run_name(), ".db"))
    }

    # Report ----
    # The samples of the run that have a result; the report covers those
    run_done_samples <- function() {
      samples <- reactVars$sample_names
      if (is.null(analysis_dest()) || !length(samples)) {
        return(character(0))
      }
      done <- decon_samples_with_state(run_db_file(), samples, "done")
      samples[samples %in% done]
    }

    # The spectra "Show All" has read (`data`), so that switching Cubic/Planar
    # and the report do not read them again. Every spectrum of a run is a lot
    # of memory: emptied as soon as the view is left (show_run_results()) or
    # the run is reset. Not a reactive, so emptying it leaves the plot alone.
    show_all_store <- new.env(parent = emptyenv())
    release_show_all <- function() {
      show_all_store$data <- NULL
    }

    # Cubic/Planar and Show peaks of "Show All". Few spectra open planar with
    # their peaks marked, many cubic without (refresh_results()); from then on
    # they follow the inputs. Kept here as well, since the inputs take a round
    # trip to the browser, which would draw all spectra twice.
    show_all_kind <- shiny$reactiveVal("Cubic")
    show_all_symbols <- shiny$reactiveVal(FALSE)
    shiny$observeEvent(input$spectrum_kind, show_all_kind(input$spectrum_kind))
    shiny$observeEvent(
      input$spectrum_symbols_all,
      show_all_symbols(input$spectrum_symbols_all)
    )
    # The same for a single sample
    sample_symbols <- shiny$reactiveVal(TRUE)
    shiny$observeEvent(
      input$spectrum_symbols,
      sample_symbols(input$spectrum_symbols)
    )
    # What the figure on screen shows
    drawn_symbols <- shiny$reactiveVal(NULL)
    # Not read from the input, whose first value would draw the spectrum again
    uniscore_colors <- shiny$reactiveVal(TRUE)
    shiny$observeEvent(input$spectrum_uniscore, {
      # Switched on, the colours need the peaks of the current view. Set here,
      # they come with the redraw for the colours rather than after it.
      if (isTRUE(input$spectrum_uniscore) && !uniscore_colors()) {
        all <- is_show_all()
        symbols <- if (all) show_all_symbols else sample_symbols
        if (!symbols()) {
          symbols(TRUE)
          update_switch(
            if (all) "spectrum_symbols_all" else "spectrum_symbols",
            value = TRUE
          )
        }
      }
      uniscore_colors(input$spectrum_uniscore)
    })

    report_dialog <- report_server(
      input,
      output,
      session,
      elements = decon_report_elements,
      picks = function() {
        done <- run_done_samples()
        list(
          samples = list(
            label = "Individual sample spectra",
            choices = done,
            default = done
          )
        )
      },
      unavailable = function() {
        done <- run_done_samples()
        out <- character(0)
        if (length(done) < 2) {
          out[c(
            "planar",
            "cubic"
          )] <- "Requires at least two deconvoluted samples"
        }
        if (!length(decon_raw_samples(done, analysis_dest()))) {
          out["raw"] <- "UniDec output files not retained"
        }
        out
      },
      build = function(selected, picked) {
        decon_report(
          db = run_db_file(),
          samples = reactVars$sample_names,
          plate = reactVars$plate,
          params = run_record()$run_params,
          selected = selected,
          individual = picked$samples,
          dest = analysis_dest(),
          cached = function() show_all_store$data %||% list(),
          # As the spectrum card reads them
          view = list(
            labels = !isFALSE(input$spectrum_annotation),
            symbols = sample_symbols(),
            symbols_all = show_all_symbols(),
            uniscore = uniscore_colors(),
            plate = input$plate_color %||% "peaks",
            fit = !isFALSE(input$spectrum_fit)
          )
        )
      },
      title = function() paste("Deconvolution", run_name()),
      filename = function() {
        paste0(get_session_prefix(), "_Deconvolution_Report.html")
      }
    )

    shiny$observeEvent(input$deconvolution_report, report_dialog$open())

    # The failed samples of the run with the cause of each, for the log
    log_failed_samples <- function(samples) {
      if (!length(samples)) {
        return(invisible(NULL))
      }
      db <- shiny$isolate(run_db_file())
      causes <- vapply(
        samples,
        function(s) {
          info <- tryCatch(decon_failure_detail(db, s), error = function(e) {
            NULL
          })
          if (is.null(info$cause)) "cause unknown" else info$cause
        },
        character(1)
      )
      write_log(
        paste0(
          "Failed samples:\n",
          paste0("  ", samples, ": ", causes, collapse = "\n")
        ),
        level = "WARN"
      )
    }
    # What a run was started with - list(raw_dirs, run_selected, run_params,
    # config_dir) - for a page reloaded during or after it; NULL without a run
    run_record <- shiny$reactiveVal(NULL)

    # A run outlives its page: a page reloaded after a dropped connection, or
    # F5, takes it up again (session_restore.R), and it ends when KiwiMS stops
    # (stop_active_runs()). Here the database of an ended run is tidied, and
    # its configuration folder removed. A run still going reads that folder for
    # every sample, so it is left to the session that takes the run up (it is
    # part of run_record()), or to the end of KiwiMS, which clears tempdir().
    session$onSessionEnded(function() {
      shiny$isolate({
        proc <- decon_process_data()
        if (is.null(proc) || !proc$is_alive()) {
          if (!is.null(analysis_dest()) && !is.null(run_name())) {
            cleanup_wal(run_db_file())
          }
          unlink(c(temp, run_record()$config_dir), recursive = TRUE)
        }
      })
    })

    ### Deconvolution parameters, kept for the session ----
    # The initiation card is torn down and re-rendered whenever the interface
    # switches to a run and back, which used to drop the entered parameters
    # back to the stored defaults. The last values are kept here and handed to
    # the card on every re-render; a new session starts from the settings
    # again, and "Reset to default" clears them (KIWI-108).
    session_params <- shiny$reactiveVal(NULL)

    shiny$observe({
      # Only while the card is on screen: during a run its inputs are gone
      shiny$req(!is.null(input$startz))
      defaults <- deconv_param_defaults()
      values <- list()
      for (id in names(deconv_param_settings)) {
        value <- input[[id]]
        # A blank numeric input reads as NA; NULL would drop the entry
        if (is.null(value)) {
          value <- NA
        }
        # Only what differs from the stored setting is kept, so a parameter the
        # user never touched still follows a later change in the Settings
        # modal instead of being pinned to the value read at card startup.
        if (!identical(as.character(value), as.character(defaults[[id]]))) {
          values[[id]] <- value
        }
      }
      session_params(values)
    })

    shiny$observeEvent(input$reset_params, {
      defaults <- deconv_param_defaults()
      for (id in names(defaults)) {
        if (id == "peaknorm") {
          shiny$updateSelectInput(
            session,
            id,
            selected = as.character(defaults[[id]])
          )
        } else {
          shiny$updateNumericInput(session, id, value = defaults[[id]])
        }
      }
      session_params(NULL)
      use_stored_conf()
      deconvolution_sidebar_vars$show_defaults()
      shinyWidgets::show_toast(
        "Parameters and folders reset to their defaults",
        text = NULL,
        type = "success",
        timer = 3000,
        timerProgressBar = TRUE
      )
    })

    ### UniDec configuration and further parameters ----
    # The base configuration of the next run, list(name, lines) or NULL: the
    # stored one, unless another was loaded for this session
    unidec_conf <- shiny$reactiveVal(shiny$isolate(stored_unidec_conf()))

    # The parameters of unidec_params.R. Kept here, as the inputs
    # are gone during a run.
    unidec <- shiny$reactiveVal(unidec_values(
      conf_values(shiny$isolate(unidec_conf())$lines),
      read_user_settings()$deconv_unidec
    ))

    set_unidec <- function(values) {
      unidec(values)
      for (p in unidec_params) {
        id <- paste0("ud_", p$key)
        if (is.null(p$choices)) {
          shiny$updateNumericInput(session, id, value = values[[p$key]])
        } else {
          shiny$updateSelectInput(session, id, selected = values[[p$key]])
        }
      }
    }

    use_stored_conf <- function() {
      conf <- stored_unidec_conf()
      unidec_conf(conf)
      set_unidec(unidec_values(
        conf_values(conf$lines),
        read_user_settings()$deconv_unidec
      ))
    }
    shiny$observeEvent(
      list(unidec_conf_changed(), active_settings_profile_changed()),
      use_stored_conf(),
      ignoreInit = TRUE
    )

    lapply(names(unidec_params), function(key) {
      id <- paste0("ud_", key)
      shiny$observeEvent(
        input[[id]],
        {
          value <- suppressWarnings(as.numeric(input[[id]]))
          # A blank field is UniDec's default
          if (is.na(value)) {
            value <- unidec_defaults[[key]]
          }
          values <- unidec()
          values[[key]] <- value
          unidec(values)
        },
        ignoreInit = TRUE
      )
      shiny$observeEvent(input[[paste0("save_", id, "_btn")]], {
        saved <- read_user_settings()$deconv_unidec
        # The m/z axis and its bin size mean something only together
        keys <- if (key %in% names(unidec_axis)) names(unidec_axis) else key
        saved[keys] <- unidec()[keys]
        update_user_setting("deconv_unidec", saved)
        shinyWidgets::show_toast(
          paste("Default saved:", unidec_params[[key]]$label),
          text = NULL,
          type = "success",
          timer = 3000,
          timerProgressBar = TRUE
        )
      })
    })

    # A refused file leaves the configuration as it was, but its name in the
    # file input
    conf_refused <- shiny$reactiveVal(0L)

    output$conf_ui <- shiny$renderUI({
      conf_refused()
      unidec_conf_changed()
      conf <- unidec_conf()
      save <- save_button(ns, "save_conf_btn")
      clear <- shiny$actionButton(
        ns("clear_conf_btn"),
        NULL,
        icon = shiny$icon("xmark"),
        class = "icon-button",
        `aria-label` = "Remove UniDec configuration"
      )
      shiny$tagList(
        tooltip(
          shiny$fileInput(
            ns("conf_file"),
            NULL,
            accept = c(".dat", ".txt"),
            buttonLabel = "UniDec config",
            placeholder = conf$name %||% "None"
          ),
          paste(
            "Optional _conf.dat of UniDec, for the advanced",
            "settings. The ranges, the peak parameters and the sample",
            "rate stay as set here."
          ),
          placement = "bottom"
        ),
        if (!is.null(conf)) {
          shiny$tagList(
            if (identical(conf, stored_unidec_conf())) disabled(save) else save,
            tooltip(clear, "Remove", placement = "top")
          )
        }
      )
    })

    shiny$observeEvent(input$conf_file, {
      lines <- read_unidec_conf(input$conf_file$datapath)
      if (!length(lines)) {
        shinyWidgets::show_toast(
          "No UniDec parameters found in that file; it was not applied.",
          text = NULL,
          type = "error",
          timer = 4000,
          timerProgressBar = TRUE
        )
        conf_refused(conf_refused() + 1L)
        return()
      }
      unidec_conf(list(name = input$conf_file$name, lines = lines))
      set_unidec(unidec_values(
        read_user_settings()$deconv_unidec,
        conf_values(lines)
      ))
    })

    shiny$observeEvent(input$save_conf_btn, {
      conf <- unidec_conf()
      store_unidec_conf(conf$lines, conf$name)
      shinyWidgets::show_toast(
        "UniDec configuration saved as default",
        text = NULL,
        type = "success",
        timer = 3000,
        timerProgressBar = TRUE
      )
    })

    # For this session; the stored one is cleared in the Settings
    shiny$observeEvent(input$clear_conf_btn, {
      unidec_conf(NULL)
      set_unidec(unidec_values(read_user_settings()$deconv_unidec))
    })

    ### Deconvolution interface (init or running, one output) ----
    output$deconvolution_ui <- shiny$renderUI({
      # The form is built from the stored settings, so rebuild it when the
      # active profile switches -- otherwise the run would use the old values.
      active_settings_profile_changed()
      deconvolution_init_ui(
        ns,
        values = shiny$isolate(session_params()),
        unidec = shiny$isolate(unidec())
      )
    })

    ### Validation state reactive ----
    # Returns NULL when all conditions are met, otherwise the first failing message.
    deconv_validation_msg <- shiny$reactive({
      files_ok <-
        !is.null(deconvolution_sidebar_vars$dir()) &&
        length(deconvolution_sidebar_vars$dir()) > 0
      if (!files_ok) {
        return("Select an input to start ...")
      }

      target <- deconvolution_sidebar_vars$targetpath()
      if (is.null(target) || length(target) == 0 || !nzchar(target)) {
        return("Select an output file to start ...")
      }

      if (!is.null(input$startz) && !is.null(input$endz)) {
        if (is.na(input$startz) || is.na(input$endz)) {
          return("Charge z range requires valid whole numbers ...")
        }
        if (input$startz < 1 || input$endz < 1) {
          return("Charge z values must be at least 1 ...")
        }
        if (
          input$startz != floor(input$startz) || input$endz != floor(input$endz)
        ) {
          return("Charge z values must be whole numbers ...")
        }
        if (input$startz >= input$endz) {
          return("High charge z must be greater than low charge z ...")
        }
      }

      # m/z and mass are continuous quantities and UniDec stores both as
      # doubles -- its own fallback for an unset m/z range is the data's own
      # min/max, which is fractional. Requiring whole numbers here rejected
      # perfectly good bounds (a measured envelope starts at 512.4, not 512)
      # for no reason on either side. Charge state above is different: a charge
      # really is an integer count, so that check stays.
      if (!is.null(input$minmz) && !is.null(input$maxmz)) {
        if (is.na(input$minmz) || is.na(input$maxmz)) {
          return("m/z range requires valid numbers ...")
        }
        if (input$minmz < 1 || input$maxmz < 1) {
          return("m/z values must be at least 1 ...")
        }
        if (input$minmz >= input$maxmz) {
          return("High m/z must be greater than low m/z ...")
        }
      }

      if (!is.null(input$masslb) && !is.null(input$massub)) {
        if (is.na(input$masslb) || is.na(input$massub)) {
          return("Mass Mw range requires valid numbers ...")
        }
        if (input$masslb < 1 || input$massub < 1) {
          return("Mass Mw values must be at least 1 Da ...")
        }
        if (input$masslb >= input$massub) {
          return("High mass Mw must be greater than low mass Mw ...")
        }
      }

      if (!is.null(input$massbins)) {
        if (is.na(input$massbins)) {
          return("Sample Rate requires a valid value ...")
        }
        if (input$massbins < 0.1 || input$massbins > 10) {
          return("Sample Rate must be between 0.1 and 10 Da ...")
        }
      }

      if (!is.null(input$peakwindow)) {
        if (is.na(input$peakwindow)) {
          return("Detection window requires a valid value ...")
        }
        if (input$peakwindow < 1 || input$peakwindow > 500) {
          return("Detection window must be between 1 and 500 Da ...")
        }
        if (input$peakwindow != floor(input$peakwindow)) {
          return("Detection window must be a whole number ...")
        }
      }

      if (!is.null(input$peakthresh)) {
        if (is.na(input$peakthresh)) {
          return("Peak threshold requires a valid value ...")
        }
        if (input$peakthresh < 0 || input$peakthresh > 1) {
          return("Peak threshold must be between 0 and 1 ...")
        }
      }

      # Either elution bound may be blank: blank start reads from the first
      # scan, blank end to the last.
      ts <- input$time_start
      te <- input$time_end
      if (!is.null(ts) && !is.na(ts) && !is.null(te) && !is.na(te)) {
        if (ts >= te) {
          return("Retention start time must be earlier than end time ...")
        }
      }

      problem <- unidec_problem(unidec()) %||%
        analysis_name_problem(analysis_name())
      if (!is.null(problem)) {
        return(problem)
      }

      sel <- deconvolution_sidebar_vars$selected()
      if (!is.null(sel) && sel == "folder") {
        dir_path <- deconvolution_sidebar_vars$dir()
        if (length(dir_path) == 0 || !nzchar(dir_path)) {
          return("Select an input to start ...")
        }
        is_raw_itself <- is_ms_input(dir_path)
        if (!is_raw_itself && length(list_ms_inputs(dir_path)) == 0) {
          return("No valid target folder selected ...")
        }
      }

      NULL
    })

    ### Hint above the form ----
    # Styled as the hints of the declaration tables, see table_info()
    output$start_hint <- shiny$renderUI({
      msg <- deconv_validation_msg()
      if (!is.null(msg)) {
        # A missing input is the next step, anything else a problem
        next_step <- grepl("^Select an ", msg)
        return(shiny$div(
          class = paste("hint-box", if (!next_step) "table-info-red"),
          shiny$span(title = msg, msg)
        ))
      }

      full_path <- file.path(
        deconvolution_sidebar_vars$targetpath(),
        paste0(analysis_name(), ".db")
      )
      shiny$div(
        class = "hint-box table-info-green",
        tooltip(
          shiny$span(
            class = "has-hint",
            tabindex = "0",
            if (file.exists(full_path)) {
              "Ready to start \u2013 will extend"
            } else {
              "Ready to start \u2013 will be saved as"
            },
            basename(full_path)
          ),
          full_path,
          placement = "bottom",
          options = list(customClass = "tooltip-wide")
        )
      )
    })

    ### Button to the output folder of the run ----
    output$running_dest_ui <- shiny$renderUI({
      dest <- analysis_dest()
      if (is.null(dest)) {
        return(NULL)
      }
      tooltip(
        shiny$actionButton(
          ns("open_dest"),
          NULL,
          icon = shiny$icon("folder-open"),
          `aria-label` = "Open the output folder"
        ),
        paste("Open the output folder:", dest),
        placement = "bottom",
        options = list(customClass = "tooltip-wide")
      )
    })

    shiny$observeEvent(input$open_dest, {
      dest <- analysis_dest()
      if (!is.null(dest) && dir.exists(dest)) {
        open_folder(dest)
      }
    })

    # Conditional enabling of advanced settings
    shiny$observe({
      if (isTRUE(input$show_advanced)) {
        enable(
          selector = ".deconv-param-input-adv",
          asis = TRUE
        )
      } else {
        disable(
          selector = ".deconv-param-input-adv",
          asis = TRUE
        )
      }
    })

    ### Save-default handlers for parameter inputs ----
    shiny$observeEvent(
      input$save_startz_btn,
      {
        if (!is.null(input$startz) && !is.na(input$startz)) {
          update_user_setting("deconv_startz", input$startz)
          shinyWidgets::show_toast(
            paste0("Min. charge state default set to ", input$startz),
            text = NULL,
            type = "success",
            timer = 3000,
            timerProgressBar = TRUE
          )
        }
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )

    shiny$observeEvent(
      input$save_endz_btn,
      {
        if (!is.null(input$endz) && !is.na(input$endz)) {
          update_user_setting("deconv_endz", input$endz)
          shinyWidgets::show_toast(
            paste0("Max. charge state default set to ", input$endz),
            text = NULL,
            type = "success",
            timer = 3000,
            timerProgressBar = TRUE
          )
        }
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )
    shiny$observeEvent(
      input$save_minmz_btn,
      {
        if (!is.null(input$minmz) && !is.na(input$minmz)) {
          update_user_setting("deconv_minmz", input$minmz)
          shinyWidgets::show_toast(
            paste0(
              "Min. m/z ratio default set to ",
              input$minmz,
              " [m/z]"
            ),
            text = NULL,
            type = "success",
            timer = 3000,
            timerProgressBar = TRUE
          )
        }
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )
    shiny$observeEvent(
      input$save_maxmz_btn,
      {
        if (!is.null(input$maxmz) && !is.na(input$maxmz)) {
          update_user_setting("deconv_maxmz", input$maxmz)
          shinyWidgets::show_toast(
            paste0(
              "Max. m/z ratio default set to ",
              input$maxmz,
              " [m/z]"
            ),
            text = NULL,
            type = "success",
            timer = 3000,
            timerProgressBar = TRUE
          )
        }
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )
    # Mass range from the config's mass columns ----
    # An explicit click, so it does set the two fields rather than only
    # filling empty ones; the toast says what it set, and the fields stay
    # editable afterwards.
    shiny$observeEvent(
      deconvolution_sidebar_vars$magic_fill_clicked(),
      {
        shiny$req(deconvolution_sidebar_vars$magic_fill_clicked() > 0)
        rng <- config_mass_range(
          config_file(),
          max_multiples = read_user_settings()$max_multiples
        )
        shiny$req(!is.null(rng))
        shiny$updateNumericInput(session, "masslb", value = rng$low)
        shiny$updateNumericInput(session, "massub", value = rng$high)
        write_log(paste0(
          "Mass range set from config: ",
          rng$low,
          " - ",
          rng$high,
          " Da"
        ))
        shinyWidgets::show_toast(
          paste0("Mass range set to ", rng$low, " \u2013 ", rng$high, " [Da]"),
          text = NULL,
          type = "success",
          timer = 4000,
          timerProgressBar = TRUE
        )
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )
    shiny$observeEvent(
      input$save_masslb_btn,
      {
        if (!is.null(input$masslb) && !is.na(input$masslb)) {
          update_user_setting("deconv_masslb", input$masslb)
          shinyWidgets::show_toast(
            paste0(
              "Min. mass default set to ",
              input$masslb,
              " [Da]"
            ),
            text = NULL,
            type = "success",
            timer = 3000,
            timerProgressBar = TRUE
          )
        }
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )
    shiny$observeEvent(
      input$save_massub_btn,
      {
        if (!is.null(input$massub) && !is.na(input$massub)) {
          update_user_setting("deconv_massub", input$massub)
          shinyWidgets::show_toast(
            paste0(
              "Max. mass default set to ",
              input$massub,
              " [Da]"
            ),
            text = NULL,
            type = "success",
            timer = 3000,
            timerProgressBar = TRUE
          )
        }
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )
    shiny$observeEvent(
      input$save_time_start_btn,
      {
        # Blank is saved too: it is the open bound (first scan), not an error.
        ts <- input$time_start
        blank <- is.null(ts) || is.na(ts)
        update_user_setting("deconv_time_start", if (blank) NA_real_ else ts)
        shinyWidgets::show_toast(
          if (blank) {
            "Default elution start: first scan"
          } else {
            paste0("Default elution start ", ts, " [min]")
          },
          text = NULL,
          type = "success",
          timer = 3000,
          timerProgressBar = TRUE
        )
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )
    shiny$observeEvent(
      input$save_time_end_btn,
      {
        # Blank is saved too: it is the open bound (last scan), not an error.
        te <- input$time_end
        blank <- is.null(te) || is.na(te)
        update_user_setting("deconv_time_end", if (blank) NA_real_ else te)
        shinyWidgets::show_toast(
          if (blank) {
            "Default elution end: last scan"
          } else {
            paste0("Default elution end ", te, " [min]")
          },
          text = NULL,
          type = "success",
          timer = 3000,
          timerProgressBar = TRUE
        )
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )
    shiny$observeEvent(
      input$save_peakwindow_btn,
      {
        if (!is.null(input$peakwindow) && !is.na(input$peakwindow)) {
          update_user_setting("deconv_peakwindow", input$peakwindow)
          shinyWidgets::show_toast(
            paste0(
              "Default peak window set to ",
              input$peakwindow,
              " [Da]"
            ),
            text = NULL,
            type = "success",
            timer = 3000,
            timerProgressBar = TRUE
          )
        }
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )
    shiny$observeEvent(
      input$save_peaknorm_btn,
      {
        if (!is.null(input$peaknorm)) {
          update_user_setting("deconv_peaknorm", input$peaknorm)
          shinyWidgets::show_toast(
            paste0(
              "Default peak normalization set to ",
              input$peaknorm
            ),
            text = NULL,
            type = "success",
            timer = 3000,
            timerProgressBar = TRUE
          )
        }
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )
    shiny$observeEvent(
      input$save_peakthresh_btn,
      {
        if (!is.null(input$peakthresh) && !is.na(input$peakthresh)) {
          update_user_setting("deconv_peakthresh", input$peakthresh)
          shinyWidgets::show_toast(
            paste0(
              "Default peak threshold set to ",
              input$peakthresh
            ),
            text = NULL,
            type = "success",
            timer = 3000,
            timerProgressBar = TRUE
          )
        }
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )
    shiny$observeEvent(
      input$save_massbins_btn,
      {
        if (!is.null(input$massbins) && !is.na(input$massbins)) {
          update_user_setting("deconv_massbins", input$massbins)
          shinyWidgets::show_toast(
            paste0(
              "Default sample rate set to ",
              input$massbins,
              " [Da]"
            ),
            text = NULL,
            type = "success",
            timer = 3000,
            timerProgressBar = TRUE
          )
        }
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )

    ### Start button ----
    output$deconvolute_start_ui <- shiny$renderUI({
      reset_button()
      btn <- shiny$actionButton(
        ns("deconvolute_start"),
        "Start",
        icon = shiny$icon("circle-play"),
        class = "btn-primary btn-lg w-100"
      )
      if (!is.null(deconv_validation_msg())) disabled(btn) else btn
    })

    # Eagerly render startup outputs so they are computed in the first reactive
    # flush and included in the same browser message as waiter_hide().
    shiny$outputOptions(
      output,
      "deconvolution_ui",
      suspendWhenHidden = FALSE
    )
    shiny$outputOptions(
      output,
      "deconvolute_start_ui",
      suspendWhenHidden = FALSE
    )
    shiny$outputOptions(
      output,
      "start_hint",
      suspendWhenHidden = FALSE
    )

    ### Functions ----

    #### render_result_picker ----
    # Re-rendered only when its choices change: a re-render every poll would
    # close the dropdown under a user who is just picking a sample.
    picker_state <- new.env(parent = emptyenv())
    result_picker <- function(choices, selected = NULL) {
      pickerInput(
        ns("result_picker"),
        "Sample",
        choices = choices,
        selected = selected,
        options = pickerOptions(
          liveSearch = TRUE,
          liveSearchPlaceholder = "Search samples ..."
        )
      )
    }
    render_result_picker <- function(choices, selected) {
      if (identical(picker_state$choices, choices)) {
        return(invisible(NULL))
      }
      picker_state$choices <- choices

      output$result_picker_ui <- shiny$renderUI(
        result_picker(choices, selected)
      )
    }

    #### refresh_results ----
    # Reads which samples of the run are done or failed, and the number of
    # peaks detected in each done one, for the Sample Distribution and the sample
    # picker. Picker values are sample names in every mode. With `final` (the
    # run is over) and more than one sample deconvoluted, "Show All" heads the
    # picker and is selected - unless `keep` asks to keep the selection (a
    # page reloaded after the run, session_restore.R).
    refresh_results <- function(final = FALSE, keep = FALSE) {
      shiny$isolate({
        db_path <- file.path(
          analysis_dest(),
          paste0(run_name(), ".db")
        )
        samples <- reactVars$sample_names
        done_db <- decon_samples_with_state(db_path, samples, "done")
        done <- samples[samples %in% done_db]
        failed <- samples[
          samples %in% reactVars$failed_samples & !samples %in% done
        ]

        counts <- read_decon_peak_counts(db_path, done)
        if (!identical(counts, reactVars$peak_counts)) {
          reactVars$peak_counts <- counts
        }

        choices <- stats::setNames(
          c(done, failed),
          c(done, sprintf("%s (failed)", failed))
        )
        show_all <- final && length(done) > 1
        if (show_all) {
          # Once per run, not over a choice made since
          if (!identical(reactVars$show_all_samples, done)) {
            few <- length(done) < 10
            show_all_kind(if (few) "Planar" else "Cubic")
            show_all_symbols(few)
            updateRadioGroupButtons(
              session,
              "spectrum_kind",
              selected = show_all_kind()
            )
            update_switch("spectrum_symbols_all", value = few)
          }
          reactVars$show_all_samples <- done
          choices <- c(stats::setNames(show_all_value, "Show All"), choices)
        }
        if (length(choices) == 0) {
          return(invisible(NULL))
        }

        sel <- result_files_sel()
        if (show_all && !(keep && isTRUE(sel %in% choices))) {
          sel <- show_all_value
        } else if (is.null(sel) || !sel %in% choices) {
          sel <- unname(choices[1])
        }
        result_files_sel(sel)
        render_result_picker(choices, sel)
      })
    }

    #### enable_when_drawn ----
    # Enables a button of the results interface once it is on the page: a run
    # finishing while that interface is still drawn would enable nothing.
    enable_when_drawn <- function(id) {
      runjs(sprintf(
        paste0(
          "(function enableBtn(n) {",
          "  var b = document.getElementById('%s');",
          "  if (b) {",
          "    b.disabled = false;",
          "    b.removeAttribute('disabled');",
          "    b.classList.remove('disabled');",
          "  } else if (n < 50) {",
          "    setTimeout(function() { enableBtn(n + 1); }, 200);",
          "  }",
          "})(0);"
        ),
        id
      ))
    }

    #### block_page ----
    # The page-wide wait-cursor overlay. A style, not a class: other modules and
    # static/js/deconvolution.js raise and lift the same element.
    block_page <- function(on) {
      runjs(sprintf(
        "document.getElementById('blocking-overlay').style.display = '%s';",
        if (on) "block" else "none"
      ))
    }

    #### spectrum_busy ----
    # Spinner over the Spectrum card, raised as the spectrum render starts and
    # lifted by static/js/deconvolution.js once plotly has drawn the figure,
    # which for "Show All" is seconds after the server is done. With `block`
    # the page waits too (blocking overlay, wait cursor). `on = FALSE` lifts
    # it right away.
    spectrum_busy <- function(on = TRUE, block = FALSE) {
      session$sendCustomMessage(
        "kiwi-plot-busy",
        if (on) {
          list(
            output = ns("spectrum"),
            host = ns("spectrum_plot"),
            block = block
          )
        } else {
          list(output = ns("spectrum"), off = TRUE)
        }
      )
    }

    #### progress_drawing ----
    # Animated stripes on the full progress bar: the run is done, but its
    # results are still being drawn
    progress_drawing <- function(on) {
      runjs(sprintf(
        paste0(
          "var b = document.getElementById('%s');",
          "if (b) {",
          "  b.classList.toggle('progress-bar-striped', %s);",
          "  b.classList.toggle('progress-bar-animated', %s);",
          "}"
        ),
        ns("progressBar"),
        tolower(on),
        tolower(on)
      ))
    }

    #### init_hint ----
    # A note on why "Initializing" is taking so long, shown only while the
    # engine is still starting (see the progress observer). The first run
    # after an install or update can spend minutes there while Windows scans
    # the deconvolution engine on first load, against seconds on every later run.
    init_hint <- function(on) {
      if (on) {
        shiny$showNotification(
          paste(
            "Still starting the deconvolution engine. The first run after",
            "installing or updating KiwiMS can take a few minutes to get",
            "going; later runs start much faster."
          ),
          id = ns("init_hint"),
          type = "message",
          duration = NULL
        )
      } else {
        shiny$removeNotification(ns("init_hint"))
      }
      reactVars$init_hint_shown <- on
    }

    #### reset_progress ----
    reset_progress <- function() {
      if (isTRUE(reactVars$init_hint_shown)) {
        init_hint(FALSE)
      }
      reactVars$is_running <- FALSE
      reactVars$pending_finish <- NULL
      spectrum_busy(FALSE)
      progress_drawing(FALSE)
      reactVars$heatmap_ready <- 0L
      reactVars$completed_files <- 0
      reactVars$current_total_files <- 0
      reactVars$expected_files <- 0
      reactVars$initial_file_count <- 0
      reactVars$count <- 0
      reactVars$sample_names <- NULL
      reactVars$plate <- NULL
      reactVars$peak_counts <- data.frame(
        sample = character(0),
        n_peaks = integer(0)
      )
      reactVars$show_all_samples <- character(0)
      reactVars$failed_samples <- character(0)
      reactVars$last_check <- Sys.time()
      reactVars$results_last_check <- Sys.time()
      reactVars$final_state <- NULL
      release_show_all()
      # The previous run's, which may be the folder of the session this page
      # replaced
      if (!is.null(run_record())) {
        unlink(run_record()$config_dir, recursive = TRUE)
      }
      run_record(NULL)

      output$result_picker_ui <- shiny$renderUI(NULL)
      picker_state$choices <- NULL
      runjs("document.body.classList.remove('decon-show-all');")
      output$spectrum_container <- shiny$renderUI(
        withWaiter(plotlyOutput(ns("spectrum"), height = "100%"))
      )
      result_files_sel(NULL)

      # Immediately clear the progress bar title so a stale title from a prior
      # run is never visible during the setup phase of the next run.
      updateProgressBar(
        session = session,
        id = ns("progressBar"),
        value = 0,
        title = "Ready"
      )
    }

    ### Run ----
    #### attach_run ----
    # Follows the deconvolution process of decon_process_data() over the
    # samples `raw_dirs`: its exit status, the picker and Sample Distribution,
    # and the progress up to the finished run. Called when a run starts and
    # by a page reloaded while it runs (session_restore.R).
    attach_run <- function(raw_dirs, run_selected) {
      # Track the end of the process: with an error, or without having
      # finished the run
      ended_unfinished <- 0L
      set_run_observer(
        "exit_status",
        shiny$observe({
          shiny$req(decon_process_data())

          if (isTRUE(reactVars$is_running)) {
            shiny$invalidateLater(2000)

            # Check if the process is still alive
            if (!decon_process_data()$is_alive()) {
              # Retrieve exit status
              exit_status <- decon_process_data()$get_exit_status()

              # The sentinel is read after the exit, so a run that finished
              # since the last progress poll is not taken for a failed one; the
              # progress observer completes it. Only the second failure in a
              # row ends the run: one missing sentinel can still be a failed
              # read (it reads as "not complete"), and a page reloaded after a
              # crash first has to draw the run it then marks as failed.
              failed <- decon_exit_failed(
                exit_status,
                decon_is_complete(run_db_file())
              )
              if (failed) {
                ended_unfinished <<- ended_unfinished + 1L
                failed <- ended_unfinished > 1L
              } else {
                ended_unfinished <<- 0L
              }

              if (failed) {
                # The end of the process output says why
                write_log(
                  paste0(
                    if (isTRUE(exit_status == 0)) {
                      "Deconvolution ended without finishing the run"
                    } else {
                      "Error in deconvolution execution"
                    },
                    " (exit status ",
                    exit_status %||% "unknown",
                    "). Last lines of the deconvolution output:\n",
                    log_tail(reactVars$decon_process_out)
                  ),
                  level = "ERROR"
                )

                # Change UI elements to indicate error
                shiny$updateActionButton(
                  session,
                  "deconvolute_end",
                  label = "Reset",
                  icon = shiny$icon("repeat")
                )

                updateProgressBar(
                  session = session,
                  id = ns("progressBar"),
                  value = 0,
                  title = "Deconvolution aborted ..."
                )
                reactVars$final_state <- list(
                  icon = "processing_error",
                  value = 0,
                  title = "Deconvolution aborted ...",
                  reset = TRUE
                )
                if (isTRUE(reactVars$init_hint_shown)) {
                  init_hint(FALSE)
                }

                hide(selector = "#app-deconvolution_main-processing")
                show(selector = "#app-deconvolution_main-processing_error")

                shiny$showNotification(
                  if (isTRUE(exit_status == 0)) {
                    "Deconvolution ended before the run was finished"
                  } else {
                    "Deconvolution execution failed"
                  },
                  type = "error",
                  duration = 5
                )

                delay(
                  1000,
                  runjs(
                    "document.querySelector('#app-deconvolution_main-show_log').click();"
                  )
                )

                # Stop spinner for spectrum and heatmap plot
                waiter_hide(id = ns("heatmap"))
                waiter_hide(id = ns("spectrum"))

                # Stop observers
                if (!is.null(reactVars$progress_observer)) {
                  reactVars$progress_observer$destroy()
                }
                if (!is.null(reactVars$process_observer)) {
                  reactVars$process_observer$destroy()
                }
                if (
                  run_selected == "folder" &&
                    !is.null(reactVars$results_observer)
                ) {
                  reactVars$results_observer$destroy()
                }

                # Set reactive status variables (error path only — for successful
                # completion the progress observer sets is_running=FALSE and
                # updates the button to "Reset" atomically at lines ~1918/2090)
                reactVars$is_running <- FALSE
              }
            }
          }
        })
      )

      #### Results tracking observer for picker and Sample Distribution ----
      if (run_selected == "folder") {
        reactVars$results_observer <- shiny$observe({
          shiny$invalidateLater(10000)

          # No page-wide blocking overlay around this refresh: it only covered
          # the database reads, during which R handles no input anyway, so on
          # a slow destination folder it froze the page for nothing every 10 s
          # -- and lifting it cut short the spectrum's own block
          # (static/js/deconvolution.js), which shares the overlay.
          if (
            difftime(
              Sys.time(),
              reactVars$results_last_check,
              units = "secs"
            ) >=
              10
          ) {
            refresh_results()

            reactVars$results_last_check <- Sys.time()
          }
        })
      }

      #### Progress tracking observer ----
      # What the last readable poll said, kept over one that could not read the
      # database. A page reloaded during the run starts from what it had.
      last_poll <- list(
        failed = character(0),
        done = shiny$isolate(reactVars$current_total_files),
        engine_ready = FALSE,
        complete = FALSE
      )
      reactVars$progress_observer <- shiny$observe({
        shiny$invalidateLater(1000)

        if (difftime(Sys.time(), reactVars$last_check, units = "secs") >= 0.5) {
          # Scan only for sentinels that belong to the current raw_dirs so that
          # residual files from other runs in the same directory are ignored.
          current_base_names <- ms_sample_base(basename(raw_dirs))
          db_pth <- file.path(
            analysis_dest(),
            paste0(run_name(), ".db")
          )
          # One read-only connection for the whole poll (see
          # decon_poll_status())
          message("Checking progress at: ", Sys.time())
          poll <- decon_poll_status(db_pth, current_base_names) %||% last_poll
          last_poll <<- poll
          message("Done count from DB: ", poll$done)
          failed_in_db <- poll$failed
          newly_failed <- setdiff(
            intersect(current_base_names, failed_in_db),
            reactVars$failed_samples
          )
          newly_failed <- newly_failed[nzchar(trimws(newly_failed))]
          if (length(newly_failed) > 0) {
            reactVars$failed_samples <- c(
              reactVars$failed_samples,
              newly_failed
            )
          }

          reactVars$current_total_files <- poll$done
          reactVars$completed_files <-
            (reactVars$current_total_files - reactVars$initial_file_count) +
            length(reactVars$failed_samples)
          reactVars$last_check <- Sys.time()

          progress_pct <- min(
            100,
            round(
              100 * reactVars$completed_files / reactVars$expected_files
            )
          )

          message(
            "Updating progress: ",
            progress_pct,
            "% (",
            reactVars$completed_files,
            "/",
            reactVars$expected_files,
            ")"
          )

          if (reactVars$count < 3) {
            reactVars$count <- reactVars$count + 1
          } else {
            reactVars$count <- 0
          }

          result_files <- file.path(
            analysis_dest(),
            ms_result_dirname(raw_dirs)
          )

          # Poll completion sentinel on every cycle
          all_processed <- isTRUE(poll$complete)

          # The hint is about start-up only, so it waits for the subprocess
          # to report its engine ready rather than for the first sample: how
          # long that sample takes depends on the data. A warm start is ready
          # within seconds, so 20 s still starting means a cold one.
          if (!isTRUE(reactVars$engine_ready)) {
            reactVars$engine_ready <- reactVars$completed_files > 0 ||
              isTRUE(poll$engine_ready)
          }
          if (isTRUE(reactVars$engine_ready)) {
            if (isTRUE(reactVars$init_hint_shown)) {
              init_hint(FALSE)
            }
          } else if (
            !isTRUE(reactVars$init_hint_shown) &&
              difftime(Sys.time(), reactVars$started_at, units = "secs") >= 20
          ) {
            init_hint(TRUE)
          }

          if (reactVars$completed_files == 0) {
            title <- paste0(
              "Initializing ",
              paste0(rep(".", reactVars$count), collapse = "")
            )
          } else if (!all_processed) {
            title <- paste0(
              sprintf(
                "Processing Files (%d/%d) ",
                reactVars$completed_files,
                reactVars$expected_files
              ),
              paste0(rep(".", reactVars$count), collapse = "")
            )
          } else {
            title <- paste0(
              "Saving Results ",
              paste0(rep(".", reactVars$count), collapse = "")
            )

            if (all_processed) {
              # Stop observers
              if (!is.null(reactVars$progress_observer)) {
                reactVars$progress_observer$destroy()
              }
              if (!is.null(reactVars$process_observer)) {
                reactVars$process_observer$destroy()
              }
              if (
                run_selected == "folder" &&
                  !is.null(reactVars$results_observer)
              ) {
                reactVars$results_observer$destroy()
              }

              # Set reactive status variable "is_running" to FALSE
              reactVars$is_running <- FALSE

              # Final picker (with "Show All") and Sample Distribution state
              refresh_results(final = TRUE)

              # update "Abort" button to "Reset"
              shiny$updateActionButton(
                session,
                "deconvolute_end",
                label = "Reset",
                icon = shiny$icon("repeat")
              )

              # Change progress bar title to "Finalized!"
              title <- "Finalized!"

              n_succeeded <- reactVars$current_total_files -
                reactVars$initial_file_count
              n_failed <- length(reactVars$failed_samples)
              n_total <- reactVars$expected_files

              # Enable the Report and the continuation button. Retried
              # until the button is on the page: a page reloaded just before
              # the run ended may still be drawing it (session_restore.R).
              # A run without a single result has nothing to report on.
              enable_when_drawn(ns("forward_deconvolution"))
              if (n_succeeded > 0) {
                enable_when_drawn(ns("deconvolution_report"))
              }

              # Change spinner: error icon when all samples failed, check otherwise
              if (n_succeeded == 0 && n_failed > 0) {
                final_icon <- "#app-deconvolution_main-processing_error"
                title <- paste0(
                  "Finalized with errors (",
                  n_failed,
                  "/",
                  n_total,
                  " failed)"
                )
                write_log(
                  paste(
                    "Deconvolution finalized — all",
                    n_failed,
                    "/",
                    n_total,
                    "sample(s) failed"
                  ),
                  level = "WARN"
                )
                log_failed_samples(reactVars$failed_samples)
              } else {
                final_icon <- "#app-deconvolution_main-processing_fin"
                if (n_failed > 0) {
                  title <- paste0(
                    "Finalized (",
                    n_failed,
                    "/",
                    n_total,
                    " failed)"
                  )
                  write_log(
                    paste(
                      "Deconvolution finalized —",
                      n_succeeded,
                      "succeeded,",
                      n_failed,
                      "/",
                      n_total,
                      "failed"
                    ),
                    level = "WARN"
                  )
                  log_failed_samples(reactVars$failed_samples)
                } else {
                  write_log("Deconvolution finalized")
                }
              }

              # How the run ended, for a page reloaded after it
              reactVars$final_state <- list(
                icon = sub("^#app-deconvolution_main-", "", final_icon),
                value = progress_pct,
                title = title,
                reset = TRUE,
                forward = TRUE,
                report = n_succeeded > 0
              )

              if (is_show_all(shiny$isolate(result_files_sel()))) {
                # "Show All" takes the browser seconds to draw: the run reads
                # as finished once it is on screen (input$spectrum_drawn)
                reactVars$pending_finish <- list(
                  title = title,
                  icon = final_icon
                )
                title <- "Loading Spectra ..."
                progress_drawing(TRUE)
              } else {
                hide(selector = "#app-deconvolution_main-processing")
                show(selector = final_icon)
              }
            }
          }

          updateProgressBar(
            session = session,
            id = ns("progressBar"),
            value = progress_pct,
            title = title
          )
        }
      })
    }

    #### show_run_results ----
    # The interface of a run: the picker's Sample Distribution, the spectrum
    # of the selection and the run's controls, drawn as `state` gives them
    # (deconvolution_results_ui()) - the state a run left them in, for a page
    # reloaded after a dropped connection. `run_params` are the run's
    # deconvolution settings, shown in the Parameters card.
    show_run_results <- function(run_params, state = NULL) {
      run_db_path <- run_db_file

      #### Sample Distribution click observer ----
      # A click on a done or failed sample's tile selects it, in the picker
      # too. The plate has its own plotly source, so clicks on the spectrum
      # never land here. Clicks are only read once the plate has been drawn:
      # event_data() on a source no rendered plot has registered yet warns
      # (deferred to the end of the flush, so it cannot be suppressed here).
      # A reactiveVal, unlike reactVars$heatmap_ready, triggers this once
      # rather than on every redraw, which would replay the last click.
      plate_shown <- shiny$reactiveVal(FALSE)
      set_run_observer(
        "heatmap_click",
        shiny$observeEvent(
          if (plate_shown()) event_data("plotly_click", source = "decon_plate"),
          {
            click <- event_data("plotly_click", source = "decon_plate")
            shiny$req(is.numeric(click$x), is.numeric(click$y))

            clicked_sample <- plate_sample_at(reactVars$plate, click$x, click$y)
            # Pending samples have nothing to show yet, and the one selected is
            # on screen: it would not be drawn again and lift the block
            shiny$req(
              length(clicked_sample) == 1,
              clicked_sample %in% picker_state$choices,
              !identical(clicked_sample, result_files_sel())
            )

            spectrum_busy(block = TRUE)
            result_files_sel(clicked_sample)
            updatePickerInput(
              session,
              "result_picker",
              selected = clicked_sample
            )
          }
        )
      )

      #### Sample Distribution selection highlight observer ----
      # Frames the selected sample's tile; "Show All" clears the frame
      set_run_observer(
        "heatmap_highlight",
        shiny$observe({
          sel <- result_files_sel()
          shiny$req(reactVars$heatmap_ready > 0L)

          shapes <- plate_highlight(
            shiny$isolate(reactVars$plate),
            if (!is.null(sel) && !is_show_all(sel)) ms_sample_base(sel)
          )
          # The relayout replaces all shapes, those of the colour key too
          if (identical(shiny$isolate(input$plate_color), "uniscore")) {
            shapes <- c(uniscore_bar(offset = 8), shapes)
          }

          delay(400, {
            plotlyProxy("heatmap", session) |>
              plotlyProxyInvoke("relayout", list(shapes = shapes))
          })
        })
      )

      #### Switch to running UI ----
      # The sidebar is hidden from here until Reset (main.scss). A class of the
      # page rather than bslib's collapsed state, which bslib gives up again
      # when the window gets narrow and wide (KIWI-140).
      runjs("document.body.classList.add('decon-run');")
      output$deconvolution_ui <- shiny$renderUI({
        deconvolution_results_ui(ns, state)
      })

      ### Render result spectrum
      # Drives the export buttons of the Spectrum card. It is reset at the start
      # of the render itself (see output$spectrum) rather than by a separate
      # observer on the selection: two observers invalidated by the same
      # change run in no guaranteed order, and when the reset ran after the
      # render's `TRUE` the buttons stayed disabled for a plot on screen.
      spectrum_ready <- shiny$reactiveVal(FALSE)

      # The Spectrum settings offer the Cubic/Planar switch for "Show All"
      # and the single-sample ones otherwise. They live in a popover that is
      # not in the DOM while closed, so the swap is a body class the stylesheet
      # keys on rather than hiding the inputs themselves.
      set_run_observer(
        "spectrum_settings_mode",
        shiny$observe({
          runjs(sprintf(
            "document.body.classList.toggle('decon-show-all', %s);",
            tolower(is_show_all())
          ))
        })
      )

      #### All spectra ("Show All") ----
      # Read once while the view is open; switching Cubic/Planar only redraws
      release_show_all()
      show_all_data <- function() {
        samples <- reactVars$show_all_samples
        shiny$req(length(samples) > 1)
        if (is.null(show_all_store$data)) {
          db <- run_db_path()
          show_all_store$data <- stats::setNames(
            lapply(samples, function(s) process_plot_data_db(db, s)),
            samples
          )
        }
        show_all_store$data
      }

      # Left for a single sample, or for another tab (the output is hidden)
      set_run_observer(
        "show_all_release",
        shiny$observe({
          hidden <- session$clientData[[
            paste0("output_", ns("spectrum"), "_hidden")
          ]]
          if (isTRUE(hidden) || !is_show_all()) {
            release_show_all()
          }
        })
      )

      # "Include in report" of the Spectrum card: the sample shown, or the
      # view of all spectra
      output$spectrum_report_toggle <- shiny$renderUI({
        sel <- result_files_sel()
        if (is_show_all(sel)) {
          report_toggle(
            ns,
            if (show_all_kind() == "Planar") "planar" else "cubic"
          )
        } else if (!is.null(sel)) {
          report_dialog$pick_toggle("samples", ms_sample_base(sel), TRUE)
        }
      })

      show_all_metrics <- shiny$reactive({
        samples <- reactVars$show_all_samples
        shiny$req(length(samples) > 1)
        summarise_decon_metrics(run_db_path(), samples)
      })

      # Show peaks is isolated: flipping it toggles the marker traces on the
      # figure already on screen (observer below) instead of rebuilding it.
      # Read here, a rebuild for any other reason starts from the current view.
      # Each view has a switch of its own: a single sample shows its peaks
      # unless switched off, "Show All" by default only for few spectra.
      show_peak_symbols <- function(all = FALSE) {
        shiny$isolate(
          if (all) show_all_symbols() else sample_symbols()
        )
      }

      # The peak markers are the figure's only marker traces (the lines are
      # "lines"), single sample and "Show All" alike. After the outputs
      # (priority), so a figure just redrawn with them is left alone.
      set_run_observer(
        "spectrum_symbols",
        shiny$observeEvent(
          list(sample_symbols(), show_all_symbols()),
          {
            show <- show_peak_symbols(is_show_all())
            shiny$req(!identical(show, drawn_symbols()))
            drawn_symbols(show)
            runjs(sprintf(
              paste0(
                "var gd = document.getElementById('%s');",
                "if (gd && gd.data) {",
                "  var idx = [];",
                "  gd.data.forEach(function(t, i) {",
                "    if (t.mode === 'markers') idx.push(i);",
                "  });",
                "  if (idx.length) kiwiShowPeakSymbols(gd, idx.map(function() { return %s; }), idx);",
                "}"
              ),
              ns("spectrum"),
              tolower(show)
            ))
          },
          ignoreInit = TRUE,
          priority = -1
        )
      )

      # Mass range and mass labels, isolated and applied to the figure on
      # screen for the same reason
      fit_mass_range <- function() {
        shiny$isolate(!isFALSE(input$spectrum_fit))
      }

      set_run_observer(
        "spectrum_fit",
        shiny$observeEvent(
          input$spectrum_fit,
          runjs(sprintf(
            "kiwiFitSpectrum('%s', %s);",
            ns("spectrum"),
            tolower(fit_mass_range())
          )),
          ignoreInit = TRUE
        )
      )

      set_run_observer(
        "spectrum_annotation",
        shiny$observeEvent(
          input$spectrum_annotation,
          {
            shiny$req(
              spectrum_ready(),
              !is_show_all(),
              !isTRUE(as.logical(input$toggle_result))
            )
            figure <- build_spectrum()
            shiny$req(figure)
            relayout_spectrum_marks(session, "spectrum", figure)
          },
          ignoreInit = TRUE
        )
      )

      all_spectra_plot <- function(theme = "light") {
        data <- show_all_data()
        data <- data[!vapply(data, is.null, logical(1))]
        shiny$req(length(data) > 0)
        samples <- names(data)

        plot <- multiple_spectra(
          results_list = NULL,
          samples = samples,
          cubic = show_all_kind() == "Cubic",
          # Same rule as the conversion results: the categorical colours
          # while they suffice, the sample ramp beyond
          color_cmp = stats::setNames(
            sample_colors(length(samples), theme),
            samples
          ),
          color_variable = "Samples",
          # (points per spectrum: multiple_spectra()'s budget for the figure)
          # With sample names this long a legend would take much of the plot.
          # The hover names every spectrum, and the cubic view's sample axis
          # does when the names are short.
          legend_show = FALSE,
          symbols_show = show_peak_symbols(all = TRUE),
          fit_range = fit_mass_range(),
          theme = theme,
          plot_data = data,
          uniscore = uniscore_colors()
        )

        # Plotly's default margins are for axes outside the plot area, which a
        # 3D scene draws inside its own. The browser sets how close the camera
        # gets, from the size of the card (static/js/deconvolution.js).
        if (!is.null(plot$x$layout$scene)) {
          plot$x$layout$margin <- list(
            t = 10,
            r = 10,
            # With the key of the UniScore colours, while it is shown
            b = if (show_peak_symbols(all = TRUE)) {
              plot$x$layout$meta$key_margin$shown %||% 10
            } else {
              10
            },
            l = 10
          )
          if (!is.null(plot$x$layout$meta$key_margin)) {
            plot$x$layout$meta$key_margin$hidden <- 10
          }
          plot$x$layout$meta$fit_scene <- TRUE
        }
        plot
      }

      #### Metrics and Parameters tables ----
      metric_rows <- function() {
        sel <- shiny$req(result_files_sel())
        rows <- if (is_show_all(sel)) {
          show_all_metrics()
        } else {
          read_decon_metrics(
            run_db_path(),
            ms_sample_base(sel),
            file.path(analysis_dest(), ms_result_dirname(sel))
          )
        }
        if (is.numeric(rows$Value)) {
          rows$Value <- format_metric(rows$Value)
        }
        names(rows) <- c(
          "Metric",
          if (is_show_all(sel)) {
            sprintf("Mean ± SD (n = %d)", length(reactVars$show_all_samples))
          } else {
            "Value"
          }
        )
        rows
      }

      param_rows <- function() {
        decon_param_rows(
          run_params,
          advanced = if (isFALSE(input$params_advanced)) "none" else "all"
        )
      }

      output$metrics_table <- renderDT(
        value_table(metric_rows(), empty = "No metrics for this sample"),
        server = FALSE
      )

      output$params_table <- renderDT(value_table(param_rows()), server = FALSE)

      setup_table_dl(
        input,
        output,
        session,
        "metrics",
        data_fn = metric_rows,
        filename_fn = function() {
          sel <- result_files_sel()
          paste0(
            get_session_prefix(),
            "_Metrics_",
            if (is_show_all(sel)) "All" else ms_sample_base(sel)
          )
        }
      )
      setup_table_dl(
        input,
        output,
        session,
        "params",
        data_fn = param_rows,
        filename_fn = function() paste0(get_session_prefix(), "_Parameters")
      )

      #### Spectrum of the selection ----
      # The selected sample's spectrum, or all spectra for "Show All". NULL
      # when there is no data for the sample.
      build_spectrum <- function(theme = "light") {
        sel <- result_files_sel()
        if (is_show_all(sel)) {
          return(all_spectra_plot(theme))
        }

        sel_base <- ms_sample_base(sel)
        result_dir <- file.path(analysis_dest(), ms_result_dirname(sel))
        db_sp <- run_db_path()
        is_raw_toggle <- isTRUE(as.logical(input$toggle_result))
        show_labels <- shiny$isolate(!isFALSE(input$spectrum_annotation))

        # Try DB first (works even when raw files were cleaned up), and fall
        # back to the file-based reader when it is not available (older runs)
        plot_data <- if (file.exists(db_sp)) {
          process_plot_data_db(db_sp, sel_base, raw = is_raw_toggle)
        }
        plot <- if (!is.null(plot_data)) {
          spectrum_plot(
            plot_data = plot_data,
            raw = is_raw_toggle,
            show_peak_labels = show_labels,
            show_mass_diff = FALSE,
            show_peak_symbols = show_peak_symbols(),
            fit_range = fit_mass_range(),
            uniscore = !is_raw_toggle && uniscore_colors(),
            theme = theme
          )
        } else if (dir.exists(result_dir)) {
          spectrum_plot(
            result_path = result_dir,
            raw = is_raw_toggle,
            show_peak_labels = show_labels,
            show_mass_diff = FALSE,
            show_peak_symbols = show_peak_symbols(),
            fit_range = fit_mass_range(),
            theme = theme
          )
        }

        plot
      }

      setup_plot_dl(
        input,
        output,
        session,
        "decon_spectrum",
        plot_id = "spectrum",
        build_fn = function(theme) {
          shiny$req(result_files_sel())
          plot <- build_spectrum(theme)
          shiny$req(plot)
          plot
        },
        filename_fn = function() paste0(get_session_prefix(), "_Spectrum"),
        available_fn = spectrum_ready
      )

      output$spectrum <- renderPlotly({
        spectrum_ready(FALSE)
        shiny$req(result_files_sel())

        # spectrum_container decides whether to mount this output at all --
        # a failed sample gets the failure message in its place instead
        # (see below). This is just a defensive backstop against a stale
        # binding rather than something expected to fire in normal use.
        db_sp <- run_db_path()
        shiny$req(
          is_show_all() ||
            !(file.exists(db_sp) &&
              ms_sample_base(result_files_sel()) %in%
                decon_failed_samples(db_sp))
        )

        # Lifted by the browser once drawn. The page is blocked meanwhile, so
        # that selecting samples quickly does not queue up spectra.
        spectrum_busy(block = TRUE)

        spectrum <- build_spectrum()
        drawn_symbols(show_peak_symbols(is_show_all()))
        spectrum_ready(TRUE)
        if (!is.null(spectrum)) {
          return(spectrum)
        }

        # Neither the DB nor the on-disk UniDec output had data to show.
        # For the raw m/z view this is expected when "Keep UniDec output files" was
        # off during deconvolution, since the raw files were never written
        # to disk. Surface a hint instead of leaving a blank plot.
        is_raw_toggle <- isTRUE(as.logical(input$toggle_result))
        hint_text <- if (is_raw_toggle) {
          if (!shiny$isolate(deconvolution_sidebar_vars$keep_raw_output())) {
            paste0(
              "No raw m/z spectrum available.<br>",
              "Enable \"Keep UniDec output files\" in the sidebar<br>before running ",
              "deconvolution to store raw spectra for this view."
            )
          } else {
            "No raw m/z spectrum available for this sample."
          }
        } else {
          "No spectrum data available for this sample."
        }

        plotly::plot_ly(type = "scatter", mode = "markers") |>
          plotly::layout(
            paper_bgcolor = "rgba(0,0,0,0)",
            plot_bgcolor = "rgba(0,0,0,0)",
            xaxis = list(visible = FALSE),
            yaxis = list(visible = FALSE),
            annotations = list(list(
              x = 0.5,
              y = 0.5,
              xref = "paper",
              yref = "paper",
              xanchor = "center",
              yanchor = "middle",
              text = hint_text,
              showarrow = FALSE,
              font = list(size = 14, color = "black")
            ))
          )
      })

      ### Failure state for the Spectrum card ----

      # current_failed_selection(): (sample, cause, detail) for whichever
      # sample is selected right now, or NULL if it did not fail ----
      # A single cheap SQLite read; called fresh wherever it's needed rather
      # than cached, so it always reflects what is currently selected.
      current_failed_selection <- function() {
        shiny$req(result_files_sel())
        if (is_show_all()) {
          return(NULL)
        }
        sel <- ms_sample_base(result_files_sel())
        db_fm <- run_db_path()
        if (!file.exists(db_fm) || !(sel %in% decon_failed_samples(db_fm))) {
          return(NULL)
        }
        list(sample = sel, info = decon_failure_detail(db_fm, sel))
      }

      # A failed sample draws no spectrum that would lift the block
      set_run_observer(
        "failed_unblock",
        shiny$observe({
          if (!is.null(current_failed_selection())) {
            spectrum_busy(FALSE)
          }
        })
      )

      #### Spectrum card: plot, or the failure message in its place ----
      # A failed sample's plotlyOutput is never mounted at all (rather than
      # mounted-but-blank with the message overlaid on top of it): plotly
      # builds its own layered DOM under the hood, and that layering was
      # swallowing clicks on the Copy button placed over it. Showing one or
      # the other as the card's only content sidesteps that entirely.
      set_run_observer(
        "copy_error",
        shiny$observeEvent(input$spectrum_copy_error, {
          current <- current_failed_selection()
          shiny$req(current)
          text <- paste(
            c(
              paste("Sample failed to deconvolute:", current$sample),
              if (!is.null(current$info)) current$info$cause,
              if (!is.null(current$info) && !is.null(current$info$detail)) {
                c("", current$info$detail)
              }
            ),
            collapse = "\n"
          )
          write_clip(text, allow_non_interactive = TRUE)
          runjs("alert('Error message copied to clipboard!');")
        })
      )

      output$spectrum_container <- shiny$renderUI({
        current <- current_failed_selection()
        if (is.null(current)) {
          return(withWaiter(plotlyOutput(ns("spectrum"), height = "100%")))
        }
        info <- current$info
        shiny$div(
          class = "d-flex flex-column align-items-center gap-2 m-auto p-3 text-center",
          shiny$div(class = "fw-bold", "Sample failed to deconvolute"),
          if (!is.null(info)) shiny$div(info$cause),
          if (!is.null(info) && !is.null(info$detail)) {
            shiny$tags$pre(class = "scroll-box", info$detail)
          },
          shiny$actionButton(
            ns("spectrum_copy_error"),
            "Copy",
            icon = shiny$icon("clipboard"),
            class = "btn-sm"
          )
        )
      })

      ### Render Sample Distribution ----
      # Drawn once the first sample is done or failed, and redrawn as samples
      # finish (peak counts) or fail (crosses). An all-pending plate has
      # nothing to show or click on.
      build_plate <- function(theme = "light") {
        plate_heatmap(
          reactVars$plate,
          peak_counts = reactVars$peak_counts,
          failed = reactVars$failed_samples,
          theme = theme,
          source = "decon_plate",
          color_by = input$plate_color %||% "peaks"
        )
      }

      setup_plot_dl(
        input,
        output,
        session,
        "plate",
        plot_id = "heatmap",
        build_fn = function(theme) {
          shiny$req(plate_shown())
          build_plate(theme)
        },
        filename_fn = function() {
          paste0(get_session_prefix(), "_Sample_Distribution")
        },
        available_fn = plate_shown
      )

      output$heatmap <- renderPlotly({
        plate <- reactVars$plate
        shiny$req(
          plate,
          nrow(reactVars$peak_counts) > 0 ||
            any(plate$tiles$sample %in% reactVars$failed_samples)
        )
        waiter_show(id = ns("heatmap"), html = spin_wave())
        on.exit(waiter_hide(id = ns("heatmap")))

        heatmap <- build_plate() |>
          event_register("plotly_click")

        # Signal the highlight observer to re-apply the selection frame, and
        # the click observer that the click event is registered now
        reactVars$heatmap_ready <- shiny$isolate(reactVars$heatmap_ready) + 1L
        plate_shown(TRUE)

        heatmap
      })
    }

    ### Event start deconvolution ----

    #### Confirmation modal ----
    shiny$observeEvent(input$deconvolute_start, {
      deconvolution_sidebar_vars$check_files()
      shiny$showModal(
        shiny$div(
          class = "deconvolute-modal",
          shiny$modalDialog(
            shiny$uiOutput(ns("message_ui")),
            shiny$uiOutput(ns("target_sel_ui")),
            shiny$uiOutput(ns("warning_ui")),
            shiny$uiOutput(ns("reader_ui")),
            shiny$uiOutput(ns("selector_ui")),
            title = "Start Deconvolution",
            easyClose = TRUE,
            footer = shiny$tagList(
              shiny$modalButton("Dismiss"),
              shiny$actionButton(
                ns("deconvolute_start_conf"),
                "Continue",
                class = "btn-primary"
              )
            )
          )
        )
      )
    })

    # Dynamic rendering of warnings for the start dialog.
    # Covers two cases:
    #   1. Stale UniDec output files in destination (keep_raw_output=TRUE only)
    #   2. Samples already present (done) in an existing analysis DB
    output$warning_ui <- shiny$renderUI({
      input$deconvolute_start
      reactVars$stale_unidec_output <- character(0)
      reactVars$overwrite <- character(0)

      dest_dir <- effective_dest() %||% deconvolution_sidebar_vars$targetpath()

      # ── Collect queried sample base names ──────────────────────────────────
      # Use target_selector_sel() (persisted) not input$target_selector which
      # may still be NULL while the picker inside the modal is rendering.
      dir_path_modal <- deconvolution_sidebar_vars$dir()
      raw_dirs_all <- if (is_ms_input(dir_path_modal)) {
        dir_path_modal
      } else {
        list_ms_inputs(dir_path_modal)
      }
      sample_bases <- if (
        isTRUE(deconvolution_sidebar_vars$use_config()) &&
          length(config_file())
      ) {
        samps <- config_file()[["Sample"]]
        samps <- samps[ms_sample_in(samps, raw_dirs_all)]
        ms_sample_base(samps)
      } else {
        sel <- target_selector_sel()
        bases <- if (length(sel) > 0) sel else basename(raw_dirs_all)
        ms_sample_base(bases)
      }
      if (length(sample_bases) == 0 || !nzchar(sample_bases[1])) {
        return(NULL)
      }

      warnings_list <- list()

      # ── Warning 1: stale UniDec output (only when keeping raw output) ──────
      if (
        !is.null(dest_dir) &&
          dir.exists(dest_dir) &&
          deconvolution_sidebar_vars$keep_raw_output()
      ) {
        stale <- character(0)
        for (s in sample_bases) {
          txt <- file.path(dest_dir, paste0(s, "_rawdata.txt"))
          udir <- file.path(dest_dir, paste0(s, "_rawdata_unidecfiles"))
          if (file.exists(txt)) {
            stale <- c(stale, txt)
          }
          if (dir.exists(udir)) stale <- c(stale, udir)
        }
        if (length(stale) > 0) {
          reactVars$stale_unidec_output <- stale
          n_aff <- length(unique(
            gsub("(_rawdata\\.txt|_rawdata_unidecfiles)$", "", basename(stale))
          ))
          warnings_list <- c(
            warnings_list,
            list(status_line(
              "warn",
              shiny$tags$b(n_aff),
              "sample(s) have leftover UniDec output in the output path.",
              "Continuing will delete these files before reprocessing."
            ))
          )
        }
      }

      # ── Warning 2: samples already done in the existing DB ─────────────────
      db_path_chk <- if (
        !is.null(dest_dir) &&
          is.null(analysis_name_problem(analysis_name()))
      ) {
        file.path(dest_dir, paste0(analysis_name(), ".db"))
      } else {
        NULL
      }

      if (!is.null(db_path_chk) && file.exists(db_path_chk)) {
        warnings_list <- c(
          warnings_list,
          list(status_line(
            "warn",
            "Results are added to the existing database",
            shiny$tags$b(basename(db_path_chk))
          ))
        )
        done_samples <- tryCatch(
          {
            con_w <- DBI::dbConnect(
              RSQLite::SQLite(),
              db_path_chk,
              flags = RSQLite::SQLITE_RO
            )
            on.exit(DBI::dbDisconnect(con_w), add = TRUE)
            if (DBI::dbExistsTable(con_w, "status")) {
              DBI::dbGetQuery(
                con_w,
                "SELECT sample FROM status WHERE state = 'done'"
              )$sample
            } else {
              character(0)
            }
          },
          error = function(e) character(0)
        )

        dup_bases <- intersect(sample_bases, done_samples)
        if (length(dup_bases) > 0) {
          reactVars$overwrite <- dup_bases
          warnings_list <- c(
            warnings_list,
            list(status_line(
              "warn",
              shiny$tags$b(length(dup_bases)),
              "sample(s) already in it. Please choose how to proceed:"
            ))
          )
        }
      }

      # ── Warning 3: sample cap of an analysis database ──────────────────────
      cap_msg <- sample_cap_message(planned_db_samples())
      if (!is.null(cap_msg)) {
        warnings_list <- c(
          list(status_line("err", shiny$HTML(cap_msg))),
          warnings_list
        )
      }

      # ── Warning 4: two inputs under one sample name ────────────────────────
      dup_msg <- duplicate_sample_message(planned_inputs())
      if (!is.null(dup_msg)) {
        warnings_list <- c(
          list(status_line("err", shiny$HTML(dup_msg))),
          warnings_list
        )
      }

      if (length(warnings_list) == 0) {
        return(NULL)
      }
      shiny$tagList(warnings_list)
    })

    # Vendor files are read with the converter KiwiMS ships. Where that one is
    # missing or blocked, the user's own ProteoWizard does it, and this guides
    # through its set-up. The vendors' licences are accepted on ProteoWizard's
    # page and in its installer, by the user. Looks again every few seconds
    # while the dialog is open, so the run can go on without a restart.
    no_converter <- shiny$reactiveVal(FALSE)
    output$reader_ui <- shiny$renderUI({
      input$deconvolute_start
      missing <- converter_missing(planned_inputs())
      no_converter(missing)
      if (!missing) {
        return(NULL)
      }
      shiny$invalidateLater(3000)
      problem <- find_msconvert()$problem
      shiny$div(
        class = "converter-setup",
        shiny$p(
          shiny$icon(
            "circle-xmark",
            style = "color:#ff5a23; margin-right:10px;"
          ),
          shiny$tags$b("One more program is needed to read these files."),
          "The free ProteoWizard converts vendor files for KiwiMS.",
          if (nzchar(problem)) problem
        ),
        shiny$tags$ol(
          shiny$tags$li(
            shiny$tags$a(
              "Open ProteoWizard's download page",
              href = "https://www.proteowizard.org/download.html",
              target = "_blank", rel = "noopener", .noWS = "after"
            ),
            ", read and accept the vendors' licences there and download the",
            "Windows installer that includes .NET."
          ),
          shiny$tags$li("Run the installer."),
          shiny$tags$li(
            "Come back here. KiwiMS notices the installation by itself."
          )
        )
      )
    })

    # Skip/Overwrite radio buttons — shown when duplicate DB samples are detected
    output$selector_ui <- shiny$renderUI({
      input$deconvolute_start
      if (length(reactVars$overwrite) == 0) {
        return(NULL)
      }
      shiny$radioButtons(
        ns("decon_select"),
        "",
        choices = c("Skip Samples", "Overwrite Samples"),
        selected = "Skip Samples"
      )
    })

    # Persist the user's overwrite/skip choice
    shiny$observe({
      if (!is.null(input$decon_select)) {
        reactVars$duplicated <- input$decon_select
      }
    })

    # Dynamic rendering of message with info for selected files
    output$message_ui <- shiny$renderUI({
      input$deconvolute_start
      enable(selector = "#app-deconvolution_main-deconvolute_start_conf")

      make_details <- function(label, items) {
        shiny$tags$details(
          class = "small",
          shiny$tags$summary(label),
          shiny$tags$pre(class = "scroll-box", paste(items, collapse = "\n"))
        )
      }

      title <- function(text) shiny$p(shiny$tags$b(text))

      message <- NULL

      if (deconvolution_sidebar_vars$selected() == "folder") {
        dir_path_msg <- deconvolution_sidebar_vars$dir()
        raw_dirs <- if (is_ms_input(dir_path_msg)) {
          dir_path_msg
        } else {
          list_ms_inputs(dir_path_msg)
        }

        if (
          isTRUE(deconvolution_sidebar_vars$use_config()) &&
            length(config_file())
        ) {
          presence <- ms_sample_in(config_file()[["Sample"]], raw_dirs)
          extras <- basename(raw_dirs)[
            !ms_sample_in(raw_dirs, config_file()[["Sample"]])
          ]

          if (!any(presence) || any(duplicated(config_file()[["Sample"]]))) {
            disable(selector = "#app-deconvolution_main-deconvolute_start_conf")
          }

          message <- shiny$tagList(
            title("Multiple target file(s) selected"),
            if (!any(presence)) {
              status_line(
                "warn",
                "None of the sample(s) present in the config file can be found",
                "in the selected folder."
              )
            } else {
              shiny$p(
                shiny$tags$b(sum(presence)),
                "sample(s) present in the config file are queried for",
                "deconvolution."
              )
            },
            if (any(presence) && !all(presence)) {
              shiny$tagList(
                status_line(
                  "warn",
                  shiny$tags$b(sum(!presence)),
                  "of the samples specified in the config file are",
                  shiny$tags$b("NOT"),
                  "present in the selected folder."
                ),
                make_details(
                  "View missing sample(s)",
                  config_file()[["Sample"]][!presence]
                )
              )
            },
            if (length(extras) > 0) {
              shiny$tagList(
                status_line(
                  "warn",
                  shiny$tags$b(length(extras)),
                  "sample(s) present in the selected folder are",
                  shiny$tags$b("NOT"),
                  "in the experiment config and will not be deconvoluted."
                ),
                make_details("View unqueued sample(s)", extras)
              )
            }
          )
        } else {
          dir_path_msg <- deconvolution_sidebar_vars$dir()
          if (is_ms_input(dir_path_msg)) {
            message <- shiny$tagList(
              title("Single target file selected"),
              shiny$p(
                shiny$span(class = "text-break", basename(dir_path_msg)),
                "is queried for deconvolution."
              )
            )
          } else {
            num_targets <- length(input$target_selector) %||% 0

            if (num_targets == 0) {
              disable(
                selector = "#app-deconvolution_main-deconvolute_start_conf"
              )
            }

            message <- shiny$tagList(
              title("Multiple target file(s) selected"),
              shiny$p(
                shiny$tags$b(num_targets),
                "raw file(s) in the selected directory are currently queried",
                "for deconvolution. If you wish to process only a subset",
                "select the respective target files."
              )
            )
          }
        }
      }

      # Over the sample cap: Continue stays disabled, the red line of the
      # warnings below says why. Decided here, after the enable() above, so
      # the two never race; re-evaluated on every change of the selection.
      if (!is.null(sample_cap_message(planned_db_samples()))) {
        disable(selector = "#app-deconvolution_main-deconvolute_start_conf")
      }
      # Same for two inputs sharing a sample name (red line in the warnings)
      if (!is.null(duplicate_sample_message(planned_inputs()))) {
        disable(selector = "#app-deconvolution_main-deconvolute_start_conf")
      }
      # And for vendor files without a converter (see reader_ui)
      if (no_converter()) {
        disable(selector = "#app-deconvolution_main-deconvolute_start_conf")
      }

      return(message)
    })

    # Dynamic rendering of target file selector
    output$target_sel_ui <- shiny$renderUI({
      input$deconvolute_start

      picker <- NULL

      dir_sel <- deconvolution_sidebar_vars$dir()
      is_raw_itself <- is_ms_input(dir_sel)

      if (
        !is_raw_itself &&
          deconvolution_sidebar_vars$selected() == "folder" &&
          (isFALSE(deconvolution_sidebar_vars$use_config()) ||
            length(config_file()) == 0)
      ) {
        files <- basename(list_ms_inputs(dir_sel))
        picker <- shiny$div(
          class = "kiwi-file-selector",
          shiny$div(
            class = "d-flex gap-2 mb-1",
            shiny$actionButton(
              ns("target_select_all"),
              "Select All",
              class = "btn-sm w-100"
            ),
            shiny$actionButton(
              ns("target_deselect_all"),
              "Deselect All",
              class = "btn-sm w-100"
            )
          ),
          shiny$div(
            class = "kiwi-file-list",
            shiny$checkboxGroupInput(
              ns("target_selector"),
              NULL,
              choices = files,
              selected = files
            )
          ),
          # Mouse and keyboard handling lives in static/js/deconvolution.js
          shiny$div(
            class = "shortcut-bar",
            shortcut(
              key("Shift"),
              " + ",
              key("Click"),
              " / ",
              key("Drag"),
              " Range"
            ),
            shortcut(key("↑"), key("↓"), " Move"),
            shortcut(key("Shift"), " + ", key("↑"), key("↓"), " Extend"),
            shortcut(key("Enter"), " Toggle"),
            shortcut(key("Ctrl"), " + ", key("A"), " All / None")
          )
        )
      } else if (
        !is_raw_itself &&
          deconvolution_sidebar_vars$selected() == "folder" &&
          isTRUE(deconvolution_sidebar_vars$use_config()) &&
          length(config_file())
      ) {
        # Config decides the targets: list the queued files read-only
        raw_dirs <- list_ms_inputs(dir_sel)
        queued <- basename(raw_dirs)[
          ms_sample_in(raw_dirs, config_file()[["Sample"]])
        ]
        if (length(queued) > 0) {
          picker <- shiny$div(
            class = "kiwi-file-selector",
            shiny$div(
              class = "kiwi-file-list",
              lapply(queued, function(f) {
                shiny$div(class = "kiwi-file-item", f)
              })
            )
          )
        }
      }

      return(picker)
    })

    shiny$observeEvent(input$target_select_all, {
      dir_sel <- deconvolution_sidebar_vars$dir()
      files <- basename(list_ms_inputs(dir_sel))
      shiny$updateCheckboxGroupInput(
        session,
        "target_selector",
        selected = files
      )
    })

    shiny$observeEvent(input$target_deselect_all, {
      shiny$updateCheckboxGroupInput(
        session,
        "target_selector",
        selected = character(0)
      )
    })

    #### Deconvolution start ----
    shiny$observeEvent(input$deconvolute_start_conf, {
      deconvolution_sidebar_vars$check_files()
      # Hard cap. Continue is disabled over the cap (see message_ui); this is
      # the safety net should it ever be pressed anyway. The dialog stays open
      # and its red line says why, so no toast (it would sit behind the dialog).
      if (!is.null(sample_cap_message(planned_db_samples()))) {
        write_log("Deconvolution refused - sample cap exceeded", level = "WARN")
        return(NULL)
      }
      if (!is.null(duplicate_sample_message(planned_inputs()))) {
        write_log(
          "Deconvolution refused - duplicate sample names",
          level = "WARN"
        )
        return(NULL)
      }
      # Start is disabled for such a name, too
      if (!is.null(analysis_name_problem(analysis_name()))) {
        write_log(
          "Deconvolution refused - invalid analysis name",
          level = "WARN"
        )
        return(NULL)
      }
      if (converter_missing(planned_inputs())) {
        write_log("Deconvolution refused - no converter for vendor files", level = "WARN")
        return(NULL)
      }

      # Reset modal and previous processes
      shiny$removeModal()
      reset_progress()

      # Show that setup is underway (reset_progress already cleared to "Ready";
      # this immediately reflects the new run phase before the observer fires).
      updateProgressBar(
        session = session,
        id = ns("progressBar"),
        value = 0,
        title = "Setting up ..."
      )

      # Lock in analysis destination (sidebar path — no subfolder created)
      analysis_dest(effective_dest())
      run_name(analysis_name())

      # Snapshot the inputs this run was started with. Everything rendered or
      # polled for this run reads the snapshot: reading config_file() and the
      # sidebar reactively re-rendered the whole running interface (progress,
      # heatmap, buttons) whenever a different config was loaded afterwards.
      run_config <- config_file()
      run_use_config <- isTRUE(deconvolution_sidebar_vars$use_config())
      run_selected <- deconvolution_sidebar_vars$selected()

      write_log("Deconvolution initiated")

      # UI changes
      block_page(TRUE)

      ##### Deconvolution init and mode ----
      if (run_selected == "folder") {
        dir_path <- deconvolution_sidebar_vars$dir()
        if (is_ms_input(dir_path)) {
          raw_dirs <- dir_path
        } else {
          raw_dirs <- list_ms_inputs(dir_path)
        }

        if (
          run_use_config &&
            length(run_config)
        ) {
          write_log("Multiple target deconvolution mode (with config file)")

          sample_names <- run_config[["Sample"]]
          raw_dirs <- raw_dirs[ms_sample_in(raw_dirs, sample_names)]
        } else if (is_ms_input(dir_path)) {
          write_log("Single target deconvolution mode")
        } else {
          write_log("Multiple target deconvolution mode (no config file)")

          raw_dirs <- raw_dirs[basename(raw_dirs) %in% target_selector_sel()]
        }

        write_log(paste(
          length(raw_dirs),
          "targets. Directory:",
          dirname(raw_dirs[1])
        ))
      }
      # The run's database as the start interface showed it, before the run
      # creates it
      write_log(paste0(
        "Result database: ",
        normalizePath(run_db_file(), winslash = "\\", mustWork = FALSE),
        if (file.exists(run_db_file())) {
          " (extends the existing analysis)"
        } else {
          " (new analysis)"
        }
      ))

      # Handle duplicate samples already present (done) in an existing DB
      if (length(reactVars$overwrite) > 0) {
        choice <- reactVars$duplicated %||% "Skip Samples"
        if (choice == "Skip Samples") {
          # Remove already-done samples from the queue
          raw_dirs <- raw_dirs[
            !ms_sample_base(basename(raw_dirs)) %in%
              reactVars$overwrite
          ]
          write_log(paste(
            "Skipping",
            length(reactVars$overwrite),
            "already-processed sample(s)"
          ))
          if (length(raw_dirs) == 0) {
            shiny$showNotification(
              "All selected samples are already processed — nothing to do.",
              type = "warning",
              duration = 5
            )
            block_page(FALSE)
            reset_progress()
            return()
          }
        } else {
          write_log(paste(
            "Overwriting",
            length(reactVars$overwrite),
            "already-processed sample(s)"
          ))
          # The worker's DB init deletes status + per-sample data rows for
          # these samples before reprocessing, so no additional cleanup needed here.
        }
      }

      # Delete stale UniDec output (txt + unidecfiles dirs) that would cause
      # stale files to be mistaken for this run's output.
      # Done here — after skip filtering — so files are only deleted for
      # samples that will actually be processed (never when all are skipped).
      stale_all <- reactVars$stale_unidec_output
      if (length(stale_all) > 0) {
        active_bases <- ms_sample_base(basename(raw_dirs))
        stale_active <- stale_all[
          gsub(
            "(_rawdata\\.txt|_rawdata_unidecfiles)$",
            "",
            basename(stale_all)
          ) %in%
            active_bases
        ]
        if (length(stale_active) > 0) {
          for (path in stale_active) {
            if (dir.exists(path)) {
              unlink(path, recursive = TRUE)
            } else if (file.exists(path)) {
              file.remove(path)
            }
          }
          write_log(paste(
            "Deleted",
            length(stale_active),
            "stale UniDec output file(s) before reprocessing"
          ))
        }
        reactVars$stale_unidec_output <- character(0)
      }

      # Sample Distribution: the queued samples, on the config's wells when it gives
      # every one of them a well, in queue order otherwise (plate_layout())
      reactVars$sample_names <- ms_sample_base(basename(raw_dirs))
      run_wells <- if (
        run_use_config &&
          length(run_config) &&
          all(c("Sample", "Well") %in% names(run_config))
      ) {
        # "Plate:A1" -> "A1"
        cfg_wells <- gsub(",", "", sub("^.*:", "", run_config[["Well"]]))
        cfg_wells[match(
          reactVars$sample_names,
          ms_sample_base(run_config[["Sample"]])
        )]
      }
      reactVars$plate <- plate_layout(reactVars$sample_names, run_wells)

      # Render disabled results picker
      output$result_picker_ui <- shiny$renderUI(disabled(result_picker("")))

      # Initialization variables
      reactVars$is_running <- TRUE
      reactVars$started_at <- Sys.time()
      reactVars$engine_ready <- FALSE
      reactVars$catch_error <- FALSE
      reactVars$expected_files <- length(raw_dirs)
      reactVars$initial_file_count <- 0L # the progress poll already scopes to raw_dirs

      #### Start computation ----

      # save config parameter
      dir.create(temp, showWarnings = FALSE, recursive = TRUE)
      config <- list(
        params = data.frame(
          startz = input$startz,
          endz = input$endz,
          minmz = input$minmz,
          maxmz = input$maxmz,
          masslb = input$masslb,
          massub = input$massub,
          massbins = input$massbins,
          peakthresh = input$peakthresh,
          peakwindow = input$peakwindow,
          peaknorm = input$peaknorm,
          # Blank bounds stay NA (open window); NULL would break data.frame().
          time_start = input$time_start %||% NA_real_,
          time_end = input$time_end %||% NA_real_,
          # The configuration this run imports, "" for UniDec's defaults; its
          # name and the further parameters changed are for the results
          conf_file = run_conf(unidec_conf()$lines, unidec(), temp),
          conf_name = unidec_conf()$name %||% "",
          unidec = paste(
            names(changed_values(unidec())),
            changed_values(unidec()),
            collapse = "\n"
          )
        ),
        dirs = raw_dirs,
        selected = run_selected
      )
      # The same for every spectrum of this run (Spectrum card's Parameters)
      run_params <- config$params

      # Place config parameter in temporary file
      config_path <- file.path(temp, "config.rds")
      saveRDS(config, config_path)

      # Output of the run, in the session's log folder: one file per run, so a
      # later run keeps an earlier one's
      run_stamp <- format(Sys.time(), "%H%M%S")
      output_path <- file.path(
        get_session_dir(),
        paste0("deconvolution_", run_stamp, ".log")
      )
      dir.create(dirname(output_path), showWarnings = FALSE, recursive = TRUE)
      file.create(output_path)
      reactVars$decon_process_out <- output_path
      write("", reactVars$decon_process_out)

      # Pre-clear stale DB state before spawning the worker to eliminate race
      # conditions where the progress observer fires before the worker has had
      # time to initialise the DB:
      #   1. Drop 'completed' sentinel — prevents immediate "Finalized!" flash.
      #   2. Delete status rows for the samples being processed — prevents a
      #      100% progress / "Saving Results" flash when old done records exist.
      tryCatch(
        {
          decon_clear_previous(
            run_db_file(),
            ms_sample_base(basename(raw_dirs))
          )
        },
        error = function(e) {
          message(
            "Warning: could not pre-clear DB state before worker start: ",
            e$message
          )
        }
      )

      # Launch external deconvolution process
      updateProgressBar(
        session = session,
        id = ns("progressBar"),
        value = 0,
        title = "Launching worker ..."
      )
      tryCatch(
        {
          rscript_path <- Sys.getenv("KIWIMS_RSCRIPT")
          if (!nzchar(rscript_path) || !file.exists(rscript_path)) {
            rscript_path <- file.path(R.home("bin"), "Rscript.exe")
          }
          message("Launching subprocess: ", rscript_path)

          # Store pre-launch diagnostics in a reactive variable so they survive
          # processx truncating the log file when the subprocess starts.
          reactVars$decon_prelaunch_info <- paste(
            c(
              sprintf(
                "[%s] === Deconvolution subprocess launch ===",
                format(Sys.time(), "%H:%M:%S")
              ),
              sprintf("  Rscript          : %s", rscript_path),
              sprintf(
                "  R_HOME           : %s",
                Sys.getenv("R_HOME", unset = "(not set)")
              ),
              sprintf(
                "  KIWIMS_RSCRIPT   : %s",
                Sys.getenv("KIWIMS_RSCRIPT", unset = "(not set)")
              ),
              sprintf("  Working dir      : %s", getwd()),
              "---"
            ),
            collapse = "\n"
          )

          rx_process <- process$new(
            rscript_path,
            args = c(
              "app/logic/deconvolution_execute.R",
              temp,
              log_path,
              getwd(),
              analysis_dest(),
              Sys.getenv("KIWIMS_DEV_MODE"),
              file.path(
                analysis_dest(),
                paste0(run_name(), ".db")
              ),
              as.character(deconvolution_sidebar_vars$keep_raw_output())
            ),
            # "2>&1" shares stdout's handle. Naming the same file for both
            # opened it twice, each handle with its own write position, so
            # stdout and stderr overwrote each other and the log came out
            # scrambled.
            stdout = reactVars$decon_process_out,
            stderr = "2>&1",
            # Where the process reads its own output back from
            # (deconvolution_execute.R)
            env = c(
              "current",
              KIWIMS_DECON_OUTPUT = reactVars$decon_process_out
            )
          )
        },
        error = function(e) {
          # Activate error catching variable
          reactVars$catch_error <- TRUE

          # Stop spinner for spectrum and heatmap plot
          waiter_hide(id = ns("heatmap"))
          waiter_hide(id = ns("spectrum"))

          error_msg <- paste("Failed to start deconvolution:", e$message)
          write_log(error_msg, level = "ERROR")

          # Show error notification
          shiny$showNotification(
            error_msg,
            type = "error",
            duration = 5
          )
        }
      )

      # Abort deconvolution if process initiation fails
      if (reactVars$catch_error == TRUE) {
        # Reset reactive error catch variable
        reactVars$catch_error <- FALSE

        # Set reactive status variables
        reactVars$is_running <- FALSE

        # End mouse pointer blocking overlay
        block_page(FALSE)

        # Stop execution of following expressions
        return()
      }

      # Track process metadata in reactive variable
      decon_process_data(rx_process)

      # The run for a page reloaded while it runs or after (session_restore.R),
      # and for KiwiMS to end when it closes (stop_active_runs())
      run_record(list(
        raw_dirs = raw_dirs,
        run_selected = run_selected,
        run_params = run_params,
        config_dir = temp
      ))
      register_active_run(rx_process, run_db_file())

      # Follow the process, and show its results as they come
      attach_run(raw_dirs, run_selected)

      # Log deconvolution initiation parameter
      write_log("Deconvolution started")
      formatted_params <- apply(config$params, 1, function(row) {
        paste(names(config$params), row, sep = " = ", collapse = " | ")
      })
      write_log(paste(
        "Deconvolution parameters:\n",
        paste(formatted_params, collapse = "\n")
      ))

      show_run_results(run_params)

      # Render status spinner icon
      delay(1000, show(selector = "#app-deconvolution_main-processing"))

      # Unblock mouse pointer
      block_page(FALSE)
    })

    ### Event spectrum drawn ----
    # Completes the finish of a run held back while "Show All" was drawn
    shiny$observeEvent(input$spectrum_drawn, {
      finish <- reactVars$pending_finish
      shiny$req(finish)
      reactVars$pending_finish <- NULL

      progress_drawing(FALSE)
      hide(selector = "#app-deconvolution_main-processing")
      show(selector = finish$icon)
      updateProgressBar(
        session = session,
        id = ns("progressBar"),
        value = 100,
        title = finish$title
      )
    })

    ### Event end/reset deconvolution ----
    shiny$observeEvent(input$deconvolute_end, {
      if (reactVars$is_running) {
        shiny$showModal(shiny$modalDialog(
          "Are you sure you want to cancel the deconvolution?",
          title = "Abort Deconvolution",
          easyClose = TRUE,
          footer = shiny$tagList(
            shiny$modalButton("Dismiss"),
            shiny$actionButton(
              ns("deconvolute_end_conf"),
              "Abort",
              class = "btn-primary"
            )
          )
        ))
      } else {
        # Block mouse pointer
        block_page(TRUE)

        # Hide status indication spinners
        hide(selector = "#app-deconvolution_main-processing")
        hide(selector = "#app-deconvolution_main-processing_stop")
        hide(selector = "#app-deconvolution_main-processing_fin")

        # Stop observers
        if (!is.null(reactVars$progress_observer)) {
          reactVars$progress_observer$destroy()
        }
        if (!is.null(reactVars$process_observer)) {
          reactVars$process_observer$destroy()
        }
        if (!is.null(reactVars$results_observer)) {
          reactVars$results_observer$destroy()
        }

        cleanup_wal(file.path(
          analysis_dest(),
          paste0(run_name(), ".db")
        ))

        # Reset reactive status variables
        reset_progress()

        # Null dynamic UI
        output$heatmap <- NULL

        # Switch back to initiation UI
        output$deconvolution_ui <- shiny$renderUI({
          active_settings_profile_changed()
          deconvolution_init_ui(
            ns,
            values = shiny$isolate(session_params()),
            unidec = shiny$isolate(unidec())
          )
        })

        # Unblock mouse pointer
        block_page(FALSE)

        # Show the sidebar again
        runjs("document.body.classList.remove('decon-run');")

        # Signal sidebar module to reevaluate
        reset_button(reset_button() + 1)

        write_log("Deconvolution resetted")
      }
    })

    # Manually cancelled deconvolution
    shiny$observeEvent(input$deconvolute_end_conf, {
      # Kill system process
      proc <- decon_process_data()
      if (!is.null(proc) && proc$is_alive()) {
        proc$kill_tree()
        Sys.sleep(0.75) # let OS release file handles before connecting
      }

      cleanup_wal(file.path(
        analysis_dest(),
        paste0(run_name(), ".db")
      ))

      # Update progress bar to show cancellation
      updateProgressBar(
        session = session,
        id = ns("progressBar"),
        value = 0,
        title = "Processing aborted"
      )
      reactVars$final_state <- list(
        icon = "processing_stop",
        value = 0,
        title = "Processing aborted",
        reset = TRUE
      )
      if (isTRUE(reactVars$init_hint_shown)) {
        init_hint(FALSE)
      }

      # Change spinner icons to stop
      hide(selector = "#app-deconvolution_main-processing")
      show(selector = "#app-deconvolution_main-processing_stop")

      # Update button to show "Reset"
      shiny$updateActionButton(
        session,
        "deconvolute_end",
        label = "Reset",
        icon = shiny$icon("repeat")
      )

      # Stop observers
      if (!is.null(reactVars$progress_observer)) {
        reactVars$progress_observer$destroy()
      }
      if (!is.null(reactVars$results_observer)) {
        reactVars$results_observer$destroy()
      }
      if (!is.null(reactVars$process_observer)) {
        reactVars$process_observer$destroy()
      }

      # Set reactive status variable "is_running" to FALSE
      reactVars$is_running <- FALSE

      # Remove modal dialogue window
      shiny$removeModal()

      # Stop spinner for spectrum and heatmap plot
      waiter_hide(id = ns("spectrum"))
      waiter_hide(id = ns("heatmap"))

      write_log(paste(
        "Deconvolution cancelled with",
        reactVars$completed_files,
        "out of",
        reactVars$expected_files,
        "target(s) completed"
      ))
    })

    ### Logging events  ----

    #### Show Log ----
    shiny$observeEvent(input$show_log, {
      # Reads what the run has added since the last poll, not the whole log
      follow_log <- decon_log_reader()
      drawn <- FALSE

      output$logtext <- shiny$renderText({
        shiny$invalidateLater(2000)

        file_content <- if (
          !is.null(reactVars$decon_process_out) &&
            file.exists(reactVars$decon_process_out)
        ) {
          log <- follow_log(reactVars$decon_process_out)
          # Nothing new: keep the text on screen rather than sending it again
          shiny$req(log$changed || !drawn, cancelOutput = TRUE)
          drawn <<- TRUE
          log$text
        } else {
          "(log file not found)"
        }

        prelaunch <- reactVars$decon_prelaunch_info
        reactVars$deconvolution_log <- if (
          !is.null(prelaunch) && nzchar(prelaunch)
        ) {
          paste0(prelaunch, "\n", file_content)
        } else {
          file_content
        }

        reactVars$deconvolution_log
      })

      shiny$showModal(shiny$modalDialog(
        shiny$verbatimTextOutput(ns("logtext")),
        title = "Deconvolution Output",
        size = "l",
        easyClose = TRUE,
        footer = shiny$tagList(
          shiny$modalButton("Dismiss"),
          shiny$actionButton(
            ns("copy_deconvolution_log"),
            "Clip",
            icon = shiny$icon("clipboard")
          ),
          shiny$downloadButton(
            ns("save_deconvolution_log"),
            "Save",
            class = "btn-primary"
          )
        )
      ))

      # Once the dialog is on the page
      delay(
        500,
        runjs(sprintf("App.smartScroll('%s')", ns("logtext")))
      )
    })

    #### Save log ----
    output$save_deconvolution_log <- shiny$downloadHandler(
      filename = function() {
        paste0("deconvolution_SESSION", get_session_id(), ".txt")
      },
      content = function(file) {
        file.copy(reactVars$decon_process_out, file)
      }
    )

    #### Clip log ----
    shiny$observeEvent(input$copy_deconvolution_log, {
      shiny$req(reactVars$deconvolution_log)

      runjs("alert('Log copied to clipboard!');")
      write_clip(reactVars$deconvolution_log, allow_non_interactive = TRUE)
    })

    # Event continue to protein conversion
    shiny$observeEvent(input$forward_deconvolution, {
      # Return result file path as module output
      reactVars$continue_conversion <- file.path(
        analysis_dest(),
        paste0(run_name(), ".db")
      )

      # Disable continuation/forward button
      disable("forward_deconvolution")
    })

    # Event continuation and overwrite present sample table cancelled
    shiny::observeEvent(conversion_main_vars$cancel_continuation(), {
      # Reenable continuiation/forward button
      enable("forward_deconvolution")

      # Set "continue_conversion" reactive variable back to NULL
      reactVars$continue_conversion <- NULL
    })

    ### Help modals ----
    bind_help(input, deconvolution_help)

    ### State for a reloaded page ----
    # What a page reloaded after a dropped connection (or F5) needs to take
    # the run up again (session_restore.R): the run with its process, held by
    # reference, and how far it got
    park <- function() {
      shiny$isolate({
        record <- run_record()
        if (is.null(record)) {
          return(NULL)
        }
        proc <- decon_process_data()
        list(
          # Also when the process has just ended: the page that takes over
          # then follows it to its end, finished or failed
          running = isTRUE(reactVars$is_running) && !is.null(proc),
          analysis_dest = analysis_dest(),
          run_name = run_name(),
          record = record,
          proc = proc,
          vars = shiny$reactiveValuesToList(reactVars)[c(
            "sample_names",
            "plate",
            "failed_samples",
            "expected_files",
            "completed_files",
            "initial_file_count",
            "current_total_files",
            "started_at",
            "engine_ready",
            "continue_conversion",
            "final_state",
            "decon_process_out",
            "decon_prelaunch_info"
          )],
          selected = result_files_sel()
        )
      })
    }

    # A run parked by the page this one replaces: its interface, drawn as the
    # run left it, and the process followed again if it still runs
    if (!is.null(restore$record)) {
      analysis_dest(restore$analysis_dest)
      run_name(restore$run_name)
      run_record(restore$record)
      for (field in names(restore$vars)) {
        reactVars[[field]] <- restore$vars[[field]]
      }
      result_files_sel(restore$selected)
      reactVars$last_check <- Sys.time()
      reactVars$results_last_check <- Sys.time() - 60

      if (isTRUE(restore$running)) {
        write_log("Deconvolution taken up again after the page reloaded")
        reactVars$is_running <- TRUE
        decon_process_data(restore$proc)
        show_run_results(
          restore$record$run_params,
          state = list(
            icon = "processing",
            value = min(
              100,
              round(
                100 *
                  restore$vars$completed_files /
                  max(1, restore$vars$expected_files)
              )
            ),
            title = "Processing Files ..."
          )
        )
        # Once the interface is on its way to the page: the update of a run
        # that ended during the reload is sent once, and was lost before it
        session$onFlushed(function() {
          shiny$isolate(
            attach_run(restore$record$raw_dirs, restore$record$run_selected)
          )
        })
        refresh_results(keep = TRUE)
      } else {
        reactVars$is_running <- FALSE
        state <- restore$vars$final_state
        # Conversion stays disabled once the results went on to it
        state$forward <- isTRUE(state$forward) &&
          is.null(restore$vars$continue_conversion)
        show_run_results(restore$record$run_params, state = state)
        refresh_results(
          final = isTRUE(
            state$icon %in% c("processing_fin", "processing_error")
          ),
          keep = TRUE
        )
      }
    }

    return(
      shiny::reactiveValues(
        park = park,
        forward_deconvolution = shiny::reactive(input$forward_deconvolution),
        continue_conversion = shiny::reactive(reactVars$continue_conversion)
      )
    )
  })
}
