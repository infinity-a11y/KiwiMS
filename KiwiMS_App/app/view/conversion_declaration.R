# app/view/conversion_declaration.R

# Conversion declaration: the proteins, compounds and samples tables, their
# uploads, autofill and saving
# Called once by the server of conversion_main.R, with its input, output and
# session.

box::use(
  app / logic / conversion_ui[conversion_declaration_ui],
  app / logic / ms_formats[ms_sample_base],
  app / logic / conversion_input[read_decon_metadata, validate_decon_db],
  app / logic / conversion_labels[compute_replicate_labels],
  app /
    logic /
    conversion_tables[
      sample_handsontable,
      prot_comp_handsontable,
      set_selected_tab,
      new_sample_table,
      restore_assignments,
      restore_conc_time,
      restore_inclusion,
      sample_inclusion,
      confirm_sample_table,
      order_sample_cols,
      confirm_ui_changes,
      edit_ui_changes,
      lock_file_input,
      lock_tab_inputs,
      read_hot,
      has_text_mass,
      table_info,
      table_observe,
      clean_prot_comp_table,
      clean_sample_table,
      handle_file_upload,
      fill_sample_table,
      empty_prot_comp_tbl,
    ],
  app /
    logic /
    helper_functions[
      config_declarations,
      config_units,
      fill_declaration_table,
      config_mismatches,
      fill_sample_cells,
      magic_fill_toast,
      match_declared_in_sample,
    ],
  app / logic / ui_components[help_button, status_line],
  app / logic / logging[write_log],
)

#' @export
declaration_server <- function(
  input,
  output,
  session,
  ns,
  conversion_sidebar_vars,
  deconvolution_main_vars,
  config_file,
  config_apply_trigger,
  restore,
  reset_result_interfaces
) {
  # Conversion Declarations/Initiation ----

  ## Reactive variables ----

  # Reactive values declaration_vars
  declaration_vars <- shiny::reactiveValues(
    protein_table_active = TRUE,
    protein_table_status = FALSE,
    protein_table_disabled = FALSE,
    compound_table = NULL,
    compound_table_active = TRUE,
    compound_table_status = FALSE,
    compound_table_disabled = FALSE,
    sample_tab = NULL,
    sample_table_active = TRUE,
    sample_table_status = FALSE,
    samples_confirmed = FALSE,
    conversion_ready = FALSE,
    result = NULL
  )

  # Table render trigger reactive values
  protein_table_trigger <- shiny::reactiveVal(0)

  compound_table_trigger <- shiny::reactiveVal(0)

  sample_table_trigger <- shiny::reactiveVal(0)

  # Sample file upload whose table is still on its way to the client:
  # list(id, rendered), NULL when none
  sample_upload_pending <- shiny::reactiveVal(NULL)

  sample_upload_count <- shiny::reactiveVal(0L)

  trigger_kinact_ki <- shiny::reactiveVal(0L)

  # Last unit selection of the declaration interface. Held separately from
  # the inputs because a reset re-renders the pickers, which would otherwise
  # fall back to their first choice instead of what was analysed.
  conc_unit_selected <- shiny::reactiveVal(NULL)

  time_unit_selected <- shiny::reactiveVal(NULL)

  # Prepare waiter spinner object
  w <- waiter::Waiter$new(
    id = ns("samples_table"),
    html = waiter::spin_wave()
  )

  ## Reactive functions ----
  # Throttled reactive for sample declaration table input
  tolerance <- shiny::reactive({
    peak_tol <- conversion_sidebar_vars$peak_tolerance()
    # NA while the field is blank
    if (isTRUE(peak_tol >= 0)) peak_tol else 3
  }) |>
    shiny::debounce(750)

  max_stoichiometry <- shiny::reactive({
    max_mult <- conversion_sidebar_vars$max_multiples()
    if (isTRUE(max_mult >= 1)) max_mult else 4
  }) |>
    shiny::debounce(750)

  # Validate the sample table, including the mass ambiguities of its protein
  # and compound combinations under the current peak tolerance and maximum
  # stoichiometry. Both are read isolated: the observers calling this react
  # to table edits, and the settings are re-checked by an observer of their
  # own below. The kinact/KI checkbox and the units are not: the status
  # observer checks the table again when they change.
  observe_sample_table <- function(table) {
    table_observe(
      tab = "samples",
      table = table,
      output = output,
      ns = ns,
      proteins = declaration_vars$protein_table$Protein,
      compounds = declaration_vars$compound_table$Compound,
      protein_table = declaration_vars$protein_table,
      compound_table = declaration_vars$compound_table,
      tolerance = shiny::isolate(tolerance()),
      max_multiples = shiny::isolate(max_stoichiometry()),
      kinact_ki = isTRUE(conversion_sidebar_vars$run_kinact_ki()),
      units_missing = missing_units(table)
    )
  }

  # Throttled reactive for protein declaration table input
  protein_table_input <- shiny::reactive({
    proteins_table <- input$proteins_table
    shiny::req(proteins_table)
    suppressWarnings({
      tab <- read_hot(proteins_table)
    })

    # Trim whitespace
    dplyr::mutate(tab, across(where(is.character), trimws))
  }) |>
    shiny::debounce(millis = 500)

  # Throttled reactive for compound declaration table input
  compound_table_input <- shiny::reactive({
    compounds_table <- input$compounds_table
    shiny::req(compounds_table)
    suppressWarnings({
      tab <- read_hot(compounds_table)
    })

    # Trim whitespace
    dplyr::mutate(tab, across(where(is.character), trimws))
  }) |>
    shiny::debounce(millis = 500)

  # Throttled reactive for sample declaration table input
  sample_table_input <- shiny::reactive({
    samples_table <- input$samples_table
    if (!is.null(samples_table)) {
      suppressWarnings(
        read_hot(
          samples_table
        )
      )
    } else {
      NULL
    }
  }) |>
    shiny::debounce(millis = 500)

  ## Empty default tables ----
  protein_table_data <- shiny::reactiveVal(empty_prot_comp_tbl(
    type = "Protein"
  ))

  compound_table_data <- shiny::reactiveVal(empty_prot_comp_tbl(
    type = "Compound"
  ))

  sample_table_data <- shiny::reactiveVal()

  ## Restored state ----
  # A page reloaded after a dropped connection takes back the declaration
  # its last session parked (park() below, session_restore.R). Set before
  # the first flush, so the declaration interface is drawn in that state
  # and the observers of the tables see it as their starting point.
  if (!is.null(restore)) {
    for (field in names(restore$declaration)) {
      declaration_vars[[field]] <- restore$declaration[[field]]
    }
    protein_table_data(restore$protein_table_data)
    compound_table_data(restore$compound_table_data)
    sample_table_data(restore$sample_table_data)
    conc_unit_selected(restore$conc_unit)
    time_unit_selected(restore$time_unit)
    saved_tabs <- c(
      proteins = isFALSE(restore$declaration$protein_table_active),
      compounds = isFALSE(restore$declaration$compound_table_active),
      samples = isTRUE(restore$declaration$samples_confirmed)
    )
    for (tab in names(saved_tabs)[saved_tabs]) {
      table_info(output, tab, "Table saved!", state = "green")
    }
  }

  # The kinact/KI checkbox comes back with its restored value: not a change
  # of it (see kinact/KI Activation)
  kinact_ki_last <- restore$run_kinact_ki

  # Helper: compute and inject Replicate column (right after Sample)
  add_replicate_col <- function(tbl, config = NULL) {
    tbl$Replicate <- compute_replicate_labels(tbl$Sample, config)
    order_sample_cols(tbl)
  }

  # Helper: auto-fill sample table columns from config file
  apply_config_autofill <- function(tbl, cfg) {
    # Sample names may carry a file extension on one side only, as in the
    # replicate lookup (add_replicate_col())
    cfg_key <- ms_sample_base(cfg$Sample)
    tbl_key <- ms_sample_base(tbl$Sample)
    for (i in seq_len(nrow(tbl))) {
      match_idx <- which(cfg_key == tbl_key[i])
      if (length(match_idx) == 1) {
        m <- cfg[match_idx, , drop = FALSE]
        if ("Protein" %in% names(cfg)) {
          val <- trimws(as.character(m$Protein))
          if (!is.na(val) && nchar(val) > 0) tbl$Protein[i] <- val
        }
        for (j in 1:5) {
          col_cfg <- paste0("Compound_", j)
          col_tbl <- paste0("Compound ", j)
          if (col_cfg %in% names(cfg) && col_tbl %in% names(tbl)) {
            val <- trimws(as.character(m[[col_cfg]]))
            if (!is.na(val) && nchar(val) > 0) tbl[[col_tbl]][i] <- val
          }
        }
        if (
          "Concentration" %in%
            names(tbl) &&
            "Compound_Concentration" %in% names(cfg)
        ) {
          val <- m$Compound_Concentration
          if (!is.na(val)) tbl$Concentration[i] <- as.numeric(val)
        }
        if ("Time" %in% names(tbl) && "Incubation_Time" %in% names(cfg)) {
          val <- m$Incubation_Time
          if (!is.na(val)) tbl$Time[i] <- as.numeric(val)
        }
      }
    }
    tbl
  }

  ## Concentration/Time UI ----
  # Remember the picked units so they survive the re-render on reset
  shiny::observeEvent(
    input$conc_unit,
    {
      shiny::req(input$conc_unit)
      conc_unit_selected(input$conc_unit)
    },
    ignoreInit = TRUE,
    label = "Concentration Unit Memory"
  )

  shiny::observeEvent(
    input$time_unit,
    {
      shiny::req(input$time_unit)
      time_unit_selected(input$time_unit)
    },
    ignoreInit = TRUE,
    label = "Time Unit Memory"
  )

  # Conditional adaption of concentration/time input UI
  shiny::observe(
    {
      shinyjs::toggleClass(
        selector = paste0(
          ".shiny-input-container:has(",
          "#app-conversion_main-conc_unit, #app-conversion_main-time_unit)"
        ),
        class = "setting-off",
        condition = !isTRUE(conversion_sidebar_vars$run_kinact_ki())
      )
    },
    label = "Conditional Adaption of Concentration/Time Input UI"
  )

  ## Data table input events ----
  # Silently update table data table input status variables
  shiny::observeEvent(
    input$proteins_table,
    {
      shiny::req(input$proteins_table)

      # Save current table input
      suppressWarnings({
        protein_table_data(read_hot(input$proteins_table))
      })
    },
    ignoreInit = TRUE,
    priority = 100,
    label = "Protein Table Input Status"
  )

  shiny::observeEvent(
    input$compounds_table,
    {
      shiny::req(input$compounds_table)

      # Save current table input
      suppressWarnings({
        compound_table_data(read_hot(input$compounds_table))
      })
    },
    ignoreInit = TRUE,
    priority = 100,
    label = "Compound Table Input Status"
  )

  shiny::observeEvent(
    input$samples_table,
    {
      shiny::req(input$samples_table)

      # Save current table input
      suppressWarnings({
        samples_table <- read_hot(input$samples_table)
      })

      # Concentration/Time columns come back as character (we render them as
      # text to prevent handsontable's numeric type from rounding values);
      # convert back to numeric here so downstream code gets numeric columns.
      conc_time_cols <- grep(
        "^Concentration|^Time",
        names(samples_table),
        value = TRUE
      )
      for (col in conc_time_cols) {
        if (is.character(samples_table[[col]])) {
          samples_table[[col]] <- suppressWarnings(
            as.numeric(samples_table[[col]])
          )
        }
      }

      # Assign to reactive variable
      sample_table_data(samples_table)
    },
    ignoreInit = TRUE,
    priority = 100,
    label = "Samples Table Input Status"
  )

  ## Conversion Declaration UI ----
  # A freshly rendered declaration interface shows its first tab and no tab
  # as saved. This brings it back to the state of the tables: saved tabs get
  # their checkmark, and a confirmed sample table keeps its file input and
  # unit pickers locked and is the tab shown, as after an aborted run.
  restore_declaration_state <- function(
    proteins_saved,
    compounds_saved,
    samples_confirmed
  ) {
    saved_tabs <- c("Proteins", "Compounds", "Samples")[c(
      proteins_saved,
      compounds_saved,
      samples_confirmed
    )]
    if (length(saved_tabs)) {
      shinyjs::delay(250, {
        for (saved_tab in saved_tabs) {
          shinyjs::runjs(sprintf(
            'document.querySelector(".nav-link[data-value=\'%s\']").classList.add("done");',
            saved_tab
          ))
        }
      })
    }

    if (!samples_confirmed) {
      return(invisible(NULL))
    }

    session$onFlushed(
      function() {
        lock_tab_inputs("samples", TRUE)
      },
      once = TRUE
    )

    set_selected_tab("Samples", session)
    invisible(NULL)
  }

  # Rendered at start and again when a run ends without results (no hits):
  # the run's spinner replaces the interface, so it comes back rebuilt and
  # needs the state of the tables restored
  output$conversion_ui <- shiny::renderUI({
    shiny::req(!conversion_sidebar_vars$analysis_running())
    shiny::req(is.null(conversion_sidebar_vars$result_list()))
    shiny::isolate({
      proteins_saved <- isFALSE(declaration_vars$protein_table_active)
      compounds_saved <- isFALSE(declaration_vars$compound_table_active)
      samples_confirmed <- isTRUE(declaration_vars$samples_confirmed)

      ui <- conversion_declaration_ui(
        ns,
        proteins_status = if (proteins_saved) "confirmed" else "",
        compounds_status = if (compounds_saved) "confirmed" else "",
        samples_status = if (samples_confirmed) "confirmed" else "",
        conc_unit = conc_unit_selected(),
        time_unit = time_unit_selected()
      )
      restore_declaration_state(
        proteins_saved,
        compounds_saved,
        samples_confirmed
      )
      ui
    })
  })

  ### UI Render Functions ----
  #### Table render functions ----
  output$proteins_table <- rhandsontable::renderRHandsontable({
    prot_comp_handsontable(
      protein_table_data(),
      tolerance = tolerance(),
      disabled = declaration_vars$protein_table_disabled
    )
  }) |>
    shiny::bindEvent(
      list(tolerance(), protein_table_trigger()),
      ignoreInit = FALSE
    )

  output$compounds_table <- rhandsontable::renderRHandsontable({
    prot_comp_handsontable(
      compound_table_data(),
      tolerance = tolerance(),
      disabled = declaration_vars$compound_table_disabled
    )
  }) |>
    shiny::bindEvent(
      list(tolerance(), compound_table_trigger()),
      ignoreInit = FALSE
    )

  output$samples_table <- rhandsontable::renderRHandsontable({
    shiny::req(
      sample_table_data()
    )

    sample_handsontable(
      tab = sample_table_data(),
      proteins = declaration_vars$protein_table$Protein,
      compounds = declaration_vars$compound_table$Compound,
      disabled = ifelse(
        is.null(protein_table_data()) ||
          is.null(compound_table_data()) ||
          isTRUE(declaration_vars$protein_table_active) ||
          isTRUE(declaration_vars$compound_table_active) ||
          isTRUE(declaration_vars$samples_confirmed),
        TRUE,
        FALSE
      )
    ) |>
      # Reports each finished render, also when the table data is unchanged
      # and rhandsontable's input update is dropped as a duplicate
      htmlwidgets::onRender(sprintf(
        "function(el, x) {
            Shiny.setInputValue('%s', Math.random(), {priority: 'event'});
          }",
        ns("samples_table_rendered")
      ))
  }) |>
    shiny::bindEvent(
      list(sample_table_trigger()),
      ignoreInit = FALSE
    )

  #### Samples left out of the conversion ----
  # Counted on the table as edited, so the count follows every click on an
  # Include box
  output$samples_table_exclusion <- shiny::renderUI({
    tbl <- sample_table_data()
    shiny::req(is.data.frame(tbl), nrow(tbl) > 0)
    n_out <- sum(!sample_inclusion(tbl))
    if (n_out == 0) {
      return(NULL)
    }
    shiny::strong(sprintf("%d of %d", n_out, nrow(tbl)))
  })

  #### Tab info text ----
  output$declaration_info_ui <- shiny::renderUI({
    # The Relative Binding tabs share the "tabs" id; checked first, so this
    # does not follow them while the results are shown
    shiny::req(is.null(conversion_sidebar_vars$result_list()))
    shiny::req(input$tabs %in% c("Proteins", "Compounds", "Samples"))

    if (input$tabs == "Proteins") {
      hints <- "Upload a CSV or Excel file, or enter names and masses of the <strong>proteins</strong>."
    } else if (input$tabs == "Compounds") {
      hints <- "Upload a CSV or Excel file, or enter names and masses of the <strong>compounds</strong>."
    } else if (input$tabs == "Samples") {
      hints <- "Assign <strong>protein-compound complexes</strong> to deconvoluted samples."
    }

    # Help modal for the active tab, shown next to its hint
    help_input <- switch(
      input$tabs,
      Proteins = "proteins_tooltip_bttn",
      Compounds = "compounds_tooltip_bttn",
      "resultinput_tooltip_bttn"
    )

    shiny::div(
      class = "d-flex align-items-center gap-2",
      status_line("info", shiny::HTML(hints)),
      help_button(ns, help_input)
    )
  })

  ## Table loading special events ----

  ### Result file input loading feedback ----
  shinyjs::onevent(
    "change",
    "samples_fileinput",
    {
      # Block UI
      shinyjs::runjs(paste0(
        'document.getElementById("blocking-overlay").style.display ',
        '= "block";'
      ))

      # Disable result file input
      lock_file_input("samples", TRUE)

      # Update info text
      table_info(output, "samples", "Loading ...")
    }
  )

  ### Table pasting feedback ----
  shiny::observeEvent(
    input$table_paste_instant,
    {
      # Block UI
      shinyjs::runjs(paste0(
        'document.getElementById("blocking-overlay").style.display ',
        '= "block";'
      ))

      # Update info text
      table_info(output, tolower(input$tabs), "Loading ...")
    },
    ignoreInit = TRUE,
    label = "Table Pasting Feedback"
  )

  ## Clear tables ----
  shiny::observeEvent(
    input$clear_proteins,
    {
      write_log("Protein table cleared")
      protein_table_data(empty_prot_comp_tbl(type = "Protein"))

      protein_table_trigger(protein_table_trigger() + 1)
    },
    ignoreInit = TRUE,
    label = "Clear Protein Table"
  )

  shiny::observeEvent(
    input$clear_compounds,
    {
      write_log("Compound table cleared")
      compound_table_data(empty_prot_comp_tbl(type = "Compound"))

      compound_table_trigger(compound_table_trigger() + 1)
    },
    ignoreInit = TRUE,
    label = "Clear Compound Table"
  )

  shiny::observeEvent(
    input$clear_samples,
    {
      write_log("Sample table cleared")
      sample_table_data(add_replicate_col(
        new_sample_table(
          result = declaration_vars$result,
          protein_table = declaration_vars$protein_table,
          compound_table = declaration_vars$compound_table,
          kinact_ki = conversion_sidebar_vars$run_kinact_ki()
        ),
        config_file()
      ))
      sample_table_trigger(sample_table_trigger() + 1)
    },
    ignoreInit = TRUE,
    label = "Clear Sample Table"
  )

  ## File upload handler ----
  ### Protein table file upload ----
  shiny::observeEvent(
    input$proteins_fileinput,
    {
      protein_table_input <- handle_file_upload(
        file_input = input$proteins_fileinput,
        type = "Protein",
        output = output,
        declaration_vars = declaration_vars
      )

      if (!is.null(protein_table_input)) {
        write_log(paste(
          "Protein table loaded from file:",
          input$proteins_fileinput$name
        ))
        protein_table_data(protein_table_input)

        # Set disable status to FALSE to allow confirm button activation
        # and table observer activation
        declaration_vars$protein_table_disabled <- FALSE

        # Trigger table render
        protein_table_trigger(protein_table_trigger() + 1)
      }
    },
    ignoreInit = TRUE,
    label = "Protein Table File Upload"
  )

  ### Compound table file upload ----
  shiny::observeEvent(
    input$compounds_fileinput,
    {
      compound_table_input <- handle_file_upload(
        file_input = input$compounds_fileinput,
        type = "compound",
        output = output,
        declaration_vars = declaration_vars
      )
      # NULL for a refused file: the table stays as it is
      if (!is.null(compound_table_input)) {
        write_log(paste(
          "Compound table loaded from file:",
          input$compounds_fileinput$name
        ))
        compound_table_data(compound_table_input)
        declaration_vars$compound_table_disabled <- FALSE
        compound_table_trigger(compound_table_trigger() + 1)
      }
    },
    ignoreInit = TRUE,
    label = "Compound Table File Upload"
  )

  ### Sample file upload ----
  shiny::observeEvent(
    input$samples_fileinput,
    {
      shiny::req(
        declaration_vars$protein_table,
        declaration_vars$compound_table
      )

      # Read metadata from selected result DB (fast — sample names only)
      file_path <- file.path(input$samples_fileinput$datapath)
      file_ext <- tolower(tools::file_ext(input$samples_fileinput$name))
      db_err <- if (!file_ext %in% c("db", "sqlite", "sqlite3")) {
        "Invalid file type: please upload a .db or .sqlite result file."
      } else {
        validate_decon_db(file_path)
      }
      if (!is.null(db_err)) {
        unblock_ui()
        lock_file_input("samples", FALSE)
        table_info(output, "samples", "Add deconvoluted samples")
        shinyWidgets::show_toast(db_err, type = "info", timer = 6000)
        return()
      }
      # Moved out of the upload folder, which Shiny deletes when the session
      # ends: a page reloaded after a dropped connection keeps the results
      # (session_restore.R), and the conversion reads them from here
      # One folder per session, as tempdir() is per R process and shared by
      # every tab. Not the session folder the run files use: that one is
      # removed when the session ends, and these results have to outlive it
      # for the reload above.
      kept_dir <- file.path(tempdir(), "kiwims_uploads", session$token)
      dir.create(kept_dir, showWarnings = FALSE, recursive = TRUE)
      kept_path <- file.path(
        kept_dir,
        paste0(basename(tempfile("result_")), ".", file_ext)
      )
      if (file.rename(file_path, kept_path) ||
        file.copy(file_path, kept_path)) {
        file_path <- kept_path
      }
      meta <- read_decon_metadata(file_path)
      declaration_vars$result <- c(meta, list(.db_path = file_path))
      write_log(paste(
        "Deconvolution results loaded from file:",
        input$samples_fileinput$name,
        "—",
        length(meta$samples),
        "sample(s)"
      ))

      # Reset confirmation state — a new file always needs re-confirmation,
      # and ensures the status observer fires even when re-uploading the same file
      declaration_vars$samples_confirmed <- FALSE
      declaration_vars$sample_table_active <- TRUE

      # New table data
      sample_table_data(add_replicate_col(
        new_sample_table(
          result = declaration_vars$result,
          protein_table = declaration_vars$protein_table,
          compound_table = declaration_vars$compound_table,
          kinact_ki = conversion_sidebar_vars$run_kinact_ki()
        ),
        config_file()
      ))
      # Keep the UI blocked until the new table has been rendered and
      # validated once (see Sample Table Render Feedback), instead of
      # validating here and again when the rendered table comes back
      upload_id <- sample_upload_count() + 1L
      sample_upload_count(upload_id)
      sample_upload_pending(list(id = upload_id, rendered = FALSE))
      sample_table_trigger(sample_table_trigger() + 1)

      # Safety net in case the render is never reported
      shinyjs::delay(10000, finish_sample_upload(upload_id))
    },
    ignoreInit = TRUE,
    label = "Sample Table File Upload"
  )

  ### Sample file upload completion ----
  # Enable the sample table controls and validate the table
  activate_sample_table_ui <- function(table) {
    lock_file_input("samples", FALSE)

    # Enable clear button and unit selectors while table is active
    shinyjs::enable("clear_samples")
    shinyjs::enable("conc_unit")
    shinyjs::enable("time_unit")

    declaration_vars$sample_table_status <- observe_sample_table(table)
  }

  # The blocking overlay is a single page-wide element, so whoever hides it
  # hides it for everyone. Several observers end with a hide although they
  # did not raise the overlay themselves — the protein and compound table
  # status observers for instance run on their own schedule (their table
  # input arrives debounced, and the declaration re-render a samples upload
  # causes sends it again), so they released the block a samples upload was
  # still holding. Every control on the page, the Experiment Configuration
  # button included, was clickable again while the sample table was still
  # half-built. Every release in this module goes through here, so only the
  # samples upload itself (finish_sample_upload() / the Sample Table Status
  # Observer) can lift its own block. (KIWI-130)
  unblock_ui <- function() {
    if (!is.null(shiny::isolate(sample_upload_pending()))) {
      return(invisible(NULL))
    }
    shinyjs::runjs(paste0(
      'document.getElementById("blocking-overlay").style.display ',
      '= "none";'
    ))
  }

  # Completes a pending upload the Sample Table Status Observer has not
  # completed, i.e. when the rendered table came back unchanged
  finish_sample_upload <- function(upload_id) {
    pending <- shiny::isolate(sample_upload_pending())
    if (!identical(pending$id, upload_id)) {
      return(invisible(NULL))
    }
    sample_upload_pending(NULL)
    # Released on every way out, a failing table validation included
    on.exit(unblock_ui(), add = TRUE)

    activate_sample_table_ui(clean_sample_table(
      shiny::isolate(sample_table_data())
    ))
  }

  shiny::observeEvent(
    input$samples_table_rendered,
    {
      pending <- sample_upload_pending()
      shiny::req(!is.null(pending), !isTRUE(pending$rendered))
      sample_upload_pending(list(id = pending$id, rendered = TRUE))

      # A changed table reaches the server together with this event and
      # passes the 500 ms debounce of sample_table_input() before the delay
      # ends; its status observer run then completes the upload. An
      # unchanged table is not sent again and is completed here.
      shinyjs::delay(750, finish_sample_upload(pending$id))
    },
    ignoreInit = TRUE,
    label = "Sample Table Render Feedback"
  )

  ## Sample table re-check on changed screening settings ----
  # Whether masses are ambiguous depends on the peak tolerance and the
  # maximum stoichiometry, which are set in the sidebar and can change after
  # the table was filled
  shiny::observeEvent(
    list(tolerance(), max_stoichiometry()),
    {
      # Not to be saved before proteins and compounds are
      shiny::req(
        isTRUE(declaration_vars$sample_table_active),
        isFALSE(declaration_vars$protein_table_active),
        isFALSE(declaration_vars$compound_table_active)
      )
      table <- tryCatch(
        clean_sample_table(sample_table_data()),
        error = function(e) NULL
      )
      shiny::req(is.data.frame(table), nrow(table) > 0)

      declaration_vars$sample_table_status <- observe_sample_table(table)
    },
    ignoreInit = TRUE
  )

  ## Config autofill availability ----
  # Reason the sample table cannot take a config autofill right now, or NULL
  # when it can. Shared by the use_config button and the config modal.
  config_apply_block <- shiny::reactive({
    if (isTRUE(declaration_vars$samples_confirmed)) {
      "Sample table is confirmed. Click Edit to apply the config."
    } else if (
      is.null(sample_table_data()) || nrow(sample_table_data()) == 0
    ) {
      "Sample table is empty."
    } else {
      NULL
    }
  })

  ## Config autofill button state ----
  shiny::observe(
    {
      if (!is.null(config_file()) && is.null(config_apply_block())) {
        shinyjs::enable("use_config")
      } else {
        shinyjs::disable("use_config")
      }
    },
    label = "Use Config Button State"
  )

  ## Config autofill ----
  # Whether the config has concentrations and times, i.e. is for kinetics
  config_has_kinetics <- function(cfg) {
    all(c("Compound_Concentration", "Incubation_Time") %in% names(cfg)) &&
      any(!is.na(cfg$Compound_Concentration)) &&
      any(!is.na(cfg$Incubation_Time))
  }

  # If the config has concentration/time and the columns are missing, add
  # them so apply_config_autofill can fill the values in one pass
  add_conc_time_cols <- function(tbl, cfg) {
    if (
      config_has_kinetics(cfg) &&
        !all(c("Concentration", "Time") %in% names(tbl))
    ) {
      tbl$Concentration <- NA_real_
      tbl$Time <- NA_real_
    }
    tbl
  }

  switch_on_kinetics <- function(cfg) {
    if (
      config_has_kinetics(cfg) &&
        !isTRUE(conversion_sidebar_vars$run_kinact_ki())
    ) {
      trigger_kinact_ki(trigger_kinact_ki() + 1L)
    }
  }

  apply_config_to_samples <- function() {
    shiny::req(is.null(config_apply_block()))
    shiny::req(!is.null(config_file()))

    cfg <- config_file()
    cleared_tbl <- sample_table_data()
    # Exclude Replicate from clearing — it is auto-computed, not user-entered —
    # and Include, which is the user's choice of samples, not a declaration
    non_sample_cols <- setdiff(
      names(cleared_tbl),
      c("Include", "Sample", "Replicate")
    )
    for (col in non_sample_cols) {
      cleared_tbl[[col]] <- if (is.numeric(cleared_tbl[[col]])) {
        NA_real_
      } else {
        ""
      }
    }

    cleared_tbl <- add_conc_time_cols(cleared_tbl, cfg)
    new_tbl <- apply_config_autofill(cleared_tbl, cfg)
    new_tbl <- add_replicate_col(new_tbl, cfg)

    if (!identical(new_tbl, sample_table_data())) {
      write_log("Config autofill applied to sample table")
      sample_table_data(new_tbl)
      sample_table_trigger(sample_table_trigger() + 1)
    }

    switch_on_kinetics(cfg)
  }

  shiny::observeEvent(
    input$use_config,
    {
      shiny::req(input$use_config > 0)
      apply_config_to_samples()
    },
    ignoreInit = TRUE,
    priority = -5,
    label = "Config Autofill"
  )

  # Same autofill, requested from the config modal ("Confirm & Apply")
  if (!is.null(config_apply_trigger)) {
    shiny::observeEvent(
      config_apply_trigger(),
      {
        shiny::req(config_apply_trigger() > 0)
        apply_config_to_samples()
      },
      ignoreInit = TRUE,
      priority = -5,
      label = "Config Autofill — Modal"
    )
  }

  ## Saving the tables ----
  # Shared by the Save buttons (Ctrl+S clicks them) and Magic Fill. A button
  # can be on for a moment although the table or a setting has changed since
  # its last check, so every save checks the table it stores, as it is now.

  # The protein or compound table as it is saved, NULL when it may not be
  checked_declaration_table <- function(type) {
    table <- if (type == "Protein") {
      protein_table_data()
    } else {
      compound_table_data()
    }
    table <- clean_prot_comp_table(
      tab = type,
      table = dplyr::mutate(table, across(where(is.character), trimws)),
      full = FALSE
    )
    valid <- table_observe(
      tab = tolower(paste0(type, "s")),
      table = table,
      output = output,
      ns = ns,
      text_mass = has_text_mass(input[[tolower(paste0(type, "s_table"))]])
    )
    if (type == "Protein") {
      declaration_vars$protein_table_status <- valid
    } else {
      declaration_vars$compound_table_status <- valid
    }
    if (valid) table
  }

  # The samples table as it is saved, NULL when it may not be
  checked_sample_table <- function() {
    table <- sample_table_data()
    open <- c(
      if (!isFALSE(declaration_vars$protein_table_active)) "Proteins",
      if (!isFALSE(declaration_vars$compound_table_active)) "Compounds"
    )
    valid <- if (length(open)) {
      structure(
        FALSE,
        reason = paste("Save", paste(open, collapse = " and "), "first")
      )
    } else if (is.null(table)) {
      FALSE
    } else {
      observe_sample_table(clean_sample_table(table))
    }
    declaration_vars$sample_table_status <- valid
    if (valid) table
  }

  # Save the checked protein or compound table
  save_declaration_table <- function(type, table, toast = TRUE) {
    tab <- paste0(type, "s")
    was <- list(
      proteins = declaration_vars$protein_table$Protein,
      compounds = declaration_vars$compound_table$Compound
    )
    write_log(paste0(
      type, " table confirmed: ", nrow(table), " ", tolower(type), "(s)"
    ))
    if (type == "Protein") {
      declaration_vars$protein_table <- table
      protein_table_data(table)
      declaration_vars$protein_table_disabled <- TRUE
      protein_table_trigger(protein_table_trigger() + 1)
    } else {
      declaration_vars$compound_table <- table
      compound_table_data(table)
      declaration_vars$compound_table_disabled <- TRUE
      compound_table_trigger(compound_table_trigger() + 1)
    }

    # Mark UI as done
    confirm_ui_changes(
      tab = tab,
      session = session,
      output = output,
      toast = toast
    )

    # Render sample table with new input
    old_table <- sample_table_data()
    if (!is.null(old_table)) {
      new_table <- add_replicate_col(
        new_sample_table(
          result = declaration_vars$result,
          protein_table = declaration_vars$protein_table,
          compound_table = declaration_vars$compound_table,
          kinact_ki = conversion_sidebar_vars$run_kinact_ki()
        ),
        config_file()
      )
      new_table <- restore_assignments(
        restore_conc_time(new_table, old_table),
        old_table,
        proteins = declaration_vars$protein_table$Protein,
        compounds = declaration_vars$compound_table$Compound,
        was = was
      )
      sample_table_data(restore_inclusion(new_table, old_table))
      sample_table_trigger(sample_table_trigger() + 1)
    }

    # Inactivate table observer
    if (type == "Protein") {
      declaration_vars$protein_table_active <- FALSE
    } else {
      declaration_vars$compound_table_active <- FALSE
    }
  }

  # Go to the first declaration table that is still open, else to the samples
  show_open_tab <- function() {
    set_selected_tab(
      if (isTRUE(declaration_vars$protein_table_active)) {
        "Proteins"
      } else if (isTRUE(declaration_vars$compound_table_active)) {
        "Compounds"
      } else {
        "Samples"
      },
      session
    )
  }

  # Concentration/time are declared as bare numbers, so the picked units are
  # the only record of what they mean — they end up in the column labels and
  # travel through every result table and export. A table is not saved without
  # them rather than stamping a default onto the data.
  missing_units <- function(table) {
    if (length(grep("^Concentration|^Time", names(table))) != 2) {
      return(character(0))
    }
    c(
      if (!shiny::isTruthy(input$conc_unit)) "concentration",
      if (!shiny::isTruthy(input$time_unit)) "time"
    )
  }

  # Save the checked samples table
  save_sample_table <- function(table, toast = TRUE) {
    conc_time_cols <- grep("^Concentration|^Time", names(table))

    # The table shown keeps every sample, the left-out ones unticked, so
    # they can be included again; the conversion gets the included ones
    confirmed <- confirm_sample_table(
      table,
      units = list(conc = input$conc_unit, time = input$time_unit)
    )
    excluded <- confirmed$excluded
    write_log(paste0(
      "Sample table confirmed: ",
      nrow(confirmed$converted),
      " sample(s)",
      if (length(excluded)) {
        paste0(" (", length(excluded), " excluded)")
      },
      if (length(conc_time_cols) == 2) {
        paste0(
          " · units: ",
          input$conc_unit,
          " / ",
          input$time_unit
        )
      }
    ))
    if (length(excluded)) {
      write_log(paste(
        "Samples excluded from the conversion:",
        paste(excluded, collapse = ", ")
      ))
    }

    # Assign table to reactive variables
    declaration_vars$sample_table <- confirmed$converted
    sample_table_data(confirmed$shown)

    # Trigger re-rendering of sample table
    declaration_vars$samples_confirmed <- TRUE
    sample_table_trigger(sample_table_trigger() + 1)

    # Disable clear button and unit selectors once table is confirmed
    shinyjs::disable("clear_samples")
    shinyjs::disable("conc_unit")
    shinyjs::disable("time_unit")

    # Mark UI as done
    confirm_ui_changes(
      tab = "Samples",
      session = session,
      output = output,
      toast = toast
    )

    # Inactivate table observer
    declaration_vars$sample_table_active <- FALSE
  }

  ## Magic fill ----
  # One button for the conveniences that only ever add: the declaration
  # tables from the mass columns of the config, the samples table from its
  # rows, and the protein/compounds of a sample from its own name. Every step
  # skips a cell that already has a value, so nothing the user typed is
  # overwritten. Each table that passes its check is then saved as its Save
  # button does, and the toast names what was filled and saved.
  fill_declarations_from_config <- function() {
    decls <- config_declarations(config_file())
    notes <- character()
    for (type in c("Protein", "Compound")) {
      active <- if (type == "Protein") {
        declaration_vars$protein_table_active
      } else {
        declaration_vars$compound_table_active
      }
      # A saved table is read-only until Edit is clicked
      if (length(decls[[type]]) == 0 || isFALSE(active)) {
        next
      }
      data_rv <- if (type == "Protein") {
        protein_table_data
      } else {
        compound_table_data
      }
      res <- fill_declaration_table(data_rv(), decls[[type]], type)
      if (length(res$filled) == 0) {
        next
      }
      data_rv(res$table)
      if (type == "Protein") {
        declaration_vars$protein_table_disabled <- FALSE
        protein_table_trigger(protein_table_trigger() + 1)
      } else {
        declaration_vars$compound_table_disabled <- FALSE
        compound_table_trigger(compound_table_trigger() + 1)
      }
      n <- length(res$filled)
      write_log(paste0(
        "Magic Fill: ", tolower(type), "s from config: ",
        paste(res$filled, collapse = ", ")
      ))
      notes <- c(notes, paste0(n, " ", tolower(type), if (n > 1) "s"))
    }
    if (length(notes)) {
      paste("Added from the config:", paste(notes, collapse = ", "))
    }
  }

  fill_samples_from_config <- function() {
    cfg <- config_file()
    if (is.null(cfg) || !is.null(config_apply_block())) {
      return(character(0))
    }
    tbl <- add_conc_time_cols(sample_table_data(), cfg)
    res <- fill_sample_cells(tbl, apply_config_autofill(tbl, cfg))
    if (!length(res$filled)) {
      return(character(0))
    }
    sample_table_data(add_replicate_col(res$table, cfg))
    sample_table_trigger(sample_table_trigger() + 1)
    if (any(c("Concentration", "Time") %in% res$filled)) {
      switch_on_kinetics(cfg)
    }
    # Compound 1 to 5 are one thing to the user
    columns <- unique(sub("^compound \\d$", "compounds", tolower(res$filled)))
    paste("Samples filled from the config:", paste(columns, collapse = ", "))
  }

  fill_samples_from_names <- function() {
    tbl <- sample_table_data()
    if (
      is.null(tbl) ||
        nrow(tbl) == 0 ||
        isTRUE(declaration_vars$samples_confirmed)
    ) {
      return(character(0))
    }
    proteins <- protein_table_data()[["Protein"]]
    compounds <- compound_table_data()[["Compound"]]
    cmp_cols <- intersect(paste("Compound", 1:5), names(tbl))

    empty <- function(x) is.na(x) || !nzchar(trimws(as.character(x)))
    n_prot <- 0L
    n_cmp <- 0L
    for (i in seq_len(nrow(tbl))) {
      sample_name <- as.character(tbl$Sample[i])
      if ("Protein" %in% names(tbl) && empty(tbl$Protein[i])) {
        hit <- match_declared_in_sample(sample_name, proteins)
        # Two proteins named in one sample name is not a decision to guess
        if (length(hit) == 1) {
          tbl$Protein[i] <- hit
          n_prot <- n_prot + 1L
        }
      }
      if (length(cmp_cols) == 0) {
        next
      }
      in_row <- trimws(as.character(unlist(tbl[i, cmp_cols])))
      hits <- setdiff(
        match_declared_in_sample(sample_name, compounds),
        in_row[!is.na(in_row) & nzchar(in_row)]
      )
      for (col in cmp_cols) {
        if (length(hits) == 0) {
          break
        }
        if (empty(tbl[[col]][i])) {
          tbl[[col]][i] <- hits[1]
          hits <- hits[-1]
          n_cmp <- n_cmp + 1L
        }
      }
    }

    if (n_prot == 0L && n_cmp == 0L) {
      return(character(0))
    }
    sample_table_data(tbl)
    sample_table_trigger(sample_table_trigger() + 1)
    count <- function(n, what) {
      if (n > 0L) paste0(n, " ", what, if (n > 1L) "s")
    }
    paste(
      "Samples filled from their names:",
      paste(c(count(n_prot, "protein"), count(n_cmp, "compound")), collapse = ", ")
    )
  }

  shiny::observeEvent(
    conversion_sidebar_vars$magic_fill_clicked(),
    {
      shiny::req(conversion_sidebar_vars$magic_fill_clicked() > 0)
      notes <- fill_declarations_from_config()
      saved <- character(0)
      # Hints of the tables that could not be saved
      todo <- list()
      mismatches <- NULL

      # Saving a declaration rebuilds the samples table, so it comes first
      for (type in c("Protein", "Compound")) {
        active <- if (type == "Protein") {
          declaration_vars$protein_table_active
        } else {
          declaration_vars$compound_table_active
        }
        if (isFALSE(active)) {
          next
        }
        table <- checked_declaration_table(type)
        if (!is.null(table)) {
          save_declaration_table(type, table, toast = FALSE)
          saved <- c(saved, paste0(type, "s"))
        } else {
          todo[[paste0(type, "s")]] <- attr(
            declaration_vars[[paste0(tolower(type), "_table_status")]],
            "reason"
          )
        }
      }

      notes <- c(notes, fill_samples_from_config(), fill_samples_from_names())
      # No block means there are samples, not saved yet
      if (is.null(config_apply_block())) {
        samples <- sample_table_data()
        units_missing <- missing_units(samples)
        # The only protein or compound declared is filled into every sample. A
        # config that names another one is not overruled by that unseen.
        cfg <- config_file()
        if (!is.null(cfg)) {
          included <- samples[sample_inclusion(samples), , drop = FALSE]
          mismatches <- config_mismatches(included, apply_config_autofill(included, cfg))
        }
        checked <- checked_sample_table()
        if (!is.null(checked) && !length(mismatches)) {
          save_sample_table(checked, toast = FALSE)
          saved <- c(saved, "Samples")
        } else {
          # The check stops at the first problem, the units are its last one
          n <- length(mismatches)
          todo$Samples <- unique(c(
            attr(declaration_vars$sample_table_status, "reason"),
            if (length(units_missing)) {
              paste(
                "Select the", paste(units_missing, collapse = " and "), "unit"
              )
            },
            if (n) {
              paste0(
                n, if (n == 1) " sample differs" else " samples differ",
                " from the config in protein or compound: check, then save"
              )
            }
          ))
        }
      }

      toast <- magic_fill_toast(
        todo, notes, saved,
        check = length(mismatches) > 0
      )
      if (is.null(toast)) {
        shinyWidgets::show_toast(
          title = "Nothing left to fill",
          text = NULL,
          type = "info",
          timer = 4000,
          timerProgressBar = TRUE
        )
      } else {
        show_open_tab()
        write_log(paste0(
          "Magic Fill: ", toast$title, "; ", gsub("\n+", "; ", toast$text)
        ))
        shinyWidgets::show_toast(
          title = toast$title,
          text = toast$text,
          type = toast$type,
          # Longer with something left to do
          timer = if (length(todo)) 10000 else 6000,
          timerProgressBar = TRUE
        )
      }
    },
    ignoreInit = TRUE,
    label = "Magic Fill"
  )

  ## Replicate column — refresh when config changes ----
  shiny::observeEvent(
    config_file(),
    {
      tbl <- sample_table_data()
      if (is.null(tbl) || nrow(tbl) == 0) {
        return()
      }
      updated <- add_replicate_col(tbl, config_file())
      if (!identical(updated$Replicate, tbl$Replicate)) {
        sample_table_data(updated)
        sample_table_trigger(sample_table_trigger() + 1)
      }
    },
    ignoreInit = TRUE,
    label = "Replicate Column — Config Change"
  )

  ## Unit selection — adopt the units declared in the config ----
  # The config carries concentration and time as bare numbers, so its
  # optional unit columns are the only way it can say what they mean.
  shiny::observeEvent(
    config_file(),
    {
      cfg_units <- config_units(config_file())
      if (!is.null(cfg_units$conc)) {
        conc_unit_selected(cfg_units$conc)
        shinyWidgets::updatePickerInput(
          session,
          "conc_unit",
          selected = cfg_units$conc
        )
      }
      if (!is.null(cfg_units$time)) {
        time_unit_selected(cfg_units$time)
        shinyWidgets::updatePickerInput(
          session,
          "time_unit",
          selected = cfg_units$time
        )
      }
      declared <- c(
        if (!is.null(cfg_units$conc)) cfg_units$conc,
        if (!is.null(cfg_units$time)) cfg_units$time
      )
      if (length(declared) > 0) {
        write_log(paste(
          "Units adopted from config:",
          paste(declared, collapse = " / ")
        ))
      }
    },
    ignoreInit = TRUE,
    label = "Unit Selection — Config Change"
  )

  ## Table status observer ----
  ### Observe table status for protein table ----
  shiny::observe(
    {
      shiny::req(
        protein_table_input(),
        declaration_vars$protein_table_active
      )

      protein_table <- clean_prot_comp_table(
        tab = "Protein",
        table = protein_table_input(),
        full = FALSE
      )

      # Conditional observe actions
      declaration_vars$protein_table_status <- table_observe(
        tab = "proteins",
        table = protein_table,
        output = output,
        ns = ns,
        text_mass = has_text_mass(input$proteins_table)
        #, tolerance = tolerance()
      )

      # Unblock UI
      unblock_ui()
    },
    priority = 100,
    label = "Protein Table Status Observer"
  )

  ### Observe table status for compound table ----
  shiny::observe(
    {
      shiny::req(
        compound_table_input(),
        declaration_vars$compound_table_active
      )

      compound_table <- clean_prot_comp_table(
        tab = "Compound",
        table = compound_table_input(),
        full = FALSE
      )

      # Conditional observe actions
      declaration_vars$compound_table_status <- table_observe(
        tab = "compounds",
        table = compound_table,
        output = output,
        ns = ns,
        text_mass = has_text_mass(input$compounds_table)
        #,tolerance = tolerance()
      )

      # Unblock UI
      unblock_ui()
    },
    priority = 100,
    label = "Compound Table Status Observer"
  )

  ### Observe table status for samples table ----
  shiny::observe(
    {
      samples_table_input <- sample_table_input()

      # Conditional observe actions
      if (
        isTRUE(declaration_vars$protein_table_active) ||
          isTRUE(declaration_vars$compound_table_active)
      ) {
        # Update info text
        table_info(output, "samples", "Save proteins and compounds first")

        # Disable file upload
        lock_file_input("samples", TRUE)

        # Disable confirm button, clear button, and unit selectors
        shinyjs::disable("confirm_samples")
        shinyjs::disable("clear_samples")
        shinyjs::disable("conc_unit")
        shinyjs::disable("time_unit")
      } else if (
        is.null(samples_table_input) &&
          !isFALSE(declaration_vars$sample_table_active)
      ) {
        # if protein/compound declaration confirmed. A saved table that was not
        # on screen yet (Magic Fill) has no input either and stays saved.

        table_info(output, "samples", "Add deconvoluted samples")

        # Enable file upload
        lock_file_input("samples", FALSE)

        # Disable confirm button, clear button, and unit selectors
        shinyjs::disable("confirm_samples")
        shinyjs::disable("clear_samples")
        shinyjs::disable("conc_unit")
        shinyjs::disable("time_unit")
      } else if (isTRUE(declaration_vars$sample_table_active)) {
        # The table of an uploaded file has not been rendered yet, so the
        # input still holds the previous table: keep the UI blocked
        pending <- shiny::isolate(sample_upload_pending())
        if (!is.null(pending) && !isTRUE(pending$rendered)) {
          return()
        }

        activate_sample_table_ui(clean_sample_table(samples_table_input))
      }

      # Unblock UI — this observer completes the upload it was waiting for,
      # so the pending mark goes first (see unblock_ui())
      sample_upload_pending(NULL)
      unblock_ui()
    },
    priority = 100,
    label = "Sample Table Status Observer"
  )

  ## Event activate kinact_ki analysis ----
  shiny::observeEvent(
    conversion_sidebar_vars$run_kinact_ki(),
    {
      # Its first value after a restore is the state the table is in already
      if (!is.null(kinact_ki_last)) {
        unchanged <- identical(
          isTRUE(conversion_sidebar_vars$run_kinact_ki()),
          isTRUE(kinact_ki_last)
        )
        kinact_ki_last <<- NULL
        if (unchanged) {
          return()
        }
      }
      # Whether the table is on screen or not (Magic Fill saves it unseen)
      shiny::req(sample_table_data())

      has_conc_time <- any(grepl(
        "^Concentration",
        names(sample_table_data())
      )) &&
        any(grepl("^Time", names(sample_table_data())))

      # Switched on by Magic Fill, which saved the table with both columns
      if (
        isTRUE(declaration_vars$samples_confirmed) &&
          isTRUE(conversion_sidebar_vars$run_kinact_ki()) &&
          has_conc_time
      ) {
        return()
      }

      if (
        isTRUE(declaration_vars$samples_confirmed) &&
          isTRUE(conversion_sidebar_vars$run_kinact_ki())
      ) {
        # Make UI changes
        edit_ui_changes(
          tab = "Samples",
          session = session,
          output = output
        )

        # New editable full sample table data
        declaration_vars$samples_confirmed <- FALSE

        # Activate table observer
        declaration_vars$sample_table_active <- TRUE

        sample_table_data(cbind(
          fill_sample_table(sample_table_data(), kinact_ki = FALSE),
          Concentration = as.numeric(NA),
          Time = as.numeric(NA)
        ))
      } else if (isTRUE(conversion_sidebar_vars$run_kinact_ki())) {
        if (!has_conc_time) {
          sample_table_data(cbind(
            sample_table_data(),
            Concentration = as.numeric(NA),
            Time = as.numeric(NA)
          ))
        }
      } else {
        without_kinetics <- function(tbl) {
          tbl[, !grepl("^Concentration|^Time", names(tbl)), drop = FALSE]
        }
        sample_table_data(without_kinetics(sample_table_data()))
        # A saved table stays saved, without the two columns
        if (isTRUE(declaration_vars$samples_confirmed)) {
          declaration_vars$sample_table <- without_kinetics(
            declaration_vars$sample_table
          )
        }
      }

      sample_table_trigger(sample_table_trigger() + 1)
    },
    ignoreInit = TRUE,
    label = "kinact/KI Activation"
  )

  ## Edit button event ----
  shiny::observeEvent(
    list(
      input$edit_proteins,
      input$edit_compounds,
      input$edit_samples
    ),
    {
      shiny::req(input$tabs)
      shiny::req(
        isTRUE(input$edit_proteins > 0) ||
          isTRUE(input$edit_compounds > 0) ||
          isTRUE(input$edit_samples > 0)
      )

      # If edit applied always activate edit mode for sample table if present
      if (!is.null(sample_table_data())) {
        if (input$tabs == "Samples") {
          write_log("Sample table reopened for editing")
        }
        # Make UI changes
        edit_ui_changes(
          tab = "Samples",
          session = session,
          output = output
        )

        # New editable full sample table data
        declaration_vars$samples_confirmed <- FALSE
        sample_table_data(fill_sample_table(
          sample_table_data(),
          kinact_ki = conversion_sidebar_vars$run_kinact_ki()
        ))
        sample_table_trigger(sample_table_trigger() + 1)

        # Activate table observer
        declaration_vars$sample_table_active <- TRUE
      }

      # Edit Protein/Compound
      if (input$tabs == "Proteins") {
        write_log("Protein table reopened for editing")
        # Make UI changes
        edit_ui_changes(
          tab = input$tabs,
          session = session,
          output = output
        )

        # Trigger re-render of table with changes
        protein_table_data(clean_prot_comp_table(
          tab = "Protein",
          table = protein_table_input(),
          full = TRUE
        ))
        declaration_vars$protein_table_disabled <- FALSE
        protein_table_trigger(protein_table_trigger() + 1)

        # Make table observer active
        declaration_vars$protein_table_active <- TRUE
      } else if (input$tabs == "Compounds") {
        write_log("Compound table reopened for editing")
        # Make UI changes
        edit_ui_changes(
          tab = input$tabs,
          session = session,
          output = output
        )

        # Trigger re-render of table with changes
        compound_table_data(clean_prot_comp_table(
          tab = "Compound",
          table = compound_table_input(),
          full = TRUE
        ))
        declaration_vars$compound_table_disabled <- FALSE
        compound_table_trigger(compound_table_trigger() + 1)

        # Make table observer active
        declaration_vars$compound_table_active <- TRUE
      }
    },
    ignoreInit = TRUE,
    label = "Edit Table Event"
  )

  ## Confirm button event ----
  shiny::observeEvent(
    list(
      input$confirm_proteins,
      input$confirm_compounds,
      input$confirm_samples
    ),
    {
      # Guard against spurious fires when buttons are re-initialized to 0
      shiny::req(
        isTRUE(input$confirm_proteins > 0) ||
          isTRUE(input$confirm_compounds > 0) ||
          isTRUE(input$confirm_samples > 0)
      )

      # Block UI
      shinyjs::runjs(paste0(
        'document.getElementById("blocking-overlay").style.display ',
        '= "block";'
      ))

      # The table of the open tab, unless it is saved already
      type <- if (
        input$tabs == "Proteins" && declaration_vars$protein_table_active
      ) {
        "Protein"
      } else if (
        input$tabs == "Compounds" && declaration_vars$compound_table_active
      ) {
        "Compound"
      }
      if (!is.null(type)) {
        table <- checked_declaration_table(type)
        if (!is.null(table)) {
          save_declaration_table(type, table)
          show_open_tab()
        }
      } else if (
        input$tabs == "Samples" && declaration_vars$sample_table_active
      ) {
        table <- checked_sample_table()
        if (!is.null(table)) {
          save_sample_table(table)
        }
      }

      # Unblock UI
      unblock_ui()
    },
    ignoreInit = TRUE,
    label = "Confirm Table Event"
  )

  ## Observe conversion readiness ----
  shiny::observe(
    {
      if (
        isTRUE(declaration_vars$protein_table_status) &
          isTRUE(
            declaration_vars$compound_table_status
          ) &
          isTRUE(declaration_vars$sample_table_status) &
          isFALSE(declaration_vars$protein_table_active) &
          isFALSE(declaration_vars$compound_table_active) &
          isFALSE(declaration_vars$sample_table_active)
      ) {
        declaration_vars$conversion_ready <- TRUE
      } else {
        declaration_vars$conversion_ready <- FALSE
      }
    },
    label = "Conversion Readiness Observer"
  )

  ## Continuation from deconvolution to conversion ----
  ### Transfer results from deconvolution to sample table ----
  shiny::observeEvent(
    deconvolution_main_vars$continue_conversion(),
    {
      # If present sample table ask confirmation
      if (!is.null(sample_table_data())) {
        # Switch to samples table tab
        set_selected_tab("Samples", session)

        # Show confirmation dialogue
        shiny::showModal(
          shiny::modalDialog(
            title = "Upload new result file?",
            easyClose = FALSE,
            footer = shiny::tagList(
              shiny::actionButton(
                ns("conversion_cont_cancel"),
                "Cancel"
              ),
              shiny::actionButton(
                ns("conversion_cont_conf"),
                "Continue",
                class = "btn-primary"
              )
            ),
            shiny::p(shiny::tags$b("Sample table is already present.")),
            status_line(
              "warn",
              "Continuing will delete all entries and reevaluate the table with the new results."
            )
          )
        )
      } else {
        # Block UI
        shinyjs::runjs(paste0(
          'document.getElementById("blocking-overlay").style.display ',
          '= "block";'
        ))

        # Read metadata only from result DB (fast — sample names only)
        db_path <- deconvolution_main_vars$continue_conversion()
        db_err <- validate_decon_db(db_path)
        if (!is.null(db_err)) {
          unblock_ui()
          shinyWidgets::show_toast(db_err, type = "info", timer = 6000)
          return()
        }
        meta <- read_decon_metadata(db_path)
        declaration_vars$result <- c(meta, list(.db_path = db_path))
        write_log(paste(
          "Deconvolution results transferred:",
          basename(db_path),
          "—",
          length(meta$samples),
          "sample(s)"
        ))

        # New table data
        sample_table_data(add_replicate_col(
          new_sample_table(
            result = declaration_vars$result,
            protein_table = declaration_vars$protein_table,
            compound_table = declaration_vars$compound_table,
            kinact_ki = conversion_sidebar_vars$run_kinact_ki()
          ),
          config_file()
        ))
        sample_table_trigger(sample_table_trigger() + 1)
      }

      # If user already declared proteins/compounds switch to Samples tab
      if (
        isFALSE(declaration_vars$protein_table_active) ||
          isFALSE(declaration_vars$compound_table_active)
      ) {
        set_selected_tab("Samples", session)
      }

      # Unblock UI
      unblock_ui()
    },
    ignoreInit = TRUE,
    label = "Deconvolution Results Transfer"
  )

  ### User confirms samples table overwrite ----
  shiny::observeEvent(
    input$conversion_cont_conf,
    {
      db_path <- deconvolution_main_vars$continue_conversion()
      db_err <- validate_decon_db(db_path)
      if (!is.null(db_err)) {
        shiny::removeModal()
        shinyWidgets::show_toast(db_err, type = "info", timer = 6000)
        return()
      }

      # UI Blocking
      shinyjs::runjs(paste0(
        'document.getElementById("blocking-overlay").style.display ',
        '= "block";'
      ))

      result_list <- conversion_sidebar_vars$result_list()

      if (!is.null(result_list)) {
        # Drop the result panels before the declaration interface takes the
        # stage again — the two must not share the DOM
        reset_result_interfaces()

        # Show declaration interface
        output$conversion_ui <- shiny::renderUI(
          conversion_declaration_ui(
            ns,
            proteins_status = "confirmed",
            compounds_status = "confirmed",
            conc_unit = shiny::isolate(conc_unit_selected()),
            time_unit = shiny::isolate(time_unit_selected())
          )
        )

        # # Reset reactive variables
        # conversion_vars$modified_results <- NULL
        # conversion_vars$select_concentration <- NULL
        # conversion_vars$conc_colors <- NULL
        # conversion_vars$expand_helper <- FALSE
        # conversion_vars$hits_summary <- NULL
        # hits_summary <- NULL
      }

      # Activate sample table observer and unconfirm status variable
      declaration_vars$sample_table_active <- TRUE
      declaration_vars$samples_confirmed <- FALSE

      # Read metadata only from result DB (fast — sample names only)
      meta <- read_decon_metadata(db_path)
      declaration_vars$result <- c(meta, list(.db_path = db_path))
      write_log(paste(
        "Deconvolution results transferred (overwrite):",
        basename(db_path),
        "—",
        length(meta$samples),
        "sample(s)"
      ))

      # New table data
      sample_table_data(add_replicate_col(
        new_sample_table(
          result = declaration_vars$result,
          protein_table = declaration_vars$protein_table,
          compound_table = declaration_vars$compound_table,
          kinact_ki = conversion_sidebar_vars$run_kinact_ki()
        ),
        config_file()
      ))
      sample_table_trigger(sample_table_trigger() + 1)

      protein_table_active <- declaration_vars$protein_table_active
      compound_table_active <- declaration_vars$compound_table_active

      # Post-Render Updates
      session$onFlushed(
        function() {
          # Prepare sample table declaration tab
          # Change buttons
          shiny::updateActionButton(
            session = session,
            "confirm_samples",
            icon = shiny::icon("bookmark")
          )
          shinyjs::disable("edit_samples")

          # Enable file upload
          lock_file_input("samples", FALSE)

          # Adapt table status tab indicator
          shinyjs::delay(
            250,
            shinyjs::runjs(
              'document.querySelector(".nav-link[data-value=\'Samples\']").classList.remove("done");'
            )
          )

          # Adapt protein and compound declaration tabs
          if (!is.null(result_list)) {
            if (isFALSE(compound_table_active)) {
              shinyjs::delay(
                250,
                {
                  shinyjs::disable("confirm_compounds")
                  shinyjs::disable("clear_compounds")
                  shinyjs::enable("edit_compounds")
                  shinyjs::runjs(
                    'document.querySelector(".nav-link[data-value=\'Compounds\']").classList.add("done");'
                  )
                }
              )
            }

            if (isFALSE(protein_table_active)) {
              shinyjs::delay(
                250,
                {
                  shinyjs::disable("confirm_proteins")
                  shinyjs::disable("clear_proteins")
                  shinyjs::enable("edit_proteins")
                  shinyjs::runjs(
                    'document.querySelector(".nav-link[data-value=\'Proteins\']").classList.add("done");'
                  )
                }
              )
            }
          }

          # Select samples tab
          set_selected_tab("Samples", session)

          # Cleanup interface
          shiny::removeModal()

          # Unblock UI
          unblock_ui()
        },
        once = TRUE
      )
    },
    ignoreInit = TRUE,
    label = "Samples Table Overwrite"
  )

  ### User cancels samples table overwrite ----
  shiny::observeEvent(input$conversion_cont_cancel, {
    # Remove dialogue window
    shiny::removeModal()
  })

  # What the rest of the conversion uses
  list(
    declaration_vars = declaration_vars,
    trigger_kinact_ki = trigger_kinact_ki,
    conc_unit_selected = conc_unit_selected,
    time_unit_selected = time_unit_selected,
    protein_table_data = protein_table_data,
    compound_table_data = compound_table_data,
    sample_table_data = sample_table_data,
    restore_declaration_state = restore_declaration_state,
    unblock_ui = unblock_ui,
    config_apply_block = config_apply_block
  )
}
