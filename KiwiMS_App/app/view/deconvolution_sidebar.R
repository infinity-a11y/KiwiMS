# app/view/deconvolution_sidebar.R

box::use(
  bslib[sidebar, tooltip],
  fs[path_home],
  shiny[
    actionButton,
    checkboxInput,
    div,
    hr,
    icon,
    moduleServer,
    NS,
    reactiveValues,
    renderUI,
    uiOutput,
  ],
  shinyjs[disable, disabled, enable, runjs],
  shinyWidgets[radioGroupButtons],
)

box::use(
  app / logic / folder_picker[folder_picker],
  app / logic / helper_functions[config_badge, config_icon, config_mass_range],
  app / logic / logging[get_log],
  app /
    logic /
    ms_formats[
      describe_duplicate_samples,
      describe_ms_inputs,
      is_ms_input,
      ms_duplicate_samples,
      ms_file_filter,
      list_ms_inputs,
      ms_format_label,
      ms_formats_phrase
    ],
)


#' @export
ui <- function(id) {
  ns <- NS(id)

  sidebar(
    class = "deconvolution-sidebar",
    # width = "23rem",
    width = "18%",
    div(
      class = "deconvolution-sidebar-ui",

      # --- Section 1: File Selection ---
      div(
        class = "sidebar-section",
        div(class = "sidebar-title custom-sidebar-title", "Select Files"),
        shiny::uiOutput(ns("dir_check")),
        shiny::tags$div(
          class = "sample-file-row",
          shiny::div(
            bslib::tooltip(
              actionButton(
                ns("folder"),
                "Select Input",
                icon = shiny::icon("file-import")
              ),
              "Select a sample or a directory containing Thermo .raw files, Waters .raw folders, mzML or mzXML",
              placement = "top"
            ),
            bslib::tooltip(
              shiny::div(
                class = "save-button",
                actionButton(
                  ns("save_input_dir"),
                  label = NULL,
                  icon = icon("floppy-disk"),
                  class = "btn-default"
                )
              ),
              "Save Setting",
              placement = "top"
            )
          ),
          shiny::verbatimTextOutput(ns("path_selected"))
        ),
        shiny::uiOutput(ns("targetpath_check")),
        shiny::div(
          class = "dest-folder-row",
          shiny::div(
            bslib::tooltip(
              actionButton(
                ns("target_folder"),
                "Select Output Path",
                icon = shiny::icon("file-export")
              ),
              "Select the output path for deconvolution results",
              placement = "top"
            ),
            bslib::tooltip(
              shiny::div(
                class = "save-button",
                actionButton(
                  ns("save_output_dir"),
                  label = NULL,
                  icon = icon("floppy-disk"),
                  class = "btn-default"
                )
              ),
              "Save Setting",
              placement = "top"
            )
          ),
          shiny::verbatimTextOutput(ns("targetpath_selected"))
        )
      ),

      # --- Section 2: Experiment Configuration ---
      div(
        class = "sidebar-section",
        div(
          class = "sidebar-title custom-sidebar-title",
          "Experiment Configuration"
        ),
        uiOutput(ns("config_status_ui"))
      )
    )
  )
}

#' @export
server <- function(
  id,
  reset_button,
  config_file,
  config_filename,
  default_dest_path = shiny::reactive(NULL),
  default_input_path = shiny::reactive(NULL),
  restore = NULL
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # A page reloaded after a dropped connection starts from the paths its
    # last session had chosen (`restore`, see park() below)
    selected <- shiny::reactiveVal(restore$selected %||% "")

    # Collection of reactive vars
    rootdir <- shiny::reactiveVal(restore$rootdir %||% character())
    targetpath <- shiny::reactiveVal(restore$targetpath %||% character())
    use_config_once <- restore$use_config

    # Where the dialog opens: whatever is already chosen, else the configured
    # default, else the user's profile. Deliberately not validated with
    # dir.exists() - that is a stat, and a stat on a disconnected share is
    # exactly the multi-second block this module exists to avoid. The shell
    # treats an unreachable start folder as advisory and opens at This PC.
    opening_dir <- function(current, configured) {
      function() {
        for (candidate in list(current, configured)) {
          value <- shiny::isolate(candidate())
          if (length(value) == 1L && !is.na(value) && nzchar(value)) {
            return(value)
          }
        }
        path_home()
      }
    }

    # Native shell dialog rather than shinyFiles: the tree is enumerated by the
    # OS in its own process, so browsing no longer blocks R. See folder_picker.R.
    root_dir <- folder_picker(
      input,
      session,
      "folder",
      title = "Select a sample or a directory containing Thermo .raw files, Waters .raw folders, mzML or mzXML",
      initial_dir = opening_dir(rootdir, default_input_path),
      # Without a filter the shell dialog lists folders only, so a Thermo .raw,
      # mzML or mzXML sample was invisible even though the app reads it.
      filter = ms_file_filter()
    )

    target_path <- folder_picker(
      input,
      session,
      "target_folder",
      title = "Select the output path",
      initial_dir = opening_dir(targetpath, default_dest_path)
    )

    # Apply default output path once on init (if configured)
    shiny::observe({
      def <- default_dest_path()
      tp <- targetpath()
      if (
        length(def) == 1L &&
          nzchar(def) &&
          dir.exists(def) &&
          (length(tp) == 0L || !nzchar(tp))
      ) {
        targetpath(def)
      }
    })

    # Apply default input path once on init (if configured)
    shiny::observe({
      def <- default_input_path()
      rd <- rootdir()
      if (
        length(def) == 1L &&
          nzchar(def) &&
          dir.exists(def) &&
          (length(rd) == 0L || !nzchar(rd))
      ) {
        rootdir(def)
        selected("folder")
      }
    })

    # Only a chosen path is taken: at start the pickers have none, which would
    # wipe a restored one
    shiny::observe({
      r <- root_dir()
      if (length(r) && nzchar(r)) rootdir(r)
      p <- target_path()
      if (length(p) && nzchar(p)) targetpath(p)
    })

    # Render file selection information field (reacts to rootdir for default path on startup)
    output$dir_check <- shiny::renderUI({
      rd <- rootdir()
      if (!is.null(rd) && length(rd) > 0 && nzchar(rd)) {
        if (is_ms_input(rd)) {
          runjs(paste0(
            '$("#app-deconvolution_pars-path_selected").css({"border-color": "#8BC34A"})'
          ))
          shiny::p(shiny::HTML(paste0(
            '<i class="fa-solid fa-circle-check" style="font-size:1em; c',
            'olor:#000000; margin-right: 10px;"></i>',
            paste0(
              "Selected input is a valid ",
              ms_format_label(rd),
              " sample."
            )
          )))
        } else {
          # Not a sample: a directory to scan, or -- since the picker can now
          # return a file -- something unreadable, which still has to say so
          # rather than leave the last message and its green border standing.
          inputs <- if (dir.exists(rd)) list_ms_inputs(rd) else character(0)
          if (length(inputs)) {
            # Not blocking here: only the samples actually queued matter, and
            # deselecting one of a pair is enough. The start dialog enforces it.
            dups <- ms_duplicate_samples(inputs)
            runjs(paste0(
              '$("#app-deconvolution_pars-path_selected").css({"border-color": "',
              if (length(dups)) "#D17050" else "#8BC34A",
              '"})'
            ))
            shiny::p(shiny::HTML(paste0(
              '<i class="fa-solid fa-circle-check" style="font-size:1em; col',
              'or:#000000; margin-right: 10px;"></i>',
              paste0(
                "<b>",
                length(inputs),
                "</b> samples in directory (",
                describe_ms_inputs(inputs),
                ")."
              ),
              if (length(dups)) {
                paste0(
                  "<br/>",
                  '<i class="fa-solid fa-circle-exclamation" style="font-size:',
                  '1em; color:black; margin-right: 10px;"></i>',
                  "Same sample name for several files: ",
                  htmltools::htmlEscape(describe_duplicate_samples(dups)),
                  ". Only one of each can be deconvoluted."
                )
              }
            )))
          } else {
            runjs(paste0(
              '$("#app-deconvolution_pars-path_selected").css({"border-color": "#D17050"})'
            ))
            shiny::p(shiny::HTML(paste0(
              '<i class="fa-solid fa-circle-exclamation" style="font-size:1e',
              'm; color:black; margin-right: 10px;"></i>',
              if (dir.exists(rd)) {
                "<b>No</b> readable samples in directory."
              } else {
                "<b>Not</b> a readable sample."
              }
            )))
          }
        }
      } else {
        shiny::p(shiny::HTML(paste0(
          "Select a sample or a directory containing ",
          ms_formats_phrase(),
          "."
        )))
      }
    })

    output$targetpath_check <- shiny::renderUI({
      reset_button()
      tp <- targetpath()

      if (length(tp) && nzchar(tp)) {
        runjs(paste0(
          '$("#app-deconvolution_pars-targetpath_selected").css({"border-color": "#8BC34A"})'
        ))

        shiny::p(
          shiny::HTML(
            paste0(
              '<i class="fa-solid fa-circle-check" style="font-size:1em; c',
              'olor:#000000; margin-right: 10px;"></i>',
              "Output path is valid."
            )
          )
        )
      } else {
        runjs(paste0(
          '$("#app-deconvolution_pars-targetpath_selected").css({"border-color": ""})'
        ))

        shiny::p(
          shiny::HTML(
            "Choose where to save the resulting files."
          )
        )
      }
    })

    # Initial file selection feedback
    output$path_selected <- shiny::renderPrint({
      rd <- rootdir()
      if (length(rd) > 0 && nzchar(rd)) {
        runjs(paste0(
          '$("#app-deconvolution_pars-path_selected").css({"border-color": "#8BC34A"})'
        ))
        cat(rd)
      } else {
        runjs(paste0(
          '$("#app-deconvolution_pars-path_selected").css({"border-color": ""})'
        ))
        cat("Nothing selected")
      }
    })
    output$targetpath_selected <- shiny::renderText({
      tp <- targetpath()
      if (length(tp) > 0 && nzchar(tp)) tp else "Nothing selected"
    })

    # dir_check and path_selected above already re-render from rootdir(), so the
    # click handler that used to re-assign both outputs here has been dropped.
    # With shinyFiles, input$folder only changed once a directory was actually
    # chosen; an actionButton fires on every click including Cancel, and the old
    # handler would then have repainted the panel as "nothing selected" and
    # wiped a configured default path off the screen.
    shiny::observeEvent(root_dir(), {
      if (length(root_dir()) && nzchar(root_dir())) {
        selected("folder")
      }
    })

    # Experiment configuration status panel
    output$config_status_ui <- renderUI({
      active <- !is.null(config_file())
      badge <- if (active) {
        config_badge("ok", "Active", config_filename())
      } else {
        config_badge("err", "Not loaded")
      }
      chk <- checkboxInput(
        ns("use_config"),
        "Use Config in Analysis",
        # As it was before the page reloaded, the first time
        value = active && !isFALSE(use_config_once)
      )
      use_config_once <<- NULL
      # Only offered when the config actually carries masses to derive the
      # range from
      has_masses <- !is.null(config_mass_range(config_file()))
      fill_btn <- actionButton(
        ns("magic_fill_btn"),
        "Mass Range from Config",
        icon = icon("wand-magic-sparkles"),
        class = "btn btn-sm btn-default"
      )
      div(
        class = "sidebar-config-status",
        shiny::tags$p(
          class = "sidebar-config-description",
          "Maps samples to experimental metadata e.g. plate well positions."
        ),
        badge,
        actionButton(
          ns("open_config_btn"),
          "Configuration",
          icon = config_icon(),
          class = "btn btn-sm btn-default"
        ),
        tooltip(
          div(
            if (has_masses) {
              fill_btn
            } else {
              shinyjs::disabled(fill_btn)
            }
          ),
          paste(
            "Sets the deconvolution mass range from the Protein_Mass and",
            "Compound_*_Mass columns of the config."
          ),
          placement = "top"
        ),
        if (active) chk else shinyjs::disabled(chk)
      )
    })

    # Eagerly render all sidebar outputs that are visible on app launch so they
    # are computed in the first reactive flush alongside waiter_hide().
    shiny::outputOptions(output, "dir_check", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "targetpath_check", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "config_status_ui", suspendWhenHidden = FALSE)

    # Return paths and config state
    # The chosen paths, for a page reloaded after a dropped connection
    # (session_restore.R)
    park <- function() {
      shiny::isolate(list(
        rootdir = rootdir(),
        targetpath = targetpath(),
        selected = selected(),
        use_config = input$use_config
      ))
    }

    reactiveValues(
      park = park,
      dir = rootdir,
      targetpath = targetpath,
      selected = selected,
      use_config = shiny::reactive(
        isTRUE(input$use_config) && !is.null(config_file())
      ),
      open_config_clicked = shiny::reactive(input$open_config_btn),
      magic_fill_clicked = shiny::reactive(input$magic_fill_btn),
      open_settings_clicked = shiny::reactive(input$save_output_dir),
      save_input_dir_clicked = shiny::reactive(input$save_input_dir)
    )
  })
}
