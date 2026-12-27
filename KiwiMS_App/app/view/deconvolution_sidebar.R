# app/view/deconvolution_sidebar.R

box::use(
  bslib[tooltip],
  fs[path_home],
  shiny[
    actionButton,
    checkboxInput,
    div,
    icon,
    moduleServer,
    NS,
    p,
    reactiveValues,
    renderUI,
    tagList,
    tags,
    uiOutput,
    verbatimTextOutput,
  ],
  shinyjs[disabled],
)

box::use(
  app / logic / folder_picker[folder_picker],
  app / logic / helper_functions[config_badge, config_icon, config_mass_range],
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
  app /
    logic /
    ui_components[
      save_button,
      sidebar_section,
      status_line,
      workspace_sidebar,
    ],
  app /
    logic /
    user_settings[
      active_settings_profile_changed,
      read_user_settings,
      settings_changed
    ],
)

# A path to choose: what is known about it (`check`), the button opening the
# folder dialog, the button storing it as the default, and the path itself.
# Its border takes the colour of the status line in `check`.
path_field <- function(ns, check, button, save, path, hint) {
  div(
    class = "path-field",
    uiOutput(ns(check)),
    div(
      class = "file-row",
      tooltip(button, hint, placement = "top"),
      save_button(ns, save)
    ),
    verbatimTextOutput(ns(path))
  )
}

# `start`: the last section, deconvolution_start_ui()
#' @export
ui <- function(id, start) {
  ns <- NS(id)

  workspace_sidebar(
    class = "deconvolution-sidebar",
    sidebar_section(
      "Select Files",
      path_field(
        ns,
        "dir_check",
        actionButton(ns("folder"), "Select Input", icon = icon("file-import")),
        "save_input_dir",
        "path_selected",
        "Select a sample or a directory containing Thermo .raw files, Waters .raw folders, mzML or mzXML"
      ),
      path_field(
        ns,
        "targetpath_check",
        actionButton(
          ns("target_folder"),
          "Select Output Path",
          icon = icon("file-export")
        ),
        "save_output_dir",
        "targetpath_selected",
        "Select the output path for deconvolution results"
      ),
      div(
        class = "file-row",
        checkboxInput(
          ns("keep_raw_output"),
          tooltip(
            tags$span(
              class = "settings-label-tooltip",
              "Keep UniDec output files"
            ),
            paste(
              "Keeps the UniDec working files of every sample",
              "(<sample>_rawdata.txt and the <sample>_rawdata_unidecfiles",
              "folder) in the output folder. Needed for the raw m/z view. Off,",
              "the results are kept in the analysis database only."
            ),
            placement = "top"
          )
        ),
        save_button(ns, "save_keep_raw")
      )
    ),
    uiOutput(ns("config_status_ui")),
    start
  )
}

#' @export
server <- function(
  id,
  reset_button,
  config_file,
  config_filename,
  restore = NULL
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # A page reloaded after a dropped connection starts from what its last
    # session had chosen (`restore`, see park() below)
    rootdir <- shiny::reactiveVal(character())
    targetpath <- shiny::reactiveVal(character())
    selected <- shiny::reactive(if (length(rootdir())) "folder" else "")
    use_config_once <- restore$use_config

    # The fields with a stored default. They take it at the start, with every
    # profile picked, on "Reset to default" and when the default itself changes.
    # A profile without a default folder leaves none selected.
    show_folder <- function(shown) {
      function(path) {
        shown(if (nzchar(path) && dir.exists(path)) path else character())
      }
    }
    show_default <- list(
      deconv_input_dir = show_folder(rootdir),
      deconv_output_dir = show_folder(targetpath),
      deconv_keep_raw_output = function(value) {
        shiny::updateCheckboxInput(
          session,
          "keep_raw_output",
          value = isTRUE(value)
        )
      }
    )
    stored <- list()
    show_defaults <- function(changed_only = FALSE) {
      now <- read_user_settings()[names(show_default)]
      for (key in names(now)) {
        if (!changed_only || !identical(now[[key]], stored[[key]])) {
          show_default[[key]](now[[key]])
        }
      }
      stored <<- now
    }
    show_defaults()
    if (!is.null(restore)) {
      rootdir(restore$rootdir)
      targetpath(restore$targetpath)
      show_default$deconv_keep_raw_output(restore$keep_raw_output)
    }
    shiny::observeEvent(
      settings_changed(),
      show_defaults(changed_only = TRUE),
      ignoreInit = TRUE
    )
    shiny::observeEvent(
      active_settings_profile_changed(),
      show_defaults(),
      ignoreInit = TRUE
    )

    # Where the dialog opens: whatever is already chosen, else the configured
    # default, else the user's profile. Deliberately not validated with
    # dir.exists() - that is a stat, and a stat on a disconnected share is
    # exactly the multi-second block this module exists to avoid. The shell
    # treats an unreachable start folder as advisory and opens at This PC.
    opening_dir <- function(current, default) {
      function() {
        for (value in list(shiny::isolate(current()), stored[[default]])) {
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
      initial_dir = opening_dir(rootdir, "deconv_input_dir"),
      # Without a filter the shell dialog lists folders only, so a Thermo .raw,
      # mzML or mzXML sample was invisible even though the app reads it.
      filter = ms_file_filter()
    )

    target_path <- folder_picker(
      input,
      session,
      "target_folder",
      title = "Select the output path",
      initial_dir = opening_dir(targetpath, "deconv_output_dir")
    )

    # At the start the pickers have no path, which would wipe the shown one
    shiny::observeEvent(root_dir(), {
      if (length(root_dir())) rootdir(root_dir())
    })
    shiny::observeEvent(target_path(), {
      if (length(target_path())) targetpath(target_path())
    })

    # Render file selection information field (reacts to rootdir for default path on startup)
    output$dir_check <- renderUI({
      rd <- rootdir()
      if (!length(rd) || !nzchar(rd)) {
        return(status_line(
          "info",
          paste0(
            "Select a sample or a directory containing ",
            ms_formats_phrase(),
            "."
          )
        ))
      }
      if (is_ms_input(rd)) {
        return(status_line(
          "ok",
          paste0("Selected input is a valid ", ms_format_label(rd), " sample.")
        ))
      }
      # Not a sample: a directory to scan, or -- since the picker can now
      # return a file -- something unreadable, which still has to say so
      # rather than leave the last message and its green border standing.
      inputs <- if (dir.exists(rd)) list_ms_inputs(rd) else character(0)
      if (!length(inputs)) {
        return(
          if (dir.exists(rd)) {
            status_line("warn", tags$b("No"), "readable samples in directory.")
          } else {
            status_line("warn", tags$b("Not"), "a readable sample.")
          }
        )
      }
      # Not blocking here: only the samples actually queued matter, and
      # deselecting one of a pair is enough. The start dialog enforces it.
      dups <- ms_duplicate_samples(inputs)
      tagList(
        status_line(
          "ok",
          tags$b(length(inputs)),
          paste0("samples in directory (", describe_ms_inputs(inputs), ").")
        ),
        if (length(dups)) {
          status_line(
            "warn",
            paste0(
              "Same sample name for several files: ",
              describe_duplicate_samples(dups),
              ". Only one of each can be deconvoluted."
            )
          )
        }
      )
    })

    output$targetpath_check <- renderUI({
      reset_button()
      tp <- targetpath()
      if (length(tp) && nzchar(tp)) {
        status_line("ok", "Output path is valid.")
      } else {
        status_line("info", "Choose where to save the resulting files.")
      }
    })

    # The chosen paths
    output$path_selected <- shiny::renderText({
      rd <- rootdir()
      if (length(rd) > 0 && nzchar(rd)) rd else "Nothing selected"
    })
    output$targetpath_selected <- shiny::renderText({
      tp <- targetpath()
      if (length(tp) > 0 && nzchar(tp)) tp else "Nothing selected"
    })

    # Experiment configuration status panel
    output$config_status_ui <- renderUI({
      active <- !is.null(config_file())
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
        class = "w-100"
      )
      sidebar_section(
        "Experiment Configuration",
        p(
          class = "small text-muted mb-0",
          "Maps samples to experimental metadata e.g. plate well positions."
        ),
        if (active) {
          config_badge("ok", "Active", config_filename())
        } else {
          config_badge("err", "Not loaded")
        },
        actionButton(
          ns("open_config_btn"),
          "Configuration",
          icon = config_icon(),
          class = "w-100"
        ),
        # A disabled button has no hover events, its wrapper has
        tooltip(
          div(if (has_masses) fill_btn else disabled(fill_btn)),
          paste(
            "Sets the deconvolution mass range from the Protein_Mass and",
            "Compound_*_Mass columns of the config."
          ),
          placement = "top"
        ),
        if (active) chk else disabled(chk)
      )
    })

    # Eagerly render all sidebar outputs that are visible on app launch so they
    # are computed in the first reactive flush alongside waiter_hide().
    shiny::outputOptions(output, "dir_check", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "targetpath_check", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "config_status_ui", suspendWhenHidden = FALSE)

    # The chosen paths, for a page reloaded after a dropped connection
    # (session_restore.R)
    park <- function() {
      shiny::isolate(list(
        rootdir = rootdir(),
        targetpath = targetpath(),
        use_config = input$use_config,
        keep_raw_output = input$keep_raw_output
      ))
    }

    reactiveValues(
      park = park,
      show_defaults = show_defaults,
      dir = rootdir,
      targetpath = targetpath,
      selected = selected,
      use_config = shiny::reactive(
        isTRUE(input$use_config) && !is.null(config_file())
      ),
      keep_raw_output = shiny::reactive(isTRUE(input$keep_raw_output)),
      save_keep_raw_clicked = shiny::reactive(input$save_keep_raw),
      open_config_clicked = shiny::reactive(input$open_config_btn),
      magic_fill_clicked = shiny::reactive(input$magic_fill_btn),
      save_output_dir_clicked = shiny::reactive(input$save_output_dir),
      save_input_dir_clicked = shiny::reactive(input$save_input_dir)
    )
  })
}
