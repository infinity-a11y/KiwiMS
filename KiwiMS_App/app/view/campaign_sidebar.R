# app/view/campaign_sidebar.R
#
# Which campaign is open, and the actions that apply to the whole of it.
#
# A campaign is a file the operator keeps, not state the app owns, so the
# sidebar leads with the file: create one, open one, see which one is open,
# close it. Everything else in the module is disabled until one is, because
# every other action writes to it.

box::use(
  bslib[layout_column_wrap, tooltip],
  shiny[
    actionButton,
    checkboxInput,
    div,
    icon,
    isolate,
    isTruthy,
    moduleServer,
    NS,
    numericInput,
    observe,
    observeEvent,
    p,
    radioButtons,
    reactive,
    reactiveVal,
    reactiveValues,
    renderUI,
    req,
    selectInput,
    showModal,
    modalDialog,
    modalButton,
    removeModal,
    span,
    tagList,
    tags,
    textInput,
    textAreaInput,
    uiOutput,
  ],
  shinyWidgets[show_toast],
  shinyjs[disable, enable],
)

box::use(
  app / logic / campaign_db[
    app_version,
    campaign_file_filter,
    CAMPAIGN_EXT,
    campaign_info,
    create_campaign_db,
    is_campaign_db,
    log_campaign_event,
    open_campaign_db,
  ],
  app / logic / campaign_settings[
    apply_campaign_settings,
    campaign_auto_apply,
    campaign_profile_name,
    campaign_set_auto_apply,
    campaign_settings_write,
    prompted_settings,
    setting_label,
    setting_problem,
  ],
  app / logic / conversion_functions[hit_preference_choices],
  app / logic / folder_picker[folder_picker],
  app / logic / logging[write_log],
  app / logic / settings_form[settings_analysis_sections, settings_form,
                              settings_read_analysis, settings_read_unidec],
  app / logic / ui_components[sidebar_section, status_line, workspace_sidebar],
  app / logic / unidec_params[conf_values, unidec_defaults, unidec_values],
  app / logic / user_settings[read_user_settings, stored_unidec_conf],
)

#' @export
ui <- function(id) {
  ns <- NS(id)

  workspace_sidebar(
    sidebar_section(
      # What a campaign is belongs on hover, not in three lines of prose
      # above every control.
      tooltip(
        span(class = "settings-label-tooltip", "Campaign File"),
        paste(
          "A campaign is one file holding its target, compounds, plates",
          "and every experiment registered against it."
        ),
        placement = "right"
      ),
      div(
        class = "table-buttons",
        file_action(ns("new_campaign"), "plus", "New campaign"),
        file_action(ns("open_campaign"), "folder-open", "Open campaign"),
        file_action(ns("close_campaign"), "xmark", "Close campaign")
      ),
      uiOutput(ns("campaign_state"))
    ),
    uiOutput(ns("campaign_nav"))
  )
}

#' @export
server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # The open campaign's path, or "" when none is. Every other module in this
    # tab keys off it.
    campaign_path <- reactiveVal("")
    # Bumped whenever anything writes, so views refresh without each of them
    # having to know who wrote.
    refresh <- reactiveVal(0L)

    bump <- function() refresh(shiny::isolate(refresh()) + 1L)

    # --- Opening an existing campaign ---------------------------------------
    picked <- folder_picker(
      input,
      session,
      "open_campaign",
      title = "Open a KiwiMS campaign",
      filter = campaign_file_filter(),
      files_only = TRUE,
      on_unavailable = function() {
        show_toast(
          title = "Could not open the file dialog.",
          text = NULL, type = "error", timer = 4000, timerProgressBar = TRUE
        )
      }
    )

    observeEvent(picked(), {
      path <- picked()
      req(length(path) == 1L, nzchar(path))

      info <- tryCatch(
        open_campaign_db(path),
        error = function(e) {
          show_toast(
            title = conditionMessage(e),
            text = NULL, type = "error", timer = 6000, timerProgressBar = TRUE
          )
          write_log(paste("Campaign could not be opened:", conditionMessage(e)))
          NULL
        }
      )
      if (is.null(info)) {
        return()
      }

      campaign_path(path)
      bump()
      write_log(paste("Campaign opened:", info$name))

      # Only when the campaign was created with that asked for. Opening a
      # file is not by itself a request to change what every other tab runs
      # on.
      #
      # After the campaign is open, and guarded, both for the same reason:
      # the settings store is a file too, and if it cannot be written -- a
      # second KiwiMS holding it, a redirected profile that is offline --
      # the error would escape the observer and tear the session down before
      # campaign_path() ever ran. The operator would see a campaign that
      # will not open, with no way to reach the switch that would stop it
      # trying, because that switch lives inside the campaign.
      if (campaign_auto_apply(path)) {
        applied <- tryCatch(
          {
            apply_campaign_settings(path)
            TRUE
          },
          error = function(e) {
            write_log(paste(
              "Campaign settings not applied on open:", conditionMessage(e)
            ))
            show_toast(
              title = "The campaign opened, but its settings could not be applied.",
              text = NULL, type = "warning", timer = 6000,
              timerProgressBar = TRUE
            )
            FALSE
          }
        )
        if (isTRUE(applied)) {
          write_log(paste("Campaign settings applied on open:", info$name))
        }
      }
      show_toast(
        title = paste("Opened", info$name),
        text = NULL, type = "success", timer = 3000, timerProgressBar = TRUE
      )
    })

    # --- Creating a new campaign --------------------------------------------
    # The dialog picks a folder; the name is typed. The Windows file dialog
    # KiwiMS ships is an *open* dialog, so there is no save-as to ask for a
    # new file name -- and a folder plus a name is in any case less likely to
    # end with the operator overwriting an existing campaign by accident.
    new_folder <- reactiveVal("")
    folder_picked <- folder_picker(
      input,
      session,
      "pick_new_folder",
      title = "Where should the campaign file go?",
      on_unavailable = function() {
        show_toast(
          title = "Could not open the folder dialog.",
          text = NULL, type = "error", timer = 4000, timerProgressBar = TRUE
        )
      }
    )
    observeEvent(folder_picked(), {
      p <- folder_picked()
      if (length(p) == 1L && nzchar(p)) {
        new_folder(p)
      }
    })

    observeEvent(input$new_campaign, {
      new_folder("")
      # Seeded from what the operator is already working with, so the common
      # case is to confirm rather than to fill in.
      seed <- read_user_settings()
      unidec <- unidec_values(
        conf_values(stored_unidec_conf()$lines), seed$deconv_unidec
      )
      fields <- settings_form(ns)
      showModal(div(class = "settings-modal", modalDialog(
        title = "New screening campaign",
        easyClose = FALSE,
        size = "xl",
        div(
          textInput(
            ns("new_name"), "Campaign name",
            placeholder = "RACA covalent fragment screen"
          ),
          textAreaInput(
            ns("new_objective"), "Objective (optional)",
            placeholder = paste(
              "What this campaign is meant to establish, e.g.",
              "identify covalent binders of RACA Cys253."
            ), height = "70px"
          ),
          div(
            class = "d-flex align-items-center gap-3 mb-3",
            actionButton(
              ns("pick_new_folder"), "Choose folder",
              icon = icon("folder-open"),
              class = "flex-shrink-0"
            ),
            uiOutput(ns("new_folder_display"))
          ),
          # Every experiment in a campaign is ranked against every other, so
          # the parameters that move a ranking are settled once, here, rather
          # than drifting run by run.
          #
          # The same fields the Settings dialog offers, built by the same
          # code (settings_form.R): a campaign is only reproducible if the
          # parameters it records are the ones the app actually runs, and
          # two hand-written copies of the same form is how that stops
          # being true. What a campaign does not get is a profile to pick
          # between -- it is given one of its own, named after it.
          div(
            class = "campaign-settings-note small text-muted",
            "These become the campaign's own settings profile, named after",
            "it, and are applied while it is open."
          ),
          settings_analysis_sections(ns, fields, seed, unidec,
                                     mode = "campaign"),
          checkboxInput(
            ns("new_auto_apply"),
            "Apply these settings whenever this campaign is opened",
            value = FALSE
          )
        ),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton(ns("create_campaign"), "Create", class = "btn-primary")
        )
      )))
    })

    # The deconvolution parameters of the new-campaign dialog stay locked
    # until the operator says they are editing them, exactly as the
    # Deconvolution module's own card locks them. Locked fields still hold
    # the session's values, which is what the campaign records.
    observe({
      if (isTRUE(input$settings_show_advanced)) {
        enable(selector = ".settings-params-adv .settings-param", asis = TRUE)
      } else {
        disable(selector = ".settings-params-adv .settings-param", asis = TRUE)
      }
    })

    output$new_folder_display <- renderUI({
      folder <- new_folder()
      if (!nzchar(folder)) {
        return(span(class = "small text-muted", "No folder chosen yet."))
      }
      name <- trimws(input$new_name %||% "")
      file <- if (nzchar(name)) {
        file.path(folder, paste0(safe_file_name(name), ".", CAMPAIGN_EXT))
      } else {
        folder
      }
      span(class = "small font-monospace text-break", file)
    })

    observeEvent(input$create_campaign, {
      name <- trimws(input$new_name %||% "")
      folder <- new_folder()

      if (!nzchar(name)) {
        show_toast(
          title = "Give the campaign a name.",
          text = NULL, type = "warning", timer = 3000, timerProgressBar = TRUE
        )
        return()
      }
      if (!nzchar(folder) || !dir.exists(folder)) {
        show_toast(
          title = "Choose a folder for the campaign file.",
          text = NULL, type = "warning", timer = 3000, timerProgressBar = TRUE
        )
        return()
      }

      # Read before the file is created: a threshold the fit cannot use is
      # worth saying so about while the dialog is still open, not after a
      # campaign exists carrying it.
      #
      # Read by the same code that built the fields (settings_form.R), so
      # the campaign records what the form showed rather than a second
      # reading of it that can fall behind.
      values <- settings_read_analysis(input, read_user_settings())
      entered <- settings_read_unidec(input, unidec_defaults)
      base <- unidec_values(conf_values(stored_unidec_conf()$lines))
      values$deconv_unidec <- entered[!mapply(identical, entered, base)]

      for (key in prompted_settings()) {
        value <- values[[key]]
        if (!length(value) || is.na(value[1])) {
          next
        }
        problem <- setting_problem(key, value[1])
        if (!is.null(problem)) {
          show_toast(
            title = paste0(setting_label(key), ": ", problem),
            text = NULL, type = "warning", timer = 5000,
            timerProgressBar = TRUE
          )
          return()
        }
      }

      path <- file.path(folder, paste0(safe_file_name(name), ".", CAMPAIGN_EXT))
      created <- tryCatch(
        create_campaign_db(
          path,
          name = name,
          objective = trimws(input$new_objective %||% ""),
          kiwims_version = app_version()
        ),
        error = function(e) {
          show_toast(
            title = conditionMessage(e),
            text = NULL, type = "error", timer = 6000, timerProgressBar = TRUE
          )
          NULL
        }
      )
      if (is.null(created)) {
        return()
      }

      # Written after the file exists, and never allowed to take the campaign
      # down with it: a campaign without settings is usable, a half-created
      # one is not.
      #
      # The campaign gets a settings profile of its own and works under it
      # from the start. The operator has just said what this campaign is to
      # be analysed under, so the alternative -- recording that and then
      # running the next experiment under something else -- is the mistake
      # the campaign exists to prevent. Their own profile is untouched and
      # one click away in the Settings modal.
      tryCatch(
        {
          campaign_settings_write(path, values)
          campaign_set_auto_apply(path, isTRUE(input$new_auto_apply))
          apply_campaign_settings(path)
          log_campaign_event(
            path, "settings_recorded", "settings", NA_character_,
            paste("Profile", campaign_profile_name(name))
          )
        },
        error = function(e) {
          write_log(paste("Campaign settings not stored:", conditionMessage(e)))
        }
      )

      removeModal()
      campaign_path(path)
      bump()
      write_log(paste("Campaign created:", name))
      # The settings profile changing under them is the one thing here they
      # would otherwise find out about by accident.
      show_toast(
        title = paste("Created", name),
        text = "Its settings profile is now the active one.",
        type = "success", timer = 4000, timerProgressBar = TRUE
      )
    })

    observeEvent(input$close_campaign, {
      if (!nzchar(campaign_path())) {
        return()
      }
      write_log("Campaign closed")
      campaign_path("")
      bump()
    })

    # --- What the sidebar shows ---------------------------------------------
    output$campaign_state <- renderUI({
      refresh()
      path <- campaign_path()
      if (!nzchar(path)) {
        return(p(class = "small text-muted mb-0", "No campaign open"))
      }
      # The file can go away while it is open -- a network share, a tidy-up.
      # Say so rather than letting every panel error in turn.
      if (!file.exists(path)) {
        return(status_line("err", "The campaign file is no longer there."))
      }

      info <- campaign_info(path)
      div(
        class = "text-break",
        div(class = "fw-bold", info$name),
        if (isTruthy(info$objective)) div(class = "small", info$objective),
        div(class = "small font-monospace text-muted", basename(path))
      )
    })

    # Which part of the campaign the main panel is showing. It lives in the
    # sidebar because a campaign has five areas and each has several cards:
    # as one tabset they were a strip of tabs over a column two screens
    # tall. Area here, sections as tabs there, and each screen holds one
    # thing.
    area <- reactiveVal(CAMPAIGN_AREAS[[1]])
    observeEvent(input$area, area(input$area))

    # Rendered off the path rather than off refresh(), so writing to the
    # campaign does not rebuild the navigation under the operator's cursor.
    output$campaign_nav <- renderUI({
      path <- campaign_path()
      if (!nzchar(path)) {
        return(NULL)
      }
      sidebar_section(
        "Campaign Areas",
        div(
          class = "interface-select",
          radioButtons(
            inputId = ns("area"),
            label = NULL,
            choices = CAMPAIGN_AREAS,
            selected = isolate(area())
          )
        )
      )
    })

    reactiveValues(
      path = reactive(campaign_path()),
      refresh = reactive(refresh()),
      area = reactive(area()),
      bump = bump
    )
  })
}

# The areas of a campaign, in the order they are worked through: define the
# target, load the compounds, plan the plates, read the results. Overview
# leads because it is what an operator returning to a campaign wants first.
CAMPAIGN_AREAS <- c(
  Overview = "overview",
  Target = "target",
  Library = "library",
  Plan = "plan",
  Results = "results",
  Settings = "settings"
)

# One of the three file actions: an icon, with its label on hover. The icons
# are the universal three, so the words are worth less than the space.
file_action <- function(id, icon_name, label) {
  tooltip(
    actionButton(
      id, label = NULL, icon = icon(icon_name), `aria-label` = label
    ),
    label,
    placement = "bottom"
  )
}


# A campaign name becomes a file name, and operators name campaigns with
# colons and slashes ("RACA: fragment set 3/4"). Strip what Windows refuses
# rather than letting the file dialog fail with a path error.
safe_file_name <- function(name) {
  out <- gsub('[<>:"/\\\\|?*]', "-", trimws(name))
  out <- gsub("\\s+", " ", out)
  out <- substr(out, 1, 120)
  if (!nzchar(out)) "campaign" else out
}

`%||%` <- function(x, y) if (is.null(x)) y else x
