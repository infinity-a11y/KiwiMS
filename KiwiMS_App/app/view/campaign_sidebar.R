# app/view/campaign_sidebar.R
#
# Which campaign is open, and the actions that apply to the whole of it.
#
# A campaign is a file the operator keeps, not state the app owns, so the
# sidebar leads with the file: create one, open one, see which one is open,
# close it. Everything else in the module is disabled until one is, because
# every other action writes to it.

box::use(
  bslib[sidebar, tooltip],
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
    observeEvent,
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
  shinyjs[disable, enable],
  shinyWidgets[show_toast],
)

box::use(
  app / logic / campaign_db[
    app_version,
    campaign_file_filter,
    CAMPAIGN_EXT,
    campaign_info,
    create_campaign_db,
    is_campaign_db,
    open_campaign_db,
  ],
  app / logic / campaign_settings[
    apply_campaign_settings,
    campaign_auto_apply,
    campaign_set_auto_apply,
    campaign_settings_write,
    setting_label,
  ],
  app / logic / conversion_functions[hit_preference_choices],
  app / logic / folder_picker[folder_picker],
  app / logic / logging[write_log],
  app / logic / user_settings[read_user_settings],
)

#' @export
ui <- function(id) {
  ns <- NS(id)

  sidebar(
    class = "deconvolution-sidebar",
    width = "18%",
    div(
      class = "deconvolution-sidebar-ui campaign-sidebar",
      div(
        class = "sidebar-section",
        div(
          class = "sidebar-title custom-sidebar-title campaign-file-title",
          span("File"),
          # What a campaign is belongs on hover, not in three lines of prose
          # above every control. The sidebar is 270px wide; prose here costs
          # more than it tells someone who has already opened the tab.
          tooltip(
            div(
              class = "tooltip-bttn",
              tags$button(
                type = "button",
                class = "btn",
                `aria-label` = "What a campaign is",
                icon("circle-info")
              )
            ),
            paste(
              "A campaign is one file holding its target, compounds, plates",
              "and every experiment registered against it."
            ),
            placement = "right"
          )
        ),
        div(
          class = "campaign-file-actions",
          file_action(ns("new_campaign"), "plus", "New campaign"),
          file_action(ns("open_campaign"), "folder-open", "Open campaign"),
          file_action(ns("close_campaign"), "xmark", "Close campaign")
        ),
        uiOutput(ns("campaign_state"))
      ),
      uiOutput(ns("campaign_nav"))
    )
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
      showModal(modalDialog(
        title = "New screening campaign",
        easyClose = FALSE,
        size = "m",
        div(
          textInput(
            ns("new_name"), "Campaign name",
            placeholder = "RACA covalent fragment screen",
            width = "100%"
          ),
          textAreaInput(
            ns("new_objective"), "Objective (optional)",
            placeholder = paste(
              "What this campaign is meant to establish, e.g.",
              "identify covalent binders of RACA Cys253."
            ),
            width = "100%", height = "70px"
          ),
          div(
            class = "campaign-folder-row",
            actionButton(
              ns("pick_new_folder"), "Choose folder",
              icon = icon("folder-open")
            ),
            uiOutput(ns("new_folder_display"))
          ),
          # Every experiment in a campaign is ranked against every other, so
          # the parameters that move a ranking are settled once, here, rather
          # than drifting run by run. The rest of the settings come from the
          # session as it stands; this records all of them.
          #
          # No rule above this: the dialog's body scrolls at 800px tall, and
          # the 30px a rule and its margins cost are exactly what pushes the
          # checkbox below the fold, where nobody finds it.
          div(
            class = "campaign-settings-row",
            numericInput(
              ns("new_peak_tolerance"), setting_label("peak_tolerance"),
              value = seed$peak_tolerance, min = 0.1, step = 0.1
            ),
            numericInput(
              ns("new_max_multiples"), setting_label("max_multiples"),
              value = seed$max_multiples, min = 1, max = 20, step = 1
            ),
            selectInput(
              ns("new_hit_preference"), setting_label("hit_preference"),
              choices = hit_preference_choices(),
              selected = seed$hit_preference
            )
          ),
          checkboxInput(
            ns("new_auto_apply"),
            "Apply these settings whenever this campaign is opened",
            value = FALSE
          )
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("create_campaign"), "Create", class = "btn-primary")
        )
      ))
    })

    output$new_folder_display <- renderUI({
      folder <- new_folder()
      if (!nzchar(folder)) {
        return(span(class = "sidebar-desc-label", "No folder chosen yet."))
      }
      name <- trimws(input$new_name %||% "")
      file <- if (nzchar(name)) {
        file.path(folder, paste0(safe_file_name(name), ".", CAMPAIGN_EXT))
      } else {
        folder
      }
      span(class = "campaign-path-preview", file)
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
      tryCatch(
        {
          values <- read_user_settings()
          prompted <- list(
            peak_tolerance = input$new_peak_tolerance,
            max_multiples = input$new_max_multiples,
            hit_preference = input$new_hit_preference
          )
          for (key in names(prompted)) {
            value <- prompted[[key]]
            if (length(value) && !is.na(value[1])) {
              values[[key]] <- value[1]
            }
          }
          campaign_settings_write(path, values)
          campaign_set_auto_apply(path, isTRUE(input$new_auto_apply))
          if (isTRUE(input$new_auto_apply)) {
            apply_campaign_settings(path)
          }
        },
        error = function(e) {
          write_log(paste("Campaign settings not stored:", conditionMessage(e)))
        }
      )

      removeModal()
      campaign_path(path)
      bump()
      write_log(paste("Campaign created:", name))
      show_toast(
        title = paste("Created", name),
        text = NULL, type = "success", timer = 3000, timerProgressBar = TRUE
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
        return(div(
          class = "campaign-state empty",
          span("No campaign open")
        ))
      }
      # The file can go away while it is open -- a network share, a tidy-up.
      # Say so rather than letting every panel error in turn.
      if (!file.exists(path)) {
        return(div(
          class = "campaign-state missing",
          span("The campaign file is no longer there.")
        ))
      }

      info <- campaign_info(path)
      div(
        class = "campaign-state open",
        div(class = "campaign-name", info$name),
        if (isTruthy(info$objective)) {
          div(class = "campaign-objective", info$objective)
        },
        div(class = "campaign-file", basename(path))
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
      div(
        class = "sidebar-section",
        div(
          class = "result-interface-selector-ui campaign-nav",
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

# One of the three file actions: an icon, with its label on hover. Three
# labelled buttons stacked took a third of the sidebar; the words are worth
# less here than the space, because the icons are the universal three and
# the label is one hover away.
file_action <- function(id, icon_name, label) {
  tooltip(
    div(
      class = "campaign-file-action",
      actionButton(id, label = NULL, icon = icon(icon_name))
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
