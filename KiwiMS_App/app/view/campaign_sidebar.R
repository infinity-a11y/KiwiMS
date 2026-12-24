# app/view/campaign_sidebar.R
#
# Which campaign is open, and the actions that apply to the whole of it.
#
# A campaign is a file the operator keeps, not state the app owns, so the
# sidebar leads with the file: create one, open one, see which one is open,
# close it. Everything else in the module is disabled until one is, because
# every other action writes to it.

box::use(
  bslib[sidebar],
  shiny[
    actionButton,
    div,
    icon,
    isTruthy,
    moduleServer,
    NS,
    observeEvent,
    reactive,
    reactiveVal,
    reactiveValues,
    renderUI,
    req,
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
    campaign_counts,
    campaign_file_filter,
    CAMPAIGN_EXT,
    campaign_info,
    create_campaign_db,
    is_campaign_db,
    open_campaign_db,
  ],
  app / logic / folder_picker[folder_picker],
  app / logic / helper_functions[get_kiwims_version],
  app / logic / logging[write_log],
)

#' @export
ui <- function(id) {
  ns <- NS(id)

  sidebar(
    class = "deconvolution-sidebar",
    width = "18%",
    div(
      class = "deconvolution-sidebar-ui",
      div(
        class = "sidebar-section",
        div(class = "sidebar-title custom-sidebar-title", "Campaign"),
        div(
          class = "sidebar-desc-label",
          paste(
            "A campaign is one file holding its target, compounds, plates",
            "and every experiment registered against it."
          )
        ),
        uiOutput(ns("campaign_state"))
      ),
      div(
        class = "sidebar-section",
        div(class = "sidebar-title custom-sidebar-title", "File"),
        div(
          class = "log-button repeat",
          actionButton(ns("new_campaign"), "New", icon = icon("plus"))
        ),
        div(
          class = "log-button",
          actionButton(ns("open_campaign"), "Open", icon = icon("folder-open"))
        ),
        div(
          class = "log-button",
          actionButton(ns("close_campaign"), "Close", icon = icon("xmark"))
        )
      ),
      uiOutput(ns("campaign_counts"))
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
          kiwims_version = unname(get_kiwims_version()["version"])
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

    output$campaign_counts <- renderUI({
      refresh()
      path <- campaign_path()
      req(nzchar(path), file.exists(path))

      counts <- campaign_counts(path)
      rows <- list(
        c("Targets", counts$targets),
        c("Compounds", counts$compounds),
        c("Plates", counts$plates),
        c("Experiments", counts$experiments),
        c("Compounds measured", counts$compounds_measured)
      )

      div(
        class = "sidebar-section",
        div(class = "sidebar-title custom-sidebar-title", "Contents"),
        div(
          class = "session-info",
          lapply(rows, function(r) {
            div(
              class = "session-info-row",
              span(class = "session-info-label", r[1]),
              span(class = "session-info-value", r[2])
            )
          })
        )
      )
    })

    reactiveValues(
      path = reactive(campaign_path()),
      refresh = reactive(refresh()),
      bump = bump
    )
  })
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
