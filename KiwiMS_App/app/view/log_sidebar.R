# app/view/log_sidebar.R

box::use(
  bslib[tooltip],
  shiny[
    actionButton,
    actionLink,
    div,
    icon,
    moduleServer,
    NS,
    observeEvent,
    reactiveValues,
    reactive,
    renderText,
    span,
    verbatimTextOutput,
    withReactiveDomain,
  ],
  shinyjs[toggleState],
)

box::use(
  app / logic / folder_picker[open_folder],
  app / logic / logging[get_session_dir, get_session_id, get_session_start],
  app / logic / ui_components[sidebar_section, workspace_sidebar],
)

session_row <- function(label, value) {
  div(
    class = "d-flex justify-content-between small",
    span(label),
    span(class = "font-monospace", value)
  )
}

#' @export
ui <- function(id) {
  ns <- NS(id)
  button <- function(id, label, symbol) {
    actionButton(ns(id), label, icon = icon(symbol), class = "w-100")
  }

  workspace_sidebar(
    sidebar_section(
      "Current Session",
      div(
        session_row("Date", format(Sys.Date(), "%Y-%m-%d")),
        session_row("Started", format(get_session_start(), "%H:%M:%S")),
        session_row("ID", get_session_id())
      )
    ),
    sidebar_section(
      "Log Actions",
      button("refresh_logs", "Refresh", "repeat"),
      button("copy_logs", "Clipboard", "clipboard"),
      button("show_log_file", "Show File", "magnifying-glass")
    ),
    sidebar_section(
      "Session Folder",
      div(class = "path-field", verbatimTextOutput(ns("log_dir_display"))),
      tooltip(
        actionLink(
          ns("open_log_dir"),
          "Open Folder",
          icon = icon("folder-open"),
          class = "small"
        ),
        "Click to open in File Explorer",
        placement = "bottom"
      )
    )
  )
}

#' @export
server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$log_dir_display <- renderText({
      normalizePath(get_session_dir(), winslash = "\\", mustWork = FALSE)
    })

    observeEvent(input$open_log_dir, {
      if (dir.exists(get_session_dir())) {
        open_folder(get_session_dir())
      }
    })

    refresh_logs <- reactive({
      input$refresh_logs
    })

    copy_logs <- reactive({
      input$copy_logs
    })

    # Clipboard and Show File act on the log shown in the Logs view
    # (log_view.R), which knows which one that is
    reactiveValues(
      refresh = refresh_logs,
      copy = copy_logs,
      show_file = reactive(input$show_log_file),
      # Both need a written log
      allow = function(written) {
        # Called by log_view.R, whose ids the buttons are not among
        withReactiveDomain(session, {
          toggleState("copy_logs", written)
          toggleState("show_log_file", written)
        })
      }
    )
  })
}
