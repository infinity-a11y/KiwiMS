# app/view/log_view.R

box::use(
  bslib[nav_menu, nav_panel],
  shiny[
    div,
    HTML,
    isolate,
    moduleServer,
    NS,
    observe,
    observeEvent,
    reactiveVal,
    renderUI,
    tags,
    uiOutput,
  ],
  clipr[write_clip],
  shinyWidgets[show_toast],
)

box::use(
  app / logic / logging[get_log, get_session_dir, format_log, tail_lines],
  app / logic / ui_components[tabset],
)

# Lines of a log shown at first, its last ones, and how many "Load more" adds
# (Show File opens the whole file). The console logs grow with every
# deconvolution, and every log of the session is on the page.
log_lines_step <- 500
# Lines the Clipboard button copies at least
log_lines_copy <- 5000

#' @export
ui <- function(id) {
  ns <- NS(id)

  uiOutput(ns("log_tabs"), fill = TRUE)
}

# The log files of the current session (its folder, see logging.R), as tabs:
# data.frame(value, label, path, kind, run) in the order shown. A
# deconvolution run has its process log (and, from earlier versions, a
# workers log); `run` names it. The
# console and launcher logs always have a tab: only KiwiMS.exe writes them, so
# a session started otherwise (from R) says so in place of the log. What
# bypassed R's console (console_stderr.log, mostly empty) is shown below it.
session_log_files <- function() {
  dir <- get_session_dir()
  files <- if (dir.exists(dir)) list.files(dir, full.names = TRUE) else character(0)
  fixed <- data.frame(
    value = c("session", "console", "launcher"),
    label = c("Session Log", "R Console", "Launcher"),
    path = c(get_log(), file.path(dir, c("console.log", "launcher.log"))),
    kind = c("session", "text", "text"),
    run = NA_character_,
    extra = c(NA_character_, file.path(dir, "console_stderr.log"), NA_character_)
  )

  runs <- files[grepl("^deconvolution_\\d{6}(_workers)?\\.log$", basename(files))]
  if (!length(runs)) {
    return(fixed)
  }
  runs <- runs[order(basename(runs))]
  stamp <- sub("^deconvolution_(\\d{6}).*$", "\\1", basename(runs))
  time <- paste(
    substr(stamp, 1, 2),
    substr(stamp, 3, 4),
    substr(stamp, 5, 6),
    sep = ":"
  )
  workers <- grepl("_workers\\.log$", basename(runs))
  decon <- data.frame(
    value = sub("\\.log$", "", basename(runs)),
    label = ifelse(workers, "Workers", "Process"),
    path = runs,
    kind = rep("text", length(runs)),
    run = paste("Run", time),
    extra = NA_character_
  )
  rbind(fixed, decon)
}

# A log's last `n` lines for display, and whether there are more
#' @export
read_log <- function(path, n = log_lines_step) {
  if (!file.exists(path)) {
    if (identical(path, get_log())) {
      return(list(lines = "No logs yet.", more = FALSE))
    }
    return(list(
      lines = paste(
        "Not written in this session: KiwiMS.exe writes this log, and this",
        "session was not started with it (its console output is in the R",
        "console)."
      ),
      more = FALSE
    ))
  }
  log <- tail_lines(path, n)
  if (is.null(log)) {
    return(list(lines = "Log not readable.", more = FALSE))
  }
  if (!length(log$lines)) {
    log$lines <- "Nothing written yet."
  }
  log
}

# `more_id` is the input "Load more" sets, to the tab it was clicked in
log_panel_body <- function(entry, n, more_id) {
  log <- read_log(entry$path, n)
  text <- paste(log$lines, collapse = "\n")
  div(
    class = "log-view",
    if (log$more) {
      div(
        class = "fst-italic mb-2",
        sprintf(
          "The last %d lines are shown - Show File opens the whole log. ",
          length(log$lines)
        ),
        tags$button(
          type = "button",
          class = "btn btn-default btn-sm",
          onclick = sprintf(
            "Shiny.setInputValue('%s', '%s', {priority: 'event'});",
            more_id,
            entry$value
          ),
          "Load more"
        )
      )
    },
    if (entry$kind == "session") {
      HTML(format_log(text))
    } else {
      div(class = "log-text", text)
    },
    extra_log(entry$extra, n)
  )
}

# A second log shown below the first, when it has anything in it
extra_log <- function(path, n) {
  if (is.na(path) || !file.exists(path)) {
    return(NULL)
  }
  log <- read_log(path, n)
  # The launcher creates the file with a byte order mark alone
  written <- nzchar(trimws(sub("^﻿", "", log$lines)))
  if (!any(written) || identical(log$lines, "Nothing written yet.")) {
    return(NULL)
  }
  div(
    class = "mt-4",
    div(
      class = "fst-italic mb-2",
      paste0("Written outside R's console (", basename(path), "):")
    ),
    div(class = "log-text", paste(log$lines, collapse = "\n"))
  )
}

#' @export
server <- function(id, active_tab_reactive, log_buttons) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    files <- reactiveVal(NULL)
    # Lines shown of each log, by its tab; log_lines_step where not set
    shown <- new.env()
    lines_shown <- function(value) {
      if (is.null(shown[[value]])) log_lines_step else shown[[value]]
    }
    panel_body <- function(entry) {
      log_panel_body(entry, lines_shown(entry$value), ns("load_more"))
    }

    # The logs as they are now, while the Logs tab is open or on Refresh. A
    # failure is shown in place of the logs: the view that helps with a
    # problem must not end the session itself.
    refresh <- function() {
      tryCatch(
        refresh_tabs(),
        error = function(e) {
          output$log_tabs <- renderUI(
            div(
              class = "log-view",
              "The logs could not be shown: ",
              conditionMessage(e),
              ". Show File opens the session log."
            )
          )
        }
      )
    }

    refresh_tabs <- function() {
      entries <- session_log_files()
      files(entries)
      # Also when only the content of the files has changed
      isolate(allow_actions())
      selected <- isolate(input$log_file)
      if (is.null(selected) || !selected %in% entries$value) {
        selected <- "session"
      }
      panels <- lapply(seq_len(nrow(entries))[is.na(entries$run)], function(i) {
        nav_panel(entries$label[i], panel_body(entries[i, ]), value = entries$value[i])
      })
      runs <- entries[!is.na(entries$run), ]
      menu <- if (nrow(runs)) {
        do.call(
          nav_menu,
          c(
            list(title = "Deconvolution"),
            lapply(seq_len(nrow(runs)), function(i) {
              nav_panel(
                paste(runs$run[i], "·", runs$label[i]),
                panel_body(runs[i, ]),
                value = runs$value[i]
              )
            })
          )
        )
      }
      output$log_tabs <- renderUI({
        do.call(
          tabset,
          c(
            list(id = ns("log_file"), selected = selected),
            panels,
            if (!is.null(menu)) list(menu)
          )
        )
      })
    }

    observe({
      if (identical(active_tab_reactive(), "Logs")) {
        refresh()
      }
    })

    observeEvent(log_buttons$refresh(), {
      if (identical(active_tab_reactive(), "Logs")) {
        refresh()
      }
    })

    observeEvent(input$load_more, {
      value <- input$load_more
      # Only a log listed: the value comes from the browser
      if (length(value) == 1 && value %in% files()$value) {
        shown[[value]] <- lines_shown(value) + log_lines_step
        refresh()
      }
    })

    # The log of the tab shown
    shown_path <- function() {
      entries <- files()
      # Neither is set before the tabs are drawn
      if (is.null(entries) || is.null(input$log_file)) {
        return(get_log())
      }
      at <- match(input$log_file, entries$value)
      if (is.na(at)) get_log() else entries$path[at]
    }

    allow_actions <- function() {
      log_buttons$allow(isTRUE(file.size(shown_path()) > 0))
    }
    observe(allow_actions())

    # Neither may end the session either (no clipboard, no program for .log)
    observeEvent(log_buttons$copy(), {
      copied <- tryCatch(
        {
          log <- read_log(
            shown_path(),
            max(log_lines_copy, unlist(as.list(shown)))
          )
          write_clip(
            c(
              if (log$more) {
                paste(
                  "Last", length(log$lines), "lines of", shown_path(),
                  "(earlier lines left out)"
                )
              },
              log$lines
            ),
            allow_non_interactive = TRUE
          )
          TRUE
        },
        error = function(e) FALSE
      )
      show_toast(
        if (copied) "Log copied to the clipboard" else "The log could not be copied",
        text = NULL,
        type = if (copied) "success" else "error",
        timer = 3000,
        timerProgressBar = TRUE
      )
    })

    observeEvent(log_buttons$show_file(), {
      try(
        {
          path <- shown_path()
          if (file.exists(path)) {
            shell.exec(normalizePath(path))
          }
        },
        silent = TRUE
      )
    })
  })
}
