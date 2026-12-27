# app/logic/folder_picker.R
#
# Directory selection that does no filesystem work in the R process.
#
# It replaces shinyFiles for the deconvolution sidebar. shinyFiles resolves the
# browser tree server side: traverseDirs() runs dir_ls() plus a dir.exists()
# stat on every entry of every *expanded* node, and re-walks the whole expanded
# tree on every click rather than just the node being opened. Measured on a
# local SSD that is ~2900 stat calls for a three-level tree. Each of those is a
# network round trip when the profile is redirected or a share is mapped, and
# because R is single threaded it runs inside the Shiny observer - so the
# sidebar, the menu and every other output freeze along with the picker.
#
# Here the shell enumerates instead, in its own process, lazily, with its own
# handling of offline shares. R spawns it, then polls a result file every
# 250 ms; between polls the session stays fully reactive.

box::use(
  processx[process],
  shiny,
  shinyjs[disable, enable],
)

# Resolved against this module's own directory, not the working directory.
# The launcher (dev/launcher/KiwiMS.Launcher.cs) and dev/dev_mode.R's runApp() do not have to agree on getwd(), and
# a wd-relative path fails in the worst possible way here: file.exists() is
# FALSE, no dialog opens, and the button silently does nothing.
script_path <- function() {
  candidate <- tryCatch(box::file("select_folder.ps1"), error = function(e) "")
  if (length(candidate) == 1L && nzchar(candidate) && file.exists(candidate)) {
    return(candidate)
  }
  # box::file() only works while loaded as a module; keep the old path for a
  # plain source() (the unit tests do this).
  file.path("app", "logic", "select_folder.ps1")
}

# KiwiMS.FolderDialog.exe next to KiwiMS.exe in the application root, or ""
# when it is not there (dev mode before dev/build-launcher.ps1 has run). It
# shows the same dialog as select_folder.ps1, compiled once at build time
# (dev/launcher/KiwiMS.FolderDialog.cs) instead of by PowerShell on every
# click: it opens in a fraction of a second rather than one to three, and
# without PowerShell compiling C# at run time, which security software
# inspects and AppLocker/WDAC can refuse. The script stays as the fallback.
dialog_exe_path <- function() {
  exe <- file.path(dirname(dirname(dirname(script_path()))), "KiwiMS.FolderDialog.exe")
  if (file.exists(exe)) normalizePath(exe, winslash = "\\") else ""
}

#' @export
folder_dialog_available <- function() {
  Sys.info()[["sysname"]] == "Windows" &&
    (nzchar(dialog_exe_path()) || file.exists(script_path()))
}

# Opens a folder in Explorer. Windows leaves the window of a background process
# behind the browser, so KiwiMS.FolderDialog.exe then lifts it above; without
# the exe it stays behind.
#' @export
open_folder <- function(dir) {
  if (.Platform$OS.type != "windows") {
    return(utils::browseURL(dir))
  }
  shell.exec(dir)
  exe <- dialog_exe_path()
  if (nzchar(exe)) {
    # cleanup: it outlives this call, and must not be killed by the next gc()
    try(process$new(exe, c("--raise", dir), cleanup = FALSE), silent = TRUE)
  }
  invisible(NULL)
}

# "OK\n<path>" or "CANCEL", UTF-8 without BOM. Paths here routinely carry
# umlauts, so the connection has to be opened with an explicit encoding.
read_result <- function(out) {
  con <- file(out, encoding = "UTF-8")
  on.exit(try(close(con), silent = TRUE), add = TRUE)

  lines <- tryCatch(
    readLines(con, warn = FALSE),
    warning = function(w) NULL,
    error = function(e) NULL
  )
  lines <- lines[nzchar(trimws(lines))]

  if (!length(lines) || identical(trimws(lines[1]), "CANCEL")) {
    return(list(status = "cancel", path = NULL))
  }
  if (length(lines) < 2L) {
    return(list(status = "error", path = NULL))
  }

  # parseDirPath() used to hand the rest of the app forward slashes; keep that
  # so nothing downstream has to learn a second path flavour.
  list(status = "ok", path = gsub("\\\\", "/", trimws(lines[2])))
}

#' Open the shell dialog.
#'
#' `filter` is a WinForms filter string (see ms_formats$ms_file_filter()). With
#' one the dialog lists matching files as well as folders, so a single file can
#' be chosen as the sample; without one it is the folder picker it has always
#' been. Folders stay selectable either way, through a "Select Folder" button
#' next to Open, unless `files_only` leaves that out. With `save` it asks for a
#' file to write, which may exist, and `initial_dir` is the proposed file.
#'
#' @export
start_folder_dialog <- function(
  initial_dir = NULL,
  title = "Select folder",
  filter = NULL,
  files_only = FALSE,
  save = FALSE
) {
  out <- tempfile(pattern = "kiwims_folder_", fileext = ".txt")
  # A saved path can point at a share that has since gone away; the dialog
  # treats the start folder as advisory, so passing a stale one is harmless.
  has_initial <- !is.null(initial_dir) &&
    length(initial_dir) == 1L &&
    !is.na(initial_dir) &&
    nzchar(initial_dir)
  has_filter <- length(filter) == 1L && !is.na(filter) && nzchar(filter)

  exe <- dialog_exe_path()
  if (nzchar(exe)) {
    args <- c("--out", out, "--title", title)
    if (has_initial) {
      args <- c(args, "--initial", initial_dir)
    }
    if (has_filter) {
      args <- c(args, "--filter", filter, if (files_only) "--files-only")
    }
    if (save) {
      args <- c(args, "--save")
    }
    proc <- tryCatch(
      process$new(exe, args),
      error = function(e) {
        message(
          "[WARN] Could not start KiwiMS.FolderDialog.exe (",
          conditionMessage(e), "); trying the PowerShell dialog."
        )
        NULL
      }
    )
    if (!is.null(proc)) {
      message("[INFO] Folder dialog opened (pid ", proc$get_pid(), ").")
      return(list(proc = proc, out = out))
    }
  }

  script <- script_path()
  if (!file.exists(script)) {
    message(
      "[WARN] Folder dialog script not found at '", script,
      "' (working directory: ", getwd(), ")."
    )
    return(NULL)
  }

  args <- c(
    "-NoProfile",
    # The shell dialog is apartment threaded; powershell.exe already defaults to
    # STA, but -Sta makes that independent of how the host was configured.
    "-Sta",
    "-ExecutionPolicy",
    "Bypass",
    "-WindowStyle",
    "Hidden",
    "-File",
    normalizePath(script, winslash = "\\"),
    "-OutFile",
    out,
    "-Title",
    title
  )

  if (has_initial) {
    args <- c(args, "-InitialDir", initial_dir)
  }
  if (has_filter) {
    args <- c(args, "-Filter", filter, if (files_only) "-FilesOnly")
  }
  if (save) {
    args <- c(args, "-Save")
  }

  # Deliberately no windows_hide_window: that sets SW_HIDE in the child's
  # STARTUPINFO, which is documented as hiding "the application's window" and
  # can suppress the dialog itself depending on how the host R process was
  # started - the dialog appeared under Rscript but not under RStudio. The
  # console is hidden by -WindowStyle Hidden above instead, which only ever
  # touches the console host.
  proc <- tryCatch(
    process$new("powershell", args),
    error = function(e) {
      message("[WARN] Could not start the folder dialog: ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(proc)) {
    unlink(out)
    return(NULL)
  }

  message("[INFO] Folder dialog opened (pid ", proc$get_pid(), ").")
  list(proc = proc, out = out)
}

#' @export
collect_folder_dialog <- function(handle) {
  if (is.null(handle)) {
    return(list(status = "error", path = NULL))
  }

  # Read is_alive() *before* testing for the file. The other order has a race:
  # the process can write its result and exit between the two checks, which
  # would look like "died without answering" and discard a real selection.
  alive <- tryCatch(handle$proc$is_alive(), error = function(e) FALSE)

  if (file.exists(handle$out)) {
    res <- read_result(handle$out)
    unlink(handle$out)
    return(res)
  }

  if (!alive) {
    return(list(status = "error", path = NULL))
  }

  NULL
}

#' Wire a button to the native folder dialog.
#'
#' Drop-in for a shinyDirButton/shinyDirChoose pair inside a moduleServer.
#' Returns a reactive holding the most recent selection, character() until the
#' user picks something - the same shape parseDirPath() returned.
#'
#' @export
folder_picker <- function(
  input,
  session,
  id,
  title = "Select folder",
  initial_dir = function() NULL,
  filter = NULL,
  files_only = FALSE,
  save = FALSE,
  on_unavailable = NULL
) {
  selected <- shiny::reactiveVal(character())
  state <- shiny::reactiveValues(handle = NULL, open = FALSE)

  shiny::observeEvent(input[[id]], {
    # Ignore a second click while a dialog is already up: the button is
    # disabled below, but a queued click can still arrive first.
    if (isTRUE(state$open)) {
      return()
    }

    # Clear the last pick before opening the dialog. A reactiveVal does not
    # invalidate when it is set to the value it already holds, so choosing
    # the same path twice was a dead click: close a campaign and reopen the
    # same file and nothing happened, and picking the folder you used for
    # the last campaign left the New-campaign dialog still saying no folder
    # was chosen. Every consumer already ignores a path that is empty, so
    # the step through character() costs nothing.
    selected(character())

    start <- tryCatch(initial_dir(), error = function(e) NULL)
    handle <- start_folder_dialog(start, title, filter, files_only, save)

    if (is.null(handle)) {
      message("[WARN] Could not open the folder dialog.")
      if (is.function(on_unavailable)) on_unavailable()
      return()
    }

    state$handle <- handle
    state$open <- TRUE
    disable(id)
  })

  shiny::observe({
    if (!isTRUE(state$open)) {
      return()
    }
    shiny::invalidateLater(250, session)

    res <- collect_folder_dialog(state$handle)
    if (is.null(res)) {
      return()
    }

    state$open <- FALSE
    state$handle <- NULL
    enable(id)

    if (identical(res$status, "ok")) {
      # Cleared first, so that picking the same folder again counts as a pick
      selected(character())
      selected(res$path)
    } else if (identical(res$status, "error")) {
      message("[WARN] Folder dialog exited without returning a selection.")
      if (is.function(on_unavailable)) on_unavailable()
    }
  })

  shiny::reactive(selected())
}
