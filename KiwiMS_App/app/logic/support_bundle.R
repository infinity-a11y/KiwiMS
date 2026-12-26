# app/logic/support_bundle.R

# The support package: one ZIP with what is needed to look into a problem a
# user reports - the logs of one session (the current one, or an earlier one
# chosen, e.g. one that crashed), the launcher log, versions and settings.
# No analysis data: no declaration tables, results or measurements.
#
# Users send it to people outside their organisation. The Windows account, the
# computer and its domain are therefore masked in every file, and what is in
# the package is listed for the user in three places that have to agree with
# this file: the Help dialog (main.R), README.md and the README.txt below.
#
# A session is one start of KiwiMS; its logs are in a folder of its own (see
# logging.R). Files still being written are taken as they are at that moment,
# R's own console output flushed first. An earlier session has ended, so its
# logs are complete: after a crash, start KiwiMS again and choose the session
# that crashed. When KiwiMS does not start at all, the launcher
# (dev/launcher/KiwiMS.Launcher.cs) packs the logs of that start itself.

box::use(
  app / logic / helper_functions[get_kiwims_version],
  app /
    logic /
    logging[
      get_log,
      get_log_dir,
      get_session_dir,
      read_tail,
      session_dir_pattern,
    ],
  app /
    logic /
    user_settings[
      active_settings_profile,
      list_settings_profiles,
      read_user_settings,
      unidec_conf_file,
    ],
)

# Sessions offered to choose from, newest first
sessions_max <- 30

kiwims_dir <- function() {
  file.path(Sys.getenv("LOCALAPPDATA"), "KiwiMS")
}

# The installer's log (setup_script.iss, KiwiMSLogFile): the install steps and
# how long the first-start warm-up took (setup/warmup.ps1), which shows how
# slowly the machine's security software lets R and Python load
setup_log <- function() {
  file.path(kiwims_dir(), "kiwims_setup.log")
}

# Folders holding the date folders of the session logs: the log folder of the
# settings, and the one this session logs to (the launcher picks it; the two
# differ for one start after the log folder was changed)
log_roots <- function() {
  roots <- unique(normalizePath(
    c(get_log_dir(), dirname(dirname(get_session_dir()))),
    winslash = "/",
    mustWork = FALSE
  ))
  roots[dir.exists(roots)]
}

# The session log of a session, `path` its folder or (earlier layout) the log
session_log_of <- function(path) {
  if (dir.exists(path)) {
    file.path(path, paste0(basename(path), ".log"))
  } else {
    path
  }
}

# An error as R reports it in its console: "Error: msg", "Error in f() : msg"
# (German "Fehler", from a development console; KiwiMS.exe runs R in
# English), or Shiny's report of one in an output or observer. Not messages
# that merely start with the word, like the update check's "Error fetching
# version: ..." when offline, which KiwiMS handles.
r_error_pattern <- "^(Error|Fehler)(:| in .* :)( |$)|^Warning: Error in "

# How much of the end of each log is searched for errors. Opening the Help
# dialog searches the logs of every session it offers, and a console log grows
# to about 100 MB over long deconvolutions. The error that ended a session is
# at its end, and one KiwiMS survived is in the session log too, which seldom
# reaches this size.
error_search_bytes <- 1024^2

# Whether the end of `file` has a line matching `pattern`; FALSE without the
# file (a session never opened in a browser has no session log)
file_has <- function(file, pattern) {
  tail <- read_tail(file, error_search_bytes)
  any(grepl(pattern, tail$lines, useBytes = TRUE))
}

# Whether a session logged an error: an [ERROR] line in its session log, an
# R error in its console logs, or a start the launcher could not complete
#' @export
session_has_errors <- function(path) {
  file_has(session_log_of(path), "^\\[ERROR\\]") ||
    (dir.exists(path) &&
      (file_has(file.path(path, "console.log"), r_error_pattern) ||
        file_has(file.path(path, "console_stderr.log"), r_error_pattern) ||
        file_has(
          file.path(path, "launcher.log"),
          "CRITICAL ERROR:|App URL not detected"
        )))
}

# When a session started: the start time logr writes into the head of its
# session log, else the folder's (or file's) creation time
#' @export
session_start <- function(path) {
  log <- session_log_of(path)
  head <- if (file.exists(log)) {
    tryCatch(readLines(log, n = 15, warn = FALSE), error = function(e) character(0))
  } else {
    character(0)
  }
  stamp <- sub("^Log Start Time: ", "", grep("^Log Start Time: ", head, value = TRUE))
  start <- if (length(stamp)) {
    as.POSIXct(stamp[1], format = "%Y-%m-%d %H:%M:%OS")
  } else {
    NA
  }
  if (is.na(start)) {
    start <- file.info(path)$ctime
  }
  start
}

# The sessions with logs: data.frame(path, id, start, current, errors), newest
# first. A session is a folder of the current layout or the single log file of
# the earlier one.
#' @export
list_log_sessions <- function() {
  paths <- unlist(lapply(log_roots(), function(root) {
    days <- list.dirs(root, recursive = FALSE, full.names = TRUE)
    days <- days[grepl("^\\d{4}-\\d{2}-\\d{2}$", basename(days))]
    unlist(lapply(days, function(day) {
      entries <- list.files(day, full.names = TRUE, include.dirs = TRUE)
      folders <- entries[
        dir.exists(entries) & grepl(session_dir_pattern, basename(entries))
      ]
      files <- entries[
        !dir.exists(entries) &
          grepl("^KiwiMS_\\d{4}-\\d{2}-\\d{2}_id\\d{4}\\.log$", basename(entries))
      ]
      c(folders, files)
    }))
  }))
  current <- normalizePath(get_session_dir(), winslash = "/", mustWork = FALSE)
  paths <- unique(c(current, normalizePath(paths, winslash = "/", mustWork = FALSE)))
  paths <- paths[file.exists(paths)]
  if (!length(paths)) {
    return(data.frame(
      path = character(0),
      id = character(0),
      start = as.POSIXct(character(0)),
      current = logical(0),
      errors = logical(0)
    ))
  }

  # The newest by creation time (one stat each) before any file is read, so
  # years of sessions cost no more than the few offered
  created <- file.info(paths)$ctime
  paths <- utils::head(
    paths[order(paths != current, -as.numeric(created))],
    sessions_max
  )
  start <- do.call(c, lapply(paths, session_start))
  sessions <- data.frame(
    path = paths,
    id = sub("^.*_id(\\d{4})(\\.log)?$", "\\1", basename(paths)),
    start = start,
    current = paths == current,
    stringsAsFactors = FALSE
  )
  sessions <- sessions[order(!sessions$current, -as.numeric(sessions$start)), ]
  sessions$errors <- vapply(sessions$path, session_has_errors, logical(1))
  rownames(sessions) <- NULL
  sessions
}

# Choices of a picker of the sessions: labels naming start, ID and whether
# errors were logged, values their paths
#' @export
session_choices <- function(sessions = list_log_sessions()) {
  labels <- paste0(
    ifelse(sessions$current, "Current session · ", ""),
    format(sessions$start, "%Y-%m-%d %H:%M"),
    " · ID ",
    sessions$id,
    ifelse(sessions$errors, " · errors logged", "")
  )
  stats::setNames(sessions$path, labels)
}

# mask_identity(): `lines` without the account, computer and domain name ----
# The names are replaced where they stand as a word of their own, in any case,
# and so is whatever folder follows "Users" in a path: the profile folder can
# be named unlike the account, or be shortened ("MARIAN~1"). Names of one or
# two characters are masked in paths only, as they would match all over a log.
# Bytes are compared, so a log in another encoding than UTF-8 cannot stop it.
#' @export
mask_identity <- function(
  lines,
  account = c(Sys.info()[c("user", "login", "effective_user")], Sys.getenv("USERNAME")),
  computer = c(Sys.info()["nodename"], Sys.getenv("COMPUTERNAME")),
  domain = c(Sys.info()["udomain"], Sys.getenv(c("USERDOMAIN", "USERDNSDOMAIN")))
) {
  lines <- gsub(
    "([\\\\/]Users[\\\\/]+)[^\\\\/:*?\"<>|]+(?=[\\\\/])",
    "\\1<account>",
    lines,
    ignore.case = TRUE,
    perl = TRUE,
    useBytes = TRUE
  )
  mask <- function(lines, names, label) {
    names <- as.character(names)
    names <- names[!is.na(names) & nchar(names) > 2 & names != "unknown"]
    # Comparing bytes ignores the case of A to Z only
    names <- c(names, toupper(names), tolower(names))
    # The installer's log is partly in the Windows code page
    names <- c(enc2utf8(names), iconv(names, to = "latin1"))
    names <- names[!is.na(names)]
    Encoding(names) <- "bytes"
    names <- unique(names)
    # The longest first, as one may be part of another
    for (name in names[order(-nchar(names, "bytes"))]) {
      word <- gsub("([^[:alnum:]])", "\\\\\\1", name, useBytes = TRUE)
      lines <- gsub(
        paste0("(?<![[:alnum:]])", word, "(?![[:alnum:]])"),
        label,
        lines,
        ignore.case = TRUE,
        perl = TRUE,
        useBytes = TRUE
      )
    }
    lines
  }
  lines <- mask(lines, account, "<account>")
  lines <- mask(lines, computer, "<computer>")
  lines <- mask(lines, domain, "<domain>")
  Encoding(lines) <- "UTF-8"
  lines
}

write_masked <- function(lines, path) {
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(mask_identity(lines), con, useBytes = TRUE)
}

# Copies of the text `files` in `dir`, masked. Returns those made.
copy_into <- function(files, dir) {
  files <- files[file.exists(files) & !dir.exists(files)]
  if (!length(files)) {
    return(character(0))
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  target <- file.path(dir, basename(files))
  ok <- vapply(
    seq_along(files),
    function(i) {
      tryCatch(
        {
          write_masked(readLines(files[i], warn = FALSE, skipNul = TRUE), target[i])
          Sys.setFileTime(target[i], file.mtime(files[i]))
          TRUE
        },
        error = function(e) FALSE
      )
    },
    logical(1)
  )
  target[ok]
}

write_text <- function(lines, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write_masked(enc2utf8(as.character(lines)), path)
}

# Every settings profile and which one is active. The author name for reports
# is a person's, so only whether there is one is told.
settings_profiles <- function() {
  names <- list_settings_profiles()
  profiles <- lapply(names, function(name) {
    s <- read_user_settings(name)
    if (length(s$report_author) && any(nzchar(s$report_author))) {
      s$report_author <- "<removed>"
    }
    s
  })
  names(profiles) <- names
  list(active = active_settings_profile(), profiles = profiles)
}

system_info <- function(session, client = NULL) {
  version <- tryCatch(
    suppressWarnings(get_kiwims_version()),
    error = function(e) NULL
  )
  info <- Sys.info()
  env <- Sys.getenv(
    c(
      "KIWIMS_SESSION_DIR",
      "KIWIMS_SESSION_FILE",
      "KIWIMS_RSCRIPT",
      "KIWIMS_DEV_MODE",
      "RETICULATE_PYTHON",
      "R_HOME"
    ),
    unset = "(not set)"
  )
  c(
    "KiwiMS support package",
    paste("Created:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    paste("Session:", basename(session)),
    "Versions, system and browser below are those of the session that made",
    "the package.",
    "",
    "== KiwiMS ==",
    if (!is.null(version)) paste0(names(version), ": ", version),
    paste("Installed in:", normalizePath(getwd(), winslash = "\\")),
    paste("Session log:", get_log()),
    paste("Log folder:", get_log_dir()),
    paste("R process:", Sys.getpid()),
    "",
    "== System ==",
    paste0(names(info), ": ", info),
    paste("Locale:", Sys.getlocale()),
    paste("Time zone:", Sys.timezone()),
    paste("Logical cores:", parallel::detectCores()),
    "",
    "== Browser ==",
    if (length(client)) paste0(names(client), ": ", unlist(client)) else "(unknown)",
    "",
    "== Environment ==",
    paste0(names(env), ": ", env),
    "",
    "== R session ==",
    utils::capture.output(print(utils::sessionInfo()))
  )
}

# Console logs of a session the launcher did not put in its folder: a launcher
# from before the session folders wrote one pair per launcher PID to the
# KiwiMS folder; the newest pair is this session's
legacy_console_logs <- function() {
  logs <- list.files(
    kiwims_dir(),
    pattern = "^app_(output|error)_\\d+\\.log$",
    full.names = TRUE
  )
  if (!length(logs)) {
    return(character(0))
  }
  pid <- sub("^app_(output|error)_(\\d+)\\.log$", "\\2", basename(logs))
  newest <- pid[which.max(file.mtime(logs))]
  logs[pid == newest]
}

# Writes the package of `session` (a path from list_log_sessions(); the
# current session by default) to `zipfile`. `client` is what the browser
# told about itself.
#' @export
write_support_bundle <- function(
  zipfile,
  session = get_session_dir(),
  client = NULL
) {
  staging <- tempfile("kiwims_support_")
  dir.create(staging)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)

  # What R has printed so far, out of its buffers into the console log
  try(flush(stdout()), silent = TRUE)
  try(flush(stderr()), silent = TRUE)

  current <- identical(
    normalizePath(session, winslash = "/", mustWork = FALSE),
    normalizePath(get_session_dir(), winslash = "/", mustWork = FALSE)
  )
  session_files <- if (dir.exists(session)) {
    list.files(session, full.names = TRUE)
  } else {
    session
  }
  copied <- copy_into(session_files, file.path(staging, "session"))
  if (
    current &&
      !any(grepl("^console", basename(copied))) &&
      !any(grepl("^app_", basename(copied)))
  ) {
    copy_into(legacy_console_logs(), file.path(staging, "session"))
  }
  # The launcher's lines are in the session folder from the session folders
  # on; for a session of the earlier layout, the shared launch log
  if (!any(basename(copied) == "launcher.log")) {
    copy_into(file.path(kiwims_dir(), "launch.log"), file.path(staging, "launcher"))
  }
  # The installer's log, whatever session was chosen: the install is shared
  copy_into(setup_log(), file.path(staging, "installer"))

  write_text(system_info(session, client), file.path(staging, "system", "info.txt"))
  settings <- tryCatch(settings_profiles(), error = function(e) NULL)
  if (!is.null(settings)) {
    write_text(
      jsonlite::toJSON(settings, auto_unbox = TRUE, pretty = TRUE, null = "null"),
      file.path(staging, "system", "settings.json")
    )
  }
  # The base UniDec configuration, when one is set
  conf <- unidec_conf_file()
  if (nzchar(conf)) {
    write_text(
      readLines(conf, warn = FALSE),
      file.path(staging, "system", "unidec_base_conf.dat")
    )
  }

  write_text(
    c(
      "KiwiMS support package",
      "",
      paste0("session   the logs of session ", basename(session), ":"),
      "          KiwiMS_<date>_id<n>.log  what KiwiMS did (session log)",
      "          console.log              R's console: output, messages,",
      "                                   warnings and errors in order",
      "          console_stderr.log       what bypassed R's console (native",
      "                                   code, a hard crash); mostly empty",
      "          launcher.log             the launcher's lines for this start",
      "          deconvolution_*.log      output of each deconvolution run",
      "                                   (*_workers.log: of its workers)",
      "system    info.txt       versions, installation folder, operating",
      "                         system, time zone, browser, R packages",
      "          settings.json  the KiwiMS settings, every profile",
      "          unidec_base_conf.dat  the base UniDec configuration (when",
      "                         one is set)",
      "installer kiwims_setup.log: the last installation and how long its",
      "          first-start warm-up took (when the log exists)",
      "",
      "The logs and settings name your files, folders (with their full path)",
      "and samples, and can name proteins and compounds. A deconvolution's",
      "logs also note how long each sample took and how the computer ran it:",
      "on mains or battery, its power settings, and whether the input and",
      "result folders are local, on a network or synced by OneDrive.",
      "",
      "Your Windows account name, computer name and domain are replaced by",
      "<account>, <computer> and <domain>, and the author name for reports is",
      "left out. A name that is part of another word (Smith in 'SmithLab') is",
      "not recognised. Everything here is text: read it before sending it.",
      "No analysis or measurement data is included."
    ),
    file.path(staging, "README.txt")
  )

  files <- list.files(staging, recursive = TRUE)
  zip::zip(zipfile, files = files, root = staging, mode = "mirror")
  invisible(zipfile)
}
