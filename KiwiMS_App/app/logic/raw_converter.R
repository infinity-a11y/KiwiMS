# app/logic/raw_converter.R
#
# Vendor raw data -> mzML, through an external converter with msconvert's
# command line. Finding the converter, checking that it really starts on this
# computer, running it, and saying in plain words what went wrong.
#
# Converters, tried in this order (raw_converters()):
#
#   built_in      an open-source converter shipped inside KiwiMS
#                 (resources/converter/), without vendor libraries. Used only
#                 when the file is there.
#   proteowizard  the msconvert of a ProteoWizard that the user installed and
#                 whose vendor licences the user accepted. KiwiMS does not ship
#                 it: Waters allows its library to be passed on only as part of
#                 ProteoWizard, and Thermo's licence rules out GPL programs.
#
# Depends on processx only, so it can be tested without the app.

on_windows <- function() .Platform$OS.type == "windows"

# Folders and files -----------------------------------------------------------

norm_path <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

# version_of(): "ProteoWizard 3.0.24172.63d00b1 64-bit" -> 3.0.24172 ----
# Only the numeric parts count: the last one may be a git hash. NA -> 0, so
# that anything with a version is preferred.
version_of <- function(x) {
  v <- regmatches(x, regexpr("[0-9]+(\\.[0-9]+)+", x))
  if (length(v) == 0) numeric_version("0.0") else numeric_version(v)
}

# proteowizard_folders(): ProteoWizard's install folders, newest first ----
# From version 4 on: %LOCALAPPDATA%\Programs\ProteoWizard[ <version>] or
# %ProgramFiles%\ProteoWizard[ <version>]. Version 3: %LOCALAPPDATA%\Apps\
# ProteoWizard <version> or %ProgramFiles%\ProteoWizard\ProteoWizard <version>.
proteowizard_folders <- function(registered = registered_proteowizard()) {
  roots <- c(
    file.path(Sys.getenv("LOCALAPPDATA"), c("Programs", "Apps")),
    Sys.getenv(c("ProgramW6432", "ProgramFiles", "ProgramFiles(x86)"))
  )
  roots <- unique(norm_path(roots[nzchar(roots) & dir.exists(roots)]))
  level1 <- list.files(roots, pattern = "^ProteoWizard", full.names = TRUE)
  level2 <- list.files(level1, pattern = "^ProteoWizard", full.names = TRUE)
  dirs <- data.frame(
    path = c(registered$path, level1, level2),
    version = c(registered$version, basename(level1), basename(level2))
  )
  dirs <- dirs[file.exists(file.path(dirs$path, "msconvert.exe")), ]
  dirs <- dirs[!duplicated(tolower(norm_path(dirs$path))), ]
  if (nrow(dirs) == 0) {
    return(character())
  }
  versions <- do.call(c, lapply(dirs$version, version_of))
  dirs$path[order(versions, decreasing = TRUE)]
}

# registered_proteowizard(): installs listed under Settings > Apps ----
# Finds an install in a folder of the user's own choice.
registered_proteowizard <- function() {
  none <- data.frame(path = character(), version = character())
  if (!on_windows()) {
    return(none)
  }
  key <- "Software\\Microsoft\\Windows\\CurrentVersion\\Uninstall"
  found <- list(none)
  for (hive in c("HCU", "HLM")) {
    for (view in c("64-bit", "32-bit")) {
      apps <- tryCatch(
        utils::readRegistry(key, hive, maxdepth = 2, view = view),
        error = function(e) list()
      )
      for (app in apps) {
        if (!is.list(app)) next
        name <- app$DisplayName
        path <- app$InstallLocation
        if (is.character(name) && is.character(path) && nzchar(path) &&
          grepl("^ProteoWizard", name)) {
          version <- app$DisplayVersion
          found <- c(found, list(data.frame(
            path = sub("[/\\\\]+$", "", path),
            version = if (is.character(version)) version else name
          )))
        }
      }
    }
  }
  do.call(rbind, found)
}

# Is it there and does it start? ----------------------------------------------

# check_converter(): start it once ----
# list(ok, code, message). A converter that is on disk may still not run:
# .NET missing, blocked by a company policy, half uninstalled.
#' @export
check_converter <- function(exe, timeout = 60) {
  run <- run_quietly(exe, "--help", timeout)
  if (run$status == 0 && grepl("usage", run$output, ignore.case = TRUE)) {
    return(list(ok = TRUE, code = "ok", message = ""))
  }
  why <- explain_failure(run$output, run$status, run$timeout)
  list(ok = FALSE, code = why$code, message = why$message)
}

# find_msconvert(): the newest ProteoWizard on this computer that starts ----
# KIWIMS_MSCONVERT, then the installs, then PATH. Returns list(exe, problem):
# `exe` "" when there is none, `problem` why an msconvert that was found does
# not start.
#' @export
find_msconvert <- function() {
  candidates <- c(
    Sys.getenv("KIWIMS_MSCONVERT"),
    file.path(proteowizard_folders(), "msconvert.exe"),
    unname(Sys.which("msconvert"))
  )
  candidates <- candidates[nzchar(candidates)]
  candidates <- unique(norm_path(candidates[file.exists(candidates)]))
  problem <- ""
  for (exe in candidates) {
    check <- check_converter(exe)
    if (check$ok) {
      return(list(exe = exe, problem = ""))
    }
    if (!nzchar(problem)) problem <- check$message
  }
  list(exe = "", problem = problem)
}

# built_in_converter(): the converter shipped with KiwiMS, or "" ----
built_in_converter <- function() {
  exe <- c(
    Sys.getenv("KIWIMS_CONVERTER"),
    file.path("resources", "converter", "rawbridge.exe")
  )
  exe <- exe[nzchar(exe)]
  exe <- exe[file.exists(exe)]
  if (length(exe) == 0) "" else norm_path(exe[1])
}

# raw_converters(): what this computer can convert with, best first ----
# A list of list(id, exe, args). Empty when there is nothing: the interface
# then offers the ProteoWizard set-up. Starts the programs, so call it once per
# run and keep the result.
#' @export
raw_converters <- function() {
  out <- list()
  exe <- built_in_converter()
  if (nzchar(exe) && check_converter(exe)$ok) {
    out <- c(out, list(list(id = "built_in", exe = exe, args = "convert")))
  }
  exe <- find_msconvert()$exe
  if (nzchar(exe)) {
    out <- c(out, list(list(id = "proteowizard", exe = exe, args = character())))
  }
  out
}

# Running it ------------------------------------------------------------------

run_quietly <- function(exe, args, timeout) {
  run <- tryCatch(
    processx::run(
      exe, args,
      timeout = timeout, error_on_status = FALSE, stdin = NULL,
      stderr_to_stdout = TRUE, cleanup_tree = TRUE, windows_hide_window = TRUE
    ),
    error = function(e) {
      list(status = NA, stdout = conditionMessage(e), timeout = FALSE)
    }
  )
  list(
    # processx gives NA for a program it could not start or had to stop
    status = if (is.na(run$status)) -1 else run$status,
    output = clean_text(run$stdout),
    timeout = isTRUE(run$timeout)
  )
}

# Program output in any code page, safe for grepl()
clean_text <- function(x) {
  x <- paste(x, collapse = "\n")
  Encoding(x) <- "bytes"
  gsub("\r", "", iconv(x, "UTF-8", "UTF-8", sub = "?"))
}

# explain_failure(): a code and one sentence for the user ----
explain_failure <- function(output, status, timeout = FALSE) {
  has <- function(pattern) grepl(pattern, output, ignore.case = TRUE)
  last <- trimws(utils::tail(strsplit(output, "\n")[[1]], 3))
  last <- paste(last[nzchar(last)], collapse = " ")
  if (timeout) {
    code <- "timeout"
    message <- "The conversion took too long and was stopped."
  } else if (has("must install( or update)? \\.NET|hostfxr|Microsoft\\.(NETCore|WindowsDesktop)\\.App")) {
    code <- "dotnet"
    message <- paste(
      "ProteoWizard needs the .NET 10 Desktop Runtime, which is missing on",
      "this computer. Run the ProteoWizard installer that includes .NET."
    )
  } else if (has("VendorSdkLoader.*could not supply")) {
    code <- "vendor_library"
    message <- paste(
      "ProteoWizard could not download the vendor's library. It needs the",
      "internet once per vendor. Check the connection, or install",
      "ProteoWizard's offline version."
    )
  } else if (has("not enough space|no space left|disk is full")) {
    code <- "disk_full"
    message <- "The disk with the temporary files is full."
  } else if (has("group policy|blocked by|access is denied|system error (5|1260|4551)\\b")) {
    code <- "blocked"
    message <- "Windows or a security program did not let the converter start."
  } else {
    code <- "failed"
    message <- paste0(
      "The converter stopped with code ", status,
      if (nzchar(last)) paste0(": ", last) else "."
    )
  }
  list(code = code, message = message)
}

# mzml_complete(): was the mzML written to its end, with spectra? ----
# A converter that is stopped, or a full disk, leaves a file that looks fine
# until it is read. Reads only the two ends of the file.
#' @export
mzml_complete <- function(path) {
  size <- file.size(path)
  if (is.na(size) || size < 100) {
    return(FALSE)
  }
  con <- file(path, "rb")
  on.exit(close(con))
  text <- function(raw) rawToChar(raw[raw != 0])
  # The run's header lists every source file, so it can be long
  head <- text(readBin(con, "raw", min(size, 4e6)))
  seek(con, max(0, size - 1000))
  tail <- text(readBin(con, "raw", 1000))
  count <- regmatches(head, regexpr("<spectrumList count=\"[0-9]+\"", head, useBytes = TRUE))
  grepl("</(indexed)?mzML>\\s*$", tail, useBytes = TRUE) &&
    length(count) == 1 && !grepl("\"0\"", count, fixed = TRUE)
}

# convert_raw(): one raw file or folder -> mzML ----
# MS1 only, without the lock-mass scans of a Waters run, and only `mz_range`
# (1 m/z wider, for the interpolation at its ends) where it is given. Tries the
# converters in turn and returns list(mzml, converter); `converter` belongs in
# the run's log. An error of class "raw_converter_error" names every converter's
# reason.
#' @export
convert_raw <- function(path, out_dir, converters = raw_converters(),
                        mz_range = c(NA, NA), timeout = 1800) {
  if (!file.exists(path)) {
    converter_error("missing", paste("The file is no longer there:", path))
  }
  if (length(converters) == 0) {
    converter_error("none", "There is no converter for vendor files on this computer.")
  }
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  mzml <- file.path(out_dir, "sample.mzML")
  args <- c(
    norm_path(path), "--mzML", "--zlib", "--64",
    "--ignoreCalibrationScans", "--filter", "msLevel 1"
  )
  if (!all(is.na(mz_range))) {
    lo <- if (is.na(mz_range[1])) 0 else max(0, mz_range[1] - 1)
    hi <- if (is.na(mz_range[2])) 1e6 else mz_range[2] + 1
    # sprintf() and not format(): a decimal comma would break the filter
    args <- c(args, "--filter", sprintf("mzWindow [%.4f,%.4f]", lo, hi))
  }
  args <- c(args, "-o", norm_path(out_dir), "--outfile", "sample.mzML")

  reasons <- character()
  codes <- character()
  for (converter in converters) {
    unlink(mzml)
    run <- run_quietly(converter$exe, c(converter$args, args), timeout)
    if (run$status == 0 && mzml_complete(mzml)) {
      return(list(mzml = mzml, converter = converter$id))
    }
    why <- if (run$status == 0 && !run$timeout) {
      list(code = "no_spectra", message = "The converter found no MS1 spectra in the file.")
    } else {
      explain_failure(run$output, run$status, run$timeout)
    }
    codes <- c(codes, why$code)
    reasons <- c(reasons, why$message)
  }
  unlink(mzml)
  converter_error(codes[length(codes)], paste(unique(reasons), collapse = " "))
}

converter_error <- function(code, message) {
  stop(structure(
    list(message = message, call = NULL, code = code),
    class = c("raw_converter_error", "error", "condition")
  ))
}
