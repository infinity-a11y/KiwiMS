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
# Finds an install in a folder of the user's own choice. The option
# kiwims.uninstall_key lets the tests look elsewhere than at the programs of the
# computer they run on.
registered_proteowizard <- function() {
  none <- data.frame(path = character(), version = character())
  if (!on_windows()) {
    return(none)
  }
  key <- getOption(
    "kiwims.uninstall_key",
    "Software\\Microsoft\\Windows\\CurrentVersion\\Uninstall"
  )
  found <- list(none)
  for (hive in c("HCU", "HLM")) {
    for (view in c("64-bit", "32-bit")) {
      apps <- tryCatch(
        # It warns about value types it can't read (REG_QWORD), which other
        # programs' entries hold
        suppressWarnings(
          utils::readRegistry(key, hive, maxdepth = 2, view = view)
        ),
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

starts <- new.env(parent = emptyenv())
starts$known <- character()

# check_converter(): start it once ----
# list(ok, code, message). A converter that is on disk may still not run:
# .NET missing, blocked by a company policy, half uninstalled.
#' @export
check_converter <- function(exe, timeout = 60) {
  # One that started is not started again, so asking often stays cheap
  key <- paste(exe, file.size(exe), file.mtime(exe))
  if (key %in% starts$known) {
    return(list(ok = TRUE, code = "ok", message = ""))
  }
  run <- run_quietly(exe, "--help", timeout)
  if (run$status == 0 && grepl("usage", run$output, ignore.case = TRUE)) {
    starts$known <- c(starts$known, key)
    return(list(ok = TRUE, code = "ok", message = ""))
  }
  why <- explain_failure(run$output, run$status, run$timeout)
  if (why$code %in% c("failed", "timeout")) {
    why$message <- paste0("This one was found but does not start: ", exe)
  }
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
    file.path(getOption("box.path", ".")[1], "resources", "converter", "rawbridge.exe")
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
  lines <- grep("^Error processing file", strsplit(output, "\n")[[1]], value = TRUE, invert = TRUE)
  last <- trimws(utils::tail(lines, 3))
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
      "The file could not be read (code ", status, ")",
      if (nzchar(last)) paste0(": ", last) else "."
    )
  }
  list(code = code, message = message)
}

# mzml_complete(): was the mzML written to its end, with spectra? ----
# A converter that is stopped, or a full disk, leaves a file that looks fine
# until it is read. Reads only the two ends of the file, and of the start no
# more than it takes: the run's header lists every source file, so it can be long.
#' @export
mzml_complete <- function(path) {
  size <- file.size(path)
  if (is.na(size) || size < 100) {
    return(FALSE)
  }
  con <- file(path, "rb")
  on.exit(close(con))
  text <- function(raw) rawToChar(raw[raw != 0])
  for (n in c(1e5, 4e6)) {
    seek(con, 0)
    head <- text(readBin(con, "raw", min(size, n)))
    count <- regmatches(head, regexpr("<spectrumList count=\"[0-9]+\"", head, useBytes = TRUE))
    if (length(count) == 1) break
  }
  seek(con, max(0, size - 1000))
  tail <- text(readBin(con, "raw", 1000))
  grepl("</(indexed)?mzML>\\s*$", tail, useBytes = TRUE) &&
    length(count) == 1 && !grepl("\"0\"", count, fixed = TRUE)
}

# input_size(): bytes of a raw file, or of all files in a raw folder ----
input_size <- function(path) {
  files <- if (dir.exists(path)) {
    list.files(path, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  } else {
    path
  }
  sum(file.size(files), na.rm = TRUE)
}

# start_conversion(): one converter in the background ----
# MS1 only, without the lock-mass scans of a Waters run, and only `mz_range`
# (1 m/z wider, for the interpolation at its ends) where it is given.
# The mzML lives for seconds, so the built-in converter leaves it uncompressed:
# about twice as fast to write and faster to read, with the same numbers. Large
# inputs stay compressed, as several of these files wait on the disk at a time.
start_conversion <- function(path, out_dir, converter, mz_range = c(NA, NA)) {
  dir <- empty_dir(file.path(out_dir, converter$id))
  # A .wiff can hold several samples. Under one fixed name each would replace
  # the one before, so there the converter names the files, to be counted.
  name <- if (!is_wiff(path)) c("--outfile", "sample.mzML")
  launch(converter, dir, c(norm_path(path), name), path, mz_range)
}

empty_dir <- function(dir) {
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir
}

is_wiff <- function(path) grepl("\\.wiff2?$", path, ignore.case = TRUE)

# start_batch(): one converter start for several files, one after another ----
# Each file gets the name of its input. The converter goes on after one that
# it cannot read.
start_batch <- function(paths, dir, converter, mz_range = c(NA, NA)) {
  empty_dir(dir)
  list_file <- file.path(dir, "files.txt")
  writeBin(charToRaw(paste0(enc2utf8(norm_path(paths)), "\n", collapse = "")), list_file)
  job <- launch(converter, dir, c("--filelist", norm_path(list_file)), paths, mz_range)
  job$mzml <- file.path(dir, paste0(output_base(paths), ".mzML"))
  job
}

output_base <- function(paths) sub("\\.[^.]*$", "", basename(paths))

# launch(): the converter's command line, started in the background ----
launch <- function(converter, dir, files, paths, mz_range) {
  plain <- converter$id == "built_in" && all(vapply(paths, input_size, 0) < 2e8)
  args <- c(
    converter$args, files, "--mzML",
    if (plain) "--zlib=off" else "--zlib", "--64",
    "--ignoreCalibrationScans", "--filter", "msLevel 1"
  )
  if (!all(is.na(mz_range))) {
    lo <- if (is.na(mz_range[1])) 0 else max(0, mz_range[1] - 1)
    hi <- if (is.na(mz_range[2])) 1e6 else mz_range[2] + 1
    # sprintf() and not format(): a decimal comma would break the filter
    args <- c(args, "--filter", sprintf("mzWindow [%.4f,%.4f]", lo, hi))
  }
  args <- c(args, "-o", norm_path(dir))
  log <- file.path(dir, "converter.log")
  process <- tryCatch(
    processx::process$new(
      converter$exe, args,
      stdin = NULL, stdout = log, stderr = "2>&1",
      cleanup_tree = TRUE, windows_hide_window = TRUE
    ),
    error = function(e) {
      writeLines(conditionMessage(e), log)
      NULL
    }
  )
  list(
    process = process, dir = dir, log = log, converter = converter$id,
    started = Sys.time()
  )
}

is_running <- function(job) {
  !is.null(job$process) && job$process$is_alive()
}

age <- function(job) {
  as.numeric(difftime(Sys.time(), job$started, units = "secs"))
}

# finish_conversion(): wait for it and look at what it left ----
# list(ok, mzml, warnings) or list(ok, code, message)
finish_conversion <- function(job, timeout) {
  timed_out <- FALSE
  status <- -1
  if (!is.null(job$process)) {
    job$process$wait(timeout = max(0, timeout - age(job)) * 1000)
    timed_out <- job$process$is_alive()
    if (timed_out) job$process$kill_tree()
    status <- job$process$get_exit_status()
    if (is.null(status) || is.na(status)) status <- -1
  }
  output <- clean_text(read_log(job$log))
  mzml <- list.files(job$dir, "\\.mzML$", full.names = TRUE)
  if (timed_out || status != 0) {
    return(c(ok = FALSE, explain_failure(output, status, timed_out)))
  }
  if (length(mzml) > 1) {
    return(list(ok = FALSE, code = "several_samples", message = paste(
      "The file holds", length(mzml), "samples. KiwiMS takes one sample per",
      "file: split it in the instrument software or export mzML files."
    )))
  }
  if (length(mzml) == 0 || !mzml_complete(mzml)) {
    return(list(
      ok = FALSE, code = "no_spectra",
      message = "The converter found no MS1 spectra in the file."
    ))
  }
  list(ok = TRUE, mzml = mzml, warnings = warnings_in(output))
}

warnings_in <- function(output) {
  if (is.na(output)) {
    return(character())
  }
  lines <- trimws(strsplit(output, "\n")[[1]])
  unique(grep("warn", lines, ignore.case = TRUE, value = TRUE))
}

read_log <- function(path) {
  bytes <- readBin(path, "raw", min(file.size(path), 1e6, na.rm = TRUE))
  rawToChar(bytes[bytes != 0])
}

# convert_raw(): one raw file or folder -> mzML ----
# Tries the converters in turn and returns list(mzml, converter, warnings);
# `converter` and `warnings` belong in the run's log. An error of class
# "raw_converter_error" names every converter's reason. `started` is the first
# converter's job where it already runs (see convert_ahead()).
#' @export
convert_raw <- function(path, out_dir, converters = raw_converters(),
                        mz_range = c(NA, NA), timeout = 1800, started = NULL) {
  if (!file.exists(path)) {
    converter_error("missing", paste("The file is no longer there:", path))
  }
  if (length(converters) == 0) {
    converter_error("none", "There is no converter for vendor files on this computer.")
  }
  reasons <- character()
  codes <- character()
  for (converter in converters) {
    job <- if (is.null(started)) {
      start_conversion(path, out_dir, converter, mz_range)
    } else {
      started
    }
    started <- NULL
    done <- finish_conversion(job, timeout)
    if (done$ok) {
      return(list(
        mzml = done$mzml, converter = converter$id, warnings = done$warnings
      ))
    }
    unlink(job$dir, recursive = TRUE)
    codes <- c(codes, done$code)
    reasons <- c(reasons, done$message)
    # No other converter changes that
    if (done$code %in% c("several_samples", "disk_full")) break
  }
  if (length(converters) == 1 && converters[[1]]$id == "built_in" && codes == "failed") {
    reasons <- c(reasons, paste(
      "If the file opens in the instrument's software, install ProteoWizard",
      "(www.proteowizard.org): KiwiMS then reads it with that."
    ))
  }
  converter_error(codes[length(codes)], paste(unique(reasons), collapse = " "))
}

converter_error <- function(code, message) {
  stop(structure(
    list(message = message, call = NULL, code = code),
    class = c("raw_converter_error", "error", "condition")
  ))
}

# convert_ahead(): convert the vendor files of a run ahead of time ----
# Up to `n_jobs` converters run in the background, each on `batch` files, and
# at most `ahead` converted files wait for the run, which bounds the disk space
# of the temporary mzML files. A file that a batch did not convert is converted
# by itself when its turn comes (convert_raw()), for the reason or with the next
# converter. Only the built-in converter gets several files per start. Returns
# get(path), convert_raw()'s result for one sample, and stop(), which ends what
# still runs. The caller deletes each mzML after reading it.
#' @export
convert_ahead <- function(paths, work_dir, converters = raw_converters(),
                          mz_range = c(NA, NA), n_jobs = 1L, batch = 8L,
                          ahead = 12L, timeout = 1800) {
  paths <- norm_path(paths)
  jobs <- list()
  job_of <- rep(NA_integer_, length(paths))
  taken <- rep(FALSE, length(paths))
  out_dir <- function(i) file.path(work_dir, paste0("raw", i))
  # In a batch the files share a folder and are named after their inputs, so
  # each needs a name of its own that keeps the path within Windows' limit
  base <- tolower(output_base(paths))
  alone <- is_wiff(paths) | base %in% base[duplicated(base)] |
    nchar(norm_path(work_dir)) + nchar(base) > 230
  if (length(converters) == 0 || converters[[1]]$id != "built_in") batch <- 1L

  pump <- function() {
    while (length(converters) > 0 && anyNA(job_of)) {
      i <- which(is.na(job_of))[1]
      if (batch > 1 && !alone[i]) {
        i <- utils::head(which(is.na(job_of) & !alone), batch)
      }
      running <- sum(vapply(jobs, is_running, logical(1)))
      waiting <- sum(!is.na(job_of) & !taken)
      if (running >= n_jobs || waiting + length(i) > max(ahead, length(i))) {
        break
      }
      jobs[[length(jobs) + 1L]] <<- if (batch > 1 && !alone[i[1]]) {
        start_batch(paths[i], out_dir(i[1]), converters[[1]], mz_range)
      } else {
        start_conversion(paths[i], out_dir(i), converters[[1]], mz_range)
      }
      job_of[i] <<- length(jobs)
    }
  }

  # The file of a batch, once it is there to its end
  of_batch <- function(i) {
    mzml <- jobs[[job_of[i]]]$mzml[match(i, which(job_of == job_of[i]))]
    if (length(mzml) == 1 && file.exists(mzml) && mzml_complete(mzml)) mzml
  }

  get <- function(path) {
    i <- match(norm_path(path), paths)
    if (is.na(i) || taken[i] || length(converters) == 0) {
      # Not planned, or a second attempt at a sample
      return(convert_raw(path, tempfile("raw", work_dir), converters, mz_range, timeout))
    }
    # Keep the others going while this one is waited for
    repeat {
      pump()
      if (is.na(job_of[i])) {
        if (any(vapply(jobs, is_running, logical(1)))) {
          Sys.sleep(0.05)
          next
        }
        # Files that were never asked for hold all the places
        taken[i] <<- TRUE
        return(convert_raw(path, tempfile("raw", work_dir), converters, mz_range, timeout))
      }
      job <- jobs[[job_of[i]]]
      if (!is_running(job) || age(job) > timeout || !is.null(of_batch(i))) break
      job$process$wait(timeout = 50)
    }
    taken[i] <<- TRUE
    if (is.null(job$mzml)) {
      pump()
      return(convert_raw(path, out_dir(i), converters, mz_range, timeout, started = job))
    }
    mzml <- of_batch(i)
    if (is.null(mzml) && is_running(job)) job$process$kill_tree()
    pump()
    if (!is.null(mzml)) {
      # The log's part on this file
      log <- strsplit(clean_text(read_log(job$log)), "processing file: ", fixed = TRUE)[[1]]
      log <- log[match(mzml, job$mzml) + 1]
      if (!grepl("Error processing file", log, fixed = TRUE)) {
        return(list(mzml = mzml, converter = job$converter, warnings = warnings_in(log)))
      }
      unlink(mzml)
    }
    convert_raw(path, tempfile("raw", work_dir), converters, mz_range, timeout)
  }

  stop <- function() {
    for (j in jobs) {
      if (is_running(j)) j$process$kill_tree()
    }
  }

  pump()
  list(get = get, stop = stop)
}
