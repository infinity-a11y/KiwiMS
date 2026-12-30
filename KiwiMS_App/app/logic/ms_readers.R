# app/logic/ms_readers.R
#
# Reads one input into the single spectrum KiwiMS deconvolutes: every MS1
# scan inside the elution window, summed onto one m/z axis. No Python:
#
#   mzML, mzML.gz, mzXML  mzR (ProteoWizard's open-format readers, bundled)
#   Thermo .raw file      rawrr, whose rawrr.exe embeds Thermo's RawFileReader.
#                         Thermo's licence forbids shipping RawFileReader with
#                         GPL software, so KiwiMS does not ship it: rawrr.exe
#                         is downloaded on the user's machine once the user
#                         has accepted that licence (thermo_reader_install()).
#   Waters .raw folder    No open reader exists, and Waters' SDK may not be
#                         redistributed at all. KiwiMS converts the folder to
#                         mzML with the msconvert of a ProteoWizard the user
#                         installed (msconvert_path()), then reads the mzML.
#
# Summing follows UniDec's own merge_spectra() (unidec/modules/mzMLimporter.py),
# so a spectrum read here matches the one UniDec built: points below m/z 10 are
# dropped, a single scan is used as it is, several are interpolated onto a
# common axis of constant resolution and added up.
#
# Runs inside the deconvolution workers too, so packages are called with ::
# and nothing here depends on the app's other modules.

# Scan times are kept in minutes, as UniDec and the start form use them.

# ms_merge_scans(): UniDec's merge_spectra() for a list of (mz, intensity) ----
# `scans` a list of two-column matrices. Returns one two-column matrix.
# `bin_size` > 0 instead reads the scans off on an even axis (multiples of
# bin_size), limited to `mz_range` where its bounds are given. The core's work
# grows with the square of the number of points per m/z, so an axis no finer
# than the peak width needs is the largest saving of a run. Single scans are
# put on that axis too.
#' @export
ms_merge_scans <- function(scans, bin_size = 0, mz_range = c(NA, NA)) {
  scans <- lapply(scans, function(s) {
    s <- as.matrix(s)
    s[s[, 1] > 10, , drop = FALSE]
  })
  scans <- scans[vapply(scans, nrow, 0L) > 0]
  if (length(scans) == 0) {
    return(matrix(numeric(), 0, 2, dimnames = list(NULL, c("mz", "intensity"))))
  }
  if (bin_size > 0) {
    return(merge_scans_even(scans, bin_size, mz_range))
  }
  if (length(scans) == 1) {
    out <- scans[[1]]
    colnames(out) <- c("mz", "intensity")
    return(out)
  }

  # Resolution of the longest scan (likely the best resolved): the median of
  # m / dm over its points, as UniDec's get_resolution()
  longest <- scans[[which.max(vapply(scans, nrow, 0L))]]
  mz <- longest[, 1]
  dm <- diff(mz)
  res <- stats::median(ifelse(dm != 0, mz[-1] / dm, 0))
  if (!is.finite(res) || res == 0) {
    res <- 20000
  }
  res <- abs(res)

  lo <- min(vapply(scans, function(s) min(s[, 1]), 0))
  hi <- max(vapply(scans, function(s) max(s[, 1]), 0))
  # UniDec's nonlinear_axis(): start, then each point 1/res above the last,
  # while below the end
  step <- 1 + 1 / res
  n <- max(0L, floor(log(hi / lo) / log(step)) + 1L)
  axis <- lo * step^(0:n)
  axis <- c(lo, axis[-1][axis[-1] < hi])

  total <- numeric(length(axis))
  for (s in scans) {
    if (nrow(s) > 2) {
      total <- total + stats::approx(
        s[, 1], s[, 2],
        xout = axis, yleft = 0, yright = 0, ties = mean
      )$y
    }
  }
  cbind(mz = axis, intensity = total)
}

# merge_scans_even(): the scans summed on an even axis ----
# Linear interpolation, 0 outside a scan, as ms_merge_scans(). Only the points
# inside the axis (and one on either side) are interpolated.
merge_scans_even <- function(scans, bin_size, mz_range) {
  lo <- min(vapply(scans, function(s) s[1, 1], 0))
  hi <- max(vapply(scans, function(s) s[nrow(s), 1], 0))
  if (!is.na(mz_range[1])) lo <- max(lo, mz_range[1])
  if (!is.na(mz_range[2])) hi <- min(hi, mz_range[2])
  k <- c(ceiling(lo / bin_size - 1e-6), floor(hi / bin_size + 1e-6))
  if (k[2] <= k[1]) {
    return(matrix(numeric(), 0, 2, dimnames = list(NULL, c("mz", "intensity"))))
  }
  axis <- seq(k[1], k[2]) * bin_size
  total <- numeric(length(axis))
  for (s in scans) {
    at <- findInterval(range(axis), s[, 1])
    i <- max(1L, at[1]):min(nrow(s), at[2] + 1L)
    if (length(i) > 1) {
      total <- total + stats::approx(
        s[i, 1], s[i, 2],
        xout = axis, yleft = 0, yright = 0, ties = "ordered"
      )$y
    }
  }
  cbind(mz = axis, intensity = total)
}

# ms_window_scans(): which scans an elution window selects ----
# `times` the scan times in minutes, in acquisition order. A blank bound
# (NA, NULL or "") is open: the whole acquisition when both are. As UniDec's
# get_scans_from_times(): from the first scan at or after the start to the last
# one before the end. An inverted or empty window selects nothing, and that
# fails the sample -- it never falls back to the whole acquisition.
#' @export
ms_window_scans <- function(times, time_start = NA, time_end = NA) {
  blank <- function(x) {
    length(x) == 0 || is.na(x) || (is.character(x) && !nzchar(trimws(x)))
  }
  idx <- seq_along(times)
  if (blank(time_start) && blank(time_end)) {
    return(idx)
  }
  lo <- if (blank(time_start)) min(times) else as.numeric(time_start)
  hi <- if (blank(time_end)) max(times) else as.numeric(time_end)
  if (!(hi > lo)) {
    return(integer(0))
  }
  first <- idx[times >= lo]
  last <- idx[times < hi]
  if (length(first) == 0 || length(last) == 0) {
    return(integer(0))
  }
  from <- min(first)
  to <- max(last)
  if (from > to) integer(0) else from:to
}

# The error a window that selects nothing raises, with the span on offer
empty_window_error <- function(times) {
  span <- if (length(times)) {
    sprintf(
      " The acquisition covers %s to %s min.",
      round(min(times), 3),
      round(max(times), 3)
    )
  } else {
    ""
  }
  stop("The elution window selected no scans.", span, call. = FALSE)
}

# read_open_format(): mzML / mzML.gz / mzXML through mzR ----
#' @export
read_open_format <- function(path, time_start = NA, time_end = NA,
                             bin_size = 0, mz_range = c(NA, NA)) {
  ms <- mzR::openMSfile(path)
  on.exit(mzR::close(ms), add = TRUE)
  hdr <- mzR::header(ms)
  if (nrow(hdr) == 0) {
    stop("The file holds no spectra: ", basename(path), call. = FALSE)
  }
  # MS1 only: fragment scans summed into an intact-mass spectrum would only
  # add noise. A file of MS2 scans alone is read as it is.
  keep <- if (any(hdr$msLevel == 1L)) which(hdr$msLevel == 1L) else seq_len(nrow(hdr))
  times <- hdr$retentionTime[keep] / 60
  sel <- keep[ms_window_scans(times, time_start, time_end)]
  if (length(sel) == 0) {
    empty_window_error(times)
  }
  pk <- mzR::peaks(ms, hdr$seqNum[sel])
  if (is.matrix(pk)) {
    pk <- list(pk)
  }
  ms_merge_scans(pk, bin_size, mz_range)
}

# Thermo .raw through rawrr ----------------------------------------------------

# The file rawrr keeps the user's acceptance of Thermo's licence in, next to
# rawrr.exe. rawrr asks on the console, which a Shiny app has not got; KiwiMS
# asks in its start dialog instead and records the answer where rawrr looks.
thermo_eula_file <- function() {
  file.path(rawrr::rawrrAssemblyPath(), "eula.txt")
}

#' @export
thermo_licence_file <- function() {
  system.file("rawrrassembly", "RawFileReaderLicense.txt", package = "rawrr")
}

# thermo_reader_status(): can Thermo .raw files be read on this machine? ----
# list(accepted, installed, ready)
#' @export
thermo_reader_status <- function() {
  eula <- thermo_eula_file()
  accepted <- file.exists(eula) &&
    any(grepl("eula=true", tolower(readLines(eula, warn = FALSE))))
  installed <- file.exists(file.path(rawrr::rawrrAssemblyPath(), "rawrr.exe"))
  list(accepted = accepted, installed = installed, ready = accepted && installed)
}

# thermo_reader_install(): record the acceptance, download rawrr.exe ----
# Call only after the user accepted Thermo's licence in the interface. The
# download (rawrr.exe of the rawrr authors, with Thermo's RawFileReader built
# in) happens on the user's machine, so KiwiMS distributes no Thermo code.
# Returns TRUE, or signals with the reason.
#' @export
thermo_reader_install <- function() {
  eula <- thermo_eula_file()
  dir.create(dirname(eula), recursive = TRUE, showWarnings = FALSE)
  writeLines(
    c(
      "# Accepted in KiwiMS: the Thermo Fisher Scientific RawFileReader licence.",
      paste0("# ", date()),
      "eula=true"
    ),
    eula
  )
  if (!thermo_reader_status()$installed) {
    rawrr::installRawrrExe()
  }
  if (!thermo_reader_status()$installed) {
    stop("rawrr.exe could not be downloaded.", call. = FALSE)
  }
  invisible(TRUE)
}

# read_thermo_raw(): Thermo .raw through rawrr ----
#' @export
read_thermo_raw <- function(path, time_start = NA, time_end = NA,
                            bin_size = 0, mz_range = c(NA, NA)) {
  if (!thermo_reader_status()$ready) {
    stop(
      "The Thermo reader is not set up on this computer. Start the run again ",
      "and accept Thermo's licence in the start dialog.",
      call. = FALSE
    )
  }
  idx <- rawrr::readIndex(path)
  ms1 <- if (any(idx$MSOrder == "Ms")) which(idx$MSOrder == "Ms") else seq_len(nrow(idx))
  times <- idx$StartTime[ms1]
  sel <- ms1[ms_window_scans(times, time_start, time_end)]
  if (length(sel) == 0) {
    empty_window_error(times)
  }
  scans <- list()
  # rawrr hands scans over through a temporary file; in chunks, so a long
  # acquisition does not hold all of them in memory twice
  for (chunk in split(idx$scan[sel], ceiling(seq_along(sel) / 200))) {
    sp <- rawrr::readSpectrum(path, scan = chunk)
    scans <- c(scans, lapply(sp, function(s) {
      # Profile data where the scan has it, the centroids otherwise
      if (length(s$mZ)) cbind(s$mZ, s$intensity) else cbind(s$centroid.mZ, s$centroid.intensity)
    }))
  }
  ms_merge_scans(scans, bin_size, mz_range)
}

# Waters .raw through ProteoWizard's msconvert --------------------------------

# msconvert_path(): the user's msconvert.exe, or "" ----
# KIWIMS_MSCONVERT first, then PATH, then ProteoWizard's install folders (per
# user and per machine), newest version first.
#' @export
msconvert_path <- function() {
  env <- Sys.getenv("KIWIMS_MSCONVERT")
  if (nzchar(env) && file.exists(env)) {
    return(normalizePath(env, winslash = "/"))
  }
  on_path <- Sys.which("msconvert")
  if (nzchar(on_path)) {
    return(normalizePath(on_path, winslash = "/"))
  }
  roots <- c(
    file.path(Sys.getenv("LOCALAPPDATA"), "Apps"),
    Sys.getenv("ProgramFiles"),
    Sys.getenv("ProgramW6432")
  )
  roots <- unique(roots[nzchar(roots) & dir.exists(roots)])
  found <- unlist(lapply(roots, function(r) {
    dirs <- list.files(
      file.path(r, "ProteoWizard"), full.names = TRUE
    )
    dirs <- c(dirs, list.files(r, pattern = "^ProteoWizard", full.names = TRUE))
    file.path(dirs, "msconvert.exe")
  }))
  found <- found[file.exists(found)]
  if (length(found) == 0) {
    return("")
  }
  # "ProteoWizard 3.0.24172.63d00b1 64-bit": the newest build sorts last
  found <- found[order(numeric_version(
    sub("^.*?(\\d+(\\.\\d+)+).*$", "\\1", basename(dirname(found))),
    strict = FALSE
  ))]
  normalizePath(found[length(found)], winslash = "/")
}

# waters_prefetch(): convert the Waters folders of a run ahead of time ----
# msconvert needs longer for a folder than the deconvolution does, mostly
# waiting. So up to `n_jobs` msconvert processes run in the background and stay
# at most `ahead` samples in front of the run, which bounds the disk space of
# the temporary mzML files. Returns get(path), which waits for one sample's
# mzML, and stop(), which ends what still runs.
#' @export
waters_prefetch <- function(paths, work_dir, mz_range = c(NA, NA),
                            n_jobs = 4L, ahead = 8L) {
  exe <- msconvert_path()
  paths <- norm_path(paths)
  jobs <- vector("list", length(paths))
  taken <- rep(FALSE, length(paths))

  pump <- function() {
    running <- sum(vapply(
      jobs, function(j) !is.null(j) && j$process$is_alive(), logical(1)
    ))
    for (i in which(vapply(jobs, is.null, logical(1)))) {
      waiting <- sum(!vapply(jobs, is.null, logical(1)) & !taken)
      if (running >= n_jobs || waiting >= ahead) {
        break
      }
      jobs[[i]] <<- start_msconvert(
        exe, paths[i], file.path(work_dir, paste0("raw", i)), mz_range
      )
      running <- running + 1L
    }
  }

  get <- function(path) {
    i <- match(norm_path(path), paths)
    if (is.na(i)) {
      return(NULL)
    }
    while (is.null(jobs[[i]]) || jobs[[i]]$process$is_alive()) {
      pump()
      if (!is.null(jobs[[i]])) {
        jobs[[i]]$process$wait(timeout = 50)
      }
    }
    taken[i] <<- TRUE
    pump()
    jobs[[i]]
  }

  stop <- function() {
    for (j in jobs) {
      if (!is.null(j) && j$process$is_alive()) j$process$kill()
    }
  }

  if (nzchar(exe)) {
    pump()
  }
  list(get = get, stop = stop, usable = nzchar(exe) && length(paths) > 0)
}

norm_path <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

# start_msconvert(): one msconvert in the background ----
# MS1 scans only, without the lock-mass function Waters records alongside the
# sample, and only the m/z range of the run where it has one (1 m/z wider, for
# the interpolation at its ends).
start_msconvert <- function(exe, path, out_dir, mz_range = c(NA, NA)) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  args <- c(
    path,
    "--mzML", "--zlib", "--64",
    "--ignoreCalibrationScans",
    "--filter", "msLevel 1"
  )
  if (!all(is.na(mz_range))) {
    lo <- if (is.na(mz_range[1])) 0 else mz_range[1] - 1
    hi <- if (is.na(mz_range[2])) 1e6 else mz_range[2] + 1
    args <- c(args, "--filter", sprintf("mzWindow [%.4f,%.4f]", lo, hi))
  }
  log <- file.path(out_dir, "msconvert.log")
  list(
    process = processx::process$new(
      exe, c(args, "-o", out_dir, "--outfile", "sample.mzML"),
      stdout = log, stderr = "2>&1"
    ),
    mzml = file.path(out_dir, "sample.mzML"),
    log = log,
    dir = out_dir
  )
}

# read_waters_raw(): Waters .raw folder -> temporary mzML -> spectrum ----
# `prefetch` a running waters_prefetch(); without one the folder is converted
# now.
#' @export
read_waters_raw <- function(path, time_start = NA, time_end = NA,
                            work_dir = tempdir(), bin_size = 0,
                            mz_range = c(NA, NA), prefetch = NULL) {
  exe <- msconvert_path()
  if (!nzchar(exe)) {
    stop(
      "Waters .raw folders need ProteoWizard's msconvert, which was not found. ",
      "Install ProteoWizard (proteowizard.sourceforge.io) and start the run again.",
      call. = FALSE
    )
  }
  job <- if (!is.null(prefetch)) prefetch$get(path)
  if (is.null(job)) {
    job <- start_msconvert(
      exe, norm_path(path), file.path(work_dir, "msconvert"), mz_range
    )
    job$process$wait()
  }
  on.exit(unlink(job$dir, recursive = TRUE), add = TRUE)
  if (!file.exists(job$mzml) || !identical(job$process$get_exit_status(), 0L)) {
    log <- tryCatch(readLines(job$log, warn = FALSE), error = function(e) "")
    stop(
      "msconvert could not convert the Waters folder: ",
      paste(utils::tail(log, 3), collapse = " "),
      call. = FALSE
    )
  }
  read_open_format(job$mzml, time_start, time_end, bin_size, mz_range)
}

# read_ms_spectrum(): any supported input -> one summed spectrum ----
# The format follows from the name, and for .raw from folder (Waters) versus
# file (Thermo), as in ms_formats.R.
#' @export
read_ms_spectrum <- function(path, time_start = NA, time_end = NA,
                             work_dir = tempdir(), bin_size = 0,
                             mz_range = c(NA, NA), prefetch = NULL) {
  if (grepl("\\.raw$", path, ignore.case = TRUE)) {
    if (dir.exists(path)) {
      return(read_waters_raw(
        path, time_start, time_end, work_dir, bin_size, mz_range, prefetch
      ))
    }
    return(read_thermo_raw(path, time_start, time_end, bin_size, mz_range))
  }
  if (grepl("\\.(mzml|mzml\\.gz|mzxml)$", path, ignore.case = TRUE)) {
    return(read_open_format(path, time_start, time_end, bin_size, mz_range))
  }
  stop("Unsupported input: ", basename(path), call. = FALSE)
}

# reader_requirements(): what the inputs of a run need set up first ----
# For the start dialog: list(thermo = TRUE when Thermo files are queued and
# the Thermo reader is not ready, waters = TRUE when Waters folders are queued
# and no msconvert was found).
#' @export
reader_requirements <- function(paths) {
  raw <- paths[grepl("\\.raw$", paths, ignore.case = TRUE)]
  is_dir <- dir.exists(raw)
  list(
    thermo = any(!is_dir) && !thermo_reader_status()$ready,
    waters = any(is_dir) && !nzchar(msconvert_path())
  )
}
