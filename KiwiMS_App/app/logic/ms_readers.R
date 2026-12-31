# app/logic/ms_readers.R
#
# Reads one input into the single spectrum KiwiMS deconvolutes: every MS1
# scan inside the elution window, summed onto one m/z axis. No Python:
#
#   mzML, mzML.gz, mzXML  mzR (ProteoWizard's open-format readers, bundled)
#   vendor files          converted to a temporary mzML first, see
#                         raw_converter.R
#
# Summing follows UniDec's own merge_spectra() (unidec/modules/mzMLimporter.py),
# so a spectrum read here matches the one UniDec built: points below m/z 10 are
# dropped, a single scan is used as it is, several are interpolated onto a
# common axis of constant resolution and added up.
#
# Runs outside the app too (deconvolution_execute.R), so packages are called
# with ::.

box::use(
  app / logic / ms_formats[is_vendor_input],
  app / logic / raw_converter[convert_raw, raw_converters],
)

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
    # Copying a scan costs as much as interpolating it, so only where needed
    if (all(s[, 1] > 10)) s else s[s[, 1] > 10, , drop = FALSE]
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
# mzR stops at every term of the PSI-MS vocabulary that is newer than mzR, such
# as the name of a new analyser. No such term matters here, so a file with one
# is read again from a copy without it.
#' @export
read_open_format <- function(path, time_start = NA, time_end = NA,
                             bin_size = 0, mz_range = c(NA, NA)) {
  unknown <- character()
  copies <- character()
  on.exit(unlink(copies))
  repeat {
    out <- tryCatch(
      read_with_mzr(path, time_start, time_end, bin_size, mz_range),
      error = identity
    )
    if (!inherits(out, "error")) {
      return(out)
    }
    term <- unknown_term(conditionMessage(out))
    if (length(term) == 0 || term %in% unknown) {
      stop(out)
    }
    unknown <- c(unknown, term)
    path <- without_term(path, term)
    copies <- c(copies, path)
  }
}

unknown_term <- function(message) {
  found <- regmatches(message, regexpr("Invalid cvParam accession \"[0-9]+", message))
  sub(".*\"", "", found)
}

# without_term(): a copy of an mzML whose lines with that term are blanked ----
# Blanked and not removed, as the index at the end counts bytes.
without_term <- function(path, term) {
  con <- gzfile(path, "rb")
  on.exit(close(con))
  copy <- tempfile(fileext = ".mzML")
  out <- file(copy, "wb")
  on.exit(close(out), add = TRUE)
  tag <- paste0("<(cvParam|userParam)[^<>]*accession=\"MS:0*", term, "\"[^<>]*/>")
  while (length(lines <- readLines(con, 50000L, warn = FALSE)) > 0) {
    hit <- grep(term, lines, fixed = TRUE, useBytes = TRUE)
    at <- gregexpr(tag, lines[hit], useBytes = TRUE)
    regmatches(lines[hit], at) <- lapply(
      regmatches(lines[hit], at), function(x) strrep(" ", nchar(x, "bytes"))
    )
    writeLines(lines, out, sep = "\n", useBytes = TRUE)
  }
  copy
}

read_with_mzr <- function(path, time_start, time_end, bin_size, mz_range) {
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

# read_vendor_raw(): vendor file -> temporary mzML -> spectrum ----
# `ahead` a running convert_ahead(); without one the file is converted now.
# The log gets a line where something about the conversion is worth knowing.
#' @export
read_vendor_raw <- function(path, time_start = NA, time_end = NA,
                            work_dir = tempdir(), bin_size = 0,
                            mz_range = c(NA, NA), ahead = NULL) {
  done <- if (is.null(ahead)) {
    convert_raw(path, file.path(work_dir, "convert"), mz_range = mz_range)
  } else {
    ahead$get(path)
  }
  # Only the file: others of the run can lie in the same folder
  on.exit(unlink(done$mzml), add = TRUE)
  if (done$converter != "built_in" || length(done$warnings) > 0) {
    message(paste(c(
      sprintf("%s: converted with %s.", basename(path), done$converter),
      done$warnings
    ), collapse = " "))
  }
  read_open_format(done$mzml, time_start, time_end, bin_size, mz_range)
}

# read_ms_spectrum(): any supported input -> one summed spectrum ----
#' @export
read_ms_spectrum <- function(path, time_start = NA, time_end = NA,
                             work_dir = tempdir(), bin_size = 0,
                             mz_range = c(NA, NA), ahead = NULL) {
  if (is_vendor_input(path)) {
    return(read_vendor_raw(
      path, time_start, time_end, work_dir, bin_size, mz_range, ahead
    ))
  }
  if (grepl("\\.(mzml|mzml\\.gz|mzxml)$", path, ignore.case = TRUE)) {
    return(read_open_format(path, time_start, time_end, bin_size, mz_range))
  }
  stop("Unsupported input: ", basename(path), call. = FALSE)
}

# converter_missing(): do these inputs need a converter that is not here? ----
# For the start dialog, which then offers the ProteoWizard set-up.
#' @export
converter_missing <- function(paths) {
  any(is_vendor_input(paths)) && length(raw_converters()) == 0
}
