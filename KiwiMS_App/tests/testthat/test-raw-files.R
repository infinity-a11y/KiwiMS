# The shipped converter on real vendor files: ProteoWizard's own small test
# files (pwiz/data/vendor_readers), each with the mzML that msconvert and the
# vendor's library made of it. KIWIMS_RAW_FIXTURES names that folder; without
# it or without the converter the tests are skipped.

box::use(
  app/logic/ms_readers[read_ms_spectrum],
  app/logic/raw_converter[convert_ahead, convert_raw, raw_converters],
)

fixtures <- Sys.getenv("KIWIMS_RAW_FIXTURES")

built_in <- function() {
  skip_if(!nzchar(fixtures), "KIWIMS_RAW_FIXTURES is not set")
  skip_if_not_installed("mzR")
  found <- Filter(function(x) x$id == "built_in", raw_converters())
  skip_if(length(found) == 0, "no built-in converter")
  found
}

fixture <- function(name) {
  vendor <- c(
    list.files(fixtures, "^Reader_.*_Test\\.data$", full.names = TRUE),
    list.files(list.dirs(fixtures, recursive = FALSE), "^Reader_.*_Test\\.data$", full.names = TRUE)
  )
  path <- file.path(vendor, name)
  path[file.exists(path)][1]
}

read_scans <- function(path) {
  ms <- mzR::openMSfile(path)
  on.exit(mzR::close(ms))
  hdr <- mzR::header(ms)
  pk <- mzR::peaks(ms)
  if (is.matrix(pk)) pk <- list(pk)
  names(pk) <- hdr$spectrumId
  pk[hdr$msLevel == 1]
}

# Every MS1 scan as msconvert has it. The reference holds the lock-mass scans
# of a Waters run as well (its last function), which KiwiMS leaves out.
expect_as_msconvert <- function(mzml, reference) {
  ours <- read_scans(mzml)
  theirs <- read_scans(reference)
  left_out <- sub(" .*", "", setdiff(names(theirs), names(ours)))
  expect(
    length(ours) > 0 && all(names(ours) %in% names(theirs)) &&
      length(unique(left_out)) <= 1 &&
      !any(sub(" .*", "", names(ours)) %in% left_out),
    paste("not the scans of", basename(reference))
  )
  theirs <- theirs[names(ours)]
  far <- function(a, b, limit, least) max(0, abs(a - b) / pmax(b, least)) > limit
  bad <- mapply(function(a, b) {
    !identical(dim(a), dim(b)) || far(a[, 1], b[, 1], 1e-6, 1) ||
      far(a[, 2], b[, 2], 1e-4, 1)
  }, ours, theirs)
  expect(!any(bad), paste("other values in", basename(reference)))
}

# Those of the test files that hold MS1 scans
same_as_msconvert <- c(
  "091204_NFDM_008.raw", "ATEHLSTLSEK_LM_684.3469.raw",
  "ATEHLSTLSEK_LM_785.8426.raw", "ATEHLSTLSEK_profile.raw",
  "HDDDA_Short_noLM.raw", "HDMSe_Short_noLM.raw", "MSe_Short.raw",
  "Minimal_DDA.raw", "SONAR_Short.raw", "FT-MSX-DIA.raw", "FT-SPS-MS3.raw",
  "TOFsulfasMS4GHzDualMode+DADSpectra+UVSignal272-NoProfile.d",
  "20percLaser_100fold_1_0_H6_MS.d", "timsTOF_autoMSMS_Urine_50s_neg.d",
  "10nmol_Negative_MS_ID_ON_055.lcd"
)

test_that("vendor files give the scans msconvert gives", {
  converters <- built_in()
  for (name in same_as_msconvert) {
    raw <- fixture(name)
    done <- convert_raw(raw, withr::local_tempdir(), converters)
    expect_as_msconvert(done$mzml, sub("\\.[^.]+$", ".mzML", raw))
  }
})

test_that("all at once gives the same files as one after another", {
  converters <- built_in()
  raw <- vapply(same_as_msconvert, fixture, "")
  dir <- withr::local_tempdir()
  ahead <- convert_ahead(raw, dir, converters, n_jobs = 15L, batch = 1L, ahead = 15L)
  for (r in raw) {
    expect_as_msconvert(ahead$get(r)$mzml, sub("\\.[^.]+$", ".mzML", r))
  }
  ahead$stop()
})

test_that("several files in one start give the same files", {
  converters <- built_in()
  raw <- vapply(same_as_msconvert, fixture, "")
  # One that it cannot read among them
  raw <- append(raw, fixture("BSA-FT-HCD.raw"), 3)
  ahead <- convert_ahead(raw, withr::local_tempdir(), converters)
  for (r in raw) {
    if (basename(r) == "BSA-FT-HCD.raw") {
      expect_error(ahead$get(r), class = "raw_converter_error")
    } else {
      expect_as_msconvert(ahead$get(r)$mzml, sub("\\.[^.]+$", ".mzML", r))
    }
  }
  ahead$stop()
})

test_that("a file without MS1 scans, or with a mode that is not read, says so", {
  converters <- built_in()
  code <- function(name) {
    e <- tryCatch(
      convert_raw(fixture(name), withr::local_tempdir(), converters),
      raw_converter_error = identity
    )
    e$code
  }
  expect_identical(code("BSA-FT-HCD.raw"), "no_spectra")
  expect_identical(code("Enolase_repeats_AQv1.4.2.wiff"), "several_samples")
  expect_identical(code("swath.api.wiff2"), "failed")
})

copy_to <- function(raw, dir, name = basename(raw)) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  to <- file.path(dir, name)
  if (dir.exists(raw)) {
    dir.create(to)
    file.copy(list.files(raw, full.names = TRUE), to, recursive = TRUE)
  } else {
    file.copy(raw, to)
  }
  to
}

test_that("odd paths make no difference", {
  converters <- built_in()
  waters <- fixture("ATEHLSTLSEK_profile.raw")
  thermo <- fixture("FT-SPS-MS3.raw")
  root <- withr::local_tempdir()
  places <- c(
    file.path(root, "M\u00fcller Pr\u00fcfung \u00b5M (1)"),
    file.path(root, "\u8a66\u9a13 & 'x' %TEMP% #1"),
    # Longer than the 260 characters Windows programs traditionally handle
    file.path(root, strrep("long", 25), strrep("path", 25), strrep("name", 15))
  )
  for (place in places) {
    for (raw in c(waters, thermo)) {
      if (!dir.exists(place) && !dir.create(place, recursive = TRUE, showWarnings = FALSE)) {
        message("Not testable here: ", nchar(place), " characters")
        next
      }
      copy <- copy_to(raw, place)
      if (!file.exists(copy)) {
        message("Not testable here: ", nchar(copy), " characters")
        next
      }
      done <- convert_raw(copy, withr::local_tempdir("KiwiMS \u00fc "), converters)
      expect_as_msconvert(done$mzml, sub("\\.raw$", ".mzML", raw))
    }
  }
})

test_that("a folder whose files lie beyond 260 characters is read", {
  # As Windows is set by default, R sees such a folder but not its files
  skip_on_os(c("linux", "mac"))
  converters <- built_in()
  raw <- fixture("ATEHLSTLSEK_profile.raw")
  root <- normalizePath(withr::local_tempdir())
  copy <- file.path(root, strrep("x", 100), strrep("y", 144 - nchar(root)), "a.raw", fsep = "\\")
  expect_equal(nchar(copy), 252)
  processx::run("robocopy", c(normalizePath(raw), copy, "/E"), error_on_status = FALSE)
  withr::defer(processx::run("cmd", c("/c", "rd", "/s", "/q", paste0("\\\\?\\", root))))
  message("R sees a file in it: ", file.exists(file.path(copy, "_FUNC001.DAT")))
  done <- convert_raw(copy, withr::local_tempdir(), converters)
  expect_as_msconvert(done$mzml, sub("\\.raw$", ".mzML", raw))
})

test_that("a network share and write-protected files can be read", {
  skip_on_os(c("linux", "mac"))
  converters <- built_in()
  raw <- fixture("ATEHLSTLSEK_profile.raw")
  copy <- normalizePath(copy_to(raw, withr::local_tempdir()))
  processx::run("attrib", c("+R", file.path(copy, "*")))
  withr::defer(processx::run("attrib", c("-R", file.path(copy, "*"))))
  share <- sub("^([A-Za-z]):", "\\\\\\\\localhost\\\\\\1$", copy)
  skip_if_not(dir.exists(share), "no administrative share here")
  for (path in c(copy, share)) {
    done <- convert_raw(path, withr::local_tempdir(), converters)
    expect_as_msconvert(done$mzml, sub("\\.raw$", ".mzML", raw))
  }
})

test_that("a damaged file is an error, never a shorter spectrum", {
  converters <- built_in()
  cut <- function(path, share) {
    bytes <- readBin(path, "raw", file.size(path))
    writeBin(bytes[seq_len(floor(length(bytes) * share))], path)
  }
  damage <- list(
    waters_cut = function(d) {
      raw <- copy_to(fixture("ATEHLSTLSEK_profile.raw"), d)
      cut(file.path(raw, "_FUNC001.DAT"), 0.5)
      raw
    },
    waters_no_data = function(d) {
      raw <- copy_to(fixture("ATEHLSTLSEK_profile.raw"), d)
      unlink(file.path(raw, "_FUNC001.DAT"))
      raw
    },
    waters_no_index = function(d) {
      raw <- copy_to(fixture("ATEHLSTLSEK_profile.raw"), d)
      unlink(file.path(raw, "_FUNC001.IDX"))
      raw
    },
    empty_folder = function(d) {
      dir.create(file.path(d, "a.raw"))
      file.path(d, "a.raw")
    },
    thermo_cut = function(d) {
      raw <- copy_to(fixture("FT-SPS-MS3.raw"), d)
      cut(raw, 0.6)
      raw
    },
    empty_file = function(d) {
      file.create(file.path(d, "b.raw"))
      file.path(d, "b.raw")
    },
    no_raw_file = function(d) {
      writeLines(rep("no raw file", 1000), file.path(d, "c.raw"))
      file.path(d, "c.raw")
    }
  )
  for (name in names(damage)) {
    raw <- damage[[name]](withr::local_tempdir())
    got <- tryCatch(
      convert_raw(raw, withr::local_tempdir(), converters),
      raw_converter_error = identity
    )
    expect(inherits(got, "raw_converter_error"), paste(name, "was converted"))
  }
})

test_that("the summed spectrum equals that of msconvert's mzML", {
  built_in()
  # The reference has 32-bit m/z values, hence the tolerance
  raw <- fixture("HDMSe_Short_noLM.raw")
  expect_equal(
    read_ms_spectrum(raw, bin_size = 0.02),
    read_ms_spectrum(sub("\\.raw$", ".mzML", raw), bin_size = 0.02),
    tolerance = 0.005
  )
})
