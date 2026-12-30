# Finding, checking and running the converter for vendor files, on the
# computers users have: no ProteoWizard, old and new versions, per user or for
# everyone, .NET missing, paths with blanks and umlauts. A stand-in plays
# msconvert (helper-raw-converter.R), so no vendor library is needed.

skip_if_not_installed("processx")

box::use(
  app/logic/raw_converter[
    check_converter, convert_ahead, convert_raw, find_msconvert, mzml_complete, raw_converters
  ],
)

# Stands for the list of installed programs in the registry
test_key <- "Software\\KiwiMS_test_uninstall"

# A computer of its own: empty install folders, no installed programs. PATH is
# the real one
fake_computer <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  root <- normalizePath(root, winslash = "/")
  dirs <- file.path(root, c("Local", "PF", "PF86", "Temp"))
  for (d in dirs) dir.create(d)
  withr::local_envvar(
    LOCALAPPDATA = dirs[1], ProgramFiles = dirs[2], ProgramW6432 = dirs[2],
    `ProgramFiles(x86)` = dirs[3], KIWIMS_MSCONVERT = "", KIWIMS_CONVERTER = "",
    .local_envir = env
  )
  # Neither the converter this copy of KiwiMS may hold, nor a ProteoWizard that
  # is installed on this computer
  withr::local_options(
    box.path = root, kiwims.uninstall_key = test_key, .local_envir = env
  )
  root
}

same_file <- function(a, b) {
  expect_identical(
    normalizePath(a, winslash = "/"), normalizePath(b, winslash = "/")
  )
}

one <- function(exe) list(list(id = "proteowizard", exe = exe, args = character()))

error_of <- function(expr) {
  tryCatch({ expr; NULL }, raw_converter_error = function(e) e)
}

raw_folder <- function(root, name = "A1.raw") {
  path <- file.path(root, name)
  dir.create(path, recursive = TRUE)
  path
}

test_that("a computer without ProteoWizard has no converter, and says so", {
  root <- fake_computer()
  withr::local_envvar(PATH = file.path(root, "Temp"))
  expect_identical(find_msconvert(), list(exe = "", problem = ""))
  expect_length(raw_converters(), 0)
  e <- error_of(convert_raw(raw_folder(root), file.path(root, "out")))
  expect_identical(e$code, "none")
})

test_that("every place ProteoWizard installs to is searched", {
  places <- c(
    "Local/Programs/ProteoWizard",
    "Local/Programs/ProteoWizard 4.0.26337-9a3f862",
    "Local/Apps/ProteoWizard 3.0.24172.63d00b1 64-bit",
    "PF/ProteoWizard",
    "PF/ProteoWizard/ProteoWizard 3.0.24172.63d00b1",
    "PF86/ProteoWizard/ProteoWizard 3.0.9205"
  )
  for (place in places) {
    local({
      root <- fake_computer()
      exe <- put_stub(file.path(root, place))
      same_file(find_msconvert()$exe, exe)
    })
  }
})

test_that("the newest version is used, by number and not by alphabet", {
  root <- fake_computer()
  put_stub(file.path(root, "Local/Apps/ProteoWizard 3.0.9205 64-bit"))
  newer <- put_stub(file.path(root, "PF/ProteoWizard/ProteoWizard 3.0.24172.63d00b1"))
  same_file(find_msconvert()$exe, newer)
  newest <- put_stub(file.path(root, "Local/Programs/ProteoWizard 4.0.26337-9a3f862"))
  same_file(find_msconvert()$exe, newest)
})

test_that("a broken install is passed over for one that starts", {
  root <- fake_computer()
  put_stub(file.path(root, "Local/Programs/ProteoWizard 4.0.26337-9a3f862"), "dotnet")
  works <- put_stub(file.path(root, "Local/Apps/ProteoWizard 3.0.24172.63d00b1 64-bit"))
  same_file(find_msconvert()$exe, works)
})

test_that("missing .NET is recognised and named", {
  root <- fake_computer()
  withr::local_envvar(PATH = file.path(root, "Temp"))
  put_stub(file.path(root, "Local/Programs/ProteoWizard"), "dotnet")
  found <- find_msconvert()
  expect_identical(found$exe, "")
  expect_match(found$problem, ".NET 10 Desktop Runtime", fixed = TRUE)
})

test_that("a file that is no program is reported, not a crash", {
  root <- fake_computer()
  exe <- file.path(root, "msconvert.exe")
  writeLines("not a program", exe)
  expect_false(check_converter(exe)$ok)
  expect_false(check_converter(file.path(root, "gone.exe"))$ok)
})

test_that("a converter that hangs is stopped", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "hang"), "hang")
  check <- check_converter(exe, timeout = 2)
  expect_identical(check$code, "timeout")
  e <- error_of(convert_raw(raw_folder(root), file.path(root, "out"), one(exe), timeout = 2))
  expect_identical(e$code, "timeout")
})

test_that("blanks, umlauts and brackets in paths reach the converter intact", {
  for (name in c("My sample (1).raw", "Pr\u00fcfung \u00b5M.raw", "a&b;c'd%TEMP%.raw", "A1.RAW")) {
    local({
      root <- fake_computer()
      exe <- put_stub(file.path(root, "Local", "Programs", "ProteoWizard"))
      raw <- raw_folder(root, file.path("M\u00fcller data", name))
      out <- file.path(root, "Temp", "out put")
      done <- convert_raw(raw, out, one(exe))
      expect_true(mzml_complete(done$mzml))
      args <- readLines(file.path(dirname(exe), "args.txt"), encoding = "UTF-8")
      same_file(args[1], raw)
    })
  }
})

test_that("the m/z range is passed with a decimal point in every locale", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "pw"))
  withr::local_options(OutDec = ",")
  convert_raw(raw_folder(root), file.path(root, "out"), one(exe), c(710, NA))
  args <- readLines(file.path(dirname(exe), "args.txt"))
  expect_true("mzWindow [709.0000,1000000.0000]" %in% args)
  expect_true("--ignoreCalibrationScans" %in% args)
})

test_that("only small inputs of the built-in converter stay uncompressed", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "pw"))
  folder <- raw_folder(root)
  zlib <- function(id) {
    converter <- list(list(id = id, exe = exe, args = character()))
    convert_raw(folder, file.path(root, "out"), converter)
    grep("^--zlib", readLines(file.path(dirname(exe), "args.txt")), value = TRUE)
  }
  expect_identical(zlib("built_in"), "--zlib=off")
  expect_identical(zlib("proteowizard"), "--zlib")
  # A large file of zeros that takes no space where the file system allows it
  con <- file(file.path(folder, "_FUNC002.DAT"), "wb")
  seek(con, 2e8, rw = "write")
  writeBin(raw(1), con)
  close(con)
  expect_identical(zlib("built_in"), "--zlib")
})

test_that("an mzML with a long header is recognised as complete", {
  file <- withr::local_tempfile(fileext = ".mzML")
  put <- function(count, end) {
    writeLines(c(
      "<mzML>", strrep("<sourceFile/>", 2e4),
      sprintf("<run><spectrumList count=\"%s\">", count), end
    ), file)
    mzml_complete(file)
  }
  expect_true(put(2, "</spectrumList></run></mzML>"))
  expect_false(put(0, "</spectrumList></run></mzML>"))
  expect_false(put(2, "<spectrum>"))
})

test_that("an incomplete, empty or missing mzML is a failure, not a result", {
  for (mode in c("partial", "zero", "silent", "late", "bytes")) {
    local({
      root <- fake_computer()
      exe <- put_stub(file.path(root, "pw"), mode)
      e <- error_of(convert_raw(raw_folder(root), file.path(root, "out"), one(exe)))
      expect_s3_class(e, "raw_converter_error")
      expect_length(list.files(file.path(root, "out"), "mzML$", recursive = TRUE), 0)
    })
  }
})

test_that("a vendor library that could not be downloaded is named", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "pw"), "vendor")
  e <- error_of(convert_raw(raw_folder(root), file.path(root, "out"), one(exe)))
  expect_identical(e$code, "vendor_library")
  expect_match(conditionMessage(e), "internet once per vendor")
})

test_that("a second converter takes over when the first cannot read a file", {
  root <- fake_computer()
  bad <- put_stub(file.path(root, "a"), "late")
  good <- put_stub(file.path(root, "b"))
  converters <- list(
    list(id = "built_in", exe = bad, args = "convert"),
    list(id = "proteowizard", exe = good, args = character())
  )
  done <- convert_raw(raw_folder(root), file.path(root, "out"), converters)
  expect_identical(done$converter, "proteowizard")
  expect_identical(readLines(file.path(dirname(bad), "args.txt"))[1], "convert")
})

test_that("a raw file that has gone is reported before anything starts", {
  root <- fake_computer()
  e <- error_of(convert_raw(file.path(root, "gone.raw"), file.path(root, "out"), list()))
  expect_identical(e$code, "missing")
})

test_that("an install in a folder of the user's choice is found in the registry", {
  skip_on_os(c("linux", "mac"))
  root <- fake_computer()
  exe <- put_stub(file.path(root, "Temp", "my tools"))
  key <- paste0("HKCU\\", test_key, "\\ProteoWizard")
  reg <- function(...) processx::run("reg.exe", c(...))
  withr::defer(reg("delete", paste0("HKCU\\", test_key), "/f"))
  reg("add", key, "/v", "DisplayName", "/d", "ProteoWizard", "/f")
  reg("add", key, "/v", "DisplayVersion", "/d", "4.0.26337-9a3f862", "/f")
  reg("add", key, "/v", "InstallLocation", "/d",
    paste0(normalizePath(dirname(exe)), "\\."), "/f")
  # A type that readRegistry() doesn't know and warns about
  reg("add", key, "/v", "Size", "/t", "REG_QWORD", "/d", "1", "/f")
  expect_no_warning(found <- find_msconvert())
  same_file(found$exe, exe)
})

test_that("a .wiff with several samples is refused, not cut to its last one", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "pw"), "several")
  wiff <- file.path(root, "batch.wiff")
  writeLines("x", wiff)
  e <- error_of(convert_raw(wiff, file.path(root, "out"), one(exe)))
  expect_identical(e$code, "several_samples")
  put_stub(dirname(exe))
  expect_true(mzml_complete(convert_raw(wiff, file.path(root, "out"), one(exe))$mzml))
})

test_that("files are converted ahead of the run, each one once", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "pw"))
  raw <- vapply(paste0("s", 1:6, ".raw"), function(n) raw_folder(root, n), "")
  p <- convert_ahead(raw, file.path(root, "out"), one(exe), n_jobs = 2L, ahead = 2L)
  got <- lapply(raw, p$get)
  expect_identical(
    unname(vapply(got, function(x) basename(dirname(dirname(x$mzml))), "")),
    paste0("raw", 1:6)
  )
  # Not planned: converted now
  expect_true(mzml_complete(p$get(raw_folder(root, "extra.raw"))$mzml))
  p$stop()
})

shipped <- function(exe) list(list(id = "built_in", exe = exe, args = "convert"))
starts <- function(exe) length(readLines(file.path(dirname(exe), "starts.txt")))

test_that("the built-in converter takes several files per start", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "Temp", "conv"))
  names <- c("s1", "\u00fc [x] 2", "odd", "s4", "s5", "s6")
  raw <- vapply(paste0(names, ".raw"), function(n) raw_folder(root, n), "")
  p <- convert_ahead(raw, file.path(root, "out"), shipped(exe), batch = 4L, ahead = 6L)
  got <- lapply(raw, function(r) {
    done <- p$get(r)
    expect_true(mzml_complete(done$mzml))
    unlink(done$mzml)
    done
  })
  expect_identical(starts(exe), 2L)
  expect_identical(enc2utf8(basename(got[[2]]$mzml)), enc2utf8(paste0(names[2], ".mzML")))
  # A warning belongs to its own file only
  expect_identical(unname(lengths(lapply(got, `[[`, "warnings"))), c(0L, 0L, 1L, 0L, 0L, 0L))
})

test_that("a batch loses only the files it could not convert", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "conv"))
  other <- put_stub(file.path(root, "pw"))
  raw <- vapply(paste0(c("s1", "bad", "s3", "crash", "s5"), ".raw"), function(n) {
    raw_folder(root, n)
  }, "")
  p <- convert_ahead(raw, file.path(root, "out"), c(shipped(exe), one(other)))
  for (r in raw) expect_true(mzml_complete(p$get(r)$mzml))
  # The batch, then "bad", "crash" and what came after the crash, each alone
  expect_identical(starts(exe), 4L)
})

test_that("files that cannot share a folder are converted one by one", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "conv"))
  out <- file.path(normalizePath(root, winslash = "/"), "out")
  # Too long once it stands in a batch's folder, not as an input
  long <- strrep("n", 235 - nchar(out))
  raw <- c(
    raw_folder(file.path(root, "a"), "S1.raw"), raw_folder(file.path(root, "b"), "s1.d"),
    raw_folder(root, paste0(long, ".raw")), raw_folder(root, "s2.raw")
  )
  p <- convert_ahead(raw, out, shipped(exe))
  for (r in raw) expect_true(mzml_complete(p$get(r)$mzml))
  expect_identical(starts(exe), 4L)
})

test_that("files that are never asked for do not hold up the run", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "conv"))
  raw <- vapply(paste0("s", 1:6, ".raw"), function(n) raw_folder(root, n), "")
  p <- convert_ahead(raw, file.path(root, "out"), shipped(exe), batch = 2L, ahead = 2L)
  expect_true(mzml_complete(p$get(raw[6])$mzml))
})

test_that("a file the first converter cannot read ahead goes to the second", {
  root <- fake_computer()
  converters <- list(
    list(id = "built_in", exe = put_stub(file.path(root, "a"), "late"), args = "convert"),
    list(id = "proteowizard", exe = put_stub(file.path(root, "b")), args = character())
  )
  raw <- vapply(paste0("s", 1:3, ".raw"), function(n) raw_folder(root, n), "")
  p <- convert_ahead(raw, file.path(root, "out"), converters)
  for (r in raw) expect_identical(p$get(r)$converter, "proteowizard")
  # And without any converter each sample says why
  none <- convert_ahead(raw, file.path(root, "out"), list())
  expect_identical(error_of(none$get(raw[1]))$code, "none")
})

test_that("a converter that hangs does not hold up the run, or outlive it", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "hang"), "hang")
  raw <- vapply(paste0("s", 1:2, ".raw"), function(n) raw_folder(root, n), "")
  p <- convert_ahead(raw, file.path(root, "out"), one(exe), n_jobs = 1L, timeout = 1)
  expect_identical(error_of(p$get(raw[1]))$code, "timeout")
  expect_lt(system.time(p$stop())[["elapsed"]], 5)
})

test_that("a converter's warnings are passed on", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "pw"), "warns")
  done <- convert_raw(raw_folder(root), file.path(root, "out"), one(exe))
  expect_identical(done$warnings, "warning: unverified writer version")
})

test_that("a file only the shipped converter tried comes with the way out", {
  root <- fake_computer()
  exe <- put_stub(file.path(root, "a"), "late")
  raw <- raw_folder(root)
  shipped <- list(list(id = "built_in", exe = exe, args = "convert"))
  e <- error_of(convert_raw(raw, file.path(root, "out"), shipped))
  expect_match(conditionMessage(e), "install ProteoWizard", fixed = TRUE)
  e <- error_of(convert_raw(raw, file.path(root, "out"), one(exe)))
  expect_no_match(conditionMessage(e), "install ProteoWizard", fixed = TRUE)
})

test_that("a converter that Windows does not let start is passed over", {
  skip_on_os(c("linux", "mac"))
  root <- fake_computer()
  exe <- put_stub(file.path(root, "Temp", "blocked"))
  icacls <- function(...) processx::run("icacls", c(normalizePath(exe), ...))
  icacls("/deny", "*S-1-1-0:(X)")
  withr::defer(icacls("/remove:d", "*S-1-1-0"))
  expect_identical(check_converter(exe)$code, "blocked")
  works <- put_stub(file.path(root, "works"))
  converters <- c(one(exe), one(works))
  expect_true(mzml_complete(
    convert_raw(raw_folder(root), file.path(root, "out"), converters)$mzml
  ))
})
