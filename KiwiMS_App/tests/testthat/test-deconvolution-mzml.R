# The deconvolution subprocess on mzML files that the test writes itself, from
# the GroEL spectrum unidecr ships. It needs no data set and no converter, so
# unlike test-deconvolution-run.R it runs everywhere.

write_groel <- function(path) {
  lines <- readLines(system.file("extdata", "groel.txt", package = "unidecr"), warn = FALSE)
  points <- strsplit(trimws(lines), "[[:space:]]+")
  points <- points[lengths(points) == 2]
  points <- suppressWarnings(matrix(as.numeric(unlist(points)), ncol = 2, byrow = TRUE))
  points <- points[stats::complete.cases(points), ]
  n <- 2L
  header <- data.frame(
    seqNum = seq_len(n), acquisitionNum = seq_len(n), msLevel = 1L, polarity = 1L,
    peaksCount = nrow(points), totIonCurrent = sum(points[, 2]),
    retentionTime = 30 * seq_len(n),
    basePeakMZ = points[which.max(points[, 2]), 1],
    basePeakIntensity = max(points[, 2]),
    collisionEnergy = NA_real_, ionisationEnergy = 0,
    lowMZ = min(points[, 1]), highMZ = max(points[, 1]),
    precursorScanNum = 0L, precursorMZ = 0, precursorCharge = 0L,
    precursorIntensity = 0, mergedScan = 0L, mergedResultScanNum = 0L,
    mergedResultStartScanNum = 0L, mergedResultEndScanNum = 0L,
    injectionTime = 0, filterString = NA_character_,
    spectrumId = paste0("scan=", seq_len(n)), centroided = FALSE,
    ionMobilityDriftTime = NA_real_, isolationWindowTargetMZ = NA_real_,
    isolationWindowLowerOffset = NA_real_, isolationWindowUpperOffset = NA_real_,
    scanWindowLowerLimit = NA_real_, scanWindowUpperLimit = NA_real_
  )
  mzR::writeMSData(rep(list(points), n), path, header, outformat = "mzml")
}

test_that("a run on mzML finds GroEL, keeps its files and can be repeated", {
  skip_if(nzchar(kiwims_engine_missing()), kiwims_engine_missing())
  work <- withr::local_tempdir("kiwims-mzml")
  inputs <- file.path(work, c("groel_A.mzML", "groel_B.mzML"))
  for (path in inputs) write_groel(path)
  run <- function() {
    kiwims_run_deconvolution(
      inputs, work,
      params = kiwims_default_params(
        startz = 50, endz = 80, minmz = 11000, maxmz = 12000,
        masslb = 7e5, massub = 9e5, massbins = 50, peakwindow = 5000
      ),
      keep_raw_output = TRUE
    )
  }
  rows <- function(res) {
    lapply(
      c(peaks = "peaks", mass = "mass_data", error = "error", config = "config"),
      function(tbl) {
        kiwims_db_query(
          res$db_path,
          sprintf("SELECT sample, COUNT(*) AS n FROM %s GROUP BY sample ORDER BY sample", tbl)
        )
      }
    )
  }

  first <- run()
  expect_equal(first$status, 0L, info = first$stdout)
  status <- kiwims_db_query(first$db_path, "SELECT * FROM status ORDER BY sample")
  expect_equal(status$sample, c("groel_A", "groel_B"))
  expect_equal(status$state, c("done", "done"), info = first$stdout)
  peaks <- kiwims_db_query(first$db_path, "SELECT * FROM peaks")
  expect_equal(peaks$mass[peaks$intensity == max(peaks$intensity)], c(801000, 801000), tolerance = 1e-3)

  # The kept files hold what the database holds
  udir <- file.path(first$result_dir, "groel_A_rawdata_unidecfiles")
  mass <- utils::read.table(file.path(udir, "groel_A_rawdata_mass.txt"))
  stored <- kiwims_db_query(
    first$db_path,
    "SELECT mass, intensity FROM mass_data WHERE sample = 'groel_A'"
  )
  expect_equal(unname(as.matrix(mass)), unname(as.matrix(stored)))
  expect_identical(
    readLines(file.path(udir, "groel_A_rawdata_rawdata.txt")),
    readLines(file.path(first$result_dir, "groel_A_rawdata.txt"))
  )

  # The same samples again replace their rows
  counts <- rows(first)
  expect_equal(rows(run()), counts)
})
