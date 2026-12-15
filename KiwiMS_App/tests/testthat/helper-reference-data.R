# Reference datasets (tests/reference_data): real acquisitions kept outside
# the repository, verified against their committed MD5 manifest before use.
# Runs after helper-kiwims.R, which sets box.path.

source(
  file.path(kiwims_app_root(), "tests", "reference_data", "reference_data.R"),
  local = TRUE
)

# skip_unless_reference(): Path of a verified reference dataset ----
# Skips when the dataset is not at $KIWIMS_REFERENCE_DATA/<dataset>; fails
# when it is there but differs from its manifest, since a test on other data
# would compare against the wrong expectations. Checked once per test run.
skip_unless_reference <- local({
  checked <- list()
  function(dataset) {
    if (is.null(checked[[dataset]])) {
      checked[[dataset]] <<- ref_verify(dataset)
    }
    result <- checked[[dataset]]
    if (result$status == "missing") {
      skip(paste0(
        "Reference dataset ", dataset, " not at ", result$path,
        " (set KIWIMS_REFERENCE_DATA)"
      ))
    }
    if (result$status == "mismatch") {
      stop(
        "Reference dataset ", dataset, " at ", result$path,
        " differs from tests/reference_data/", dataset, "/manifest.tsv:\n  ",
        paste(utils::head(result$problems, 10), collapse = "\n  "),
        call. = FALSE
      )
    }
    result$path
  }
})

# skip_unless_deconvolution(): Path of a verified dataset that can be run ----
# Everything an end-to-end test needs: the dataset, unidecr and mzR, and an
# Rscript for the subprocess. The vendor readers are checked by the sample
# helpers below. KIWIMS_SKIP_DECON_RUN=1 skips them all.
skip_unless_deconvolution <- function(dataset) {
  if (nzchar(Sys.getenv("KIWIMS_SKIP_DECON_RUN"))) {
    skip("KIWIMS_SKIP_DECON_RUN is set")
  }
  path <- skip_unless_reference(dataset)
  why <- kiwims_engine_missing()
  if (nzchar(why)) {
    skip(why)
  }
  if (!file.exists(kiwims_rscript())) {
    skip("No Rscript available for the deconvolution subprocess")
  }
  path
}

# waters_samples(): The first n Waters samples of kinact_MLKL_3 ----
# In name order, so every run takes the same ones.
waters_samples <- function(n) {
  kiwims_raw_dirs(waters_dataset(), n)
}

# waters_dataset(): Path of kinact_MLKL_3, if its .raw folders can be run ----
# Waters .raw is read through ProteoWizard msconvert, which KiwiMS does not ship.
waters_dataset <- function() {
  path <- skip_unless_deconvolution("kinact_MLKL_3")
  why <- kiwims_reader_missing("waters")
  if (nzchar(why)) skip(why)
  path
}

# thermo_samples(): The first n Thermo files of thermo_intact ----
thermo_samples <- function(n) {
  path <- skip_unless_deconvolution("thermo_intact")
  why <- kiwims_reader_missing("thermo")
  if (nzchar(why)) skip(why)
  kiwims_thermo_files(path, n)
}
