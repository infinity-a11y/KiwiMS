# Run by .github/workflows/installer.yaml with the R of an installed KiwiMS, in
# its folder: finds the shipped converter, then deconvolutes a Waters folder
# and a Thermo file the way the app does (app/logic/deconvolution_execute.R in
# a process of its own). Arguments: folder with ProteoWizard's test files,
# folder for the results.
arg <- commandArgs(TRUE)
app <- normalizePath(".", winslash = "/")
work <- normalizePath(arg[2], winslash = "/")
options(box.path = app, width = 150)
cat("Libraries:", .libPaths(), "\n")

box::use(app/logic/raw_converter[raw_converters])
found <- raw_converters()
str(found)
stopifnot(length(found) == 1, found[[1]]$id == "built_in", startsWith(found[[1]]$exe, app))

files <- normalizePath(file.path(arg[1], c(
  "Waters/Reader_Waters_Test.data/ATEHLSTLSEK_profile.raw",
  "Thermo/Reader_Thermo_Test.data/FT-SPS-MS3.raw"
)), winslash = "/")
for (d in c("temp", "results")) dir.create(file.path(work, d))
# Peptides, so far below the app's own mass range
params <- data.frame(
  startz = 1, endz = 5, minmz = "", maxmz = "", masslb = 500, massub = 5000,
  massbins = 0.5, peakthresh = 0.1, peakwindow = 20, peaknorm = 1,
  time_start = "", time_end = "", stringsAsFactors = FALSE
)
saveRDS(
  list(params = params, dirs = files, selected = "folder"),
  file.path(work, "temp", "config.rds")
)
log <- file.path(work, "run.log")
file.create(log)
db <- file.path(work, "results", "check.db")
run <- processx::run(
  file.path(app, "R-Portable/bin/x64/Rscript.exe"),
  c("app/logic/deconvolution_execute.R", file.path(work, "temp"), log, app,
    file.path(work, "results"), "FALSE", db, "FALSE"),
  error_on_status = FALSE, stderr_to_stdout = TRUE, timeout = 600
)
cat(run$stdout, "Exit status", run$status, "\n")
# As the app judges it: on ARM, R can crash while closing
box::use(app/logic/deconvolution_functions[decon_exit_failed, decon_is_complete])
stopifnot(!decon_exit_failed(run$status, decon_is_complete(db)))

con <- DBI::dbConnect(RSQLite::SQLite(), db)
status <- DBI::dbReadTable(con, "status")
print(status)
peaks <- DBI::dbReadTable(con, "peaks")
print(peaks)
DBI::dbDisconnect(con)
stopifnot(nrow(status) == 2, status$state == "done")
# The Waters file is the peptide ATEHLSTLSEK, 1214.6 Da
mass <- suppressWarnings(as.numeric(unlist(peaks[grepl("ATEHL", peaks$sample), ])))
stopifnot(any(abs(mass - 1215) < 2, na.rm = TRUE))
cat("Installed app reads vendor files\n")
