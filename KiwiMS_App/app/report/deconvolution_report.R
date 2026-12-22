# app/logic/deconvolution_report.R

box::use(
  quarto[quarto_render],
)

message("Initiating report generation ...")
Sys.sleep(1)
message("Setting render parameters ...")

tryCatch(
  {
    args <- commandArgs(trailingOnly = TRUE)
    decon_rep_title <- gsub("%~%", " ", args[1])
    decon_rep_author <- gsub("%~%", " ", args[2])
    decon_rep_desc <- gsub("%~%", " ", args[3])
    filename <- args[4]
    log_path <- args[5]
    results_dir <- args[6]
    kiwims_version <- args[7]
    kiwims_date <- args[8]
    temp_dir <- args[9]
    # The .qmd imports app/logic/conversion_functions. The render runs in a
    # copy of app/report under the temp folder, where box finds nothing, so
    # point it at the app root. The environment variable rather than the
    # option: quarto renders in a child process, which inherits the former.
    Sys.setenv(R_BOX_PATH = args[10])
  },
  error = function(e) {
    message("Error setting render parameters: ", e$message)
    stop("Report generation failed.")
  }
)

result_file <-
  list.files(results_dir, pattern = "\\.db$", full.names = TRUE)[1]

Sys.sleep(1)
message("Started render engine ...")
Sys.sleep(1)

tryCatch(
  {
    quarto_render(
      input = "deconvolution_report.qmd",
      output_file = filename,
      execute_params = list(
        report_title = decon_rep_title,
        report_author = decon_rep_author,
        comment = decon_rep_desc,
        result_path = results_dir,
        result_file = result_file,
        version = kiwims_version,
        date = kiwims_date,
        temp_dir = temp_dir
      )
    )
  },
  error = function(e) {
    message("Error rendering report: ", e$message)
    stop("Report generation failed.")
  }
)

Sys.sleep(1)
message("Saving report ...")
Sys.sleep(1)

tryCatch(
  {
    filename_id <- gsub(
      ".log",
      "_deconvolution_report.html",
      basename(log_path)
    )

    # Not file.rename(): the render runs in the system temp folder and the
    # results directory is wherever the user put it, so the move can cross
    # volumes - which file.rename reports by returning FALSE, leaving the
    # tryCatch below none the wiser.
    copied <- file.copy(
      filename,
      file.path(results_dir, filename_id),
      overwrite = TRUE
    )
    if (!copied) stop("Could not copy the report to ", results_dir)
    unlink(filename)
  },
  error = function(e) {
    message("Error saving report: ", e$message)
    stop("Report generation failed.")
  }
)

message("Rendering finalized!")
