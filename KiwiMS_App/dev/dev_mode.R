startShiny <- function() {
  # Garbage collection
  gc()

  Sys.setenv(KIWIMS_DEV_MODE = "TRUE")

  paths <- c(
    "C:/Program Files/BraveSoftware/Brave-Browser/Application/brave.exe",
    "C:/Users/marian/AppData/Local/BraveSoftware/Brave-Browser/Application/brave.exe"
  )
  options(
    browser = paths[which(file.exists(paths))]
  )

  if (basename(getwd()) != "KiwiMS_App") {
    setwd("KiwiMS_App")
  }

  # Mirror the env vars that the launcher (dev/launcher/KiwiMS.Launcher.cs) sets in production.
  # KIWIMS_RSCRIPT forces the deconvolution subprocess to use R-Portable, whose
  # R version matches the compiled packages in renv/library — system R does not.
  # Determine which Rscript to use for the deconvolution subprocess.
  # R-Portable has no registry entry so it needs R_HOME set explicitly to find
  # itself. Run a quick pre-flight to confirm it works; fall back to system R
  # if it fails (e.g. DLL not found, bad build), and clear R_HOME so the
  # system R subprocess uses its own registered home.
  r_portable <- normalizePath("R-Portable", mustWork = FALSE)
  r_portable_exe <- normalizePath(
    "R-Portable/bin/Rscript.exe",
    mustWork = FALSE
  )
  old_r_home <- Sys.getenv("R_HOME", unset = "")
  Sys.setenv(R_HOME = r_portable) # set before test so the child inherits it

  r_portable_ok <- tryCatch(
    {
      res <- processx::run(
        r_portable_exe,
        args = c("--vanilla", "--no-save", "--no-restore", "-e", "cat('OK')"),
        timeout = 15,
        error_on_status = FALSE
      )
      trimws(res$stdout) == "OK"
    },
    error = function(e) FALSE
  )

  if (r_portable_ok) {
    message(
      "[dev_mode] R-Portable pre-flight: OK  -> using R-Portable for subprocess"
    )
    dev_rscript <- r_portable_exe
  } else {
    message(
      "[dev_mode] R-Portable pre-flight: FAIL -> falling back to system R"
    )
    # Restore R_HOME so system R subprocess uses the correct (registered) home.
    if (nzchar(old_r_home)) {
      Sys.setenv(R_HOME = old_r_home)
    } else {
      Sys.unsetenv("R_HOME")
    }
    dev_rscript <- file.path(R.home("bin"), "Rscript.exe")
  }

  Sys.setenv(KIWIMS_RSCRIPT = dev_rscript)

  # As the launcher does: renv otherwise scans the project folder before the
  # deconvolution subprocess runs its first line
  Sys.setenv(RENV_CONFIG_SYNCHRONIZED_CHECK = "FALSE")

  # The stylesheet: app/styles/main.scss compiled to app/static/css/app.min.css,
  # which is committed, so the app runs without this. It needs Dart Sass
  # (Node.js's npx fetches it); the R sass package (libsass) cannot compile
  # main.scss.
  if (nzchar(Sys.which("npx"))) {
    status <- system2(
      "npx",
      c(
        "--yes", "sass", "--style=compressed", "--no-source-map",
        "app/styles/main.scss", "app/static/css/app.min.css"
      )
    )
    if (!identical(as.integer(status), 0L)) {
      message("[dev_mode] Stylesheet not rebuilt (sass exited ", status, ").")
    }
  } else {
    message("[dev_mode] No Node.js: app/static/css/app.min.css is used as committed.")
  }

  shiny::runApp("app.R", launch.browser = T)
}
