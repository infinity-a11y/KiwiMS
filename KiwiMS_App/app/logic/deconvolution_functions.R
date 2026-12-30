# app/logic/deconvolution_functions.R

box::use(
  data.table[fread, setnames, data.table, as.data.table],
  DBI[
    dbConnect,
    dbDisconnect,
    dbExecute,
    dbWriteTable,
    dbGetQuery,
    dbExistsTable
  ],
  dplyr[left_join, mutate, n_distinct],
  ggplot2,
  plotly[config, event_register, layout],
  RSQLite[SQLite, SQLITE_RO],
  scales[percent_format],
  utils[read.delim, read.table],
)

box::use(
  app / logic / conversion_constants[run_limits],
  app / logic / ms_formats[is_vendor_input, ms_sample_base],
  app / logic / ms_readers[read_ms_spectrum],
  app / logic / raw_converter[convert_ahead, raw_converters],
  app / logic / palette[empty_well_color, ramp_colorscale, status_colors],
  app /
    logic /
    unidec_params[
      conf_values,
      unidec_engine_problem,
      unidec_labels,
      unidec_values
    ],
)

# db_with_retry(): BEGIN IMMEDIATE + body + COMMIT with R-level retry ----
# Retries the full transaction cycle on any lock/busy error, with random jitter.
# The body is captured unevaluated and re-evaluated on every attempt: forcing a
# promise runs it only once, so a COMMIT that lost the race would otherwise be
# retried around an empty transaction and the writes would vanish silently.
#' @export
db_with_retry <- function(con, expr, max_wait_s = 300) {
  body <- substitute(expr)
  body_env <- parent.frame()
  deadline <- proc.time()[["elapsed"]] + max_wait_s
  repeat {
    ok <- tryCatch(
      {
        DBI::dbExecute(con, "BEGIN IMMEDIATE")
        tryCatch(
          {
            eval(body, body_env)
            DBI::dbExecute(con, "COMMIT")
          },
          error = function(e) {
            tryCatch(DBI::dbExecute(con, "ROLLBACK"), error = function(e2) NULL)
            stop(e)
          }
        )
        TRUE
      },
      error = function(e) {
        if (
          grepl("locked|busy", e$message, ignore.case = TRUE) &&
            proc.time()[["elapsed"]] < deadline
        ) {
          # stats:: qualified: box modules do not attach stats, so a bare runif()
          # would turn the very lock contention this loop exists for into an
          # immediate "could not find function" error.
          Sys.sleep(stats::runif(1, 0.3, 1.2))
          FALSE
        } else {
          stop(e)
        }
      }
    )
    if (isTRUE(ok)) break
  }
}

# write_sample_status(): Write per-sample done/failed status to the shared DB ----
write_sample_status <- function(
  db_path,
  sample_name,
  state,
  reason = NULL,
  error_msg = NULL
) {
  tryCatch(
    {
      con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
      db_with_retry(con, {
        DBI::dbExecute(
          con,
          "INSERT OR REPLACE INTO status(sample,state,reason,error_msg,timestamp)
         VALUES (?,?,?,?,?)",
          params = list(
            sample_name,
            state,
            reason %||% NA_character_,
            error_msg %||% NA_character_,
            format(Sys.time(), "%Y-%m-%d %H:%M:%S")
          )
        )
      })
    },
    error = function(e) {
      message("Could not write status to DB for ", sample_name, ": ", e$message)
    }
  )
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# process_single_dir(): Deconvolute one sample ----
# Reads one input (ms_readers.R), deconvolutes it with unidecr in this process
# and writes its rows plus a status record into the shared DB. Never signals:
# every outcome is recorded as "done" or "failed".
#
# max_attempts: one by default. Python UniDec ran an external .exe that now and
# then crashed when many copies ran at once, which a second attempt fixed;
# unidecr runs in-process, and a failure (an unreadable file, an empty elution
# window) fails the same way again.
#' @export
process_single_dir <- function(
  waters_dir,
  result_dir,
  startz,
  endz,
  minmz,
  maxmz,
  masslb,
  massub,
  massbins,
  peakthresh,
  peakwindow,
  peaknorm,
  time_start,
  time_end,
  db_path,
  conf_file = "",
  keep_raw_output = FALSE,
  max_attempts = 1L,
  ahead = NULL
) {
  input_path <- gsub("\\\\", "/", waters_dir)
  result_dir <- gsub("\\\\", "/", result_dir)
  # Optional UniDec base configuration (user_settings.R); "" when none
  conf_path <- if (length(conf_file) == 1L && !is.na(conf_file)) {
    gsub("\\\\", "/", conf_file)
  } else {
    ""
  }

  # Derive sample base name up front so it is available in every error path
  sample_basename <- ms_sample_base(input_path)

  # A configuration file that is gone (a re-run from an older config.rds, say)
  # fails the sample with that reason, rather than quietly deconvolving
  # without it.
  if (nzchar(conf_path) && !file.exists(conf_path)) {
    write_sample_status(
      db_path,
      sample_basename,
      "failed",
      "conf_missing",
      sprintf("Base configuration file not found: %s", conf_path)
    )
    return(invisible(FALSE))
  }

  # Scratch space for this sample, for the mzML of a vendor file;
  # removed when the sample ends.
  work_dir <- file.path(tempdir(), paste0("s", Sys.getpid()))
  dir.create(work_dir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  # With "keep raw output" the UniDec-style files of earlier releases are
  # written into the result folder: <sample>_rawdata.txt and the
  # <sample>_rawdata_unidecfiles folder, whose name deconvolution_main.R's
  # result picker matches back to the sample.
  raw_name <- paste0(sample_basename, "_rawdata")
  result <- file.path(result_dir, paste0(raw_name, "_unidecfiles"))

  # attempt(): One full deconvolution plus DB write for this sample ----
  # Returns list(ok, reason, detail); it writes the "done" status itself but
  # leaves failure reporting to the caller so a retry is not recorded as a
  # failure.
  # Seconds the last attempt spent reading the file and deconvolving, and
  # writing the database, for the timing line in the log
  timing <- new.env(parent = emptyenv())
  attempt <- function() {
    timing$engine <- NA_real_
    timing$db <- NA_real_
    timing$read <- NA_real_
    tryCatch(
      {
        t_engine <- proc.time()[["elapsed"]]
        param <- decon_param(
          startz, endz, minmz, maxmz, masslb, massub, massbins,
          peakthresh, peakwindow, peaknorm, conf_path
        )
        spectrum <- read_ms_spectrum(
          input_path, time_start, time_end, work_dir,
          bin_size = if (param@linFlag == 0L) param@mzBinSize else 0,
          mz_range = param@mzRange,
          ahead = ahead
        )
        if (nrow(spectrum) < 3) {
          stop("The input holds no usable spectrum.", call. = FALSE)
        }
        t_core <- proc.time()[["elapsed"]]
        timing$read <- t_core - t_engine
        res <- unidecr::deconvoluteUniDec(
          spectrum,
          param,
          keepGrids = FALSE,
          cores = decon_threads()
        )
        core_s <- proc.time()[["elapsed"]] - t_core
        timing$engine <- proc.time()[["elapsed"]] - t_engine

        out <- decon_tables(res, param, core_s)
        peaks_df <- out$peaks
        mass_df <- out$mass
        error_df <- out$error
        conf_df <- out$config

        if (isTRUE(keep_raw_output)) {
          write_unidec_files(result_dir, raw_name, spectrum, out, param)
        }

        t_db <- proc.time()[["elapsed"]]
        con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        DBI::dbExecute(con, "PRAGMA busy_timeout=300000")

        write_tbl <- function(tbl, df) {
          if (is.null(df) || nrow(df) == 0) {
            return(invisible(NULL))
          }
          df <- as.data.frame(df)
          df$sample <- sample_basename
          DBI::dbWriteTable(con, tbl, df, append = TRUE)
        }

        db_with_retry(con, {
          # A sample's rows and its "done" are written together, so without
          # that state there is nothing to replace. Looking for old rows reads
          # the whole of mass_data, which grows with every sample of a run.
          done <- DBI::dbGetQuery(
            con,
            "SELECT 1 FROM status WHERE sample = ? AND state = 'done'",
            params = list(sample_basename)
          )
          for (tbl_name in if (nrow(done) > 0) c("peaks", "mass_data", "error", "config")) {
            if (DBI::dbExistsTable(con, tbl_name)) {
              DBI::dbExecute(
                con,
                sprintf("DELETE FROM %s WHERE sample = ?", tbl_name),
                params = list(sample_basename)
              )
            }
          }

          write_tbl("peaks", peaks_df)
          write_tbl("mass_data", mass_df)

          if (!is.null(error_df) && nrow(error_df) > 0) {
            err_df <- as.data.frame(error_df)
            err_df$sample <- sample_basename
            DBI::dbWriteTable(con, "error", err_df, append = TRUE)
          }

          if (!is.null(conf_df) && nrow(conf_df) > 0) {
            config_long <- data.frame(
              sample = sample_basename,
              key = conf_df$key,
              value = conf_df$value,
              stringsAsFactors = FALSE
            )
            DBI::dbWriteTable(con, "config", config_long, append = TRUE)
          }

          DBI::dbExecute(
            con,
            "INSERT OR REPLACE INTO status(sample,state,reason,error_msg,timestamp)
             VALUES (?,?,?,?,?)",
            params = list(
              sample_basename,
              "done",
              NA_character_,
              NA_character_,
              format(Sys.time(), "%Y-%m-%d %H:%M:%S")
            )
          )
        })
        timing$db <- proc.time()[["elapsed"]] - t_db

        list(ok = TRUE, reason = NA_character_, detail = NA_character_)
      },
      error = function(e) {
        err_detail <- conditionMessage(e)

        message("Error in single deconvolution processing: ", err_detail)
        cat(
          "Error in process_single_dir for",
          waters_dir,
          ":\n",
          err_detail,
          "\n"
        )

        list(ok = FALSE, reason = "error", detail = err_detail)
      }
    )
  }

  outcome <- list(ok = FALSE, reason = "error", detail = NA_character_)
  for (i in seq_len(max(1L, as.integer(max_attempts)))) {
    if (i > 1L) {
      message(
        "Retrying ",
        sample_basename,
        " (attempt ",
        i,
        " of ",
        max_attempts,
        ") after: ",
        outcome$reason
      )
      # Drop only this sample's leftovers: the result folder is shared by
      # every sample, so a blanket wipe would destroy other samples' output.
      unlink(result, recursive = TRUE)
      unlink(file.path(result_dir, paste0(raw_name, ".txt")))
    }
    t_attempt <- proc.time()[["elapsed"]]
    outcome <- attempt()
    # Where a slow machine loses its time: reading the input and deconvolving
    # (CPU, power throttling) or in the database (destination folder)
    message(sprintf(
      "Sample %s %s after %.2f s (read %s s, deconvolution %s s, database %s s, attempt %d)",
      sample_basename,
      if (isTRUE(outcome$ok)) "done" else "failed",
      proc.time()[["elapsed"]] - t_attempt,
      if (is.na(timing$read)) "-" else sprintf("%.2f", timing$read),
      if (is.na(timing$engine)) "-" else sprintf("%.2f", timing$engine - timing$read),
      if (is.na(timing$db)) "-" else sprintf("%.2f", timing$db),
      i
    ))
    if (isTRUE(outcome$ok)) {
      return(invisible(TRUE))
    }
  }

  write_sample_status(
    db_path,
    sample_basename,
    "failed",
    outcome$reason,
    outcome$detail
  )
  invisible(FALSE)
}

# decon_threads(): OpenMP threads unidecr deconvolutes each sample with ----
# Every core of the machine but two, which stay free for the app's UI and the
# system.
#' @export
decon_threads <- function() {
  n <- suppressWarnings(as.integer(parallel::detectCores()))
  if (is.na(n)) 1L else max(1L, n - 2L)
}

# decon_mz_bin: spacing of the m/z axis a spectrum is deconvoluted on ----
# 0.02 is 42 points across the default peak width of 0.85 m/z, and as fine as
# a 0.5 Da mass bin asks for at charge 25. The axis UniDec builds from a
# time-of-flight file has 3 to 4 times as many points, which makes the
# deconvolution 15 to 20 times slower for the same masses.
# One difference: a signal whose charge state lies right at an end of the m/z
# range comes out stronger than on the finer axis, so weak false peaks there can
# pass the peak threshold. They are weaker with 0.01, and move with the range.
decon_mz_bin <- 0.02

decon_num <- function(x) {
  if (length(x) == 0 || is.na(x) || (is.character(x) && !nzchar(trimws(x)))) {
    NA_real_
  } else {
    as.numeric(x)
  }
}

# decon_param(): the settings of a run as a unidecr::UniDecParam ----
# `conf_file` is the configuration the run imports (run_conf()); a parameter it
# does not set keeps UniDec's default. The settings of the start form go over
# it. A blank one (NA, NULL or "") leaves the imported value alone, and without
# one the m/z range is open.
#
# With the m/z axis left at UniDec's default the spectrum is put on an even
# axis (decon_mz_bin), which gives the same masses faster. An axis or bin size
# set by the user is used as it is, and so is the default one for peaks too
# narrow for the even axis (fewer than 10 points across).
#' @export
decon_param <- function(
  startz,
  endz,
  minmz,
  maxmz,
  masslb,
  massub,
  massbins,
  peakthresh,
  peakwindow,
  peaknorm,
  conf_file = ""
) {
  base <- if (nzchar(conf_file)) {
    lines <- readLines(conf_file, warn = FALSE)
    problem <- unidec_engine_problem(conf_values(lines))
    if (!is.null(problem)) {
      stop(problem, call. = FALSE)
    }
    # unidecr has the acceleration voltage under UniDec's internal name
    file <- tempfile(fileext = "_conf.dat")
    on.exit(unlink(file), add = TRUE)
    writeLines(sub("^accvol(\\s)", "detectoreffva\\1", trimws(lines)), file)
    unidecr::readUniDecConfig(file)
  } else {
    unidecr::UniDecParam()
  }

  # The form's value, or the imported one where the form has none
  form <- function(value, imported) {
    value <- decon_num(value)
    if (is.na(value)) imported else value
  }
  range <- function(from, to, imported) {
    c(form(from, imported[1]), form(to, imported[2]))
  }
  args <- lapply(
    stats::setNames(nm = methods::slotNames(base)),
    function(name) methods::slot(base, name)
  )
  args <- args[names(args) %in% names(formals(unidecr::UniDecParam))]
  args$chargeRange <- range(startz, endz, base@chargeRange)
  args$mzRange <- range(minmz, maxmz, base@mzRange)
  args$massRange <- range(masslb, massub, base@massRange)
  args$massBinSize <- form(massbins, base@massBinSize)
  args$peakThreshold <- form(peakthresh, base@peakThreshold)
  args$peakWindow <- form(peakwindow, base@peakWindow)
  args$peakNorm <- form(peaknorm, base@peakNorm)

  if (
    base@linFlag == 2L &&
      base@mzBinSize == 0 &&
      base@peakWidth >= 10 * decon_mz_bin
  ) {
    args$linFlag <- 0L
    args$mzBinSize <- decon_mz_bin
  }
  do.call(unidecr::UniDecParam, args)
}

# decon_tables(): one sample's result as the rows of the run database ----
# The same tables Python UniDec's output files filled:
#   mass   data.frame(mass, intensity)  the mass distribution (_mass.txt)
#   peaks  data.frame(mass, intensity)  the picked peaks, height normalised as
#                                       peaknorm says (_peaks.dat)
#   error  data.frame(Key, Value)       the fit statistics, in the order of
#                                       UniDec's _error.txt, which
#                                       read_decon_metrics() reads by position
#   config data.frame(key, value)       every UniDec keyword of the run
#                                       (_conf.dat)
# `core_s` the seconds the deconvolution took, the "time" of _error.txt.
decon_tables <- function(res, param, core_s) {
  mass <- Spectra::peaksData(unidecr::massSpectra(res))[[1]]
  pk <- unidecr::massPeaks(res)
  r <- res@results[[1]]
  error <- data.frame(
    Key = c("error", "time", "iterations", "uniscore", "mzsig", "zzsig", "beta", "psig"),
    Value = as.numeric(c(
      r$error %||% NA_real_,
      core_s,
      r$iterations %||% NA_real_,
      unidecr::uniScore(res)[1],
      # UniDec's core logs a Gaussian's width as sigma (FWHM / 2.35482), so
      # earlier databases hold that; the other peak shapes as given
      if (identical(param@peakShape, "gaussian")) param@peakWidth / 2.35482 else param@peakWidth,
      param@zzSig,
      param@beta,
      param@pSig
    )),
    stringsAsFactors = FALSE
  )
  conf_file <- tempfile(fileext = "_conf.dat")
  on.exit(unlink(conf_file), add = TRUE)
  unidecr::writeUniDecConfig(param, conf_file)
  conf <- utils::read.table(
    conf_file,
    header = FALSE,
    fill = TRUE,
    colClasses = "character",
    comment.char = ""
  )
  conf[[1]] <- sub("^detectoreffva$", "accvol", conf[[1]])
  list(
    mass = data.frame(mass = mass[, 1], intensity = mass[, 2]),
    peaks = data.frame(mass = pk$mass, intensity = pk$height),
    error = error,
    config = data.frame(key = conf[[1]], value = conf[[2]], stringsAsFactors = FALSE)
  )
}

# write_unidec_files(): the "keep raw output" files of one sample ----
# The files Python UniDec left in the result folder and the result picker
# reads (process_plot_data()): <raw_name>.txt, the summed input spectrum, and
# the <raw_name>_unidecfiles folder with that spectrum again, the mass
# distribution, the peaks, the fit statistics and the configuration.
write_unidec_files <- function(result_dir, raw_name, spectrum, out, param) {
  udir <- file.path(result_dir, paste0(raw_name, "_unidecfiles"))
  dir.create(udir, recursive = TRUE, showWarnings = FALSE)
  # sprintf() takes less than half the time of format() and write.table(), for
  # the same 15 significant digits. The spectrum's second file is a copy.
  put <- function(df, file) {
    df <- as.matrix(df)
    writeLines(sprintf("%.14e %.14e", df[, 1], df[, 2]), file)
  }
  spectrum_file <- file.path(result_dir, paste0(raw_name, ".txt"))
  put(spectrum, spectrum_file)
  file.copy(
    spectrum_file,
    file.path(udir, paste0(raw_name, "_rawdata.txt")),
    overwrite = TRUE
  )
  put(out$mass, file.path(udir, paste0(raw_name, "_mass.txt")))
  put(out$peaks, file.path(udir, paste0(raw_name, "_peaks.dat")))
  writeLines(
    sprintf("%s = %f", out$error$Key, out$error$Value),
    file.path(udir, paste0(raw_name, "_error.txt"))
  )
  suppressWarnings(
    unidecr::writeUniDecConfig(param, file.path(udir, paste0(raw_name, "_conf.dat")))
  )
  invisible(udir)
}

# decon_folder_kinds(): what kind of folder each of a run's folders is in ----
# One line for the log: OneDrive-synced, network share or local, for each of
# `paths` (a named list, see decon_run_paths()). Folder kinds only, never the
# paths, so the line names no user, folder or sample. Never signals.
decon_folder_kinds <- function(paths) {
  kind <- function(path) {
    tryCatch(
      {
        p <- tolower(normalizePath(path, winslash = "/", mustWork = FALSE))
        for (var in c("OneDrive", "OneDriveCommercial", "OneDriveConsumer")) {
          root <- Sys.getenv(var)
          if (nzchar(root)) {
            root <- sub("/+$", "", tolower(normalizePath(root, winslash = "/", mustWork = FALSE)))
            if (p == root || startsWith(p, paste0(root, "/"))) {
              return("OneDrive-synced folder")
            }
          }
        }
        if (startsWith(p, "//")) "network share" else "local or mapped drive"
      },
      error = function(e) "unknown"
    )
  }
  notes <- vapply(
    names(paths),
    function(label) {
      if (nzchar(paths[[label]])) paste(label, "on", kind(paths[[label]])) else NA_character_
    },
    character(1)
  )
  notes <- notes[!is.na(notes)]
  if (length(notes)) paste(notes, collapse = "; ") else "not determined"
}

# The folders whose kind the run's log reports (decon_folder_kinds())
decon_run_paths <- function(raw_dirs, result_dir, db_path) {
  list(
    `input` = if (length(raw_dirs)) dirname(raw_dirs[[1]]) else "",
    `results` = result_dir %||% "",
    `database` = if (length(db_path)) dirname(db_path) else ""
  )
}

# decon_mark_unprocessed(): Record samples the run never reached ----
# A sample the run never reached (it was stopped, or crashed) has no status row.  Marking
# those explicitly keeps the DB a complete record of the run, so the UI reports
# a definite outcome for every requested sample instead of stalling.
#' @export
decon_mark_unprocessed <- function(
  db_path,
  sample_names,
  reason = "not_processed"
) {
  tryCatch(
    {
      if (length(sample_names) == 0) {
        return(invisible(0L))
      }
      con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
      if (!DBI::dbExistsTable(con, "status")) {
        return(invisible(0L))
      }
      known <- DBI::dbGetQuery(con, "SELECT sample FROM status")$sample
      missing <- setdiff(sample_names, known)
      if (length(missing) == 0) {
        return(invisible(0L))
      }
      db_with_retry(con, {
        for (s in missing) {
          DBI::dbExecute(
            con,
            "INSERT OR REPLACE INTO status(sample,state,reason,error_msg,timestamp)
             VALUES (?,?,?,?,?)",
            params = list(
              s,
              "failed",
              reason,
              NA_character_,
              format(Sys.time(), "%Y-%m-%d %H:%M:%S")
            )
          )
        }
      })
      invisible(length(missing))
    },
    error = function(e) {
      message("Could not mark unprocessed samples: ", e$message)
      invisible(0L)
    }
  )
}

# decon_samples_with_state(): Which of `sample_bases` are in a given state ----
# Internal helper shared by deconvolute()'s pool-recovery paths, so "which of
# *these* samples ended up done/failed" is read the same way everywhere.
#' @export
decon_samples_with_state <- function(db_path, sample_bases, state) {
  tryCatch(
    {
      if (length(sample_bases) == 0) {
        return(character(0))
      }
      con <- DBI::dbConnect(
        RSQLite::SQLite(),
        db_path,
        flags = RSQLite::SQLITE_RO
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      if (!DBI::dbExistsTable(con, "status")) {
        return(character(0))
      }
      ph <- paste(rep("?", length(sample_bases)), collapse = ",")
      DBI::dbGetQuery(
        con,
        sprintf(
          "SELECT sample FROM status WHERE state = ? AND sample IN (%s)",
          ph
        ),
        params = c(list(state), as.list(sample_bases))
      )$sample
    },
    error = function(e) character(0)
  )
}

# decon_planned_samples(): Samples a run would leave in its database ----
# The queried inputs plus the samples already done in the analysis database
# at `db_path` (a sample in both counts once). The conversion takes at most
# run_limits$max_samples, so a database must not grow beyond that. A missing
# or unreadable database holds nothing.
#' @export
decon_planned_samples <- function(queried, db_path = NULL) {
  queried <- unique(ms_sample_base(queried))
  done <- if (!is.null(db_path) && file.exists(db_path)) {
    tryCatch(
      {
        con <- DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        if (DBI::dbExistsTable(con, "status")) {
          DBI::dbGetQuery(con, "SELECT sample FROM status WHERE state = 'done'")$sample
        } else {
          character(0)
        }
      },
      error = function(e) character(0)
    )
  } else {
    character(0)
  }

  list(new = length(queried), total = length(union(queried, done)))
}

# analysis_name_problem(): Why a name cannot be the result database's file ----
# NULL for a usable name, else one plain-text line for the start interface. The
# name becomes <output path>/<name>.db, so it has to be a file name Windows
# accepts: "a:b" would write to a stream of a file "a", "sub/run" into another
# folder, and "" to the hidden file ".db".
#' @export
analysis_name_problem <- function(name) {
  if (length(name) != 1L || is.na(name) || !nzchar(trimws(name))) {
    return("Select an output file to start ...")
  }
  if (grepl('[<>:"/\\\\|?*[:cntrl:]]', name)) {
    return('Database name must not contain < > : " / \\ | ? * ...')
  }
  if (grepl("[. ]$", name)) {
    return("Database name must not end with a dot or a space ...")
  }
  # Device names stay reserved with an extension ("NUL.db", "nul.x.db")
  if (
    grepl(
      "^(CON|PRN|AUX|NUL|CONIN\\$|CONOUT\\$|(COM|LPT)[0-9\u00b9\u00b2\u00b3]) *(\\.|$)",
      name,
      ignore.case = TRUE
    )
  ) {
    return("Database name is reserved by Windows ...")
  }
  NULL
}

# free_analysis_name(): `name`, or the first of name_2, name_3 ... whose
# database is not in `folder` yet ----
#' @export
free_analysis_name <- function(name, folder) {
  candidate <- name
  n <- 1L
  while (
    length(folder) && file.exists(file.path(folder, paste0(candidate, ".db")))
  ) {
    n <- n + 1L
    candidate <- paste0(name, "_", n)
  }
  candidate
}

# decon_sample_cap_message(): Start-dialog line for a run over the cap ----
# NULL while the planned samples fit.
#' @export
decon_sample_cap_message <- function(planned, max_samples = run_limits$max_samples) {
  if (planned$total <= max_samples) {
    return(NULL)
  }
  paste0(
    "At most <b>",
    max_samples,
    "</b> samples per analysis database. This run would hold <b>",
    planned$total,
    "</b>",
    if (planned$total > planned$new) {
      paste0(" (", planned$new, " queried, the rest already in the database)")
    } else {
      ""
    },
    ". Select fewer samples or start a new analysis."
  )
}

# deconvolute(): Deconvolution ----
# Runs every sample through unidecr, one after another, writing results into
# the shared SQLite DB. This process starts no other process: unidecr gets one
# spectrum per call, so it runs its OpenMP threads (decon_threads()) here
# instead of starting BiocParallel workers.
#' @export
deconvolute <- function(
  raw_dirs,
  result_dir,
  db_path,
  keep_raw_output = FALSE,
  startz = 1,
  endz = 50,
  minmz = "",
  maxmz = "",
  masslb = 5000,
  massub = 500000,
  massbins = 10,
  peakthresh = 0.1,
  peakwindow = 500,
  peaknorm = 1,
  time_start = "",
  time_end = "",
  conf_file = ""
) {
  sample_bases <- ms_sample_base(raw_dirs)
  run_paths <- decon_run_paths(raw_dirs, result_dir, db_path)

  params_list <- list(
    result_dir = result_dir,
    db_path = db_path,
    keep_raw_output = keep_raw_output,
    startz = startz,
    endz = endz,
    minmz = minmz,
    maxmz = maxmz,
    masslb = masslb,
    massub = massub,
    massbins = massbins,
    peakthresh = peakthresh,
    peakwindow = peakwindow,
    peaknorm = peaknorm,
    time_start = time_start,
    time_end = time_end,
    conf_file = conf_file
  )

  message(sprintf(
    "Deconvolution of %d sample(s) with %d thread(s) (%s physical / %s logical cores) ...",
    length(raw_dirs),
    decon_threads(),
    parallel::detectCores(logical = FALSE),
    parallel::detectCores()
  ))
  message("Environment: ", decon_folder_kinds(run_paths))
  # Load the engine ahead of the first sample, so the log marks where start-up
  # ends (see decon_engine_ready()). A failure here is left for the first
  # sample to report.
  t0 <- proc.time()[["elapsed"]]
  try(suppressPackageStartupMessages(loadNamespace("unidecr")), silent = TRUE)
  message(sprintf(
    "%s: unidecr loaded after %.1f s.",
    DECON_ENGINE_READY,
    proc.time()[["elapsed"]] - t0
  ))
  decon_mark_engine_ready(db_path)

  vendor <- raw_dirs[is_vendor_input(raw_dirs)]
  if (length(vendor) > 0) {
    converters <- raw_converters()
    message("Converters for vendor files: ", if (length(converters) == 0) {
      "none"
    } else {
      paste(vapply(converters, function(x) x$exe, ""), collapse = ", ")
    })
    ahead <- convert_ahead(
      vendor,
      file.path(tempdir(), "convert"),
      converters,
      mz_range = c(decon_num(minmz), decon_num(maxmz))
    )
    on.exit(ahead$stop(), add = TRUE)
    params_list$ahead <- ahead
  }

  for (dir in raw_dirs) {
    tryCatch(
      do.call(process_single_dir, c(list(waters_dir = dir), params_list)),
      error = function(e) {
        message("Error processing ", dir, ": ", conditionMessage(e))
      }
    )
  }
  message("Deconvolution finished.")

  decon_mark_unprocessed(db_path, sample_bases)
  invisible(NULL)
}

# parse_wells(): Plate positions of well IDs ----
# "A1", "a01" and "A001" all give row 1 (A), column 1. Anything that is no
# well of a 384-well plate (rows A-P, columns 1-24) gives NA.
# Returns data.frame(well_id, row, col), well_id normalised to "A1".
#' @export
parse_wells <- function(wells) {
  well_id <- gsub(
    "^([A-Z]+)0*(\\d+)$",
    "\\1\\2",
    toupper(trimws(as.character(wells)))
  )
  row <- match(sub("\\d+$", "", well_id), LETTERS[1:16])
  col <- suppressWarnings(as.integer(sub("^[A-Z]+", "", well_id)))
  off <- is.na(row) | is.na(col) | col < 1 | col > 24
  row[off] <- NA_integer_
  col[off] <- NA_integer_
  data.frame(well_id = well_id, row = row, col = col, stringsAsFactors = FALSE)
}

# plate_format(): The 96- or 384-well plate a set of wells belongs to ----
# A 384-well plate once any well lies beyond row H or column 12, a 96-well
# plate otherwise -- never a size in between, however few wells are used.
# Wells off the plate are ignored. For samples without wells (laid out in
# queue order), `n_samples` decides: a 384-well plate beyond 96 samples.
# Shared by the deconvolution's Sample Distribution and the conversion's
# Batch Control heatmaps.
# Returns list(wells, rows, cols), rows and cols as plate positions.
#' @export
plate_format <- function(wells = character(0), n_samples = 0) {
  pos <- parse_wells(wells)
  big <- any(pos$row > 8 | pos$col > 12, na.rm = TRUE) || n_samples > 96
  list(
    wells = if (big) 384L else 96L,
    rows = seq_len(if (big) 16L else 8L),
    cols = seq_len(if (big) 24L else 12L)
  )
}

# plate_layout(): Tile of every sample of a run on the Well Plate ----
# The plate is always shown whole, as a 96-well (8 x 12) or a 384-well
# (16 x 24) plate. With a usable, unique well for every sample ("A1" or
# "A01", a "Plate:" prefix already stripped) the tiles are those wells, on a
# 384-well plate once any well lies beyond row H or column 12 (plate_format(),
# which the conversion's Batch Control heatmaps use too). Otherwise --
# no config, no Well column, or any sample without a well of its own -- the
# samples fill the plate in the order they are queued, left to right and top
# to bottom, on a 96-well plate up to 96 samples, so no sample of the run is
# ever left off the plate.
#
# Returns list(tiles = data.frame(sample, well_id, row, col), rows, cols,
# by_well); row and col are plate positions (row 1 = A), well_id the well, or
# for queue order the position, as "A1"; rows and cols span the plate.
#' @export
plate_layout <- function(samples, wells = NULL) {
  samples <- as.character(samples)
  n <- length(samples)

  by_well <- FALSE
  if (n > 0 && length(wells) == n) {
    pos <- parse_wells(wells)
    well_id <- pos$well_id
    row <- pos$row
    col <- pos$col
    by_well <- !anyNA(row) && !anyDuplicated(well_id)
  }

  format <- if (by_well) plate_format(well_id) else plate_format(n_samples = n)
  rows <- format$rows
  cols <- format$cols

  if (!by_well) {
    pos <- seq_len(n) - 1L
    row <- pos %/% length(cols) + 1L
    col <- pos %% length(cols) + 1L
    well_id <- paste0(LETTERS[row], col)
  }

  list(
    tiles = data.frame(
      sample = samples,
      well_id = well_id,
      row = as.integer(row),
      col = as.integer(col),
      stringsAsFactors = FALSE
    ),
    rows = rows,
    cols = cols,
    by_well = by_well
  )
}

# plate_sample_at(): Sample on the tile at plate position (col, row) ----
# For the click handler: x and y of a plotly click on plate_heatmap().
#' @export
plate_sample_at <- function(plate, col, row) {
  if (is.null(plate) || length(col) != 1 || length(row) != 1) {
    return(character(0))
  }
  tiles <- plate$tiles
  tiles$sample[tiles$col == round(col) & tiles$row == round(row)]
}

# plate_heatmap(): Well plate of a run, coloured by peaks or UniScore ----
# plate:       plate_layout() of the run.
# peak_counts: data.frame(sample, n_peaks) of the samples deconvoluted so far,
#              with 0 for a sample UniDec found no peak in, and their
#              uniscore for `color_by` "uniscore".
# failed:      samples that failed to deconvolute. Their tile stays uncoloured
#              and carries a cross, so a failure stands out from a sample that
#              simply has not been processed yet.
# Axes are numeric (row 1 = A, drawn top down), so a tile is addressed by the
# same (col, row) in clicks, shapes and markers. `source` is the plotly source
# its click events go to.
#' @export
plate_heatmap <- function(
  plate,
  peak_counts = NULL,
  failed = character(0),
  theme = "light",
  source = "A",
  color_by = "peaks"
) {
  by_score <- identical(color_by, "uniscore")
  font_color <- if (theme == "light") "black" else "white"
  # Wells as in the Batch Control plates (batch_plate_heatmap())
  empty_color <- empty_well_color(theme)

  rows <- plate$rows
  cols <- plate$cols
  tiles <- plate$tiles
  nr <- length(rows)
  nc <- length(cols)
  tile_gap <- if (nc > 12) 2 else 3

  if (
    is.null(peak_counts) ||
      !is.data.frame(peak_counts) ||
      !all(c("sample", "n_peaks") %in% names(peak_counts))
  ) {
    peak_counts <- data.frame(sample = character(0), n_peaks = integer(0))
  }

  dims <- list(as.character(rows), as.character(cols))
  z_mat <- matrix(NA_real_, nrow = nr, ncol = nc, dimnames = dims)
  # Queue order puts a sample on a tile, not in that well
  pos_label <- if (plate$by_well) "Well: " else "Position: "
  text_mat <- matrix(
    paste0(pos_label, outer(LETTERS[rows], cols, paste0), "<br>Empty"),
    nrow = nr,
    ncol = nc,
    dimnames = dims
  )

  failed_tiles <- tiles[0, ]
  for (i in seq_len(nrow(tiles))) {
    r <- as.character(tiles$row[i])
    c <- as.character(tiles$col[i])
    s <- tiles$sample[i]
    label <- paste0(pos_label, tiles$well_id[i], "<br>Sample: ", s)
    n_peaks <- peak_counts$n_peaks[match(s, peak_counts$sample)]

    if (!is.na(n_peaks)) {
      score <- peak_counts$uniscore[match(s, peak_counts$sample)] %||% NA_real_
      z_mat[r, c] <- if (by_score) score else n_peaks
      text_mat[r, c] <- paste0(
        label,
        "<br>Peaks: ",
        n_peaks,
        "<br>UniScore: ",
        if (is.na(score)) "not available" else sprintf("%.2f", score)
      )
    } else if (s %in% failed) {
      text_mat[r, c] <- paste0(label, "<br>Failed")
      failed_tiles <- rbind(failed_tiles, tiles[i, ])
    } else {
      text_mat[r, c] <- paste0(label, "<br>Pending")
    }
  }

  # Colour range over the counts on the plate. A single count is centred in
  # the scale rather than pinned to one of its ends.
  counts <- z_mat[!is.na(z_mat)]
  if (length(counts) && min(counts) < max(counts)) {
    zmin <- min(counts)
    zmax <- max(counts)
  } else {
    mid <- if (length(counts)) counts[1] else 1
    zmin <- mid - 1
    zmax <- mid + 1
  }
  # A ramp dark enough throughout for the white count labels
  colorscale <- ramp_colorscale("count", theme)

  # Rough tile size in px for the left-hand card, to scale the count labels
  # and the failure crosses with the plate
  tile_px <- min(420 / nc, 360 / nr)

  # A score takes the width of four digits, and only some tiles have it
  value_label <- if (by_score) {
    list(
      # As text: plotly labelled the wells without a score "0.00"
      template = if (tile_px >= 24) "%{text}" else "",
      text = ifelse(is.na(z_mat), "", sprintf("%.2f", z_mat)),
      # No colour: plotly picks the one that shows on the tile
      font = list(size = round(max(8, min(13, tile_px * 0.35))))
    )
  } else {
    list(
      template = if (tile_px >= 12) "%{z}" else "",
      text = text_mat,
      font = list(
        size = round(max(8, min(14, tile_px * 0.45))),
        color = "white"
      )
    )
  }

  p <- plotly::plot_ly(source = source) |>
    # Every tile in the empty colour underneath; the counts are drawn over it,
    # so a tile without a count (pending, failed, empty) keeps this colour.
    plotly::add_trace(
      type = "heatmap",
      z = matrix(0, nrow = nr, ncol = nc),
      x = cols,
      y = rows,
      colorscale = list(list(0, empty_color), list(1, empty_color)),
      showscale = FALSE,
      xgap = tile_gap,
      ygap = tile_gap,
      hoverinfo = "skip"
    ) |>
    plotly::add_trace(
      type = "heatmap",
      z = z_mat,
      x = cols,
      y = rows,
      colorscale = if (!by_score) colorscale,
      zmin = if (!by_score) zmin,
      zmax = if (!by_score) zmax,
      showscale = by_score,
      coloraxis = if (by_score) "coloraxis",
      xgap = tile_gap,
      ygap = tile_gap,
      text = value_label$text,
      hovertext = text_mat,
      hoverongaps = TRUE,
      hovertemplate = "%{hovertext}<extra></extra>",
      texttemplate = value_label$template,
      textfont = value_label$font
    )

  if (nrow(failed_tiles) > 0) {
    p <- p |>
      plotly::add_trace(
        type = "scatter",
        mode = "markers",
        x = failed_tiles$col,
        y = failed_tiles$row,
        marker = list(
          symbol = "x-thin",
          size = round(max(6, min(18, tile_px * 0.55))),
          color = font_color,
          line = list(color = font_color, width = 2.5)
        ),
        # Clicks on a cross reach the heatmap below, like any other tile
        hoverinfo = "skip",
        showlegend = FALSE
      )
  }

  p <- p |>
    plotly::layout(
      dragmode = FALSE,
      showlegend = FALSE,
      hoverlabel = list(
        bgcolor = "#38387Cdb",
        font = list(size = 14, color = "white"),
        bordercolor = "white"
      ),
      xaxis = list(
        side = "top",
        tickmode = "array",
        tickvals = cols,
        ticktext = as.character(cols),
        tickfont = list(color = font_color, size = 12),
        tickangle = 0,
        ticklen = 0,
        showgrid = FALSE,
        zeroline = FALSE,
        automargin = FALSE,
        range = c(min(cols) - 0.5, max(cols) + 0.5),
        scaleanchor = "y",
        scaleratio = 1,
        # Shrink the plot area to the plate rather than padding the ranges
        constrain = "domain"
      ),
      yaxis = list(
        tickmode = "array",
        tickvals = rows,
        ticktext = LETTERS[rows],
        range = c(max(rows) + 0.5, min(rows) - 0.5),
        constrain = "domain",
        tickfont = list(color = font_color, size = 12),
        ticklen = 0,
        showgrid = FALSE,
        zeroline = FALSE,
        automargin = FALSE
      ),
      margin = list(t = 25, r = 8, b = 10, l = 30),
      plot_bgcolor = "rgba(0,0,0,0)",
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    plotly::config(
      displayModeBar = "hover",
      scrollZoom = FALSE,
      modeBarButtons = list(list(
        "toImage",
        "autoScale2d",
        "resetScale2d",
        "zoomIn2d",
        "zoomOut2d"
      )),
      toImageButtonOptions = list(
        filename = paste0(Sys.Date(), "_Plate_Heatmap")
      )
    )
  if (by_score) {
    p <- plotly::plotly_build(p)
    p$x$layout <- uniscore_scale(p$x$layout, offset = 8, font_color)
  }
  p
}

# plate_highlight(): Layout shapes framing the selected sample's tile ----
# Empty for no selection, "Show All", or a sample not on the plate, which
# clears an earlier frame when sent through relayout.
#' @export
plate_highlight <- function(plate, sample) {
  tiles <- if (is.null(plate)) NULL else plate$tiles
  hit <- if (length(sample) == 1) match(sample, tiles$sample) else NA
  if (is.null(tiles) || is.na(hit)) {
    return(list())
  }
  list(list(
    type = "rect",
    xref = "x",
    yref = "y",
    x0 = tiles$col[hit] - 0.5,
    x1 = tiles$col[hit] + 0.5,
    y0 = tiles$row[hit] - 0.5,
    y1 = tiles$row[hit] + 0.5,
    line = list(color = "rgba(80,200,100,0.95)", width = 3),
    fillcolor = "rgba(0,0,0,0)"
  ))
}

# process_plot_data(): Helper function to harmonize data for plotting ----
#' @export
process_plot_data <- function(
  sample = NULL,
  result_path = NULL,
  raw = FALSE,
  bin_width = 0.01
) {
  if (is.null(sample) & is.null(result_path)) {
    message(
      "Provide either the path to a '.rds' result file or a list object carrying sample results"
    )
    return(NULL)
  }

  # Only a sample carrying hits knows which of its peaks are assigned
  unmatched_peaks <- NULL

  if (!is.null(result_path)) {
    # Get file paths from deconvolution result
    base <- gsub("_unidecfiles", "", basename(result_path))
    raw_file <- file.path(result_path, paste0(base, "_rawdata.txt"))
    mass_file <- file.path(result_path, paste0(base, "_mass.txt"))
    peaks_file <- file.path(result_path, paste0(base, "_peaks.dat"))

    # Abort if files missing
    if (!file.exists(mass_file) || !file.exists(peaks_file)) {
      message("Mass or peak file missing in ", result_path)
      return()
    }

    if (raw) {
      mass <- data.table::fread(
        raw_file,
        sep = " ",
        col.names = c("mass", "intensity")
      )
      mass[, bin := floor(mass / bin_width) * bin_width + bin_width / 2]
      mass <- mass[, .(intensity = sum(intensity)), by = bin]
      data.table::setnames(mass, "bin", "mass")
      mass$intensity <- (mass$intensity - min(mass$intensity)) /
        (max(mass$intensity) - min(mass$intensity)) *
        100
      highlight_peaks <- NULL
    } else {
      # Read mass spectrum and filter zero intensity values
      mass <- utils::read.delim(
        mass_file,
        sep = " ",
        header = FALSE,
        col.names = c("mass", "intensity")
      ) |>
        dplyr::filter(intensity != 0)

      # Cut off outer limits
      mass <- mass[-c(1, nrow(mass)), ]

      # Read detected peaks
      peaks <- utils::read.delim(
        peaks_file,
        sep = " ",
        header = FALSE,
        col.names = c("mass", "intensity")
      )

      # Normalize intensities
      mass$intensity <- mass$intensity / max(mass$intensity) * 100

      # Match peaks to spectrum
      highlight_peaks <- mass[mass$mass %in% peaks$mass, ]
    }
  } else if (!is.null(sample)) {
    if (is.null(sample$hits)) {
      message(
        "Sample has no annotated hits. See: 'add_hits()' applied to a result list."
      )
      return()
    }

    # Read mass spectrum and filter zero intensity values. Base R throughout
    # this branch: it runs once per sample of a spectrum figure, and dplyr's
    # fixed cost per call on these small tables made up most of the time a
    # figure of a hundred samples took to build.
    mass <- as.data.frame(sample$mass)
    mass <- mass[which(mass$intensity != 0), , drop = FALSE]
    rownames(mass) <- NULL

    # Cut off outer limits
    mass <- mass[-c(1, nrow(mass)), ]

    # Normalize intensities
    mass$intensity <- mass$intensity / max(mass$intensity) * 100

    # Merge non-preferred hits per peak: sort preferred first, then collapse
    # multiple interpretations of the same peak into a single combined label.
    # Complexes only: a row without an adduct names its declared compound too
    hits <- as.data.frame(sample$hits)
    hits <- hits[
      !is.na(hits$Compound) & !is.na(hits$`Compound Mw [Da]`),
      ,
      drop = FALSE
    ]
    preferred <- hits$Preferred == "TRUE"
    # By peak, the preferred hit first, then the heavier compound; NA last
    hits <- hits[
      order(
        hits$`Peak [Da]`,
        preferred,
        suppressWarnings(as.numeric(hits$`Compound Mw [Da]`)),
        decreasing = c(FALSE, TRUE, TRUE),
        method = "radix"
      ),
      ,
      drop = FALSE
    ]
    preferred <- hits$Preferred == "TRUE"
    # Grouped by the exact peak mass, in ascending order: split() on the
    # numbers themselves would group by their 15-digit text, merging peaks
    # whose masses differ only in the last digits
    peak_mass <- unique(hits$`Peak [Da]`)
    by_peak <- split(
      seq_len(nrow(hits)),
      factor(match(hits$`Peak [Da]`, peak_mass), levels = seq_along(peak_mass))
    )
    # The preferred hit's value of a peak, NA without one
    pick <- function(col) {
      unname(vapply(
        by_peak,
        function(i) hits[[col]][i[which(preferred[i])[1]]],
        hits[[col]][NA_integer_]
      ))
    }
    compound_hits <- data.frame(
      `Peak [Da]` = peak_mass,
      Compound = pick("Compound"),
      `Compound Mw [Da]` = pick("Compound Mw [Da]"),
      `Binding Stoichiometry` = pick("Binding Stoichiometry"),
      # Protein species the adduct sits on, so the spectrum can relate the
      # peak to its own proteoform rather than to the lightest one
      parent_prot = pick("Measured Mw Protein [Da]"),
      # Every interpretation of the peak for its hover: the preferred one,
      # marked, then the alternatives (heavier compound first), named with
      # their compound where it is not the preferred one's
      mass_stoich_label = unname(vapply(
        by_peak,
        function(i) {
          shift <- paste0(
            "[",
            hits$`Compound Mw [Da]`[i],
            "] x",
            hits$`Binding Stoichiometry`[i]
          )
          p <- which(preferred[i])[1]
          if (length(i) == 1 || is.na(p)) {
            return(paste(shift, collapse = ", "))
          }
          alt <- shift[-p]
          alt_cmp <- hits$Compound[i][-p]
          other <- alt_cmp != hits$Compound[i][p]
          alt[other] <- paste0(alt[other], " (", alt_cmp[other], ")")
          paste0(
            shift[p],
            " (preferred)\nAlternative",
            if (length(alt) > 1) "s",
            ": ",
            paste(alt, collapse = ", ")
          )
        },
        character(1)
      )),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )

    # Unbound protein species, kept ahead of the compound peaks so the protein
    # stays the first entry. A protein can be declared with several masses (e.g.
    # a modified form), so theoretical and measured mass have to be taken as
    # pairs rather than collected column by column.
    prot_species <- sample$hits[, c(
      "Protein",
      "Mw Protein [Da]",
      "Measured Mw Protein [Da]"
    )]
    prot_species <- prot_species[!duplicated(prot_species), ]

    # Peaks: protein species + one entry per unique compound peak
    peaks <- c(
      prot_species$`Measured Mw Protein [Da]`,
      compound_hits$`Peak [Da]`
    )

    # Match peaks to mass spectrum
    indices <- match(peaks, mass$mass)
    peak_df <- mass[indices, ]

    # Get protein and compound names
    name <- c(
      prot_species$Protein,
      compound_hits$Compound
    )

    # Get molecular weights (preferred hit's theoretical mass)
    mw <- c(
      prot_species$`Mw Protein [Da]`,
      compound_hits$`Compound Mw [Da]`
    )

    # Get stoichiometry values (preferred hit)
    multiple <- c(
      rep(1, nrow(prot_species)),
      compound_hits$`Binding Stoichiometry`
    )

    # Combined mass-shift label for hover; NA for the protein peaks
    mass_stoich_label <- c(
      rep(NA_character_, nrow(prot_species)),
      compound_hits$mass_stoich_label
    )

    # Proteoform each peak belongs to: itself for an apo peak, its parent
    # species for an adduct. Drives the mass-difference connectors.
    parent_prot <- c(
      prot_species$`Measured Mw Protein [Da]`,
      compound_hits$parent_prot
    )

    # Summarize in data frame - one row per unique peak
    highlight_peaks <- cbind(
      peak_df,
      name,
      mw,
      multiple,
      mass_stoich_label,
      parent_prot
    )
    highlight_peaks <- highlight_peaks[!is.na(highlight_peaks$name), ]
    rownames(highlight_peaks) <- NULL

    unmatched_peaks <- unmatched_spectrum_peaks(
      sample$peaks,
      assigned = peaks,
      mass = mass
    )
  }

  return(list(
    mass = mass,
    highlight_peaks = highlight_peaks,
    unmatched_peaks = unmatched_peaks
  ))
}

# unmatched_spectrum_peaks(): Detected peaks no hit explains ----
#
# The same peaks the Unmatched [%] quality metric counts: every deconvolution
# peak that is neither a protein species nor a complex. Their height is read off
# the plotted spectrum rather than the peak list, which is normalised
# differently, so the markers sit on the trace like the hit markers do.
unmatched_spectrum_peaks <- function(peaks, assigned, mass) {
  empty <- data.frame(mass = numeric(0), intensity = numeric(0))

  if (is.null(peaks) || !nrow(peaks) || is.null(mass) || !nrow(mass)) {
    return(empty)
  }

  unmatched <- peaks$mass[!peaks$mass %in% assigned]
  unmatched <- unique(unmatched[!is.na(unmatched)])

  if (!length(unmatched)) {
    return(empty)
  }

  # Peak masses lie on the spectrum grid; the nearest point covers a peak that
  # fell on the trimmed outer limits or on a zero-intensity point
  idx <- match(unmatched, mass$mass)
  missing <- is.na(idx)
  idx[missing] <- vapply(
    unmatched[missing],
    function(m) which.min(abs(mass$mass - m)),
    integer(1)
  )

  data.frame(mass = unmatched, intensity = mass$intensity[idx])
}

# Marker style of the unmatched peaks. A cross reads as "not assigned" next to
# the protein diamond and compound circles. 2D traces draw it as a thin,
# line-only cross in `fill` (black on light, white on dark), which reads
# against the spectrum line; 3D scatter traces support only the solid "x" of
# the few symbols they know, filled with the grey `color`.
# 2D marker traces must be SVG: WebGL draws these symbols garbled on some
# GPUs. static/js/webgl.js puts the canvas of the WebGL lines behind them.
#' @export
unmatched_marker <- function(theme = "light") {
  light <- tolower(theme) == "light"
  list(
    symbol = "x-thin-open",
    symbol_3d = "x",
    color = status_colors(if (light) "light" else "dark")$unassigned,
    fill = if (light) "#000000" else "#ffffff",
    # The thin cross is drawn by its line alone
    width = 2
  )
}

# plotly meta tag of the unmatched peak traces, so their visibility can be
# toggled on the rendered figure without rebuilding it
#' @export
unmatched_trace_tag <- "kiwims-unmatched-peaks"

# mass_diff_groups(): Peaks a mass-difference connector may span ----
#
# A connector reports the mass a compound added, so it only ever runs from a
# protein species to the adducts of that same species. Returns one entry per
# species that has adducts, holding the apo peak and its adduct peaks; species
# without a detected apo peak are dropped, since there is nothing to measure the
# shift against. Falls back to "lightest peak is the base" for highlight tables
# that carry no species column (peaks read straight from a file or the DB).
#' @export
mass_diff_groups <- function(highlight_peaks) {
  masses <- sort(unique(stats::na.omit(highlight_peaks$mass)))

  if (length(masses) < 2) {
    return(list())
  }

  if (!"parent_prot" %in% names(highlight_peaks)) {
    return(list(list(base = masses[1], others = masses[-1])))
  }

  parents <- sort(unique(stats::na.omit(highlight_peaks$parent_prot)))
  groups <- list()

  for (parent in parents) {
    # An adduct peak is any peak of this species that is not the apo peak itself
    members <- highlight_peaks$mass[
      !is.na(highlight_peaks$parent_prot) &
        highlight_peaks$parent_prot == parent &
        !is.na(highlight_peaks$mass)
    ]
    others <- sort(unique(members[members != parent]))

    if (!parent %in% masses || !length(others)) {
      next
    }

    groups[[length(groups) + 1]] <- list(base = parent, others = others)
  }

  groups
}

# Mass resolution of a deconvoluted spectrum on screen, whatever sample rate
# the deconvolution ran at: finer than 1 Da is not visible at any useful zoom
# and only costs serialisation and drawing time.
#' @export
spectrum_display_bin <- 1

# The same for the raw m/z spectrum: a charge-state peak of an intact protein
# is several tenths of an m/z wide, so 0.1 still draws it with points to
# spare (about 11k for a 500 - 1600 m/z scan, against 110k at the 0.01 the
# raw data is read at).
#' @export
spectrum_display_bin_mz <- 0.1

# bin_spectrum(): One point per `width` Da, for display ----
# Keeps the most intense point of every bin (not a bin average), so a peak
# apex keeps its exact mass and height and the peak markers, drawn from the
# unbinned peak table, still sit on top of it.
#' @export
bin_spectrum <- function(df, width = spectrum_display_bin, peaks = NULL) {
  if (
    is.null(df) ||
      nrow(df) < 2 ||
      !all(c("mass", "intensity") %in% names(df)) ||
      !is.finite(width) ||
      width <= 0
  ) {
    return(df)
  }

  bin <- floor(df$mass / width)
  by_height <- order(bin, -df$intensity)
  keep <- by_height[!duplicated(bin[by_height])]
  df[sort(unique(c(keep, peak_rows(df, peaks)))), , drop = FALSE]
}

# peak_rows(): Rows of a spectrum that lie on a detected peak ----
# bin_spectrum() and downsample_spectrum() always keep these, so the line
# passes through every peak the markers mark: a small peak next to a taller
# point would otherwise lose its apex to the bin or bucket they share, and
# its marker would float above the line.
peak_rows <- function(df, peaks) {
  if (length(peaks) == 0) {
    return(integer(0))
  }
  which(df$mass %in% peaks)
}

# slim_spectrum(): Build a spectrum figure, trimming what goes to the browser ----
# Once a trace maps a colour, plotly recycles attributes that may vary by
# point (hovertemplate, text, meta) to one copy per point, so a single hover
# template went out 50,000 times. Copies that all agree are collapsed back to
# one value, and line coordinates are rounded to what the screen can show
# (0.01 Da / m/z, 0.01 % intensity) instead of 17 digits. Peak markers keep
# their exact values. Returns the built figure, which further plotly calls
# (layout(), add_trace(), plotly_build()) accept as usual.
#' @export
slim_spectrum <- function(plot) {
  built <- plotly::plotly_build(plot)
  built$x$data <- lapply(built$x$data, function(trace) {
    for (key in c("hovertemplate", "text", "meta")) {
      v <- trace[[key]]
      if (length(v) > 1 && length(unique(v)) == 1) {
        trace[[key]] <- v[[1]]
      }
    }
    if (identical(trace$mode, "lines")) {
      if (is.numeric(trace$x)) trace$x <- round(trace$x, 2)
      if (is.numeric(trace$y)) trace$y <- round(trace$y, 2)
    }
    trace
  })
  built
}

# downsample_spectrum(): Reduce one spectrum to at most `max_points` points ----
#
# Min/max decimation: the trace is cut into buckets and only the lowest and
# highest intensity point of each bucket survives. Unlike plain thinning this
# never shaves a peak apex — the maximum of every bucket is kept by
# construction — so the envelope on screen is the same one the full trace
# would draw, while the baseline points that overplot each other anyway are
# dropped. Peak markers are annotated from `highlight_peaks` and are never
# downsampled, so hit positions stay exact.
# Given a `focus` range (spectrum_focus_range()), three quarters of the points
# go to it: thinned evenly, it would be left with a handful of a wide spectrum.
#' @export
downsample_spectrum <- function(
  df,
  max_points = 4000,
  peaks = NULL,
  focus = NULL
) {
  n <- nrow(df)

  if (
    !is.finite(max_points) ||
      max_points <= 0 ||
      n <= max_points ||
      !all(c("mass", "intensity") %in% names(df))
  ) {
    return(df)
  }

  if (!is.null(focus)) {
    inside <- df$mass >= focus[1] & df$mass <= focus[2]
    n_inside <- min(sum(inside), ceiling(0.75 * max_points))
    kept <- rbind(
      downsample_spectrum(df[inside, , drop = FALSE], n_inside, peaks),
      downsample_spectrum(
        df[!inside, , drop = FALSE],
        max_points - n_inside,
        peaks
      )
    )
    return(kept[order(kept$mass), , drop = FALSE])
  }

  # Two points survive per bucket, so ask for half as many buckets; buckets
  # are runs of equal length along the trace.
  # Buckets of equal length as the columns of a matrix (the last one padded),
  # so the lowest and highest point of every bucket come from one vectorised
  # pass rather than a sort of the whole spectrum
  n_buckets <- max(1L, as.integer(max_points %/% 2))
  len <- ceiling(n / n_buckets)
  pad <- len * ceiling(n / len) - n
  # Padding and missing intensities can win neither the high nor the low
  y <- df$intensity
  y_high <- c(replace(y, is.na(y), -Inf), rep(-Inf, pad))
  y_low <- c(replace(y, is.na(y), Inf), rep(Inf, pad))
  high <- max.col(t(matrix(y_high, nrow = len)), "first")
  low <- max.col(t(matrix(-y_low, nrow = len)), "first")
  offset <- (seq_along(high) - 1) * len
  keep <- c(offset + low, offset + high)
  keep <- keep[keep <= n]

  # Keep the original mass order and both endpoints so the trace still spans
  # the full mass range, and every detected peak (peak_rows()).
  df[sort(unique(c(1L, keep, n, peak_rows(df, peaks)))), , drop = FALSE]
}

# spectrum_focus_range(): Mass range that holds the signal of spectra ----
# A deconvoluted spectrum spans the mass range set for the deconvolution, its
# signal only a small part of it. The range covers every detected peak and
# every point of at least 5 % of its spectrum's maximum, with room for the
# peak labels. `spectra` is a list of process_plot_data() results, which get
# one common range. NULL without any signal.
#' @export
spectrum_focus_range <- function(spectra) {
  signal <- unlist(lapply(spectra, function(d) {
    y <- d$mass$intensity
    c(
      if (any(y > 0, na.rm = TRUE)) {
        range(d$mass$mass[which(y >= 0.05 * max(y, na.rm = TRUE))])
      },
      d$highlight_peaks$mass,
      d$unmatched_peaks$mass
    )
  }))
  signal <- signal[is.finite(signal)]
  if (!length(signal)) {
    return(NULL)
  }
  pad <- max(0.1 * diff(range(signal)), 250)
  c(max(0, min(signal) - pad), max(signal) + pad)
}

# spectrum_x_meta(): Both mass ranges of a figure, for its layout's `meta` ----
# kiwiFitSpectrum() (static/js/webgl.js) switches the figure on screen between
# the two relayout updates in `x_views`, so "Fit Mass Range" needs no rebuild.
# `axis` is the mass axis; `fit_marks` and `full_marks` are further updates
# that go with a range.
#' @export
spectrum_x_meta <- function(
  focus,
  fit,
  axis = "xaxis",
  fit_marks = NULL,
  full_marks = NULL
) {
  if (is.null(focus)) {
    return(NULL)
  }
  list(
    fit = fit,
    x_views = list(
      fit = c(
        stats::setNames(list(focus), paste0(axis, ".range")),
        fit_marks
      ),
      full = c(
        stats::setNames(list(TRUE), paste0(axis, ".autorange")),
        full_marks
      )
    )
  )
}

# relayout_spectrum_marks(): Labels and brackets of a spectrum on screen ----
# Takes them, and the height they need, from the newly built `figure` of the
# same sample. The spectrum itself is neither sent nor drawn again, and a zoom
# on the mass axis stays.
#' @export
relayout_spectrum_marks <- function(session, output_id, figure) {
  layout <- figure$x$layout
  update <- list(
    shapes = layout$shapes %||% list(),
    annotations = layout$annotations %||% list(),
    yaxis.range = layout$yaxis$range,
    margin.t = layout$margin$t
  )
  # The positions of the labels in both ranges
  update$meta <- layout$meta
  plotly::plotlyProxyInvoke(
    plotly::plotlyProxy(output_id, session),
    "relayout",
    update
  )
  invisible(NULL)
}

# peak_label_marks(): Mass labels of the peaks of a spectrum ----
# Per peak a short diagonal leader line and its mass as text, as lists of
# layout shapes and annotations. `spectrum_mass` is the mass axis the peaks are
# drawn on, or the range of it that is shown.
#' @export
peak_label_marks <- function(peaks, spectrum_mass, font_color = "black") {
  # Compute ranges
  x_range <- if (length(spectrum_mass) > 0) {
    max(spectrum_mass, na.rm = TRUE) - min(spectrum_mass, na.rm = TRUE)
  } else {
    1000 # fallback reasonable default
  }

  # Temporary y_range estimate (will finalize later)
  temp_y_range <- 100 + 20 # rough estimate including buffers

  # Assumed plot aspect ratio (width / height) - adjust if your typical plot size differs
  assumed_aspect <- 1.8 # Typical for wide plots; e.g., 900x500 => 1.8

  # Desired vertical rise in y-data units (reduced for shorter lines)
  delta_y <- 2 # % units; reduced from 4

  # Compute delta_x for ~45-degree visual angle
  delta_x <- delta_y * x_range / (assumed_aspect * temp_y_range)

  # Fallback if ranges are zero/invalid
  if (!is.finite(delta_x) || delta_x <= 0) {
    delta_x <- 25 # reduced fallback in Da
  }

  # A declared protein species without an unbound peak (fully converted, or
  # below the detection threshold) has no position in the spectrum. Its shape
  # and label would carry NA coordinates, which plotly draws as a stray line
  # and an "NA Da" label, and which pull the x axis out to 0.
  peaks <- peaks[!is.na(peaks$mass) & !is.na(peaks$intensity), , drop = FALSE]

  list(
    shapes = lapply(seq_len(nrow(peaks)), function(i) {
      # Leader line, up and right (short segment + arrowhead at END)
      list(
        type = "line",
        x0 = peaks$mass[i],
        y0 = peaks$intensity[i],
        x1 = peaks$mass[i] + delta_x,
        y1 = peaks$intensity[i] + delta_y,
        line = list(color = font_color, width = 1.5),
        arrowhead = 2, # arrow at end
        arrowsize = 0.9,
        arrowwidth = 1.3,
        standoff = 3, # small gap at start
        layer = "below" # <-- KEY CHANGE: place behind markers
      )
    }),
    annotations = lapply(seq_len(nrow(peaks)), function(i) {
      # Text label slightly right and above the arrow end
      list(
        x = peaks$mass[i] + delta_x + (delta_x * 0.02),
        y = peaks$intensity[i] + delta_y,
        text = sprintf("%.1f Da", peaks$mass[i]),
        showarrow = FALSE,
        font = list(color = font_color, size = 11),
        xanchor = "left",
        yanchor = "bottom"
      )
    })
  )
}

# score_trace(): The UniScore of its sample on a trace of a spectrum ----
# Named in the hover label, and with `fill` as the colour of the markers.
# Returned as it is without a score.
#' @export
score_trace <- function(trace, score, fill = TRUE) {
  score <- suppressWarnings(as.numeric(score))
  if (!isTRUE(is.finite(score))) {
    return(trace)
  }
  if (fill) {
    trace$marker$color <- I(rep(score, length(trace$x)))
    trace$marker$coloraxis <- "coloraxis"
  }
  label <- sprintf("<br>UniScore: %.2f", score)
  if (identical(trace$mode, "lines")) {
    trace$hovertemplate <- sub(
      "<extra>",
      paste0(label, "<extra>"),
      trace$hovertemplate,
      fixed = TRUE
    )
  } else {
    trace$text <- I(paste0(trace$text, label))
  }
  trace
}

# uniscore_scale(): The UniScore colours and their key in a figure's layout ----
# Always 0 to 1, so colours compare between figures. The key is one row under
# the plot, as under the Batch Control plates: the name, the bar and its ticks,
# `offset` pixels below the plot area (its axis labels). plotly's own colorbar
# reserves a margin that depends on the legend, and its title a row of its own;
# drawn as shapes and annotations in pixels, the parts keep together, and an
# export scales them with the labels (downloadPlot in main.R).
# With the markers hidden (`show` FALSE) the key is hidden and its margin given
# back; kiwiShowPeakSymbols() (static/js/webgl.js) switches both on screen.
#' @export
uniscore_scale <- function(layout, offset, font_color = NULL, show = TRUE) {
  layout$coloraxis <- list(
    cmin = 0,
    cmax = 1,
    colorscale = "Viridis",
    showscale = FALSE
  )
  margin <- list(
    shown = offset + 30,
    hidden = min(layout$margin$b, offset + 30)
  )
  layout$meta$key_margin <- margin
  layout$margin$b <- if (show) margin$shown else margin$hidden
  # The title of the mass axis right under its ticks: without a standoff plotly
  # moves it down into the key where there is a legend
  title <- layout$xaxis$title
  if (is.character(title) && any(nzchar(title))) {
    layout$xaxis$title <- list(text = title)
  }
  if (length(layout$xaxis$title$text)) {
    layout$xaxis$title$standoff <- 6
  }
  layout$shapes <- c(layout$shapes, uniscore_bar(offset, show))
  label <- function(text, x, y, xanchor, yanchor, size) {
    list(
      name = "kiwims-uniscore",
      visible = show,
      text = text,
      showarrow = FALSE,
      xref = "paper",
      yref = "paper",
      x = 0.5,
      y = 0,
      xanchor = xanchor,
      yanchor = yanchor,
      xshift = x,
      yshift = -offset - y,
      borderpad = 0,
      font = c(list(size = size), color = font_color)
    )
  }
  layout$annotations <- c(
    layout$annotations,
    list(
      label("UniScore", -56, 6, "right", "middle", 12),
      label("0", -48, 11, "center", "top", 11),
      label("0.5", 32, 11, "center", "top", 11),
      label("1", 112, 11, "center", "top", 11)
    )
  )
  layout
}

# The bar of the key, 160 x 12 px, as layout shapes. Each step reaches to the
# right end under the next ones, which leaves no gaps between them.
#' @export
uniscore_bar <- function(offset, show = TRUE) {
  steps <- 80
  colors <- substr(viridisLite::viridis(steps), 1, 7)
  lapply(seq_len(steps), function(i) {
    list(
      name = "kiwims-uniscore",
      visible = show,
      type = "rect",
      xref = "paper",
      yref = "paper",
      xsizemode = "pixel",
      ysizemode = "pixel",
      xanchor = 0.5,
      yanchor = 0,
      x0 = -48 + (i - 1) * 160 / steps,
      x1 = 112,
      y0 = -offset,
      y1 = -offset - 12,
      fillcolor = colors[i],
      line = list(width = 0)
    )
  })
}

# color_by_uniscore(): The UniScore on the peaks of one spectrum ----
# `x` is the `x` of a built spectrum_plot() figure. The hover labels name the
# score, and with `fill` the peaks are coloured by it; unmatched peaks keep
# their own colour.
#' @export
color_by_uniscore <- function(x, score, fill = TRUE) {
  if (!isTRUE(is.finite(score))) {
    return(x)
  }
  peaks <- vapply(
    x$data,
    function(t) {
      identical(t$mode, "markers") && !unmatched_trace_tag %in% t$meta
    },
    logical(1)
  )
  x$data <- Map(score_trace, x$data, score, fill = fill & peaks)
  if (fill && any(peaks)) {
    shown <- vapply(x$data[peaks], function(t) !isFALSE(t$visible), logical(1))
    x$layout <- uniscore_scale(x$layout, offset = 50, show = any(shown))
  }
  x
}

# sample_uniscore(): UniScore of a sample of the conversion results ----
#' @export
sample_uniscore <- function(sample) {
  fit <- sample$error
  as.numeric(fit$Value[match("uniscore", fit$Key)] %||% NA)[1]
}

# spectrum_plot(): Make spectrum plot interactively (plotly) or non-interactively (ggplot2) ----
#' @export
spectrum_plot <- function(
  result_path = NULL,
  sample = NULL,
  plot_data = NULL,
  raw = FALSE,
  interactive = TRUE,
  bin_width = 0.01,
  theme = "light",
  color_cmp = NULL,
  color_variable = NULL,
  symbol_cmp = NULL,
  show_peak_labels = TRUE,
  show_mass_diff = TRUE,
  show_unmatched = FALSE,
  show_peak_symbols = TRUE,
  # Between the brackets of the mass differences, in % intensity
  diff_spacing = 5,
  # Show the range with signal only (spectrum_focus_range()), not for `raw`
  fit_range = TRUE,
  # Fills the peak markers by the UniScore of the sample, which their hover
  # labels name in any case (color_by_uniscore())
  uniscore = FALSE
) {
  score <- if (is.null(sample)) plot_data$uniscore else sample_uniscore(sample)
  if (is.null(plot_data)) {
    plot_data <- process_plot_data(
      sample,
      result_path,
      raw = raw,
      bin_width = bin_width
    )
  }

  # Theme Styling Logic
  marker_fill_color <- "#ffa100"
  if (tolower(theme) == "light") {
    bg_color <- "rgba(0,0,0,0)"
    plot_bg_color <- "rgba(0,0,0,0)"
    font_color <- "black"
    grid_color <- "rgba(0, 0, 0, 0.1)"
    zeroline_color <- "rgba(0, 0, 0, 0.5)"
    data_line_color <- "black"
    marker_border_color <- "#000000"
  } else {
    bg_color <- "rgba(0,0,0,0)"
    plot_bg_color <- "rgba(0,0,0,0)"
    font_color <- "white"
    grid_color <- "rgba(255, 255, 255, 0.2)"
    zeroline_color <- "rgba(255, 255, 255, 0.5)"
    data_line_color <- "white"
    marker_border_color <- "#ffffff"
  }

  # Conversion results colour the annotation like their other plots: the
  # protein in the font colour, compounds in their own colours, or everything
  # in the sample's colour
  sample_color <- NULL
  if (identical(color_variable, "Samples") && !is.null(color_cmp)) {
    sample_color <- unname(color_cmp[1])
    data_line_color <- sample_color
  }
  if (!is.null(color_cmp)) {
    protein_fill_color <- font_color
    protein_border_color <- if (tolower(theme) == "light") {
      "#ffffff"
    } else {
      "#000000"
    }
  }

  x_meta <- NULL

  # Interactive plotly
  if (raw) {
    plot <- plotly::plot_ly(
      # Display resolution only, as for the deconvoluted spectrum below
      bin_spectrum(as.data.frame(plot_data$mass), spectrum_display_bin_mz),
      x = ~mass,
      y = ~intensity,
      type = "scattergl",
      mode = "lines",
      color = I(data_line_color),
      # A template, not a text string per point (most of the payload)
      hovertemplate = "m/z: %{x:.2f}<br>Intensity: %{y:.2f}%<extra></extra>"
    ) |>
      plotly::layout(
        hovermode = "closest",
        paper_bgcolor = bg_color,
        plot_bgcolor = plot_bg_color,
        font = list(size = 14, color = font_color),
        yaxis = list(
          title = "Intensity [%]",
          color = font_color,
          showgrid = TRUE,
          gridcolor = grid_color,
          zeroline = FALSE,
          zerolinecolor = zeroline_color,
          ticks = "outside",
          tickcolor = "transparent"
        ),
        xaxis = list(
          title = "m/z [Th]",
          color = font_color,
          showgrid = TRUE,
          gridcolor = grid_color,
          zeroline = FALSE,
          zerolinecolor = zeroline_color
        ),
        margin = list(t = 0, r = 0, b = 0, l = 50)
      ) |>
      plotly::config(
        displayModeBar = "hover",
        scrollZoom = FALSE,
        modeBarButtons = list(list(
          "toImage",
          "autoScale2d",
          "resetScale2d",
          "zoomIn2d",
          "zoomOut2d"
        ))
      )
  } else {
    focus <- spectrum_focus_range(list(plot_data))
    fit_range <- !isFALSE(fit_range) && !is.null(focus)
    x_meta <- spectrum_x_meta(focus, fit_range)

    plot <- plotly::plot_ly(
      # Display resolution only; the peaks and labels below use the full data,
      # and the line keeps every peak's point, so the markers sit on it
      bin_spectrum(
        plot_data$mass,
        peaks = c(plot_data$highlight_peaks$mass, plot_data$unmatched_peaks$mass)
      ),
      x = ~mass,
      y = ~intensity,
      type = "scattergl",
      mode = "lines",
      color = I(data_line_color),
      showlegend = FALSE,
      # A template, not a text string per point (most of the payload)
      hovertemplate = "Mass: %{x:.1f} Da<br>Intensity: %{y:.2f}%<extra></extra>"
    )

    # Prepare yaxis list
    yaxis_list <- list(
      title = "Intensity [%]",
      color = font_color,
      showgrid = TRUE,
      gridcolor = grid_color,
      zeroline = FALSE,
      zerolinecolor = zeroline_color,
      ticks = "outside",
      tickcolor = "transparent",
      range = list(0, 105)
    )

    # Prepare xaxis list
    xaxis_list <- list(
      title = "Mass [Da]",
      color = font_color,
      showgrid = TRUE,
      gridcolor = grid_color,
      zeroline = FALSE,
      zerolinecolor = zeroline_color
    )
    if (fit_range) {
      xaxis_list$range <- focus
    }

    # If annotated peaks present add markers
    if (!all(is.na(plot_data$highlight_peaks$mass))) {
      if (is.null(sample)) {
        # Simple peaks from file or DB — no compound annotation columns
        plot <- plotly::add_markers(
          plot,
          data = plot_data$highlight_peaks,
          x = ~mass,
          y = ~intensity,
          marker = list(
            color = marker_fill_color,
            line = list(
              color = marker_border_color,
              width = 1,
              zindex = 100
            ),
            symbol = "circle",
            size = 12,
            zindex = 100
          ),
          hoverinfo = "text",
          text = ~ paste0(
            "Mass: ",
            mass,
            " Da\nIntensity: ",
            round(intensity, 2),
            "%"
          ),
          # Always built, only hidden, so the figure on screen can show them
          # again without a rebuild
          visible = isTRUE(show_peak_symbols),
          showlegend = FALSE
        )
      } else {
        if (!is.null(color_cmp)) {
          # Prepare marker symbols
          plot_data$highlight_peaks <- dplyr::mutate(
            plot_data$highlight_peaks,
            # Compounds in the shape of their colour round when given
            symbol = ifelse(
              name == plot_data$highlight_peaks$name[1],
              "diamond",
              if (is.null(symbol_cmp)) {
                "circle"
              } else {
                dplyr::coalesce(
                  unname(symbol_cmp[as.character(name)]),
                  "circle"
                )
              }
            ),
            color = ifelse(
              name == plot_data$highlight_peaks$name[1],
              protein_fill_color,
              sample_color %||% font_color
            ),
            linecolor = ifelse(
              name == plot_data$highlight_peaks$name[1],
              protein_border_color,
              marker_border_color
            )
          )

          # Prepare marker colors
          if (color_variable == "Compounds") {
            # The protein carries one marker color, no matter how many of its
            # declared mass species are annotated in the spectrum - or none,
            # when no unbound species was detected
            prot_names <- unique(plot_data$highlight_peaks$name[
              !plot_data$highlight_peaks$name %in% names(color_cmp)
            ])
            color_cmp <- c(
              stats::setNames(
                rep(protein_fill_color, length(prot_names)),
                prot_names
              ),
              color_cmp
            )

            plot_data$highlight_peaks$color <- color_cmp[match(
              if (color_variable == "Samples") {
                as.character(plot_data$highlight_peaks$mw)
              } else if (color_variable == "Compounds") {
                plot_data$highlight_peaks$name
              },
              names(color_cmp)
            )]
          }
        }

        peaks_data <- plot_data$highlight_peaks[
          !is.na(plot_data$highlight_peaks$intensity),
        ]
        for (peak_name in unique(peaks_data$name)) {
          nd <- peaks_data[peaks_data$name == peak_name, ]
          plot <- plotly::add_markers(
            plot,
            data = nd,
            x = ~mass,
            y = ~intensity,
            name = peak_name,
            marker = list(
              color = if (!is.null(color_cmp)) {
                ~ I(color)
              } else {
                marker_fill_color
              },
              line = list(color = ~ I(linecolor), width = 1),
              symbol = ~ I(symbol),
              size = 12,
              zindex = 100
            ),
            hoverinfo = "text",
            text = ~ paste0(
              "Name: ",
              name,
              "\nMeasured: ",
              mass,
              " Da",
              "\nIntensity: ",
              round(intensity, 2),
              "%\n",
              ifelse(
                is.na(mass_stoich_label),
                paste0("Theor. Mw: ", mw),
                paste0("Mass Shifts: ", mass_stoich_label)
              )
            ),
            visible = isTRUE(show_peak_symbols),
            showlegend = TRUE
          )
        }
      }

      # Annotation logic for mass difference + per-peak labels
      shapes <- NULL
      annotations <- NULL
      unique_masses <- sort(unique(plot_data$highlight_peaks$mass))

      # The mass-difference label is anchored just above its connector, which
      # sits at the very top of the y range - and the layout below asks for a
      # top margin of 0, which leaves no paper above the plot area for the
      # label to be drawn on, so it is cut off at the edge of the figure.
      # Reserve a strip for it whenever that label is going to be drawn.
      top_margin <- if (show_mass_diff && length(unique_masses) >= 2) 28 else 0

      # Guard the connector block below against a highlight table that carries
      # no unique masses at all
      if (length(unique_masses) < 2) {
        show_mass_diff <- FALSE
      }

      # Mass difference connector (if enabled and two or more unique masses).
      #
      # A connector states the mass a compound added to the protein, so it runs
      # from a protein species to the adducts of that same species. When the
      # protein was declared with several masses (proteoforms), each of them is
      # its own base: connecting them to one another would label the proteoform
      # offset as if it were a binding event, and connecting an adduct to a
      # foreign proteoform would state a mass shift that never happened.
      diff_groups <- mass_diff_groups(plot_data$highlight_peaks)

      if (show_mass_diff && length(diff_groups) > 0) {
        global_max_i <- max(plot_data$highlight_peaks$intensity, na.rm = TRUE)
        y_offset <- 5 # Initial offset above global max intensity
        line_spacing <- diff_spacing

        shapes <- list()
        level <- 0 # Connector height rank across all species

        for (grp in diff_groups) {
          base_mass <- grp$base
          other_masses <- grp$others
          base_i <- plot_data$highlight_peaks$intensity[
            plot_data$highlight_peaks$mass == base_mass
          ][1]

          # Vertical line for the base peak up to this species' highest y_line
          max_y_line <- global_max_i +
            y_offset +
            (level + length(other_masses) - 1) * line_spacing

          shapes[[length(shapes) + 1]] <- list(
            type = "line",
            x0 = base_mass,
            y0 = base_i,
            x1 = base_mass,
            y1 = max_y_line,
            line = list(color = font_color, width = 1, dash = "dot")
          )

          # Add branches for each adduct of this species
          for (j in seq_along(other_masses)) {
            x2 <- other_masses[j]
            diff <- x2 - base_mass
            i2 <- plot_data$highlight_peaks$intensity[
              plot_data$highlight_peaks$mass == x2
            ][1]
            y_line <- global_max_i + y_offset + level * line_spacing
            level <- level + 1
            mid_x <- (base_mass + x2) / 2
            diff_text <- sprintf("%.2f Da", diff)

            # Vertical line from the other peak up to its y_line
            shapes[[length(shapes) + 1]] <- list(
              type = "line",
              x0 = x2,
              y0 = i2,
              x1 = x2,
              y1 = y_line,
              line = list(color = font_color, width = 1, dash = "dot")
            )

            # Horizontal line from base to other at y_line
            shapes[[length(shapes) + 1]] <- list(
              type = "line",
              x0 = base_mass,
              y0 = y_line,
              x1 = x2,
              y1 = y_line,
              line = list(color = font_color, width = 1, dash = "dot")
            )

            # Text annotation above the horizontal line.
            #
            # Anchored by its bottom edge to the connector rather than centred
            # on a fixed data-space offset above it. The old +1.5 offset was a
            # constant in y units while the text height is set by the font, so
            # a larger label grew down past the offset and sat on the very line
            # it labels. yshift is a pixel gap, which keeps clear of the line at
            # any font size and scales with the label size on export.
            annotations[[length(annotations) + 1]] <- list(
              x = mid_x,
              y = y_line,
              text = diff_text,
              showarrow = FALSE,
              yanchor = "bottom",
              yshift = 3,
              font = list(color = font_color, size = 12)
            )
          }
        }
      }

      # Add short diagonal leader + text label for each peak (if enabled).
      # Unmatched peaks are labelled too while their markers are shown.
      peak_labels <- list()
      leader_lines <- list()
      label_peaks <- plot_data$highlight_peaks[, c("mass", "intensity")]
      if (
        isTRUE(show_unmatched) &&
          !is.null(plot_data$unmatched_peaks) &&
          nrow(plot_data$unmatched_peaks) > 0
      ) {
        label_peaks <- rbind(
          label_peaks,
          plot_data$unmatched_peaks[, c("mass", "intensity")]
        )
      }

      if (show_peak_labels) {
        # The leader lines are as long as the range shown makes them
        views <- lapply(
          list(fit = focus, full = plot_data$mass$mass),
          function(shown) peak_label_marks(label_peaks, shown, font_color)
        )
        marks <- views[[if (fit_range) "fit" else "full"]]
        leader_lines <- marks$shapes
        peak_labels <- marks$annotations

        moved <- lapply(views, function(m) {
          i <- seq_along(m$shapes) - 1L
          c(
            stats::setNames(
              lapply(m$shapes, `[[`, "x1"),
              sprintf("shapes[%d].x1", i + length(shapes))
            ),
            stats::setNames(
              lapply(m$annotations, `[[`, "x"),
              sprintf("annotations[%d].x", i + length(annotations))
            )
          )
        })
        x_meta <- spectrum_x_meta(
          focus,
          fit_range,
          fit_marks = moved$fit,
          full_marks = moved$full
        )
      }

      # Combine all shapes and annotations
      all_shapes <- c(shapes, leader_lines)
      all_annotations <- c(annotations, peak_labels)

      # Precisely calculate the minimum required max_y_needed
      max_peak_y <- if (nrow(plot_data$highlight_peaks) > 0) {
        max(plot_data$highlight_peaks$intensity, na.rm = TRUE)
      } else {
        0
      }

      max_shape_y <- if (length(all_shapes) > 0) {
        max(
          sapply(all_shapes, function(s) max(c(s$y0, s$y1), na.rm = TRUE)),
          na.rm = TRUE
        )
      } else {
        0
      }

      max_anno_y <- if (length(all_annotations) > 0) {
        max(
          sapply(all_annotations, function(a) if (!is.null(a$y)) a$y else 0),
          na.rm = TRUE
        )
      } else {
        0
      }

      overall_max_y <- max(
        c(100, max_peak_y, max_shape_y, max_anno_y),
        na.rm = TRUE
      )

      # Add buffer depending on whether annotations are present
      if (show_peak_labels && nrow(label_peaks) > 0) {
        # When peak labels are active → need more headroom for text above the highest peak
        text_buffer <- 5 # increased to prevent clipping of highest label
      } else if (show_mass_diff && length(unique_masses) >= 2) {
        # When only mass diff is active → smaller buffer is usually enough
        text_buffer <- 3
      } else {
        # No annotations → minimal or no extra buffer needed
        text_buffer <- 2
      }

      max_y_needed <- overall_max_y + text_buffer

      yaxis_list$range <- c(0, max(max_y_needed, 105))
    } else {
      top_margin <- 0
      all_shapes <- NULL
      all_annotations <- NULL
    }

    # Peaks no hit explains. Always built when present, so the figure on screen
    # can show or hide them without a rebuild; see unmatched_trace_tag.
    unmatched <- plot_data$unmatched_peaks
    if (!is.null(unmatched) && nrow(unmatched) > 0) {
      um <- unmatched_marker(theme)
      plot <- plotly::add_markers(
        plot,
        data = unmatched,
        x = ~mass,
        y = ~intensity,
        name = "Unmatched",
        visible = isTRUE(show_unmatched),
        meta = unmatched_trace_tag,
        # Open symbols are drawn by their line alone
        marker = list(
          color = um$fill,
          line = list(color = um$fill, width = um$width),
          symbol = um$symbol,
          size = 9
        ),
        hoverinfo = "text",
        text = ~ paste0(
          "Unmatched Peak",
          "\nMeasured: ",
          mass,
          " Da\nIntensity: ",
          round(intensity, 2),
          "%"
        ),
        showlegend = TRUE
      )
    }

    plot <- plotly::layout(
      plot,
      hovermode = "closest",
      paper_bgcolor = bg_color,
      plot_bgcolor = plot_bg_color,
      font = list(size = 14, color = font_color),
      yaxis = yaxis_list,
      xaxis = xaxis_list,
      shapes = all_shapes,
      annotations = all_annotations,
      showlegend = !is.null(sample),
      legend = list(
        bgcolor = "rgba(0,0,0,0)",
        font = list(color = font_color, size = 12),
        itemclick = FALSE,
        itemdoubleclick = FALSE
      ),
      margin = list(t = top_margin, r = 0, b = 0, l = 50)
    ) |>
      plotly::config(
        displayModeBar = "hover",
        scrollZoom = FALSE,
        modeBarButtons = list(list(
          "toImage",
          "autoScale2d",
          "resetScale2d",
          "zoomIn2d",
          "zoomOut2d"
        ))
      )
  }

  plot <- slim_spectrum(plot)
  # The markers inherit the hover template of the line, which would be shown
  # instead of their own labels
  plot$x$data <- lapply(plot$x$data, function(t) {
    if (identical(t$mode, "markers")) t$hovertemplate <- NULL
    t
  })
  plot$x$layout$meta <- x_meta
  if (!raw) {
    plot$x <- color_by_uniscore(plot$x, score, fill = isTRUE(uniscore))
  }
  plot
}

# decon_progress_count(): Count done samples, optionally restricted to a set ----
# Pass `samples` (character vector of sample base names) to count only the
# samples being processed in the current run — avoids inflated counts from
# pre-existing done records when extending an existing DB.
#' @export
decon_progress_count <- function(db_path, samples = NULL) {
  tryCatch(
    {
      con <- DBI::dbConnect(
        RSQLite::SQLite(),
        db_path,
        flags = RSQLite::SQLITE_RO
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      if (!DBI::dbExistsTable(con, "status")) {
        return(0L)
      }
      if (!is.null(samples) && length(samples) > 0) {
        ph <- paste(rep("?", length(samples)), collapse = ",")
        DBI::dbGetQuery(
          con,
          sprintf(
            "SELECT COUNT(*) AS n FROM status WHERE state='done' AND sample IN (%s)",
            ph
          ),
          params = as.list(samples)
        )$n
      } else {
        DBI::dbGetQuery(
          con,
          "SELECT COUNT(*) AS n FROM status WHERE state='done'"
        )$n
      }
    },
    error = function(e) 0L
  )
}

# decon_engine_ready(): Has the run finished starting its engine? ----
# deconvolute() creates the 'engine_ready' table (decon_mark_engine_ready())
# once unidecr is loaded. Until then "Initializing" is pure start-up, which is slow only on
# a cold machine (first run after an install); after it the run is processing
# samples, and a long wait there is the data's, not the start-up's.
#
# A table rather than a line in the run's log, because that log is not reliable
# to read back mid-run. Same pattern as the 'completed' sentinel; the execute
# script drops a stale one at start and generate_decon_rslt() drops it again,
# so finished databases do not carry it.
DECON_ENGINE_READY <- "Deconvolution engine ready"

#' @export
decon_engine_ready <- function(db_path) {
  tryCatch(
    {
      # synchronous = NULL: a read-only check has nothing to sync, and setting
      # it warns "database is locked" each time it lands on the subprocess's
      # set-up writes, which a slow start polls through hundreds of times.
      con <- DBI::dbConnect(
        RSQLite::SQLite(),
        db_path,
        flags = RSQLite::SQLITE_RO,
        synchronous = NULL
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      DBI::dbExistsTable(con, "engine_ready")
    },
    error = function(e) FALSE
  )
}

# decon_mark_engine_ready(): Record the end of start-up for the UI ----
# Never fails the run: without the table the UI only shows its slow-start note
# for longer than needed.
decon_mark_engine_ready <- function(db_path) {
  tryCatch(
    {
      con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      DBI::dbExecute(con, "PRAGMA busy_timeout=5000")
      DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS engine_ready (at TEXT)")
    },
    error = function(e) {
      message("Could not mark the engine ready: ", conditionMessage(e))
    }
  )
  invisible(NULL)
}

# decon_is_complete(): TRUE when the 'completed' sentinel table exists ----
#' @export
decon_is_complete <- function(db_path) {
  tryCatch(
    {
      con <- DBI::dbConnect(
        RSQLite::SQLite(),
        db_path,
        flags = RSQLite::SQLITE_RO
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      DBI::dbExistsTable(con, "completed")
    },
    error = function(e) FALSE
  )
}

# decon_exit_failed(): Whether a run whose process has ended counts as failed ----
# `complete` is the sentinel read after the exit. An exit status of 0 alone does
# not mean a finished run, and an unknown one (NA, NULL) not a failed one: there
# the sentinel decides. So it does for a negative one, which is Windows' code of
# a crash: on Windows computers with an ARM processor, R crashes while closing,
# after all results are written.
#' @export
decon_exit_failed <- function(exit_status, complete) {
  known <- length(exit_status) == 1L && !is.na(exit_status)
  (known && exit_status > 0) || !isTRUE(complete)
}

# decon_clear_previous(): Make a database read as "not started" for a new run ----
# Drops the completion sentinel and the status rows of the samples about to be
# processed. The run's process does the same, but only once it is up; until
# then the progress poll would read the previous run as this one's result.
#' @export
decon_clear_previous <- function(db_path, samples) {
  if (!file.exists(db_path)) {
    return(invisible(NULL))
  }
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (DBI::dbExistsTable(con, "completed")) {
    DBI::dbExecute(con, "DROP TABLE completed")
  }
  if (DBI::dbExistsTable(con, "status")) {
    for (s in samples) {
      DBI::dbExecute(
        con,
        "DELETE FROM status WHERE sample = ?",
        params = list(s)
      )
    }
  }
  invisible(NULL)
}

# decon_log_reader(): Follow a growing log file ----
# Returns a function(path) giving list(text, changed): the whole log so far,
# reading only what was appended since the previous call. The last bytes already
# read are read again with it: when they are no longer what they were, the file
# was truncated or replaced (even by a longer one) and is read from its start.
#' @export
decon_log_reader <- function() {
  seen <- NULL # path followed
  offset <- 0
  tail_bytes <- raw() # what precedes `offset` in the file
  text <- "" # complete lines, decoded
  partial <- raw() # the unfinished last line, undecoded

  decode <- function(bytes, sub) {
    out <- rawToChar(bytes[bytes != as.raw(0)])
    out <- iconv(out, "UTF-8", "UTF-8", sub = sub)
    gsub("\r\n?", "\n", out)
  }

  function(path) {
    changed <- !identical(path, seen)
    restart <- function() {
      offset <<- 0
      tail_bytes <<- raw()
      text <<- ""
      partial <<- raw()
      changed <<- TRUE
    }
    if (changed) {
      restart()
      seen <<- path
    }

    con <- file(path, "rb")
    on.exit(close(con), add = TRUE)
    if (offset > 0) {
      seek(con, offset - length(tail_bytes))
      if (!identical(readBin(con, "raw", length(tail_bytes)), tail_bytes)) {
        restart()
        seek(con, 0)
      }
    }

    # To the end as the file is now, whatever its size said a moment ago
    chunks <- list()
    repeat {
      chunk <- readBin(con, "raw", 1048576L)
      if (!length(chunk)) {
        break
      }
      chunks[[length(chunks) + 1L]] <- chunk
    }
    added <- do.call(c, chunks)

    if (length(added)) {
      changed <- TRUE
      offset <<- offset + length(added)
      tail_bytes <<- utils::tail(c(tail_bytes, added), 256L)
      # Cut after the last newline, which no multi-byte character spans
      buffer <- c(partial, added)
      cut <- max(0L, which(buffer == as.raw(10L)))
      if (cut > 0) {
        text <<- paste0(text, decode(buffer[seq_len(cut)], "byte"))
      }
      partial <<- buffer[seq_along(buffer) > cut]
    }

    # sub = "": the first half of a character still being written is left out
    list(text = paste0(text, decode(partial, "")), changed = changed)
  }
}

# decon_poll_status(): Everything the progress poll reads, in one connection ----
# The UI polls a running deconvolution every second. Reading the failed
# samples, the done count, the start-up and the completion sentinels through
# the four helpers above opened four connections a second to a database in the
# user's destination folder -- cheap on a local disk, but each open is a file
# open that security software inspects, and on a network or synced folder a
# round trip of its own. One short-lived read-only connection per poll gives
# the same answers.
#
# Deliberately not a connection held across polls: the execute script's
# closing WAL cleanup switches the database out of WAL mode, which needs it to
# be the only connection, and an idle reader in the UI would make it fail.
#
# Returns list(failed, done, engine_ready, complete), or NULL when the database
# could not be read (locked by the run's writes, not created yet). That is not
# "nothing done": taken for it, the progress fell back to "Initializing" at 0 %
# in the middle of a run (KIWI-202).
#' @export
decon_poll_status <- function(db_path, samples = NULL) {
  tryCatch(
    {
      # synchronous = NULL: see decon_engine_ready()
      con <- DBI::dbConnect(
        RSQLite::SQLite(),
        db_path,
        flags = RSQLite::SQLITE_RO,
        synchronous = NULL
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      tables <- DBI::dbListTables(con)
      out <- list(
        failed = character(0),
        done = 0L,
        engine_ready = "engine_ready" %in% tables,
        complete = "completed" %in% tables
      )
      if ("status" %in% tables) {
        out$failed <- DBI::dbGetQuery(
          con,
          "SELECT sample FROM status WHERE state='failed'"
        )$sample
        out$done <- if (length(samples) > 0) {
          ph <- paste(rep("?", length(samples)), collapse = ",")
          DBI::dbGetQuery(
            con,
            sprintf(
              "SELECT COUNT(*) AS n FROM status WHERE state='done' AND sample IN (%s)",
              ph
            ),
            params = as.list(samples)
          )$n
        } else {
          DBI::dbGetQuery(
            con,
            "SELECT COUNT(*) AS n FROM status WHERE state='done'"
          )$n
        }
      }
      out
    },
    error = function(e) NULL
  )
}

# decon_failed_samples(): Return character vector of sample names that failed ----
#' @export
decon_failed_samples <- function(db_path) {
  tryCatch(
    {
      con <- DBI::dbConnect(
        RSQLite::SQLite(),
        db_path,
        flags = RSQLite::SQLITE_RO
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      if (!DBI::dbExistsTable(con, "status")) {
        return(character(0))
      }
      DBI::dbGetQuery(
        con,
        "SELECT sample FROM status WHERE state='failed'"
      )$sample
    },
    error = function(e) character(0)
  )
}

# decon_failure_detail(): Human-readable reason a sample failed ----
# Turns the status table's `reason` code and raw `error_msg` (which can be a
# multi-line R + Python traceback) into a short cause line plus an optional
# detail block, so the UI can show something more useful than a generic
# "failed" message.  Returns NULL when the sample is not on record as failed.
#' @export
decon_failure_detail <- function(db_path, sample) {
  tryCatch(
    {
      con <- DBI::dbConnect(
        RSQLite::SQLite(),
        db_path,
        flags = RSQLite::SQLITE_RO
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      if (!DBI::dbExistsTable(con, "status")) {
        return(NULL)
      }
      row <- DBI::dbGetQuery(
        con,
        "SELECT reason, error_msg FROM status WHERE sample = ? AND state = 'failed'",
        params = list(sample)
      )
      if (nrow(row) == 0) {
        return(NULL)
      }

      reason <- row$reason[1]
      reason <- if (is.na(reason)) "" else reason
      detail <- row$error_msg[1]
      detail <- if (is.na(detail)) "" else trimws(detail)
      # Python tracebacks can run long; cap what the UI has to lay out. The
      # full text is always still available via the downloadable session log.
      if (nchar(detail) > 4000) {
        detail <- paste0(substr(detail, 1, 4000), "\n... (truncated)")
      }

      cause <- switch(
        reason,
        no_output_dir = paste(
          "UniDec produced no output. The raw data file may be empty,",
          "corrupted or in an unsupported format."
        ),
        path_too_long = paste(
          "The output path exceeds the 260-character limit of Windows. A shorter",
          "file name or destination folder is required."
        ),
        conf_missing = paste(
          "The base configuration of this run is no longer available. It can be",
          "uploaded again or cleared under Settings > Deconvolution Input Values."
        ),
        not_processed = paste(
          "The run ended before it reached this sample."
        ),
        error = "UniDec raised an error while processing this sample.",
        if (nzchar(reason)) reason else "Deconvolution failed for this sample."
      )

      list(
        cause = cause,
        detail = if (nzchar(detail)) detail else NULL
      )
    },
    error = function(e) NULL
  )
}

# process_plot_data_db(): Load spectrum data for a single sample from the DB ----
#' @export
process_plot_data_db <- function(
  db_path,
  sample_name,
  raw = FALSE,
  bin_width = 0.01
) {
  tryCatch(
    {
      con <- DBI::dbConnect(
        RSQLite::SQLite(),
        db_path,
        flags = RSQLite::SQLITE_RO
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      if (raw) {
        if (!DBI::dbExistsTable(con, "rawdata")) {
          return(NULL)
        }
        mass <- DBI::dbGetQuery(
          con,
          "SELECT mass, intensity FROM rawdata WHERE sample = ?",
          params = list(sample_name)
        )
        if (nrow(mass) == 0) {
          return(NULL)
        }
        mass <- as.data.table(mass)
        mass[, bin := floor(mass / bin_width) * bin_width + bin_width / 2]
        mass <- mass[, .(intensity = sum(intensity)), by = bin]
        data.table::setnames(mass, "bin", "mass")
        mass$intensity <- (mass$intensity - min(mass$intensity)) /
          (max(mass$intensity) - min(mass$intensity)) *
          100
        return(list(mass = as.data.frame(mass), highlight_peaks = NULL))
      } else {
        if (!DBI::dbExistsTable(con, "mass_data")) {
          return(NULL)
        }
        mass <- DBI::dbGetQuery(
          con,
          "SELECT mass, intensity FROM mass_data WHERE sample = ? AND intensity != 0",
          params = list(sample_name)
        )
        if (nrow(mass) < 3) {
          return(NULL)
        }

        peaks <- if (DBI::dbExistsTable(con, "peaks")) {
          DBI::dbGetQuery(
            con,
            "SELECT mass, intensity FROM peaks WHERE sample = ?",
            params = list(sample_name)
          )
        } else {
          data.frame(mass = numeric(0), intensity = numeric(0))
        }

        spectrum <- scale_spectrum(mass, peaks)
        if (!is.null(spectrum) && DBI::dbExistsTable(con, "error")) {
          spectrum$uniscore <- DBI::dbGetQuery(
            con,
            "SELECT Value FROM error WHERE sample = ? AND Key = 'uniscore'",
            params = list(sample_name)
          )$Value[1]
        }
        return(spectrum)
      }
    },
    error = function(e) {
      message("process_plot_data_db error for ", sample_name, ": ", e$message)
      NULL
    }
  )
}

# read_decon_peak_counts(): Number of detected peaks per sample ----
# One row per sample in `samples`, in that order; a sample without any row in
# the peaks table (UniDec found nothing above the threshold) counts 0. With the
# UniScore of the sample, NA where the database has none.
#' @export
read_decon_peak_counts <- function(db_path, samples) {
  samples <- as.character(samples)
  scores <- data.frame(sample = character(0), Value = numeric(0))
  counts <- tryCatch(
    {
      con <- DBI::dbConnect(
        RSQLite::SQLite(),
        db_path,
        flags = RSQLite::SQLITE_RO
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      if (length(samples) == 0 || !DBI::dbExistsTable(con, "peaks")) {
        data.frame(sample = character(0), n = integer(0))
      } else {
        ph <- paste(rep("?", length(samples)), collapse = ",")
        if (DBI::dbExistsTable(con, "error")) {
          scores <- DBI::dbGetQuery(
            con,
            sprintf(
              "SELECT sample, Value FROM error WHERE Key = 'uniscore' AND sample IN (%s)",
              ph
            ),
            params = as.list(samples)
          )
        }
        DBI::dbGetQuery(
          con,
          sprintf(
            "SELECT sample, COUNT(*) AS n FROM peaks WHERE sample IN (%s) GROUP BY sample",
            ph
          ),
          params = as.list(samples)
        )
      }
    },
    error = function(e) data.frame(sample = character(0), n = integer(0))
  )

  n_peaks <- counts$n[match(samples, counts$sample)]
  data.frame(
    sample = samples,
    n_peaks = as.integer(ifelse(is.na(n_peaks), 0L, n_peaks)),
    uniscore = as.numeric(scores$Value[match(samples, scores$sample)]),
    stringsAsFactors = FALSE
  )
}

# Labels of the UniDec fit statistics, in the order UniDec writes them
decon_metric_labels <- c(
  "Fitting Error",
  "Computation Time [s]",
  "Iteration Count",
  "UniScore (Quality)",
  "Sigma [m/z]",
  "Charge Sigma [z]",
  "Beta (Suppression)",
  "Point Sigma"
)

# Metrics are shown with two decimals throughout, whatever their magnitude,
# so the values of one table (and of samples against each other) line up
#' @export
format_metric <- function(v) sprintf("%.2f", v)

# read_decon_metrics(): UniDec fit statistics of one sample ----
# From the run database's error table, falling back to the sample's
# <base>_error.txt in its UniDec output folder (older runs). Returns
# data.frame(Parameter, Value), with no rows when neither has the sample.
#' @export
read_decon_metrics <- function(db_path, sample, result_dir = NULL) {
  rows <- if (!is.null(db_path) && file.exists(db_path)) {
    tryCatch(
      {
        con <- DBI::dbConnect(
          RSQLite::SQLite(),
          db_path,
          flags = RSQLite::SQLITE_RO
        )
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        if (DBI::dbExistsTable(con, "error")) {
          DBI::dbGetQuery(
            con,
            "SELECT Key, Value FROM error WHERE sample = ?",
            params = list(sample)
          )
        } else {
          data.frame()
        }
      },
      error = function(e) data.frame()
    )
  } else {
    data.frame()
  }

  if (nrow(rows) == 0 && !is.null(result_dir) && dir.exists(result_dir)) {
    error_file <- file.path(
      result_dir,
      paste0(gsub("_unidecfiles", "", basename(result_dir)), "_error.txt")
    )
    if (file.exists(error_file)) {
      raw_lines <- readLines(error_file)
      rows <- data.frame(
        Key = sub(" =.*", "", raw_lines),
        Value = suppressWarnings(
          as.numeric(sub(".*= ([^ ]+).*", "\\1", raw_lines))
        )
      )
    }
  }

  if (nrow(rows) == 0) {
    return(data.frame(Parameter = character(0), Value = numeric(0)))
  }

  rows <- utils::head(rows, length(decon_metric_labels))
  data.frame(
    Parameter = decon_metric_labels[seq_len(nrow(rows))],
    Value = round(rows$Value, 6),
    stringsAsFactors = FALSE
  )
}

# scale_spectrum(): A deconvoluted spectrum on 0 to 100 % with its peaks ----
# mass and peaks as UniDec wrote them (mass, intensity); NULL without a signal.
#' @export
scale_spectrum <- function(mass, peaks) {
  mass <- mass[mass$intensity != 0, ]
  if (nrow(mass) < 3) {
    return(NULL)
  }
  mass <- mass[-c(1, nrow(mass)), ]
  mass$intensity <- (mass$intensity - min(mass$intensity)) /
    (max(mass$intensity) - min(mass$intensity)) *
    100
  list(mass = mass, highlight_peaks = mass[mass$mass %in% peaks$mass, ])
}

# summarise_decon_metrics(): Mean and SD of the fit statistics of samples ----
# For "Show All": one row per statistic over `samples`, from the run
# database's error table. Value is "mean ± SD" as text.
#' @export
summarise_decon_metrics <- function(db_path, samples) {
  if (length(samples) == 0 || is.null(db_path) || !file.exists(db_path)) {
    return(mean_decon_metrics(data.frame()))
  }

  rows <- tryCatch(
    {
      con <- DBI::dbConnect(
        RSQLite::SQLite(),
        db_path,
        flags = RSQLite::SQLITE_RO
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      if (!DBI::dbExistsTable(con, "error")) {
        data.frame()
      } else {
        ph <- paste(rep("?", length(samples)), collapse = ",")
        DBI::dbGetQuery(
          con,
          sprintf(
            "SELECT sample, Value FROM error WHERE sample IN (%s) ORDER BY rowid",
            ph
          ),
          params = as.list(as.character(samples))
        )
      }
    },
    error = function(e) data.frame()
  )
  mean_decon_metrics(rows)
}

# The same from the statistics themselves: `rows` has the sample and the Value
# of each, in UniDec's order
#' @export
mean_decon_metrics <- function(rows) {
  empty <- data.frame(Parameter = character(0), Value = character(0))
  if (nrow(rows) == 0) {
    return(empty)
  }

  # A statistic is identified by its position within the sample's rows, as
  # in read_decon_metrics()
  rows$idx <- stats::ave(seq_len(nrow(rows)), rows$sample, FUN = seq_along)
  # A statistic UniDec could not determine for a sample is left out of the mean
  rows <- rows[
    rows$idx <= length(decon_metric_labels) & is.finite(rows$Value),
  ]
  if (nrow(rows) == 0) {
    return(empty)
  }
  idx <- sort(unique(rows$idx))
  mean_v <- vapply(idx, function(i) mean(rows$Value[rows$idx == i]), 0)
  sd_v <- vapply(
    idx,
    function(i) {
      v <- rows$Value[rows$idx == i]
      if (length(v) > 1) stats::sd(v) else NA_real_
    },
    0
  )

  data.frame(
    Parameter = decon_metric_labels[idx],
    Value = paste0(
      format_metric(mean_v),
      # One value has no spread
      ifelse(is.na(sd_v), "", paste(" ±", format_metric(sd_v)))
    ),
    stringsAsFactors = FALSE
  )
}

# decon_param_rows(): The run's deconvolution settings, for a table ----
# `params` is the one-row data.frame of the start form's values the run was
# launched with (config$params in deconvolution_main.R), so it holds for
# every spectrum of the run. Labelled and grouped as the start form shows
# them. `advanced` says which of the advanced settings follow: those "changed"
# from UniDec's defaults, "all" or "none". Returns data.frame(Parameter, Value).
#' @export
decon_param_rows <- function(params, advanced = "changed") {
  if (is.null(params) || !is.data.frame(params) || nrow(params) == 0) {
    return(data.frame(Parameter = character(0), Value = character(0)))
  }

  num <- function(key) {
    v <- suppressWarnings(as.numeric(params[[key]][1]))
    if (length(v) == 0) NA_real_ else v
  }
  fmt <- function(v) {
    if (is.na(v)) "–" else format(v, scientific = FALSE, trim = TRUE)
  }
  range <- function(lo, hi) paste(fmt(num(lo)), "–", fmt(num(hi)))

  t_start <- num("time_start")
  t_end <- num("time_end")
  time <- if (is.na(t_start) && is.na(t_end)) {
    "Whole run"
  } else if (is.na(t_end)) {
    paste("from", fmt(t_start))
  } else if (is.na(t_start)) {
    paste("up to", fmt(t_end))
  } else {
    paste(fmt(t_start), "–", fmt(t_end))
  }

  peaknorm <- c(
    "0" = "No normalization",
    "1" = "Max Normalization",
    "2" = "Normalization to Sum"
  )[as.character(num("peaknorm"))]

  rows <- data.frame(
    Parameter = c(
      "Charge State [z]",
      "Deconvolution Range [m/z]",
      "Mass Range [Da]",
      "Retention Time [min]",
      "Detection Window [Da]",
      "Peak Threshold",
      "Peak Normalization",
      "Sample Rate [Da]"
    ),
    Value = c(
      range("startz", "endz"),
      range("minmz", "maxmz"),
      range("masslb", "massub"),
      time,
      fmt(num("peakwindow")),
      fmt(num("peakthresh")),
      if (is.na(peaknorm)) fmt(num("peaknorm")) else unname(peaknorm),
      fmt(num("massbins"))
    ),
    stringsAsFactors = FALSE
  )

  # The rest of UniDec's parameters came from a base configuration, if the run
  # had one; name it so the table says where the values not listed above are
  # from (user_settings.R).
  conf <- as.character((params[["conf_name"]] %||% params[["conf_file"]])[1])
  if (length(conf) == 1L && !is.na(conf) && nzchar(conf)) {
    rows <- rbind(
      rows,
      data.frame(
        Parameter = "Base Configuration",
        Value = basename(conf),
        stringsAsFactors = FALSE
      )
    )
  }
  # The advanced settings. A run from before they were recorded has none to
  # list: its base configuration may have set any of them.
  extra <- if (
    advanced == "none" || (nrow(rows) > 8L && is.null(params[["unidec"]]))
  ) {
    character(0)
  } else {
    set <- conf_values(
      strsplit(params[["unidec"]] %||% "", "\n", fixed = TRUE)[[1]]
    )
    if (advanced == "all") {
      unidec_labels(unidec_values(set), all = TRUE)
    } else {
      unidec_labels(set)
    }
  }
  if (length(extra)) {
    rows <- rbind(
      rows,
      data.frame(
        Parameter = names(extra),
        Value = unname(extra),
        stringsAsFactors = FALSE
      )
    )
  }
  rows
}

# generate_decon_rslt(): Finalise the SQLite DB after every sample ----
# Per-sample tables are already written by process_single_dir().
# This function appends session/output_log and marks the run as completed.
#' @export
generate_decon_rslt <- function(
  log = NULL,
  output = NULL,
  db_path
) {
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path, busy_timeout = 30000)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbWriteTable(
    con,
    "session",
    data.frame(line_num = seq_along(log), line = log, stringsAsFactors = FALSE),
    overwrite = TRUE
  )
  DBI::dbWriteTable(
    con,
    "output_log",
    data.frame(
      line_num = seq_along(output),
      line = output,
      stringsAsFactors = FALSE
    ),
    overwrite = TRUE
  )

  # Indexes for fast per-sample queries on large tables (idempotent)
  for (tbl in c(
    "rawdata",
    "input_dat",
    "peaks",
    "mass_data",
    "error",
    "config"
  )) {
    if (DBI::dbExistsTable(con, tbl)) {
      DBI::dbExecute(
        con,
        sprintf(
          "CREATE INDEX IF NOT EXISTS idx_%s_sample ON %s(sample)",
          tbl,
          tbl
        )
      )
    }
  }

  # The start-up sentinel (decon_engine_ready()) has served its purpose
  DBI::dbExecute(con, "DROP TABLE IF EXISTS engine_ready")

  # Completion marker — Shiny observer polls for this table
  DBI::dbWriteTable(
    con,
    "completed",
    data.frame(
      finished_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    ),
    overwrite = TRUE
  )

  invisible(db_path)
}

# Checkpoint WAL into the main DB and remove sidecar files.
# Call after kill_tree() (with a preceding Sys.sleep for handle release).
# WAL is only deleted when already empty; SHM is always safe to remove.
#' @export
cleanup_wal <- function(db_path) {
  if (!file.exists(db_path)) {
    return(invisible(NULL))
  }
  tryCatch(
    {
      con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
      # Closed here rather than on.exit(): the sidecars below can only be
      # removed once it is, and a locked database must not leave it open
      tryCatch(
        {
          DBI::dbExecute(con, "PRAGMA busy_timeout=8000")
          DBI::dbExecute(con, "PRAGMA wal_checkpoint(TRUNCATE)")
          DBI::dbExecute(con, "PRAGMA journal_mode=DELETE")
        },
        finally = DBI::dbDisconnect(con)
      )
    },
    error = function(e) NULL
  )
  wal <- paste0(db_path, "-wal")
  shm <- paste0(db_path, "-shm")
  if (file.exists(wal) && file.size(wal) == 0) {
    tryCatch(file.remove(wal), error = function(e) NULL)
  }
  if (file.exists(shm)) {
    tryCatch(file.remove(shm), error = function(e) NULL)
  }
  invisible(NULL)
}
