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
  parallel[
    clusterApplyLB,
    clusterCall,
    clusterExport,
    detectCores,
    makePSOCKcluster,
    stopCluster
  ],
  plotly[config, event_register, layout],
  reticulate[py_config, py_last_error, py_run_string],
  RSQLite[SQLite, SQLITE_RO],
  scales[percent_format],
  utils[read.delim, read.table],
)

box::use(
  app / logic / conversion_constants[run_limits],
  app / logic / ms_formats[ms_sample_base],
  app / logic / palette[empty_well_color, ramp_colorscale, status_colors],
  app / logic / unidec_params[conf_values, unidec_labels, unidec_values],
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

# process_single_dir(): Processing a single waters dir ----
# Deconvolutes one sample and writes its rows plus a status record into the
# shared DB.  Never signals: every outcome is recorded as "done" or "failed".
#
# max_attempts: UniDec runs as an external .exe and occasionally dies with an
# access violation when many copies run at once.  Those crashes are transient --
# the same sample succeeds on a second run -- so one retry is worth far more
# than a spurious failed sample in the results.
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
  max_attempts = 2L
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

  # config_import() opens the path unconditionally, so a file that is gone
  # (a re-run from an older config.rds, say) would surface as a raw Python
  # traceback, twice, for every remaining sample. Say what is missing instead,
  # rather than quietly deconvolving without it.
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

  # When discarding raw output, route UniDec intermediates to a per-sample
  # temp dir so the target directory stays clean throughout the run.
  # The temp dir is deleted after the DB write regardless of success/failure.
  #
  # raw_stub names the scratch files UniDec writes.  When output is kept it
  # must be sample_basename, because deconvolution_main.R's result picker
  # matches result folders back to samples by that name.  When output is
  # discarded it is a short synthetic id instead: UniDec derives every
  # intermediate filename from it, nested three levels deep under a temp dir
  # (<tmp>/<stub>/<stub>_rawdata_unidecfiles/<stub>_rawdata_conf.dat, etc.),
  # and a long sample name easily pushes that past Windows' legacy 260-
  # character MAX_PATH. UniDec enforces that limit itself and, having no
  # output to report on, fails silently -- no R or Python exception, just a
  # generic "no output produced" a few lines down. A short id sidesteps the
  # limit regardless of how the operator names their samples.
  if (!isTRUE(keep_raw_output)) {
    raw_stub <- paste0("s", Sys.getpid())
    work_dir <- file.path(tempdir(), raw_stub)
    dir.create(work_dir, showWarnings = FALSE, recursive = TRUE)
    on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)
  } else {
    raw_stub <- sample_basename
    work_dir <- result_dir
  }

  raw_name <- paste0(raw_stub, "_rawdata")
  result <- file.path(work_dir, paste0(raw_name, "_unidecfiles"))

  # Function to properly format parameters for Python
  # A blank numeric input arrives as NA (or NULL); Python must see "" for it,
  # not the bare token NA.
  format_param <- function(x) {
    if (length(x) == 0 || is.na(x) || (is.character(x) && x == "")) {
      return("''")
    } else {
      return(as.character(x))
    }
  }

  # Create parameters string for Python
  params_string <- sprintf(
    paste0(
      '"startz": %s, "endz": %s, "minmz": %s, "maxmz": %s, "masslb": %s',
      ', "massub": %s, "massbins": %s, "peakthresh": %s, "peakwindow": ',
      '%s, "peaknorm": %s, "time_start": %s, "time_end": %s'
    ),
    format_param(startz),
    format_param(endz),
    format_param(minmz),
    format_param(maxmz),
    format_param(masslb),
    format_param(massub),
    format_param(massbins),
    format_param(peakthresh),
    format_param(peakwindow),
    format_param(peaknorm),
    format_param(time_start),
    format_param(time_end)
  )

  # attempt(): One full UniDec run plus DB write for this sample ----
  # Returns list(ok, reason, detail); it writes the "done" status itself but
  # leaves failure reporting to the caller so a retry is not recorded as a
  # failure.
  # Seconds the last attempt spent in Python (reading the file and UniDec)
  # and writing the database, for the timing line in the log
  timing <- new.env(parent = emptyenv())
  attempt <- function() {
    timing$engine <- NA_real_
    timing$db <- NA_real_
    tryCatch(
      {
        t_engine <- proc.time()[["elapsed"]]
        # Run unidec with python
        reticulate::py_run_string(sprintf(
          '
import os
import numpy as np
import unidec
from unidec import tools as ud

# Parameters passed from R
params = {%s}
input_file = r"%s"
result_dir = r"%s"
out_stub = r"%s"
keep_raw = %s
conf_file = r"%s"

# Vendor-agnostic read. get_importer() resolves a .raw *directory* to the Waters
# reader and a .raw *file* to the Thermo reader -- the extension is identical,
# so the file/folder distinction is what separates the two vendors -- and takes
# .mzML/.mzML.gz/.mzXML to the open-format readers.
#
# Except a plain .mzML: get_importer() opens it with auto-gzip on, and for a
# file over 100 MB that writes an indexed <name>.mzML.gz next to the source --
# into the operator data folder, needing write access there, and leaving a
# second input with the same sample name for the next folder scan. Read once,
# the gzip pass costs more than it saves, so open it without.
if input_file.lower().endswith(".mzml"):
    from unidec.modules.mzMLimporter import mzMLimporter
    importer = mzMLimporter(input_file, nogz=True)
else:
    importer = ud.get_importer(input_file)
if importer is None:
    raise IOError("Unsupported or unreadable input: " + input_file)

# Elution window. A blank bound is open: blank start reads from the first scan,
# blank end to the last, and both blank (the default) is the whole acquisition.
# Open bounds are resolved against the scan times of this file rather than a
# fixed number, because acquisition lengths differ by method and vendor.
#
# This is applied here, at read time, because it is the only place it has any
# effect. engine.config.time_start/time_end are set further down for the record
# they leave in _conf.dat, but the plain UniDec engine never reads them back --
# only ChromEng (which drives UniChrom) does.
ts, te = params["time_start"], params["time_end"]
time_range = None
empty = False
if ts != "" or te != "":
    times = np.asarray(importer.times, dtype=float)
    lo = float(ts) if ts != "" else float(times.min())
    hi = float(te) if te != "" else float(times.max())
    # An inverted range (a start past the last scan, say) selects nothing; it
    # must fail the sample, never fall back to the whole acquisition.
    if hi > lo:
        time_range = (lo, hi)
    else:
        empty = True

data = None if empty else importer.get_data(time_range=time_range)
if data is None or len(data) == 0:
    span = ""
    try:
        span = (" The acquisition covers "
                + str(round(float(importer.times.min()), 3)) + " to "
                + str(round(float(importer.times.max()), 3)) + " min.")
    except Exception:
        pass
    raise IOError("The elution window selected no scans." + span)

# Hand the spectrum to the engine in memory. engine.open_file() would take it
# from a text file instead: written here, parsed back, and written once more
# into _unidecfiles -- about 1.3 s of text I/O per sample, more than a third of
# its single-sample time. What follows is open_file() minus that round trip;
# %%.18e text holds a double exactly, so the engine sees the same numbers.
# Nothing is written outside result_dir.
from unidec.modules import peakstructure, unidecstructure

engine = unidec.UniDec()
engine.pks = peakstructure.Peaks()
engine.data = unidecstructure.DataContainer()
cfg = engine.config
# Base configuration the operator supplied, if any: every UniDec parameter the
# app does not expose comes from here. config_import() reads key/value lines
# and nothing else -- no code, no file paths (the keys naming files are already
# dropped on upload, see sanitize_unidec_conf()). The parameters the app does
# expose are set after it, so they win; what is imported is also what
# export_config() records in _conf.dat.
if conf_file:
    cfg.config_import(conf_file)
cfg.dirname = result_dir
cfg.filename = os.path.join(result_dir, out_stub + "_rawdata.txt")
cfg.udir = os.path.join(result_dir, out_stub + "_rawdata_unidecfiles")
os.makedirs(cfg.udir, exist_ok=True)
cfg.outfname = os.path.join(cfg.udir, out_stub + "_rawdata")
cfg.extension = ".txt"
cfg.default_file_names()
cfg.imflag = 0
cfg.procflag = 0
engine.data.rawdata = np.asarray(data, dtype=np.float64)
engine.data.data2 = engine.data.rawdata
engine.export_config()
# Polarity stays at the engine default, as it did when open_file() got a .txt:
# its auto_polarity() finds no importer for a text file and changes nothing.

# The two text copies open_file() left behind are what "keep raw output"
# promises -- the result viewer reads the one inside _unidecfiles -- so write
# them only then.
if keep_raw:
    np.savetxt(cfg.filename, engine.data.rawdata)
    np.savetxt(cfg.outfname + "_rawdata.txt", engine.data.rawdata)

# Set configuration parameters. A blank field is left alone rather than
# assigned an empty string: that is the UniDec value for unset, so with no
# imported configuration this is what the engine already holds, and with one
# the imported value survives instead of being wiped by an empty form field.
for key, value in params.items():
    if value != "":
        setattr(engine.config, key, value)

# Process and deconvolve the data
engine.process_data()
engine.run_unidec()
engine.pick_peaks()
',
          params_string,
          input_path,
          work_dir,
          raw_stub,
          if (isTRUE(keep_raw_output)) "True" else "False",
          conf_path
        ))
        timing$engine <- proc.time()[["elapsed"]] - t_engine

        # Write per-sample data to DB, or report failure if output is
        # missing/incomplete
        mass_file <- file.path(result, paste0(raw_name, "_mass.txt"))
        peaks_file <- file.path(result, paste0(raw_name, "_peaks.dat"))

        if (
          !dir.exists(result) ||
            !file.exists(mass_file) ||
            !file.exists(peaks_file)
        ) {
          # With output kept (raw_stub = sample_basename), a long sample name
          # can still push this path over Windows' legacy 260-character
          # MAX_PATH -- the scratch case above sidesteps it with a short id,
          # but a kept result still has to live under a sample-named file.
          # Flag that specific, actionable cause when it applies.
          longest <- max(nchar(mass_file), nchar(peaks_file))
          if (longest > 259) {
            return(list(
              ok = FALSE,
              reason = "path_too_long",
              detail = sprintf(
                "Working path is %d characters, over Windows' 260-character limit: %s",
                longest,
                mass_file
              )
            ))
          }
          return(list(
            ok = FALSE,
            reason = "no_output_dir",
            detail = NA_character_
          ))
        }

        conf_df <- read_file_safe(file.path(
          result,
          paste0(raw_name, "_conf.dat")
        ))
        if (nrow(conf_df) > 0) {
          conf_df <- conf_df[, 1:2]
          conf_df <- data.table::as.data.table(t(conf_df))
          data.table::setnames(conf_df, as.character(conf_df[1, ]))
          conf_df <- conf_df[-1, , drop = FALSE]
        }
        peaks_df <- read_file_safe(peaks_file, c("mass", "intensity"))
        error_df <- read_file_safe(file.path(
          result,
          paste0(raw_name, "_error.txt")
        ))
        if (nrow(error_df) > 0) {
          error_df <- data.table::data.table(
            Key = as.character(error_df$V1),
            Value = as.numeric(error_df$V3)
          )
        }
        mass_df <- read_file_safe(mass_file, c("mass", "intensity"))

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
          for (tbl_name in c("peaks", "mass_data", "error", "config")) {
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

          if (!is.null(conf_df) && nrow(conf_df) > 0 && ncol(conf_df) > 0) {
            config_long <- data.frame(
              sample = sample_basename,
              key = names(conf_df),
              value = as.character(unlist(conf_df[1, ])),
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
        py_err <- reticulate::py_last_error()
        err_detail <- if (!is.null(py_err)) {
          paste(c(e$message, as.character(py_err)), collapse = "\n")
        } else {
          e$message
        }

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
      # Drop only this sample's leftovers.  With keep_raw_output = TRUE the
      # work directory is the shared result directory, so a blanket wipe would
      # destroy other samples' output.
      unlink(result, recursive = TRUE)
      unlink(file.path(work_dir, paste0(raw_name, ".txt")))
    }
    t_attempt <- proc.time()[["elapsed"]]
    outcome <- attempt()
    # Where a slow machine loses its time: in UniDec (CPU, power throttling,
    # scanning of the files it writes) or in the database (destination folder)
    message(sprintf(
      "Sample %s %s after %.1f s (read + UniDec %s s, database %s s, attempt %d)",
      sample_basename,
      if (isTRUE(outcome$ok)) "done" else "failed",
      proc.time()[["elapsed"]] - t_attempt,
      if (is.na(timing$engine)) "-" else sprintf("%.1f", timing$engine),
      if (is.na(timing$db)) "-" else sprintf("%.1f", timing$db),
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

# decon_worker_count(): Worker count for a run ----
# Never spawn more workers than there are samples, and allow an override for
# testing/support.
#
# The default is small on purpose. UniDec.exe is bound by memory bandwidth,
# not by cores: every iteration streams its peak-shape table (data points x
# kernel width floats, ~200 MB for a typical intact-protein spectrum) three
# times. Measured on an 8-core/16-thread desktop, 56 MLKL reference samples:
#
#   workers x threads   s/sample
#        1 x 16           1.88    (the Python side of each sample is not hidden)
#        4 x 4            1.16
#       14 x 1            1.34    (each exe 2.3x slower than alone)
#
# Throughput is flat from about four workers up, while each extra worker
# costs start-up time and a few hundred MB of RAM. Half the physical cores,
# at most four, sits on that plateau.
#' @export
decon_worker_count <- function(n_samples, num_cores = NULL) {
  override <- suppressWarnings(as.integer(Sys.getenv("KIWIMS_DECON_WORKERS")))
  if (!is.na(override) && override > 0) {
    num_cores <- override
  } else if (is.null(num_cores)) {
    physical <- parallel::detectCores(logical = FALSE)
    if (is.na(physical)) {
      physical <- parallel::detectCores() %/% 2L
    }
    num_cores <- min(4L, physical %/% 2L)
  }
  if (is.na(num_cores)) {
    num_cores <- 1L
  }
  max(1L, min(as.integer(num_cores), as.integer(n_samples)))
}

# decon_omp_threads(): OpenMP threads for each worker's UniDec.exe ----
# UniDec.exe is an OpenMP program and by default starts one thread per logical
# core. Every worker doing that oversubscribes the machine n_workers-fold, so
# each gets an even share instead.
#' @export
decon_omp_threads <- function(n_workers) {
  logical <- parallel::detectCores()
  if (is.na(logical)) {
    return(1L)
  }
  max(1L, as.integer(logical %/% max(1L, n_workers)))
}

# Keeps Windows out of standby while a deconvolution runs, so a long run is not
# cut off: ES_CONTINUOUS | ES_SYSTEM_REQUIRED for the thread Python runs on,
# held until that process ends - the worker, or the sequential run - and never
# longer, also when the run is cancelled. The display may still turn off, and
# closing the lid still sleeps. A user-level call, no rights needed; best
# effort.
decon_keep_awake_py <- paste(
  "import sys",
  "if sys.platform == 'win32':",
  "    import ctypes",
  "    ctypes.windll.kernel32.SetThreadExecutionState(ctypes.c_uint(0x80000001))",
  sep = "\n"
)

# Run once in every process that deconvolutes (each worker, or the sequential
# run), after Python is up. Defines kiwims_process_setup(paths), which
#
#   1. asks Windows not to power-throttle this process (EcoQoS, "Efficiency
#      mode"). Windows 11 may slow down processes without a window of their
#      own, which every KiwiMS worker is, on battery or a power-saving plan.
#      SetProcessInformation(ProcessPowerThrottling) on the current process,
#      the documented opt-out for compute work; a request Windows can still
#      override (battery saver), and it covers only this process - not the
#      UniDec.exe it starts, which would need a handle to another process.
#   2. returns one line for the log on how the machine runs: mains or
#      battery, battery saver, the Windows power mode and plan, and what kind
#      of drive each of `paths` (a named list of folders) is on - local,
#      network, removable, or synced by OneDrive. Folder kinds only, never
#      the paths, so the line names no user, folder or sample.
#
# Only calls on the process itself and read-only status queries (kernel32,
# powrprof) through ctypes, as the keep-awake call above: no processes
# started, no registry or system settings changed, no other process opened.
# Never raises; a step Windows does not offer is left out of the line.
decon_process_setup_py <- r"(
def kiwims_process_setup(paths=None):
    import os, sys
    if sys.platform != 'win32':
        return 'not Windows'
    import ctypes
    from ctypes import wintypes
    notes = []
    try:
        k32 = ctypes.WinDLL('kernel32', use_last_error=True)
    except Exception:
        return 'kernel32 not available'

    class _Throttle(ctypes.Structure):
        _fields_ = [('Version', wintypes.ULONG),
                    ('ControlMask', wintypes.ULONG),
                    ('StateMask', wintypes.ULONG)]
    try:
        # Version 1, control EXECUTION_SPEED, state 0 = never throttle it
        st = _Throttle(1, 1, 0)
        k32.GetCurrentProcess.restype = wintypes.HANDLE
        k32.SetProcessInformation.argtypes = [
            wintypes.HANDLE, ctypes.c_int, ctypes.c_void_p, wintypes.DWORD]
        k32.SetProcessInformation.restype = wintypes.BOOL
        ok = k32.SetProcessInformation(
            k32.GetCurrentProcess(), 4, ctypes.byref(st), ctypes.sizeof(st))
        notes.append('power throttling opt-out ' + (
            'set' if ok else 'refused (error %d)' % ctypes.get_last_error()))
    except Exception:
        notes.append('power throttling opt-out not available')

    class _Power(ctypes.Structure):
        _fields_ = [('ACLineStatus', ctypes.c_ubyte),
                    ('BatteryFlag', ctypes.c_ubyte),
                    ('BatteryLifePercent', ctypes.c_ubyte),
                    ('SystemStatusFlag', ctypes.c_ubyte),
                    ('BatteryLifeTime', wintypes.DWORD),
                    ('BatteryFullLifeTime', wintypes.DWORD)]
    try:
        ps = _Power()
        if k32.GetSystemPowerStatus(ctypes.byref(ps)):
            notes.append({0: 'on battery', 1: 'on mains power'}.get(
                ps.ACLineStatus, 'power source unknown'))
            notes.append('battery saver ' + (
                'on' if ps.SystemStatusFlag == 1 else 'off'))
    except Exception:
        pass

    try:
        import uuid
        pp = ctypes.WinDLL('powrprof')
        guid = (ctypes.c_ubyte * 16)()
        if pp.PowerGetEffectiveOverlayScheme(ctypes.byref(guid)) == 0:
            mode = str(uuid.UUID(bytes_le=bytes(bytearray(guid))))
            notes.append('power mode ' + {
                '961cc777-2547-4f9d-8174-7d86181b8a7a': 'best power efficiency',
                '00000000-0000-0000-0000-000000000000': 'balanced',
                '3af9b8d9-7c97-431d-ad78-34a8bfea439f': 'better performance',
                'ded574b5-45a0-4f42-8737-46345c09c238': 'best performance',
            }.get(mode, 'other'))
        scheme = ctypes.c_void_p()
        if pp.PowerGetActiveScheme(None, ctypes.byref(scheme)) == 0:
            plan = str(uuid.UUID(bytes_le=ctypes.string_at(scheme, 16)))
            k32.LocalFree(scheme)
            notes.append('power plan ' + {
                '381b4222-f694-41f0-9685-ff5bb260df2e': 'balanced',
                '8c5e7fda-e8bf-4a96-9a85-a6e23a8c635c': 'high performance',
                'a1841308-3541-4fab-bc81-f71556f20b4a': 'power saver',
                'e9a42b02-d5df-448d-aa00-03f14749eb61': 'ultimate performance',
            }.get(plan, 'custom'))
    except Exception:
        pass

    def kind(path):
        try:
            p = os.path.normcase(os.path.abspath(path))
            for var in ('OneDrive', 'OneDriveCommercial', 'OneDriveConsumer'):
                root = os.environ.get(var)
                if root:
                    root = os.path.normcase(os.path.abspath(root)).rstrip('\\')
                    if p == root or p.startswith(root + '\\'):
                        return 'OneDrive-synced folder'
            drive = os.path.splitdrive(p)[0]
            if drive.startswith('\\\\'):
                return 'network share'
            k32.GetDriveTypeW.argtypes = [wintypes.LPCWSTR]
            return {2: 'removable drive', 3: 'local drive', 4: 'network drive',
                    5: 'optical drive', 6: 'RAM disk'}.get(
                        k32.GetDriveTypeW(drive + '\\'), 'unknown drive')
        except Exception:
            return 'unknown'

    for label, path in (paths or {}).items():
        if path:
            notes.append(label + ' on ' + kind(path))
    return '; '.join(notes)
)"

# decon_process_setup(): kiwims_process_setup() in this process, for the log ----
# `paths` a named list of folders (see decon_process_setup_py). Returns its
# line, or why there is none; never signals.
decon_process_setup <- function(paths, setup_py = decon_process_setup_py) {
  tryCatch(
    {
      reticulate::py_run_string(setup_py)
      fn <- reticulate::py_eval("kiwims_process_setup")
      as.character(fn(paths))
    },
    error = function(e) paste("not determined:", conditionMessage(e))
  )
}

# The folders whose drive kind the run's log reports (decon_process_setup())
decon_run_paths <- function(raw_dirs, result_dir, db_path) {
  list(
    `input` = if (length(raw_dirs)) dirname(raw_dirs[[1]]) else "",
    `results` = result_dir %||% "",
    `database` = if (length(db_path)) dirname(db_path) else ""
  )
}

# decon_worker_init(): One-shot bring-up of a parallel worker ----
# Runs INSIDE a worker.  Returns "ok" or an "error: ..." string and never
# signals a condition, so a single bad worker cannot abort the whole run.
#' @export
decon_worker_init <- function(
  python_exe,
  lib_paths,
  omp_threads = NULL,
  setup_py = NULL,
  run_paths = NULL
) {
  tryCatch(
    {
      .libPaths(lib_paths)

      # Inherited by every UniDec.exe this worker starts (see
      # decon_omp_threads()). Set before Python starts, which snapshots the
      # environment that subprocess.run() passes on.
      if (!is.null(omp_threads)) {
        Sys.setenv(OMP_NUM_THREADS = omp_threads)
      }

      # Give every worker its own Windows TEMP before Python is touched.
      # Conda DLL activation hooks call GetTempFileName() during
      # PyInitialize(); on a shared TEMP, simultaneous initialisation across
      # workers can collide (seen as "Error 127").  tempdir() is already unique
      # per R process, so a subdirectory of it is collision-free by design and
      # is cleaned up automatically when the worker exits.
      py_tmp <- file.path(tempdir(), "pytmp")
      dir.create(py_tmp, showWarnings = FALSE, recursive = TRUE)
      Sys.setenv(TMP = py_tmp, TEMP = py_tmp, TMPDIR = py_tmp)

      # Bind reticulate through RETICULATE_PYTHON instead of use_python().
      # use_python(required = TRUE) probes the interpreter in a subprocess and
      # reticulate probes it again on first use; the env var skips that
      # duplicate probe (~4 s per worker).  The binding is verified below.
      Sys.setenv(RETICULATE_PYTHON = python_exe, PYTHONNOUSERSITE = "1")
      Sys.unsetenv("PYTHONHOME")

      suppressMessages({
        library(reticulate)
        library(DBI)
        library(RSQLite)
        library(data.table)
      })

      # Forces PyInitialize() and warms the UniDec import so the first sample
      # this worker handles pays no interpreter or import cost.
      reticulate::py_run_string("import unidec")
      # No standby while the worker lives (see decon_keep_awake_py; written
      # out here, as the worker gets this function without its globals)
      try(
        reticulate::py_run_string(paste(
          "import sys",
          "if sys.platform == 'win32':",
          "    import ctypes",
          "    ctypes.windll.kernel32.SetThreadExecutionState(ctypes.c_uint(0x80000001))",
          sep = "\n"
        )),
        silent = TRUE
      )
      # Power-throttling opt-out and the machine's power and drive state, to
      # the worker log (see decon_process_setup_py; handed over as an
      # argument, as the worker gets this function without its globals)
      if (!is.null(setup_py)) {
        report <- tryCatch(
          {
            reticulate::py_run_string(setup_py)
            fn <- reticulate::py_eval("kiwims_process_setup")
            as.character(fn(run_paths))
          },
          error = function(e) paste("not determined:", conditionMessage(e))
        )
        message("Worker ", Sys.getpid(), " environment: ", report)
      }

      canon <- function(p) {
        tolower(normalizePath(p, winslash = "/", mustWork = FALSE))
      }
      bound <- tryCatch(
        canon(reticulate::py_config()$python),
        error = function(e) ""
      )
      if (nzchar(bound) && !identical(bound, canon(python_exe))) {
        message(
          "Worker bound to Python '",
          bound,
          "' rather than the requested '",
          python_exe,
          "'."
        )
      }

      "ok"
    },
    error = function(e) paste0("error: ", conditionMessage(e))
  )
}

# decon_prepare_python_home(): Serialise the one-off per-user Python set-up ----
# The UniDec import chain writes two caches into the user profile the first time
# it ever runs on a machine: matplotlib's font list (.matplotlib) and
# multiplierz's data directory (.multiplierz).  Neither is written under a lock,
# and multiplierz does the unguarded
#
#     if not os.path.exists(myData): os.mkdir(myData)
#
# at import time.  Starting the whole pool at once therefore loses that race for
# every worker but the first: the losers raise FileExistsError out of
# `import multiplierz`, which unidec/tools.py swallows in a bare `except:` and
# surfaces only as "Could not import data reader: unidectools", leaving those
# workers without multiplierz for the rest of the run.
#
# One import here, before any worker exists, creates both caches single-threaded.
# It runs only while a cache is still missing, so it costs nothing from the
# second run onwards and never delays the concurrent pool bring-up.
#
# The home directory comes from USERPROFILE rather than path.expand("~"): on
# Windows R expands "~" to the user's Documents folder, while both libraries use
# Python's os.path.expanduser(), which returns USERPROFILE.  Testing "~" would
# check a directory that is never the one being written.
#
# python.exe also needs the conda DLL directories on PATH to import compiled
# extensions -- without them the import dies with 0xC06D007E, "the specified
# module could not be found".  The workers need no such thing, because reticulate
# loads Python in-process and manages the DLL search itself.
#' @export
decon_prepare_python_home <- function(python_exe) {
  home <- Sys.getenv("USERPROFILE")
  if (!nzchar(home)) {
    return(invisible(FALSE))
  }
  if (
    dir.exists(file.path(home, ".multiplierz")) &&
      dir.exists(file.path(home, ".matplotlib"))
  ) {
    return(invisible(FALSE))
  }

  message("Creating the one-off Python user caches ...")
  env_root <- dirname(python_exe)
  old_path <- Sys.getenv("PATH")
  on.exit(Sys.setenv(PATH = old_path), add = TRUE)
  Sys.setenv(
    PATH = paste(
      env_root,
      file.path(env_root, "Library", "bin"),
      old_path,
      sep = ";"
    )
  )

  t0 <- proc.time()[["elapsed"]]
  # Only the two cache-writing imports, not the whole UniDec chain: the workers
  # already warm that themselves, and this runs on the critical path.
  status <- tryCatch(
    system2(
      python_exe,
      c("-W", "ignore", "-c", shQuote("import multiplierz, matplotlib.pyplot")),
      stdout = FALSE,
      stderr = FALSE
    ),
    error = function(e) -1L
  )

  if (identical(as.integer(status), 0L)) {
    message(sprintf(
      "Python user caches ready after %.1f s.",
      proc.time()[["elapsed"]] - t0
    ))
    return(invisible(TRUE))
  }

  # Not fatal.  The workers still create the caches themselves; they just race
  # for them, and a worker that loses only forfeits multiplierz.
  message(
    "Could not pre-create the Python user caches (exit ",
    status,
    "); workers will create them on first import."
  )
  invisible(FALSE)
}

# decon_start_cluster(): Build and initialise the worker pool ----
# Returns list(cl = <full cluster>, healthy = <indices ready for work>).
# The caller must stop `cl` (the full pool) even when only a subset is used.
#
# Bring-up is concurrent by default.  It falls back to one-worker-at-a-time
# initialisation if the concurrent pass fails outright, retries individual
# workers that reported an error, and finally reports which workers are usable
# so the run can continue on a reduced pool instead of failing.
#' @export
decon_start_cluster <- function(
  n_workers,
  python_exe,
  lib_paths,
  outfile,
  omp_threads = NULL,
  run_paths = NULL
) {
  make_pool <- function() {
    # --vanilla: workers skip the project .Rprofile (renv activation) and the
    # site profile.  Both are pure overhead here -- .libPaths() is set
    # explicitly during init -- and renv activation alone costs several seconds
    # across a full pool.
    # useXDR = FALSE: no byte-order conversion needed for a local pool.
    parallel::makePSOCKcluster(
      n_workers,
      outfile = outfile,
      rscript_args = "--vanilla",
      useXDR = FALSE
    )
  }

  init_all <- function(cl) {
    tryCatch(
      parallel::clusterCall(
        cl,
        decon_worker_init,
        python_exe,
        lib_paths,
        omp_threads,
        decon_process_setup_py,
        run_paths
      ),
      error = function(e) e
    )
  }

  init_one <- function(cl, i) {
    tryCatch(
      parallel::clusterCall(
        cl[i],
        decon_worker_init,
        python_exe,
        lib_paths,
        omp_threads,
        decon_process_setup_py,
        run_paths
      )[[1]],
      error = function(e) paste0("error: ", conditionMessage(e))
    )
  }

  cl <- make_pool()
  report <- init_all(cl)

  if (inherits(report, "error")) {
    # A worker connection dropped mid-bring-up.  Rebuild the pool and
    # initialise sequentially, which is immune to whatever raced.
    message(
      "Concurrent worker start-up failed (",
      conditionMessage(report),
      "); retrying one worker at a time ..."
    )
    try(parallel::stopCluster(cl), silent = TRUE)
    cl <- make_pool()
    report <- lapply(seq_along(cl), function(i) init_one(cl, i))
  }

  status <- vapply(
    report,
    function(x) {
      if (is.character(x) && length(x) == 1L) x else "error: bad init result"
    },
    character(1)
  )

  # Give any worker that reported an error one serialised second chance.
  for (i in which(status != "ok")) {
    status[i] <- init_one(cl, i)
  }

  healthy <- which(status == "ok")
  if (length(healthy) < length(cl)) {
    for (i in setdiff(seq_along(cl), healthy)) {
      message("Worker ", i, " unavailable: ", status[i])
    }
  }

  list(cl = cl, healthy = healthy, status = status)
}

# decon_mark_unprocessed(): Record samples the run never reached ----
# A worker that dies outright leaves its sample without a status row.  Marking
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

# decon_python_exe(): Resolve and validate the portable interpreter ----
decon_python_exe <- function() {
  python_exe <- Sys.getenv("RETICULATE_PYTHON")
  if (!nzchar(python_exe) || !file.exists(python_exe)) {
    stop(
      "Python interpreter not found. RETICULATE_PYTHON is not set or points to a missing file."
    )
  }
  message("Python found: ", python_exe)
  python_exe
}

# deconvolute(): Deconvolution ----
# Runs every sample through UniDec, writing results into the shared SQLite DB.
#
# num_cores    NULL uses the machine size (see decon_worker_count()).
# min_parallel Sample count from which the worker pool is worth starting.  One
#              sample costs tens of seconds of UniDec time while the pool costs
#              a few seconds to bring up, so two samples already pay for it.
#' @export
deconvolute <- function(
  raw_dirs,
  result_dir,
  db_path,
  keep_raw_output = FALSE,
  num_cores = NULL,
  min_parallel = 2,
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
  python_exe <- decon_python_exe()

  sample_bases <- ms_sample_base(raw_dirs)
  run_paths <- decon_run_paths(raw_dirs, result_dir, db_path)

  # Parameters shared by every sample, identical in both processing modes.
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

  run_sequential <- function(dirs) {
    if (length(dirs) == 0) {
      return(invisible(NULL))
    }
    message("Sequential processing started ...")
    # Same interpreter hygiene the workers apply: reticulate binds through
    # RETICULATE_PYTHON, and a stale PYTHONHOME breaks a conda-style env with
    # "No module named 'encodings'".
    Sys.setenv(RETICULATE_PYTHON = python_exe, PYTHONNOUSERSITE = "1")
    Sys.unsetenv("PYTHONHOME")
    # Start Python ahead of the first sample, as decon_worker_init() does, so
    # the log marks where start-up ends (see decon_engine_ready()). A failure
    # here is left for the first sample to report as before.
    t0 <- proc.time()[["elapsed"]]
    try(reticulate::py_run_string("import unidec"), silent = TRUE)
    try(reticulate::py_run_string(decon_keep_awake_py), silent = TRUE)
    message("Environment: ", decon_process_setup(run_paths))
    message(sprintf(
      "%s: Python started after %.1f s.",
      DECON_ENGINE_READY,
      proc.time()[["elapsed"]] - t0
    ))
    decon_mark_engine_ready(db_path)
    for (dir in dirs) {
      tryCatch(
        do.call(process_single_dir, c(list(waters_dir = dir), params_list)),
        error = function(e) {
          message("Error processing ", dir, ": ", e$message)
        }
      )
    }
    message("Sequential processing finalized.")
  }

  n_workers <- decon_worker_count(length(raw_dirs), num_cores)
  use_parallel <- length(raw_dirs) >= min_parallel && n_workers > 1

  if (!use_parallel) {
    run_sequential(raw_dirs)
    decon_mark_unprocessed(db_path, sample_bases)
    return(invisible(NULL))
  }

  message(
    "Initiating ", n_workers, " cores for parallel processing (",
    decon_omp_threads(n_workers), " UniDec threads each; ",
    parallel::detectCores(logical = FALSE), " physical / ",
    parallel::detectCores(), " logical cores) ..."
  )

  # Create the per-user Python caches before the pool exists, so the workers do
  # not race each other for them.  Deliberately ahead of the bring-up timer
  # below, so a one-off first-run cost is not reported as pool start-up time.
  decon_prepare_python_home(python_exe)

  # The workers' output: in the session's log folder when the app started the
  # run (KIWIMS_DECON_WORKER_LOG), the fixed file of earlier releases otherwise
  outfile <- Sys.getenv(
    "KIWIMS_DECON_WORKER_LOG",
    unset = file.path(Sys.getenv("LOCALAPPDATA"), "KiwiMS", "last_cluster_log.txt")
  )
  outfile <- tryCatch(
    {
      dir.create(dirname(outfile), showWarnings = FALSE, recursive = TRUE)
      writeLines(paste("Deconvolution Cluster Output", Sys.time()), outfile)
      outfile
    },
    error = function(e) {
      message("Could not prepare cluster log: ", e$message)
      ""
    }
  )

  t_start <- proc.time()[["elapsed"]]
  message("Starting worker pool ...")
  pool <- decon_start_cluster(
    n_workers,
    python_exe,
    .libPaths(),
    outfile,
    omp_threads = decon_omp_threads(n_workers),
    run_paths = run_paths
  )
  cl <- pool$cl
  on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)

  if (length(pool$healthy) == 0) {
    message("No worker could be initialised; falling back to sequential run.")
    try(parallel::stopCluster(cl), silent = TRUE)
    run_sequential(raw_dirs)
    decon_mark_unprocessed(db_path, sample_bases)
    return(invisible(NULL))
  }

  cl_use <- cl[pool$healthy]
  message(sprintf(
    "%s: %d of %d worker(s) ready after %.1f s.",
    DECON_ENGINE_READY,
    length(pool$healthy),
    n_workers,
    proc.time()[["elapsed"]] - t_start
  ))
  decon_mark_engine_ready(db_path)

  parallel::clusterExport(
    cl_use,
    c(
      "process_single_dir",
      "write_sample_status",
      "db_with_retry",
      "read_file_safe",
      "ms_sample_base",
      "%||%",
      "params_list"
    ),
    envir = environment()
  )

  # clusterApplyLB hands out one sample at a time, so a slow sample cannot stall
  # a whole pre-assigned chunk the way parLapply's static split does.
  # capture.output suppresses worker stdout; par_results holds the return values
  # (NULL when the worker-side tryCatch caught an error).
  message("Running parallel deconvolution ...")
  par_results <- NULL
  dispatch_error <- NULL
  invisible(capture.output(
    {
      dispatch_error <- tryCatch(
        {
          par_results <- parallel::clusterApplyLB(cl_use, raw_dirs, function(d) {
            tryCatch(
              {
                do.call(
                  process_single_dir,
                  c(list(waters_dir = d), params_list)
                )
                TRUE
              },
              error = function(e) {
                message("Error processing ", d, ": ", e$message)
                NULL
              }
            )
          })
          NULL
        },
        error = function(e) e
      )
    },
    type = "output"
  ))

  if (!is.null(dispatch_error)) {
    # The pool broke down mid-run.  Every sample already marked "done" is
    # kept; everything else -- including samples a worker had already given
    # up on -- is retried sequentially so the run still completes instead of
    # aborting with a half-filled database.
    message(
      "Parallel dispatch failed (",
      conditionMessage(dispatch_error),
      "); completing the remaining samples sequentially ..."
    )
    try(parallel::stopCluster(cl), silent = TRUE)
    done <- decon_samples_with_state(db_path, sample_bases, "done")
    run_sequential(raw_dirs[!sample_bases %in% done])
  } else {
    message("Parallel processing finalized.")
    failed_idx <- vapply(par_results, is.null, logical(1))
    if (any(failed_idx)) {
      warning(
        "Errors occurred for ",
        sum(failed_idx),
        " sample(s): ",
        paste(basename(raw_dirs[failed_idx]), collapse = ", ")
      )
    }

    # A sample can still be marked failed here purely from contention: UniDec
    # runs as an external .exe, and process_single_dir's own in-worker retry
    # can land while every other worker is still saturating the machine, so a
    # second attempt fails for the same reason as the first.  The pool is idle
    # the moment this run finishes, so give those samples one more attempt
    # with the machine to themselves before accepting the result.
    still_failed <- decon_samples_with_state(db_path, sample_bases, "failed")
    if (length(still_failed) > 0) {
      message(
        length(still_failed),
        " sample(s) still failed after the parallel pass; ",
        "retrying sequentially now that the pool is free ..."
      )
      try(parallel::stopCluster(cl), silent = TRUE)
      run_sequential(raw_dirs[sample_bases %in% still_failed])
    }
  }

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
        "zoom2d",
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
          "zoom2d",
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
          "zoom2d",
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

# read_file_safe(): Optimized file reader function ----
read_file_safe <- function(filename, col_names = NULL) {
  if (!file.exists(filename)) {
    return(data.frame())
  }
  df <- data.table::fread(
    filename,
    header = FALSE,
    sep = " ",
    fill = TRUE,
    showProgress = FALSE
  )
  if (!is.null(col_names)) {
    data.table::setnames(df, col_names)
  }
  return(df)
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

# decon_engine_ready(): Has the run finished starting its Python engine? ----
# deconvolute() creates the 'engine_ready' table (decon_mark_engine_ready())
# once UniDec is imported, by the worker pool or, for a sequential run,
# in-process. Until then "Initializing" is pure start-up, which is slow only on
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
# the sentinel decides.
#' @export
decon_exit_failed <- function(exit_status, complete) {
  known <- length(exit_status) == 1L && !is.na(exit_status)
  (known && exit_status != 0) || !isTRUE(complete)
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
          "The sample was not processed because the worker pool terminated",
          "prematurely."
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

# generate_decon_rslt(): Finalise the SQLite DB after all workers complete ----
# Per-sample tables are already written by workers in process_single_dir().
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
