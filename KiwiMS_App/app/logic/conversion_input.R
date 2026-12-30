# app/logic/conversion_input.R

# Reading what a conversion starts from: result databases and uploaded files

# Validate mandatory tables in a deconvolution result DB.
# Returns NULL if valid, or a character error message.
#' @export
validate_decon_db <- function(db_path) {
  if (!file.exists(db_path)) {
    return("File not found.")
  }

  tryCatch(
    {
      con <- DBI::dbConnect(
        RSQLite::SQLite(),
        db_path,
        flags = RSQLite::SQLITE_RO
      )
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      if (!DBI::dbExistsTable(con, "metadata")) {
        return("Invalid result file: metadata table missing.")
      }
      if (DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM metadata")$n == 0L) {
        return("Invalid result file: no samples in metadata.")
      }

      if (!DBI::dbExistsTable(con, "status")) {
        return("Invalid result file: status table missing.")
      }
      n_done <- DBI::dbGetQuery(
        con,
        "SELECT COUNT(*) AS n FROM status WHERE state = 'done'"
      )$n
      if (n_done == 0L) {
        return(
          "Result file contains no completed samples (no entries with state = 'done')."
        )
      }

      for (tbl in c("mass_data", "error", "config")) {
        if (!DBI::dbExistsTable(con, tbl)) {
          return(sprintf(
            "Invalid result file: required table '%s' is missing.",
            tbl
          ))
        }
        if (
          DBI::dbGetQuery(
            con,
            sprintf("SELECT COUNT(*) AS n FROM \"%s\"", tbl)
          )$n ==
            0L
        ) {
          return(sprintf("Invalid result file: table '%s' is empty.", tbl))
        }
      }

      if (!DBI::dbExistsTable(con, "peaks")) {
        return("Invalid result file: required table 'peaks' is missing.")
      }

      NULL
    },
    error = function(e) {
      paste("Could not read result file:", conditionMessage(e))
    }
  )
}

# Helper: query done sample names from a status table
.done_samples <- function(con) {
  DBI::dbGetQuery(con, "SELECT sample FROM status WHERE state = 'done'")[[
    "sample"
  ]]
}

# Read only metadata (sample names, session, output) from a result SQLite DB.
# Only samples with state = 'done' in the status table are returned.
# session and output_log are written only on completed runs; older or interrupted
# DBs may not have them.
#' @export
read_decon_metadata <- function(db_path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  read_if_exists <- function(tbl, query) {
    if (DBI::dbExistsTable(con, tbl)) {
      DBI::dbGetQuery(con, query)[[1L]]
    } else {
      NULL
    }
  }

  list(
    samples = .done_samples(con),
    session = read_if_exists(
      "session",
      "SELECT line FROM session ORDER BY line_num"
    ),
    output = read_if_exists(
      "output_log",
      "SELECT line FROM output_log ORDER BY line_num"
    )
  )
}

# Read max peak mass per sample from the peaks table (lightweight, for heatmap)
#' @export
read_decon_peaks_max <- function(db_path, samples = NULL) {
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  where <- if (!is.null(samples) && length(samples) > 0) {
    quoted <- paste(
      sapply(samples, function(s) DBI::dbQuoteLiteral(con, s)),
      collapse = ", "
    )
    sprintf("WHERE sample IN (%s)", quoted)
  } else {
    ""
  }
  DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT sample, MAX(mass) AS max_mass FROM peaks %s GROUP BY sample",
      where
    )
  )
}

# Read full result from a result SQLite DB, reconstructing the nested list structure.
# Only samples with state = 'done' in the status table are included unless an
# explicit samples vector is supplied (which is then intersected with done samples).
#' @export
read_decon_result <- function(db_path, samples = NULL) {
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  done <- .done_samples(con)
  all_samples <- if (!is.null(samples)) intersect(done, samples) else done

  q <- function(tbl, s) {
    if (!DBI::dbExistsTable(con, tbl)) {
      return(data.frame())
    }
    DBI::dbGetQuery(
      con,
      sprintf("SELECT * FROM %s WHERE sample = ?", tbl),
      params = list(s)
    )
  }

  deconvolution <- lapply(
    stats::setNames(all_samples, all_samples),
    function(s) {
      config_long <- q("config", s)
      config_wide <- if (nrow(config_long) > 0) {
        tidyr::pivot_wider(
          config_long[, c("key", "value")],
          names_from = "key",
          values_from = "value"
        )
      } else {
        data.frame()
      }

      raw <- q("rawdata", s)
      raw$sample <- NULL
      inp <- q("input_dat", s)
      inp$sample <- NULL
      peaks <- q("peaks", s)
      peaks$sample <- NULL
      mass <- q("mass_data", s)
      mass$sample <- NULL
      err <- q("error", s)
      err$sample <- NULL

      list(
        config = config_wide,
        peaks = peaks,
        error = err,
        rawdata = raw,
        mass = mass,
        input = inp
      )
    }
  )

  read_if_exists <- function(tbl, query) {
    if (DBI::dbExistsTable(con, tbl)) {
      DBI::dbGetQuery(con, query)[[1L]]
    } else {
      NULL
    }
  }

  list(
    deconvolution = deconvolution,
    session = read_if_exists(
      "session",
      "SELECT line FROM session ORDER BY line_num"
    ),
    output = read_if_exists(
      "output_log",
      "SELECT line FROM output_log ORDER BY line_num"
    )
  )
}

# read_xlsx_plain(): the first sheet of an .xlsx as a header-less table ----
# Columns V1, V2, ... as read.csv(header = FALSE) names them, so every table
# reader here hands on the same shape. Empty rows and columns are kept, so a
# table keeps its layout, and `skip` rows are dropped from the top.
#' @export
read_xlsx_plain <- function(path, skip = 0) {
  df <- openxlsx::read.xlsx(
    path,
    colNames = FALSE,
    startRow = skip + 1,
    skipEmptyRows = FALSE,
    skipEmptyCols = FALSE
  )
  names(df) <- paste0("V", seq_along(df))
  df
}

# Helper function to read uploaded files
#' @export
read_uploaded_file <- function(file_path, ext) {
  # Files saved without a trailing newline (common for hand-edited tables)
  # read fine, but read.table() warns about the incomplete final line. The
  # message is translated, so match the (untranslated) function name
  muffle_final_line <- function(expr) {
    withCallingHandlers(expr, warning = function(w) {
      if (grepl("readTableHeader", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    })
  }

  # Whether a comma in a mass can be a decimal comma, as Excel writes it with
  # e.g. German regional settings
  decimal_comma <- "no"

  if (ext %in% c("csv")) {
    # Where the comma is the decimal separator, a CSV is separated by
    # semicolons: "A;23,5" read at the comma is protein "A;23" of mass 5.
    # A semicolon within a quoted name does not count.
    first_line <- readLines(file_path, n = 1, warn = FALSE)
    first_line <- gsub('"[^"]*"', "", first_line, useBytes = TRUE)
    semicolon <- any(grepl(";", first_line, fixed = TRUE, useBytes = TRUE))
    if (semicolon) {
      decimal_comma <- "yes"
    }
    df <- muffle_final_line(utils::read.csv(
      file_path,
      stringsAsFactors = FALSE,
      sep = if (semicolon) ";" else ",",
      header = FALSE
    ))
  } else if (ext == "tsv") {
    df <- muffle_final_line(utils::read.delim(
      file_path,
      # As text, so "23123,5" stays as typed
      colClasses = "character",
      na.strings = c("", "NA"),
      header = FALSE
    ))
    decimal_comma <- "unsure"
  } else if (ext == "txt") {
    decimal_comma <- "unsure"
    df <- muffle_final_line(utils::read.delim(
      file_path,
      stringsAsFactors = FALSE,
      header = FALSE
    ))
  } else if (ext == "xlsx") {
    df <- read_xlsx_plain(file_path)
  } else if (ext == "xls") {
    stop("Excel 97-2003 (.xls) files are not supported. Save the file as .xlsx or .csv.")
  } else {
    stop("Unsupported file format")
  }

  # Decimal commas of the masses to points. In a tab-separated file "23,123"
  # may as well be 23 thousand; it stays as it is and is refused later.
  if (decimal_comma != "no") {
    for (i in seq_along(df)[-1]) {
      if (is.character(df[[i]])) {
        unsure <- decimal_comma == "unsure" &
          grepl("^\\s*[-+]?[0-9]{1,3},[0-9]{3}(\\s*[A-Za-z]+)?\\s*$", df[[i]])
        df[[i]][!unsure] <- sub(
          "^(\\s*[-+]?[0-9]+),([0-9]+(\\s*[A-Za-z]+)?\\s*)$",
          "\\1.\\2",
          df[[i]][!unsure]
        )
      }
    }
  }

  # Ensure column names are trimmed of whitespace
  colnames(df) <- trimws(colnames(df))

  return(df)
}
