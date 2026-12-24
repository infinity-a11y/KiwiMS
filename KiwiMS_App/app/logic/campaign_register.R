# app/logic/campaign_register.R
#
# Turning a finished KiwiMS run into campaign rows.
#
# The conversion module ends with `result_list`, a deep nested structure of
# fits, spectra, bootstrap samples and plot data -- tens of megabytes for a
# full plate, and shaped for the result interface rather than for comparison.
# A campaign does not want that. It wants the handful of numbers that can be
# ranked against the next plate's, plus enough provenance to prove where they
# came from.
#
# So registration is two steps, deliberately separated:
#
#   summarise_run()      result_list -> plain data frames. No database, no
#                        side effects, no Shiny. This is where every unit
#                        conversion and every field mapping happens, which is
#                        what makes it testable without a campaign file.
#   register_experiment() those data frames -> one transaction.
#
# Units. Each experiment declares its own (one plate in nM and minutes, the
# next in uM and seconds) and the fits come back in whatever was declared.
# Ranking compounds across plates means one scale, so everything is stored in
# SI: concentrations in M, times in s, kinact in 1/s, KI in M and kinact/KI in
# 1/(M*s). The declared units are kept on the experiment row so a view can
# show the operator the numbers the way they measured them.

box::use(
  DBI[dbExecute, dbGetQuery, dbListFields, dbWriteTable],
  rlang[`%||%`],
)

box::use(
  app /
    logic /
    campaign_db[
      file_sha256,
      log_campaign_event,
      touch_campaign,
      utc_now,
      with_campaign_tx,
    ],
  app / logic / conversion_functions[get_conversion_factor, get_time_factor],
)

# si_factors(): how to get from the declared units to M and seconds ----
# Returns both factors plus NULL-safe fallbacks: an experiment whose units are
# missing or unrecognised is stored unscaled with its unit recorded as NA,
# which is honest. Silently assuming molar would put a nanomolar KI on the same
# axis as a molar one and rank the compounds backwards.
#
# The lookup is deliberately not `units[["Concentration"]]`: on a named vector
# `[[` raises "subscript out of bounds" for a name that is not there rather
# than returning NULL, so `%||%` never sees it and a run whose hits carried no
# concentration column took registration down with it.
#' @export
si_factors <- function(units) {
  from <- function(key) {
    if (is.null(units) || !length(units) || !key %in% names(units)) {
      return(NA_character_)
    }
    val <- unname(units[[key]])
    if (length(val) != 1L || is.na(val) || !nzchar(val)) NA_character_ else val
  }
  conc_unit <- from("Concentration")
  time_unit <- from("Time")

  conc <- tryCatch(
    get_conversion_factor(conc_unit, "M"),
    error = function(e) NA_real_
  )
  time <- tryCatch(
    get_time_factor(time_unit, "s"),
    error = function(e) NA_real_
  )

  list(
    conc_unit = conc_unit,
    time_unit = time_unit,
    conc = conc,
    time = time
  )
}

scale_conc <- function(x, f) if (is.na(f$conc)) NA_real_ else x * f$conc
scale_time <- function(x, f) if (is.na(f$time)) NA_real_ else x * f$time
# A rate is per unit time, so it scales the other way.
scale_rate <- function(x, f) if (is.na(f$time)) NA_real_ else x / f$time
# kinact/KI is per concentration per time.
scale_ratio <- function(x, f) {
  if (is.na(f$conc) || is.na(f$time)) NA_real_ else x / (f$conc * f$time)
}

# pick(): a matrix cell that may not exist, as a scalar ----
# `Params` is NA-filled when the fit did not saturate, and absent entirely for
# a complex that never fitted, so every read of it has to tolerate both.
pick <- function(m, row, col) {
  if (is.null(m) || !is.matrix(m) || !row %in% rownames(m) ||
        !col %in% colnames(m)) {
    return(NA_real_)
  }
  val <- m[row, col]
  if (length(val) != 1L || !is.finite(val)) NA_real_ else as.numeric(val)
}

named <- function(x, key) {
  if (is.null(x) || !key %in% names(x)) {
    return(NA_real_)
  }
  val <- x[[key]]
  if (length(val) != 1L || !is.finite(val)) NA_real_ else as.numeric(val)
}

# warnings_text(): the fit's warnings as one storable string ----
# Stored as text rather than JSON: nothing reads them back programmatically,
# and a column an operator can read in any SQLite browser is worth more than
# one that needs parsing.
warnings_text <- function(warnings) {
  if (is.null(warnings) || !length(warnings)) {
    return(NA_character_)
  }
  parts <- vapply(
    warnings,
    function(w) {
      title <- w$title %||% w$code %||% ""
      detail <- w$detail %||% ""
      trimws(paste0(title, if (nzchar(detail)) paste0(": ", detail) else ""))
    },
    character(1L)
  )
  paste(parts[nzchar(parts)], collapse = " | ")
}

# summarise_run(): result_list -> the frames the campaign stores ----
#
# `units` is the named vector the conversion module builds from the hits
# columns, e.g. c(Concentration = "nM", Time = "min").
#' @export
summarise_run <- function(result_list, sample_table = NULL, units = NULL) {
  f <- si_factors(units %||% character(0))

  kinetics <- result_list$kinetics %||% list()
  kin_rows <- list()
  kobs_rows <- list()

  for (key in names(kinetics)) {
    entry <- kinetics[[key]]
    if (is.null(entry)) {
      next
    }
    protein <- as.character(entry$protein %||% NA_character_)
    compound <- as.character(entry$compound %||% NA_character_)
    kk <- entry$kinact_ki_result

    # A complex with no fit is still worth a row: "we looked and it did not
    # bind" is a campaign result, and dropping it would make the compound
    # silently disappear from the ranking as though it had never been tested.
    kin_rows[[length(kin_rows) + 1L]] <- data.frame(
      protein = protein,
      compound = compound,
      model = as.character(kk$Model %||% NA_character_),
      n_concentrations = as.integer(kk$Fit$n_concentrations %||% NA_integer_),
      n_points = as.integer(kk$Fit$n_points %||% NA_integer_),
      kinact = scale_rate(pick(kk$Params, "kinact", "Estimate"), f),
      kinact_se = scale_rate(pick(kk$Params, "kinact", "Std. Error"), f),
      ki_m = scale_conc(pick(kk$Params, "KI", "Estimate"), f),
      ki_se = scale_conc(pick(kk$Params, "KI", "Std. Error"), f),
      ratio = scale_ratio(named(kk$Ratio, "Estimate"), f),
      ratio_se = scale_ratio(named(kk$Ratio, "Std. Error"), f),
      ratio_ci_lo = scale_ratio(named(kk$Ratio, "CI 2.5%"), f),
      ratio_ci_hi = scale_ratio(named(kk$Ratio, "CI 97.5%"), f),
      max_binding = max_binding_of(entry),
      fit_ok = as.integer(!is.null(kk)),
      warnings = warnings_text(kk$Warnings),
      stringsAsFactors = FALSE
    )

    tbl <- entry$binding_kobs_result$kobs_result_table
    if (!is.null(tbl) && nrow(tbl)) {
      concs <- suppressWarnings(as.numeric(rownames(tbl)))
      kobs_rows[[length(kobs_rows) + 1L]] <- data.frame(
        protein = protein,
        compound = compound,
        conc_m = scale_conc(concs, f),
        kobs = scale_rate(tbl$kobs, f),
        kobs_se = scale_rate(tbl$kobs_se, f),
        plateau = as.numeric(tbl$plateau),
        skip_reason = NA_character_,
        stringsAsFactors = FALSE
      )
    }
  }

  list(
    kinetics = bind_rows_or_empty(kin_rows, kinetics_template()),
    kobs = bind_rows_or_empty(kobs_rows, kobs_template()),
    binding = binding_frame(result_list, f),
    samples = samples_frame(sample_table, f),
    conc_unit = f$conc_unit,
    time_unit = f$time_unit
  )
}

# The highest binding the complex actually reached, in percent. The single
# number that says "did anything happen at all", and the one a primary screen
# ranks on before any kinetics exist.
max_binding_of <- function(entry) {
  hits <- entry$hits
  if (is.null(hits) || !"binding" %in% names(hits)) {
    return(NA_real_)
  }
  vals <- suppressWarnings(as.numeric(hits$binding))
  vals <- vals[is.finite(vals)]
  if (!length(vals)) NA_real_ else max(vals)
}

binding_frame <- function(result_list, f) {
  hs <- result_list$hits_summary
  if (is.null(hs) || !nrow(hs)) {
    return(binding_template())
  }

  conc_col <- grep("^Conc", names(hs), value = TRUE)[1]
  time_col <- grep("^Time", names(hs), value = TRUE)[1]

  conc <- if (is.na(conc_col)) {
    rep(NA_real_, nrow(hs))
  } else {
    suppressWarnings(as.numeric(hs[[conc_col]]))
  }
  time <- if (is.na(time_col)) {
    rep(NA_real_, nrow(hs))
  } else {
    suppressWarnings(as.numeric(hs[[time_col]]))
  }

  keep <- !is.na(hs$Compound)
  if (!any(keep)) {
    return(binding_template())
  }

  data.frame(
    sample = as.character(hs$Sample[keep]),
    replicate = as.character((hs$Replicate %||% NA_character_)[keep]),
    protein = as.character(hs$Protein[keep]),
    compound = as.character(hs$Compound[keep]),
    conc_m = scale_conc(conc[keep], f),
    incubation_s = scale_time(time[keep], f),
    pct_binding = suppressWarnings(as.numeric(
      (hs$`% Binding` %||% hs$binding %||% rep(NA_real_, nrow(hs)))[keep]
    )),
    stoichiometry = NA_integer_,
    stringsAsFactors = FALSE
  )
}

samples_frame <- function(sample_table, f) {
  if (is.null(sample_table) || !nrow(sample_table)) {
    return(samples_template())
  }
  st <- sample_table
  cmp_cols <- grep("^Compound_[0-9]+$", names(st), value = TRUE)
  compounds <- if (length(cmp_cols)) {
    apply(st[, cmp_cols, drop = FALSE], 1, function(row) {
      vals <- trimws(as.character(row))
      vals <- unique(vals[!is.na(vals) & nzchar(vals)])
      paste(vals, collapse = ", ")
    })
  } else {
    rep(NA_character_, nrow(st))
  }

  conc_col <- grep("Concentration", names(st), value = TRUE)[1]
  time_col <- grep("Time", names(st), value = TRUE)[1]
  num <- function(col) {
    if (is.na(col)) rep(NA_real_, nrow(st)) else {
      suppressWarnings(as.numeric(st[[col]]))
    }
  }
  conc <- num(conc_col)
  time <- num(time_col)

  data.frame(
    sample = as.character(st$Sample),
    replicate = as.character(st$Replicate %||% NA_character_),
    well = as.character(st$Well %||% NA_character_),
    protein = as.character(st$Protein %||% NA_character_),
    compounds = unname(compounds),
    concentration = conc,
    conc_unit = f$conc_unit,
    conc_m = scale_conc(conc, f),
    incubation = time,
    time_unit = f$time_unit,
    incubation_s = scale_time(time, f),
    included = 1L,
    stringsAsFactors = FALSE
  )
}

kinetics_template <- function() {
  data.frame(
    protein = character(0), compound = character(0), model = character(0),
    n_concentrations = integer(0), n_points = integer(0),
    kinact = numeric(0), kinact_se = numeric(0),
    ki_m = numeric(0), ki_se = numeric(0),
    ratio = numeric(0), ratio_se = numeric(0),
    ratio_ci_lo = numeric(0), ratio_ci_hi = numeric(0),
    max_binding = numeric(0), fit_ok = integer(0), warnings = character(0),
    stringsAsFactors = FALSE
  )
}

kobs_template <- function() {
  data.frame(
    protein = character(0), compound = character(0), conc_m = numeric(0),
    kobs = numeric(0), kobs_se = numeric(0), plateau = numeric(0),
    skip_reason = character(0), stringsAsFactors = FALSE
  )
}

binding_template <- function() {
  data.frame(
    sample = character(0), replicate = character(0), protein = character(0),
    compound = character(0), conc_m = numeric(0), incubation_s = numeric(0),
    pct_binding = numeric(0), stoichiometry = integer(0),
    stringsAsFactors = FALSE
  )
}

samples_template <- function() {
  data.frame(
    sample = character(0), replicate = character(0), well = character(0),
    protein = character(0), compounds = character(0),
    concentration = numeric(0), conc_unit = character(0), conc_m = numeric(0),
    incubation = numeric(0), time_unit = character(0),
    incubation_s = numeric(0), included = integer(0),
    stringsAsFactors = FALSE
  )
}

bind_rows_or_empty <- function(rows, template) {
  rows <- Filter(function(r) !is.null(r) && nrow(r), rows)
  if (!length(rows)) {
    return(template)
  }
  do.call(rbind, rows)
}

# resolve_compound_ids(): match result rows to the campaign's compounds ----
# Matching is by name, case- and whitespace-insensitive, because the config a
# plate was run from is typed by hand and "Cmp1 " is the same compound as
# "cmp1". An unmatched name is not an error: the result is stored with
# compound_id NULL and still ranks, it just carries no structure.
#' @export
resolve_compound_ids <- function(con, names_vec) {
  if (!length(names_vec)) {
    return(integer(0))
  }
  lookup <- DBI::dbGetQuery(con, "SELECT compound_id, name FROM compound")
  if (!nrow(lookup)) {
    return(rep(NA_integer_, length(names_vec)))
  }
  key <- tolower(trimws(lookup$name))
  idx <- match(tolower(trimws(names_vec)), key)
  as.integer(lookup$compound_id[idx])
}

# register_experiment(): write one summarised run into the campaign ----
#
# `meta` carries everything the result_list cannot know: who ran it, on what
# instrument, from which files. Only `name` is required, and it is unique, so
# registering the same plate twice is refused by the database rather than
# quietly doubling every compound's weight in the ranking.
#' @export
register_experiment <- function(path, summary, meta = list()) {
  name <- trimws(as.character(meta$name %||% ""))
  if (!nzchar(name)) {
    stop("The experiment needs a name.", call. = FALSE)
  }

  experiment_id <- with_campaign_tx(path, function(con) {
    exists <- DBI::dbGetQuery(
      con,
      "SELECT experiment_id FROM experiment WHERE name = ?",
      params = list(name)
    )
    if (nrow(exists)) {
      stop(
        "An experiment called '", name, "' is already in this campaign.",
        call. = FALSE
      )
    }

    DBI::dbExecute(
      con,
      "INSERT INTO experiment
         (plate_id, name, purpose, run_date, operator, instrument_id, method,
          buffer, temperature_c, decon_db_path, decon_db_sha256, config_path,
          config_sha256, kiwims_version, settings_json, peak_tolerance,
          max_multiples, hit_preference, conc_unit, time_unit, n_samples,
          n_hits, registered_utc, notes)
       VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list(
        meta$plate_id %||% NA_integer_,
        name,
        meta$purpose %||% NA_character_,
        meta$run_date %||% NA_character_,
        meta$operator %||% Sys.getenv("USERNAME"),
        meta$instrument_id %||% NA_integer_,
        meta$method %||% NA_character_,
        meta$buffer %||% NA_character_,
        meta$temperature_c %||% NA_real_,
        meta$decon_db_path %||% NA_character_,
        meta$decon_db_sha256 %||% file_sha256(meta$decon_db_path %||% ""),
        meta$config_path %||% NA_character_,
        meta$config_sha256 %||% file_sha256(meta$config_path %||% ""),
        meta$kiwims_version %||% NA_character_,
        meta$settings_json %||% NA_character_,
        meta$peak_tolerance %||% NA_real_,
        meta$max_multiples %||% NA_integer_,
        meta$hit_preference %||% NA_character_,
        summary$conc_unit %||% NA_character_,
        summary$time_unit %||% NA_character_,
        nrow(summary$samples),
        nrow(summary$binding),
        utc_now(),
        meta$notes %||% NA_character_
      )
    )
    id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[[1]]

    insert_frame(con, "experiment_sample", summary$samples, id)

    binding <- summary$binding
    if (nrow(binding)) {
      binding$compound_id <- resolve_compound_ids(con, binding$compound)
    }
    insert_frame(con, "result_binding", binding, id)

    kin <- summary$kinetics
    if (nrow(kin)) {
      kin$compound_id <- resolve_compound_ids(con, kin$compound)
    }
    insert_frame(con, "result_kinetics", kin, id)

    insert_frame(con, "result_kobs", summary$kobs, id)

    id
  })

  touch_campaign(path)
  log_campaign_event(
    path,
    "experiment_registered",
    "experiment",
    as.character(experiment_id),
    sprintf(
      "%s - %d fit(s), %d binding point(s)",
      name,
      nrow(summary$kinetics),
      nrow(summary$binding)
    )
  )
  experiment_id
}

# insert_frame(): append a frame to a table, stamped with its experiment ----
# dbWriteTable(append = TRUE) matches on column names, so the frame's columns
# must already be named as the table's are; everything above builds them that
# way, and a column the table does not have is dropped here rather than
# failing the whole transaction.
insert_frame <- function(con, table, df, experiment_id) {
  if (is.null(df) || !nrow(df)) {
    return(invisible(0L))
  }
  df$experiment_id <- as.integer(experiment_id)
  cols <- DBI::dbListFields(con, table)
  df <- df[, intersect(cols, names(df)), drop = FALSE]
  DBI::dbWriteTable(con, table, df, append = TRUE, row.names = FALSE)
  invisible(nrow(df))
}

# unregister_experiment(): remove a run and everything it wrote ----
# The ON DELETE CASCADE clauses do the work; this exists so the campaign gets
# an audit line and a modified stamp out of it.
#' @export
unregister_experiment <- function(path, experiment_id) {
  name <- with_campaign_tx(path, function(con) {
    row <- DBI::dbGetQuery(
      con,
      "SELECT name FROM experiment WHERE experiment_id = ?",
      params = list(as.integer(experiment_id))
    )
    if (!nrow(row)) {
      stop("No such experiment in this campaign.", call. = FALSE)
    }
    DBI::dbExecute(
      con,
      "DELETE FROM experiment WHERE experiment_id = ?",
      params = list(as.integer(experiment_id))
    )
    row$name[[1]]
  })

  touch_campaign(path)
  log_campaign_event(
    path, "experiment_removed", "experiment",
    as.character(experiment_id), name
  )
  invisible(name)
}
