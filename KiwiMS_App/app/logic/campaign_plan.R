# app/logic/campaign_plan.R
#
# Planning the plates of a campaign, before any of them has been run.
#
# A campaign is agreed in compounds ("we will screen these 320 against RACA")
# but executed in plates, and the arithmetic between the two is where plans go
# wrong: every compound needs a concentration series and a time course, each
# needs replicates, and every plate loses wells to controls. Four compounds at
# five concentrations, three time points and two replicates is 120 samples --
# two 96-well plates once the controls are taken out, not one. Doing that
# multiplication by hand, per campaign, is how a run ends up one plate short
# half way through a screening day.
#
# So the planner takes what the operator intends and returns the actual plate
# layouts, which then feed two things: the progress view, and a plate sheet
# they can print and take to the bench.
#
# Plate formats stop at 384 on purpose. KiwiMS identifies a well as a letter
# and a number and validate_config() accepts A1 to P24, so 1536 wells (which
# needs two-letter rows) could be planned here but never read back from an
# experiment config. Planning a layout the rest of the app cannot ingest would
# be worse than not offering it.

box::use(
  DBI[dbExecute, dbGetQuery, dbWriteTable],
  rlang[`%||%`],
)

box::use(
  app / logic / campaign_db[campaign_query, log_campaign_event, touch_campaign,
                            utc_now, with_campaign_tx],
  app / logic / conversion_functions[get_conversion_factor, get_time_factor],
)

# Rows and columns of the formats KiwiMS can read back.
plate_formats <- list(
  "96" = list(rows = 8L, cols = 12L),
  "384" = list(rows = 16L, cols = 24L)
)

#' @export
plate_format_choices <- function() {
  c("96-well" = "96", "384-well" = "384")
}

#' @export
plate_dimensions <- function(format) {
  dims <- plate_formats[[as.character(format)]]
  if (is.null(dims)) {
    stop(
      "Unsupported plate format: ", format,
      " (KiwiMS plans 96- and 384-well plates).",
      call. = FALSE
    )
  }
  dims
}

# plate_wells(): every well of a plate, in the order they are filled ----
#
# Column-major ("down the columns": A1, B1, C1, ... then A2) because that is
# how a multichannel pipette moves and how plate readers and autosamplers
# report. Filling row-major would put a concentration series across the
# direction the operator actually pipettes.
#' @export
plate_wells <- function(format, order = c("column", "row")) {
  order <- match.arg(order)
  dims <- plate_dimensions(format)
  rows <- LETTERS[seq_len(dims$rows)]
  cols <- seq_len(dims$cols)

  grid <- if (order == "column") {
    expand.grid(row = rows, col = cols, stringsAsFactors = FALSE)
  } else {
    g <- expand.grid(col = cols, row = rows, stringsAsFactors = FALSE)
    g[, c("row", "col")]
  }
  paste0(grid$row, grid$col)
}

#' @export
plate_capacity <- function(format) {
  dims <- plate_dimensions(format)
  dims$rows * dims$cols
}

# plan_samples(): the full sample list a design implies ----
#
# One row per measurement the campaign intends to make, before any are
# assigned to a plate. Kept separate from the layout so the count can be shown
# while the operator is still changing the design.
#' @export
plan_samples <- function(
  compounds,
  concentrations,
  times,
  replicates = 1L,
  protein = NA_character_
) {
  compounds <- unique(as.character(compounds))
  compounds <- compounds[!is.na(compounds) & nzchar(compounds)]
  concentrations <- sort(unique(as.numeric(concentrations)))
  concentrations <- concentrations[is.finite(concentrations)]
  times <- sort(unique(as.numeric(times)))
  times <- times[is.finite(times)]
  replicates <- max(1L, as.integer(replicates %||% 1L))

  if (!length(compounds) || !length(concentrations) || !length(times)) {
    return(samples_template())
  }

  grid <- expand.grid(
    replicate = seq_len(replicates),
    time = times,
    concentration = concentrations,
    compound = compounds,
    stringsAsFactors = FALSE
  )
  # expand.grid varies the first column fastest; the order wanted on the plate
  # is compound, then concentration, then time, then replicate, so the columns
  # are listed above in reverse and the frame is read back in the right order.
  grid <- grid[order(
    match(grid$compound, compounds),
    grid$concentration,
    grid$time,
    grid$replicate
  ), , drop = FALSE]

  data.frame(
    compound = grid$compound,
    protein = protein,
    concentration = grid$concentration,
    incubation = grid$time,
    replicate = paste0("R", grid$replicate),
    role = "sample",
    stringsAsFactors = FALSE
  )
}

samples_template <- function() {
  data.frame(
    compound = character(0), protein = character(0),
    concentration = numeric(0), incubation = numeric(0),
    replicate = character(0), role = character(0),
    stringsAsFactors = FALSE
  )
}

# The controls every plate carries. Vehicle gives the unmodified protein mass
# the binding percentage is measured against, so a plate without one cannot be
# quantified at all; the positive control says the chemistry worked on a day
# when nothing else binds, which is the difference between "no hits" and "the
# assay failed".
#' @export
default_controls <- function() {
  data.frame(
    role = c("vehicle", "positive", "blank"),
    label = c("DMSO vehicle", "Positive control", "Blank"),
    n = c(2L, 1L, 1L),
    stringsAsFactors = FALSE
  )
}

# plan_plates(): samples plus controls, laid out over as many plates as needed ----
#
# Controls are placed first, on every plate rather than once per campaign: a
# plate is the unit that shares an instrument run, a buffer batch and an
# operator's afternoon, so a control from yesterday's plate does not say
# whether today's worked.
#
# A compound's samples are kept on one plate where they fit. A concentration
# series split across two plates has a plate effect folded into its kinetics,
# and the fit has no way to see it.
#' @export
plan_plates <- function(
  samples,
  format = 96,
  controls = default_controls(),
  label_prefix = "Plate"
) {
  capacity <- plate_capacity(format)
  wells <- plate_wells(format)

  n_controls <- if (is.null(controls) || !nrow(controls)) {
    0L
  } else {
    sum(as.integer(controls$n))
  }
  usable <- capacity - n_controls
  if (usable < 1L) {
    stop(
      "The controls alone fill a ", format, "-well plate.",
      call. = FALSE
    )
  }

  if (is.null(samples) || !nrow(samples)) {
    return(layout_template())
  }

  # Group by compound so a compound's series is not split unless it cannot fit
  # on one plate at all.
  groups <- split(seq_len(nrow(samples)), samples$compound)
  groups <- groups[order(vapply(groups, function(g) min(g), numeric(1L)))]

  plates <- list()
  current <- integer(0)
  flush <- function() {
    if (length(current)) {
      plates[[length(plates) + 1L]] <<- current
      current <<- integer(0)
    }
  }

  for (g in groups) {
    if (length(g) > usable) {
      # Larger than a whole plate: it has to be split, so split it after
      # filling the current plate rather than wasting what is left.
      remaining <- g
      while (length(remaining)) {
        space <- usable - length(current)
        if (space <= 0L) {
          flush()
          space <- usable
        }
        take <- min(space, length(remaining))
        current <- c(current, remaining[seq_len(take)])
        remaining <- remaining[-seq_len(take)]
        if (length(current) == usable) {
          flush()
        }
      }
      next
    }
    if (length(current) + length(g) > usable) {
      flush()
    }
    current <- c(current, g)
  }
  flush()

  out <- lapply(seq_along(plates), function(i) {
    idx <- plates[[i]]
    control_rows <- expand_controls(controls)
    n_ctrl <- nrow(control_rows)

    body <- samples[idx, , drop = FALSE]
    well_ids <- wells[seq_len(n_ctrl + nrow(body))]

    data.frame(
      plate_index = i,
      plate_label = sprintf("%s %02d", label_prefix, i),
      well = well_ids,
      role = c(control_rows$role, body$role),
      compound = c(rep(NA_character_, n_ctrl), body$compound),
      protein = c(rep(NA_character_, n_ctrl), body$protein),
      concentration = c(rep(NA_real_, n_ctrl), body$concentration),
      incubation = c(rep(NA_real_, n_ctrl), body$incubation),
      replicate = c(control_rows$label, body$replicate),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, out)
}

expand_controls <- function(controls) {
  if (is.null(controls) || !nrow(controls)) {
    return(data.frame(role = character(0), label = character(0),
                      stringsAsFactors = FALSE))
  }
  roles <- rep(as.character(controls$role), as.integer(controls$n))
  labels <- unlist(lapply(seq_len(nrow(controls)), function(i) {
    n <- as.integer(controls$n[i])
    if (n == 1L) {
      as.character(controls$label[i])
    } else {
      paste0(controls$label[i], " ", seq_len(n))
    }
  }))
  data.frame(role = roles, label = labels, stringsAsFactors = FALSE)
}

layout_template <- function() {
  data.frame(
    plate_index = integer(0), plate_label = character(0), well = character(0),
    role = character(0), compound = character(0), protein = character(0),
    concentration = numeric(0), incubation = numeric(0),
    replicate = character(0), stringsAsFactors = FALSE
  )
}

# plan_summary(): the sentence the planning screen leads with ----
#' @export
plan_summary <- function(samples, format = 96, controls = default_controls()) {
  n_samples <- if (is.null(samples)) 0L else nrow(samples)
  capacity <- plate_capacity(format)
  n_controls <- if (is.null(controls) || !nrow(controls)) {
    0L
  } else {
    sum(as.integer(controls$n))
  }
  usable <- max(1L, capacity - n_controls)

  list(
    samples = n_samples,
    compounds = if (n_samples) length(unique(samples$compound)) else 0L,
    format = as.integer(format),
    capacity = capacity,
    controls_per_plate = n_controls,
    usable_per_plate = usable,
    plates = as.integer(ceiling(n_samples / usable)),
    wells_used = n_samples + as.integer(ceiling(n_samples / usable)) * n_controls
  )
}

# save_plates(): write a planned layout into the campaign ----
#
# The units are stored twice, as everywhere else in the campaign: as declared,
# because that is what goes on the bench sheet and into the pipette, and in SI,
# because that is what compares across plates planned in different units. A
# plan with no unit given is still saved -- the plan panel is deliberately
# unit-agnostic -- and then only the bare number is known.
#' @export
save_plates <- function(path, layout, format = 96, purpose = "primary",
                        target_id = NA_integer_, conc_unit = NA_character_,
                        time_unit = NA_character_) {
  if (is.null(layout) || !nrow(layout)) {
    stop("There is nothing to save.", call. = FALSE)
  }

  conc_unit <- if (length(conc_unit) == 1L && !is.na(conc_unit) &&
                     nzchar(conc_unit)) conc_unit else NA_character_
  time_unit <- if (length(time_unit) == 1L && !is.na(time_unit) &&
                     nzchar(time_unit)) time_unit else NA_character_
  conc_factor <- if (is.na(conc_unit)) {
    NA_real_
  } else {
    get_conversion_factor(conc_unit, "M")
  }
  time_factor <- if (is.na(time_unit)) {
    NA_real_
  } else {
    get_time_factor(time_unit, "s")
  }

  ids <- with_campaign_tx(path, function(con) {
    lookup <- DBI::dbGetQuery(con, "SELECT compound_id, name FROM compound")
    resolve <- function(names_vec) {
      if (!nrow(lookup)) {
        return(rep(NA_integer_, length(names_vec)))
      }
      as.integer(lookup$compound_id[
        match(tolower(trimws(names_vec)), tolower(trimws(lookup$name)))
      ])
    }

    vapply(
      split(layout, layout$plate_index),
      function(plate) {
        DBI::dbExecute(
          con,
          "INSERT INTO plate
             (label, format, purpose, target_id, status, created_utc)
           VALUES (?, ?, ?, ?, 'planned', ?)",
          params = list(
            plate$plate_label[1], as.integer(format), as.character(purpose),
            if (is.na(target_id)) NA_integer_ else as.integer(target_id),
            utc_now()
          )
        )
        plate_id <- DBI::dbGetQuery(
          con, "SELECT last_insert_rowid() AS id"
        )$id[[1]]

        wells <- data.frame(
          plate_id = as.integer(plate_id),
          well = plate$well,
          role = plate$role,
          compound_id = resolve(plate$compound),
          compound_name = plate$compound,
          target_id = if (is.na(target_id)) NA_integer_ else as.integer(target_id),
          concentration = plate$concentration,
          conc_unit = conc_unit,
          conc_m = plate$concentration * conc_factor,
          incubation = plate$incubation,
          time_unit = time_unit,
          incubation_s = plate$incubation * time_factor,
          replicate = plate$replicate,
          sample_name = NA_character_,
          stringsAsFactors = FALSE
        )
        DBI::dbWriteTable(
          con, "plate_well", wells, append = TRUE, row.names = FALSE
        )
        as.numeric(plate_id)
      },
      numeric(1L)
    )
  })

  touch_campaign(path)
  log_campaign_event(
    path, "plates_planned", "plate", paste(ids, collapse = ","),
    sprintf("%d plate(s), %d well(s)", length(ids), nrow(layout))
  )
  as.integer(ids)
}

# campaign_progress(): what is done and what is left ----
#
# Counted in compounds rather than plates, because that is what the campaign
# was agreed in. A compound counts as tested once any experiment has reported
# a result for it, whether or not it bound: a compound that was screened and
# did nothing is finished work, not outstanding work.
#' @export
campaign_progress <- function(path) {
  counts <- campaign_query(
    path,
    "SELECT
       (SELECT COUNT(*) FROM compound)                            AS library_compounds,
       (SELECT COUNT(DISTINCT compound) FROM result_kinetics)     AS compounds_tested,
       (SELECT COUNT(*) FROM result_kinetics WHERE ratio IS NOT NULL) AS fits,
       (SELECT COUNT(*) FROM plate)                               AS plates_planned,
       (SELECT COUNT(*) FROM plate WHERE status = 'done')         AS plates_done,
       (SELECT COUNT(*) FROM experiment)                          AS experiments"
  )
  out <- as.list(counts)
  out$remaining <- max(0L, out$library_compounds - out$compounds_tested)
  out$percent <- if (out$library_compounds > 0L) {
    round(100 * out$compounds_tested / out$library_compounds, 1)
  } else {
    NA_real_
  }
  out
}

# plate_matrix(): a layout as the grid it is pipetted on ----
# For the printable plate sheet, where the operator needs the physical shape
# rather than a list of wells.
#' @export
plate_matrix <- function(plate, format = 96, value = "compound") {
  dims <- plate_dimensions(format)
  rows <- LETTERS[seq_len(dims$rows)]
  cols <- seq_len(dims$cols)

  m <- matrix(
    NA_character_,
    nrow = dims$rows,
    ncol = dims$cols,
    dimnames = list(rows, as.character(cols))
  )
  if (is.null(plate) || !nrow(plate)) {
    return(m)
  }

  row_of <- substr(plate$well, 1, 1)
  col_of <- suppressWarnings(as.integer(substring(plate$well, 2)))
  text <- as.character(plate[[value]])
  # Controls carry no compound; their label is what the bench needs to see.
  text[is.na(text)] <- as.character(plate$replicate[is.na(text)])

  ok <- row_of %in% rows & col_of %in% cols
  for (i in which(ok)) {
    m[row_of[i], as.character(col_of[i])] <- text[i]
  }
  m
}
