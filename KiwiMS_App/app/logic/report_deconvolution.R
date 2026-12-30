# app/logic/report_deconvolution.R
#
# Content of the Deconvolution report; the report file and its dialog are in
# report.R.

box::use(
  app / logic / conversion_spectra[multiple_spectra],
  app /
    logic /
    deconvolution_functions[
      bin_spectrum,
      decon_failed_samples,
      decon_failure_detail,
      decon_param_rows,
      decon_samples_with_state,
      downsample_spectrum,
      mean_decon_metrics,
      peak_label_marks,
      plate_heatmap,
      process_plot_data,
      color_by_uniscore,
      process_plot_data_db,
      spectrum_focus_range,
      spectrum_plot
    ],
  app / logic / ms_formats[ms_result_dirname],
  app / logic / palette[sample_colors],
  app /
    logic /
    report[
      esc,
      figure_json,
      one_break,
      report_elements,
      report_figure,
      report_notes,
      report_params,
      report_parts,
      report_table,
      report_terms,
      report_tiles,
      report_values
    ],
  app / logic / unidec_params[conf_values, unidec_values],
)

box::use(
  rlang[`%||%`],
)

#' @export
decon_report_elements <- report_elements(
  list("summary", "Results", "Summary", "Key figures and failed samples", TRUE),
  list("results", "Results", "Sample results", "Peaks and fit quality per sample", TRUE),
  list("metrics", "Results", "Average metrics", "Mean and SD of the fit statistics", TRUE),
  list("peaks", "Results", "Peak list", "Mass and intensity of every detected peak", FALSE),
  list("plate", "Results", "Sample distribution", "Plate map with the number of peaks", TRUE),
  list("params", "Method", "Deconvolution parameters", "Parameters of the run", TRUE),
  list("terms", "Method", "Definitions", "Definitions of the reported quantities", TRUE),
  list("planar", "Spectra", "All spectra, planar", "All samples on common axes", TRUE),
  list("cubic", "Spectra", "All spectra, cubic", "All samples in a 3D view", TRUE),
  list("raw", "Spectra", "Raw m/z spectra", "Shown beside the individual spectra", FALSE)
)

# decon_raw_samples(): Samples whose raw m/z spectrum is still there ----
# The run database does not hold them; they are only on disk when the run kept
# its UniDec output files.
#' @export
decon_raw_samples <- function(samples, dest) {
  dirs <- file.path(dest, ms_result_dirname(samples))
  samples[file.exists(
    file.path(dirs, sub("_unidecfiles$", "_rawdata.txt", basename(dirs)))
  )]
}

query <- function(db, sql, samples = NULL) {
  con <- DBI::dbConnect(RSQLite::SQLite(), db, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con))
  if (is.null(samples)) {
    return(DBI::dbGetQuery(con, sql))
  }
  marks <- paste(rep("?", length(samples)), collapse = ",")
  DBI::dbGetQuery(con, sprintf(sql, marks), params = as.list(samples))
}

# decon_results(): One row per sample of the run ----
# n_peaks from the run's peak list, UniScore and fitting error from UniDec's
# fit statistics; NA for a failed sample. A run that was interrupted may lack
# whole tables or the rows of a sample: `incomplete` names what is missing, by
# sample, and the rest is reported.
#' @export
decon_results <- function(db, samples, plate = NULL) {
  done <- decon_samples_with_state(db, samples, "done")
  failed <- intersect(samples, setdiff(decon_failed_samples(db), done))
  tables <- query(db, "SELECT name FROM sqlite_master WHERE type = 'table'")$name
  read <- function(table, columns) {
    if (!length(done) || !table %in% tables) {
      return(stats::setNames(
        data.frame(character(0), numeric(0), numeric(0))[seq_along(columns)],
        columns
      ))
    }
    # The fit statistics of a sample are told apart by their order
    query(
      db,
      paste(
        "SELECT", paste(columns, collapse = ", "), "FROM", table,
        "WHERE sample IN (%s) ORDER BY rowid"
      ),
      done
    )
  }

  peaks <- read("peaks", c("sample", "mass", "intensity"))
  fit <- read("error", c("sample", "Key", "Value"))
  # No peaks are a result only where there is a spectrum they were looked for in
  no_peaks <- setdiff(done, peaks$sample)
  if (all(c("peaks", "mass_data") %in% tables) && length(no_peaks)) {
    no_peaks <- setdiff(no_peaks, query(
      db,
      "SELECT DISTINCT sample FROM mass_data WHERE sample IN (%s)",
      no_peaks
    )$sample)
  }
  res <- decon_tables(peaks, fit, samples, done, failed, plate)
  res$table$n_peaks[res$table$sample %in% no_peaks] <- NA_integer_
  res$incomplete <- list(
    "peak list" = no_peaks,
    "fit statistics" = setdiff(done, fit$sample)
  )
  res
}

# The same from the data: `peaks` (sample, mass, intensity) and `fit`, the fit
# statistics (sample, Key, Value), of the samples in `done`
#' @export
decon_tables <- function(
  peaks,
  fit,
  samples,
  done,
  failed = character(0),
  plate = NULL
) {
  peaks <- peaks[order(match(peaks$sample, samples), peaks$mass), ]
  tallest <- stats::ave(peaks$intensity, peaks$sample, FUN = max)
  peaks$relative <- 100 * peaks$intensity / tallest
  fit_value <- function(key) {
    rows <- fit[fit$Key == key, ]
    as.numeric(rows$Value[match(samples, rows$sample)])
  }

  n_peaks <- as.integer(table(factor(peaks$sample, levels = samples)))
  list(
    done = samples[samples %in% done],
    failed = failed,
    peaks = peaks,
    fit = fit,
    table = data.frame(
      sample = samples,
      position = plate$tiles$well_id[match(samples, plate$tiles$sample)] %||%
        rep(NA_character_, length(samples)),
      status = ifelse(
        samples %in% done,
        "Done",
        ifelse(samples %in% failed, "Failed", "Not processed")
      ),
      n_peaks = ifelse(samples %in% done, n_peaks, NA_integer_),
      uniscore = fit_value("uniscore"),
      fit_error = fit_value("error")
    )
  )
}

# thin_spectrum(): A spectrum of process_plot_data_db() with fewer points ----
# Every peak keeps its point, and with it its height
#' @export
thin_spectrum <- function(plot_data, max_points) {
  plot_data$mass <- downsample_spectrum(
    plot_data$mass,
    max_points,
    peaks = plot_data$highlight_peaks$mass,
    focus = spectrum_focus_range(list(plot_data))
  )
  plot_data
}

# decon_spectrum_json(): The figures of single samples as report JSON ----
# The same figure as spectrum_plot() per sample. It is built once, and only
# the data, the labels and the intensity axis are exchanged for the others,
# which takes about a sixth of the time. `labels` and `symbols` show the masses
# and the markers of the peaks, `fit` the mass range with signal only,
# `uniscore` fills the markers by the sample's UniScore.
#' @export
decon_spectrum_json <- function(
  spectra,
  labels = TRUE,
  symbols = TRUE,
  fit = TRUE,
  uniscore = FALSE
) {
  as_json <- function(x, d) {
    figure_json(color_by_uniscore(x, d$uniscore, fill = uniscore))
  }
  build <- function(d) {
    # Left to as_json(), as the figure serves the other samples too
    d$uniscore <- NULL
    spectrum_plot(
      plot_data = d,
      show_peak_labels = labels,
      show_mass_diff = FALSE,
      show_peak_symbols = symbols,
      fit_range = fit
    )$x
  }
  template <- NULL
  vapply(
    spectra,
    function(d) {
      if (!nrow(d$highlight_peaks)) {
        return(as_json(build(d), d))
      }
      if (is.null(template)) {
        template <<- build(d)
        return(as_json(template, d))
      }
      x <- template
      line <- bin_spectrum(d$mass, peaks = d$highlight_peaks$mass)
      x$data[[1]]$x <- round(line$mass, 2)
      x$data[[1]]$y <- round(line$intensity, 2)
      peaks <- d$highlight_peaks
      x$data[[2]]$x <- I(peaks$mass)
      x$data[[2]]$y <- I(peaks$intensity)
      x$data[[2]]$hoverinfo <- I(rep("text", nrow(peaks)))
      x$data[[2]]$text <- I(paste0(
        "Mass: ", peaks$mass, " Da<br />Intensity: ", round(peaks$intensity, 2), "%"
      ))
      focus <- if (fit) spectrum_focus_range(list(d))
      x$layout$xaxis$range <- focus
      top <- 100
      if (labels) {
        marks <- peak_label_marks(peaks, focus %||% d$mass$mass)
        x$layout$shapes <- marks$shapes
        x$layout$annotations <- marks$annotations
        top <- max(100, vapply(marks$annotations, function(a) a$y, 0))
      }
      x$layout$yaxis$range <- c(0, max(top + 5, 105))
      as_json(x, d)
    },
    character(1)
  )
}

# The m/z axis and bin size a sample was deconvoluted with, from the
# configuration stored with it: left at UniDec's default, decon_param() puts
# the spectrum on an even axis instead. The same for every sample of a run.
used_axis <- function(db, done) {
  tables <- query(db, "SELECT name FROM sqlite_master WHERE type = 'table'")$name
  if (!length(done) || !"config" %in% tables) {
    return(list())
  }
  config <- query(
    db,
    paste(
      "SELECT key, value FROM config",
      "WHERE sample IN (%s) AND key IN ('linflag', 'mzbins')"
    ),
    done[1]
  )
  conf_values(paste(config$key, config$value))
}

# The parameters of the run, whose record has the changed UniDec ones; `used`
# are those known from the results (used_axis()), which go first
decon_params <- function(params, used = list()) {
  recorded <- params$unidec
  # A run from before they were recorded: a base configuration may have set
  # any of them
  unknown <- is.null(recorded) && any(nzchar(params$conf_file %||% ""))
  params$unidec <- NULL
  report_params(
    decon_param_rows(params),
    if (!unknown) {
      unidec_values(
        conf_values(strsplit(recorded %||% "", "\n", fixed = TRUE)[[1]]),
        used
      )
    }
  )
}

# decon_report(): The steps of the report, for report_server() ----
# db:       database of the run.
# samples:  the samples of this run (the database may hold more).
# plate:    plate_layout() of the run; params its run_params.
# selected: ids of decon_report_elements; individual the samples to show the
#           spectrum of.
# dest:     folder of the UniDec output, for the raw spectra.
# cached:   optional function returning the spectra of samples already read, as
#           a named list of process_plot_data_db() results.
# view:     the settings of the app's spectrum: masses (labels) and markers
#           (symbols) of the single spectra, markers of the overlays
#           (symbols_all), markers filled by UniScore (uniscore), the plate
#           coloured by "peaks" or "uniscore" (plate). An element looks as its
#           card does.
#' @export
decon_report <- function(
  db,
  samples,
  plate,
  params,
  selected,
  individual = character(0),
  dest = dirname(db),
  cached = NULL,
  view = list(labels = TRUE, symbols = TRUE, symbols_all = FALSE, fit = TRUE)
) {
  res <- decon_results(db, samples, plate)
  tab <- res$table
  done <- res$done
  has <- function(id) id %in% selected
  individual <- intersect(individual, done)
  overlay <- length(done) > 1 && (has("planar") || has("cubic"))
  needed <- if (overlay) done else individual
  spectra <- new.env(parent = emptyenv())
  parts <- report_parts(decon_report_elements, selected)
  part <- parts$part
  started <- tryCatch(
    query(db, "SELECT started_at FROM run_info")$started_at[1],
    error = function(e) NULL
  )

  steps <- list()
  add <- function(section, title, label, run) {
    steps[[length(steps) + 1]] <<- list(
      section = section,
      title = title,
      label = label,
      run = run
    )
  }

  add("summary", "Summary", "Summary", function() {
    paste0(
      if (has("summary")) part("summary", decon_tiles(tab)),
      # Stated whatever was selected: without it the other elements would
      # pass for the whole run
      failure_notes(db, res$failed),
      incomplete_notes(res$incomplete, length(done))
    )
  })
  if (has("params")) {
    add("parameters", "Deconvolution parameters", "Parameters", function() {
      part("params", decon_params(params, used_axis(db, done)))
    })
  }
  if (has("results") || has("peaks")) {
    add("results", "Sample results", "Sample results", function() {
      paste0(
        if (has("results")) {
          part("results", decon_results_table(tab, plate, individual))
        },
        if (has("peaks")) part("peaks", decon_peaks_table(res$peaks))
      )
    })
  }
  if (has("metrics")) {
    add("metrics", "Average metrics", "Average metrics", function() {
      part("metrics", decon_metrics(res$fit, length(done)))
    })
  }
  if (has("plate")) {
    add("plate", "Sample distribution", "Sample distribution", function() {
      counts <- tab[!is.na(tab$n_peaks), c("sample", "n_peaks", "uniscore")]
      by_score <- identical(view$plate, "uniscore")
      part("plate", report_figure(
        plate_heatmap(
          plate,
          counts,
          res$failed,
          color_by = if (by_score) "uniscore" else "peaks"
        ),
        if (by_score) "UniScore per sample" else "Detected peaks per sample",
        paste0(
          if (plate$by_well) {
            "Arranged by well."
          } else {
            "Arranged in processing order, not by well."
          },
          if (length(res$failed)) " Crosses: failed samples."
        ),
        height = 460,
        class = "plate"
      ))
    })
  }

  # Spectra are read a few at a time, so the progress moves and Cancel works
  first <- if (overlay) c("spectra", "All spectra") else c("individual", "Individual spectra")
  for (chunk in chunks(needed, 24)) {
    local({
      ids <- chunk
      add(first[1], first[2], "Reading the spectra", function() {
        ready <- if (is.null(cached)) list() else cached()
        for (s in ids) {
          d <- ready[[s]] %||% read_spectrum(db, s)
          if (!is.null(d)) {
            spectra[[s]] <- thin_spectrum(d, 4000)
          }
        }
        ""
      })
    })
  }
  if (overlay) {
    for (kind in c("planar", "cubic")[c(has("planar"), has("cubic"))]) {
      local({
        kind <- kind
        add(first[1], first[2], paste("All spectra,", kind), function() {
          part(kind, decon_overlay(
            mget(needed, spectra, ifnotfound = list(NULL)),
            kind,
            symbols = view$symbols_all,
            fit = !isFALSE(view$fit),
            uniscore = isTRUE(view$uniscore)
          ))
        })
      })
    }
  }
  raw <- if (has("raw")) decon_raw_samples(individual, dest) else character(0)
  for (chunk in chunks(individual, if (length(raw)) 6 else 24)) {
    local({
      ids <- chunk
      add("individual", "Individual spectra", "Individual spectra", function() {
        with_raw <- intersect(ids, raw)
        html <- decon_individual(
          ids,
          spectra,
          with_raw,
          dest,
          spectrum_id(ids, individual),
          view
        )
        if (length(with_raw)) part("raw", html) else html
      })
    })
  }
  if (has("terms")) {
    add("terms", "Definitions", "Definitions", function() {
      part("terms", report_terms(c(
        "Deconvoluted spectrum" = paste(
          "Measured m/z spectrum converted to the masses of the uncharged",
          "molecules. Intensities relative to the maximum."
        ),
        decon_terms(),
        if (has("metrics")) {
          c(
            "Iteration count" = "Number of iterations until convergence or the iteration limit.",
            "Sigma" = "Assumed peak width in the measured spectrum.",
            "Charge sigma" = paste(
              "Width of the charge-state smoothing, which favours similar",
              "intensities of neighbouring charge states."
            ),
            "Beta" = paste(
              "Strength of the suppression of ambiguous charge states; 0",
              "disables it."
            ),
            "Point sigma" = paste(
              "Width of the point smoothing, which favours the same charge state",
              "for neighbouring data points."
            )
          )
        }
      )))
    })
  }

  list(
    kind = "Deconvolution Report",
    meta = c(
      Analysis = sub("\\.db$", "", basename(db)),
      Samples = as.character(length(samples)),
      if (length(started) && !is.na(started)) {
        c(Deconvoluted = substr(as.character(started), 1, 16))
      }
    ),
    steps = steps,
    missing = parts$missing
  )
}

# What the quality columns of the sample results mean
#' @export
decon_terms <- function() {
  c(
    "UniScore" = paste(
      "Overall deconvolution quality from 0 to 1. Values close to 1 indicate an",
      "unambiguous result."
    ),
    "Fitting error" = paste(
      "Squared difference between the measured and the reconstructed spectrum;",
      "lower values indicate a better fit. Depends on the signal intensity and",
      "is comparable only between similar samples of one run."
    )
  )
}

#' @export
chunks <- function(x, size) {
  unname(split(x, (seq_along(x) - 1) %/% size))
}

# A read can fail while the database is being tidied at the end of a run
read_spectrum <- function(db, sample) {
  d <- process_plot_data_db(db, sample)
  if (is.null(d)) {
    Sys.sleep(0.2)
    d <- process_plot_data_db(db, sample)
  }
  d
}

#' @export
decon_tiles <- function(tab) {
  done <- tab[tab$status == "Done", ]
  if (!nrow(done)) {
    return(report_notes("No sample of the run has been deconvoluted.", type = "warn"))
  }
  score <- done$uniscore[!is.na(done$uniscore)]
  n_peaks <- done$n_peaks[!is.na(done$n_peaks)]
  none <- sum(n_peaks == 0)
  report_tiles(list(
    c(
      "Deconvoluted samples",
      nrow(done),
      if (nrow(done) < nrow(tab)) paste("of", nrow(tab))
    ),
    if (length(n_peaks)) {
      c(
        "Peaks per sample",
        format(stats::median(n_peaks)),
        sprintf("median, range %d – %d", min(n_peaks), max(n_peaks))
      )
    },
    if (none > 0) c("Samples without peaks", none),
    if (length(score)) {
      c(
        "UniScore",
        sprintf("%.2f", stats::median(score)),
        sprintf("median, range %.2f – %.2f", min(score), max(score))
      )
    }
  ))
}

failure_notes <- function(db, failed) {
  if (!length(failed)) {
    return("")
  }
  causes <- vapply(
    failed,
    function(s) decon_failure_detail(db, s)$cause %||% "Cause unknown.",
    character(1)
  )
  # Samples that failed for the same reason share one item
  report_notes(
    vapply(
      split(failed, factor(causes, levels = unique(causes))),
      function(s) paste0('<b class="name">', esc(s), "</b>", collapse = ", "),
      character(1)
    ) |>
      (\(s) paste0(s, ": ", esc(names(s))))(),
    sprintf(
      "%d %s could not be deconvoluted",
      length(failed),
      if (length(failed) == 1) "sample" else "samples"
    ),
    "warn"
  )
}

# Samples the run finished without all of their results
incomplete_notes <- function(incomplete, n) {
  incomplete <- Filter(length, incomplete)
  if (!length(incomplete)) {
    return("")
  }
  report_notes(
    vapply(
      names(incomplete),
      function(what) {
        paste0(
          "No ", what, ": ",
          if (length(incomplete[[what]]) == n) {
            "none of the samples has one."
          } else {
            paste0('<b class="name">', esc(incomplete[[what]]), "</b>", collapse = ", ")
          }
        )
      },
      character(1)
    ),
    "Samples with incomplete results",
    "warn"
  )
}

# Anchor of a sample's figure among the individual spectra; NA without one
spectrum_id <- function(samples, individual) {
  at <- match(samples, individual)
  ifelse(is.na(at), NA, paste0("spectrum-", at))
}

#' @export
decon_results_table <- function(
  tab,
  plate = NULL,
  individual = character(0),
  title = NULL
) {
  id <- spectrum_id(tab$sample, individual)
  out <- data.frame(
    Sample = ifelse(
      is.na(id),
      one_break(tab$sample),
      sprintf('<a href="#%s">%s</a>', id, one_break(tab$sample))
    ),
    Position = tab$position,
    Status = tab$status,
    Peaks = tab$n_peaks,
    UniScore = tab$uniscore,
    `Fitting Error` = tab$fit_error,
    check.names = FALSE
  )
  names(out)[2] <- if (isTRUE(plate$by_well)) "Well" else "Position"
  if (all(is.na(tab$position))) {
    out[[2]] <- NULL
  }
  if (all(out$Status == "Done")) {
    out$Status <- NULL
  }
  report_table(
    out,
    title,
    if (!all(is.na(id))) "Sample names link to the individual spectra.",
    html = "Sample"
  )
}

# The table the "Show All" spectra have beside them in the app, of the fit
# statistics (sample, Value) of a group of n samples. A sample without a value
# is not in the mean, so the title counts those that are; where the statistics
# differ in that, each states its own number.
#' @export
decon_metrics <- function(fit, n) {
  fit$Value <- suppressWarnings(as.numeric(fit$Value))
  rows <- mean_decon_metrics(fit)
  if (!nrow(rows)) {
    return("")
  }
  if (n == 1) {
    return(report_values(rows))
  }
  # A statistic is identified by its position, as in mean_decon_metrics()
  at <- stats::ave(seq_len(nrow(fit)), fit$sample, FUN = seq_along)
  used <- as.integer(table(at[is.finite(fit$Value)]))[seq_len(nrow(rows))]
  if (min(used) < max(used)) {
    rows$Parameter <- sprintf("%s (n = %d)", rows$Parameter, used)
  }
  title <- c(
    if (max(used) == 1) "Value of" else "Mean ± SD of",
    if (min(used) < max(used)) sprintf("%d to %d of", min(used), max(used)),
    if (min(used) == max(used) && max(used) < n) sprintf("%d of", max(used)),
    n, "samples"
  )
  report_values(rows, paste(title, collapse = " "))
}

#' @export
decon_peaks_table <- function(peaks) {
  report_table(
    data.frame(
      Sample = peaks$sample,
      `Mass [Da]` = peaks$mass,
      `Intensity [%]` = peaks$relative,
      check.names = FALSE
    ),
    "Detected peaks",
    "Intensity relative to the most intense peak of the sample."
  )
}

# The 3D view of the spectra is moved aside for a legend that lies over the
# scene in the app's cards. In a report it stands beside the scene, whose edge
# would cut the axes off. And as far away for two samples as for many, for the
# same reason.
#' @export
scene_beside_legend <- function(plot) {
  plot$x$layout$scene$camera$center <- list(x = 0, y = -0.05, z = 0.05)
  plot$x$layout$scene$camera$eye <- list(x = 1.13, y = 0.74, z = 1.58)
  plot
}

# The "Show All" figure of the Spectrum card. `colors`
# are named by the samples.
#' @export
decon_overlay <- function(
  data,
  kind,
  colors = NULL,
  symbols = FALSE,
  fit = TRUE,
  uniscore = FALSE
) {
  data <- data[!vapply(data, is.null, logical(1))]
  if (length(data) < 2) {
    return("")
  }
  n <- length(data)
  plot <- multiple_spectra(
    results_list = NULL,
    samples = names(data),
    cubic = kind == "cubic",
    color_cmp = colors[names(data)] %||%
      stats::setNames(sample_colors(n, "light"), names(data)),
    color_variable = "Samples",
    legend_show = n <= 12,
    # The legend names the samples
    labels_show = FALSE,
    symbols_show = symbols,
    fit_range = fit,
    theme = "light",
    plot_data = data,
    uniscore = uniscore
  )
  if (kind == "cubic") {
    plot <- scene_beside_legend(plot)
  }
  report_figure(
    plot,
    if (kind == "cubic") "Cubic view" else "Planar view",
    paste0(
      sprintf("Deconvoluted spectra of %d samples. ", n),
      if (kind == "cubic") {
        "<span class=\"screen\">Drag to rotate, scroll to zoom.</span>"
      } else {
        "<span class=\"screen\">Drag to zoom in, double-click to reset.</span>"
      }
    ),
    height = if (kind == "cubic") 680 else 480,
    built = TRUE
  )
}

# `ids` are the anchors of the samples, which the results table links to
decon_individual <- function(samples, spectra, raw, dest, ids, view) {
  names(ids) <- samples
  data <- mget(samples, spectra, ifnotfound = list(NULL))
  missing <- vapply(data, is.null, logical(1))
  # About two points per pixel at the width the figures have
  json <- decon_spectrum_json(
    lapply(data[!missing], thin_spectrum, 1200),
    labels = view$labels,
    symbols = view$symbols,
    fit = !isFALSE(view$fit),
    uniscore = isTRUE(view$uniscore)
  )
  figure <- function(title, json, id = NULL) {
    paste0(
      '<figure class="fig"',
      if (length(id)) sprintf(' id="%s"', id),
      '><figcaption><h3>',
      esc(title),
      '</h3></figcaption><div class="kplot" style="height:260px"></div>',
      '<script type="application/json">',
      json,
      "</script></figure>"
    )
  }
  # One unreadable file must not take the other spectra with it
  raw_figure <- function(s) {
    tryCatch(read_raw_figure(s), error = function(e) {
      paste0(
        '<div id="', ids[[s]], '">',
        report_notes(paste0("No raw spectrum available: ", esc(s)), type = "warn"),
        "</div>"
      )
    })
  }
  read_raw_figure <- function(s) {
    d <- process_plot_data(
      result_path = file.path(dest, ms_result_dirname(s)),
      raw = TRUE
    )
    d$mass <- downsample_spectrum(as.data.frame(d$mass), 2500)
    figure(
      paste(s, "– raw m/z"),
      figure_json(spectrum_plot(plot_data = d, raw = TRUE)$x),
      ids[[s]]
    )
  }
  figures <- vapply(
    names(json),
    function(s) {
      deconvoluted <- figure(
        if (length(raw)) paste(s, "– deconvoluted") else s,
        json[[s]],
        if (!s %in% raw) ids[[s]]
      )
      if (s %in% raw) paste0(raw_figure(s), deconvoluted) else deconvoluted
    },
    character(1)
  )
  paste0(
    if (length(figures)) {
      paste0('<div class="grid2">', paste(figures, collapse = "\n"), "</div>")
    },
    if (any(missing)) {
      report_notes(
        paste(
          "No spectrum available:",
          paste0(
            '<span id="', ids[missing], '">', esc(samples[missing]), "</span>",
            collapse = ", "
          )
        ),
        type = "warn"
      )
    }
  )
}
