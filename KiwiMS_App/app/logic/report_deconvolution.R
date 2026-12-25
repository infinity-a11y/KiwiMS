# app/logic/report_deconvolution.R
#
# Content of the Deconvolution report; the report file and its dialog are in
# report.R.

box::use(
  app /
    logic /
    conversion_functions[multiple_spectra],
  app /
    logic /
    deconvolution_functions[
      bin_spectrum,
      decon_failed_samples,
      decon_failure_detail,
      decon_param_rows,
      decon_samples_with_state,
      downsample_spectrum,
      peak_label_marks,
      plate_heatmap,
      process_plot_data,
      process_plot_data_db,
      spectrum_focus_range,
      spectrum_plot,
      summarise_decon_metrics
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
      report_table,
      report_terms,
      report_tiles,
      report_values
    ],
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
# fit statistics; NA for a failed sample.
#' @export
decon_results <- function(db, samples, plate = NULL) {
  done <- decon_samples_with_state(db, samples, "done")
  failed <- intersect(samples, setdiff(decon_failed_samples(db), done))
  if (!length(done)) {
    stop("The run has no deconvoluted sample.")
  }

  peaks <- query(
    db,
    "SELECT sample, mass, intensity FROM peaks WHERE sample IN (%s)",
    done
  )
  fit <- query(
    db,
    "SELECT sample, Key, Value FROM error WHERE sample IN (%s)",
    done
  )
  decon_tables(peaks, fit, samples, done, failed, plate)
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
# and the markers of the peaks, `fit` the mass range with signal only.
#' @export
decon_spectrum_json <- function(
  spectra,
  labels = TRUE,
  symbols = TRUE,
  fit = TRUE
) {
  build <- function(d) {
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
        return(figure_json(build(d)))
      }
      if (is.null(template)) {
        template <<- build(d)
        return(figure_json(template))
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
      figure_json(x)
    },
    character(1)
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
#           (symbols_all). An element looks as its card does.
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
      if (has("summary")) decon_tiles(tab),
      # Stated whatever was selected: without it the other elements would
      # pass for the whole run
      failure_notes(db, res$failed)
    )
  })
  if (has("params")) {
    add("parameters", "Deconvolution parameters", "Parameters", function() {
      report_values(decon_param_rows(params))
    })
  }
  if (has("results") || has("peaks")) {
    add("results", "Sample results", "Sample results", function() {
      paste0(
        if (has("results")) decon_results_table(tab, plate, individual),
        if (has("peaks")) decon_peaks_table(res$peaks)
      )
    })
  }
  if (has("metrics")) {
    add("metrics", "Average metrics", "Average metrics", function() {
      decon_metrics(summarise_decon_metrics(db, done), length(done))
    })
  }
  if (has("plate")) {
    add("plate", "Sample distribution", "Sample distribution", function() {
      counts <- tab[!is.na(tab$n_peaks), c("sample", "n_peaks")]
      report_figure(
        plate_heatmap(plate, counts, res$failed),
        "Detected peaks per sample",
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
      )
    })
  }

  # Spectra are read a few at a time, so the progress moves and Cancel works
  first <- if (overlay) c("spectra", "All spectra") else c("individual", "Individual spectra")
  for (chunk in chunks(needed, 24)) {
    local({
      part <- chunk
      add(first[1], first[2], "Reading the spectra", function() {
        ready <- if (is.null(cached)) list() else cached()
        for (s in part) {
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
          decon_overlay(
            mget(needed, spectra, ifnotfound = list(NULL)),
            kind,
            symbols = view$symbols_all,
            fit = !isFALSE(view$fit)
          )
        })
      })
    }
  }
  raw <- if (has("raw")) decon_raw_samples(individual, dest) else character(0)
  for (chunk in chunks(individual, if (length(raw)) 6 else 24)) {
    local({
      part <- chunk
      add("individual", "Individual spectra", "Individual spectra", function() {
        decon_individual(
          part,
          spectra,
          intersect(part, raw),
          dest,
          spectrum_id(part, individual),
          view
        )
      })
    })
  }
  if (has("terms")) {
    add("terms", "Definitions", "Definitions", function() {
      report_terms(c(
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
      ))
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
    steps = steps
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
  score <- done$uniscore[!is.na(done$uniscore)]
  spread <- range(done$n_peaks)
  none <- sum(done$n_peaks == 0)
  report_tiles(list(
    c(
      "Deconvoluted samples",
      nrow(done),
      if (nrow(done) < nrow(tab)) paste("of", nrow(tab))
    ),
    c(
      "Peaks per sample",
      format(stats::median(done$n_peaks)),
      sprintf("median, range %d – %d", spread[1], spread[2])
    ),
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

# The table the "Show All" spectra have beside them in the app: `rows` of
# summarise_decon_metrics() over n samples
#' @export
decon_metrics <- function(rows, n) {
  if (n == 1) {
    rows$Value <- sub(" ±.*", "", rows$Value)
    return(report_values(rows))
  }
  report_values(rows, sprintf("Mean ± SD of %d samples", n))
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

# The "Show All" figure of the Spectrum card, without its side tables. `colors`
# are named by the samples.
#' @export
decon_overlay <- function(
  data,
  kind,
  colors = NULL,
  symbols = FALSE,
  fit = TRUE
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
    plot_data = data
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
    fit = !isFALSE(view$fit)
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
  raw_figure <- function(s) {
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
