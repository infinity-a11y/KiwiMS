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
  list("params", "Method", "Deconvolution parameters", "The settings of the run", TRUE),
  list("terms", "Method", "Explanation of terms", "How to read the values", TRUE),
  list("planar", "Spectra", "All spectra, planar", "Every sample on the same axes", TRUE),
  list("cubic", "Spectra", "All spectra, cubic", "Every sample in a 3D view", TRUE),
  list("raw", "Spectra", "Raw m/z spectra", "Next to the individual spectra below", FALSE)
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
  peaks <- peaks[order(match(peaks$sample, samples), peaks$mass), ]
  tallest <- stats::ave(peaks$intensity, peaks$sample, FUN = max)
  peaks$relative <- 100 * peaks$intensity / tallest
  fit <- query(
    db,
    "SELECT sample, Key, Value FROM error WHERE sample IN (%s)",
    done
  )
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
thin_spectrum <- function(plot_data, max_points) {
  plot_data$mass <- downsample_spectrum(
    plot_data$mass,
    max_points,
    peaks = plot_data$highlight_peaks$mass
  )
  plot_data
}

# decon_spectrum_json(): The figures of single samples as report JSON ----
# The same figure as spectrum_plot() per sample. It is built once, and only
# the data, the labels and the intensity axis are exchanged for the others,
# which takes about a sixth of the time.
#' @export
decon_spectrum_json <- function(spectra) {
  build <- function(d) spectrum_plot(plot_data = d, show_mass_diff = FALSE)$x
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
      labels <- peak_label_marks(peaks, d$mass$mass)
      x$layout$shapes <- labels$shapes
      x$layout$annotations <- labels$annotations
      top <- max(100, vapply(labels$annotations, function(a) a$y, 0))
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
#' @export
decon_report <- function(
  db,
  samples,
  plate,
  params,
  selected,
  individual = character(0),
  dest = dirname(db),
  cached = NULL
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
      decon_metrics(db, done)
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
            "Samples by well."
          } else {
            "Samples in the order they were processed, not by well."
          },
          if (length(res$failed)) " A cross marks a failed sample."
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
          decon_overlay(mget(needed, spectra, ifnotfound = list(NULL)), kind)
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
          spectrum_id(part, individual)
        )
      })
    })
  }
  if (has("terms")) {
    add("terms", "Explanation of terms", "Explanation of terms", function() {
      report_terms(c(
        "Deconvoluted spectrum" = paste(
          "The measured m/z spectrum converted to the masses of the uncharged",
          "molecules. Intensities are relative to the tallest point."
        ),
        "UniScore" = paste(
          "Overall quality of a deconvolution from 0 to 1. Values close to 1",
          "mean a clean, unambiguous result."
        ),
        "Fitting error" = paste(
          "Squared difference between the measured spectrum and the one rebuilt",
          "from the result. Lower is better. It depends on the signal intensity,",
          "so compare it only between similar samples of one run."
        ),
        if (has("metrics")) {
          c(
            "Iteration count" = paste(
              "Iterations a deconvolution ran until it converged or reached its",
              "limit."
            ),
            "Sigma" = "Width of the peaks assumed in the measured spectrum.",
            "Charge sigma" = paste(
              "Width of the charge-state smoothing: neighbouring charge states",
              "are pushed towards similar intensities."
            ),
            "Beta" = paste(
              "Strength with which ambiguous charge states are suppressed; 0",
              "switches it off."
            ),
            "Point sigma" = paste(
              "Width of the point smoothing: neighbouring data points are pushed",
              "towards the same charge state."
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
    if (none > 0) c("Samples without a peak", none),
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

decon_results_table <- function(tab, plate, individual) {
  id <- spectrum_id(tab$sample, individual)
  out <- data.frame(
    Sample = ifelse(
      is.na(id),
      esc(tab$sample),
      sprintf('<a href="#%s">%s</a>', id, esc(tab$sample))
    ),
    Position = tab$position,
    Status = tab$status,
    Peaks = tab$n_peaks,
    UniScore = tab$uniscore,
    `Fitting Error` = tab$fit_error,
    check.names = FALSE
  )
  names(out)[2] <- if (isTRUE(plate$by_well)) "Well" else "Position"
  if (all(out$Status == "Done")) {
    out$Status <- NULL
  }
  report_table(
    out,
    caption = if (!all(is.na(id))) "Select a sample to see its spectrum.",
    html = "Sample"
  )
}

# The table the "Show All" spectra have beside them in the app
decon_metrics <- function(db, samples) {
  rows <- summarise_decon_metrics(db, samples)
  if (length(samples) == 1) {
    rows$Value <- sub(" ±.*", "", rows$Value)
    return(report_values(rows))
  }
  report_values(rows, sprintf("Mean ± SD of %d samples", length(samples)))
}

decon_peaks_table <- function(peaks) {
  report_table(
    data.frame(
      Sample = peaks$sample,
      `Mass [Da]` = peaks$mass,
      `Intensity [%]` = peaks$relative,
      check.names = FALSE
    ),
    "Detected peaks",
    "Intensity relative to the tallest peak of the sample."
  )
}

# The "Show All" figure of the Spectrum card, without its side tables
decon_overlay <- function(data, kind) {
  data <- data[!vapply(data, is.null, logical(1))]
  if (length(data) < 2) {
    return("")
  }
  n <- length(data)
  plot <- multiple_spectra(
    results_list = NULL,
    samples = names(data),
    cubic = kind == "cubic",
    color_cmp = stats::setNames(sample_colors(n, "light"), names(data)),
    color_variable = "Samples",
    legend_show = n <= 12,
    # The legend names the samples
    labels_show = FALSE,
    # The peaks of a whole run cover its spectra
    symbols_show = FALSE,
    theme = "light",
    plot_data = data
  )
  if (kind == "cubic") {
    # Moved aside for a legend that lies over the scene in the app's cards.
    # Here it stands beside the scene, whose edge would cut the axes off.
    # And as far away for two samples as for many, for the same reason.
    plot$x$layout$scene$camera$center <- list(x = 0, y = -0.05, z = 0.05)
    plot$x$layout$scene$camera$eye <- list(x = 1.13, y = 0.74, z = 1.58)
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
decon_individual <- function(samples, spectra, raw, dest, ids) {
  names(ids) <- samples
  data <- mget(samples, spectra, ifnotfound = list(NULL))
  missing <- vapply(data, is.null, logical(1))
  # About two points per pixel at the width the figures have
  json <- decon_spectrum_json(lapply(data[!missing], thin_spectrum, 1200))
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
