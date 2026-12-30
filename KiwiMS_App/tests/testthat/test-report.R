# Unit tests of the HTML reports (app/logic/report*.R): the pieces every table
# is made of, and the deconvolution report of a small run database.

box::use(
  app/logic/conversion_colors[color_key],
  app/logic/conversion_labels[
    kinetic_symbols_html,
    label_smart_clean,
    parse_log_lines,
  ],
  app/logic/conversion_run[add_hits, summarize_hits],
  app/logic/conversion_units[convert_kinact_ki_units, make_unit_view],
  app/logic/hits_tables[sort_hits_table, transform_hits],
  app/logic/helper_functions[config_badge],
  app/logic/report[
    figure_json, once_per_flush, one_break, report_elements, report_server,
    report_table, write_report
  ],
  app/logic/report_conversion,
  app/logic/report_deconvolution[
    decon_metrics, decon_report, decon_report_elements, decon_results, decon_tiles
  ],
  app/logic/deconvolution_functions[plate_layout, summarise_decon_metrics],
)

test_that("a report table escapes names and lines up its numbers", {
  html <- report_table(data.frame(
    Sample = c("<b>a</b>", "b"),
    Value = c(1.5, 20),
    Missing = c(NA, 3)
  ))
  expect_match(html, "&lt;b&gt;a&lt;/b&gt;", fixed = TRUE)
  expect_match(html, '<td class="n">1.5</td>', fixed = TRUE)
  expect_match(html, '<td class="n">20.0</td>', fixed = TRUE)
  expect_match(html, '<td class="n">–</td>', fixed = TRUE)
  # digits = NA: small concentrations keep their decimals
  html <- report_table(data.frame(Conc = c(0.0285, 1000)), digits = NA)
  expect_match(html, ">0.0285<", fixed = TRUE)
  expect_match(html, ">1000<", fixed = TRUE)
})

test_that("a table cell breaks once at most", {
  breaks <- function(x) lengths(regmatches(x, gregexpr("<wbr>", x, fixed = TRUE)))
  halves <- function(x) {
    regmatches(x, gregexpr("(?<=<span>).*?(?=</span>)", x, perl = TRUE))[[1]]
  }
  long <- c(
    "2026-09-18_MULI+BI-8925_2o5_3min_R1", strrep("N", 90),
    "a & b <c> d with some more words in it", "one two"
  )
  out <- one_break(long)
  expect_equal(unname(breaks(out)), c(1, 1, 1, 0))
  # Nothing of the text is lost, and it is still escaped
  plain <- function(x) gsub("\\s", "", paste(x, collapse = ""))
  for (i in 1:3) {
    expect_equal(plain(halves(out[i])), plain(htmltools::htmlEscape(long[i])))
  }
  # A header is HTML: the subscript stays whole
  head <- one_break("k<sub>obs</sub> lower limit [1/min]", max = 10, html = TRUE)
  expect_equal(unname(breaks(head)), 1)
  expect_match(head, "k<sub>obs</sub>", fixed = TRUE)
})

test_that("kinetic symbols get their subscripts, names do not", {
  expect_equal(
    kinetic_symbols_html("kinact and KI from k_obs of KI-123"),
    "k<sub>inact</sub> and K<sub>I</sub> from k<sub>obs</sub> of KI-123"
  )
})

test_that("a fit warning names its concentration in the unit shown", {
  units <- c(Concentration = "Concentration [μM]", Time = "Time [min]")
  res <- list(Warnings = list(
    list(title = "a", detail = "up to (40 μM; p = 0.4).", conc = list(value = 40, unit = "μM")),
    list(title = "b", detail = "no concentration")
  ))
  view <- make_unit_view(units, conc_unit = "nM", time_unit = "s")
  out <- convert_kinact_ki_units(res, view)$Warnings
  expect_equal(out[[1]]$detail, "up to (40000 nM; p = 0.4).")
  expect_equal(out[[2]]$detail, "no concentration")
})

test_that("names that are numbers are not aligned as numbers", {
  html <- report_table(data.frame(
    Sample = "a", `Cmp Name` = "12", Delta = c("+1.5"), Empty = NA_character_,
    check.names = FALSE
  ))
  expect_match(html, "<td>12</td>", fixed = TRUE)
  expect_match(html, '<td class="n">+1.5</td>', fixed = TRUE)
  expect_match(html, "<td>–</td>", fixed = TRUE)
})

test_that("a warning that stands for several samples counts as several", {
  warn <- function(x) sprintf('<span class="log-warn">⚠ %s</span>', x)
  log <- parse_log_lines(paste(
    "Started", warn("5 sample(s) ignored due to missing hits"),
    warn("Omitted concentrations after filtering"), "├─ 2.5", "└─ 5",
    warn("Something else"), '<span class="log-err">Stopped</span>',
    sep = "<br>"
  ))
  expect_equal(c(log$n_err, log$n_warn, log$n_warn_total), c(1, 3, 8))
  expect_equal(parse_log_lines("")$n_warn_total, 0)
})

test_that("the protocol log keeps its warnings but no other markup", {
  log_html <- environment(report_conversion$conv_report)$log_html
  html <- log_html(paste0(
    'Sample <script>alert(1)</script><br><span class="log-warn">careful</span>',
    '<span onclick="x">y</span>'
  ))
  expect_false(grepl("<script|<span onclick", html))
  expect_match(html, '<span class="log-warn">careful</span>', fixed = TRUE)
  # The rate constants with subscripts, not a name that reads like one
  expect_equal(
    log_html("KI = 2<br>KI ± ≤ 50 %<br>kinact/KI = 1<br>Sample KI-7 of KI"),
    paste0(
      "K<sub>I</sub> = 2\nK<sub>I</sub> ± ≤ 50 %\n",
      "k<sub>inact</sub>/K<sub>I</sub> = 1\nSample KI-7 of KI"
    )
  )
})

# A run database of three deconvoluted samples and a failed one
run_db <- function(file) {
  con <- DBI::dbConnect(RSQLite::SQLite(), file)
  on.exit(DBI::dbDisconnect(con))
  done <- c("s <1>", "s2", "s3")
  mass <- seq(20000, 21000, 10)
  DBI::dbWriteTable(con, "peaks", data.frame(
    mass = 20500, intensity = 100, sample = done
  ))
  DBI::dbWriteTable(con, "mass_data", do.call(rbind, lapply(done, function(s) {
    data.frame(mass = mass, intensity = 100 * exp(-((mass - 20500) / 20)^2) + 1, sample = s)
  })))
  # Fitting errors of 1, 3 and one that is not a number
  DBI::dbWriteTable(con, "error", data.frame(
    Key = "error", Value = c(1, 3, NA), sample = done
  ))
  DBI::dbWriteTable(con, "status", data.frame(
    sample = c(done, "bad"),
    state = c("done", "done", "done", "failed"),
    reason = c(NA, NA, NA, "unidec_error"),
    error_msg = NA_character_
  ))
  DBI::dbWriteTable(con, "run_info", data.frame(started_at = "2026-01-01 10:00:00"))
  c(done, "bad")
}

test_that("the deconvolution report links samples, averages metrics and marks no peaks on overlays", {
  db <- withr::local_tempfile(fileext = ".db")
  samples <- run_db(db)
  rep <- decon_report(
    db, samples, plate_layout(samples, NULL),
    params = data.frame(
      startz = 1, endz = 50, minmz = 700, maxmz = 1100, masslb = 20000,
      massub = 21000, time_start = NA, time_end = NA, peakwindow = 40,
      peakthresh = 0.1, peaknorm = 2, massbins = 1
    ),
    selected = setdiff(decon_report_elements$id, "raw"),
    # One of the three has no spectrum in the report
    individual = samples[1:2]
  )
  html <- lapply(rep$steps, function(s) s$run())
  sections <- vapply(rep$steps, function(s) s$section, "")
  all <- paste(unlist(html), collapse = "")

  # KIWI-137: every link has its target, and only samples with one are links
  targets <- regmatches(all, gregexpr('(?<=href="#)[^"]+', all, perl = TRUE))[[1]]
  expect_length(targets, 2)
  for (id in targets) {
    expect_match(all, sprintf('id="%s"', id), fixed = TRUE)
  }
  expect_match(all, "s &lt;1&gt;</a>", fixed = TRUE)

  # KIWI-136: the missing value is left out of the mean
  metrics <- paste(unlist(html[sections == "metrics"]), collapse = "")
  expect_match(metrics, "2.00 ± 1.41", fixed = TRUE)
  # KIWI-167: and out of the number of samples
  expect_match(metrics, "Mean ± SD of 2 of 3 samples", fixed = TRUE)

  # One sample has no spread
  expect_no_match(paste(unlist(summarise_decon_metrics(db, "s2")), collapse = ""), "±")

  # KIWI-135
  expect_no_match(all, "Main Peak", ignore.case = TRUE)

  # KIWI-138: no visible markers on the overlays, but on the single spectra
  visible_markers <- function(section) {
    json <- unlist(html[sections == section])
    json <- unlist(regmatches(json, gregexpr(
      '(?<=<script type="application/json">).*?(?=</script>)', json, perl = TRUE
    )))
    sum(vapply(json, function(j) {
      traces <- jsonlite::fromJSON(j, simplifyVector = FALSE)$data
      sum(vapply(traces, function(t) {
        grepl("markers", t$mode %||% "") && !isFALSE(t$visible)
      }, NA))
    }, 0))
  }
  expect_equal(visible_markers("spectra"), 0)
  expect_equal(visible_markers("individual"), 2)
})

test_that("a report collapses the advanced deconvolution parameters", {
  params <- data.frame(
    startz = 1, endz = 50, minmz = 700, maxmz = 1100, masslb = 20000,
    massub = 21000, time_start = NA, time_end = NA, peakwindow = 40,
    peakthresh = 0.1, peaknorm = 2, massbins = 1
  )
  # The HTML before the collapsed part, and that part
  shown <- function(params) {
    db <- withr::local_tempfile(fileext = ".db")
    samples <- run_db(db)
    rep <- decon_report(
      db, samples, plate_layout(samples, NULL), params = params,
      selected = "params", individual = character(0)
    )
    html <- paste(unlist(lapply(rep$steps, function(s) s$run())), collapse = "")
    strsplit(html, "<details", fixed = TRUE)[[1]]
  }

  html <- shown(params)
  expect_length(html, 2)
  expect_match(html[1], "Retention Time [min]", fixed = TRUE)
  expect_no_match(html[1], "Sample Rate|Peak Threshold")
  expect_match(html[2], "Sample Rate [Da]", fixed = TRUE)
  expect_match(html[2], "Charge smoothing", fixed = TRUE)
  expect_no_match(html[2], "hanged from")

  params$unidec <- "psfun 1\nmzsig 1.2"
  html <- shown(params)
  expect_match(html[2], "<summary>Advanced parameters</summary>", fixed = TRUE)
  expect_match(html[2], "Lorentzian.*At the UniDec default.*Charge smoothing")

  # Values a base configuration may have set, but the run did not record
  params$unidec <- NULL
  params$conf_file <- "C:/x/native_conf.dat"
  html <- shown(params)
  expect_match(html[2], "native_conf.dat", fixed = TRUE)
  expect_no_match(html[2], "Charge smoothing")

  # The conversion states what the configuration of its spectra has
  conv <- report_conversion$conv_decon_params(list(deconvolution = list(list(
    config = data.frame(startz = "1", endz = "50", zzsig = "2", other = "a b")
  ))))
  expect_equal(conv$values, list(zzsig = 2))
  expect_false("Retention Time [min]" %in% conv$rows$Parameter)
})

test_that("a report states the m/z axis a run really used", {
  db <- withr::local_tempfile(fileext = ".db")
  samples <- run_db(db)
  params <- data.frame(
    startz = 1, endz = 50, minmz = 700, maxmz = 1100, masslb = 20000,
    massub = 21000, time_start = NA, time_end = NA, peakwindow = 40,
    peakthresh = 0.1, peaknorm = 2, massbins = 1, unidec = "zzsig 2"
  )
  # The value a report shows for a parameter
  value <- function(label) {
    rep <- decon_report(
      db, samples, plate_layout(samples, NULL), params = params,
      selected = "params", individual = character(0)
    )
    html <- paste(unlist(lapply(rep$steps, function(s) s$run())), collapse = "")
    html <- sub(paste0(".*<dt>", label, "</dt><dd>"), "", html)
    gsub("<[^>]*>", "", sub("</dd>.*", "", html))
  }
  store <- function(linflag, mzbins) {
    con <- DBI::dbConnect(RSQLite::SQLite(), db)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbWriteTable(con, "config", data.frame(
      sample = "s <1>", key = c("linflag", "mzbins", "zzsig"),
      value = c(linflag, mzbins, "2")
    ), overwrite = TRUE)
  }

  # A run without stored configurations: what was set
  expect_equal(value("m/z axis"), "Nonlinear")
  # Settings at their default, deconvoluted on the even axis of decon_param()
  store("0", "0.02")
  expect_equal(value("m/z axis"), "Linear m/z")
  expect_equal(value("m/z bin size"), "0.02")
  expect_equal(value("Charge smoothing"), "2")
  # A run of Python UniDec, on its own axis
  store("2", "0")
  expect_equal(value("m/z axis"), "Nonlinear")
  expect_equal(value("m/z bin size"), "0")
})

# The JSON of the figures in some HTML, parsed
figures <- function(html) {
  html <- paste(unlist(html), collapse = "")
  json <- regmatches(html, gregexpr(
    '(?<=<script type="application/json">).*?(?=</script>)', html, perl = TRUE
  ))[[1]]
  lapply(json, jsonlite::fromJSON, simplifyVector = FALSE)
}
n_labels <- function(fig) {
  sum(vapply(fig$layout$annotations, function(a) grepl(" Da$", a$text), NA))
}
n_markers <- function(fig) {
  sum(vapply(fig$data, function(t) {
    grepl("markers", t$mode %||% "") && !isFALSE(t$visible)
  }, NA))
}

test_that("the deconvolution report follows the plot settings of the app", {
  db <- withr::local_tempfile(fileext = ".db")
  samples <- run_db(db)
  sections <- function(view) {
    rep <- decon_report(
      db, samples, plate_layout(samples, NULL), params = NULL,
      selected = setdiff(decon_report_elements$id, c("raw", "parameters")),
      individual = samples[1:3], view = view
    )
    html <- lapply(rep$steps, function(s) s$run())
    split(html, vapply(rep$steps, function(s) s$section, ""))
  }
  # The second and third are filled into the figure of the first
  html <- sections(list(labels = FALSE, symbols = FALSE, symbols_all = TRUE))
  single <- figures(html$individual)
  expect_length(single, 3)
  expect_true(all(vapply(single, n_labels, 0) == 0))
  expect_true(all(vapply(single, n_markers, 0) == 0))
  expect_true(any(vapply(figures(html$spectra), n_markers, 0) > 0))

  html <- sections(list(labels = TRUE, symbols = TRUE, symbols_all = FALSE))
  single <- figures(html$individual)
  # Each on its own mass range, unless switched off; SVG in the file
  expect_true(all(vapply(single, function(f) length(f$layout$xaxis$range) == 2, NA)))
  expect_false(any(grepl("scattergl", unlist(html), fixed = TRUE)))
  full <- sections(list(
    labels = TRUE, symbols = TRUE, symbols_all = FALSE, fit = FALSE
  ))
  expect_true(all(vapply(
    figures(full$individual),
    function(f) is.null(f$layout$xaxis$range),
    NA
  )))
  expect_true(all(vapply(single, n_labels, 0) == 1))
  expect_true(all(vapply(single, n_markers, 0) == 1))
})

# What conversion_main.R hands to the report, of three samples without kinetics
conversion_ctx <- function(input = list(), protein = "P") {
  spectrum <- function(mass, intensity) {
    x <- seq(19500, 21500, 5)
    y <- rep(0.5, length(x))
    for (i in seq_along(mass)) y <- y + intensity[i] * exp(-((x - mass[i]) / 8)^2)
    list(
      mass = data.frame(mass = x, intensity = y),
      peaks = data.frame(mass = mass, intensity = intensity)
    )
  }
  result <- list(deconvolution = list(
    S1 = spectrum(c(20000, 20300), c(60, 40)),
    S2 = spectrum(c(20000, 20400, 21000), c(50, 40, 10)),
    S3 = spectrum(20000, 100)
  ))
  samples <- data.frame(
    Sample = names(result$deconvolution), Protein = protein,
    `Compound 1` = c("KI-123", "B", "B"), check.names = FALSE
  )
  proteins <- data.frame(Protein = protein, `Mass 1` = 20000, check.names = FALSE)
  compounds <- data.frame(
    Compound = c("KI-123", "B"), `Mass 1` = c(300, 400), check.names = FALSE
  )
  result <- suppressMessages(add_hits(
    result, samples, proteins, compounds, 3, 2,
    list(sendCustomMessage = function(...) invisible(NULL)), identity
  ))
  result$max_multiples <- 2
  result$hits_summary <- suppressMessages(summarize_hits(result, samples))
  hits <- transform_hits(result$hits_summary)
  hits$truncSample_ID <- label_smart_clean(hits$`Sample ID`)
  hits <- sort_hits_table(hits, character(0))
  key <- color_key(hits, sample_order = unique(hits$`Sample ID`))
  list(
    result_list = result, hits = hits, units = character(0), key = key,
    view = report_conversion$conv_report_view(
      input, hits, character(0), key, result$hits_summary
    ),
    settings = list(peak_tolerance = 3, max_multiples = 2),
    decon_params = report_conversion$conv_decon_params(result),
    protein_table = proteins, compound_table = compounds, sample_table = samples,
    excluded_samples = character(0), log = character(0)
  )
}

test_that("the conversion report follows the settings of the cards", {
  view <- conversion_ctx()$view
  expect_equal(view$stats$metric, "Correct")
  expect_true(view$spectra$cubic)
  expect_false(view$hits$sample_view)

  view <- conversion_ctx(list(
    overview_spectrum_kind = "Planar", stats_show_metric = "Unmatched",
    stats_scatter_groupby = "not a column", hits_per_adduct = "Sample View",
    truncate_names = FALSE
  ))$view
  expect_equal(view$stats$metric, "Unmatched")
  expect_equal(view$stats$scatter_group, conversion_ctx()$view$stats$scatter_group)
  expect_false(view$spectra$cubic)
  expect_false(view$truncate)
  expect_true(view$hits$sample_view)
  # Every column deselected
  expect_length(view$hits$columns, 0)
})

test_that("the conversion report has all protocol figures and the deconvolution", {
  elements <- report_conversion$conv_report_elements
  decon <- elements$id[elements$group == "Deconvolution"]
  expect_length(decon, 5)
  for (input in list(list(), list(hits_per_adduct = "Sample View"))) {
    ctx <- conversion_ctx(input)
    rep <- report_conversion$conv_report(
      ctx,
      setdiff(elements$id, names(report_conversion$conv_report_unavailable(ctx))),
      samples = "S2"
    )
    html <- lapply(rep$steps, function(s) s$run())
    all <- paste(unlist(html), collapse = "")
    sections <- vapply(rep$steps, function(s) s$section, "")

    # KIWI-148: the cards of the Protocol tab
    summary <- unlist(html[sections == "summary"])
    expect_length(gregexpr('class="tile"', summary, fixed = TRUE)[[1]], 11)
    # KIWI-145
    expect_true("deconvolution" %in% sections)
    expect_gte(length(figures(html[sections == "deconvolution"])), 2)
    # KIWI-143: no escaped subscript
    expect_no_match(all, "&lt;/?su[bp]")
  }
})

# A copy of a module's function that sees `values` before the module's own
with_mocked_env <- function(f, values) {
  environment(f) <- list2env(values, parent = environment(f))
  f
}

# ---- KIWI-157: text of opened files -----------------------------------------

test_that("markup in a unit or a protein name does not reach the conversion report", {
  unit <- "Concentration [<img src=x onerror=alert('unit')>]"
  ctx <- conversion_ctx(protein = "P<img src=x onerror=alert('group')>")
  # As an opened result with such a column has it
  ctx$result_list$hits_summary[[unit]] <- 1
  ctx$view$stats[c("scatter_group", "violin_group")] <- unit
  rep <- report_conversion$conv_report(
    ctx,
    setdiff(
      report_conversion$conv_report_elements$id,
      names(report_conversion$conv_report_unavailable(ctx))
    ),
    samples = "S2"
  )
  html <- paste(unlist(lapply(rep$steps, function(s) s$run())), collapse = "")
  # The figures' data is JSON, which nothing parses as HTML
  html <- gsub('(?s)<script type="application/json">.*?</script>', "", html, perl = TRUE)
  expect_match(html, "by concentration [&lt;img src=x", fixed = TRUE)
  expect_match(html, "P&lt;img src=x", fixed = TRUE)
  expect_no_match(html, "<img", fixed = TRUE)
  expect_no_match(html, "&amp;lt;", fixed = TRUE)
})

test_that("the units of the kinetics are escaped in tables and tiles", {
  kinetics <- environment(report_conversion$conv_report)$conv_kinetics
  unit <- "<img src=x>"
  units <- c(Concentration = paste0("Concentration [", unit, "]"), Time = "Time [min]")
  table <- data.frame(kobs = 0.1, kobs_se = 0.01, plateau = 90, row.names = "2")
  kin <- with_mocked_env(kinetics, list(
    proteoform_binding = function(...) NULL,
    key_colors = function(...) c("2" = "#000000"),
    key_symbols = function(...) c("2" = "circle")
  ))(
    list(
      result_list = list(kinetics = list("P + A" = list(
        binding_kobs_result = list(kobs_result_table = table)
      ))),
      unit_view = list(
        source_units = units, units = units, conc_unit = unit, time_unit = "min",
        conc_factor = 1, time_factor = 1, identity = TRUE
      )
    ),
    "P + A"
  )
  html <- environment(report_conversion$conv_report)$conv_kobs_table(kin)
  # A long header is split over two spans
  html <- gsub("</span><wbr><span>", "", html, fixed = TRUE)
  expect_match(html, "Conc. [&lt;img src=x&gt;]", fixed = TRUE)
  expect_no_match(html, "<img", fixed = TRUE)
  # The figures keep the plain label
  expect_equal(kin$units, units)
})

test_that("a figure's data cannot keep its script element open", {
  json <- figure_json(list(data = list(list(name = "<!--<script></script>")), layout = list()))
  expect_no_match(json, "<!--|</script")
  expect_equal(jsonlite::fromJSON(json)$data$name, "<!--<script></script>")
})

test_that("the config badge shows the text of a file as text", {
  html <- as.character(config_badge(
    "err", "1 issue(s)", c("'Sample': <img src=x onerror=alert(1)>", "b & c")
  ))
  expect_no_match(html, "<img", fixed = TRUE)
  expect_match(html, "&lt;img src=x onerror=alert(1)&gt; \u00b7 b &amp; c", fixed = TRUE)
  expect_no_match(as.character(config_badge("ok", "Active")), "config-badge-detail")
})

# ---- KIWI-167, KIWI-168: samples without values ------------------------------

test_that("the average metrics count the samples each mean is made of", {
  fit <- data.frame(
    sample = rep(c("a", "b", "c"), each = 2),
    Value = c(1, 10, 3, NA, NA, NA)
  )
  html <- decon_metrics(fit, 4)
  expect_match(html, "Mean ± SD of 1 to 2 of 4 samples", fixed = TRUE)
  expect_match(html, "(n = 2)</dt><dd>2.00 ± 1.41", fixed = TRUE)
  expect_match(html, "(n = 1)</dt><dd>10.00<", fixed = TRUE)
  html <- decon_metrics(data.frame(sample = c("a", "b"), Value = c(1, 3)), 2)
  expect_match(html, "Mean ± SD of 2 samples", fixed = TRUE)
  expect_no_match(html, "(n = ", fixed = TRUE)
  expect_equal(decon_metrics(fit[0, ], 3), "")
})

test_that("a run with missing tables or rows is still reported", {
  report_of <- function(change) {
    db <- withr::local_tempfile(fileext = ".db")
    samples <- run_db(db)
    con <- DBI::dbConnect(RSQLite::SQLite(), db)
    for (sql in change) DBI::dbExecute(con, sql)
    DBI::dbDisconnect(con)
    rep <- decon_report(
      db, samples, plate_layout(samples, NULL), params = NULL,
      selected = c("summary", "results", "metrics", "peaks", "plate"),
      individual = samples
    )
    list(
      table = decon_results(db, samples)$table,
      html = paste(unlist(lapply(rep$steps, function(s) s$run())), collapse = ""),
      missing = rep$missing()
    )
  }

  # One sample without its rows: listed, the others with their results
  one <- report_of(c(
    "DELETE FROM peaks WHERE sample = 's2'",
    "DELETE FROM error WHERE sample = 's2'",
    "DELETE FROM mass_data WHERE sample = 's2'"
  ))
  expect_equal(one$table$n_peaks, c(1, NA, 1, NA))
  expect_match(one$html, "Samples with incomplete results", fixed = TRUE)
  expect_match(one$html, 'No peak list: <b class="name">s2</b>', fixed = TRUE)
  # A spectrum without peaks is a result
  none <- report_of("DELETE FROM peaks WHERE sample = 's2'")
  expect_equal(none$table$n_peaks, c(1, 0, 1, NA))
  expect_no_match(none$html, "incomplete results")

  tables <- report_of(c("DROP TABLE peaks", "DROP TABLE error"))
  expect_match(tables$html, "No fit statistics: none of the samples", fixed = TRUE)
  expect_match(tables$html, "Deconvoluted samples", fixed = TRUE)
  # KIWI-169
  expect_equal(tables$missing, c("Peak list", "Average metrics"))

  nothing <- report_of(c("DROP TABLE peaks", "DROP TABLE error", "DELETE FROM status"))
  expect_match(nothing$html, "No sample of the run has been deconvoluted", fixed = TRUE)
})

test_that("the key figures of no deconvoluted sample are a message", {
  tab <- data.frame(status = "Failed", n_peaks = NA_integer_, uniscore = NA_real_)
  expect_match(decon_tiles(tab), "No sample")
  tab <- data.frame(status = "Done", n_peaks = NA_integer_, uniscore = NA_real_)
  expect_no_match(decon_tiles(tab), "Peaks per sample|Inf|NA")
})

# ---- KIWI-169: elements without content --------------------------------------

test_that("the conversion report names selected elements it has nothing for", {
  ctx <- conversion_ctx()
  rep <- report_conversion$conv_report(
    ctx, c("summary", "stats_histogram", "kobs", "batch_heatmap_time")
  )
  for (s in rep$steps) s$run()
  expect_equal(rep$missing(), c("k<sub>obs</sub> curve", "Time"))
})

# Creates a report through the dialog's server and returns its file as text
created_report <- function(elements, build, unavailable = function() character(0), marks = NULL) {
  # The dialog stores the author and reads the report's assets by relative path
  withr::local_envvar(LOCALAPPDATA = withr::local_tempdir())
  withr::local_dir(kiwims_app_root())
  file <- NULL
  shiny::testServer(
    function(input, output, session) {
      report_server(
        input, output, session, elements,
        unavailable = unavailable, build = build,
        title = function() "T", filename = function() "r.html"
      )
    },
    {
      for (id in marks) {
        session$setInputs(report_mark = list(id = session$ns(id), on = TRUE))
      }
      session$setInputs(report_generate = 1)
      for (i in 1:20) later::run_now(0.05)
      file <<- paste(readLines(output$report_download, encoding = "UTF-8"), collapse = "\n")
    }
  )
  file
}

test_that("a created report lists the elements it lacks, and has plotly only with a figure", {
  elements <- report_elements(
    list("a", "G", "Element A", NA, TRUE),
    list("b", "G", "Element B", NA, TRUE),
    list("c", "G", "Element C", NA, FALSE),
    list("d", "G", "Element D", NA, TRUE)
  )
  build <- function(html) {
    function(selected, picked) {
      expect_equal(selected, c("a", "b"))
      list(
        kind = "K", meta = c(x = "1"),
        steps = list(list(section = "s", title = "S", label = "L", run = function() html)),
        missing = function() "Element B"
      )
    }
  }
  # C was switched on in its card, D is on by default: only C was asked for
  reasons <- function() c(c = "No wells", d = "No data")
  html <- created_report(elements, build("<p>text</p>"), reasons, marks = "c")
  expect_match(html, "<p>Element B, Element C (No wells).</p>", fixed = TRUE)

  # KIWI-188
  expect_lt(nchar(html), 1e5)
  expect_match(html, "getElementById('print')", fixed = TRUE)
  html <- created_report(elements, build('<div class="kplot"></div>'), reasons)
  expect_gt(nchar(html), 3e6)
})

test_that("a value is computed once per flush of the session", {
  ended <- NULL
  n <- 0
  get <- once_per_flush(
    list(onFlushed = function(f) ended <<- f),
    function() n <<- n + 1
  )
  expect_equal(c(get(), get(), get()), c(1, 1, 1))
  ended()
  expect_equal(get(), 2)
})
