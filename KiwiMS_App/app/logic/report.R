# app/logic/report.R
#
# Standalone HTML reports of the Deconvolution and the Protein Conversion
# results: one file that opens in any browser without KiwiMS or a network
# connection and prints to PDF.
#
# The file is written directly, without pandoc or htmlwidgets. The figures are
# the app's own plotly figures, embedded as JSON next to one copy of plotly.js
# and drawn by app/report/report.js once they are scrolled into view.
#
# This file holds what both reports share: the HTML building blocks, the file
# itself and the report dialog. What goes into a report is in
# report_deconvolution.R and report_conversion.R.

box::use(
  bslib[tooltip],
  htmltools[htmlEscape],
  jsonlite[toJSON],
  shiny,
  shinyWidgets[
    pickerInput,
    pickerOptions,
    progressBar,
    show_toast,
    updateProgressBar
  ],
)

box::use(
  app / logic / helper_functions[get_kiwims_version],
  app / logic / logging[write_log],
  app / logic / unidec_params[changed_values, unidec_labels],
  app / logic / user_settings[read_user_settings, update_user_setting],
)

box::use(
  rlang[`%||%`],
)

# HTML building blocks ----
# All return one HTML string; text is escaped unless the argument says HTML.

#' @export
esc <- function(x) {
  out <- htmlEscape(enc2utf8(as.character(x)))
  out[is.na(x)] <- "–"
  out
}

# one_break(): Text of a table cell or header that breaks once at most ----
# Longer text gets a single place to break, at the separator closest to its
# middle or, without one, in the middle; both halves stay on their line. As
# HTML, e.g. a header with a subscript, it only breaks at a space.
#' @export
one_break <- function(x, max = 20, html = FALSE) {
  vapply(
    enc2utf8(as.character(x)),
    function(s) {
      as_html <- if (html) identity else esc
      n <- nchar(s)
      if (is.na(s) || n <= max) {
        return(as_html(s))
      }
      if (html) {
        tags <- gregexpr("<(su[bp])>.*?</\\1>", s, perl = TRUE)
        plain <- s
        regmatches(plain, tags) <- list(strrep("x", nchar(regmatches(s, tags)[[1]])))
        # Not inside any other tag
        at <- if (grepl("<", plain, fixed = TRUE)) -1 else gregexpr(" ", plain)[[1]]
      } else {
        # Near the middle only; a hyphen may be part of a name ("BI-8925")
        near <- function(pattern) {
          at <- gregexpr(pattern, s, perl = TRUE)[[1]]
          at[at > 0.3 * n & at < 0.7 * n]
        }
        at <- near("[_+/\\s]|[,;.](?![\\d\\s])")
        if (!length(at)) at <- near("-")
        if (!length(at)) at <- n %/% 2
      }
      at <- at[at > 0 & at < n]
      at <- at[which.min(abs(at - n / 2))]
      if (!length(at)) {
        return(s)
      }
      paste0(
        '<span class="two"><span>', as_html(substr(s, 1, at)),
        "</span><wbr><span>", as_html(substr(s, at + 1, n)), "</span></span>"
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# A figure with its title and caption, both HTML. `built` skips plotly_build() for
# figures that already went through it (slim_spectrum()), which is most of the
# time a large overlay takes.
#' @export
report_figure <- function(
  plot,
  title,
  caption = NULL,
  height = 420,
  built = FALSE,
  class = NULL
) {
  if (is.null(plot)) {
    return("")
  }
  if (!built) {
    plot <- plotly::plotly_build(plot)
  }
  # A legend plotly has to scroll is cut off on paper
  legend <- 0
  if (!isFALSE(plot$x$layout$showlegend)) {
    rows <- sum(vapply(
      plot$x$data,
      function(t) !isFALSE(t$showlegend) && !isFALSE(t$visible),
      logical(1)
    ))
    legend <- min(20 * rows + 80, 1200)
    height <- max(height, legend)
  }
  paste0(
    '<figure class="fig ',
    class,
    '"><figcaption><h3>',
    title,
    "</h3>",
    if (length(caption)) paste0("<p>", caption, "</p>"),
    '</figcaption><div class="kplot" data-legend="',
    legend,
    '" style="height:',
    height,
    'px"></div><script type="application/json">',
    figure_json(plot$x),
    "</script></figure>"
  )
}

# svg_traces(): The 2D WebGL traces of a figure as SVG, for files ----
# A browser holds 16 WebGL canvases per page and an overlay takes three; as SVG
# a line of this size draws well enough. A file also lacks the app's webgl.js,
# which puts the lines behind the markers.
#' @export
svg_traces <- function(data) {
  lapply(data, function(trace) {
    if (identical(trace$type, "scattergl")) {
      trace$type <- "scatter"
    }
    trace
  })
}

# figure_json(): Data and layout of a built plotly figure for the report ----
#' @export
figure_json <- function(x) {
  data <- lapply(unname(svg_traces(x$data)), function(trace) {
    trace[setdiff(names(trace), "frame")]
  })
  layout <- x$layout
  # Only the app switches between the views it holds
  layout$meta <- NULL
  layout$width <- NULL
  layout$height <- NULL
  to_json(list(data = data, layout = layout))
}

# Seven significant digits hold a mass to 0.01 Da. "</" would end the script
# element the JSON sits in, and "<!--" would keep it from ending.
to_json <- function(x) {
  json <- toJSON(
    x,
    digits = I(7),
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    force = TRUE
  )
  json <- gsub("</", "<\\/", json, fixed = TRUE)
  gsub("<!", "\\u003c!", json, fixed = TRUE)
}

# A table of a data frame. Numeric columns are rounded to `digits` decimals (one
# number, or one per column) and right-aligned; columns named in `html` are
# passed through as HTML. `title`, `caption` and `labels`, the column headers,
# are HTML; `wide` gives the table a landscape page and `even` its columns the
# same widths in every table that has it.
#' @export
report_table <- function(
  df,
  title = NULL,
  caption = NULL,
  html = character(0),
  labels = esc(names(df)),
  digits = 2,
  wide = FALSE,
  even = FALSE
) {
  if (is.null(df) || !nrow(df)) {
    return("")
  }
  # Right-aligned: numbers, also as text with gaps, but no names, which may
  # be numbers too
  numeric <- vapply(df, is.numeric, logical(1)) |
    (seq_along(df) > 1 & !names(df) %in% c("Protein", "Cmp Name") & vapply(
      df,
      function(v) {
        any(!is.na(v) & nzchar(v)) &&
          all(is.na(v) | grepl("^([+-]?[0-9.,]+|N/A|)$", v))
      },
      logical(1)
    ))
  digits <- rep_len(digits, ncol(df))
  cells <- lapply(seq_along(df), function(i) {
    v <- df[[i]]
    if (is.numeric(v)) {
      # The same number of decimals in the whole column, so the points line up,
      # or, with NA, as many as each value has
      ifelse(
        is.na(v),
        "–",
        if (is.na(digits[i])) {
          vapply(v, format, "", digits = 6, scientific = FALSE)
        } else {
          format(round(v, digits[i]), scientific = FALSE, trim = TRUE, digits = 15)
        }
      )
    } else if (names(df)[i] %in% html) {
      v
    } else {
      one_break(v)
    }
  })
  right <- ifelse(numeric, ' class="n"', "")
  cells <- Map(function(v, cls) paste0("<td", cls, ">", v, "</td>"), cells, right)
  sortable <- nrow(df) > 10

  paste0(
    '<div class="table-block',
    if (wide) " wide",
    if (even) " even",
    '">',
    if (length(title)) paste0("<h3>", title, "</h3>"),
    if (length(caption)) paste0("<p>", caption, "</p>"),
    '<div class="table-scroll"><table',
    if (sortable) ' class="sortable"',
    "><thead><tr>",
    paste0(
      "<th", right, ">", one_break(labels, 10, html = TRUE), "</th>",
      collapse = ""
    ),
    "</tr></thead><tbody>",
    paste0("<tr>", do.call(paste0, unname(cells)), "</tr>", collapse = "\n"),
    "</tbody></table></div></div>"
  )
}

# Two-column list of settings: data.frame(Parameter, Value)
#' @export
report_values <- function(rows, title = NULL) {
  if (is.null(rows) || !nrow(rows)) {
    return("")
  }
  paste0(
    '<div class="values">',
    if (length(title)) paste0("<h3>", esc(title), "</h3>"),
    "<dl>",
    paste0(
      "<div><dt>", esc(rows$Parameter), "</dt><dd>", one_break(rows$Value), "</dd></div>",
      collapse = ""
    ),
    "</dl></div>"
  )
}

# report_params(): The deconvolution parameters ----
# Those the start form locks behind "Edit advanced settings" are collapsed;
# report.js opens them for print.
#
# rows:   decon_param_rows() without the further UniDec parameters.
# values: these, a named list of those known.
#' @export
report_params <- function(rows, values, title = NULL) {
  if (is.null(rows) || !nrow(rows)) {
    return("")
  }
  basic <- rows$Parameter %in% c(
    "Charge State [z]",
    "Deconvolution Range [m/z]",
    "Mass Range [Da]",
    "Retention Time [min]"
  )
  unidec <- function(values, title) {
    shown <- unidec_labels(values, all = TRUE)
    report_values(data.frame(Parameter = names(shown), Value = unname(shown)), title)
  }
  changed <- changed_values(values)
  paste0(
    report_values(rows[basic, ], title),
    '<details class="advanced"><summary>Advanced parameters</summary>',
    report_values(rows[!basic, ]),
    unidec(changed, "Changed from the UniDec default"),
    unidec(values[setdiff(names(values), names(changed))], "At the UniDec default"),
    "</details>"
  )
}

# Key figures: a list of c(label, value, note), the note optional; HTML
#' @export
report_tiles <- function(tiles) {
  tiles <- Filter(length, tiles)
  n <- length(tiles)
  columns <- if (n %in% c(3, 5, 6, 9)) 3 else min(n, 4)
  # The last tile fills its row, also where four columns become two
  last <- function(columns) columns - (n - 1) %% columns
  paste0(
    '<div class="tiles', if (columns == 4) " four",
    '" style="--columns:', columns, ";--last:", last(columns), ";--last2:", last(2), '">',
    paste0(
      vapply(
        tiles,
        function(t) {
          paste0(
            '<div class="tile"><span>', t[1], "</span><strong>", t[2], "</strong>",
            if (length(t) > 2 && nzchar(t[3])) paste0("<small>", t[3], "</small>"),
            "</div>"
          )
        },
        character(1)
      ),
      collapse = ""
    ),
    "</div>"
  )
}

# What the reader has to know to judge the results; `items` are HTML
#' @export
report_notes <- function(items, title = NULL, type = c("info", "warn")) {
  items <- unlist(items)
  if (!length(items)) {
    return("")
  }
  paste0(
    '<div class="notes ', match.arg(type), '">',
    if (length(title)) paste0("<h3>", title, "</h3>"),
    if (length(items) == 1) {
      paste0("<p>", items, "</p>")
    } else {
      paste0("<ul>", paste0("<li>", items, "</li>", collapse = ""), "</ul>")
    },
    "</div>"
  )
}

# Terms used in the report: named character, the names are the terms (HTML)
#' @export
report_terms <- function(terms) {
  paste0(
    '<dl class="terms">',
    paste0("<dt>", names(terms), "</dt><dd>", terms, "</dd>", collapse = ""),
    "</dl>"
  )
}

# write_report(): The report file ----
# `sections` is a list of list(id, title, html), in the order of the report;
# `meta` a named character of the facts under the title.
#' @export
write_report <- function(file, kind, title, description, meta, sections) {
  sections <- Filter(function(s) any(nzchar(s$html)), sections)
  asset <- function(name) {
    paste(
      readLines(file.path("app", "report", name), encoding = "UTF-8", warn = FALSE),
      collapse = "\n"
    )
  }
  logo <- paste(readLines("app/static/logo.svg", warn = FALSE), collapse = "")
  version <- get_kiwims_version()["version"]

  con <- file(file, "wb")
  on.exit(close(con))
  put <- function(...) {
    writeBin(charToRaw(enc2utf8(paste0(..., collapse = "\n"))), con)
  }

  put(
    '<!DOCTYPE html>\n<html lang="en"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    '<meta name="generator" content="KiwiMS ', version, '">',
    "<title>", esc(title), "</title><style>", asset("report.css"),
    "</style></head><body>",
    '<header class="cover"><div class="brand">', logo, "<b>KiwiMS</b><span>",
    esc(kind), '</span><button type="button" id="print">Print / Save as PDF',
    "</button></div><h1>", esc(title), "</h1>",
    if (nzchar(description)) {
      paste0('<p class="description">', gsub("\n", "<br>", esc(description)), "</p>")
    },
    '<dl class="meta">',
    paste0(
      "<div><dt>", esc(names(meta)), "</dt><dd>", esc(meta), "</dd></div>",
      collapse = ""
    ),
    "</dl></header>",
    "<noscript><p class=\"notes warn\">The figures require JavaScript, which is ",
    "disabled in this browser.</p></noscript>",
    '<div class="page"><nav><ol>',
    paste0(
      vapply(
        sections,
        function(s) paste0('<li><a href="#', s$id, '">', esc(s$title), "</a></li>"),
        character(1)
      ),
      collapse = ""
    ),
    "</ol></nav><main>"
  )
  for (s in sections) {
    put('<section id="', s$id, '"><h2>', esc(s$title), "</h2>")
    for (part in s$html) {
      put(part)
    }
    put("</section>")
  }
  put(
    "</main></div><footer>Created with KiwiMS ", version, "</footer>\n<script>"
  )
  # As raw bytes: any string operation on these 3.5 MB takes longer than the
  # rest of the file. A report of tables only does without them.
  has_figure <- function(s) any(grepl('class="kplot"', s$html, fixed = TRUE))
  if (any(vapply(sections, has_figure, NA))) {
    bundle <- file.path(
      find.package("plotly"),
      "htmlwidgets", "lib", "plotlyjs", "plotly-latest.min.js"
    )
    writeBin(readBin(bundle, "raw", file.size(bundle)), con)
  }
  put("</script>\n<script>", asset("report.js"), "</script></body></html>")
  invisible(file)
}

# Report elements and their marks ----
# What a report offers is a data frame of elements - id, group, label, hint and
# default (included or not); label and hint are HTML. The id is the one the element's card uses for its
# export buttons, which is how the header toggle finds it. The marks, i.e. which
# elements are included, are kept per session, so a panel drawn again shows its
# toggles as they were set.

mark_store <- function(session = shiny$getDefaultReactiveDomain()) {
  if (is.null(session)) {
    return(NULL)
  }
  if (is.null(session$userData$report_marks)) {
    session$userData$report_marks <- new.env(parent = emptyenv())
  }
  session$userData$report_marks
}

#' @export
report_elements <- function(...) {
  rows <- lapply(list(...), function(x) {
    data.frame(
      id = x[[1]],
      group = x[[2]],
      label = x[[3]],
      hint = x[[4]],
      default = x[[5]]
    )
  })
  do.call(rbind, rows)
}

# The toggle of a card header that includes the card in the report. NULL when
# the reports do not know the element.
#' @export
report_toggle <- function(ns, id, label = NULL) {
  on <- mark_store()[[ns(id)]]
  if (is.null(on)) {
    return(NULL)
  }
  bslib::tooltip(
    shiny$tags$button(
      type = "button",
      class = paste(
        "btn report-toggle",
        if (is.null(label)) "icon-button" else "btn-default btn-sm"
      ),
      `data-report` = ns(id),
      `data-ns` = ns(""),
      `aria-pressed` = tolower(on),
      `aria-label` = "Include in report",
      shiny$icon("file-circle-check"),
      shiny$icon("file-circle-xmark"),
      label
    ),
    "Include in Report",
    placement = "top"
  )
}

# report_parts(): Which selected elements ended up without content ----
# The steps of a report pass what they built for an element through part(),
# which hands it on; `where` names the protein or complex it belongs to, if the
# report has several. missing() then gives the labels (HTML) of the selected
# elements that have nothing to show, whether they came out empty or no step
# built them.
#' @export
report_parts <- function(elements, selected) {
  built <- character(0)
  empty <- character(0)
  label <- function(id) elements$label[match(id, elements$id)]
  list(
    part = function(id, html, where = NULL) {
      html <- paste(html, collapse = "\n")
      built <<- c(built, id)
      if (!nzchar(html) && id %in% selected) {
        empty <<- c(
          empty,
          paste0(label(id), if (length(where)) paste0(" (", esc(where), ")"))
        )
      }
      html
    },
    missing = function() unique(c(empty, label(setdiff(selected, built))))
  )
}

# The note on them, so an omission does not read as a result
#' @export
missing_note <- function(missing) {
  if (!length(missing)) {
    return("")
  }
  write_log(
    paste(
      "Selected report elements without content:",
      gsub("<[^>]+>", "", paste(missing, collapse = ", "))
    ),
    level = "WARN"
  )
  report_notes(
    paste0(paste(missing, collapse = ", "), "."),
    "Selected for this report, but without content",
    "warn"
  )
}

# once_per_flush(): Compute a value once per interaction ----
# A click asks for the same context several times within one flush of the
# session; the value is dropped when that flush ends.
#' @export
once_per_flush <- function(session, compute) {
  value <- NULL
  function() {
    if (is.null(value)) {
      value <<- compute()
      session$onFlushed(function() value <<- NULL)
    }
    value
  }
}

# report_server(): The report dialog of a module ----
# Called inside the server function of a module, whose namespace its inputs use.
#
# elements:    report_elements() data frame.
# picks:       function returning the lists of the dialog that choose samples or
#              complexes: named list(<name> = list(label, choices, default)).
#              `default` are the choices included unless marked otherwise.
# unavailable: function returning named reasons why elements cannot be included.
# build:       function(selected, picked) returning list(kind, meta, steps,
#              missing); each step is list(section, title, label, run) and run()
#              returns HTML; missing is that of report_parts().
#              Called once as the report starts, so it takes what it needs from
#              the reactives then: the steps run later, outside any observer.
# title:       function returning the suggested title.
# filename:    function returning the file name.
#
# Returns list(open = function(), pick_toggle = function(name, value)).
#' @export
report_server <- function(
  input,
  output,
  session,
  elements,
  picks = function() list(),
  unavailable = function() character(0),
  build,
  title,
  filename
) {
  ns <- session$ns
  marks <- mark_store(session)
  for (i in seq_len(nrow(elements))) {
    marks[[ns(elements$id[i])]] <- elements$default[i]
  }
  # Toggles of single samples, drawn again when the dialog changed the choice
  picks_changed <- shiny$reactiveVal(0)
  pick_key <- function(name, value) ns(paste0("pick:", name, ":", value))
  picked_now <- function(name, pick) {
    is_in <- vapply(
      pick$choices,
      function(v) marks[[pick_key(name, v)]] %||% (v %in% pick$default),
      logical(1)
    )
    unname(pick$choices[is_in])
  }

  # The run in progress; a new one or Cancel replaces the token, which ends it
  current <- new.env(parent = emptyenv())
  current$file <- NULL
  set_state <- function(state) {
    session$sendCustomMessage(
      "kiwi-report-state",
      list(dialog = ns("report_dialog"), state = state)
    )
  }

  shiny$observeEvent(input$report_mark, {
    id <- input$report_mark$id
    # Only what the server offered can be marked
    if (is.character(id) && startsWith(id, ns("")) && nchar(id) < 1000) {
      marks[[id]] <- isTRUE(input$report_mark$on)
    }
  })

  open <- function() {
    shiny$isolate({
      current$token <- NULL
      reasons <- unavailable()
      pick_lists <- picks()
      shiny$showModal(shiny$div(
        class = "report-modal",
        shiny$modalDialog(
          title = "Create Report",
          easyClose = FALSE,
          shiny$div(
            id = ns("report_dialog"),
            class = "report-dialog",
            `data-state` = "options",
            shiny$div(
              `data-show` = "options",
              shiny$div(
                class = "report-fields",
                shiny$textInput(ns("report_title"), "Title", title()),
                shiny$textInput(
                  ns("report_author"),
                  "Author",
                  read_user_settings()$report_author %||% ""
                ),
                shiny$textAreaInput(
                  ns("report_description"),
                  "Description",
                  rows = 2,
                  placeholder = "Optional, shown below the title"
                )
              ),
              element_choices(
                ns,
                elements,
                marks,
                reasons,
                lapply(names(pick_lists), function(name) {
                  pick <- pick_lists[[name]]
                  shiny$tags$fieldset(
                    class = "report-pick",
                    shiny$tags$legend(shiny$div(class = "report-choice", pick$label)),
                    pickerInput(
                      ns(paste0("report_pick_", name)),
                      NULL,
                      choices = pick$choices,
                      selected = picked_now(name, pick),
                      multiple = TRUE,
                      options = pickerOptions(
                        actionsBox = TRUE,
                        liveSearch = length(pick$choices) > 10,
                        selectedTextFormat = "count > 2",
                        countSelectedText = "{0} of {1} selected",
                        noneSelectedText = "None",
                        size = 8
                      )
                    )
                  )
                })
              )
            ),
            shiny$div(
              class = "report-progress",
              `data-show` = "running",
              progressBar(
                ns("report_progress"),
                value = 0,
                title = "Preparing ...",
                display_pct = TRUE
              )
            ),
            shiny$div(
              class = "report-done",
              `data-show` = "done",
              shiny$icon("circle-check"),
              shiny$div(
                shiny$tags$b("Report created."),
                shiny$tags$p(
                  "Save it to keep it, or open it in the browser. ",
                  "PDF export: ",
                  shiny$tags$b("Print / Save as PDF"),
                  "in the opened report."
                )
              )
            )
          ),
          # data-show: the state of the dialog a button belongs to
          footer = shiny$tagList(
            footer_button("options", shiny$modalButton("Dismiss")),
            footer_button(
              "options",
              shiny$actionButton(
                ns("report_generate"),
                "Create",
                class = "btn-primary",
                `data-hold` = "report"
              )
            ),
            footer_button(
              "running",
              # The step being run ends first; released by set_state()
              shiny$actionButton(
                ns("report_cancel"),
                "Cancel",
                `data-hold` = "report",
                `data-hold-wait` = NA
              )
            ),
            footer_button("done", shiny$modalButton("Close")),
            footer_button(
              "done",
              # A download does not count as busy; released once it is ready
              shiny$downloadButton(
                ns("report_download"),
                "Save",
                icon = NULL,
                `data-hold` = "report",
                `data-hold-wait` = NA
              )
            ),
            footer_button(
              "done",
              shiny$actionButton(
                ns("report_open"),
                "Open",
                class = "btn-primary",
                `data-hold` = "report"
              )
            )
          )
        )
      ))
    })
  }

  # Feedback on Save and Open, as the exports of the cards give it
  file_toast <- function(title) {
    show_toast(
      title,
      type = "info",
      timer = 3000,
      timerProgressBar = TRUE,
      session = session
    )
  }
  # The finished file, or a message and a stop if it is gone
  need_file <- function() {
    if (is.null(current$file) || !file.exists(current$file)) {
      show_toast(
        "Report not found",
        text = "The file is no longer available. Create the report again.",
        type = "error",
        timer = 6000,
        session = session
      )
      shiny$req(FALSE)
    }
    current$file
  }

  output$report_download <- shiny$downloadHandler(
    filename = function() filename(),
    content = function(file) {
      on.exit(session$sendCustomMessage(
        "kiwi-hold",
        list(name = "report", off = TRUE)
      ))
      from <- need_file()
      file_toast("Saving report")
      file.copy(from, file, overwrite = TRUE)
    },
    contentType = "text/html"
  )
  shiny$outputOptions(output, "report_download", suspendWhenHidden = FALSE)

  shiny$observeEvent(input$report_open, {
    file <- need_file()
    file_toast("Opening report")
    utils::browseURL(file)
  })

  shiny$observeEvent(input$report_cancel, {
    current$token <- NULL
    set_state("options")
    write_log("Report cancelled")
  })

  shiny$observeEvent(input$report_generate, {
    pick_lists <- picks()
    picked <- lapply(
      stats::setNames(names(pick_lists), names(pick_lists)),
      function(name) {
        choices <- unname(pick_lists[[name]]$choices)
        chosen <- choices[choices %in% input[[paste0("report_pick_", name)]]]
        for (v in choices) {
          marks[[pick_key(name, v)]] <- v %in% chosen
        }
        chosen
      }
    )
    picks_changed(picks_changed() + 1)
    is_on <- vapply(elements$id, function(id) isTRUE(marks[[ns(id)]]), logical(1))
    reasons <- unavailable()
    selected <- setdiff(elements$id[is_on], names(reasons))
    # Marked in a card header, as they are not by default, but impossible here
    dropped <- elements[
      is_on & !elements$default & elements$id %in% names(reasons),
    ]

    if (!length(selected) && !length(unlist(picked))) {
      show_toast(
        "No element selected",
        text = "Select at least one element for the report.",
        type = "warning"
      )
      return()
    }

    author <- trimws(input$report_author %||% "")
    if (!identical(author, read_user_settings()$report_author %||% "")) {
      # Remembered for the next report; this one is made without it as well
      try(update_user_setting("report_author", author), silent = TRUE)
    }
    report_title <- trimws(input$report_title %||% "")
    if (!nzchar(report_title)) {
      report_title <- title()
    }
    description <- trimws(input$report_description %||% "")

    token <- new.env()
    current$token <- token
    set_state("running")
    started <- Sys.time()

    report <- tryCatch(build(selected, picked), error = identity)
    if (inherits(report, "error")) {
      current$token <- NULL
      set_state("options")
      write_log(paste("Report failed:", conditionMessage(report)), level = "ERROR")
      show_toast(
        "Report failed",
        text = "The results could not be read. See the session log for details.",
        type = "error",
        timer = 6000
      )
      return()
    }

    # Known once the other steps ran; shown with the first section
    first <- report$steps[[1]]
    first$label <- "Checking the report"
    first$run <- function() {
      missing_note(c(
        report$missing(),
        if (nrow(dropped)) sprintf("%s (%s)", dropped$label, reasons[dropped$id])
      ))
    }

    run_steps(
      c(report$steps, list(first)),
      active = function() {
        identical(current$token, token) && !session$isClosed()
      },
      progress = function(value, label) {
        updateProgressBar(
          session,
          id = ns("report_progress"),
          value = value,
          # Set as HTML by the progress bar
          title = esc(label)
        )
        # Nothing to cancel any more: blocked until the file is there, see
        # "kiwi-report-state"
        if (value == 100) {
          session$sendCustomMessage(
            "kiwi-hold",
            list(name = "report", wait = TRUE)
          )
        }
      },
      done = function(sections, failed) {
        file <- tempfile("KiwiMS_report_", fileext = ".html")
        result <- tryCatch(
          write_report(
            file,
            kind = report$kind,
            title = report_title,
            description = description,
            meta = c(
              if (nzchar(author)) c(Author = author),
              Created = format(Sys.time(), "%Y-%m-%d %H:%M"),
              report$meta
            ),
            sections = sections
          ),
          error = identity
        )
        current$token <- NULL
        if (inherits(result, "error")) {
          set_state("options")
          write_log(
            paste("Report not written:", conditionMessage(result)),
            level = "ERROR"
          )
          # The session is passed in: a later() callback has no reactive
          # domain of its own, and show_toast() would fail without one
          show_toast(
            "Report failed",
            "The file could not be written. See the session log for details.",
            type = "error",
            session = session
          )
          return()
        }
        if (!is.null(current$file)) {
          unlink(current$file)
        }
        current$file <- file
        write_log(sprintf(
          "Report created in %.1f s (%.1f MB)",
          as.numeric(difftime(Sys.time(), started, units = "secs")),
          file.size(file) / 1e6
        ))
        set_state("done")
        if (length(failed)) {
          show_toast(
            "Report incomplete",
            text = paste("Elements not created:", paste(failed, collapse = ", ")),
            type = "warning",
            timer = 8000,
            session = session
          )
        }
      }
    )
  })

  list(
    open = open,
    # The header toggle of one sample, for renderUI()
    pick_toggle = function(name, value, default = FALSE) {
      picks_changed()
      key <- paste0("pick:", name, ":", value)
      if (is.null(marks[[ns(key)]])) {
        marks[[ns(key)]] <- default
      }
      report_toggle(ns, key)
    }
  )
}

# A button of the dialog footer, shown in one state of the dialog
footer_button <- function(state, button) {
  shiny$div(`data-show` = state, button)
}

# The elements as check boxes, by group. They and the toggles of the card
# headers set the same mark (static/js/report.js). One line each; what an
# element shows, or why it cannot be included, is in its tooltip. `picks` are
# further cells after the groups.
element_choices <- function(ns, elements, marks, reasons, picks = NULL) {
  groups <- unique(elements$group)
  shiny$div(
    class = "report-elements",
    lapply(groups, function(group) {
      rows <- elements[elements$group == group, ]
      usable <- setdiff(rows$id, names(reasons))
      marked <- vapply(usable, function(id) isTRUE(marks[[ns(id)]]), TRUE)
      shiny$tags$fieldset(
        # Ticks or clears the whole group; report.js keeps it up to date
        shiny$tags$legend(shiny$tags$label(
          class = "report-choice",
          shiny$tags$input(
            type = "checkbox",
            class = "report-check-all",
            `aria-label` = paste("All of", group),
            checked = if (length(usable) && all(marked)) NA,
            disabled = if (!length(usable)) NA
          ),
          group
        )),
        lapply(seq_len(nrow(rows)), function(i) {
          id <- rows$id[i]
          off <- id %in% names(reasons)
          hint <- if (off) reasons[[id]] else rows$hint[i]
          choice <- shiny$tags$label(
            class = if (off) "report-choice off" else "report-choice",
            tabindex = "-1", # the check box is the tab stop
            shiny$tags$input(
              type = "checkbox",
              class = "report-check",
              `data-report` = ns(id),
              `data-ns` = ns(""),
              checked = if (!off && isTRUE(marks[[ns(id)]])) NA,
              disabled = if (off) NA
            ),
            shiny$span(shiny$HTML(rows$label[i]))
          )
          if (is.na(hint)) {
            choice
          } else {
            tooltip(choice, shiny$HTML(hint), placement = "top")
          }
        })
      )
    }),
    picks
  )
}

# run_steps(): Build the parts of a report one after the other ----
# Each step runs on its own turn of the event loop, so the session stays
# connected, the progress is shown and Cancel is heard in between. A step that
# fails leaves a note in its place and the rest of the report intact.
#' @export
run_steps <- function(steps, active, progress, done) {
  sections <- list()
  failed <- character(0)
  i <- 0

  advance <- function() {
    if (!active()) {
      return(invisible())
    }
    if (i == length(steps)) {
      progress(100, "Writing the file ...")
      return(later::later(function() if (active()) done(sections, failed), 0))
    }
    i <<- i + 1
    step <- steps[[i]]
    # Announced a turn ahead, so the browser shows what is being worked on
    progress(round(100 * (i - 1) / length(steps)), step$label)
    later::later(
      function() {
        if (!active()) {
          return(invisible())
        }
        html <- tryCatch(
          shiny$isolate(step$run()),
          error = function(e) {
            write_log(
              paste0("Report element '", step$label, "': ", conditionMessage(e)),
              level = "WARN"
            )
            failed <<- c(failed, step$label)
            report_notes(
              paste0(esc(step$label), " could not be created."),
              type = "warn"
            )
          }
        )
        id <- step$section
        sections[[id]] <<- list(
          id = id,
          title = step$title,
          html = c(sections[[id]]$html, html)
        )
        advance()
      },
      0
    )
  }
  advance()
}
