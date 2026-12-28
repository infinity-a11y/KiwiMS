# app/logic/campaign_viewer.R
#
# The 3D viewers of a campaign: their legend, their options and their export.
#
# A campaign draws two things in NGL -- a target's protein structure and a
# library compound's conformer -- and both want the same furniture around
# them: a legend saying what the colours mean, a switch to let the scene
# turn by itself, and a way to get the picture out. This module owns that
# furniture so the two viewers cannot drift apart, and so campaign_main.R
# stays a wiring diagram rather than a graphics library.
#
# Why the export is not setup_plot_dl(): that function is plotly all the way
# down -- it rebuilds the figure in R, walks p$x$data and hands plotly JSON
# to the browser. An NGL scene exists only as pixels in a WebGL context, so
# the two formats it can honestly produce are a raster of exactly what is on
# screen and the interactive widget itself. The option names, the ids and
# the popover are kept identical to plot_dl_popover() so the two menus read
# as one feature.
#
# Why there is no SVG: SVG is a list of shapes, and a rendered 3D scene is
# not one. Every SVG a WebGL viewer offers is a bitmap in an SVG wrapper --
# the same pixels, four times the bytes and a format that lies about what it
# contains. PNG at high quality says the same thing honestly.

box::use(
  bslib,
  htmlwidgets[prependContent],
  shiny,
)

box::use(
  app / logic / plot_download[export_bg_color, export_popover,
                              save_widget_selfcontained],
  app / logic / campaign_structure[residue_colors, residue_label],
  rlang[`%||%`],
)

# The background the viewer is drawn on in the app.
#
# Not black any more, and not quite "transparent" either: NGL paints the
# canvas with this colour through an inline style, and fogs distant atoms
# towards it. The stylesheet overrides that inline background so the card
# itself shows through (see _campaign.scss), which leaves this colour doing
# the one job it still has -- matching the fog to what is actually behind
# the canvas. --kiwi-surface-solid is that card colour with the gradient
# already composited in, which is why the token exists.
#' @export
VIEWER_BACKGROUND <- "#B3B8B9"

# PNG scale factors of the Quality options, matching the ladder the plot
# exports use.
QUALITY_SCALE <- c(low = 1, normal = 2, high = 4)

# structure_dl_popover(): the export menu of a 3D viewer ----
#' @export
structure_dl_popover <- function(ns, prefix) {
  choice <- function(id, label, choices, selected) {
    shiny$radioButtons(
      ns(paste0(prefix, id)),
      label = label, choices = choices, selected = selected, inline = TRUE
    )
  }
  export_popover(
    "Export Structure",
    options = shiny$tagList(
      choice("_dl_theme", "Theme",
             c("Light" = "light", "Dark" = "dark"), "light"),
      bslib$input_switch(
        ns(paste0(prefix, "_dl_transparent")), "Transparent Background"
      ),
      choice("_dl_quality", "Quality (PNG)",
             c("Low" = "low", "Normal" = "normal", "High" = "high"), "normal")
    ),
    shiny$downloadButton(
      ns(paste0("dl_", prefix, "_html")), "HTML", class = "btn-sm"
    ),
    shiny$actionButton(
      ns(paste0("dl_", prefix, "_png")), "PNG", class = "btn-sm"
    )
  )
}

# legend_group(): one titled block of swatches ----
#' @export
legend_group <- function(title, entries) {
  if (!length(entries)) {
    return(NULL)
  }
  list(title = title, entries = unname(entries))
}

# residue_legend(): the ticked residue classes and their fixed colours ----
#' @export
residue_legend <- function(codes, theme = "light") {
  codes <- as.character(codes)
  if (!length(codes)) {
    return(NULL)
  }
  cols <- residue_colors(theme)
  legend_group("Residues", lapply(codes, function(code) {
    list(label = residue_label(code), color = unname(cols[[code]]))
  }))
}

# scheme_legend(): what the browser reported NGL's colour scheme is doing ----
#
# Read from the viewer rather than written down here. NGL decides a chain's
# colour from its own cyclic palette and a B-factor's from the range the
# file happens to carry; a table in R would be a guess that goes stale the
# first time either changes. The widget samples the colours NGL actually
# gave the atoms and sends them back, so the legend cannot disagree with the
# picture it sits on.
#' @export
scheme_legend <- function(reported) {
  if (is.null(reported) || !length(reported$entries)) {
    return(NULL)
  }
  entries <- lapply(reported$entries, function(e) {
    list(label = as.character(e$label %||% ""),
         color = as.character(e$color %||% "#000000"))
  })
  legend_group(as.character(reported$title %||% "Colour"), entries)
}

# viewer_legend_ui(): the legend as it is shown over the viewer ----
#
# Styled inline rather than from the stylesheet, because the same markup is
# prepended to the standalone HTML export, which carries no app CSS.
#' @export
viewer_legend_ui <- function(groups) {
  groups <- Filter(Negate(is.null), groups)
  if (!length(groups)) {
    return(NULL)
  }
  swatch <- function(entry) {
    shiny$tags$div(
      style = paste(
        "display:flex; align-items:center; gap:0.4em;",
        "line-height:1.5; white-space:nowrap;"
      ),
      shiny$tags$span(style = sprintf(
        paste(
          "width:0.75em; height:0.75em; flex:none; border-radius:2px;",
          "background:%s; box-shadow:0 0 0 1px rgba(0,0,0,0.25);"
        ),
        entry$color
      )),
      shiny$tags$span(entry$label)
    )
  }
  shiny$tags$div(
    class = "viewer-legend",
    style = paste(
      "position:absolute; left:0.6rem; bottom:0.6rem; z-index:5;",
      "padding:0.45rem 0.6rem; border-radius:5px;",
      "background:rgba(255,255,255,0.82);",
      "box-shadow:0 0 0 1px rgba(20,21,31,0.2);",
      "color:#14151f; font-size:0.78rem; pointer-events:none;"
    ),
    lapply(groups, function(g) {
      shiny$tags$div(
        style = "margin-bottom:0.3rem;",
        shiny$tags$div(
          style = "font-weight:600; margin-bottom:0.15rem;", g$title
        ),
        lapply(g$entries, swatch)
      )
    })
  )
}

# setup_structure_dl(): register the two export handlers of one viewer ----
#
# `widget_id` is the output id of the NGLVieweROutput, unnamespaced -- the
# browser is given session$ns(widget_id) so it can find the stage.
# `build_fn(theme)` returns the widget the HTML export writes, already drawn
# in that theme. `legend_fn(theme)` returns the legend groups currently
# shown, or NULL when the legend is switched off, and is used by both
# formats so the file always carries what the screen carries -- it takes the
# theme because the residue colours change with it and a legend drawn in the
# other theme's colours would name the wrong things. `colors_fn(theme)`
# returns a named character vector, representation name -> colour, which the
# browser applies for the length of the snapshot and then puts back.
#
# The registry guard is the one plot_download.R explains: registering twice
# makes one click start two downloads, which is what makes a browser ask
# whether the site may download multiple files.
#' @export
setup_structure_dl <- function(input, output, session, prefix, widget_id,
                               build_fn, filename_fn,
                               legend_fn = function(theme) NULL,
                               colors_fn = function(theme) character(0),
                               available_fn = function() TRUE) {
  ns <- session$ns
  registry <- session$userData$structure_dl_registry
  if (is.null(registry)) {
    registry <- new.env(parent = emptyenv())
    session$userData$structure_dl_registry <- registry
  }
  key <- ns(prefix)

  entry <- registry[[key]]
  if (!is.null(entry)) {
    entry$build_fn <- build_fn
    entry$filename_fn <- filename_fn
    entry$legend_fn <- legend_fn
    entry$colors_fn <- colors_fn
    entry$available_fn <- available_fn
    return(invisible(NULL))
  }

  entry <- new.env(parent = emptyenv())
  entry$build_fn <- build_fn
  entry$filename_fn <- filename_fn
  entry$legend_fn <- legend_fn
  entry$colors_fn <- colors_fn
  entry$available_fn <- available_fn
  registry[[key]] <- entry

  opt <- function(suffix, fallback) {
    input[[paste0(prefix, suffix)]] %||% fallback
  }

  output[[paste0("dl_", prefix, "_html")]] <- shiny$downloadHandler(
    filename = function() paste0(entry$filename_fn(), ".html"),
    content = function(file) {
      if (!isTRUE(entry$available_fn())) {
        shiny$req(FALSE)
      }
      theme <- opt("_dl_theme", "light")
      widget <- entry$build_fn(theme)
      shiny$req(!is.null(widget))
      legend <- viewer_legend_ui(entry$legend_fn(theme))
      if (!is.null(legend)) {
        # position:absolute needs a positioned ancestor; the export is a
        # bare page, so the legend is given one of its own rather than
        # floating to the top-left corner of the document.
        widget <- prependContent(widget, shiny$tags$div(
          style = "position:relative; height:0;", legend
        ))
      }
      background <- export_bg_color(theme, transparent = FALSE)
      save_widget_selfcontained(widget, file, background = background)
    }
  )

  shiny$observeEvent(input[[paste0("dl_", prefix, "_png")]], {
    if (!isTRUE(entry$available_fn())) {
      return()
    }
    theme <- opt("_dl_theme", "light")
    transparent <- isTRUE(opt("_dl_transparent", FALSE))
    quality <- opt("_dl_quality", "normal")
    session$sendCustomMessage("kiwiStructureSnapshot", list(
      id = ns(widget_id),
      fileName = paste0(entry$filename_fn(), ".png"),
      scale = unname(QUALITY_SCALE[[quality]] %||% 2),
      transparent = transparent,
      background = export_bg_color(theme, transparent) %||% "",
      colors = as.list(entry$colors_fn(theme)),
      legend = entry$legend_fn(theme)
    ))
  }, ignoreInit = TRUE)

  invisible(NULL)
}

# ask_scheme_legend(): have the browser report what a colour scheme means ----
#
# Sent whenever the scheme or the drawn structure changes. The answer comes
# back on input$<widget_id>_scheme_legend.
#' @export
ask_scheme_legend <- function(session, widget_id, scheme) {
  session$sendCustomMessage("kiwiStructureLegend", list(
    id = session$ns(widget_id),
    scheme = as.character(scheme)
  ))
}
