# app/logic/ui_components.R
#
# Building blocks every interface of the app is made of. Their looks live in
# app/styles, themed through the Bootstrap and bslib CSS variables; nothing
# here or in the interfaces sets a style inline.
#
# workspace()        a main tab: sidebar next to the main area, no gaps
# tabset()           the tabset card filling the main area
# card_grid()        cards edge to edge, parted by their borders
# result_card()      a card with title, settings, export and help
# stat_card()        a result_card() with a single value
# panel()            a card-like area without header, for controls

box::use(
  bslib,
  shiny,
)

box::use(
  app / logic / plot_download[card_settings_popover],
)

# Every loading spinner of the app
options(spinner.color = "#7777f9", spinner.proxy.height = "0px")

# Layout ----

# A main tab. `...` fills the main area, a dark surface over the gradient:
# Bootstrap's dark mode sets its text and field colours.
#' @export
workspace <- function(title, sidebar, ..., icon = NULL) {
  bslib$nav_panel(
    title,
    icon = icon,
    bslib$layout_sidebar(
      ...,
      sidebar = sidebar,
      class = "workspace",
      border = FALSE,
      border_radius = FALSE,
      padding = 0,
      gap = 0,
      `data-bs-theme` = "dark"
    )
  )
}

# The sidebar of a main tab, collapsible and resizable
#' @export
workspace_sidebar <- function(..., class = NULL) {
  bslib$sidebar(..., class = class, width = "20rem", padding = 0, gap = 0)
}

# A titled section of a sidebar
#' @export
sidebar_section <- function(title, ...) {
  shiny$div(
    class = "sidebar-section",
    shiny$div(class = "sidebar-section-title", title),
    ...
  )
}

# The tabset card of the main area. `tools` sit at the right end of the tabs.
#' @export
tabset <- function(..., id, tools = NULL, selected = NULL) {
  bslib$navset_card_tab(
    ...,
    if (!is.null(tools)) {
      bslib$nav_item(class = "tab-tools", tools)
    },
    id = id,
    selected = selected,
    wrapper = function(...) bslib$card_body(..., padding = 0, gap = 0)
  )
}

#' @export
card_grid <- function(..., col_widths, row_heights = NULL, class = NULL) {
  bslib$layout_columns(
    ...,
    col_widths = col_widths,
    row_heights = row_heights,
    gap = "1px",
    class = paste(c("card-grid", class), collapse = " ")
  )
}

# Cards ----

# `help` is the input id its help button sets, `settings` the content of the
# settings menu, `export` a plot_dl_popover() or table_dl_popover().
#' @export
result_card <- function(
  ns,
  title,
  ...,
  help = NULL,
  settings = NULL,
  export = NULL,
  class = NULL,
  full_screen = TRUE
) {
  bslib$card(
    class = paste(c("result-card", class), collapse = " "),
    full_screen = full_screen,
    `data-bs-theme` = "light",
    bslib$card_header(
      shiny$div(title),
      shiny$div(
        class = "card-tools",
        if (!is.null(settings)) card_settings_popover(settings),
        export,
        if (!is.null(help)) help_button(ns, help)
      )
    ),
    bslib$card_body(..., padding = 0, gap = 0)
  )
}

#' @export
stat_card <- function(ns, title, output_id, help, choice = NULL) {
  result_card(
    ns,
    title,
    choice,
    with_spinner(shiny$uiOutput(ns(output_id), class = "stat")),
    help = help,
    class = "stat-card",
    full_screen = FALSE
  )
}

#' @export
panel <- function(..., class = NULL) {
  shiny$div(
    class = paste(c("panel", class), collapse = " "),
    `data-bs-theme` = "light",
    ...
  )
}

#' @export
with_spinner <- function(output) shinycssloaders::withSpinner(output)

# Buttons ----

# Opens the help page bound to the input `id` (bind_help()). It sets the input
# rather than being one, so several cards can open the same page.
#' @export
help_button <- function(ns, id) {
  bslib$tooltip(
    shiny$tags$button(
      type = "button",
      class = "btn icon-button",
      `aria-label` = "Help",
      onclick = sprintf(
        "Shiny.setInputValue('%s', Math.random(), {priority: 'event'});",
        ns(id)
      ),
      shiny$icon("circle-question")
    ),
    "Help",
    placement = "top"
  )
}

# Stores the setting next to it as the new default
#' @export
save_button <- function(ns, id) {
  bslib$tooltip(
    shiny$actionButton(
      ns(id),
      label = NULL,
      icon = shiny$icon("floppy-disk"),
      class = "icon-button",
      `aria-label` = "Save setting"
    ),
    "Save Setting",
    placement = "top"
  )
}

# numericInput() whose limits also hold for typed and pasted values
# (static/js/number_limits.js). `whole` rounds to whole numbers; a field left
# blank gets its last value back unless `optional`.
#' @export
number_field <- function(..., whole = FALSE, optional = FALSE) {
  htmltools::tagQuery(shiny$numericInput(...))$find("input")$addAttrs(
    `data-whole` = if (whole) NA,
    `data-optional` = if (optional) NA
  )$allTags()
}

# Address of a script or style sheet, new with every change of the file: under
# the same address the browser goes on with its stored copy after an update
#' @export
asset_url <- function(path) {
  paste0(path, "?v=", unname(tools::md5sum(file.path("app", path))))
}

# Text ----

# Parameter symbols: sym("k", "inact")
#' @export
sym <- function(symbol, subscript) {
  shiny$span(class = "text-nowrap", symbol, shiny$tags$sub(subscript, .noWS = "before"))
}

# Bar of keyboard shortcuts: keys as chips, and what they do
#' @export
key <- function(label) shiny$span(class = "key", label)

#' @export
shortcut <- function(...) shiny$div(class = "shortcut-item", ...)

# Status line: an icon in the colour of its state, and what it says (HTML)
#' @export
status_line <- function(state = c("ok", "warn", "err", "info"), ...) {
  state <- match.arg(state)
  shiny$div(
    class = paste("status-line", paste0("status-", state)),
    shiny$icon(c(
      ok = "circle-check",
      warn = "circle-exclamation",
      err = "circle-xmark",
      info = "circle-info"
    )[[state]]),
    shiny$div(...)
  )
}

# Content of a value card: the value, and a line below it for each of `...`
#' @export
stat_value <- function(value, ..., class = NULL) {
  shiny$tagList(
    shiny$div(class = paste(c("stat-value", class), collapse = " "), value),
    lapply(list(...), shiny$div, class = "stat-sub")
  )
}

# What a card shows in place of its plot
#' @export
plot_placeholder <- function(...) {
  shiny$div(class = "m-auto p-3 text-center", ...)
}
