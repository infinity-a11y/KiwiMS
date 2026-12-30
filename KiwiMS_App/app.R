# Shiny entry point: what rhino::app() did, minus the rest of rhino.
#
#   - box modules resolve against the application root (options(box.path));
#   - app/static is served under "static/";
#   - the page head gets the app's script, stylesheet and favicon;
#   - the main module runs under the namespace "app", so input and output ids
#     stay "app-..." as the stylesheet, the scripts and the tests expect.

if (is.null(getOption("box.path"))) {
  options(box.path = getwd())
}
shiny::addResourcePath("static", file.path(getwd(), "app", "static"))

box::use(app / main)

head_tags <- shiny::tags$head(
  shiny::tags$script(src = "static/js/app.js"),
  shiny::tags$link(rel = "stylesheet", href = "static/css/app.min.css", type = "text/css"),
  shiny::tags$link(rel = "icon", href = "static/favicon.ico", sizes = "any")
)

shiny::shinyApp(
  ui = function(request) shiny::tagList(head_tags, main$ui("app")),
  server = function(input, output, session) main$server("app")
)
