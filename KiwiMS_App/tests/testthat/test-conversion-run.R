# The conversion run of the sidebar (app/view/conversion_sidebar.R), driven
# through its Start button: an error anywhere in it must leave the session
# usable (KIWI-154).

box::use(
  app/view/conversion_sidebar,
)

run_input <- function() {
  peaks <- function(intensity) {
    list(peaks = data.frame(mass = c(1000, 1100), intensity = intensity))
  }
  list(
    result = list(
      deconvolution = list(S1 = peaks(c(50, 50)), S2 = peaks(c(40, 60)))
    ),
    Samples_Table = data.frame(
      Sample = c("S1", "S2"),
      Protein = "P",
      `Compound 1` = "C",
      check.names = FALSE
    ),
    Protein_Table = data.frame(
      Protein = "P",
      `Mass 1` = 1000,
      check.names = FALSE
    ),
    Compound_Table = data.frame(
      Compound = "C",
      `Mass 1` = 100,
      check.names = FALSE
    )
  )
}

# Replaces a function the module imported until the calling test ends
local_import <- function(name, value, env = parent.frame()) {
  ns <- environment(conversion_sidebar$server)
  while (!exists(name, ns, inherits = FALSE)) {
    ns <- parent.env(ns)
  }
  old <- get(name, ns)
  set <- function(f) {
    locked <- bindingIsLocked(name, ns)
    if (locked) unlockBinding(name, ns)
    assign(name, f, ns)
    if (locked) lockBinding(name, ns)
  }
  set(value)
  withr::defer(set(old), envir = env)
}

press_start <- function(expr) {
  shiny::testServer(
    conversion_sidebar$server,
    args = list(
      conversion_main_vars = list(
        input_list = shiny::reactive(run_input()),
        conversion_ready = shiny::reactive(TRUE),
        activate_kinact_ki = shiny::reactive(0),
        samples_confirmed = shiny::reactive(TRUE)
      ),
      deconvolution_main_vars = list(continue_conversion = shiny::reactive(0)),
      config_file = shiny::reactive(NULL),
      config_filename = shiny::reactive("config")
    ),
    {
      session$setInputs(
        peak_tolerance = 3,
        max_multiples = 2,
        hit_preference = "Smallest Shift",
        run_kinact_ki = FALSE
      )
      session$setInputs(run_binding_analysis = 1)
      expect_false(analysis_running())
      expect_false(session$isClosed())
      seen <<- list(
        status = analysis_status(),
        log = console_log_snapshot(),
        result = result_list()
      )
    }
  )
}
seen <- NULL

test_that("a run that works ends with its result", {
  press_start()
  expect_equal(seen$status, "done")
  expect_false(is.null(seen$result))
})

for (step in c("add_hits", "summarize_hits", "run_complexes")) {
  test_that(paste("an error in", step, "ends the run, not the session"), {
    local_import(step, function(...) stop("boom"))
    out <- capture.output(press_start())
    expect_equal(seen$status, "pending")
    expect_null(seen$result)
    # What did run is kept for the protocol log
    expect_type(seen$log, "character")
    expect_true(any(grepl("Conversion failed - boom", out)))
  })
}

test_that("req() within the run stops it without reporting an error", {
  local_import("add_hits", function(...) shiny::req(FALSE))
  out <- capture.output(press_start())
  expect_equal(seen$status, "pending")
  expect_false(any(grepl("Conversion failed", out)))
})

test_that("Magic Fill can only be clicked with a config loaded", {
  config <- shiny::reactiveVal(NULL)
  shiny::testServer(
    conversion_sidebar$server,
    args = list(
      conversion_main_vars = list(
        input_list = shiny::reactive(run_input()),
        conversion_ready = shiny::reactive(TRUE),
        activate_kinact_ki = shiny::reactive(0),
        samples_confirmed = shiny::reactive(TRUE)
      ),
      deconvolution_main_vars = list(continue_conversion = shiny::reactive(0)),
      config_file = config,
      config_filename = shiny::reactive("config")
    ),
    {
      disabled <- function() {
        html <- output$conversion_config_status_ui$html
        btn <- regmatches(html, regexpr("<button[^>]*magic_fill_btn[^>]*>", html))
        expect_length(btn, 1)
        grepl("shinyjs-disabled", btn)
      }
      expect_true(disabled())
      config(data.frame(Sample = "S1"))
      session$flushReact()
      expect_false(disabled())
    }
  )
})
