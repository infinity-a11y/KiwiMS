# app/logic/settings_form.R
#
# The fields a settings profile is made of, and the sections they sit in.
#
# Two places in the app ask an operator to settle the same parameters: the
# Settings dialog on the navigation bar, and the dialog that starts a
# campaign. They have to offer the same parameters, with the same labels,
# the same bounds and the same hints, or a campaign is "reproducible" under
# settings that do not line up with the ones the app actually runs. Having
# them built twice is how that drift starts, so they are built once here.
#
# What differs between the two is not the fields but the frame:
#
#   mode = "settings"  the operator is editing a profile, so a profile can
#                      be chosen, added and reset, and the machine's own
#                      folders are part of it.
#   mode = "campaign"  the operator is settling the parameters a campaign
#                      will be ranked under, before it exists. There is
#                      nothing to choose between -- the profile is the
#                      campaign's and takes its name -- and no section to
#                      reset to a previous value it has never had.
#
# The helpers are returned as a list rather than exported one by one because
# every one of them needs the caller's `ns`, and a module server can put the
# list straight into its own environment (list2env) and go on calling them
# by the names it already used.

box::use(
  bslib,
  htmltools,
  shiny,
  stats,
)

box::use(
  app / logic / conversion_functions[hit_preference_choices,
                                     hit_preference_rule],
  app / logic / deconvolution_ui[deconv_param_hints, deconv_param_settings],
  app / logic / kinetics_fields[kinetics_fields],
  app / logic / ui_components[number_field],
  app / logic / unidec_params[unidec_params],
)

# settings_form(): the field builders, bound to one module's namespace ----
#' @export
settings_form <- function(ns) {
  # A settings label with an on-hover explanation, styled like every other
  # hover tooltip in the app instead of a bespoke CSS-only popup
  settings_label_tooltip <- function(label, text) {
    bslib$tooltip(
      shiny$span(class = "settings-label-tooltip", label),
      text,
      placement = "top"
    )
  }

  kinetics_input_id <- function(f) paste0("settings_", f$key)

  # A row of the settings modal: `feedback` is the output that says whether
  # the value is valid, `tip` explains the label on hover
  settings_row <- function(label, field, feedback = NULL, tip = NULL) {
    shiny$tags$tr(
      shiny$tags$td(
        class = "settings-table-label",
        if (is.null(tip)) label else settings_label_tooltip(label, tip)
      ),
      shiny$tags$td(field),
      shiny$tags$td(
        class = "settings-table-feedback",
        if (!is.null(feedback)) shiny$uiOutput(ns(feedback))
      )
    )
  }

  settings_number <- function(
    id,
    label,
    value,
    min,
    max,
    step,
    tip = NULL,
    ...
  ) {
    settings_row(
      label,
      number_field(ns(id), NULL, value, min, max, step, ...),
      paste0(id, "_feedback"),
      tip
    )
  }

  # A parameter of the two-column section: what is wrong with its value goes
  # below the label, where nothing moves for it
  settings_param <- function(id, label, field, tip = NULL) {
    shiny$div(
      class = "settings-param",
      shiny$span(
        if (is.null(tip)) label else settings_label_tooltip(label, tip)
      ),
      field,
      shiny$uiOutput(ns(paste0(id, "_feedback")))
    )
  }

  settings_param_group <- function(title, ...) {
    shiny$div(
      class = "settings-param-group",
      shiny$div(class = "settings-param-title", title),
      ...
    )
  }

  # A folder to type, paste or pick in the Windows dialog
  settings_folder <- function(id, value) {
    shiny$div(
      class = "file-row",
      shiny$textInput(
        ns(id),
        label = NULL,
        value = value,
        placeholder = "Absolute folder path"
      ),
      bslib$tooltip(
        shiny$actionButton(
          ns(paste0(id, "_browse")),
          label = NULL,
          icon = shiny$icon("folder-open"),
          `aria-label` = "Select folder"
        ),
        "Select Folder",
        placement = "top"
      )
    )
  }

  # Native, so that its list is not cut off by the dialog
  settings_select <- function(id, choices, selected) {
    htmltools::tagQuery(
      shiny$selectInput(
        ns(id),
        label = NULL,
        choices = choices,
        selected = selected,
        selectize = FALSE
      )
    )$find("select")$addAttrs(
      # Escape closes the list only, not the dialog
      onkeydown = "if (event.key === 'Escape' && CSS.supports('selector(:open)') && this.matches(':open')) event.stopPropagation();"
    )$allTags()
  }

  # The further UniDec parameters of a group (unidec_params.R)
  settings_unidec_rows <- function(group, values) {
    lapply(
      Filter(function(p) p$group == group, unidec_params),
      function(p) {
        id <- paste0("settings_ud_", p$key)
        field <- if (is.null(p$choices)) {
          number_field(
            ns(id),
            NULL,
            values[[p$key]],
            p$min,
            p$max,
            p$step,
            whole = p$whole,
            optional = TRUE
          )
        } else {
          settings_select(id, p$choices, values[[p$key]])
        }
        settings_param(
          id,
          p$label,
          field,
          sprintf("%s (UniDec: %s)", p$hint, p$key)
        )
      }
    )
  }

  settings_table <- function(...) {
    shiny$tags$table(
      class = "table table-sm table-bordered settings-table",
      shiny$tags$tbody(...)
    )
  }

  settings_reset_button <- function(name) {
    shiny$actionButton(
      ns(paste0("reset_", name)),
      "Reset Section",
      icon = shiny$icon("rotate-left"),
      class = "w-100"
    )
  }

  # The rows of a section with the button that resets them, in line with the
  # fields
  settings_section_table <- function(name, ...) {
    settings_table(..., settings_row(NULL, settings_reset_button(name)))
  }

  # A collapsible section
  settings_section <- function(name, title, body) {
    body_id <- ns(paste0("settings_", name, "_body"))
    shiny$tagList(
      shiny$div(
        class = "settings-section-header collapsed",
        `data-bs-toggle` = "collapse",
        `data-bs-target` = paste0("#", body_id),
        title,
        shiny$icon("chevron-down", class = "settings-collapse-icon")
      ),
      shiny$div(id = body_id, class = "collapse", body)
    )
  }

  list(
    settings_label_tooltip = settings_label_tooltip,
    kinetics_input_id = kinetics_input_id,
    settings_row = settings_row,
    settings_number = settings_number,
    settings_param = settings_param,
    settings_param_group = settings_param_group,
    settings_folder = settings_folder,
    settings_select = settings_select,
    settings_unidec_rows = settings_unidec_rows,
    settings_table = settings_table,
    settings_reset_button = settings_reset_button,
    settings_section_table = settings_section_table,
    settings_section = settings_section
  )
}

# settings_analysis_sections(): the parameters a result depends on ----
#
# Deconvolution, binding analysis and kinetics: everything that changes a
# number the app reports. Shared by both dialogs verbatim.
#
# `h` is settings_form(ns); `us` the values to show; `unidec` the further
# UniDec parameters (unidec_params.R). In campaign mode the Reset Section
# buttons are left out -- a campaign that does not exist yet has no previous
# value to go back to, and a button that cannot do anything is worse than no
# button.
#
# Section names match the Conversion sidebar ("Binding Analysis", "Kinetic
# Analysis") rather than inventing a second vocabulary for the same two
# steps.
#' @export
settings_analysis_sections <- function(ns, h, us, unidec,
                                       mode = "settings") {
  resettable <- identical(mode, "settings")
  section_table <- function(name, ...) {
    if (resettable) h$settings_section_table(name, ...) else h$settings_table(...)
  }
  number <- function(id, label, min, max, step, ...) {
    input_id <- paste0("settings_", id)
    h$settings_param(
      input_id,
      label,
      number_field(
        ns(input_id), NULL, us[[deconv_param_settings[[id]]]],
        min, max, step, ...
      ),
      deconv_param_hints[[id]]
    )
  }

  # Starting a campaign, the deconvolution parameters open locked behind a
  # checkbox, as the Deconvolution module's own card locks them. There are
  # about fifty of them; an operator settling what a campaign is ranked
  # under should be able to read them without being able to change one by
  # catching a scroll wheel over a number field.
  advanced_gate <- if (resettable) NULL else {
    shiny$div(
      class = "settings-advanced-gate",
      shiny$checkboxInput(
        ns("settings_show_advanced"),
        "Edit advanced deconvolution settings",
        value = FALSE
      ),
      shiny$div(
        class = "small text-muted",
        "Left alone, the campaign records the values this session already",
        "uses."
      )
    )
  }

  shiny$tagList(
    h$settings_section(
      "deconv",
      "Deconvolution Parameter",
      shiny$tagList(
      advanced_gate,
      shiny$div(
        class = if (resettable) "settings-params" else {
          "settings-params settings-params-adv"
        },
        h$settings_param_group(
          "Charge state [z]",
          number("startz", "Low", 1, 200, 1, whole = TRUE),
          number("endz", "High", 1, 200, 1, whole = TRUE),
          h$settings_unidec_rows("charge", unidec)
        ),
        h$settings_param_group(
          "Mass range [Da]",
          number("masslb", "Low", 1, 2000000, 1),
          number("massub", "High", 1, 2000000, 1),
          h$settings_unidec_rows("mass", unidec)
        ),
        h$settings_param_group(
          "Deconvolution range [m/z]",
          number("minmz", "Low", 1, 100000, 0.1),
          number("maxmz", "High", 1, 100000, 0.1),
          h$settings_unidec_rows("mz", unidec)
        ),
        h$settings_param_group(
          "Retention time and data preparation",
          number("time_start", "Start [min]", 0, 100, 0.05, optional = TRUE),
          number("time_end", "End [min]", 0, 100, 0.05, optional = TRUE),
          h$settings_unidec_rows("scans", unidec)
        ),
        h$settings_param_group(
          "Charge assignment",
          h$settings_unidec_rows("assignment", unidec)
        ),
        h$settings_param_group(
          "Resolution and peak shape",
          number("massbins", "Sample rate [Da]", 0.1, 10, 0.1),
          h$settings_unidec_rows("resolution", unidec)
        ),
        h$settings_param_group(
          "m/z axis and intensities",
          h$settings_unidec_rows("preparation", unidec)
        ),
        h$settings_param_group(
          "Mass spectrum",
          h$settings_unidec_rows("spectrum", unidec)
        ),
        h$settings_param_group(
          "Peak parameters",
          number("peakwindow", "Detection window [Da]", 1, 500, 1,
                 whole = TRUE),
          h$settings_param(
            "settings_peaknorm",
            "Peak normalization",
            h$settings_select(
              "settings_peaknorm",
              c("None" = 0, "Maximum" = 1, "Sum" = 2),
              us$deconv_peaknorm
            ),
            tip = deconv_param_hints[["peaknorm"]]
          ),
          number("peakthresh", "Threshold", 0, 1, 0.01)
        ),
        if (resettable) {
          h$settings_param_group(
            "UniDec configuration",
            h$settings_param(
              "settings_conf_file",
              "Base configuration",
              shiny$fileInput(
                ns("settings_conf_file"),
                label = NULL,
                accept = c(".dat", ".txt"),
                buttonLabel = "Upload",
                placeholder = "No file"
              ),
              "Optional UniDec _conf.dat, as UniDec writes it next to its results. Applied as soon as it is uploaded: the advanced parameters it holds are filled in here. The ranges, the peak parameters and the sample rate stay as set here."
            ),
            shiny$div(
              class = "settings-param",
              shiny$div(
                class = "settings-param-field",
                shiny$uiOutput(ns("settings_conf_file_display"))
              )
            ),
            shiny$div(
              class = "settings-param",
              h$settings_reset_button("deconv")
            )
          )
        }
      )
      )
    ),
    h$settings_section(
      "conv",
      "Binding Analysis",
      section_table(
        "conv",
        h$settings_number(
          "settings_peak_tol", "Peak Tolerance [Da]", us$peak_tolerance,
          min = 0, max = 20, step = 0.1
        ),
        h$settings_number(
          "settings_max_mult", "Max. Stoichiometry", us$max_multiples,
          min = 1, max = 20, step = 1, whole = TRUE
        ),
        h$settings_row(
          "Preferred Assignment",
          h$settings_select(
            "settings_hit_pref",
            hit_preference_choices(),
            hit_preference_rule(us$hit_preference)
          ),
          "settings_hit_pref_feedback"
        )
      )
    ),
    h$settings_section(
      "kinetics",
      "Kinetic Analysis",
      section_table(
        "kinetics",
        lapply(kinetics_fields, function(f) {
          h$settings_number(
            h$kinetics_input_id(f), f$label, us[[f$key]],
            f$min, f$max, f$step, f$tip, whole = f$integer
          )
        })
      )
    )
  )
}

# settings_read_analysis(): the analysis fields of the form, read back ----
#
# The mirror of settings_analysis_sections(): every parameter that function
# puts on screen, this one takes off it, onto a copy of `base`. Kept beside
# the builder so a field cannot be added to one and forgotten in the other.
#
# A blank elution time reads as NA and is stored as NA, which is what an
# open window is.
#' @export
settings_read_analysis <- function(input, base) {
  current <- base
  for (id in names(deconv_param_settings)) {
    current[[deconv_param_settings[[id]]]] <-
      as.numeric(input[[paste0("settings_", id)]])
  }
  current$peak_tolerance <- input$settings_peak_tol
  current$max_multiples <- input$settings_max_mult
  current$hit_preference <- hit_preference_rule(input$settings_hit_pref)
  for (f in kinetics_fields) {
    current[[f$key]] <- input[[paste0("settings_", f$key)]]
  }
  current
}

# settings_read_unidec(): the further UniDec parameters, read back ----
#
# `defaults` is unidec_defaults; a field left empty keeps the default rather
# than storing an empty string.
#' @export
settings_read_unidec <- function(input, defaults) {
  values <- lapply(names(unidec_params), function(key) {
    value <- input[[paste0("settings_ud_", key)]]
    if (length(value) == 1L && !is.na(value) && nzchar(as.character(value))) {
      as.numeric(value)
    } else {
      defaults[[key]]
    }
  })
  stats::setNames(values, names(unidec_params))
}
