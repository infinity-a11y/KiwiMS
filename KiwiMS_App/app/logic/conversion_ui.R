# app/logic/conversion_ui.R

box::use(
  bslib[input_switch, nav_panel],
  DT[DTOutput],
  plotly[plotlyOutput],
  shiny,
  shinyjs[disabled],
  shinyWidgets[pickerInput, pickerOptions, radioGroupButtons],
)

box::use(
  app /
    logic /
    conversion_constants[
      popover_autoclose,
    ],
  app / logic / conversion_colors[color_key, default_color_variable],
  app /
    logic /
    conversion_spectra[
      overview_choices,
      overview_selection,
      overview_status_note,
      overview_subset,
    ],
  app / logic / conversion_units[unit_symbol],
  app / logic / distribution_plots[distribution_labels_default],
  app / logic / hit_search[is_complex_row],
  app / logic / hits_tables[hits_col_choices],
  app / logic / helper_functions[config_icon],
  app /
    logic /
    plot_download[
      export_popover,
      plot_dl_popover,
      table_dl_buttons,
      table_dl_popover,
    ],
  app /
    logic /
    ui_components[
      card_grid,
      help_button,
      key,
      panel,
      result_card,
      shortcut,
      stat_card,
      sym,
      tabset,
      with_spinner,
    ],
)

# Shared pieces ----

# A result_card() around a plot; its export popover goes by `export`
plot_card <- function(
  ns,
  title,
  output_id,
  export,
  help,
  settings = NULL,
  report = NULL
) {
  result_card(
    ns,
    title,
    with_spinner(plotlyOutput(ns(output_id), height = "100%")),
    help = help,
    settings = settings,
    export = shiny::tagList(report, plot_dl_popover(ns, export))
  )
}

# A result_card() around a table
table_card <- function(ns, title, output_id, help, settings = NULL) {
  result_card(
    ns,
    title,
    with_spinner(DTOutput(ns(output_id))),
    help = help,
    settings = settings,
    export = table_dl_popover(ns, output_id)
  )
}

# Buttons to choose one of a few options
choice_buttons <- function(id, label, choices, selected = NULL) {
  radioGroupButtons(
    id,
    label = label,
    choices = choices,
    selected = selected,
    size = "sm",
    justified = TRUE
  )
}

# The peaks of a Spectrum card by UniScore rather than by compound or sample
uniscore_switch <- function(id) input_switch(id, "Color Peaks by UniScore")

# Individual samples or their means, for a binding curve
points_choice <- function(id) {
  choice_buttons(
    id,
    "Data Points",
    c("Samples" = "samples", "Mean ± SD" = "mean")
  )
}

search_options <- function(what, ...) {
  pickerOptions(
    liveSearch = TRUE,
    liveSearchPlaceholder = paste("Search", what, "..."),
    ...
  )
}

# The unit of a column label ("Conc. [M]" -> "M") for the interface: a label
# without a bracketed unit leaves the control at its own default rather than
# showing NA (unit_symbol() returns NA for it).
label_unit <- function(label) {
  unit <- unit_symbol(label)
  if (length(unit) == 1 && !is.na(unit)) unit
}

# Kinetic Analysis ----

# Concentrations tab of the kinact/KI results interface: one concentration at a
# time, picked like a sample in the Samples View of the Relative Binding
# interface. `concentrations` are the fitted concentration keys in the declared
# unit; the picker labels follow the unit view (updated by the server).
# `selected` is the concentration picked first (NULL: the first one).
kinact_ki_concentrations_panel <- function(
  ns,
  concentrations,
  conc_unit = NULL,
  selected = NULL
) {
  nav_panel(
    "Concentrations",
    card_grid(
      col_widths = c(6, 6),
      row_heights = c(2, 3),
      card_grid(
        col_widths = c(12, 4, 4, 4),
        row_heights = c("auto", "1fr"),
        panel(pickerInput(
          ns("conc_tab_select"),
          "Select Concentration",
          choices = stats::setNames(
            concentrations,
            paste(concentrations, conc_unit)
          ),
          selected = selected,
          options = search_options("concentrations")
        )),
        stat_card(
          ns,
          sym("k", "obs"),
          "conc_tab_kobs_value",
          "kobs_value_tooltip_bttn"
        ),
        stat_card(
          ns,
          "Binding Plateau",
          "conc_tab_plateau_value",
          "binding_plateau_tooltip_bttn"
        ),
        stat_card(
          ns,
          "Curve Completion",
          "conc_tab_reached_value",
          "reached_value_tooltip_bttn"
        )
      ),
      table_card(
        ns,
        "Table View",
        "conc_tab_hits",
        help = "hits_table_tooltip_bttn",
        settings = shiny::tagList(
          input_switch(
            ns("conc_tab_table_view_binding_bar"),
            "Binding [%] Bar",
            TRUE
          ),
          input_switch(
            ns("conc_tab_table_view_tot_binding_bar"),
            "Tot. Binding [%] Bar",
            TRUE
          )
        )
      ),
      plot_card(
        ns,
        "Mass Spectra",
        "conc_tab_spectra",
        export = "conc_tab_spectra",
        help = "mass_spectra_tooltip_bttn",
        settings = shiny::tagList(
          choice_buttons(ns("conc_tab_kind"), "View", c("Cubic", "Planar")),
          input_switch(ns("conc_tab_fit"), "Fit Mass Range", TRUE),
          uniscore_switch(ns("conc_tab_uniscore"))
        )
      ),
      plot_card(
        ns,
        "Binding Curve",
        "conc_tab_binding_plot",
        export = "conc_tab_binding",
        help = "binding_curve_single_tooltip_bttn",
        settings = shiny::tagList(
          points_choice(ns("conc_tab_binding_points")),
          # The concentration fitted on its own, dashed, next to its curve of
          # the global fit
          input_switch(
            ns("conc_tab_binding_show_single"),
            "Single-Concentration Fit",
            TRUE
          )
        )
      )
    ),
    shiny::tags$script(popover_autoclose)
  )
}

kinetics_panel <- function(ns, proteoforms) {
  nav_panel(
    "Kinetics",
    card_grid(
      col_widths = c(6, 6),
      row_heights = c(13, 7),
      plot_card(
        ns,
        "Binding Curve",
        "binding_plot",
        export = "binding",
        help = "binding_curve_tooltip_bttn",
        settings = shiny::tagList(
          # 3D: the same global fit as one surface over time and concentration
          choice_buttons(
            ns("binding_view"),
            "View",
            c("2D" = "2d", "3D" = "3d")
          ),
          # Settings of one view only are greyed out in the other (see the
          # binding_view observer)
          shiny::div(
            id = ns("surface_log_conc_wrap"),
            class = "setting-off",
            input_switch(ns("surface_log_conc"), "Log Concentration")
          ),
          shiny::div(
            id = ns("binding_2d_settings"),
            # The means are per time point and display only; the help page and
            # their hover say so
            points_choice(ns("binding_points")),
            # Each concentration fitted on its own, dashed, next to the global
            # fit the curves show
            input_switch(ns("binding_show_single"), "Per-Concentration Fits")
          )
        )
      ),
      plot_card(
        ns,
        shiny::tagList(sym("k", "obs"), "Curve"),
        "kobs_plot",
        export = "kobs",
        help = "kobs_curve_tooltip_bttn",
        settings = shiny::tagList(
          input_switch(ns("kobs_show_extrapolation"), "Show Extrapolation"),
          input_switch(
            ns("kobs_show_constants"),
            shiny::span("Show", sym("k", "inact"), "and", sym("K", "I"))
          ),
          input_switch(ns("kobs_show_two_step"), "Show Two-step (classic)"),
          input_switch(ns("kobs_log_conc"), "Log Concentration"),
          # Offered only when a protein carries several masses
          if (isTRUE(proteoforms)) {
            input_switch(ns("kobs_show_proteoforms"), "Show Proteoforms", TRUE)
          }
        )
      ),
      table_card(
        ns,
        "Per-Concentration Fits",
        "kobs_result",
        help = "binding_analysis_tooltip_bttn"
      ),
      card_grid(
        col_widths = c(6, 6),
        card_grid(
          col_widths = 12,
          stat_card(ns, sym("k", "inact"), "kinact", "kinact_tooltip_bttn"),
          stat_card(ns, sym("K", "I"), "Ki", "Ki_tooltip_bttn")
        ),
        stat_card(
          ns,
          shiny::tagList(sym("k", "inact"), "/", sym("K", "I")),
          "Kinact_Ki",
          "Kinact_Ki_tooltip_bttn"
        )
      )
    ),
    shiny::tags$script(popover_autoclose)
  )
}

# Fit diagnostics: how well the data support the global kinact/KI fit
diagnostics_panel <- function(ns) {
  card <- function(title, id, settings = NULL) {
    plot_card(
      ns,
      title,
      paste0(id, "_plot"),
      export = id,
      help = paste0(id, "_tooltip_bttn"),
      settings = settings
    )
  }
  nav_panel(
    "Fit Diagnostics",
    card_grid(
      col_widths = c(6, 6),
      card("Global Fit Residuals", "diag_residuals"),
      card(
        "Plateau per Concentration",
        "diag_plateaus",
        # Off: the full 0 – 105 % binding scale
        settings = input_switch(
          ns("diag_plateaus_fit_y"),
          "Fit Binding Axis to Values",
          TRUE
        )
      ),
      card(
        shiny::tagList(
          sym("k", "inact"),
          "/",
          sym("K", "I"),
          "by Replicate Series"
        ),
        "diag_series"
      ),
      card("Saturation Coverage", "diag_saturation")
    ),
    shiny::tags$script(popover_autoclose)
  )
}

# Proteoforms tab of the kinetics interface
# `paired_limits`: whether the Paired Binding plot has values pinned at a
# detection limit. They are shown by default; without any the switch has
# nothing to show and is disabled.
proteoform_results_panel <- function(ns, paired_limits = FALSE) {
  limits_switch <- input_switch(
    ns("paired_show_limits"),
    "Show Limit Values",
    paired_limits
  )
  help <- "proteoform_tooltip_bttn"
  nav_panel(
    "Proteoforms",
    card_grid(
      col_widths = c(6, 6, 12),
      row_heights = c(7, 3),
      plot_card(
        ns,
        shiny::tagList(sym("k", "obs"), "per Proteoform"),
        "proteoform_kobs_plot",
        export = "proteoform_kobs",
        help = help
      ),
      plot_card(
        ns,
        "Paired Binding",
        "proteoform_paired_plot",
        export = "proteoform_paired",
        help = help,
        settings = if (paired_limits) limits_switch else disabled(limits_switch)
      ),
      table_card(ns, "Proteoform Kinetics", "proteoform_table", help = help)
    ),
    shiny::tags$script(popover_autoclose)
  )
}

# kinact/KI results interface. With `selected_conc`, one of the fitted
# `concentrations`, it opens on that concentration in the Concentrations tab.
#' @export
kinact_ki_results_ui <- function(
  ns,
  hits_summary,
  concentrations,
  units = NULL,
  proteoforms = FALSE,
  paired_limits = FALSE,
  selected_conc = NULL
) {
  # Declared concentration unit, e.g. "μM" from "Concentration [μM]"; a label
  # without a bracketed unit gives NA, and is shown without a unit
  conc_unit <- label_unit(units[["Concentration"]])

  if (!length(selected_conc) || !selected_conc[1] %in% concentrations) {
    selected_conc <- NULL
  }

  tabset(
    kinetics_panel(ns, proteoforms),
    diagnostics_panel(ns),
    # Per-proteoform kinetics next to the pooled fit, only offered when a
    # protein was declared with several masses
    if (isTRUE(proteoforms)) proteoform_results_panel(ns, paired_limits),
    # One tab for all fitted concentrations, which are picked inside it
    if (length(concentrations)) {
      kinact_ki_concentrations_panel(
        ns,
        concentrations,
        conc_unit,
        selected = selected_conc
      )
    },
    # Kept distinct from the declaration/binding navsets: the result
    # interfaces now coexist in the DOM, so their tab ids have to be unique.
    id = ns("kinetics_tabs"),
    selected = if (!is.null(selected_conc)) "Concentrations",
    tools = shiny::tagList(
      shiny::span("Unit View"),
      conc_unit_input_ui(
        ns,
        id = "conc_unit_results",
        label = FALSE,
        selected = label_unit(units[["Concentration"]])
      ),
      time_unit_input_ui(
        ns,
        id = "time_unit_results",
        label = FALSE,
        selected = label_unit(units[["Time"]])
      )
    )
  )
}

# Summary ----

# The conversion log with buttons to jump to its ends
protocol_log_card <- function(ns) {
  jump_button <- function(id, icon, label) {
    bslib::tooltip(
      shiny::actionButton(
        ns(id),
        NULL,
        icon = shiny::icon(icon),
        class = paste0("scroll-button scroll-button-", icon)
      ),
      label,
      placement = "left"
    )
  }
  result_card(
    ns,
    "Conversion Log",
    shiny::div(
      id = ns("protocol_log_body"),
      class = "protocol-log html-fill-item",
      with_spinner(shiny::uiOutput(ns("summary_protocol")))
    ),
    jump_button("protocol_scroll_top", "arrow-up", "Jump to top"),
    jump_button("protocol_scroll_bot", "arrow-down", "Jump to bottom"),
    shiny::tags$script(shiny::HTML(sprintf(
      "
      (function() {
        var cId = '%s', tId = '%s', bId = '%s';
        // The text scrolls, not the box it is rendered into
        function text() {
          return document.getElementById(cId).querySelector('pre') ||
            document.getElementById(cId);
        }
        function setup() {
          var c = document.getElementById(cId);
          var t = document.getElementById(tId);
          var b = document.getElementById(bId);
          if (!c || !t || !b) { setTimeout(setup, 100); return; }
          function update() {
            var p = text();
            t.disabled = p.scrollTop <= 10;
            b.disabled = (p.scrollHeight - p.scrollTop - p.clientHeight) <= 10;
          }
          c.addEventListener('scroll', update, true); // does not bubble
          new MutationObserver(update).observe(c, { childList: true, subtree: true });
          t.addEventListener('click', function() {
            text().scrollTo({ top: 0, behavior: 'smooth' });
          });
          b.addEventListener('click', function() {
            text().scrollTo({ top: text().scrollHeight, behavior: 'smooth' });
          });
          update();
        }
        setup();
      })();
      ",
      ns("protocol_log_body"),
      ns("protocol_scroll_top"),
      ns("protocol_scroll_bot")
    ))),
    help = "protocol_log_help_bttn",
    export = export_popover(
      "Export Log",
      shiny::actionButton(
        ns("copy_protocol_log"),
        "Clip",
        icon = shiny::icon("clipboard"),
        class = "btn-sm"
      ),
      shiny::actionButton(
        ns("save_protocol_log"),
        "Save",
        icon = shiny::icon("file-lines"),
        class = "btn-sm"
      )
    ),
    full_screen = FALSE
  )
}

# Summary interface
#' @export
summary_results_ui <- function(ns, batch_control) {
  # The value cards: output `pstat_<id>`, help page `pstat_<id>_help`
  stat <- function(title, id, ...) {
    stat_card(
      ns,
      title,
      paste0("pstat_", id),
      paste0("pstat_", id, "_help"),
      ...
    )
  }

  # A value card picking the hit rate the plots show: its body is a radio
  # button, invisible and as large as the body. The grid around the cards is
  # the input (class shiny-input-radiogroup).
  metric_choice <- function(value, checked = NULL) {
    shiny::tags$input(
      type = "radio",
      class = "card-choice",
      name = ns("stats_show_metric"),
      value = value,
      checked = checked,
      `aria-label` = paste("Show", value, "[%] in the plots")
    )
  }

  tabset(
    id = ns("summary_tabs"),
    tools = help_button(ns, "summary_tooltip_bttn"),
    nav_panel(
      "Protocol",
      card_grid(
        col_widths = c(6, 6),
        card_grid(
          col_widths = c(12, 6, 6),
          row_heights = c(4, 1),
          protocol_log_card(ns),
          stat("Alerts", "alerts"),
          stat("Warnings", "warnings")
        ),
        card_grid(
          col_widths = c(rep(6, 8), 12),
          stat("Screened Samples", "n_samples"),
          stat("Hits Detected", "n_hits"),
          stat("Hits per Sample", "hits_per_sample"),
          stat("Proteins Detected", "n_proteins"),
          stat("Compounds Detected", "n_compounds"),
          stat("Correct [%]", "correct"),
          stat("Unmatched [%]", "unmatched"),
          stat("Peak Tolerance", "peak_tol"),
          stat("Max. Stoichiometry Observed", "max_stoich")
        )
      )
    ),
    nav_panel(
      "Statistics",
      card_grid(
        col_widths = c(4, 4, 4, 6, 6),
        row_heights = c(1, 1),
        htmltools::tagAppendAttributes(
          card_grid(
            col_widths = c(6, 6),
            stat("Correct [%]", "correct_stat", metric_choice("Correct", NA)),
            stat(
              "Unmatched [%]",
              "unmatched_stat",
              metric_choice("Unmatched")
            )
          ),
          id = ns("stats_show_metric"),
          class = "shiny-input-radiogroup",
          role = "radiogroup",
          `aria-label` = "Hit rate shown in the plots"
        ),
        plot_card(
          ns,
          "Hit Rate Distribution",
          "stats_histogram",
          export = "stats_histogram",
          help = "stats_histogram_help_bttn"
        ),
        plot_card(
          ns,
          "Hit Rate Summary Statistics",
          "stats_boxplot",
          export = "stats_boxplot",
          help = "stats_boxplot_help_bttn",
          settings = shiny::tagList(
            input_switch(ns("stats_boxplot_show_points"), "Show Points", TRUE),
            input_switch(ns("stats_boxplot_fit_box"), "Fit to Box")
          )
        ),
        plot_card(
          ns,
          "Binding vs. Hit Rate",
          "stats_scatter",
          export = "stats_scatter",
          help = "stats_scatter_help_bttn",
          settings = shiny::tagList(
            shiny::selectInput(
              ns("stats_scatter_groupby"),
              "Color By",
              c("Protein", "Compound")
            ),
            input_switch(ns("stats_scatter_full_scale"), "Full Scale (0–100%)")
          )
        ),
        plot_card(
          ns,
          "Hit Rate Distribution by Group",
          "stats_violin",
          export = "stats_violin",
          help = "stats_violin_help_bttn",
          settings = shiny::tagList(
            shiny::selectInput(
              ns("stats_violin_groupby"),
              "Group By",
              c("Protein", "Compound")
            ),
            input_switch(ns("stats_violin_show_points"), "Show Points")
          )
        )
      )
    ),
    if (batch_control) {
      nav_panel(
        "Batch Control",
        shiny::uiOutput(
          ns("batch_heatmap_cards"),
          class = "batch-control",
          fill = TRUE
        )
      )
    }
  )
}

# Relative Binding ----

# Overview tab of the binding results interface: one protein with any of the
# compounds declared with it, picked above the two Mass Shifts cards.
# `selected` is an overview_selection() of `choices`.
overview_results_panel <- function(
  ns,
  hits_summary,
  choices,
  selected,
  sort_binding_switch
) {
  proteins <- choices$proteins
  compounds <- if (is.na(selected$protein)) {
    data.frame(compound = character(0), hit = logical(0))
  } else {
    choices$compounds[[selected$protein]]
  }

  # Spectrum labels and peak symbols get unreadable once many spectra are
  # stacked, so they start off for large selections. The labels are the short
  # sample IDs the interface starts with.
  subset <- overview_subset(hits_summary, selected$protein, selected$compounds)
  sample_ids <- unique(as.character(
    if ("truncSample_ID" %in% names(subset)) {
      subset$truncSample_ID
    } else {
      subset$`Sample ID`
    }
  ))
  sample_ids <- sample_ids[!is.na(sample_ids)]
  labels_show <- length(sample_ids) < 2 ||
    (length(sample_ids) <= 8 && max(nchar(sample_ids)) <= 20)
  symbols_show <- length(sample_ids) <= 20
  distribution_labels <- if (length(selected$compounds) > 1) {
    distribution_labels_default(selected$compounds, compounds = TRUE)
  } else {
    distribution_labels_default(sample_ids)
  }

  nav_panel(
    "Overview",
    card_grid(
      col_widths = c(6, 6),
      row_heights = c(2, 3),
      # Each picker sits above the card it fills
      card_grid(
        col_widths = c(6, 6),
        row_heights = c("auto", "1fr"),
        panel(pickerInput(
          ns("overview_protein_picker"),
          "Select Protein",
          choices = proteins$protein,
          selected = selected$protein,
          choicesOpt = list(subtext = overview_status_note(proteins$status)),
          options = search_options("proteins")
        )),
        panel(pickerInput(
          ns("overview_compound_picker"),
          "Select Compounds",
          choices = compounds$compound,
          selected = selected$compounds,
          multiple = TRUE,
          choicesOpt = list(subtext = ifelse(compounds$hit, "", "No hits")),
          options = overview_compound_picker_options(nrow(compounds) > 0)
        )),
        stat_card(
          ns,
          "Protein Mass Shifts",
          "overview_protein_mass_shifts",
          "overview_mass_shifts_tooltip_bttn"
        ),
        stat_card(
          ns,
          "Compound Mass Shifts",
          "overview_compound_mass_shifts",
          "overview_mass_shifts_tooltip_bttn"
        )
      ),
      table_card(
        ns,
        "Table View",
        "overview_table_view",
        help = "table_view_tooltip_bttn",
        settings = shiny::uiOutput(ns("overview_table_col_ui"))
      ),
      result_card(
        ns,
        "Compound Distribution",
        with_spinner(
          shiny::uiOutput(ns("overview_distribution_ui"), fill = TRUE)
        ),
        help = "cmp_distribution_tooltip_bttn",
        settings = shiny::tagList(
          choice_buttons(
            ns("overview_distribution_scale"),
            "Range",
            c("Maximum", "100")
          ),
          input_switch(
            ns("overview_distribution_labels"),
            "Show Labels",
            distribution_labels
          ),
          # A marker per sample: the spectrum no protein or complex explains,
          # e.g. an unexpected mass shift
          input_switch(
            ns("overview_distribution_unmatched"),
            "Show Unmatched [%]",
            TRUE
          ),
          sort_binding_switch("overview_distribution_sort_binding")
        ),
        export = plot_dl_popover(ns, "overview_cmp_dist")
      ),
      result_card(
        ns,
        "Spectrum",
        shiny::uiOutput(ns("overview_spectrum_container"), fill = TRUE),
        help = "annotated_spectrum_tooltip_bttn",
        settings = shiny::tagList(
          choice_buttons(
            ns("overview_spectrum_kind"),
            "View",
            c("Cubic", "Planar")
          ),
          sort_binding_switch("overview_spectrum_sort_binding"),
          input_switch(ns("overview_spectrum_fit"), "Fit Mass Range", TRUE),
          input_switch(
            ns("overview_spectrum_labels"),
            "Show Labels",
            labels_show
          ),
          input_switch(
            ns("overview_spectrum_symbols"),
            "Show Symbols",
            symbols_show
          ),
          uniscore_switch(ns("overview_spectrum_uniscore")),
          input_switch(ns("overview_spectrum_unmatched"), "Show Unmatched"),
          input_switch(ns("overview_spectrum_legend"), "Show Legend", TRUE)
        ),
        export = plot_dl_popover(ns, "overview_spectrum")
      )
    ),
    shiny::tags$script(popover_autoclose)
  )
}

# Options of the Overview compound picker; without any compound declared for
# the protein there is nothing to pick
#' @export
overview_compound_picker_options <- function(has_compounds = TRUE) {
  search_options(
    "compounds",
    actionsBox = TRUE,
    selectedTextFormat = "count > 2",
    countSelectedText = "{0} of {1} compounds",
    noneSelectedText = if (has_compounds) {
      "No compound selected"
    } else {
      "No compounds declared"
    }
  )
}

# One ungrouped list, a sample without any binding event marked next to its
# name: "Not measured" when no peak of the protein was found at all, neither
# unbound nor complex (its binding is NA), "No hits" otherwise. A sample keeps
# rows without an adduct beside its hits (other proteoforms or compounds), so
# a complex on any of its rows counts.
sample_picker <- function(ns, hits_summary) {
  sample_col <- as.character(hits_summary$`Sample ID`)
  named <- !is.na(sample_col) & nzchar(trimws(sample_col))
  samples <- unique(sample_col[named])
  hit <- samples %in% sample_col[named & is_complex_row(hits_summary)]
  measured <- samples %in%
    sample_col[named & !is.na(hits_summary$`Tot. Binding [%]`)]

  pickerInput(
    ns("conversion_sample_picker"),
    "Select Sample",
    choices = samples,
    choicesOpt = list(
      subtext = ifelse(hit, "", ifelse(measured, "No hits", "Not measured"))
    ),
    options = search_options("samples")
  )
}

# Binding results interface. `overview` is the overview_selection() the
# Overview tab opens with.
#' @export
binding_results_ui <- function(
  ns,
  hits_summary,
  units = character(),
  show_sort_binding = TRUE,
  overview = NULL
) {
  # The switch only has something to undo while the spectra are grouped by
  # concentration, so it is left out entirely when there is no concentration
  # to group by. Off: samples in the order of the table and the sample colours.
  sort_binding_switch <- function(id) {
    if (isTRUE(show_sort_binding)) input_switch(ns(id), "Sort by Binding")
  }

  choices <- overview_choices(hits_summary)
  if (is.null(overview)) {
    overview <- overview_selection(choices)
  }

  tabset(
    id = ns("tabs"),
    tools = shiny::tagList(
      input_switch(ns("truncate_names"), "Short Sample IDs", TRUE),
      shiny::uiOutput(ns("color_variable_ui")),
      help_button(ns, "conversion_tooltip_bttn")
    ),
    overview_results_panel(
      ns,
      hits_summary,
      choices,
      overview,
      sort_binding_switch
    ),
    nav_panel(
      "Sample View",
      card_grid(
        col_widths = c(6, 6),
        row_heights = c(2, 3),
        card_grid(
          col_widths = c(12, 6, 6),
          row_heights = c("auto", "1fr"),
          panel(sample_picker(ns, hits_summary)),
          stat_card(
            ns,
            "Protein",
            "samples_selected_protein",
            "conversion_samples_protein_tooltip_bttn"
          ),
          stat_card(
            ns,
            "Quality",
            "samples_quality",
            "samples_quality_tooltip_bttn"
          )
        ),
        table_card(
          ns,
          "Table View",
          "samples_table_view",
          help = "table_view_tooltip_bttn",
          settings = shiny::uiOutput(ns("samples_table_col_ui"))
        ),
        result_card(
          ns,
          "Compound Distribution",
          with_spinner(
            shiny::uiOutput(ns("samples_compound_distribution_ui"), fill = TRUE)
          ),
          help = "cmp_distribution_tooltip_bttn",
          export = plot_dl_popover(ns, "samples_cmp_dist")
        ),
        plot_card(
          ns,
          "Spectrum",
          "samples_annotated_spectrum",
          export = "samples_spectrum",
          report = shiny::uiOutput(ns("sample_report_toggle"), inline = TRUE),
          help = "annotated_spectrum_tooltip_bttn",
          settings = shiny::tagList(
            input_switch(
              ns("sample_view_spectrum_fit"),
              "Fit Mass Range",
              TRUE
            ),
            input_switch(
              ns("sample_view_spectrum_diff"),
              "Show Distance",
              TRUE
            ),
            input_switch(
              ns("sample_view_spectrum_annotation"),
              "Annotate Mass"
            ),
            uniscore_switch(ns("sample_view_spectrum_uniscore")),
            input_switch(ns("sample_view_spectrum_unmatched"), "Show Unmatched")
          )
        )
      ),
      shiny::tags$script(popover_autoclose)
    )
  )
}

# Hits Table ----

# Column picker of a hits table, `cols` from hits_col_choices()
#' @export
hits_col_picker <- function(id, cols) {
  all_picker(id, "Select Columns", cols$choices, cols$selected)
}

# A picker of several entries with buttons for all and none
all_picker <- function(id, label, choices, selected = choices) {
  pickerInput(
    id,
    label = label,
    choices = choices,
    selected = selected,
    multiple = TRUE,
    options = list(`actions-box` = TRUE)
  )
}

# Unified Hits interface (single card, no tabs)
#' @export
hits_results_ui <- function(ns, hits_summary, units, key = NULL) {
  has_conc <- "Concentration" %in% names(units)
  has_time <- "Time" %in% names(units)
  compounds <- unique(hits_summary$`Cmp Name`)

  shiny::tagList(
    shiny::div(
      class = "toolbar",
      shiny::radioButtons(
        ns("hits_per_adduct"),
        NULL,
        c("Adduct View", "Sample View")
      ),
      # Every variable the rows can differ in; opens on the experiment's main
      # factor (see default_color_variable())
      pickerInput(
        ns("hits_color_variable"),
        "Color Variable",
        choices = c(
          Protein = "Protein",
          Compound = "Compounds",
          Concentration = if (has_conc) "Concentration",
          Time = if (has_time) "Time",
          Sample = "Samples",
          None = "None"
        ),
        selected = default_color_variable(
          key %||% color_key(hits_summary),
          units,
          protein = TRUE
        )
      ),
      all_picker(
        ns("hits_tab_sample_select"),
        "Select Samples",
        unique(hits_summary$`Sample ID`)
      ),
      all_picker(
        ns("hits_tab_compound_select"),
        "Select Compounds",
        compounds[!is.na(compounds)]
      ),
      hits_col_picker(
        ns("hits_tab_col_select"),
        hits_col_choices(hits_summary, units)
      ),
      shiny::div(
        shiny::tags$label(class = "control-label", "Export Table"),
        table_dl_buttons(ns, "hits_unified_tab")
      )
    ),
    bslib::card(
      class = "result-card",
      `data-bs-theme` = "light",
      bslib::card_body(
        padding = 0,
        with_spinner(DTOutput(ns("hits_unified_tab")))
      )
    ),
    shiny::tags$script(popover_autoclose),
    # The Help button sits in the table's own header, right after "Showing 1
    # to n of n entries", so it reads as help on the table rather than on a
    # control. DataTables rebuilds that header on every render, so the button
    # is inserted again each time; its "Help" hover comes from the delegated
    # [data-bs-toggle="tooltip"] tooltips (main.R).
    shiny::tags$script(shiny::HTML(sprintf(
      "
      $(document)
        .off('init.dt.kiwiHitsHelp')
        .on('init.dt.kiwiHitsHelp', function(e, settings) {
          var wrapper = $(settings.nTableWrapper);
          if (!wrapper.closest('#%s').length) return;
          if (wrapper.children('.icon-button').length) return;
          $('<button type=\"button\" class=\"btn icon-button\"' +
            ' data-bs-toggle=\"tooltip\" title=\"Help\" aria-label=\"Help\">' +
            '%s</button>')
            .on('click', function() {
              Shiny.setInputValue('%s', Math.random(), {priority: 'event'});
            })
            .insertAfter(wrapper.children('.dataTables_info'));
        });
      ",
      ns("hits_unified_tab"),
      gsub("\"", "\\\\\"", as.character(shiny::icon("circle-question"))),
      ns("hits_tooltip_bttn")
    ))),
    # A switch of the Display rebuilds the whole table. The page is blocked and
    # the table's spinner shown at the click, not only once the server gets to
    # the render, until the new table (or an error) arrives; the timeout
    # releases the page should no render follow.
    shiny::tags$script(shiny::HTML(sprintf(
      "
      $(document)
        .off('change.kiwiHitsDisplay')
        .on('change.kiwiHitsDisplay', '#%s input[type=\"radio\"]', function() {
          var id = '%s';
          var overlay = document.getElementById('blocking-overlay');
          var timer;
          function release() {
            clearTimeout(timer);
            overlay.style.display = 'none';
            $(document).off('shiny:value.kiwiHitsDisplay shiny:error.kiwiHitsDisplay');
          }
          overlay.style.display = 'block';
          $('#' + id).addClass('recalculating').trigger('shiny:outputinvalidated');
          $(document)
            .off('shiny:value.kiwiHitsDisplay shiny:error.kiwiHitsDisplay')
            .on('shiny:value.kiwiHitsDisplay shiny:error.kiwiHitsDisplay', function(e) {
              if (e.target && e.target.id === id) release();
            });
          timer = setTimeout(release, 15000);
        });
      ",
      ns("hits_per_adduct"),
      ns("hits_unified_tab")
    )))
  )
}

# Declaration ----

# File input of a declaration table; locked, it matches what
# confirm_ui_changes() applies to an already rendered input
declaration_fileinput <- function(ns, table, locked) {
  file_input <- shiny::fileInput(
    ns(paste0(table, "_fileinput")),
    NULL,
    accept = if (table == "samples") {
      ".db"
    } else {
      c(".csv", ".tsv", ".xlsx", ".xls", ".txt")
    }
  )
  if (!locked) {
    return(file_input)
  }
  # As lock_file_input() does it
  htmltools::tagQuery(file_input)$find(".btn-file")$addClass(
    "custom-disable"
  )$find("input")$addAttrs(disabled = NA)$resetSelected()$find(
    ".input-group > .form-control"
  )$addClass(
    "custom-disable"
  )$allTags()
}

# Save, Edit and Clear of a declaration table. The Samples table starts with
# nothing to clear and gets a fourth button; its buttons are icons with a
# tooltip, for the units beside them need the room.
declaration_buttons <- function(ns, table, saved) {
  samples <- table == "samples"
  button <- function(id, label, icon, enabled, hint) {
    button <- shiny::actionButton(
      ns(id),
      label = if (!samples) label,
      icon = icon
    )
    if (!enabled) {
      button <- disabled(button)
    }
    if (samples) {
      bslib::tooltip(shiny::span(button), hint, placement = "top")
    } else {
      button
    }
  }
  shiny::div(
    class = "table-buttons",
    button(
      paste0("confirm_", table),
      if (saved) "Saved" else "Save",
      shiny::icon(if (saved) "check" else "bookmark"),
      enabled = FALSE,
      "Confirm Sample Table"
    ),
    if (samples) {
      button(
        "use_config",
        NULL,
        config_icon(apply = TRUE),
        enabled = FALSE,
        "Apply Experiment Config to Samples"
      )
    },
    button(
      paste0("edit_", table),
      "Edit",
      shiny::icon("pen-to-square"),
      enabled = saved,
      "Edit Sample Table"
    ),
    button(
      paste0("clear_", table),
      "Clear",
      shiny::icon("eraser"),
      enabled = !saved && !samples,
      "Clear Sample Table"
    )
  )
}

# Tab of a declaration table: controls, the table taking the height left, its
# colour legend and the keyboard shortcuts. `...` are further controls.
declaration_panel <- function(ns, title, status, legend, ...) {
  table <- tolower(title)
  saved <- status == "confirmed"
  nav_panel(
    title,
    shiny::div(
      class = "toolbar",
      declaration_fileinput(ns, table, saved || table == "samples"),
      htmltools::tagAppendAttributes(
        shiny::uiOutput(ns(paste0(table, "_table_info"))),
        class = if (saved) "table-info-green"
      ),
      declaration_buttons(ns, table, saved),
      ...
    ),
    rhandsontable::rHandsontableOutput(ns(paste0(table, "_table"))),
    legend,
    keybind_menu_ui,
    shiny::tags$script(popover_autoclose)
  )
}

# Declaration interface
#' @export
conversion_declaration_ui <- function(
  ns,
  proteins_status = "",
  compounds_status = "",
  samples_status = "",
  conc_unit = NULL,
  time_unit = NULL
) {
  tabset(
    id = ns("tabs"),
    tools = shiny::uiOutput(ns("declaration_info_ui")),
    declaration_panel(ns, "Proteins", proteins_status, table_legend),
    declaration_panel(ns, "Compounds", compounds_status, table_legend),
    declaration_panel(
      ns,
      "Samples",
      samples_status,
      sample_table_legend(ns),
      conc_unit_input_ui(
        ns,
        id = "conc_unit",
        selected = conc_unit,
        allow_empty = TRUE
      ),
      time_unit_input_ui(
        ns,
        id = "time_unit",
        selected = time_unit,
        allow_empty = TRUE
      )
    )
  )
}

# Unit pickers ----

# `units` with the columns shown for each in the open menu. A plain <select>
# always reports its first option, so a picker rendered without a selection
# silently hands back the first unit. With `allow_empty` an empty placeholder
# comes first, which keeps "nothing picked yet" distinguishable from a real
# choice.
unit_picker <- function(
  id,
  label,
  units,
  names,
  powers,
  selected,
  allow_empty
) {
  content <- sprintf(
    "<span class='unit-option'><b>%s</b><i>%s</i><span>%s</span></span>",
    units,
    names,
    powers
  )
  if (allow_empty) {
    units <- c("—" = "", units)
    content <- c("<i>Select unit</i>", content)
    selected <- selected %||% ""
  }

  pickerInput(
    id,
    label = label,
    choices = units,
    selected = selected,
    choicesOpt = list(content = content),
    options = pickerOptions(size = 10, showContent = FALSE, alignRight = TRUE)
  )
}

# Time unit choices
time_unit_input_ui <- function(
  ns,
  id,
  label = TRUE,
  selected = NULL,
  allow_empty = FALSE
) {
  unit_picker(
    ns(id),
    label = if (label) "Time",
    units = c("s", "min"),
    names = c("seconds", "minutes"),
    powers = "",
    selected = selected,
    allow_empty = allow_empty
  )
}

# Concentration unit choices
conc_unit_input_ui <- function(
  ns,
  id,
  label = TRUE,
  selected = NULL,
  allow_empty = FALSE
) {
  unit_picker(
    ns(id),
    label = if (label) "Conc.",
    units = c("M", "mM", "μM", "nM", "pM"),
    names = c("molar", "millimolar", "micromolar", "nanomolar", "picomolar"),
    powers = c("10⁰", "10⁻³", "10⁻⁶", "10⁻⁹", "10⁻¹²"),
    selected = selected,
    allow_empty = allow_empty
  )
}

# Shortcuts and legends ----

keybind_menu_ui <- shiny::div(
  class = "shortcut-bar",
  shortcut(key("Enter"), "Confirm / Move Rows"),
  shortcut(key("Ctrl"), "+", key("C"), "Copy"),
  shortcut(key("Ctrl"), "+", key("V"), "Paste"),
  shortcut(key("Ctrl"), "+", key("X"), "Cut"),
  shortcut(key("Ctrl"), "+", key("Z"), "/", key("Y"), "Undo / Redo"),
  shortcut(key("Ctrl"), "+", key("S"), "Save"),
  shortcut(key("←"), key("↑"), key("→"), key("↓"), "Move"),
  shortcut(key("Tab"), "Move Columns")
)

legend_item <- function(class, description, cell = NULL) {
  shiny::div(
    class = "table-legend-item",
    shiny::span(class = paste("cell", class), cell),
    description
  )
}

table_legend <- shiny::div(
  class = "table-legend",
  legend_item("duplicated-names", "duplicated names"),
  legend_item("numeric-mass", "non-numeric mass values"),
  legend_item(
    "duplicated-mass",
    "masses of one entry within 2 × peak tolerance"
  ),
  legend_item(
    "duplicated-mass-between",
    "masses of different entries within 2 × peak tolerance"
  )
)

# With the count of excluded samples
sample_table_legend <- function(ns) {
  shiny::div(
    class = "table-legend",
    legend_item("duplicated-names", "duplicated compounds"),
    legend_item("numeric-mass", "unknown name"),
    legend_item(
      "duplicated-mass",
      "protein contains duplicated compound masses (proximity < peak tolerance)"
    ),
    legend_item(
      "sample-excluded sample-excluded-name",
      shiny::tagList(
        "excluded from the conversion (unticked)",
        shiny::uiOutput(ns("samples_table_exclusion"), inline = TRUE)
      ),
      "Sample"
    )
  )
}
