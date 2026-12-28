# app/view/conversion_main.R

box::use(
  shiny[moduleServer, NS],
)

box::use(
  app /
    logic /
    conversion_ui[
      conversion_declaration_ui,
      hits_col_picker,
      overview_compound_picker_options,
    ],
  app / logic / report[once_per_flush, report_server],
  app /
    logic /
    report_conversion[
      conv_report,
      conv_report_elements,
      conv_report_unavailable,
      conv_kinetic_complexes,
      conv_decon_params,
      conv_report_view,
    ],
  app / logic / conversion_colors[color_key],
  app / logic / conversion_labels[label_smart_clean, parse_log_lines],
  app / logic / conversion_spectra[overview_selection],
  app /
    logic /
    conversion_tables[
      set_selected_tab,
      sample_inclusion,
      conversion_input_result,
    ],
  app / logic / conversion_units[make_unit_view],
  app / logic / hit_search[is_complex_row],
  app /
    logic /
    hits_tables[
      hits_col_choices,
      sort_hits_table,
      transform_hits,
      table_view_col_choices,
    ],
  app /
    logic /
    kinetics_fit[
      add_kobs_binding_result,
      add_kinact_ki_result,
      select_complex_kinetics,
    ],
  app / logic / ui_components[asset_url, with_spinner],
  app / logic / logging[get_session_prefix, write_log],
  app / logic / help_modal[bind_help],
  app / logic / help_pages[conversion_help],
  app / view / conversion_binding[render_binding_interface],
  app / view / conversion_declaration[declaration_server],
  app / view / conversion_exports[setup_exports],
  app / view / conversion_hits[render_hits_interface],
  app / view / conversion_kinetics[render_kinetics_interface],
  app / view / conversion_summary[render_summary_interface],
)

#' @export
ui <- function(id) {
  ns <- NS(id)

  bslib::as_fill_carrier(shiny::div(
    class = "conversion-main-spinner",
    # Fits the Batch Control plates to their cards (batch_plate_heatmap())
    shiny::tags$script(src = asset_url("static/js/plate_heatmap.js")),
    shiny::tags$script(shiny::HTML(
      "
      (function() {
        var _kiwiClickObserver = null;

        function bindHeatmapClicks(inputId) {
          document.querySelectorAll(
            '.batch-heatmap-grid .js-plotly-plot:not([data-kiwiclick])'
          ).forEach(function(el) {
            el.setAttribute('data-kiwiclick', '1');
            el.on('plotly_click', function(d) {
              if (d && d.points && d.points.length > 0) {
                var pt = d.points[0];
                console.log('[KiwiMS] heatmap click x=' + pt.x + ' y=' + pt.y);
                Shiny.setInputValue(inputId, {x: pt.x, y: pt.y}, {priority: 'event'});
              }
            });
          });
        }

        // Sets the Included boxes of the Per-Concentration Fits table
        Shiny.addCustomMessageHandler('kiwi-check-rows', function(checked) {
          checked.forEach(function(on, i) {
            var box = document.getElementById('checkb_7_' + (i + 1));
            if (box) box.checked = on;
          });
        });

        Shiny.addCustomMessageHandler('kiwiMS_attachHeatmapClicks', function(msg) {
          var inputId = msg.inputId;

          // Bind any already-rendered elements immediately
          bindHeatmapClicks(inputId);

          // Replace the persistent observer so future renders (lazy outputs
          // that fire when the Batch Control tab becomes visible) are caught
          if (_kiwiClickObserver) _kiwiClickObserver.disconnect();
          _kiwiClickObserver = new MutationObserver(function() {
            bindHeatmapClicks(inputId);
          });
          _kiwiClickObserver.observe(document.body, {childList: true, subtree: true});
        });

        var _scatterClickObservers = {};

        function bindScatterClicks(inputId, plotElId) {
          var container = document.getElementById(plotElId);
          if (!container) return;
          var el = container.classList.contains('js-plotly-plot')
            ? container
            : container.querySelector('.js-plotly-plot');
          if (!el) return;

          // Remove previous handler before re-binding so Plotly re-renders
          // (which call newPlot and clear the event system) don't leave us
          // without a listener. Unlike heatmap tiles (recreated via renderUI),
          // this element persists in the DOM, so we cannot rely on an
          // already-bound attribute guard.
          if (el._kiwiScatterHandler) {
            try { el.removeListener('plotly_click', el._kiwiScatterHandler); } catch(e) {}
          }
          el._kiwiScatterHandler = function(d) {
            if (d && d.points && d.points.length > 0) {
              var pt = d.points[0];
              console.log('[KiwiMS] scatter click sample=' + pt.customdata);
              Shiny.setInputValue(inputId, {sample: pt.customdata}, {priority: 'event'});
            }
          };
          el.on('plotly_click', el._kiwiScatterHandler);
        }

        Shiny.addCustomMessageHandler('kiwiMS_attachScatterClicks', function(msg) {
          var inputId = msg.inputId;
          var plotElId = msg.plotElId;
          bindScatterClicks(inputId, plotElId);
          // Each plot gets its own observer so sending messages for multiple
          // plots does not disconnect the observers of the earlier ones.
          if (_scatterClickObservers[plotElId]) {
            _scatterClickObservers[plotElId].disconnect();
          }
          var obs = new MutationObserver(function() {
            bindScatterClicks(inputId, plotElId);
          });
          obs.observe(document.body, {childList: true, subtree: true});
          _scatterClickObservers[plotElId] = obs;
        });
      })();
    "
    )),
    with_spinner(shiny::uiOutput(ns("conversion_ui"), fill = TRUE)),
    # Persistent host for the result interfaces. Each Results Menu entry gets
    # its own panel that is filled the first time the entry is selected and
    # then kept in the DOM, so switching entries only moves the active class
    # instead of re-rendering the plots and tables. The panels are emptied
    # again when the results are reset. They lie over the declaration interface
    # and each other, all but the active one invisible.
    shiny::div(
      id = ns("result_interface_stack"),
      lapply(
        c("binding", "kinetics", "summary", "hits"),
        function(key) {
          bslib::as_fillable_container(shiny::div(
            class = "result-interface-panel",
            `data-iface` = key,
            shiny::uiOutput(ns(paste0("iface_", key)), fill = TRUE)
          ))
        }
      )
    )
  ))
}

#' @export
server <- function(
  id,
  conversion_sidebar_vars,
  deconvolution_main_vars,
  config_file,
  config_apply_trigger = NULL,
  restore = NULL
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Set file upload limit
    options(shiny.maxRequestSize = 10000 * 1024^2)

    render_trigger <- shiny::reactiveVal(0)
    show_completion_toast <- shiny::reactiveVal(NULL)
    manual_render_spectrum <- shiny::reactiveVal(0L)
    heatmap_pending_sample <- shiny::reactiveVal(NULL)
    stats_scatter_pending_sample <- shiny::reactiveVal(NULL)
    stats_boxplot_pending_sample <- shiny::reactiveVal(NULL)
    stats_violin_pending_sample <- shiny::reactiveVal(NULL)

    # Selection of the Overview tab of the Relative Binding interface: one
    # protein and the compounds picked for it. Held here rather than read from
    # the pickers, so a change of protein can swap the compounds in one step
    # instead of waiting for the compound picker to come back updated.
    overview_protein <- shiny::reactiveVal(NULL)
    overview_compounds <- shiny::reactiveVal(character(0))

    # Built annotated-spectrum figures, so returning to a selection that was
    # already drawn is instant. Per session on purpose: the cache key
    # describes the selection, not the dataset, so a shared cache could hand a
    # second session a figure built from someone else's results. For the same
    # reason it is emptied whenever the results are reset. Bounded, since a
    # built figure is several MB.
    spectrum_cache <- cachem::cache_mem(max_size = 256 * 1024^2)

    # "Fit Mass Range" on the spectrum on screen (static/js/webgl.js)
    fit_spectrum <- function(output_id, fit) {
      shinyjs::runjs(sprintf(
        "kiwiFitSpectrum('%s', %s);",
        session$ns(output_id),
        tolower(isTRUE(fit))
      ))
    }

    # Restored results are not announced as a finished analysis
    completion_toast_muted <- isTRUE(restore$has_results)

    # Declaration tables ----
    declaration <- declaration_server(
      input = input,
      output = output,
      session = session,
      ns = ns,
      conversion_sidebar_vars = conversion_sidebar_vars,
      deconvolution_main_vars = deconvolution_main_vars,
      config_file = config_file,
      config_apply_trigger = config_apply_trigger,
      restore = restore,
      # Defined below; not read before a result is overwritten
      reset_result_interfaces = reset_result_interfaces
    )
    declaration_vars <- declaration$declaration_vars
    trigger_kinact_ki <- declaration$trigger_kinact_ki
    conc_unit_selected <- declaration$conc_unit_selected
    time_unit_selected <- declaration$time_unit_selected
    protein_table_data <- declaration$protein_table_data
    compound_table_data <- declaration$compound_table_data
    sample_table_data <- declaration$sample_table_data
    restore_declaration_state <- declaration$restore_declaration_state
    unblock_ui <- declaration$unblock_ui
    config_apply_block <- declaration$config_apply_block

    # Conversion Results ------------------

    ## Reactive variables ----
    # Reactive values conversion_vars
    conversion_vars <- shiny::reactiveValues(
      modified_results = NULL,
      select_concentration = NULL,
      conc_colors = NULL,
      expand_helper = FALSE,
      hits_summary = NULL,
      hits_summary_adduct = NULL
    )

    # Reactive value to track current hits data frame
    hits_unified_current <- shiny::reactiveVal()
    hits_unified_raw <- shiny::reactiveVal()
    hits_pending_nav <- shiny::reactiveVal(NULL)

    # Raw data frames for table exports
    samples_table_view_raw <- shiny::reactiveVal()
    overview_table_view_raw <- shiny::reactiveVal()
    kobs_result_raw <- shiny::reactiveVal()

    # Concentration ticks not yet applied: rapid clicks in the Per-Concentration
    # Fits table collect here and refit once the clicking pauses. A list(select,
    # at): the time tells the same ticks, set again after a refusal, apart.
    kobs_selection_pending <- shiny::reactiveVal(NULL)
    kobs_selection_settled <- shiny::debounce(kobs_selection_pending, 600)

    ## Reactive functions ----
    # The results with the kinetics of the complex picked in the Results Menu.
    # Only the kinetics differ between complexes; the hits stay those of the
    # whole run.
    kinetics_result_list <- shiny::reactive({
      select_complex_kinetics(
        conversion_sidebar_vars$result_list(),
        conversion_sidebar_vars$complex()
      )
    })

    # Infer kinact/KI result from selected samples
    kinact_ki_result <- shiny::reactive({
      shiny::req(conversion_sidebar_vars$result_list())

      if (is.null(conversion_vars$modified_results)) {
        result_list <- kinetics_result_list()
      } else {
        # No overlay here: putting it up and sleeping a second to let it
        # appear blocked the same process, so it could never be sent. The
        # release stays, for an overlay a button's onclick put up.
        result_list <- conversion_vars$modified_results

        unblock_ui()
      }

      return(result_list$kinact_ki_result)
    })

    ## Render conversion results interface ----

    ### Result interface panels ----
    # The four Results Menu entries each own a panel in the persistent
    # #result_interface_stack container. A panel is filled the first time its
    # entry is selected and then stays in the DOM; every later switch only
    # moves the active class, so the plots, tables and spectra behind it are
    # never recomputed. The panels are emptied again when the results are
    # reset, which also keeps stale figures from flashing up while the next
    # analysis renders.
    iface_keys <- c("binding", "kinetics", "summary", "hits")

    iface_state <- new.env(parent = emptyenv())
    iface_state$built <- character(0)
    iface_state$observers <- list()
    # The inputs there were before the first panel of a result was built, and
    # every input a result has added since (see wipe_result_state())
    iface_state$input_baseline <- NULL
    iface_state$result_inputs <- character(0)

    # Observers created while building a panel belong to that build. They are
    # destroyed on reset; otherwise every re-run would stack another copy on
    # the same inputs, and copies updating their own inputs loop forever.
    track_iface_observer <- function(observer) {
      iface_state$observers <- c(iface_state$observers, list(observer))
      invisible(observer)
    }

    # The columns picked in a hits table column picker (hits_col_picker()),
    # starting at its default. Only a change re-renders the table: a picker in
    # a settings popover is bound on its first opening only and then reports
    # the default it already has.
    picked_cols <- function(id, selected) {
      cols <- shiny::reactiveVal(selected)
      track_iface_observer(shiny::observeEvent(
        input[[id]],
        {
          if (!identical(cols(), input[[id]])) {
            cols(input[[id]])
          }
        },
        ignoreInit = TRUE,
        ignoreNULL = FALSE
      ))
      cols
    }

    # The columns of a Table View: Binding [%], and Preferred while the rows
    # shown (`shown()`, a subset of hits_summary) have a reading that was not
    # preferred. The picker (`<id>` swapped for `<id>_ui`, rendered when its
    # popover is first opened) follows that default; picks are kept until the
    # default changes.
    table_view_cols <- function(id, hits_summary, units, shown) {
      choices <- hits_col_choices(hits_summary, units)$choices
      default_cols <- function() {
        table_view_col_choices(hits_summary, shown(), units)$selected
      }

      default <- shiny::reactiveVal(shiny::isolate(default_cols()))
      track_iface_observer(shiny::observe(default(default_cols())))

      cols <- picked_cols(id, shiny::isolate(default()))
      track_iface_observer(shiny::observeEvent(
        default(),
        cols(default()),
        ignoreInit = TRUE
      ))

      output[[sub("select$", "ui", id)]] <- shiny::renderUI(
        hits_col_picker(ns(id), list(choices = choices, selected = default()))
      )
      cols
    }

    # The plots colour either compounds or samples; a sample's colour may
    # stand for its concentration, time or protein (see overview_colors())
    color_mode <- function(variable) {
      if (identical(variable, "Compounds")) "Compounds" else "Samples"
    }

    iface_key <- function(analysis_select) {
      switch(
        as.character(analysis_select),
        "1" = "summary",
        "2" = "binding",
        "3" = "kinetics",
        "4" = "hits",
        NULL
      )
    }

    # The panel outputs are never suspended: an unfilled panel has no size and
    # an inactive one is only hidden visually, and in both cases Shiny would
    # otherwise refuse to render (or re-render) their content.
    lapply(iface_keys, function(key) {
      output[[paste0("iface_", key)]] <- shiny::renderUI(NULL)
      shiny::outputOptions(
        output,
        paste0("iface_", key),
        suspendWhenHidden = FALSE
      )
    })

    # Inactive panels keep their box size and stay "visible" to Shiny (they are
    # only made transparent to the eye and to the pointer) so the outputs they
    # contain are not suspended and do not re-execute when shown again.
    set_active_result_interface <- function(key) {
      shinyjs::runjs(sprintf(
        paste0(
          "(function(){var s=document.getElementById('%s'); if(!s) return;",
          "Array.prototype.forEach.call(s.children,function(c){",
          "c.classList.toggle('result-interface-panel--active',",
          "c.getAttribute('data-iface') === '%s');});",
          "window.dispatchEvent(new Event('resize'));})();"
        ),
        ns("result_interface_stack"),
        if (is.null(key)) "" else key
      ))
    }

    ### Wiping a result ----
    # Emptying the panels removes their elements, but not what Shiny keeps of
    # them: the server keeps the last value of every input, and the browser the
    # last value of every output. A panel built for the next result has the
    # same ids, so it rendered the old figures from the browser's copy for as
    # long as the new ones took, and its observers read the old picks (the
    # Group By of a result with many compounds stayed on "Compound" for one
    # with a single compound). Everything a result added is therefore dropped
    # on both sides. What a result added is what was not there when its first
    # panel was built: the declaration's inputs and outputs stay, as do the
    # export handlers, registered once per session (setup_plot_dl()).
    result_js_state <- paste0(
      "var st = (window.kiwiResultState = window.kiwiResultState || {});",
      "st = st[p] = st[p] || {known: {}};"
    )

    mark_result_baseline <- function() {
      iface_state$input_baseline <- setdiff(
        shiny::isolate(names(input)),
        iface_state$result_inputs
      )
      shinyjs::runjs(sprintf(
        paste0(
          "(function(p){",
          result_js_state,
          "st.baseline = {};",
          "var app = Shiny.shinyapp;",
          "[app.$values, app.$errors].forEach(function(store){",
          "Object.keys(store || {}).forEach(function(k){",
          "if (k.indexOf(p) === 0 && !st.known[k]) st.baseline[k] = true;",
          "});});})('%s');"
        ),
        ns("")
      ))
    }

    # Drops the browser's copies of the outputs in the panel `key`
    forget_panel_outputs <- function(key) {
      shinyjs::runjs(sprintf(
        paste0(
          "(function(){var s=document.getElementById('%s'); if(!s) return;",
          "var panel = s.querySelector('[data-iface=\"%s\"]'); if(!panel) return;",
          "var app = Shiny.shinyapp;",
          "panel.querySelectorAll('.shiny-bound-output').forEach(function(el){",
          "if (!el.id || el.id.indexOf('%s') === 0 ||",
          "el.classList.contains('shiny-download-link')) return;",
          "delete app.$values[el.id]; if (app.$errors) delete app.$errors[el.id];",
          "});})();"
        ),
        ns("result_interface_stack"),
        key,
        ns("iface_")
      ))
    }

    wipe_result_state <- function() {
      # Inputs: cleared on the server at once, so nothing built afterwards
      # reads them, and in the browser, whose record of what it last sent
      # would otherwise hold back a value equal to the old one
      ids <- iface_state$result_inputs
      if (!is.null(iface_state$input_baseline)) {
        ids <- union(
          ids,
          setdiff(shiny::isolate(names(input)), iface_state$input_baseline)
        )
      }
      iface_state$result_inputs <- ids
      if (length(ids) > 0) {
        session$manageInputs(
          stats::setNames(vector("list", length(ids)), ns(ids)),
          now = TRUE
        )
      }

      # Outputs: the browser's copies of everything not in the baseline. The
      # export handlers (dl_*) and the panel containers stay.
      shinyjs::runjs(sprintf(
        paste0(
          "(function(p, inputs){",
          result_js_state,
          "var app = Shiny.shinyapp;",
          "if (st.baseline) {",
          "var keep = [p + 'dl_', p + 'iface_'];",
          "[app.$values, app.$errors].forEach(function(store){",
          "Object.keys(store || {}).forEach(function(k){",
          "if (k.indexOf(p) !== 0 || st.baseline[k]) return;",
          "if (keep.some(function(q){ return k.indexOf(q) === 0; })) return;",
          "st.known[k] = true; delete store[k];",
          "});});}",
          "inputs.forEach(function(id){ Shiny.setInputValue(id, null); });",
          "})('%s', %s);"
        ),
        ns(""),
        jsonlite::toJSON(ns(ids))
      ))

      # Server-side state of the result
      conversion_vars$modified_results <- NULL
      conversion_vars$select_concentration <- NULL
      conversion_vars$conc_colors <- NULL
      conversion_vars$expand_helper <- FALSE
      conversion_vars$hits_summary <- NULL
      conversion_vars$hits_summary_adduct <- NULL
      conversion_vars$formatted_hits <- NULL
      conversion_vars$concentrations <- NULL
      conversion_vars$units <- NULL
      conversion_vars$color_key <- NULL
      hits_unified_current(NULL)
      hits_unified_raw(NULL)
      hits_pending_nav(NULL)
      samples_table_view_raw(NULL)
      overview_table_view_raw(NULL)
      kobs_result_raw(NULL)
      kobs_selection_pending(NULL)
      heatmap_pending_sample(NULL)
      stats_scatter_pending_sample(NULL)
      stats_boxplot_pending_sample(NULL)
      stats_violin_pending_sample(NULL)
      overview_protein(NULL)
      overview_compounds(character(0))
      spectrum_cache$reset()
      invisible(NULL)
    }

    # Ids of the outputs a withSpinner() wraps in `ui`
    spinner_output_ids <- function(x) {
      if (inherits(x, "shiny.tag")) {
        cls <- htmltools::tagGetAttribute(x, "class")
        if (!is.null(cls) &&
          "shiny-spinner-output-container" %in% strsplit(cls, " +")[[1]]) {
          return(unlist(lapply(x$children, function(child) {
            if (inherits(child, "shiny.tag")) {
              htmltools::tagGetAttribute(child, "id")
            }
          })))
        }
        return(spinner_output_ids(x$children))
      }
      if (is.list(x)) {
        return(unlist(lapply(x, spinner_output_ids)))
      }
      NULL
    }

    render_result_interface <- function(key, ui) {
      # The first panel of a result: what exists now is not the result's
      if (length(iface_state$built) == 0) {
        mark_result_baseline()
      }
      # A panel built again (the kinetics of another complex) would show the
      # figures of its last build until the new ones arrive
      forget_panel_outputs(key)
      # shinycssloaders shows a spinner on binding only for an output it has
      # not seen a value of yet; one known from an earlier build (the result
      # before a reset) showed none until it began recalculating, so cards
      # still waiting their turn sat empty. Their spinners are reset here,
      # before the panel arrives, as on a first build.
      for (id in spinner_output_ids(ui)) {
        shinycssloaders::showSpinner(sub(ns(""), "", id, fixed = TRUE))
      }
      # The declaration interface and the result panels are mutually
      # exclusive; clearing it here also keeps its tab ids unique. It is
      # emptied in the browser at once too: the emptied output arrives with
      # the panel, which the browser can insert first.
      shinyjs::runjs(sprintf(
        paste0(
          "(function(){var el=document.getElementById('%s');",
          "if(el && el.children.length){Shiny.unbindAll(el); el.innerHTML='';}",
          "})();"
        ),
        ns("conversion_ui")
      ))
      output$conversion_ui <- shiny::renderUI(NULL)
      output[[paste0("iface_", key)]] <- shiny::renderUI(ui)
      iface_state$built <- unique(c(iface_state$built, key))
      set_active_result_interface(key)
    }

    reset_result_interfaces <- function() {
      lapply(iface_state$observers, function(observer) observer$destroy())
      iface_state$observers <- list()
      lapply(iface_state$kinetics_observers, function(observer) {
        observer$destroy()
      })
      iface_state$kinetics_observers <- NULL
      iface_state$built <- character(0)
      iface_state$overview_choices <- NULL
      iface_state$overview_nav <- NULL
      iface_state$kinetics_nav <- NULL
      iface_state$kinetics_fitted_conc <- NULL
      iface_state$complex <- NULL
      # The report would hand the next run the proteoform fit of this one
      iface_state$proteoform_fit <- NULL
      iface_state$proteoform_complex <- NULL
      iface_state$result_token <- NULL

      # Before the panels are emptied: their observers are gone, so nothing
      # reacts to the inputs being cleared
      wipe_result_state()

      # Empty the panels in the browser at once. The emptied outputs below
      # arrive with the flush, together with the declaration interface a reset
      # renders next, which the browser can insert first - its inputs would
      # meet the panels' (both have "tabs") and the old content would linger
      # while it is built.
      shinyjs::runjs(sprintf(
        paste0(
          "(function(){var s=document.getElementById('%s'); if(!s) return;",
          "s.querySelectorAll('.result-interface-panel > .shiny-html-output')",
          ".forEach(function(el){Shiny.unbindAll(el); el.innerHTML='';});})();"
        ),
        ns("result_interface_stack")
      ))
      lapply(iface_keys, function(key) {
        output[[paste0("iface_", key)]] <- shiny::renderUI(NULL)
      })
      set_active_result_interface(NULL)
      invisible(NULL)
    }

    ### Navigation into the result panels ----
    # Point the Overview compound picker at the compounds of the selection's
    # protein (`choices` from overview_choices())
    update_overview_compound_picker <- function(choices, sel) {
      cmps <- if (is.na(sel$protein)) {
        data.frame(compound = character(0), hit = logical(0))
      } else {
        choices$compounds[[sel$protein]]
      }
      shinyWidgets::updatePickerInput(
        session,
        "overview_compound_picker",
        choices = cmps$compound,
        selected = sel$compounds,
        choicesOpt = list(subtext = ifelse(cmps$hit, "", "No hits")),
        options = overview_compound_picker_options(nrow(cmps) > 0)
      )
    }

    # Show `protein` with `compounds` (NULL: all of its compounds) in the
    # Overview tab of the Relative Binding interface. A panel not built yet is
    # built with this selection, the Overview being its first tab.
    navigate_overview <- function(protein, compounds = NULL) {
      choices <- iface_state$overview_choices
      if (!"binding" %in% iface_state$built || is.null(choices)) {
        iface_state$overview_nav <- list(
          protein = protein,
          compounds = compounds
        )
        return(invisible(NULL))
      }

      sel <- overview_selection(choices, protein, compounds)
      overview_protein(sel$protein)
      overview_compounds(sel$compounds)
      shinyWidgets::updatePickerInput(
        session,
        "overview_protein_picker",
        selected = sel$protein
      )
      update_overview_compound_picker(choices, sel)
      set_selected_tab("Overview", session)
      invisible(NULL)
    }

    # Open the Concentrations tab of the Kinetic Analysis on `conc`, a fitted
    # concentration, for the complex `key` (NULL: the one picked in the
    # Results Menu). The complex is picked in the Results Menu, which rebuilds
    # the panel; a panel still to be built opens on the concentration itself.
    navigate_kinetics <- function(conc, key = NULL) {
      result_list <- shiny::isolate(conversion_sidebar_vars$result_list())
      if (!length(result_list$kinetics)) {
        return(invisible(NULL))
      }
      if (!is.null(key) && !key %in% names(result_list$kinetics)) {
        key <- NULL
      }

      if (
        !is.null(key) &&
          !identical(key, shiny::isolate(conversion_sidebar_vars$complex()))
      ) {
        shinyWidgets::updatePickerInput(
          session$rootScope(),
          sub("conversion_main", "conversion_sidebar", ns("complex"), fixed = TRUE),
          selected = key
        )
      }

      if (
        "kinetics" %in% iface_state$built &&
          (is.null(key) || identical(key, iface_state$complex))
      ) {
        iface_state$kinetics_nav <- NULL
        if (conc %in% iface_state$kinetics_fitted_conc) {
          shinyWidgets::updatePickerInput(
            session,
            "conc_tab_select",
            selected = conc
          )
          set_selected_tab("Concentrations", session, id = "kinetics_tabs")
        }
      } else {
        iface_state$kinetics_nav <- list(
          complex = key,
          conc = conc,
          time = Sys.time()
        )
      }
      invisible(NULL)
    }

    # Activate observer on analysis launch
    shiny::observe(
      {
        shiny::req(results_observer)

        if (is.null(conversion_sidebar_vars$result_list())) {
          results_observer$suspend()
        } else {
          results_observer$resume()
        }
      },
      label = "Results Observer Activation"
    )

    # Observer rendering UI on conditions
    results_observer <- shiny::observe(
      {
        result_list <- kinetics_result_list()

        analysis_select <- conversion_sidebar_vars$analysis_select()
        shiny::req(length(analysis_select) > 0)

        iface <- iface_key(analysis_select)

        # Panels of another result are wiped first, also when it arrives
        # without the reset in between (this observer is suspended while
        # there is no result, so it may never have seen that)
        run_result <- shiny::isolate(conversion_sidebar_vars$result_list())
        result_token <- if (!is.null(run_result)) {
          rlang::obj_address(run_result)
        }
        if (
          !is.null(result_token) &&
            !identical(result_token, iface_state$result_token)
        ) {
          if (length(iface_state$built) > 0) {
            reset_result_interfaces()
          }
          iface_state$result_token <- result_token
        }

        # Another complex picked: the kinetics panel is built anew for it, the
        # other panels do not depend on the complex
        complex <- result_list$kinetics_complex$key
        if (!identical(complex, iface_state$complex)) {
          iface_state$complex <- complex
          iface_state$built <- setdiff(iface_state$built, "kinetics")
        }

        # Nothing to build: the selected interface is already rendered, so the
        # switch is a pure visibility change and needs no blocking overlay.
        if (
          !is.null(result_list) &&
            !is.null(iface) &&
            iface %in% iface_state$built
        ) {
          set_active_result_interface(iface)
          return(invisible(NULL))
        }

        # Block UI until the interface is drawn, or failed to be
        session$sendCustomMessage("kiwi-hold", list(name = "results"))

        shiny::isolate({
          run_kinact_ki <- conversion_sidebar_vars$run_kinact_ki()
          select_concentration <- conversion_vars$select_concentration
        })

        if (is.null(result_list)) {
          #### Reset results ui elements ----

          # Drop the mounted result panels so their figures cannot flash up
          # again when the next analysis renders
          reset_result_interfaces()

          # Null kinetics interface
          output$kinact <- NULL
          output$Ki <- NULL
          output$Kinact_Ki <- NULL
          output$kobs_result <- NULL
          output$proteoform_kobs_plot <- NULL
          output$proteoform_paired_plot <- NULL
          output$proteoform_table <- NULL
          output$binding_plot <- NULL
          output$kobs_plot <- NULL

          output$conc_tab_kobs_value <- NULL
          output$conc_tab_plateau_value <- NULL
          output$conc_tab_reached_value <- NULL
          output$conc_tab_hits <- NULL
          output$conc_tab_binding_plot <- NULL
          output$conc_tab_spectra <- NULL

          # Reset render trigger so bindEvent-guarded plots don't fire stale data
          render_trigger(0)
          manual_render_spectrum(0L)
          show_completion_toast(NULL)

          # The cached spectra are keyed by selection, not by dataset
          spectrum_cache$reset()
          overview_protein(NULL)
          overview_compounds(character(0))
          iface_state$overview_nav <- NULL
          iface_state$kinetics_nav <- NULL

          # Null binding interface
          output$hits_unified_tab <- NULL
          output$samples_selected_protein <- NULL
          output$samples_quality <- NULL
          output$samples_compound_distribution_ui <- NULL
          output$samples_present_compounds_na <- NULL
          output$samples_compound_distribution <- NULL
          output$samples_annotated_spectrum <- NULL
          output$samples_table_view <- NULL
          output$overview_protein_mass_shifts <- NULL
          output$overview_compound_mass_shifts <- NULL
          output$overview_distribution_ui <- NULL
          output$overview_distribution_na <- NULL
          output$overview_compound_distribution <- NULL
          output$overview_spectrum_container <- NULL
          output$overview_spectrum_na <- NULL
          output$overview_spectrum_prompt <- NULL
          output$overview_annotated_spectrum <- NULL
          output$overview_table_view <- NULL
          output$color_variable_ui <- NULL

          # Null summary interface
          output$summary_protocol <- NULL
          output$stats_histogram <- NULL
          output$stats_boxplot <- NULL
          output$stats_scatter <- NULL
          output$stats_violin <- NULL
          output$batch_heatmap_cards <- NULL
          lapply(
            c(
              "batch_heatmap_total_pct",
              "batch_heatmap_pct_cmp",
              "batch_heatmap_compound",
              "batch_heatmap_protein",
              "batch_heatmap_concentration",
              "batch_heatmap_time"
            ),
            function(id) output[[id]] <- NULL
          )
          lapply(
            c(
              "pstat_n_samples",
              "pstat_n_proteins",
              "pstat_n_compounds",
              "pstat_n_hits",
              "pstat_hits_per_sample",
              "pstat_correct",
              "pstat_correct_stat",
              "pstat_unmatched",
              "pstat_unmatched_stat",
              "pstat_peak_tol",
              "pstat_max_stoich",
              "pstat_alerts",
              "pstat_warnings"
            ),
            function(id) output[[id]] <- NULL
          )

          #### Render declaration ui ----
          output$conversion_ui <- shiny::renderUI(
            conversion_declaration_ui(
              ns,
              proteins_status = "confirmed",
              compounds_status = "confirmed",
              samples_status = "confirmed",
              conc_unit = shiny::isolate(conc_unit_selected()),
              time_unit = shiny::isolate(time_unit_selected())
            )
          )

          # Mark all tabs saved, lock the sample inputs, select samples tab
          restore_declaration_state(TRUE, TRUE, TRUE)
        } else if (!is.null(result_list)) {
          shiny::req(!is.null(iface))

          ### Compute hits summary ----
          hits_summary <- transform_hits(result_list$"hits_summary")

          # Get concentration and time units
          units <- c(
            names(hits_summary)[grep("Conc.", names(hits_summary))],
            names(hits_summary)[grep("Time", names(hits_summary))]
          )
          if (length(units) == 2) {
            names(units) <- c("Concentration", "Time")
          }

          conversion_vars$units <- units

          # Rearrange hits summary
          if (length(units) == 2) {
            hits_summary <- hits_summary |>
              dplyr::mutate(dplyr::across(all_of(unname(units)), as.numeric)) |>
              dplyr::arrange(
                `Protein`,
                `Cmp Name`,
                as.numeric(!!rlang::sym(units[["Concentration"]])),
                as.numeric(!!rlang::sym(units[["Time"]]))
              )
          } else {
            hits_summary <- hits_summary |>
              dplyr::arrange(
                `Protein`,
                `Cmp Name`,
                `Tot. Binding [%]`,
                `Binding [%]`,
                `Sample ID`
              )
          }

          #### Append truncated sample IDs ----
          # Create a mapping data frame
          mapping <- data.frame(
            original = unique(hits_summary$`Sample ID`),
            truncated = label_smart_clean(unique(
              hits_summary$`Sample ID`
            ))
          )

          # Add column with truncated IDs
          hits_summary$truncSample_ID <- mapping$truncated[match(
            hits_summary$`Sample ID`,
            mapping$original
          )]
          conversion_vars$hits_summary <- hits_summary

          # Colours of the result, fixed from all of it before any view
          # filters it (see color_key()): every interface and export reads
          # them from here
          ckey <- color_key(
            hits_summary,
            sample_order = sort_hits_table(hits_summary, units)$`Sample ID`
          )
          conversion_vars$color_key <- ckey

          bslib::update_switch(
            "stats_boxplot_show_points",
            value = nrow(hits_summary) <= 100,
            session = session
          )

          # Without concentrations the spectra are never grouped by
          # concentration, so the switch that undoes that grouping has nothing
          # to offer and stays out of the settings popovers.
          conc_col <- names(hits_summary)[
            grep("Conc.", names(hits_summary), fixed = TRUE)
          ][1]
          has_concentration <- !is.na(conc_col) &&
            any(!is.na(suppressWarnings(as.numeric(hits_summary[[conc_col]]))))

          ### Render result interfaces ----
          if (iface == "binding") {
            render_binding_interface(
              input = input,
              output = output,
              session = session,
              ns = ns,
              render_trigger = render_trigger,
              manual_render_spectrum = manual_render_spectrum,
              overview_protein = overview_protein,
              overview_compounds = overview_compounds,
              spectrum_cache = spectrum_cache,
              fit_spectrum = fit_spectrum,
              protein_table_data = protein_table_data,
              compound_table_data = compound_table_data,
              hits_pending_nav = hits_pending_nav,
              samples_table_view_raw = samples_table_view_raw,
              overview_table_view_raw = overview_table_view_raw,
              iface_state = iface_state,
              track_iface_observer = track_iface_observer,
              table_view_cols = table_view_cols,
              color_mode = color_mode,
              render_result_interface = render_result_interface,
              update_overview_compound_picker = update_overview_compound_picker,
              result_list = result_list,
              hits_summary = hits_summary,
              units = units,
              mapping = mapping,
              ckey = ckey,
              has_concentration = has_concentration,
              run_kinact_ki = run_kinact_ki
            )
          } else if (iface == "kinetics") {
            drawn <- render_kinetics_interface(
              input = input,
              output = output,
              session = session,
              ns = ns,
              fit_spectrum = fit_spectrum,
              conversion_vars = conversion_vars,
              kobs_result_raw = kobs_result_raw,
              kobs_selection_pending = kobs_selection_pending,
              kinact_ki_result = kinact_ki_result,
              iface_state = iface_state,
              track_iface_observer = track_iface_observer,
              render_result_interface = render_result_interface,
              result_list = result_list,
              hits_summary = hits_summary,
              units = units,
              ckey = ckey
            )
            if (isFALSE(drawn)) {
              return(invisible(NULL))
            }
          } else if (iface == "summary") {
            render_summary_interface(
              input = input,
              output = output,
              session = session,
              ns = ns,
              conversion_sidebar_vars = conversion_sidebar_vars,
              heatmap_pending_sample = heatmap_pending_sample,
              stats_scatter_pending_sample = stats_scatter_pending_sample,
              stats_boxplot_pending_sample = stats_boxplot_pending_sample,
              stats_violin_pending_sample = stats_violin_pending_sample,
              protein_table_data = protein_table_data,
              compound_table_data = compound_table_data,
              conversion_vars = conversion_vars,
              track_iface_observer = track_iface_observer,
              render_result_interface = render_result_interface,
              result_list = result_list,
              hits_summary = hits_summary
            )
          } else if (iface == "hits") {
            render_hits_interface(
              input = input,
              output = output,
              session = session,
              ns = ns,
              conversion_sidebar_vars = conversion_sidebar_vars,
              declaration_vars = declaration_vars,
              protein_table_data = protein_table_data,
              compound_table_data = compound_table_data,
              hits_unified_current = hits_unified_current,
              hits_unified_raw = hits_unified_raw,
              hits_pending_nav = hits_pending_nav,
              track_iface_observer = track_iface_observer,
              picked_cols = picked_cols,
              color_mode = color_mode,
              render_result_interface = render_result_interface,
              navigate_overview = navigate_overview,
              navigate_kinetics = navigate_kinetics,
              result_list = result_list,
              hits_summary = hits_summary,
              units = units,
              ckey = ckey
            )
          }

          # Counted over the whole run: the kinetics panel narrows
          # hits_summary to the picked complex, and a changed count would
          # announce a finished analysis on every switch of the complex
          n_hits_detected <- sum(is_complex_row(conversion_vars$hits_summary))
          if (!identical(show_completion_toast(), n_hits_detected)) {
            show_completion_toast(n_hits_detected)
          }
        }
      },
      suspended = TRUE,
      label = "Conditional Results Rendering"
    )

    shiny::observeEvent(
      show_completion_toast(),
      {
        n_hits <- show_completion_toast()
        shiny::req(!is.null(n_hits))
        # Results restored after a dropped connection were not just computed
        if (completion_toast_muted) {
          completion_toast_muted <<- FALSE
          return()
        }
        shinyWidgets::show_toast(
          title = "Analysis completed",
          text = paste0(n_hits, " hit(s) detected."),
          type = "success",
          timer = 4000,
          timerProgressBar = TRUE
        )
      },
      ignoreNULL = TRUE,
      ignoreInit = TRUE
    )

    ## Hits pending navigation observer ----
    # Fires after a click on a sample in the unified Hits table switched
    # analysis_select. Waits for the Relative Binding interface to render, then
    # picks the sample and opens the Sample View. Protein, compound and
    # concentration clicks set their selection directly (navigate_overview(),
    # navigate_kinetics()).
    shiny::observe({
      nav <- hits_pending_nav()
      shiny::req(!is.null(nav), identical(nav$type, "sample"))
      shiny::req(conversion_sidebar_vars$analysis_select() == 2)
      shiny::req(!is.null(input$conversion_sample_picker))

      shinyWidgets::updatePickerInput(
        session,
        "conversion_sample_picker",
        selected = nav$value
      )
      set_selected_tab("Sample View", session)
      hits_pending_nav(NULL)
    })

    setup_exports(
      input = input,
      output = output,
      session = session,
      ns = ns,
      conversion_sidebar_vars = conversion_sidebar_vars,
      overview_protein = overview_protein,
      overview_compounds = overview_compounds,
      conversion_vars = conversion_vars,
      samples_table_view_raw = samples_table_view_raw,
      overview_table_view_raw = overview_table_view_raw,
      kobs_result_raw = kobs_result_raw,
      color_mode = color_mode
    )

    ## Events for conversion result interface ----

    ### Re-render the Relative Binding views on another colour variable ----
    # Only on a change of the variable itself. A built panel stays rendered
    # while other interfaces or tabs are shown, so switching the Results Menu
    # must not trigger it; a newly built panel renders on its own, and the
    # variable arriving with it (or changing from the previous build's) counts
    # as a change.
    shiny::observeEvent(
      input$color_variable,
      {
        shiny::req(conversion_vars$hits_summary, input$color_variable)
        render_trigger(render_trigger() + 1)
      },
      ignoreInit = TRUE,
      label = "Color Variable Change"
    )

    ### Recalculate results depending on excluded concentrations ----
    shiny::observeEvent(
      input[["kobs_result_cell_edit"]],
      {
        # Resolve row index to concentration name to avoid positional offset bugs
        result_list_local <- kinetics_result_list()
        shiny::req(result_list_local)
        all_conc <- rownames(
          result_list_local$binding_kobs_result$kobs_result_table
        )
        edited_conc <- all_conc[input[["kobs_result_cell_edit"]]$row]
        shiny::req(!is.null(edited_conc), !is.na(edited_conc))

        # Build on the ticks still waiting to be applied, if any
        select <- kobs_selection_pending()$select %||%
          conversion_vars$select_concentration

        # Expand the selection if this concentration is not yet tracked
        if (!(edited_conc %in% names(select))) {
          new_entry <- TRUE
          names(new_entry) <- edited_conc
          select <- c(select, new_entry)
        }

        select[edited_conc] <- input[["kobs_result_cell_edit"]]$value
        kobs_selection_pending(list(select = select, at = Sys.time()))
      },
      ignoreInit = TRUE,
      label = "Concentration Selection Tick"
    )

    # Refit the kinetics of the picked complex on the ticked concentrations.
    # NULL when none of them could be fitted.
    refit_concentrations <- function(select) {
      result_list <- kinetics_result_list()
      units <- conversion_vars$units

      # Transformed units argument
      units_adapt <- c(
        Concentration = gsub(".*\\[(.+)\\].*", "\\1", units[["Concentration"]]),
        Time = gsub(".*\\[(.+)\\].*", "\\1", units[["Time"]])
      )

      result_list$binding_kobs_result <- add_kobs_binding_result(
        result_list$kinetics_hits %||% result_list$hits_summary,
        concentrations_select = names(select)[which(select)],
        units = units_adapt,
        conc_time = units
      )
      if (nrow(result_list$binding_kobs_result$kobs_result_table) == 0) {
        return(NULL)
      }

      result_list$kinact_ki_result <- add_kinact_ki_result(
        result_list,
        units = units_adapt,
        settings = result_list$settings$kinetics
      )
      result_list
    }

    # Everything of the Binding tab that follows the ticks
    kinetics_outputs <- c(
      "binding_plot",
      "kobs_plot",
      "kinact",
      "Ki",
      "Kinact_Ki"
    )

    shiny::observeEvent(
      kobs_selection_settled(),
      {
        select <- kobs_selection_settled()$select
        applied <- conversion_vars$select_concentration
        kobs_selection_pending(NULL)

        # Ticked back to the applied selection: nothing to refit
        if (identical(select, applied)) {
          return(NULL)
        }

        # A selection that cannot be fitted is taken back in the table, whose
        # ticks always say what the cards and plots show
        refuse <- function(message) {
          shinyWidgets::show_toast(message, type = "warning", timer = 3000)
          rows <- rownames(
            kinetics_result_list()$binding_kobs_result$kobs_result_table
          )
          session$sendCustomMessage(
            "kiwi-check-rows",
            as.list(!(unname(applied[rows]) %in% FALSE))
          )
        }

        if (sum(select) < 3) {
          refuse("≥ 3 concentrations needed")
          return(NULL)
        }

        # With all of them the results are those of the run
        result_list <- NULL
        if (!all(select)) {
          # The refit takes seconds. Both messages leave at once, unlike those
          # of shinyjs, which wait for the end of this observer: the page is
          # held (static/js/hold.js) and all outputs show their spinner from
          # here on, not one by one as Shiny gets to them.
          session$sendCustomMessage("kiwi-hold", list(name = "kinetics"))
          lapply(kinetics_outputs, shinycssloaders::showSpinner)

          result_list <- tryCatch(
            refit_concentrations(select),
            error = function(e) {
              write_log(
                paste("Refit of the kinetics failed:", conditionMessage(e)),
                level = "ERROR"
              )
              NULL
            }
          )
          if (is.null(result_list)) {
            lapply(kinetics_outputs, shinycssloaders::hideSpinner)
            refuse("These concentrations could not be fitted")
            return(NULL)
          }
        }

        # Set together, once the refit is there: what reads only one of them
        # would otherwise be redrawn ahead of the rest
        conversion_vars$select_concentration <- select
        conversion_vars$modified_results <- result_list
      },
      ignoreInit = TRUE,
      label = "Concentration Selection Refit"
    )

    # Report ----
    # Everything the report reads, taken from the result and from the view
    # the results are shown in. The result interfaces need not have been
    # opened: what they would set is derived here as they derive it.
    conv_report_context <- once_per_flush(session, function() {
      result_list <- conversion_sidebar_vars$result_list()
      hits <- conversion_vars$hits_summary
      units <- conversion_vars$units
      if (is.null(hits)) {
        hits <- transform_hits(result_list$hits_summary)
        units <- c(
          names(hits)[grep("Conc.", names(hits), fixed = TRUE)],
          names(hits)[grep("Time", names(hits))]
        )
        if (length(units) == 2) {
          names(units) <- c("Concentration", "Time")
          hits[units] <- lapply(hits[units], as.numeric)
        }
        hits <- sort_hits_table(hits, units)
        ids <- unique(hits$`Sample ID`)
        hits$truncSample_ID <- label_smart_clean(ids)[match(
          hits$`Sample ID`,
          ids
        )]
      }
      key <- conversion_vars$color_key %||%
        color_key(hits, sample_order = sort_hits_table(hits, units)$`Sample ID`)

      log <- conversion_sidebar_vars$console_log_snapshot()
      settings <- result_list$settings %||% list(
        peak_tolerance = conversion_sidebar_vars$peak_tolerance(),
        hit_preference = conversion_sidebar_vars$hit_preference()
      )
      samples <- sample_table_data()

      list(
        result_list = result_list,
        hits = hits,
        units = units,
        key = key,
        unit_view = if (length(units) == 2) {
          make_unit_view(
            units,
            conc_unit = input$conc_unit_results,
            time_unit = input$time_unit_results
          )
        },
        settings = settings,
        decon_params = conv_decon_params(result_list),
        protein_table = protein_table_data(),
        compound_table = compound_table_data(),
        sample_table = sample_table_data(),
        excluded_samples = if (!is.null(samples)) {
          as.character(samples$Sample[!sample_inclusion(samples)])
        },
        log = log,
        log_counts = if (length(log)) parse_log_lines(log),
        # Every element is drawn with the settings of its card
        view = conv_report_view(input, hits, units, key, result_list$hits_summary),
        current_complex = conversion_sidebar_vars$complex(),
        modified_results = conversion_vars$modified_results,
        proteoform_fit = if (
          identical(iface_state$proteoform_complex, conversion_sidebar_vars$complex())
        ) {
          tryCatch(iface_state$proteoform_fit(), error = function(e) NULL)
        }
      )
    })

    conv_report_ui <- report_server(
      input,
      output,
      session,
      elements = conv_report_elements,
      picks = function() {
        ctx <- conv_report_context()
        complexes <- conv_kinetic_complexes(ctx)
        c(
          list(samples = list(
            label = "Individual sample spectra",
            choices = unique(as.character(ctx$hits$`Sample ID`)),
            default = character(0)
          )),
          if (length(complexes) > 1) {
            list(complexes = list(
              label = "Complexes with kinetics",
              choices = complexes,
              default = intersect(ctx$current_complex, complexes)
            ))
          }
        )
      },
      unavailable = function() conv_report_unavailable(conv_report_context()),
      build = function(selected, picked) {
        ctx <- conv_report_context()
        complexes <- picked$complexes %||% conv_kinetic_complexes(ctx)[1]
        conv_report(ctx, selected, complexes = complexes, samples = picked$samples)
      },
      title = function() "Protein Conversion Results",
      filename = function() {
        paste0(get_session_prefix(), "_Conversion_Report.html")
      }
    )

    shiny::observeEvent(
      conversion_sidebar_vars$report_clicked(),
      conv_report_ui$open(),
      ignoreInit = TRUE
    )

    # "Include in report" of the Sample View's spectrum card: the sample shown
    output$sample_report_toggle <- shiny::renderUI({
      shiny::req(input$conversion_sample_picker)
      conv_report_ui$pick_toggle("samples", input$conversion_sample_picker)
    })

    # Help modals ----
    bind_help(input, conversion_help)

    # Eagerly render startup outputs so they are computed in the first reactive
    # flush and included in the same browser message as waiter_hide().
    shiny::outputOptions(output, "conversion_ui", suspendWhenHidden = FALSE)
    shiny::outputOptions(
      output,
      "declaration_info_ui",
      suspendWhenHidden = FALSE
    )

    # State of the module for a page reloaded after a dropped connection
    # (session_restore.R): the declaration with its tables as edited. The
    # result interfaces are rebuilt from the sidebar's result list.
    park <- function() {
      shiny::isolate(list(
        declaration = shiny::reactiveValuesToList(declaration_vars),
        protein_table_data = protein_table_data(),
        compound_table_data = compound_table_data(),
        sample_table_data = sample_table_data(),
        conc_unit = conc_unit_selected(),
        time_unit = time_unit_selected(),
        run_kinact_ki = conversion_sidebar_vars$run_kinact_ki(),
        has_results = !is.null(conversion_sidebar_vars$result_list())
      ))
    }

    # Return server values ----
    list(
      park = park,
      conversion_ready = shiny::reactive(declaration_vars$conversion_ready),
      input_list = shiny::reactive(list(
        Protein_Table = protein_table_data(),
        Compound_Table = compound_table_data(),
        Samples_Table = declaration_vars$sample_table,
        # The samples of the confirmed table only; those left out of the
        # conversion are not read at all
        result = conversion_input_result(
          declaration_vars$result,
          samples = declaration_vars$sample_table$Sample
        )
      )),
      samples_confirmed = shiny::reactive(declaration_vars$samples_confirmed),
      config_apply_block = config_apply_block,
      cancel_continuation = shiny::reactive(input$conversion_cont_cancel),
      activate_kinact_ki = shiny::reactive(trigger_kinact_ki())
    )
  })
}
