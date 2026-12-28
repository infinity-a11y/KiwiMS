# app/view/campaign_main.R
#
# The campaign itself: what it targets, what it screens, what is planned and
# what has come back.
#
# The five panels follow the order a campaign is actually built in. Overview
# is what an operator returning after a week needs; Target and Library are set
# up once; Plan turns them into plates; Results is where the campaign is read
# and is the only panel that exists for other people.
#
# Every panel is empty-safe. A campaign is created with nothing in it and all
# five are reachable immediately, so each says what is missing and how to add
# it rather than erroring or showing a blank card.

box::use(
  base64enc[dataURI],
  bslib[as_fill_item, card, card_body, input_switch, layout_column_wrap,
        nav_panel, nav_select],
  DT[DTOutput, datatable, renderDT],
  NGLVieweR,
  plotly[plotlyOutput, renderPlotly],
  shiny[
    actionButton,
    checkboxGroupInput,
    checkboxInput,
    debounce,
    div,
    downloadButton,
    downloadHandler,
    fileInput,
    h5,
    icon,
    img,
    isolate,
    isTruthy,
    moduleServer,
    NS,
    numericInput,
    observeEvent,
    p,
    reactive,
    reactiveVal,
    renderUI,
    req,
    selectInput,
    selectizeInput,
    showModal,
    modalDialog,
    modalButton,
    removeModal,
    span,
    tabPanel,
    tabsetPanel,
    tagList,
    tags,
    textInput,
    textAreaInput,
    uiOutput,
  ],
  shinyWidgets[pickerInput, pickerOptions, show_toast],
  stats[setNames],
)

box::use(
  app /
    logic /
    campaign_db[app_version, campaign_counts, campaign_info, campaign_query,
                log_campaign_event, with_campaign_tx],
  app / logic / campaign_chem[warhead_choices],
  app /
    logic /
    campaign_ligandability[score_method, store_ligandability,
                           target_ligandability],
  app / logic / campaign_import[
    add_compounds,
    add_target,
    count_residues,
    import_library,
    parse_compound_list,
    parse_fasta,
    prepare_library,
    remove_compounds,
    remove_library,
    remove_target,
    sequence_mass,
    update_compound,
    update_target,
  ],
  app / logic / campaign_plan[
    campaign_progress,
    plan_plates,
    plan_samples,
    plan_summary,
    plate_format_choices,
    save_plates,
  ],
  app / logic / campaign_plots[
    campaign_ranking,
    coverage_plot,
    kinact_ki_plot,
    progress_plot,
    rank_plot,
    replicate_plot,
  ],
  app /
    logic /
    campaign_register[register_experiment, summarise_run,
                      unregister_experiment],
  app / logic / campaign_settings[
    apply_campaign_settings,
    campaign_auto_apply,
    campaign_profile_name,
    campaign_set_auto_apply,
    campaign_settings_read,
    campaign_settings_table,
    campaign_settings_write,
    has_campaign_settings,
    setting_label,
    settings_change_detail,
    settings_parse,
    settings_snapshot,
  ],
  app / logic / campaign_sheet[plate_sheet_html],
  app / logic / campaign_structure[
    color_choices,
    read_structure_upload,
    representation_choices,
    residue_codes,
    residue_colors,
    residue_label,
    residue_sele,
    structure_accept,
    structure_targets,
    structure_text,
    target_thumbnail,
  ],
  app / logic / campaign_viewer[
    ask_scheme_legend,
    residue_legend,
    scheme_legend,
    setup_structure_dl,
    structure_dl_popover,
    viewer_legend_ui,
    VIEWER_BACKGROUND,
    VIEWER_THEME,
  ],
  app / logic / plot_download[export_bg_color, plot_dl_popover, setup_plot_dl],
  app / logic / help_modal[bind_help],
  app / logic / help_pages[campaign_help],
  app / logic / logging[write_log],
  app / logic / ui_components[
    card_grid,
    help_button,
    panel,
    result_card,
    status_line,
    sym,
    tabset,
  ],
  app / logic / user_settings[read_user_settings, settings_changed],
)

box::use(
  DBI[dbExecute, dbGetQuery],
)

#' @export
ui <- function(id) {
  ns <- NS(id)

  tagList(
    uiOutput(ns("no_campaign")),
    uiOutput(ns("panels"), fill = TRUE)
  )
}

#' @export
server <- function(id, campaign_vars, conversion_sidebar_vars = NULL,
                   conversion_main_vars = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    path <- reactive(campaign_vars$path())
    has_campaign <- reactive({
      p <- path()
      length(p) == 1L && nzchar(p) && file.exists(p)
    })

    # Re-read whenever the sidebar or this module writes. Two sources: the
    # sidebar opens and closes campaigns, this module writes into them, and
    # every panel wants to redraw on either.
    local_tick <- reactiveVal(0L)
    tick <- reactive({
      campaign_vars$refresh()
      local_tick()
    })
    bump <- function() {
      local_tick(shiny::isolate(local_tick()) + 1L)
      campaign_vars$bump()
    }

    output$no_campaign <- renderUI({
      if (has_campaign()) {
        return(NULL)
      }
      empty_note(
        "No campaign open",
        "A screening campaign collects the plates run against one target,",
        "so their compounds can be ranked against each other.",
        "Create a new campaign or open an existing one from the sidebar."
      )
    })

    # The sidebar picks the area, the tabs inside it pick the section. As a
    # single tabset this was five tabs above a column two screens tall; split
    # across the two, every screen is one card deep.
    current_area <- reactive({
      area <- if (is.function(campaign_vars$area)) {
        campaign_vars$area()
      } else {
        NULL
      }
      if (is.null(area) || !length(area) || !nzchar(area)) "overview" else area
    })

    output$panels <- renderUI({
      req(has_campaign())
      switch(
        current_area(),
        target = target_ui(ns),
        library = library_ui(ns),
        plan = plan_ui(ns),
        results = results_ui(ns),
        settings = settings_ui(ns),
        overview_ui(ns)
      )
    })

    # A help button at the right of the tab strip, following the open
    # section -- the same shape the Conversion module's declaration card
    # uses, so one habit covers both. The explanations that used to sit
    # above each table live behind it, which is most of the height this
    # layout gives back.
    output$section_help <- renderUI({
      req(has_campaign())
      id <- help_id(current_area(), input$section)
      if (is.null(id)) {
        return(NULL)
      }
      help_button(ns, id)
    })

    bind_help(input, campaign_help)

    # ---- Overview ---------------------------------------------------------
    output$overview_boxes <- renderUI({
      req(has_campaign())
      tick()
      counts <- campaign_counts(path())
      progress <- campaign_progress(path())

      stat <- function(title, value) {
        result_card(
          ns,
          title,
          div(class = "stat stat-value", value),
          class = "stat-card",
          full_screen = FALSE
        )
      }
      card_grid(
        col_widths = rep(4, 6),
        stat("Targets", counts$targets),
        stat("Compounds in Library", counts$compounds),
        stat("Compounds Measured", counts$compounds_measured),
        stat("Plates Planned", counts$plates),
        stat("Experiments", counts$experiments),
        stat(
          span(sym("k", "inact"), "/", sym("K", "I"), "Fits"),
          progress$fits
        )
      )
    })

    output$overview_progress <- renderPlotly({
      req(has_campaign())
      tick()
      progress_plot(campaign_progress(path()))
    })

    output$overview_progress_text <- renderUI({
      req(has_campaign())
      tick()
      pr <- campaign_progress(path())
      if (!pr$library_compounds) {
        return(p(
          "Import a compound library to see how far the campaign has got."
        ))
      }
      # Whole compounds and a whole percent: the bar beside this line counts
      # compounds, and a decimal on either reads as a precision the count
      # does not have.
      p(sprintf(
        "%d of %d compounds measured (%.0f %%); %d remaining.",
        pr$compounds_tested, pr$library_compounds,
        pr$percent, pr$remaining
      ))
    })

    output$event_log <- renderDT({
      req(has_campaign())
      tick()
      ev <- campaign_query(
        path(),
        "SELECT utc AS 'When (UTC)', actor AS Who, action AS Action,
                detail AS Detail
           FROM event_log ORDER BY event_id DESC LIMIT 200"
      )
      plain_table(ev)
    })

    # ---- Target -----------------------------------------------------------
    output$target_table <- renderDT({
      req(has_campaign())
      tick()
      tg <- campaign_query(
        path(),
        "SELECT name AS Target, role AS Role, uniprot AS UniProt,
                gene AS Gene, sequence_length AS Residues,
                declared_masses AS 'Declared mass'
           FROM target ORDER BY role, name"
      )
      plain_table(tg)
    })

    # Same ordering as output$target_table, for the same reason: DT hands
    # back a row index, not a key.
    selected_target <- function() {
      selected <- input$target_table_rows_selected
      if (!length(selected)) {
        toast_warn("Select a target in the table first.")
        return(NULL)
      }
      rows <- campaign_query(
        path(), "SELECT * FROM target ORDER BY role, name"
      )
      if (selected[1] > nrow(rows)) {
        return(NULL)
      }
      rows[selected[1], ]
    }

    observeEvent(input$edit_target, {
      req(has_campaign())
      row <- selected_target()
      req(row)

      showModal(modalDialog(
        title = sprintf("Edit %s", row$name),
        size = "l",
        easyClose = FALSE,
        div(
          textInput(ns("ed_name"), "Name", value = row$name),
          layout_column_wrap(
            width = "200px",
            modal_select(
              ns("ed_role"), "Role",
              choices = c("Primary target" = "primary",
                          "Counter-screen" = "counterscreen"),
              selected = row$role
            ),
            textInput(ns("ed_uniprot"), "UniProt",
                      value = na_blank(row$uniprot)),
            textInput(ns("ed_gene"), "Gene",
                      value = na_blank(row$gene)),
            textInput(ns("ed_mass"), "Measured mass(es)",
                      value = na_blank(row$declared_masses))
          ),
          textAreaInput(ns("ed_notes"), "Notes",
                        height = "70px", value = na_blank(row$notes)),
          p(class = "small text-muted mb-0", paste(
            "The sequence and the structure are not editable. Either one",
            "changes which residues are candidate sites, so replacing the",
            "target is clearer than editing it in place."
          ))
        ),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton(ns("save_target_edit"), "Save", class = "btn-primary")
        )
      ))
    })

    observeEvent(input$save_target_edit, {
      req(has_campaign())
      row <- selected_target()
      req(row)

      name <- trimws(input$ed_name %||% "")
      if (!nzchar(name)) {
        toast_warn("Give the target a name.")
        return()
      }

      ok <- tryCatch(
        {
          update_target(path(), row$target_id, list(
            name = name,
            role = input$ed_role %||% row$role,
            uniprot = blank_na(input$ed_uniprot),
            gene = blank_na(input$ed_gene),
            declared_masses = blank_na(input$ed_mass),
            notes = blank_na(input$ed_notes)
          ))
          TRUE
        },
        error = function(e) {
          toast_error(conditionMessage(e))
          FALSE
        }
      )
      removeModal()
      if (ok) {
        bump()
        toast_ok(sprintf("%s updated", name))
      }
    })

    observeEvent(input$remove_target, {
      req(has_campaign())
      row <- selected_target()
      req(row)

      confirm_modal(
        ns, "confirm_remove_target", "Remove this target?", "Remove",
        p(sprintf(
          "\"%s\" and its candidate sites will be removed.", row$name
        )),
        p(class = "small text-muted mb-0", paste(
          "Plates and experiments that named this target keep their rows",
          "and their results; only the link to the target is cleared."
        ))
      )
    })

    observeEvent(input$confirm_remove_target, {
      req(has_campaign())
      row <- selected_target()
      removeModal()
      req(row)

      ok <- tryCatch(
        {
          remove_target(path(), row$target_id)
          TRUE
        },
        error = function(e) {
          toast_error(conditionMessage(e))
          FALSE
        }
      )
      if (ok) {
        bump()
        toast_ok(sprintf("%s removed from the campaign", row$name))
      }
    })

    output$target_detail <- renderUI({
      req(has_campaign())
      tick()
      tg <- campaign_query(path(), "SELECT * FROM target ORDER BY target_id")
      if (!nrow(tg)) {
        return(empty_note(
          "No target yet",
          "A campaign is defined by what it screens against.",
          "Add the protein, with its sequence if you have it."
        ))
      }

      lapply(seq_len(nrow(tg)), function(i) {
        row <- tg[i, ]
        seq_txt <- row$sequence
        n_cys <- if (isTruthy(seq_txt)) count_residues(seq_txt, "C") else NA
        mass <- if (isTruthy(seq_txt)) sequence_mass(seq_txt) else NA_real_
        drawable <- length(row$structure[[1]]) > 0L

        div(
          class = "campaign-target",
          div(
            class = "campaign-target-head",
            h5(row$name),
            if (drawable) target_thumb(path(), row$target_id)
          ),
          div(
            class = "info-rows",
            fact("Role", row$role),
            fact("UniProt", row$uniprot),
            fact("Residues", row$sequence_length),
            fact("Cysteines", n_cys),
            fact(
              "Sequence mass",
              if (is.na(mass)) NA else sprintf("%.1f Da", mass)
            ),
            fact("Declared mass", row$declared_masses)
          ),
          if (isTruthy(seq_txt) && !is.na(mass) &&
                isTruthy(row$declared_masses)) {
            mass_note(mass, row$declared_masses)
          },
          # Straight from the card to the two views that are about this one
          # target, with it already chosen there. Without them, finding a
          # target's sites means opening a tab and picking it out of a list
          # it is already named in, one card above.
          div(
            class = "campaign-target-jump",
            jump_button(ns, "goto_structure", row$target_id,
                        "Structure", "cube", enabled = drawable),
            jump_button(ns, "goto_sites", row$target_id, "Sites", "list-ul")
          )
        )
      })
    })

    observeEvent(input$goto_structure, {
      id <- suppressWarnings(as.integer(input$goto_structure))
      req(length(id) == 1L, !is.na(id))
      found <- structure_list()
      if (is.null(found) || !id %in% found$target_id) {
        toast_warn("That target has no structure stored.")
        return()
      }
      structure_pick(as.character(id))
      nav_select("section", "Structure", session = session)
    })

    observeEvent(input$goto_sites, {
      id <- suppressWarnings(as.integer(input$goto_sites))
      req(length(id) == 1L, !is.na(id))
      sites_pick(as.character(id))
      nav_select("section", "Sites", session = session)
    })

    # A pick is a one-shot. Once the dropdown carries it the operator owns
    # the dropdown again, and a later redraw must not drag it back.
    observeEvent(input$structure_target, {
      if (identical(input$structure_target, structure_pick())) {
        structure_pick(NULL)
      }
    })
    observeEvent(input$sites_target, {
      if (identical(input$sites_target, sites_pick())) {
        sites_pick(NULL)
      }
    })
    observeEvent(input$compound_pick, {
      if (identical(input$compound_pick, compound_pick())) {
        compound_pick(NULL)
      }
    })

    # ---- Sites ------------------------------------------------------------
    #
    # Candidate sites and their ligandability are one thing seen twice: a
    # residue on a target. The sequence says which residues could take a
    # warhead at all, the structure says which of the cysteines among them a
    # warhead could actually reach, and both are columns of the same row. So
    # there is one table, filtered by target, ranked by score.
    #
    # Scoring runs when the target is added rather than from a button here.
    # A campaign that has a structure has no reason to want its cysteines
    # unranked, and nobody should have to discover that a second step
    # exists. The button appears only where there is genuinely something to
    # do: a target carrying a structure whose cysteines have never been
    # scored, which now means a campaign started before this was automatic.

    # Which target the Sites table is filtered to, aimed from a target card
    # before this tab has ever been opened.
    sites_pick <- reactiveVal(NULL)

    sites_targets <- reactive({
      req(has_campaign())
      tick()
      campaign_query(
        path(),
        "SELECT t.target_id, t.name,
                COUNT(r.residue_id) AS residues,
                SUM(CASE WHEN r.score_method IS NOT NULL THEN 1 ELSE 0 END)
                  AS scored,
                SUM(CASE WHEN r.aa = 'C' THEN 1 ELSE 0 END) AS cysteines,
                CASE WHEN LENGTH(t.structure) > 0 THEN 1 ELSE 0 END
                  AS has_structure
           FROM target t LEFT JOIN target_residue r USING (target_id)
          GROUP BY t.target_id, t.name, t.role, t.structure
          ORDER BY t.role, t.name"
      )
    })

    unscored_targets <- reactive({
      tg <- sites_targets()
      if (!nrow(tg)) {
        return(tg)
      }
      tg[tg$has_structure == 1L & tg$cysteines > 0L & tg$scored == 0L, ,
         drop = FALSE]
    })

    # score_target(): rank one target's cysteines and write them to Sites ----
    #
    # Quiet by default: this runs unattended the moment a target is added,
    # and a structure that cannot be scored is not a reason to interrupt
    # somebody who has just finished a dialog. The agreement figure comes
    # back with it, because it is the one number that says whether the rest
    # can be trusted -- it is how much of the structure the sequence
    # explains, and a low one means the file is a different protein.
    score_target <- function(target_id, quiet = TRUE) {
      fail <- function(e) {
        if (!quiet) {
          toast_error(conditionMessage(e))
        }
        NULL
      }
      found <- tryCatch(
        target_ligandability(path(), as.integer(target_id)),
        error = fail
      )
      if (is.null(found) || !nrow(found)) {
        return(list(written = 0L, agreement = NA_real_, cysteines = 0L))
      }
      written <- tryCatch(
        store_ligandability(path(), as.integer(target_id), found),
        error = fail
      )
      list(
        written = as.integer(written %||% 0L),
        agreement = suppressWarnings(min(found$agreement, na.rm = TRUE)),
        cysteines = nrow(found)
      )
    }

    output$sites_controls <- renderUI({
      req(has_campaign())
      tg <- sites_targets()
      if (!nrow(tg) || !sum(tg$residues, na.rm = TRUE)) {
        return(NULL)
      }
      pending <- unscored_targets()
      div(
        class = "toolbar",
        inline_field(selectInput(
          ns("sites_target"), "Target",
          choices = c(
            stats::setNames("", "All targets"),
            stats::setNames(as.character(tg$target_id), tg$name)
          ),
          selected = sites_pick() %||% isolate(input$sites_target)
        )),
        if (nrow(pending)) {
          actionButton(
            ns("score_sites"),
            sprintf("Score %d structure%s", nrow(pending),
                    if (nrow(pending) == 1L) "" else "s"),
            icon = icon("flask"), class = "btn-primary"
          )
        }
      )
    })

    observeEvent(input$score_sites, {
      pending <- unscored_targets()
      req(nrow(pending))
      written <- sum(vapply(
        pending$target_id,
        function(id) score_target(id, quiet = FALSE)$written,
        integer(1)
      ))
      bump()
      if (!written) {
        toast_warn(paste(
          "No site matched. A structure's residues have to appear in the",
          "sequence its target was given."
        ))
      } else {
        toast_ok(sprintf("%d site%s scored.", written,
                         if (written == 1L) "" else "s"))
      }
    })

    output$sites_note <- renderUI({
      req(has_campaign())
      tick()
      tg <- sites_targets()
      if (!nrow(tg) || !sum(tg$residues, na.rm = TRUE)) {
        return(NULL)
      }
      # Only what is true of THIS campaign right now. What the score means
      # and what it cannot tell you is the same paragraph every time, so it
      # lives in the tab's help rather than above the table for good.
      if (!nrow(unscored_targets())) {
        return(NULL)
      }
      status_line("warn", paste(
        "Some targets carry a structure their cysteines have never",
        "been scored against."
      ))
    })

    output$residue_table <- renderDT({
      req(has_campaign())
      tick()
      pick <- input$sites_target %||% ""
      # Scored cysteines first and best first, then everything the sequence
      # offered, in sequence order. That is the ranking the separate
      # ligandability panel used to give, inside the table that has the rest
      # of what is known about the same residue.
      res <- campaign_query(
        path(),
        paste0(
          "SELECT t.name AS Target, r.aa AS Residue, r.position AS Position,
                  r.chain AS Chain,
                  ROUND(r.score, 4) AS Score,
                  ROUND(r.sasa, 1) AS 'SASA [A2]',
                  r.neighbours AS Neighbours,
                  r.basic AS Basic,
                  ROUND(r.ligand_dist, 2) AS 'Nearest ligand [A]',
                  CASE r.disulfide WHEN 1 THEN 'yes' ELSE '' END AS Disulfide,
                  CASE r.selected WHEN 1 THEN 'yes' ELSE '' END AS Selected,
                  r.source AS Source,
                  COALESCE(r.rationale, '') AS Why
             FROM target_residue r JOIN target t USING (target_id) ",
          if (nzchar(pick)) "WHERE r.target_id = ? " else "",
          "ORDER BY t.name, r.score IS NULL, r.score DESC, r.position"
        ),
        params = if (nzchar(pick)) list(as.integer(pick)) else NULL
      )
      plain_table(res)
    })

    # ---- Structure --------------------------------------------------------
    # Held in a value rather than recomputed, so the viewer is rebuilt only
    # when the set of drawable targets really changes. Every write in the
    # module bumps tick(), and rebuilding the widget would throw away the
    # view the operator had just rotated to.
    structure_list <- reactiveVal(NULL)
    observeEvent(tick(), {
      if (!has_campaign()) {
        structure_list(NULL)
        return()
      }
      found <- tryCatch(structure_targets(path()), error = function(e) NULL)
      if (!identical(found, structure_list())) {
        structure_list(found)
      }
    }, ignoreNULL = FALSE)

    has_structures <- reactive({
      found <- structure_list()
      !is.null(found) && nrow(found) > 0L
    })

    # Which target the viewer is pointed at. Held here rather than read off
    # the dropdown, so the quick-access buttons on a target card can aim it
    # before the Structure tab has ever been opened and its controls built.
    structure_pick <- reactiveVal(NULL)

    output$structure_controls <- renderUI({
      req(has_campaign())
      if (!has_structures()) {
        return(NULL)
      }
      found <- structure_list()
      wanted <- structure_pick() %||% isolate(input$structure_target)
      div(
        class = "toolbar viewer-toolbar",
        inline_field(selectInput(
          ns("structure_target"), "Target",
          choices = setNames(found$target_id, found$name),
          selected = wanted
        )),
        inline_field(selectInput(
          ns("structure_style"), "Draw as",
          choices = representation_choices(),
          selected = isolate(input$structure_style)
        )),
        inline_field(selectInput(
          ns("structure_color"), "Color by",
          choices = color_choices(),
          selected = isolate(input$structure_color)
        )),
        residue_picker(
          ns("structure_sites"), isolate(input$structure_sites) %||% "C"
        ),
        viewer_switches(ns, "structure"),
        viewer_buttons(ns, "structure")
      )
    })

    output$structure_view_ui <- renderUI({
      req(has_campaign())
      if (!has_structures()) {
        return(empty_note(
          "No structure in this campaign yet",
          "Attach a PDB or mmCIF file when you add a target. It is kept",
          "inside the campaign file, so it travels with it."
        ))
      }
      viewer_stage(ns, "structure")
    })

    output$structure_view <- NGLVieweR::renderNGLVieweR({
      req(has_campaign(), input$structure_target)
      st <- structure_text(path(), as.integer(input$structure_target))
      req(st)

      protein_widget(
        st,
        style = isolate(input$structure_style) %||% "cartoon",
        scheme = isolate(input$structure_color) %||% "chainname",
        sites = isolate(input$structure_sites) %||% "C",
        theme = VIEWER_THEME,
        background = VIEWER_BACKGROUND,
        spin = isTRUE(isolate(input$structure_spin))
      )
    })

    # The controls below drive the open viewer through its proxy. A
    # re-render would re-send the whole structure over the socket and reset
    # the camera; these change what is drawn and leave the view alone.
    observeEvent(input$structure_style, {
      req(input$structure_style)
      NGLVieweR::NGLVieweR_proxy("structure_view") |>
        NGLVieweR::removeSelection("main")
      NGLVieweR::NGLVieweR_proxy("structure_view") |>
        NGLVieweR::addSelection(
          input$structure_style,
          param = list(
            name = "main",
            colorScheme = input$structure_color %||% "chainname"
          )
        )
    }, ignoreInit = TRUE)

    observeEvent(input$structure_color, {
      req(input$structure_color)
      NGLVieweR::NGLVieweR_proxy("structure_view") |>
        NGLVieweR::updateColor("main", input$structure_color)
    }, ignoreInit = TRUE)

    # One representation per residue class, so each can carry its own
    # colour. All six exist from the first draw; a class that is not ticked
    # selects nothing. Switching one on is then a selection change rather
    # than a new representation, which is what keeps the camera still.
    observeEvent(input$structure_sites, {
      show_sites("structure_view", input$structure_sites)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    observeEvent(input$structure_spin, {
      NGLVieweR::NGLVieweR_proxy("structure_view") |>
        NGLVieweR::updateSpin(isTRUE(input$structure_spin))
    }, ignoreInit = TRUE)

    observeEvent(input$structure_reset, {
      NGLVieweR::NGLVieweR_proxy("structure_view") |>
        NGLVieweR::updateZoomMove(
          center = "*", zoom = "*", duration = 600
        )
    })


    # What the colour scheme means is read back from the drawing itself
    # (static/js/structure.js), because NGL picks a chain's colour from its
    # own palette and a B-factor's from the range this file happens to
    # carry. Asked for whenever the scene has finished redrawing, which
    # covers the first load and every change of scheme.
    structure_scheme <- reactiveVal(NULL)
    observeEvent(input$structure_view_rendering, {
      if (isTRUE(input$structure_view_rendering)) {
        return()
      }
      ask_scheme_legend(
        session, "structure_view", input$structure_color %||% "chainname"
      )
    })
    observeEvent(input$structure_view_scheme_legend, {
      structure_scheme(input$structure_view_scheme_legend)
    }, ignoreNULL = FALSE)

    structure_legend <- function(theme = VIEWER_THEME) {
      list(
        residue_legend(input$structure_sites, theme),
        scheme_legend(structure_scheme())
      )
    }

    output$structure_legend_ui <- renderUI({
      req(has_campaign(), has_structures())
      if (!isTRUE(input$structure_legend)) {
        return(NULL)
      }
      viewer_legend_ui(structure_legend())
    })

    setup_structure_dl(
      input, output, session,
      prefix = "campaign_structure",
      widget_id = "structure_view",
      build_fn = function(theme) {
        req(input$structure_target)
        st <- structure_text(path(), as.integer(input$structure_target))
        req(st)
        protein_widget(
          st,
          style = input$structure_style %||% "cartoon",
          scheme = input$structure_color %||% "chainname",
          sites = input$structure_sites %||% character(0),
          theme = theme,
          background = export_bg_color(theme, transparent = FALSE)
        )
      },
      filename_fn = function() {
        st <- structure_text(path(), as.integer(input$structure_target))
        safe_name(st$name %||% "Structure")
      },
      legend_fn = function(theme) {
        if (!isTRUE(input$structure_legend)) {
          return(NULL)
        }
        Filter(Negate(is.null), structure_legend(theme))
      },
      colors_fn = function(theme) site_colors(theme, input$structure_sites),
      available_fn = function() {
        has_structures() && isTruthy(input$structure_target)
      }
    )

    # Without this a structure NGL cannot parse leaves an empty box and no
    # explanation at all.
    observeEvent(input$structure_view_error, {
      msg <- input$structure_view_error
      req(length(msg) == 1L, nzchar(msg))
      toast_error(paste("That structure could not be drawn:", msg))
    })

    observeEvent(input$add_target, {
      showModal(modalDialog(
        title = "Add a target",
        size = "l",
        easyClose = FALSE,
        div(
          textInput(ns("tgt_name"), "Name",
                    placeholder = "RACA"),
          layout_column_wrap(
            width = "200px",
            modal_select(
              ns("tgt_role"), "Role",
              choices = c("Primary target" = "primary",
                          "Counter-screen" = "counterscreen")
            ),
            textInput(ns("tgt_uniprot"), "UniProt (optional)"),
            textInput(ns("tgt_gene"), "Gene (optional)"),
            textInput(
              ns("tgt_mass"), "Measured mass(es)",
              placeholder = "50122 or 50000/50122"
            )
          ),
          textAreaInput(
            ns("tgt_sequence"), "Sequence (FASTA or plain, optional)", height = "120px",
            placeholder = ">sp|P00000|RACA_HUMAN\nMKTCCAYK..."
          ),
          fileInput(
            ns("tgt_structure"),
            "Structure (PDB or mmCIF, optional)", accept = structure_accept()
          ),
          p(class = "small text-muted mb-0", paste(
            "A sequence lists every cysteine, lysine, serine, tyrosine,",
            "threonine and histidine as a candidate site. A structure file",
            "is stored in the campaign and drawn under Structure."
          ))
        ),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton(ns("save_target"), "Add", class = "btn-primary")
        )
      ))
    })

    observeEvent(input$save_target, {
      req(has_campaign())
      name <- trimws(input$tgt_name %||% "")
      if (!nzchar(name)) {
        toast_warn("Give the target a name.")
        return()
      }

      raw_seq <- trimws(input$tgt_sequence %||% "")
      parsed <- if (nzchar(raw_seq)) parse_fasta(raw_seq) else NULL
      sequence <- if (is.null(parsed)) NA_character_ else parsed$sequence

      # Read and check the structure before the target is written, so a file
      # that is the wrong kind is refused while the dialog is still open
      # rather than becoming a target that cannot be drawn.
      upload <- input$tgt_structure
      struct <- NULL
      if (isTruthy(upload)) {
        struct <- tryCatch(
          read_structure_upload(upload$datapath, upload$name),
          error = function(e) {
            toast_warn(conditionMessage(e))
            NA
          }
        )
        if (identical(struct, NA)) {
          return()
        }
      }

      target_id <- tryCatch(
        add_target(
          path(),
          name = name,
          role = input$tgt_role %||% "primary",
          uniprot = blank_na(input$tgt_uniprot),
          gene = blank_na(input$tgt_gene),
          declared_masses = blank_na(input$tgt_mass),
          sequence = sequence,
          structure = struct$bytes,
          structure_format = struct$format %||% NA_character_,
          structure_source = struct$source %||% NA_character_
        ),
        error = function(e) {
          toast_error(conditionMessage(e))
          NULL
        }
      )
      if (is.null(target_id)) {
        return()
      }

      removeModal()
      write_log(paste("Campaign target added:", name))

      # A target that arrives with a structure is ranked straight away. The
      # operator asked for a target, not for a target and then a second
      # errand; the only thing they are told is the one thing a score cannot
      # survive, which is the structure not being this protein.
      scored <- if (!is.null(struct)) score_target(target_id) else NULL
      bump()

      if (is.null(scored) || !scored$cysteines) {
        toast_ok(paste("Added", name))
        return()
      }
      if (is.finite(scored$agreement) && scored$agreement < 0.9) {
        toast_warn(sprintf(paste(
          "%s added, but only %.0f%% of the structure matches its sequence.",
          "Check the file is the right protein before reading the sites."
        ), name, 100 * scored$agreement))
        return()
      }
      if (!scored$written) {
        toast_warn(paste(
          name, "added. Its cysteines could not be scored: a structure's",
          "residues have to appear in the sequence the target was given."
        ))
        return()
      }
      toast_ok(sprintf("%s added, %d site%s scored.", name, scored$written,
                       if (scored$written == 1L) "" else "s"))
    })

    # ---- Library ----------------------------------------------------------
    prepared <- reactiveVal(NULL)

    observeEvent(input$library_file, {
      file <- input$library_file
      req(file)

      res <- tryCatch(
        prepare_library(file$datapath, ext = tools::file_ext(file$name)),
        error = function(e) {
          toast_error(paste("Could not read the file:", conditionMessage(e)))
          NULL
        }
      )
      prepared(res)
    })

    output$library_preview <- renderUI({
      res <- prepared()
      if (is.null(res)) {
        return(NULL)
      }
      n <- nrow(res$compounds)
      tagList(
        status_line(
          if (n) "ok" else "warn",
          sprintf("%d compound(s) ready to import", n)
        ),
        if (length(res$issues)) {
          div(
            class = "campaign-notes",
            lapply(res$issues, function(msg) status_line("warn", msg))
          )
        }
      )
    })

    output$library_preview_table <- renderDT({
      res <- prepared()
      req(res, nrow(res$compounds))
      show <- res$compounds[, intersect(
        c("name", "catalogue_id", "formula", "warhead", "warhead_source",
          "delta_formula", "delta_mass_monoiso", "smiles"),
        names(res$compounds)
      ), drop = FALSE]
      names(show) <- pretty_names(names(show))
      plain_table(show)
    })

    # Adding compounds: one dialog, two ways in ----
    #
    # Typing a handful of names and importing a vendor file were two tabs of
    # their own, which made "add compounds" a question about which tab
    # before it was a question about compounds. They are the same errand
    # with the same outcome, so they are one dialog with the choice inside
    # it -- and the Library area now has the shape the Target area has: a
    # table, and a blue button that opens the way to add to it.
    observeEvent(input$add_compounds, {
      req(has_campaign())
      prepared(NULL)
      showModal(modalDialog(
        title = "Add compounds",
        size = "l",
        easyClose = FALSE,
        tabsetPanel(
          id = ns("add_how"),
          tabPanel(
            "Type a list",
            div(
              class = "pt-3",
              textInput(ns("manual_library"), "Library name",
                        value = "Added by hand"),
              textAreaInput(
                ns("manual_compounds"), "Compounds", rows = 10,
                placeholder = paste(
                  "One compound per line.",
                  "Add a formula after a comma to get its mass shift:",
                  "\n\nBI-8925\nMLN-4760, C12H15Cl2NO3"
                )
              )
            )
          ),
          tabPanel(
            "Import a file",
            div(
              class = "pt-3",
              fileInput(
                ns("library_file"), "Library file",
                accept = c(".sdf", ".smi", ".smiles", ".csv", ".tsv", ".txt",
                           ".xlsx", ".xls")
              ),
              layout_column_wrap(
                width = "200px", fill = FALSE,
                uiOutput(ns("library_name_ui")),
                textInput(ns("library_vendor"), "Vendor (optional)")
              ),
              uiOutput(ns("library_preview")),
              div(class = "library-preview", DTOutput(ns("library_preview_table")))
            )
          )
        ),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton(ns("save_compounds"), "Add", class = "btn-primary")
        )
      ))
    })

    # The library name follows the file that was chosen, until it is typed
    # over -- which is why it is an output rather than a field with a value
    # set once when the dialog opened and nothing to read from yet.
    output$library_name_ui <- renderUI({
      textInput(
        ns("library_name"), "Library name",
        value = tools::file_path_sans_ext(input$library_file$name %||% "")
      )
    })

    output$library_table <- renderDT({
      req(has_campaign())
      tick()
      cmp <- campaign_query(
        path(),
        "SELECT c.name AS Compound, c.catalogue_id AS Catalogue,
                l.name AS Library, c.formula AS Formula,
                c.warhead AS Warhead, c.delta_formula AS 'Adduct',
                ROUND(c.delta_mass_monoiso, 4) AS 'Mass shift [Da]',
                c.smiles AS SMILES
           FROM compound c LEFT JOIN compound_library l USING (library_id)
          ORDER BY l.name, c.name"
      )
      plain_table(cmp)
    })

    # ---- The compound a library drew for itself ---------------------------
    #
    # Only compounds imported from an SDF have coordinates: the file carried
    # them and the importer now keeps them. A compound entered as a name, or
    # as a bare SMILES, has none and gets no drawing -- which is the honest
    # answer. Deriving a conformer from a SMILES needs a cheminformatics
    # toolkit KiwiMS does not ship, and a fabricated conformer shown beside a
    # real protein structure would read as a binding pose.
    drawable_compounds <- reactive({
      req(has_campaign())
      tick()
      campaign_query(
        path(),
        "SELECT c.compound_id, c.name, l.name AS library_name
           FROM compound c LEFT JOIN compound_library l USING (library_id)
          WHERE c.molblock IS NOT NULL AND LENGTH(c.molblock) > 0
          ORDER BY l.name, c.name"
      )
    })

    # Which compound the viewer is pointed at, for the same reason the
    # target viewer keeps one: the Compounds table can aim it before this
    # tab has ever been opened.
    compound_pick <- reactiveVal(NULL)

    output$compound_controls <- renderUI({
      cmp <- drawable_compounds()
      if (!nrow(cmp)) {
        return(NULL)
      }
      wanted <- compound_pick() %||% isolate(input$compound_pick)
      div(
        class = "toolbar viewer-toolbar",
        inline_field(selectInput(
          ns("compound_pick"), "Compound",
          choices = setNames(cmp$compound_id, cmp$name),
          selected = wanted
        )),
        inline_field(selectInput(
          ns("compound_style"), "Draw as",
          choices = c("Ball and stick" = "ball+stick",
                      "Licorice" = "licorice",
                      "Spacefill" = "spacefill"),
          selected = isolate(input$compound_style) %||% "ball+stick"
        )),
        viewer_switches(ns, "compound"),
        viewer_buttons(ns, "compound")
      )
    })

    output$compound_view_ui <- renderUI({
      cmp <- drawable_compounds()
      if (!nrow(cmp)) {
        return(empty_note(
          "No compound in this campaign carries a structure",
          "Import a library from an SDF and its drawing comes with it.",
          "A compound added by name or by SMILES has no coordinates,",
          "and KiwiMS does not invent them."
        ))
      }
      viewer_stage(ns, "compound")
    })

    compound_molblock <- function(id) {
      row <- campaign_query(
        path(),
        "SELECT name, molblock FROM compound WHERE compound_id = ?",
        params = list(as.integer(id))
      )
      if (!nrow(row)) {
        return(NULL)
      }
      block <- as.character(row$molblock[[1]])
      if (!nzchar(block)) {
        return(NULL)
      }
      list(name = row$name[[1]], block = block)
    }

    # Two elements for the same reason as a protein structure: NGLVieweR
    # reads a single short string with no newline as a PDB accession and
    # goes to the network for it. A molblock always has newlines, but the
    # guarantee should not rest on that.
    compound_widget <- function(mol, style, background, spin = FALSE) {
      w <- NGLVieweR::NGLVieweR(c(mol$block, ""), format = "sdf")
      w <- NGLVieweR::stageParameters(w, backgroundColor = background)
      w <- NGLVieweR::addRepresentation(
        w, style, param = list(name = "mol", colorScheme = "element")
      )
      if (isTRUE(spin)) {
        w <- NGLVieweR::setSpin(w, TRUE)
      }
      w
    }

    output$compound_view <- NGLVieweR::renderNGLVieweR({
      req(has_campaign(), input$compound_pick)
      mol <- compound_molblock(input$compound_pick)
      req(mol)
      compound_widget(
        mol,
        style = isolate(input$compound_style) %||% "ball+stick",
        background = VIEWER_BACKGROUND,
        spin = isTRUE(isolate(input$compound_spin))
      )
    })

    observeEvent(input$compound_style, {
      req(input$compound_style)
      NGLVieweR::NGLVieweR_proxy("compound_view") |>
        NGLVieweR::removeSelection("mol")
      NGLVieweR::NGLVieweR_proxy("compound_view") |>
        NGLVieweR::addSelection(
          input$compound_style,
          param = list(name = "mol", colorScheme = "element")
        )
    }, ignoreInit = TRUE)

    observeEvent(input$compound_spin, {
      NGLVieweR::NGLVieweR_proxy("compound_view") |>
        NGLVieweR::updateSpin(isTRUE(input$compound_spin))
    }, ignoreInit = TRUE)

    observeEvent(input$compound_reset, {
      NGLVieweR::NGLVieweR_proxy("compound_view") |>
        NGLVieweR::updateZoomMove(center = "*", zoom = "*", duration = 600)
    })


    # A compound is always drawn by element, so its legend is the one NGL
    # reports for that scheme -- carbon, nitrogen, oxygen and whatever else
    # this molecule happens to contain.
    compound_scheme <- reactiveVal(NULL)
    observeEvent(input$compound_view_rendering, {
      if (isTRUE(input$compound_view_rendering)) {
        return()
      }
      ask_scheme_legend(session, "compound_view", "element")
    })
    observeEvent(input$compound_view_scheme_legend, {
      compound_scheme(input$compound_view_scheme_legend)
    }, ignoreNULL = FALSE)

    compound_legend <- function() {
      list(scheme_legend(compound_scheme()))
    }

    output$compound_legend_ui <- renderUI({
      cmp <- drawable_compounds()
      req(nrow(cmp))
      if (!isTRUE(input$compound_legend)) {
        return(NULL)
      }
      viewer_legend_ui(compound_legend())
    })

    setup_structure_dl(
      input, output, session,
      prefix = "campaign_compound",
      widget_id = "compound_view",
      build_fn = function(theme) {
        req(input$compound_pick)
        mol <- compound_molblock(input$compound_pick)
        req(mol)
        compound_widget(
          mol,
          style = input$compound_style %||% "ball+stick",
          background = export_bg_color(theme, transparent = FALSE)
        )
      },
      filename_fn = function() {
        mol <- compound_molblock(input$compound_pick)
        safe_name(mol$name %||% "Compound")
      },
      legend_fn = function(theme) {
        if (!isTRUE(input$compound_legend)) {
          return(NULL)
        }
        Filter(Negate(is.null), compound_legend())
      },
      available_fn = function() isTruthy(input$compound_pick)
    )

    observeEvent(input$compound_view_error, {
      msg <- input$compound_view_error
      req(length(msg) == 1L, nzchar(msg))
      toast_error(paste("That compound could not be drawn:", msg))
    })

    # ---- Correcting the library -------------------------------------------
    #
    # Everything else in this module only adds. A library imported under a
    # misread column mapping, or a warhead guessed wrongly from a SMILES,
    # was previously in the campaign for good -- and the remedy an operator
    # reaches for is starting the campaign again, which loses the
    # experiments too.
    #
    # The row order here has to match output$library_table exactly, because
    # DT reports a row index and the id is looked up by it.
    library_rows <- function() {
      campaign_query(
        path(),
        "SELECT c.compound_id, c.name, c.library_id, l.name AS library_name
           FROM compound c LEFT JOIN compound_library l USING (library_id)
          ORDER BY l.name, c.name"
      )
    }

    selected_compound <- function() {
      selected <- input$library_table_rows_selected
      if (!length(selected)) {
        toast_warn("Select a compound in the table first.")
        return(NULL)
      }
      rows <- library_rows()
      if (selected[1] > nrow(rows)) {
        return(NULL)
      }
      rows[selected[1], ]
    }

    # The same shortcut the target cards have: the row is already chosen
    # here, so choosing it again in the Structure tab's picker is work the
    # table can do. Only an SDF carries coordinates, so a compound that has
    # none is told so rather than being switched to an empty viewer.
    observeEvent(input$open_compound_structure, {
      req(has_campaign())
      row <- selected_compound()
      req(row)
      drawable <- drawable_compounds()
      if (!row$compound_id %in% drawable$compound_id) {
        toast_warn(paste0(
          row$name, " has no coordinates to draw. Only compounds imported ",
          "from an SDF carry them, and KiwiMS does not invent any."
        ))
        return()
      }
      compound_pick(as.character(row$compound_id))
      nav_select("section", "Structure", session = session)
    })

    observeEvent(input$edit_compound, {
      req(has_campaign())
      row <- selected_compound()
      req(row)

      current <- campaign_query(
        path(),
        "SELECT warhead, delta_mass_monoiso FROM compound
          WHERE compound_id = ?",
        params = list(as.integer(row$compound_id))
      )

      showModal(modalDialog(
        title = sprintf("Edit %s", row$name),
        size = "m",
        easyClose = FALSE,
        div(
          modal_select(
            ns("edit_warhead"), "Warhead",
            choices = warhead_choices(),
            selected = current$warhead[[1]] %||% "other"
          ),
          numericInput(
            ns("edit_delta"), "Mass shift [Da], if you know it",
            value = current$delta_mass_monoiso[[1]]
          ),
          p(class = "small text-muted mb-0", paste(
            "Changing the warhead recomputes the mass shift from the",
            "formula. A number typed here overrides that: a measured adduct",
            "outranks a predicted one."
          ))
        ),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton(ns("save_compound_edit"), "Save",
                       class = "btn-primary")
        )
      ))
    })

    observeEvent(input$save_compound_edit, {
      req(has_campaign())
      row <- selected_compound()
      req(row)

      typed <- input$edit_delta
      ok <- tryCatch(
        {
          update_compound(
            path(), row$compound_id,
            warhead = input$edit_warhead,
            delta_mass_monoiso = if (isTruthy(typed) && is.finite(typed)) {
              typed
            } else {
              NULL
            }
          )
          TRUE
        },
        error = function(e) {
          toast_error(conditionMessage(e))
          FALSE
        }
      )
      removeModal()
      if (ok) {
        bump()
        toast_ok(sprintf("%s updated", row$name))
      }
    })

    observeEvent(input$remove_compound, {
      req(has_campaign())
      row <- selected_compound()
      req(row)
      confirm_modal(
        ns, "confirm_remove_compound", "Remove this compound?", "Remove",
        p(sprintf("\"%s\" will be removed from its library.", row$name)),
        p(class = "small text-muted mb-0", paste(
          "Experiments already registered keep their results: a measurement",
          "stores the compound's name beside the link, so it survives the",
          "compound being removed."
        ))
      )
    })

    observeEvent(input$confirm_remove_compound, {
      req(has_campaign())
      row <- selected_compound()
      removeModal()
      req(row)

      ok <- tryCatch(
        {
          remove_compounds(path(), row$compound_id)
          TRUE
        },
        error = function(e) {
          toast_error(conditionMessage(e))
          FALSE
        }
      )
      if (ok) {
        bump()
        toast_ok(sprintf("%s removed from the library", row$name))
      }
    })

    observeEvent(input$remove_library, {
      req(has_campaign())
      row <- selected_compound()
      req(row)

      n <- campaign_query(
        path(),
        "SELECT COUNT(*) AS n FROM compound WHERE library_id = ?",
        params = list(as.integer(row$library_id))
      )$n[[1]]

      confirm_modal(
        ns, "confirm_remove_library", "Remove this library?", "Remove",
        p(sprintf(
          "\"%s\" holds %d compound(s). Removing it removes all of them.",
          row$library_name %||% "(unnamed)", n
        )),
        p(class = "small text-muted mb-0", paste(
          "Experiments already registered keep their results: a",
          "measurement stores the compound's name beside the link, so it",
          "survives the compound being removed."
        ))
      )
    })

    observeEvent(input$confirm_remove_library, {
      req(has_campaign())
      row <- selected_compound()
      removeModal()
      req(row)

      removed <- tryCatch(
        remove_library(path(), row$library_id),
        error = function(e) {
          toast_error(conditionMessage(e))
          NULL
        }
      )
      if (!is.null(removed)) {
        bump()
        toast_ok(sprintf("Library removed - %d compound(s)", removed))
      }
    })

    # Compounds typed or pasted in, for the screens that do not start from a
    # vendor plate: a few from a collaborator, or one more to follow up a
    # hit. A name is enough; a formula after a comma also gets a mass shift.
    # One button, whichever way the dialog was filled in. The open tab says
    # which, so a half-typed list cannot be imported as a file and a chosen
    # file cannot be ignored because the other box was empty.
    observeEvent(input$save_compounds, {
      req(has_campaign())
      if (identical(input$add_how, "Import a file")) {
        import_prepared_library()
      } else {
        add_typed_compounds()
      }
    })

    add_typed_compounds <- function() {
      entered <- parse_compound_list(input$manual_compounds %||% "")
      if (!nrow(entered)) {
        toast_warn("Enter at least one compound name.")
        return()
      }

      added <- tryCatch(
        add_compounds(
          path(), entered,
          library_name = blank_na(input$manual_library) %||% "Added by hand"
        ),
        error = function(e) {
          toast_error(conditionMessage(e))
          NA_integer_
        }
      )
      if (is.na(added)) {
        return()
      }

      if (!added) {
        # Not an error: adding a list that is already there should say so
        # rather than claim to have done something.
        toast_warn("Those compounds are already in the campaign.")
        return()
      }

      removeModal()
      bump()
      write_log(sprintf("Campaign compounds added: %d", added))
      toast_ok(sprintf(
        "Added %d compound%s", added, if (added == 1L) "" else "s"
      ))
    }

    import_prepared_library <- function() {
      res <- prepared()
      if (is.null(res) || !nrow(res$compounds)) {
        toast_warn("Choose a library file first.")
        return()
      }

      ok <- tryCatch(
        {
          import_library(
            path(),
            res$compounds,
            name = trimws(input$library_name %||% ""),
            vendor = blank_na(input$library_vendor),
            source_file = input$library_file$datapath
          )
          TRUE
        },
        error = function(e) {
          toast_error(conditionMessage(e))
          FALSE
        }
      )
      if (!ok) {
        return()
      }

      removeModal()
      prepared(NULL)
      bump()
      write_log(sprintf(
        "Campaign library imported: %s (%d compounds)",
        input$library_name, nrow(res$compounds)
      ))
      toast_ok(sprintf("Imported %d compound(s)", nrow(res$compounds)))
    }

    # ---- Plan -------------------------------------------------------------
    output$plan_controls <- renderUI({
      req(has_campaign())
      tick()
      cmp <- campaign_query(
        path(), "SELECT name FROM compound ORDER BY name"
      )
      if (!nrow(cmp)) {
        return(empty_note(
          "No compounds to plan with",
          "Import a library first, in the Library area."
        ))
      }

      tagList(
        many_picker(
          ns("plan_compounds"), "Compounds", cmp$name,
          utils::head(cmp$name, 8)
        ),
        layout_column_wrap(
          width = "200px",
          fill = FALSE,
          textInput(
            ns("plan_concs"), "Concentrations",
            value = "100, 250, 500, 1000, 2000"
          ),
          textInput(
            ns("plan_times"), "Time points", value = "10, 30, 60"
          ),
          selectInput(
            ns("plan_conc_unit"), "Concentration unit",
            choices = c("M", "mM", "\u03bcM", "nM", "pM"), selected = "nM"
          ),
          selectInput(
            ns("plan_time_unit"), "Time unit",
            choices = c("min", "s"), selected = "min"
          ),
          numericInput(ns("plan_reps"), "Replicates", value = 2, min = 1,
                       max = 8, step = 1),
          selectInput(
            ns("plan_format"), "Plate format",
            choices = plate_format_choices(), selected = "96"
          )
        ),
        p(class = "small text-muted mb-0",
          "Concentrations and times are read as comma-separated lists."),
        actionButton(ns("save_plan"), "Save plates to campaign",
                     icon = icon("floppy-disk"),
                     class = "btn-primary align-self-start")
      )
    })

    plan_layout <- reactive({
      req(has_campaign())
      compounds <- input$plan_compounds
      req(length(compounds))

      samples <- plan_samples(
        compounds = compounds,
        concentrations = parse_numbers(input$plan_concs),
        times = parse_numbers(input$plan_times),
        replicates = input$plan_reps %||% 1
      )
      if (!nrow(samples)) {
        return(NULL)
      }
      list(
        samples = samples,
        summary = plan_summary(samples, format = input$plan_format %||% 96),
        layout = plan_plates(samples, format = input$plan_format %||% 96)
      )
    })

    output$plan_summary <- renderUI({
      plan <- plan_layout()
      if (is.null(plan)) {
        return(status_line(
          "info",
          "Choose compounds, concentrations and time points to see the plan."
        ))
      }
      s <- plan$summary
      tagList(
        p(sprintf(
          paste(
            "%d compounds x %d concentrations x %d time points x %d",
            "replicates = %d samples."
          ),
          s$compounds,
          length(parse_numbers(input$plan_concs)),
          length(parse_numbers(input$plan_times)),
          as.integer(input$plan_reps %||% 1),
          s$samples
        )),
        p(sprintf(
          paste(
            "With %d control wells per plate, a %d-well plate holds %d",
            "samples: %d plate(s) needed."
          ),
          s$controls_per_plate, s$format, s$usable_per_plate, s$plates
        ))
      )
    })

    output$plan_table <- renderDT({
      plan <- plan_layout()
      req(plan)
      show <- plan$layout[, c("plate_label", "well", "role", "compound",
                              "concentration", "incubation", "replicate")]
      names(show) <- c("Plate", "Well", "Role", "Compound", "Concentration",
                       "Incubation", "Replicate")
      plain_table(show)
    })

    observeEvent(input$save_plan, {
      plan <- plan_layout()
      req(plan)

      ok <- tryCatch(
        {
          save_plates(
            path(), plan$layout,
            format = as.integer(input$plan_format %||% 96),
            conc_unit = input$plan_conc_unit %||% NA_character_,
            time_unit = input$plan_time_unit %||% NA_character_
          )
          TRUE
        },
        error = function(e) {
          toast_error(conditionMessage(e))
          FALSE
        }
      )
      if (!ok) {
        return()
      }
      bump()
      toast_ok(sprintf("Saved %d plate(s)", plan$summary$plates))
    })

    output$planned_plates <- renderDT({
      req(has_campaign())
      tick()
      pl <- campaign_query(
        path(),
        "SELECT p.label AS Plate, p.format AS Format, p.purpose AS Purpose,
                p.status AS Status,
                (SELECT COUNT(*) FROM plate_well w
                  WHERE w.plate_id = p.plate_id) AS Wells
           FROM plate p ORDER BY p.plate_id"
      )
      plain_table(pl)
    })

    # ---- The plate sheet for the bench -------------------------------------
    #
    # A plan is pipetted from paper, not from a laptop at the bench, so the
    # saved plates can be printed: the grid at plate size, the controls
    # marked, and the target and compounds that the run needs. The operator
    # gets an HTML file and prints it to PDF, which is a browser away and
    # costs the installer nothing (see campaign_sheet.R).
    planned_plate_rows <- reactive({
      req(has_campaign())
      tick()
      campaign_query(
        path(), "SELECT plate_id, label FROM plate ORDER BY plate_id"
      )
    })

    output$sheet_controls <- renderUI({
      pl <- planned_plate_rows()
      if (!nrow(pl)) {
        return(div(class = "toolbar", status_line("info", paste(
          "Save a plan on the Design tab to get a plate sheet you can print",
          "and take to the bench."
        ))))
      }
      div(
        class = "toolbar",
        many_picker(
          ns("sheet_plates"), "Plates", setNames(pl$plate_id, pl$label),
          pl$plate_id
        ),
        downloadButton(
          ns("download_sheet"), "Plate sheet (print to PDF)",
          icon = icon("print"), class = "btn-primary"
        )
      )
    })

    output$download_sheet <- downloadHandler(
      filename = function() {
        sprintf(
          "%s_plate_sheet_%s.html",
          tools::file_path_sans_ext(basename(path())),
          format(Sys.Date(), "%Y%m%d")
        )
      },
      content = function(file) {
        # No selection means every plate: the dropdown starts with all of
        # them selected, and clearing it should not silently print nothing.
        ids <- input$sheet_plates
        if (!length(ids)) {
          ids <- planned_plate_rows()$plate_id
        }
        # A binary connection with enc2utf8: the sheet carries micro, delta
        # and em dash, and the document declares charset=utf-8, so the bytes
        # must be UTF-8 whatever the Windows locale is.
        con <- file(file, open = "wb")
        on.exit(close(con), add = TRUE)
        writeLines(
          enc2utf8(plate_sheet_html(path(), as.integer(ids))),
          con, useBytes = TRUE
        )
      }
    )

    # ---- Results ----------------------------------------------------------
    fits <- reactive({
      req(has_campaign())
      tick()
      campaign_query(
        path(),
        "SELECT e.name AS experiment, k.protein, k.compound, k.compound_id,
                k.kinact, k.ki_m, k.ratio, k.ratio_se, k.max_binding,
                k.warnings
           FROM result_kinetics k JOIN experiment e USING (experiment_id)"
      )
    })

    ranking <- reactive(campaign_ranking(fits()))

    output$ranking_table <- renderDT({
      r <- ranking()
      if (!nrow(r)) {
        return(plain_table(r))
      }
      show <- data.frame(
        Compound = r$compound,
        Target = r$protein,
        `kinact/KI [1/(M s)]` = signif(r$ratio, 4),
        `kinact [1/s]` = signif(r$kinact, 4),
        `KI [M]` = signif(r$ki_m, 4),
        `Max binding [%]` = round(r$max_binding, 1),
        Experiments = r$n_experiments,
        Warnings = r$warnings,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      plain_table(show)
    })

    # One builder per plot, taking the theme, so that what is drawn on
    # screen and what an export writes come from the same call. The counts
    # come from each card's settings menu and fall back to the plot
    # function's own default when the menu has never been opened.
    count <- function(id, fallback) {
      value <- input[[id]]
      if (!length(value) || is.na(value[1])) fallback else as.integer(value[1])
    }

    build_rank <- function(theme = "light") {
      rank_plot(ranking(), theme, top_n = count("rank_top_n", 30L))
    }
    build_kinact_ki <- function(theme = "light") {
      kinact_ki_plot(ranking(), theme,
                     label_n = count("kinact_label_n", 15L))
    }
    build_coverage <- function(theme = "light") {
      coverage_plot(fits(), theme,
                    max_compounds = count("coverage_max", 60L))
    }
    build_replicate <- function(theme = "light") {
      replicate_plot(fits(), theme,
                     min_experiments = count("replicate_min", 2L),
                     top_n = count("replicate_top_n", 25L))
    }

    output$rank_plot <- renderPlotly(build_rank())
    output$kinact_ki_plot <- renderPlotly(build_kinact_ki())
    output$coverage_plot <- renderPlotly(build_coverage())
    output$replicate_plot <- renderPlotly(build_replicate())

    # The campaign's name leads every export, so a file dropped beside one
    # from another campaign still says which it came from.
    plot_file <- function(what) {
      info <- campaign_info(path())
      safe_name(paste(info$name %||% "Campaign", what))
    }
    for (spec in list(
      list(prefix = "rank", build = build_rank, what = "Ranking"),
      list(prefix = "kinact_ki", build = build_kinact_ki,
           what = "Reactivity vs Affinity"),
      list(prefix = "coverage", build = build_coverage, what = "Coverage"),
      list(prefix = "replicate", build = build_replicate,
           what = "Repeated Measurements")
    )) {
      local({
        this <- spec
        setup_plot_dl(
          input, output, session, this$prefix,
          build_fn = function(theme) this$build(theme),
          filename_fn = function() plot_file(this$what),
          available_fn = function() has_campaign() && nrow(fits()) > 0L
        )
      })
    }

    output$experiment_table <- renderDT({
      req(has_campaign())
      tick()
      ex <- campaign_query(
        path(),
        "SELECT experiment_id AS id, name AS Experiment, run_date AS Date,
                operator AS Operator, purpose AS Purpose,
                n_samples AS Samples, n_hits AS 'Binding points',
                conc_unit AS 'Conc. unit', time_unit AS 'Time unit',
                registered_utc AS Registered
           FROM experiment ORDER BY experiment_id DESC"
      )
      plain_table(ex)
    })

    # ---- Registering the analysis that is open in the Conversion tab ------
    #
    # The campaign is filled from here rather than from a button on the
    # Conversion tab: registration needs a campaign to be open, and the
    # Conversion tab has no idea whether one is. Doing it here also means the
    # operator sees the campaign they are adding to while they name the run.
    current_run <- reactive({
      if (is.null(conversion_sidebar_vars)) {
        return(NULL)
      }
      conversion_sidebar_vars$result_list()
    })

    output$register_ui <- renderUI({
      if (!has_campaign()) {
        return(NULL)
      }
      run <- current_run()
      if (is.null(run) || !length(run$kinetics %||% list())) {
        return(status_line("info", paste(
          "Run a conversion with binding kinetics on the Conversion tab,",
          "then come back here to add it to the campaign."
        )))
      }
      drift <- settings_drift()
      tagList(
        status_line("ok", sprintf(
          "%d protein-compound complex(es) ready to register.",
          length(run$kinetics)
        )),
        actionButton(
          ns("register_run"), "Add this analysis to the campaign",
          icon = icon("circle-plus"), class = "btn-primary"
        ),
        if (length(drift)) {
          status_line("warn", sprintf(
            paste(
              "This analysis was run under a different %s than the campaign",
              "records. Registering it is allowed, but the ranking then",
              "mixes parameters."
            ),
            paste(drift, collapse = " and a different ")
          ))
        }
      )
    })

    # The three parameters that move a ranking, as the Conversion tab has
    # them, against what the campaign recorded. Never a block -- getting a
    # run in matters more -- but never silent either.
    settings_drift <- reactive({
      tick()
      stored <- campaign_settings_read(path())
      if (is.null(stored) || is.null(conversion_sidebar_vars)) {
        return(character(0))
      }
      live <- list(
        peak_tolerance = conversion_sidebar_vars$peak_tolerance(),
        max_multiples = conversion_sidebar_vars$max_multiples(),
        hit_preference = conversion_sidebar_vars$hit_preference()
      )
      differs <- vapply(names(live), function(key) {
        value <- live[[key]]
        length(value) && !is.na(value[1]) &&
          !identical(as.character(stored[[key]]), as.character(value[1]))
      }, logical(1))
      setting_label(names(live)[differs])
    })

    observeEvent(input$register_run, {
      req(has_campaign())
      run <- current_run()
      req(run)

      showModal(modalDialog(
        title = "Add this analysis to the campaign",
        size = "l",
        easyClose = FALSE,
        div(
          textInput(
            ns("exp_name"), "Experiment name",
            value = default_experiment_name(path())
          ),
          layout_column_wrap(
            width = "200px",
            textInput(ns("exp_date"), "Run date",
                      value = format(Sys.Date(), "%Y-%m-%d")),
            textInput(ns("exp_operator"), "Operator",
                      value = Sys.getenv("USERNAME")),
            modal_select(
              ns("exp_purpose"), "Purpose",
              choices = c("Primary screen" = "primary",
                          "Hit confirmation" = "confirmation",
                          "Dose-response / kinetics" = "doseresponse",
                          "Counter-screen" = "counterscreen")
            ),
            textInput(ns("exp_instrument"), "Instrument",
                      placeholder = "Synapt XS")
          ),
          layout_column_wrap(
            width = "200px",
            textInput(ns("exp_method"), "Method / column"),
            textInput(ns("exp_buffer"), "Buffer")
          ),
          textAreaInput(ns("exp_notes"), "Notes",
                        height = "70px"),
          p(class = "small text-muted mb-0", paste(
            "The deconvolution parameters, the units and a checksum of the",
            "result database are recorded with it, so this experiment stays",
            "traceable to the data it came from."
          ))
        ),
        footer = tagList(
          modalButton("Dismiss"),
          actionButton(ns("confirm_register"), "Add", class = "btn-primary")
        )
      ))
    })

    observeEvent(input$confirm_register, {
      req(has_campaign())
      run <- current_run()
      req(run)

      sample_table <- if (is.null(conversion_main_vars)) {
        NULL
      } else {
        conversion_main_vars$input_list()$Samples_Table
      }
      db_path <- if (is.null(conversion_main_vars)) {
        NULL
      } else {
        conversion_main_vars$decon_db_path()
      }

      summary <- tryCatch(
        summarise_run(run, sample_table, run_units(run)),
        error = function(e) {
          toast_error(paste("Could not read the analysis:", conditionMessage(e)))
          NULL
        }
      )
      if (is.null(summary)) {
        return()
      }

      instrument_id <- resolve_instrument(path(), input$exp_instrument)

      ok <- tryCatch(
        {
          register_experiment(path(), summary, list(
            name = trimws(input$exp_name %||% ""),
            run_date = blank_na(input$exp_date),
            operator = blank_na(input$exp_operator),
            purpose = input$exp_purpose %||% "primary",
            instrument_id = instrument_id,
            method = blank_na(input$exp_method),
            buffer = blank_na(input$exp_buffer),
            notes = blank_na(input$exp_notes),
            decon_db_path = db_path,
            kiwims_version = app_version(),
            peak_tolerance = if (is.null(conversion_sidebar_vars)) {
              NULL
            } else {
              conversion_sidebar_vars$peak_tolerance()
            },
            max_multiples = if (is.null(conversion_sidebar_vars)) {
              NULL
            } else {
              conversion_sidebar_vars$max_multiples()
            },
            hit_preference = if (is.null(conversion_sidebar_vars)) {
              NULL
            } else {
              conversion_sidebar_vars$hit_preference()
            }
          ))
          TRUE
        },
        error = function(e) {
          toast_error(conditionMessage(e))
          FALSE
        }
      )
      if (!ok) {
        return()
      }

      removeModal()
      bump()
      write_log(paste("Experiment registered in campaign:", input$exp_name))
      toast_ok(sprintf(
        "Added %s (%d fit(s))", input$exp_name, nrow(summary$kinetics)
      ))
    })

    # Same ordering as output$experiment_table, for the same reason: DT hands
    # back a row index, not a key.
    selected_experiment <- function(columns = "experiment_id") {
      selected <- input$experiment_table_rows_selected
      if (!length(selected)) {
        toast_warn("Select an experiment in the table first.")
        return(NULL)
      }
      ex <- campaign_query(
        path(),
        sprintf(
          "SELECT %s FROM experiment ORDER BY experiment_id DESC", columns
        )
      )
      if (selected[1] > nrow(ex)) {
        return(NULL)
      }
      ex[selected[1], , drop = FALSE]
    }

    # ---- What an experiment was run under ---------------------------------
    #
    # Everything the registration recorded, in one place. A campaign is only
    # worth ranking across if its experiments were analysed alike, and the
    # row that says they were is no use if nothing shows it: this is where
    # "why do these two numbers differ" is answered. The settings are
    # compared against the campaign's rather than listed in full, because
    # twenty-five rows that agree hide the two that do not.
    observeEvent(input$experiment_details, {
      req(has_campaign())
      ex <- selected_experiment("*")
      req(!is.null(ex))

      line <- function(label, value) {
        if (is.null(value) || !length(value) || is.na(value[1]) ||
              !nzchar(as.character(value[1]))) {
          return(NULL)
        }
        div(
          class = "d-flex gap-2 small",
          div(class = "text-muted flex-shrink-0", style = "width: 11rem;",
              label),
          div(class = "text-break font-monospace", as.character(value[1]))
        )
      }

      drift <- settings_change_detail(
        campaign_settings_read(path()) %||% list(),
        settings_parse(ex$settings_json) %||% list()
      )

      showModal(modalDialog(
        title = ex$name,
        size = "l",
        easyClose = TRUE,
        div(
          class = "d-flex flex-column gap-1",
          line("Registered (UTC)", ex$registered_utc),
          line("KiwiMS version", ex$kiwims_version),
          line("Run date", ex$run_date),
          line("Operator", ex$operator),
          line("Purpose", ex$purpose),
          line("Method", ex$method),
          line("Buffer", ex$buffer),
          line("Temperature [\u00b0C]", ex$temperature_c),
          line("Analysis database", ex$decon_db_path),
          line("Database SHA-256", ex$decon_db_sha256),
          line("Configuration", ex$config_path),
          line("Configuration SHA-256", ex$config_sha256),
          line("Samples", ex$n_samples),
          line("Binding points", ex$n_hits),
          line("Notes", ex$notes),
          status_line(
            if (nzchar(drift)) "warn" else "ok",
            if (nzchar(drift)) {
              paste("Analysed under different settings than the campaign:",
                    drift)
            } else {
              "Analysed under the campaign's settings."
            }
          )
        ),
        footer = modalButton("Dismiss")
      ))
    })

    observeEvent(input$remove_experiment, {
      req(has_campaign())
      ex <- selected_experiment()
      req(!is.null(ex))
      confirm_modal(
        ns, "confirm_remove_experiment", "Remove this experiment?", "Remove",
        p(sprintf(
          "\"%s\" and every measurement it contributed will be removed.",
          ex$name[1] %||% "(unnamed)"
        )),
        p(class = "small text-muted mb-0", paste(
          "The campaign's ranking is computed from the experiments in it,",
          "so removing one changes it. The analysis file it was registered",
          "from is not touched."
        ))
      )
    })

    observeEvent(input$confirm_remove_experiment, {
      req(has_campaign())
      ex <- selected_experiment()
      removeModal()
      req(!is.null(ex))
      id <- ex$experiment_id[1]

      ok <- tryCatch(
        {
          unregister_experiment(path(), id)
          TRUE
        },
        error = function(e) {
          toast_error(conditionMessage(e))
          FALSE
        }
      )
      if (ok) {
        bump()
        toast_ok("Experiment removed from the campaign")
      }
    })

    # ---- Settings ---------------------------------------------------------
    #
    # The campaign's own analysis settings, against the session's. Applying
    # them writes a profile named for the campaign rather than over the
    # operator's own, so moving between campaigns is reversible.

    # Anything the operator changes while a campaign is open changes how the
    # next experiment in it will be analysed, so the campaign records it
    # beside the experiments it affects. The app log is not where somebody
    # looks when a ranking stops making sense.
    #
    # Debounced, because the Conversion and Deconvolution sidebars save a
    # field the moment it is edited: working through the charge range and
    # the mass window would otherwise write six lines of history where one
    # says the same thing. Two seconds of quiet collapses a burst into the
    # net change, which is the thing worth recording anyway.
    #
    # The first pass after a campaign opens only takes a baseline: settings
    # that were already in force when the file was opened are not a change
    # to report, and that includes the campaign's own, applied on open.
    settings_seen <- reactiveVal(NULL)
    settings_settled <- debounce(reactive({
      settings_changed()
      list(path = path(), values = settings_snapshot())
    }), 2000)

    observeEvent(settings_settled(), {
      current <- settings_settled()
      before <- isolate(settings_seen())
      settings_seen(current)
      if (!nzchar(current$path) || is.null(before) ||
            !identical(before$path, current$path)) {
        return()
      }
      detail <- settings_change_detail(before$values, current$values)
      if (!nzchar(detail)) {
        return()
      }
      log_campaign_event(
        current$path, "settings_changed", "settings", NA_character_, detail
      )
      bump()
    })

    settings_differences <- reactive({
      tick()
      # And on the session's settings, not only the campaign's. Without this
      # the panel keeps whatever it read when it was last computed: change a
      # value in the Settings modal and come back, and it still says the
      # session matches -- which is the single thing this panel exists to
      # answer, and it would be answering it wrongly.
      settings_changed()
      campaign_settings_table(path())
    })

    output$settings_controls <- renderUI({
      req(has_campaign())
      diffs <- settings_differences()
      note <- if (is.null(diffs)) {
        paste(
          "This campaign carries no settings yet.",
          "Take them from the session to record the ones it is ranked under."
        )
      } else if (!nrow(diffs)) {
        "The session's saved settings match this campaign."
      } else {
        sprintf(
          paste(
            "%d setting(s) differ from the session's saved settings.",
            "Experiments registered now are analysed under the session's."
          ),
          nrow(diffs)
        )
      }

      tagList(
        div(
          class = "toolbar",
          actionButton(
            ns("apply_settings"), "Apply to session",
            icon = icon("arrow-right"), class = "btn-primary"
          ),
          actionButton(
            ns("store_settings"), "Take from session",
            icon = icon("arrow-left")
          ),
          checkboxInput(
            ns("settings_auto"), "Apply when opened",
            value = campaign_auto_apply(path())
          ),
          status_line(if (is.null(diffs) || nrow(diffs)) "warn" else "ok", note)
        )
      )
    })

    output$settings_table <- renderDT({
      req(has_campaign())
      diffs <- settings_differences()
      if (is.null(diffs)) {
        diffs <- data.frame(
          Setting = character(0), Campaign = character(0),
          Session = character(0), stringsAsFactors = FALSE
        )
      }
      plain_table(diffs)
    })

    observeEvent(input$apply_settings, {
      req(has_campaign())
      if (!has_campaign_settings(path())) {
        toast_warn("This campaign has no settings to apply.")
        return()
      }
      name <- campaign_profile_name(campaign_info(path())$name)
      ok <- tryCatch(
        {
          apply_campaign_settings(path())
          TRUE
        },
        error = function(e) {
          toast_error(conditionMessage(e))
          FALSE
        }
      )
      if (ok) {
        bump()
        write_log(paste("Campaign settings applied as profile:", name))
        log_campaign_event(
          path(), "settings_applied", "settings", NA_character_,
          paste("Profile", name, "made active")
        )
        toast_ok(paste("Settings profile", name, "is now active."))
      }
    })

    observeEvent(input$store_settings, {
      req(has_campaign())
      # Read before the write, so the history line says what the campaign
      # moved from and not only what it moved to.
      before <- campaign_settings_read(path())
      session_values <- read_user_settings()
      ok <- tryCatch(
        {
          campaign_settings_write(path(), session_values)
          TRUE
        },
        error = function(e) {
          toast_error(conditionMessage(e))
          FALSE
        }
      )
      if (ok) {
        detail <- if (is.null(before)) {
          "Recorded from the session"
        } else {
          settings_change_detail(before, settings_snapshot(session_values))
        }
        if (nzchar(detail)) {
          log_campaign_event(
            path(), "settings_recorded", "settings", NA_character_, detail
          )
        }
        bump()
        write_log("Campaign settings taken from the session")
        toast_ok("The campaign now carries the session's saved settings.")
      }
    })

    # No bump(): nothing else reads the flag, and rebuilding the controls
    # under the cursor as the box is ticked is worse than not.
    observeEvent(input$settings_auto, {
      req(has_campaign())
      on <- isTRUE(input$settings_auto)
      campaign_set_auto_apply(path(), on)
      log_campaign_event(
        path(), "settings_auto_apply", "settings", NA_character_,
        if (on) "On: opening applies them" else "Off"
      )
    }, ignoreInit = TRUE)

    reactive(path())
  })
}

# ---- UI builders ---------------------------------------------------------

# The tabset one area of a campaign is shown in. Every area shares one tab
# input id, so the server can tell which section is open without caring which
# area it belongs to.
section_card <- function(ns, ...) {
  tabset(..., id = ns("section"), tools = uiOutput(ns("section_help")))
}

# A table taking the height its tab leaves
table_fill <- function(ns, id) {
  card(
    class = "result-card",
    `data-bs-theme` = "light",
    card_body(padding = 0, DTOutput(ns(id)))
  )
}

# A result plot in the card every other plot in the app sits in: an export
# menu and, where the plot has anything worth turning, a settings menu.
# `prefix` is what setup_plot_dl() registers the export under, and the plot
# output is <prefix>_plot, which is the convention that helper already uses.
plot_fill <- function(ns, title, prefix, settings = NULL) {
  result_card(
    ns, title,
    plotlyOutput(ns(paste0(prefix, "_plot")), height = "100%"),
    settings = settings,
    export = plot_dl_popover(ns, prefix)
  )
}

# How many of something a plot shows. Every one of these is an argument the
# plot function already takes, because a setting that is not one is a
# setting that cannot be honoured.
plot_count_setting <- function(ns, id, label, value, min, max, step,
                               help = NULL) {
  tagList(
    numericInput(ns(id), label, value = value, min = min, max = max,
                 step = step),
    if (!is.null(help)) div(class = "small text-muted", help)
  )
}

# In place of what is not there yet: an empty campaign is the normal first
# state, so it says what is missing and how to add it
empty_note <- function(title, ...) {
  div(class = "campaign-empty", h5(title), p(paste(...)))
}

# Several of a long list
# Several of a long list. A campaign library runs to thousands of compounds,
# and an uncapped menu is as tall as the library: it pushes past the window
# and takes the scrollbar of the page with it. `size` holds the menu to ten
# rows and scrolls inside itself; `virtualScroll` draws only the rows that
# are visible, so opening the menu on a large library stays instant.
many_picker <- function(id, label, choices, selected) {
  pickerInput(
    id, label,
    choices = choices, selected = selected, multiple = TRUE,
    options = pickerOptions(
      actionsBox = TRUE, liveSearch = TRUE, selectedTextFormat = "count > 3",
      size = 10, virtualScroll = 100, dropupAuto = FALSE
    )
  )
}

# ---- The 3D viewers ------------------------------------------------------

# One NGL representation per residue class, named for it.
#
# The viewer builds all six from the start, each with that class's fixed
# colour and a selection that stays empty until the class is ticked. Showing
# a class is then a change of selection rather than a new representation,
# which is the difference between the camera staying where the operator put
# it and snapping back to the start every time a box is ticked.
site_repr <- function(code) paste0("site_", code)

# The colour of each site representation in a theme, keyed by its name --
# the form the browser wants for a themed snapshot.
# Only the classes actually ticked. A representation whose selection is
# "none" still accepts a colour change, and NGL then queues a rebuild for a
# representation that draws nothing; that rebuild never completes, the
# stage's task counter never returns to zero, and makeImage() -- which waits
# on it -- never renders. That is what made the PNG export spin forever.
site_colors <- function(theme, codes) {
  cols <- residue_colors(theme)
  codes <- intersect(names(cols), as.character(codes))
  setNames(unname(cols[codes]), vapply(codes, site_repr, character(1)))
}

# Point the six site representations of an open viewer at the ticked classes
show_sites <- function(widget_id, codes) {
  codes <- as.character(codes)
  for (code in residue_codes()) {
    NGLVieweR::NGLVieweR_proxy(widget_id) |>
      NGLVieweR::updateSelection(
        site_repr(code),
        sele = if (code %in% codes) residue_sele(code) else "none"
      )
  }
}

# protein_widget(): a target's structure as a scene, in one theme ----
#
# The same function builds what is on screen and what an export writes, so
# the file cannot show something the viewer never did.
protein_widget <- function(st, style, scheme, sites, theme, background,
                           spin = FALSE) {
  cols <- residue_colors(theme)
  # File contents and a named format -- never a path, never an accession
  # code. An accession would send NGL to RCSB for the structure, and KiwiMS
  # has no network to send it over.
  w <- NGLVieweR::NGLVieweR(st$text, format = st$format)
  w <- NGLVieweR::stageParameters(w, backgroundColor = background)
  w <- NGLVieweR::addRepresentation(
    w, style, param = list(name = "main", colorScheme = scheme)
  )
  for (code in residue_codes()) {
    w <- NGLVieweR::addRepresentation(
      w, "ball+stick",
      param = list(
        name = site_repr(code),
        sele = if (code %in% sites) residue_sele(code) else "none",
        color = unname(cols[[code]])
      )
    )
  }
  if (isTRUE(spin)) {
    w <- NGLVieweR::setSpin(w, TRUE)
  }
  w
}

# A select inside a modal. Selectize hangs its dropdown inside the input's
# own container, which the modal body then clips and scrolls -- so a list of
# warheads opened a second scrollbar inside the first one and the choices
# below the fold could not be reached. Hanging it on <body> instead takes it
# out of the modal's overflow entirely, and selectize then flips it above the
# field when there is no room below.
modal_select <- function(id, label, choices, selected = NULL) {
  selectizeInput(
    id, label, choices = choices, selected = selected,
    width = "100%",
    options = list(dropdownParent = "body")
  )
}

# confirm_modal(): ask before something that cannot be undone ----
#
# Every destructive action in a campaign goes through here, so they all ask
# the same way and none of them is the one that quietly did not. `id` is the
# input the confirming button sends on; the caller observes it and does the
# work there, re-reading the selection rather than trusting what was on
# screen when the dialog opened.
confirm_modal <- function(ns, id, title, verb, ...) {
  showModal(modalDialog(
    title = title,
    size = "m",
    easyClose = TRUE,
    div(...),
    footer = tagList(
      modalButton("Dismiss"),
      actionButton(ns(id), verb, class = "btn-danger")
    )
  ))
}

# A select whose label sits beside it rather than above it. Three of these
# stack up in the viewer toolbar, and a label on its own line above each one
# costs a row of the structure for nothing: the labels are short and the
# fields are narrow, so they fit on the line together.
inline_field <- function(...) {
  div(class = "field-inline", ...)
}

# The residue classes, each beside the colour it is drawn in. The picker is
# the legend for anyone who keeps the legend itself switched off, and the
# grid is what keeps the boxes in columns -- inline checkboxes are as wide
# as their labels, so Serine and Histidine never line up.
#
# No group label: six boxes reading "Cysteine", "Lysine", "Serine" need
# nothing above them saying they are residues.
residue_picker <- function(id, selected) {
  cols <- residue_colors(VIEWER_THEME)
  codes <- residue_codes()
  div(
    class = "residue-picker",
    checkboxGroupInput(
      id, NULL,
      choiceValues = codes,
      choiceNames = lapply(codes, function(code) {
        tagList(
          span(
            class = "residue-swatch",
            style = sprintf("--residue-color:%s", unname(cols[[code]]))
          ),
          span(residue_label(code))
        )
      }),
      selected = selected
    )
  )
}

viewer_switches <- function(ns, prefix) {
  div(
    class = "viewer-switches",
    input_switch(ns(paste0(prefix, "_legend")), "Legend", value = TRUE),
    input_switch(ns(paste0(prefix, "_spin")), "Spin", value = FALSE)
  )
}

# Put the camera back. NGL's own, one line, and the thing anyone reaches for
# after dragging a structure out of sight.
#
# No full-screen button: the viewer now runs to the edges of its tab with
# nothing but a toolbar over it, so there is no card left for it to escape.
viewer_buttons <- function(ns, prefix) {
  div(
    class = "viewer-buttons",
    actionButton(ns(paste0(prefix, "_reset")), "Reset view",
                 icon = icon("arrows-to-dot")),
    structure_dl_popover(ns, paste0("campaign_", prefix))
  )
}

# The viewer and the legend that floats over it, as one fillable block
viewer_stage <- function(ns, prefix) {
  as_fill_item(div(
    class = "viewer-stage",
    NGLVieweR::NGLVieweROutput(ns(paste0(prefix, "_view")), height = "100%"),
    uiOutput(ns(paste0(prefix, "_legend_ui")))
  ))
}

# A small drawing of the fold, beside the target's name. Rendered once per
# target and kept in the campaign file (campaign_structure.R), so a card
# that redraws on every change of the campaign is not re-reading every atom
# of a crystal structure to put a 120 px picture on screen.
target_thumb <- function(path, target_id) {
  png <- tryCatch(target_thumbnail(path, target_id), error = function(e) NULL)
  if (is.null(png)) {
    return(NULL)
  }
  img(
    class = "campaign-target-thumb",
    src = dataURI(png, mime = "image/png"),
    alt = ""
  )
}

# A button on a target card that opens one of that target's own views with
# the target already chosen there.
#
# One input for every card rather than one per card: a button per target
# would need an observer per target, created and destroyed each time the
# list redraws, and the id it would be keyed by is exactly the value this
# sends instead.
jump_button <- function(ns, input_id, target_id, label, icon_name,
                        enabled = TRUE) {
  tags$button(
    type = "button",
    class = "btn btn-default btn-sm",
    disabled = if (enabled) NULL else NA,
    onclick = sprintf(
      "Shiny.setInputValue('%s', %d, {priority: 'event'});",
      ns(input_id), as.integer(target_id)
    ),
    icon(icon_name), label
  )
}

# A name a file system will take, for an export named after what it shows
safe_name <- function(x) {
  out <- gsub("[^A-Za-z0-9._-]+", "_", as.character(x)[1])
  if (is.na(out) || !nzchar(out)) "Structure" else out
}

overview_ui <- function(ns) {
  section_card(
    ns,
    nav_panel(
      "Summary",
      card_grid(
        col_widths = 12,
        row_heights = c("1fr", "11.5rem"),
        uiOutput(ns("overview_boxes"), fill = TRUE),
        result_card(
          ns,
          "Library Progress",
          uiOutput(ns("overview_progress_text"), class = "campaign-notes"),
          plotlyOutput(ns("overview_progress"), height = "90px"),
          full_screen = FALSE
        )
      )
    ),
    nav_panel("History", table_fill(ns, "event_log"))
  )
}

target_ui <- function(ns) {
  section_card(
    ns,
    nav_panel(
      "Targets",
      div(
        class = "toolbar",
        actionButton(ns("add_target"), "Add target", icon = icon("plus"),
                     class = "btn-primary"),
        actionButton(ns("edit_target"), "Edit selected", icon = icon("pen")),
        actionButton(ns("remove_target"), "Remove selected",
                     icon = icon("trash"))
      ),
      card_grid(
        col_widths = c(8, 4),
        table_fill(ns, "target_table"),
        panel(class = "overflow-auto", uiOutput(ns("target_detail")))
      )
    ),
    nav_panel(
      "Structure",
      uiOutput(ns("structure_controls")),
      uiOutput(ns("structure_view_ui"), fill = TRUE, class = "viewer-pane")
    ),
    nav_panel(
      "Sites",
      uiOutput(ns("sites_controls")),
      uiOutput(ns("sites_note"), class = "campaign-notes"),
      table_fill(ns, "residue_table")
    )
  )
}

library_ui <- function(ns) {
  section_card(
    ns,
    nav_panel(
      "Compounds",
      div(
        class = "toolbar",
        actionButton(ns("add_compounds"), "Add compounds",
                     icon = icon("plus"), class = "btn-primary"),
        actionButton(ns("open_compound_structure"), "Show structure",
                     icon = icon("cube")),
        actionButton(ns("edit_compound"), "Edit selected",
                     icon = icon("pen")),
        actionButton(ns("remove_compound"), "Remove selected",
                     icon = icon("trash")),
        actionButton(ns("remove_library"), "Remove library",
                     icon = icon("trash-can"))
      ),
      table_fill(ns, "library_table")
    ),
    nav_panel(
      "Structure",
      uiOutput(ns("compound_controls")),
      uiOutput(ns("compound_view_ui"), fill = TRUE, class = "viewer-pane")
    )
  )
}

plan_ui <- function(ns) {
  section_card(
    ns,
    nav_panel(
      "Design",
      card_grid(
        col_widths = c(8, 4),
        panel(uiOutput(
          ns("plan_controls"),
          class = "d-flex flex-column gap-3"
        )),
        panel(uiOutput(ns("plan_summary")))
      )
    ),
    nav_panel("Layout", table_fill(ns, "plan_table")),
    nav_panel(
      "Plates",
      uiOutput(ns("sheet_controls")),
      table_fill(ns, "planned_plates")
    )
  )
}

settings_ui <- function(ns) {
  section_card(
    ns,
    nav_panel(
      "Analysis",
      uiOutput(ns("settings_controls")),
      table_fill(ns, "settings_table")
    )
  )
}

results_ui <- function(ns) {
  ratio <- span(sym("k", "inact"), "/", sym("K", "I"))
  section_card(
    ns,
    nav_panel("Ranking", table_fill(ns, "ranking_table")),
    nav_panel(
      "Potency",
      card_grid(
        col_widths = c(6, 6),
        plot_fill(
          ns, span("Compounds by", ratio), "rank",
          settings = plot_count_setting(
            ns, "rank_top_n", "Compounds shown", 30, 5, 200, 5,
            "The strongest first."
          )
        ),
        plot_fill(
          ns, "Reactivity vs. Affinity", "kinact_ki",
          settings = plot_count_setting(
            ns, "kinact_label_n", "Compounds named", 15, 0, 100, 5,
            "The rest stay on the plot and answer on hover."
          )
        )
      )
    ),
    nav_panel(
      "Coverage",
      card_grid(
        col_widths = c(6, 6),
        plot_fill(
          ns, "Compounds Tested", "coverage",
          settings = plot_count_setting(
            ns, "coverage_max", "Rows shown", 60, 10, 400, 10,
            "One row per compound and target."
          )
        ),
        plot_fill(
          ns, "Repeated Measurements", "replicate",
          settings = tagList(
            plot_count_setting(
              ns, "replicate_top_n", "Series shown", 25, 5, 200, 5,
              "Widest spread first."
            ),
            plot_count_setting(
              ns, "replicate_min", "Least repeats", 2, 2, 20, 1,
              "A series measured fewer times than this is left out."
            )
          )
        )
      )
    ),
    nav_panel(
      "Experiments",
      div(
        class = "toolbar",
        uiOutput(ns("register_ui")),
        actionButton(ns("experiment_details"), "Details",
                     icon = icon("circle-info")),
        actionButton(ns("remove_experiment"), "Remove selected",
                     icon = icon("trash"))
      ),
      table_fill(ns, "experiment_table")
    )
  )
}

# ---- small helpers -------------------------------------------------------

# help_id(): the help page belonging to the section now open ----
#
# Built from the area and the tab title rather than listed, so a new section
# gets its help by adding one entry to campaign_help. A combination with no
# page returns NULL and the button simply does not appear, which beats a
# help button that opens nothing.
help_id <- function(area, section) {
  if (is.null(area) || is.null(section) || !length(section) ||
        !nzchar(section)) {
    return(NULL)
  }
  id <- paste0(
    "help_", area, "_", tolower(gsub("[^A-Za-z0-9]+", "_", section))
  )
  if (!id %in% names(campaign_help)) NULL else id
}

fact <- function(label, value) {
  empty <- is.null(value) || is.na(value) || !nzchar(as.character(value))
  tagList(
    span(class = "text-muted", label),
    span(if (empty) "\u2014" else as.character(value))
  )
}

# The sequence mass ignores disulfides, cleavage, glycans and tags, so it
# differs from a real measured mass -- but a gap of tens of kDa is a wrong
# construct or a typo, which is worth saying out loud.
mass_note <- function(seq_mass, declared) {
  values <- suppressWarnings(as.numeric(strsplit(
    as.character(declared), "/", fixed = TRUE
  )[[1]]))
  values <- values[is.finite(values)]
  if (!length(values)) {
    return(NULL)
  }
  gap <- min(abs(values - seq_mass))
  if (gap <= 2000) {
    return(NULL)
  }
  status_line("warn", sprintf(
    paste(
      "The declared mass differs from the bare sequence by %.0f Da.",
      "Modifications, tags or a cleaved signal peptide explain some of",
      "that; a gap this size is worth checking."
    ),
    gap
  ))
}

# run_units(): which units this run's hits were declared in ----
# The conversion module encodes them in the column labels ("Conc. [nM]"),
# which is also where it reads them back from, so the campaign derives them
# the same way rather than asking the operator to restate what the config
# already said.
run_units <- function(run) {
  hs <- run$hits_summary
  if (is.null(hs) || !ncol(hs)) {
    return(character(0))
  }
  conc_col <- grep("^Conc", names(hs), value = TRUE)[1]
  time_col <- grep("^Time", names(hs), value = TRUE)[1]
  unit_of <- function(label) {
    if (is.na(label) || !grepl("\\[", label)) {
      return(NA_character_)
    }
    sub(".*\\[(.+)\\].*", "\\1", label)
  }
  out <- c(Concentration = unit_of(conc_col), Time = unit_of(time_col))
  out[!is.na(out)]
}

# A name the operator will usually keep: the next free plate number in this
# campaign, so registering three runs in a row does not mean typing three
# names or hitting the unique-name refusal twice.
default_experiment_name <- function(path) {
  n <- tryCatch(
    campaign_query(path, "SELECT COUNT(*) AS n FROM experiment")$n[[1]],
    error = function(e) 0L
  )
  sprintf("Plate %02d", as.integer(n) + 1L)
}

# resolve_instrument(): the instrument row for a typed name, created once ----
# Typing the instrument per experiment is what an operator will actually do;
# keeping one row per distinct name means the campaign can still group by it
# later without a separate instrument screen to maintain.
resolve_instrument <- function(path, name) {
  name <- trimws(as.character(name %||% ""))
  if (!nzchar(name)) {
    return(NULL)
  }
  tryCatch(
    with_campaign_tx(path, function(con) {
      found <- DBI::dbGetQuery(
        con, "SELECT instrument_id FROM instrument WHERE name = ?",
        params = list(name)
      )
      if (nrow(found)) {
        return(as.integer(found$instrument_id[[1]]))
      }
      DBI::dbExecute(
        con, "INSERT INTO instrument (name) VALUES (?)", params = list(name)
      )
      as.integer(
        DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[[1]]
      )
    }),
    error = function(e) NULL
  )
}

# Fills its card: the rows scroll between the head and the page numbers
plain_table <- function(df) {
  datatable(
    df,
    rownames = FALSE,
    selection = "single",
    options = list(
      pageLength = 50,
      scrollX = TRUE,
      scrollY = TRUE,
      scrollCollapse = TRUE,
      dom = "tip"
    )
  )
}

pretty_names <- function(x) {
  out <- gsub("_", " ", x)
  paste0(toupper(substr(out, 1, 1)), substring(out, 2))
}

parse_numbers <- function(text) {
  if (is.null(text) || !nzchar(trimws(text))) {
    return(numeric(0))
  }
  vals <- suppressWarnings(as.numeric(trimws(
    strsplit(as.character(text), "[,;]")[[1]]
  )))
  vals[is.finite(vals)]
}

blank_na <- function(x) {
  x <- trimws(as.character(x %||% ""))
  if (!nzchar(x)) NA_character_ else x
}

# The other direction, for filling an edit dialog: a textInput given NA shows
# the string "NA", which the operator then has to delete by hand.
na_blank <- function(x) {
  x <- as.character(x %||% "")
  if (length(x) != 1L || is.na(x)) "" else x
}

toast_ok <- function(msg) {
  show_toast(title = msg, text = NULL, type = "success", timer = 3000,
             timerProgressBar = TRUE)
}
toast_warn <- function(msg) {
  show_toast(title = msg, text = NULL, type = "warning", timer = 3500,
             timerProgressBar = TRUE)
}
toast_error <- function(msg) {
  show_toast(title = msg, text = NULL, type = "error", timer = 6000,
             timerProgressBar = TRUE)
}

`%||%` <- function(x, y) if (is.null(x)) y else x
