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
  bslib[card, card_body, card_header, layout_column_wrap, nav_item,
        nav_panel, navset_card_tab, tooltip, value_box],
  DT[DTOutput, datatable, renderDT],
  NGLVieweR,
  plotly[plotlyOutput, renderPlotly],
  shiny[
    actionButton,
    checkboxGroupInput,
    checkboxInput,
    div,
    downloadButton,
    downloadHandler,
    fileInput,
    h4,
    h5,
    icon,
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
    showModal,
    modalDialog,
    modalButton,
    removeModal,
    span,
    tagList,
    tags,
    textInput,
    textAreaInput,
    uiOutput,
  ],
  shinyWidgets[show_toast],
  stats[setNames],
)

box::use(
  app /
    logic /
    campaign_db[app_version, campaign_counts, campaign_info, campaign_query,
                with_campaign_tx],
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
  ],
  app / logic / campaign_sheet[plate_sheet_html],
  app / logic / campaign_structure[
    color_choices,
    read_structure_upload,
    representation_choices,
    residue_choices,
    residue_selection,
    structure_accept,
    structure_targets,
    structure_text,
  ],
  app / logic / help_modal[bind_help],
  app / logic / help_pages[campaign_help],
  app / logic / logging[write_log],
  app / logic / palette[dark_background],
  app / logic / user_settings[read_user_settings, user_settings_changed],
)

box::use(
  DBI[dbExecute, dbGetQuery],
)

#' @export
ui <- function(id) {
  ns <- NS(id)

  div(
    class = "campaign-main",
    uiOutput(ns("no_campaign")),
    uiOutput(ns("panels"))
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
      div(
        class = "campaign-placeholder",
        h4("No campaign open"),
        p(paste(
          "A screening campaign collects the plates run against one target,",
          "so their compounds can be ranked against each other."
        )),
        p(tags$em(
          "Create a new campaign or open an existing one from the sidebar."
        ))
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
      tooltip(
        div(
          class = "tooltip-bttn campaign-help",
          tags$button(
            type = "button",
            class = "btn",
            `aria-label` = "Help",
            onclick = sprintf(
              "Shiny.setInputValue('%s', Math.random(), {priority: 'event'});",
              ns(id)
            ),
            icon("circle-question")
          )
        ),
        "Help",
        placement = "bottom"
      )
    })

    bind_help(input, campaign_help)

    # ---- Overview ---------------------------------------------------------
    output$overview_boxes <- renderUI({
      req(has_campaign())
      tick()
      counts <- campaign_counts(path())
      progress <- campaign_progress(path())

      # No showcase icon on any of them. bslib scales a showcase to fill a
      # third of the box, which made five boxes as tall as the plot below
      # them to say five numbers. These also absorb the sidebar's old
      # Contents list, so each count is in one place rather than two.
      layout_column_wrap(
        width = "165px",
        fill = FALSE,
        class = "campaign-counts",
        value_box(title = "Targets", value = counts$targets),
        value_box(title = "Library", value = counts$compounds),
        value_box(title = "Plates planned", value = counts$plates),
        value_box(title = "Experiments", value = counts$experiments),
        value_box(
          title = "Compounds measured",
          value = counts$compounds_measured
        ),
        value_box(title = "kinact/KI fits", value = progress$fits)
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
        return(p(tags$em(
          "Import a compound library to see how far the campaign has got."
        )))
      }
      p(sprintf(
        "%d of %d compounds measured (%.1f %%); %d remaining.",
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
          textInput(ns("ed_name"), "Name", value = row$name,
                    width = "100%"),
          layout_column_wrap(
            width = "200px",
            selectInput(
              ns("ed_role"), "Role",
              choices = c("Primary target" = "primary",
                          "Counter-screen" = "counterscreen"),
              selected = row$role, width = "100%"
            ),
            textInput(ns("ed_uniprot"), "UniProt",
                      value = na_blank(row$uniprot), width = "100%"),
            textInput(ns("ed_gene"), "Gene",
                      value = na_blank(row$gene), width = "100%"),
            textInput(ns("ed_mass"), "Measured mass(es)",
                      value = na_blank(row$declared_masses), width = "100%")
          ),
          textAreaInput(ns("ed_notes"), "Notes", width = "100%",
                        height = "70px", value = na_blank(row$notes)),
          p(class = "campaign-note", paste(
            "The sequence and the structure are not editable. Either one",
            "changes which residues are candidate sites, so replacing the",
            "target is clearer than editing it in place."
          ))
        ),
        footer = tagList(
          modalButton("Cancel"),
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

      showModal(modalDialog(
        title = "Remove this target?",
        size = "m",
        easyClose = TRUE,
        div(
          p(sprintf(
            "\"%s\" and its candidate sites will be removed.", row$name
          )),
          p(class = "campaign-note", paste(
            "Plates and experiments that named this target keep their rows",
            "and their results; only the link to the target is cleared."
          ))
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirm_remove_target"), "Remove",
                       class = "btn-danger")
        )
      ))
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
        return(div(
          class = "campaign-empty",
          p("No target yet."),
          p(tags$em(paste(
            "A campaign is defined by what it screens against.",
            "Add the protein, with its sequence if you have it."
          )))
        ))
      }

      cards <- lapply(seq_len(nrow(tg)), function(i) {
        row <- tg[i, ]
        seq_txt <- row$sequence
        n_cys <- if (isTruthy(seq_txt)) count_residues(seq_txt, "C") else NA
        mass <- if (isTruthy(seq_txt)) sequence_mass(seq_txt) else NA_real_

        card(
          card_header(row$name),
          card_body(
            div(
              class = "target-facts",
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
            }
          )
        )
      })
      do.call(tagList, cards)
    })

    output$residue_table <- renderDT({
      req(has_campaign())
      tick()
      res <- campaign_query(
        path(),
        "SELECT t.name AS Target, r.aa AS Residue, r.position AS Position,
                CASE r.selected WHEN 1 THEN 'yes' ELSE '' END AS Selected,
                r.source AS Source,
                ROUND(r.score, 4) AS Score,
                COALESCE(r.rationale, '') AS Why
           FROM target_residue r JOIN target t USING (target_id)
          ORDER BY t.name, r.position"
      )
      plain_table(res, page_length = 15)
    })

    # ---- Ligandability ----------------------------------------------------
    # Scoring is on a button rather than on selecting a target. It reads
    # every atom of the structure, and a panel that recomputed whenever the
    # dropdown moved would make an operator wait for an answer they were
    # only passing through.
    ligandability <- reactiveVal(NULL)

    output$ligandability_controls <- renderUI({
      req(has_campaign())
      if (!has_structures()) {
        return(div(
          class = "campaign-empty",
          p("No structure to score yet."),
          p(tags$em(paste(
            "Attach a PDB or mmCIF file to a target, and its cysteines can",
            "be ranked by how reachable the structure makes them look."
          )))
        ))
      }
      found <- structure_list()
      div(
        class = "campaign-toolbar",
        selectInput(
          ns("ligandability_target"), NULL, width = "210px",
          choices = setNames(found$target_id, found$name)
        ),
        actionButton(ns("score_cysteines"), "Score cysteines",
                     icon = icon("flask"), class = "btn-primary"),
        actionButton(ns("save_scores"), "Save to sites",
                     icon = icon("floppy-disk"))
      )
    })

    observeEvent(input$ligandability_target, {
      ligandability(NULL)
    })

    observeEvent(input$score_cysteines, {
      req(has_campaign(), input$ligandability_target)
      found <- tryCatch(
        target_ligandability(path(), as.integer(input$ligandability_target)),
        error = function(e) {
          toast_error(conditionMessage(e))
          NULL
        }
      )
      req(!is.null(found))
      ligandability(found)
      if (!nrow(found)) {
        toast_warn("No cysteine in that structure.")
      }
    })

    observeEvent(input$save_scores, {
      found <- ligandability()
      if (is.null(found) || !nrow(found)) {
        toast_warn("Score a structure first.")
        return()
      }
      written <- tryCatch(
        store_ligandability(
          path(), as.integer(input$ligandability_target), found
        ),
        error = function(e) {
          toast_error(conditionMessage(e))
          NULL
        }
      )
      req(!is.null(written))
      if (!written) {
        toast_warn(paste(
          "No site matched. The structure's residues are not in the",
          "sequence this target was given."
        ))
        return()
      }
      tick(tick() + 1L)
      toast_ok(sprintf("%d site%s scored.", written,
                       if (written == 1L) "" else "s"))
    })

    output$ligandability_note <- renderUI({
      found <- ligandability()
      if (is.null(found)) {
        return(NULL)
      }
      if (!nrow(found)) {
        return(p(class = "campaign-note",
                 "That structure contains no cysteine."))
      }

      # The agreement figure is the one number that says whether any of the
      # rest can be trusted: it is how much of the structure the sequence
      # explains, and a low one means the file is a different protein.
      agreement <- suppressWarnings(min(found$agreement, na.rm = TRUE))
      matched <- if (!is.finite(agreement)) {
        paste(
          "This target has no sequence, so the structure's own residue",
          "numbers are all there is and nothing can be saved to Sites."
        )
      } else if (agreement < 0.9) {
        sprintf(paste(
          "Only %.0f%% of the structure matches this target's sequence.",
          "Check the file is the right protein before reading the ranking."
        ), 100 * agreement)
      } else {
        sprintf(
          "The structure matches the sequence for %.0f%% of its residues.",
          100 * agreement
        )
      }

      tagList(
        p(class = "campaign-note", matched),
        p(class = "campaign-note", paste(
          "A rank, not a verdict.", score_method(), "scores a cysteine from",
          "how exposed its thiol is and what surrounds it, both measured",
          "from one conformation of one crystal. Cysteines already in a",
          "disulfide are listed last and left unscored: there is no free",
          "thiol for a warhead to reach."
        ))
      )
    })

    output$ligandability_table <- renderDT({
      found <- ligandability()
      req(!is.null(found), nrow(found) > 0L)
      plain_table(
        data.frame(
          Chain = found$chain,
          `In structure` = found$resno,
          Position = found$position,
          `SASA (A2)` = found$sasa,
          Neighbours = found$neighbours,
          Basic = found$basic,
          `Nearest ligand (A)` = found$ligand,
          Disulfide = ifelse(found$disulfide, "yes", ""),
          Score = ifelse(found$disulfide, NA_real_, found$score),
          check.names = FALSE,
          stringsAsFactors = FALSE
        ),
        page_length = 15
      )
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

    output$structure_controls <- renderUI({
      req(has_campaign())
      if (!has_structures()) {
        return(NULL)
      }
      found <- structure_list()
      div(
        class = "campaign-toolbar",
        selectInput(
          ns("structure_target"), NULL, width = "210px",
          choices = setNames(found$target_id, found$name)
        ),
        selectInput(
          ns("structure_style"), NULL, width = "165px",
          choices = representation_choices()
        ),
        selectInput(
          ns("structure_color"), NULL, width = "195px",
          choices = color_choices()
        ),
        checkboxGroupInput(
          ns("structure_sites"), NULL, inline = TRUE,
          choices = residue_choices(), selected = "C"
        )
      )
    })

    output$structure_view_ui <- renderUI({
      req(has_campaign())
      if (!has_structures()) {
        return(div(
          class = "campaign-empty",
          p("No structure in this campaign yet."),
          p(tags$em(paste(
            "Attach a PDB or mmCIF file when you add a target. It is kept",
            "inside the campaign file, so it travels with it."
          )))
        ))
      }
      div(
        class = "campaign-structure",
        NGLVieweR::NGLVieweROutput(ns("structure_view"), height = "430px")
      )
    })

    output$structure_view <- NGLVieweR::renderNGLVieweR({
      req(has_campaign(), input$structure_target)
      st <- structure_text(path(), as.integer(input$structure_target))
      req(st)

      # File contents and a named format -- never a path, never an
      # accession code. An accession would send NGL to RCSB for the
      # structure, and KiwiMS has no network to send it over.
      NGLVieweR::NGLVieweR(st$text, format = st$format) |>
        NGLVieweR::stageParameters(backgroundColor = dark_background) |>
        NGLVieweR::addRepresentation(
          isolate(input$structure_style) %||% "cartoon",
          param = list(
            name = "main",
            colorScheme = isolate(input$structure_color) %||% "chainname"
          )
        ) |>
        NGLVieweR::addRepresentation(
          "ball+stick",
          param = list(
            name = "sites",
            sele = residue_selection(isolate(input$structure_sites)),
            color = "yellow"
          )
        )
    })

    # The three controls below drive the open viewer through its proxy. A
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

    observeEvent(input$structure_sites, {
      NGLVieweR::NGLVieweR_proxy("structure_view") |>
        NGLVieweR::updateSelection(
          "sites",
          sele = residue_selection(input$structure_sites)
        )
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # Without this a structure NGL cannot parse leaves an empty black box
    # and no explanation at all.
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
          textInput(ns("tgt_name"), "Name", width = "100%",
                    placeholder = "RACA"),
          layout_column_wrap(
            width = "200px",
            selectInput(
              ns("tgt_role"), "Role",
              choices = c("Primary target" = "primary",
                          "Counter-screen" = "counterscreen"),
              width = "100%"
            ),
            textInput(ns("tgt_uniprot"), "UniProt (optional)", width = "100%"),
            textInput(ns("tgt_gene"), "Gene (optional)", width = "100%"),
            textInput(
              ns("tgt_mass"), "Measured mass(es)",
              placeholder = "50122 or 50000/50122", width = "100%"
            )
          ),
          textAreaInput(
            ns("tgt_sequence"), "Sequence (FASTA or plain, optional)",
            width = "100%", height = "120px",
            placeholder = ">sp|P00000|RACA_HUMAN\nMKTCCAYK..."
          ),
          fileInput(
            ns("tgt_structure"),
            "Structure (PDB or mmCIF, optional)",
            width = "100%", accept = structure_accept()
          ),
          p(class = "campaign-note", paste(
            "A sequence lists every cysteine, lysine, serine, tyrosine,",
            "threonine and histidine as a candidate site. A structure file",
            "is stored in the campaign and drawn under Structure."
          ))
        ),
        footer = tagList(
          modalButton("Cancel"),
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

      ok <- tryCatch(
        {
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
      bump()
      write_log(paste("Campaign target added:", name))
      toast_ok(paste("Added", name))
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
        h5(sprintf("%d compound(s) ready to import", n)),
        if (length(res$issues)) {
          div(
            class = "campaign-issues",
            lapply(res$issues, function(msg) div(class = "issue", msg))
          )
        },
        if (n) {
          div(
            textInput(
              ns("library_name"), "Library name", width = "100%",
              value = tools::file_path_sans_ext(input$library_file$name %||% "")
            ),
            textInput(ns("library_vendor"), "Vendor (optional)",
                      width = "100%"),
            actionButton(
              ns("do_import"), "Import into campaign",
              icon = icon("file-import"), class = "btn-primary"
            )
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
      plain_table(show, page_length = 10)
    })

    observeEvent(input$do_import, {
      req(has_campaign())
      res <- prepared()
      req(res, nrow(res$compounds))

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

      prepared(NULL)
      bump()
      write_log(sprintf(
        "Campaign library imported: %s (%d compounds)",
        input$library_name, nrow(res$compounds)
      ))
      toast_ok(sprintf("Imported %d compound(s)", nrow(res$compounds)))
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
      plain_table(cmp, page_length = 15)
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

    output$compound_controls <- renderUI({
      cmp <- drawable_compounds()
      if (!nrow(cmp)) {
        return(NULL)
      }
      div(
        class = "campaign-structure-controls",
        selectInput(
          ns("compound_pick"), "Compound", width = "100%",
          choices = setNames(cmp$compound_id, cmp$name)
        ),
        selectInput(
          ns("compound_style"), "Draw as", width = "100%",
          choices = c("Ball and stick" = "ball+stick",
                      "Licorice" = "licorice",
                      "Spacefill" = "spacefill"),
          selected = "ball+stick"
        )
      )
    })

    output$compound_view_ui <- renderUI({
      cmp <- drawable_compounds()
      if (!nrow(cmp)) {
        return(div(
          class = "campaign-empty",
          p("No compound in this campaign carries a structure."),
          p(tags$em(paste(
            "Import a library from an SDF and its drawing comes with it.",
            "A compound added by name or by SMILES has no coordinates,",
            "and KiwiMS does not invent them."
          )))
        ))
      }
      div(
        class = "campaign-structure",
        NGLVieweR::NGLVieweROutput(ns("compound_view"), height = "430px")
      )
    })

    output$compound_view <- NGLVieweR::renderNGLVieweR({
      req(has_campaign(), input$compound_pick)
      row <- campaign_query(
        path(),
        "SELECT molblock FROM compound WHERE compound_id = ?",
        params = list(as.integer(input$compound_pick))
      )
      req(nrow(row))
      block <- as.character(row$molblock[[1]])
      req(nzchar(block))

      # Two elements for the same reason as a protein structure: NGLVieweR
      # reads a single short string with no newline as a PDB accession and
      # goes to the network for it. A molblock always has newlines, but the
      # guarantee should not rest on that.
      NGLVieweR::NGLVieweR(c(block, ""), format = "sdf") |>
        NGLVieweR::stageParameters(backgroundColor = dark_background) |>
        NGLVieweR::addRepresentation(
          isolate(input$compound_style) %||% "ball+stick",
          param = list(name = "mol", colorScheme = "element")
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
          selectInput(
            ns("edit_warhead"), "Warhead", width = "100%",
            choices = warhead_choices(),
            selected = current$warhead[[1]] %||% "other"
          ),
          numericInput(
            ns("edit_delta"), "Mass shift [Da], if you know it",
            value = current$delta_mass_monoiso[[1]], width = "100%"
          ),
          p(class = "campaign-note", paste(
            "Changing the warhead recomputes the mass shift from the",
            "formula. A number typed here overrides that: a measured adduct",
            "outranks a predicted one."
          ))
        ),
        footer = tagList(
          modalButton("Cancel"),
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

    # Removing a whole library is the one destructive action here big enough
    # to be worth confirming: it takes every compound in it, and an operator
    # who meant to remove one row would otherwise lose ten thousand.
    observeEvent(input$remove_library, {
      req(has_campaign())
      row <- selected_compound()
      req(row)

      n <- campaign_query(
        path(),
        "SELECT COUNT(*) AS n FROM compound WHERE library_id = ?",
        params = list(as.integer(row$library_id))
      )$n[[1]]

      showModal(modalDialog(
        title = "Remove this library?",
        size = "m",
        easyClose = TRUE,
        div(
          p(sprintf(
            "\"%s\" holds %d compound(s). Removing it removes all of them.",
            row$library_name %||% "(unnamed)", n
          )),
          p(class = "campaign-note", paste(
            "Experiments already registered keep their results: a",
            "measurement stores the compound's name beside the link, so it",
            "survives the compound being removed."
          ))
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirm_remove_library"), "Remove",
                       class = "btn-danger")
        )
      ))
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
    observeEvent(input$save_compounds, {
      req(has_campaign())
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

      shiny::updateTextAreaInput(session, "manual_compounds", value = "")
      bump()
      write_log(sprintf("Campaign compounds added: %d", added))
      toast_ok(sprintf(
        "Added %d compound%s", added, if (added == 1L) "" else "s"
      ))
    })

    # ---- Plan -------------------------------------------------------------
    output$plan_controls <- renderUI({
      req(has_campaign())
      tick()
      cmp <- campaign_query(
        path(), "SELECT name FROM compound ORDER BY name"
      )
      if (!nrow(cmp)) {
        return(div(
          class = "campaign-empty",
          p("No compounds to plan with."),
          p(tags$em("Import a library first, on the Library tab."))
        ))
      }

      tagList(
        selectInput(
          ns("plan_compounds"), "Compounds",
          choices = cmp$name, multiple = TRUE,
          selected = utils::head(cmp$name, 8), width = "100%"
        ),
        layout_column_wrap(
          width = "200px",
          textInput(
            ns("plan_concs"), "Concentrations",
            value = "100, 250, 500, 1000, 2000", width = "100%"
          ),
          textInput(
            ns("plan_times"), "Time points", value = "10, 30, 60",
            width = "100%"
          ),
          selectInput(
            ns("plan_conc_unit"), "Concentration unit",
            choices = c("M", "mM", "\u03bcM", "nM", "pM"), selected = "nM",
            width = "100%"
          ),
          selectInput(
            ns("plan_time_unit"), "Time unit",
            choices = c("min", "s"), selected = "min", width = "100%"
          ),
          numericInput(ns("plan_reps"), "Replicates", value = 2, min = 1,
                       max = 8, step = 1, width = "100%"),
          selectInput(
            ns("plan_format"), "Plate format",
            choices = plate_format_choices(), selected = "96", width = "100%"
          )
        ),
        p(class = "campaign-note",
          "Concentrations and times are read as comma-separated lists."),
        actionButton(ns("save_plan"), "Save plates to campaign",
                     icon = icon("floppy-disk"), class = "btn-primary")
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
        return(p(tags$em(
          "Choose compounds, concentrations and time points to see the plan."
        )))
      }
      s <- plan$summary
      div(
        class = "plan-summary",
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
      plain_table(show, page_length = 12)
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
        return(p(class = "campaign-note", paste(
          "Save a plan above to get a plate sheet you can print and take",
          "to the bench."
        )))
      }
      div(
        class = "campaign-toolbar",
        selectInput(
          ns("sheet_plates"), NULL,
          choices = setNames(pl$plate_id, pl$label),
          selected = pl$plate_id, multiple = TRUE, width = "320px"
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
      plain_table(show, page_length = 15)
    })

    output$rank_plot <- renderPlotly(rank_plot(ranking()))
    output$kinact_ki_plot <- renderPlotly(kinact_ki_plot(ranking()))
    output$coverage_plot <- renderPlotly(coverage_plot(fits()))
    output$replicate_plot <- renderPlotly(replicate_plot(fits()))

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
        return(div(
          class = "campaign-empty",
          p(tags$em(paste(
            "Run a conversion with binding kinetics on the Conversion tab,",
            "then come back here to add it to the campaign."
          )))
        ))
      }
      drift <- settings_drift()
      tagList(
        div(
          class = "campaign-toolbar",
          span(sprintf(
            "%d protein-compound complex(es) ready to register.",
            length(run$kinetics)
          )),
          actionButton(
            ns("register_run"), "Add this analysis to the campaign",
            icon = icon("circle-plus"), class = "btn-primary"
          )
        ),
        if (length(drift)) {
          p(tags$em(sprintf(
            paste(
              "This analysis was run under a different %s than the campaign",
              "records. Registering it is allowed, but the ranking then",
              "mixes parameters."
            ),
            paste(drift, collapse = " and a different ")
          )))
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
            ns("exp_name"), "Experiment name", width = "100%",
            value = default_experiment_name(path())
          ),
          layout_column_wrap(
            width = "200px",
            textInput(ns("exp_date"), "Run date",
                      value = format(Sys.Date(), "%Y-%m-%d"), width = "100%"),
            textInput(ns("exp_operator"), "Operator",
                      value = Sys.getenv("USERNAME"), width = "100%"),
            selectInput(
              ns("exp_purpose"), "Purpose",
              choices = c("Primary screen" = "primary",
                          "Hit confirmation" = "confirmation",
                          "Dose-response / kinetics" = "doseresponse",
                          "Counter-screen" = "counterscreen"),
              width = "100%"
            ),
            textInput(ns("exp_instrument"), "Instrument", width = "100%",
                      placeholder = "Synapt XS")
          ),
          layout_column_wrap(
            width = "200px",
            textInput(ns("exp_method"), "Method / column", width = "100%"),
            textInput(ns("exp_buffer"), "Buffer", width = "100%")
          ),
          textAreaInput(ns("exp_notes"), "Notes", width = "100%",
                        height = "70px"),
          p(class = "campaign-note", paste(
            "The deconvolution parameters, the units and a checksum of the",
            "result database are recorded with it, so this experiment stays",
            "traceable to the data it came from."
          ))
        ),
        footer = tagList(
          modalButton("Cancel"),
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

    observeEvent(input$remove_experiment, {
      req(has_campaign())
      selected <- input$experiment_table_rows_selected
      if (!length(selected)) {
        toast_warn("Select an experiment in the table first.")
        return()
      }
      ex <- campaign_query(
        path(),
        "SELECT experiment_id FROM experiment ORDER BY experiment_id DESC"
      )
      id <- ex$experiment_id[selected[1]]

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
    settings_differences <- reactive({
      tick()
      # And on the session's settings, not only the campaign's. Without this
      # the panel keeps whatever it read when it was last computed: change a
      # value in the Settings modal and come back, and it still says the
      # session matches -- which is the single thing this panel exists to
      # answer, and it would be answering it wrongly.
      user_settings_changed()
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
          class = "campaign-toolbar",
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
            value = campaign_auto_apply(path()), width = "180px"
          )
        ),
        p(tags$em(note))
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
        toast_ok(paste("Settings profile", name, "is now active."))
      }
    })

    observeEvent(input$store_settings, {
      req(has_campaign())
      ok <- tryCatch(
        {
          campaign_settings_write(path(), read_user_settings())
          TRUE
        },
        error = function(e) {
          toast_error(conditionMessage(e))
          FALSE
        }
      )
      if (ok) {
        bump()
        write_log("Campaign settings taken from the session")
        toast_ok("The campaign now carries the session's saved settings.")
      }
    })

    # No bump(): nothing else reads the flag, and rebuilding the controls
    # under the cursor as the box is ticked is worse than not.
    observeEvent(input$settings_auto, {
      req(has_campaign())
      campaign_set_auto_apply(path(), isTRUE(input$settings_auto))
    }, ignoreInit = TRUE)

    reactive(path())
  })
}

# ---- UI builders ---------------------------------------------------------

# section_card(): the tabset one area of a campaign is shown in ----
#
# Plain tab titles -- an icon on each said nothing the word did not, and
# widened the strip -- and a help button pushed to the right of it. Every
# area shares one tab input id, so the server can tell which section is
# open without caring which area it belongs to.
section_card <- function(ns, ...) {
  navset_card_tab(
    id = ns("section"),
    # An explicit height, because bslib sizes a card's contents by filling
    # it: panes, bodies and plots are all flex items measured against the
    # card. Nothing above this card carries a height, so without one here
    # the whole chain resolves to zero -- the plot is built, reports 370px,
    # and still draws into nothing. Given a height it fills the window
    # instead, and each section scrolls inside it rather than off the page.
    height = "calc(100vh - 170px)",
    # And a body that is not itself a flex container, so a section taller
    # than the card scrolls instead of its last element being laid over the
    # one above it. Every plot in here carries its own height, so there is
    # nothing left for the fill layout to do.
    wrapper = function(...) card_body(..., fillable = FALSE),
    ...,
    nav_item(class = "campaign-tab-help", uiOutput(ns("section_help")))
  )
}

overview_ui <- function(ns) {
  section_card(
    ns,
    nav_panel(
      "Summary",
      uiOutput(ns("overview_boxes")),
      uiOutput(ns("overview_progress_text")),
      plotlyOutput(ns("overview_progress"), height = "90px")
    ),
    nav_panel("History", DTOutput(ns("event_log")))
  )
}

target_ui <- function(ns) {
  section_card(
    ns,
    nav_panel(
      "Targets",
      div(
        class = "campaign-toolbar",
        actionButton(ns("add_target"), "Add target", icon = icon("plus"),
                     class = "btn-primary"),
        actionButton(ns("edit_target"), "Edit selected", icon = icon("pen")),
        actionButton(ns("remove_target"), "Remove selected",
                     icon = icon("trash"))
      ),
      uiOutput(ns("target_detail")),
      DTOutput(ns("target_table"))
    ),
    nav_panel(
      "Structure",
      uiOutput(ns("structure_controls")),
      uiOutput(ns("structure_view_ui"))
    ),
    nav_panel(
      "Ligandability",
      uiOutput(ns("ligandability_controls")),
      uiOutput(ns("ligandability_note")),
      DTOutput(ns("ligandability_table"))
    ),
    nav_panel("Sites", DTOutput(ns("residue_table")))
  )
}

library_ui <- function(ns) {
  section_card(
    ns,
    nav_panel(
      "Compounds",
      # Above the table for the same reason as the Experiments toolbar: a
      # full page of compounds fills the card, and a button under the table
      # is one an operator has to scroll to find.
      div(
        class = "campaign-toolbar",
        actionButton(ns("edit_compound"), "Edit selected",
                     icon = icon("pen")),
        actionButton(ns("remove_compound"), "Remove selected",
                     icon = icon("trash")),
        actionButton(ns("remove_library"), "Remove library",
                     icon = icon("trash-can"))
      ),
      DTOutput(ns("library_table"))
    ),
    nav_panel(
      "Structure",
      uiOutput(ns("compound_controls")),
      uiOutput(ns("compound_view_ui"))
    ),
    nav_panel(
      "Add",
      textAreaInput(
        ns("manual_compounds"), NULL, width = "100%", height = "170px",
        placeholder = paste(
          "One compound per line.",
          "Add a formula after a comma to get its mass shift:",
          "\n\nBI-8925\nMLN-4760, C12H15Cl2NO3"
        )
      ),
      div(
        class = "campaign-toolbar",
        textInput(
          ns("manual_library"), NULL, value = "Added by hand",
          width = "220px"
        ),
        actionButton(ns("save_compounds"), "Add to campaign",
                     icon = icon("plus"), class = "btn-primary")
      )
    ),
    nav_panel(
      "Import",
      fileInput(
        ns("library_file"), NULL, width = "100%",
        accept = c(".sdf", ".smi", ".smiles", ".csv", ".tsv", ".txt",
                   ".xlsx", ".xls")
      ),
      uiOutput(ns("library_preview")),
      DTOutput(ns("library_preview_table"))
    )
  )
}

plan_ui <- function(ns) {
  section_card(
    ns,
    nav_panel(
      "Design",
      uiOutput(ns("plan_controls")),
      uiOutput(ns("plan_summary"))
    ),
    nav_panel("Layout", DTOutput(ns("plan_table"))),
    nav_panel(
      "Plates",
      DTOutput(ns("planned_plates")),
      uiOutput(ns("sheet_controls"))
    )
  )
}

settings_ui <- function(ns) {
  section_card(
    ns,
    nav_panel(
      "Analysis",
      uiOutput(ns("settings_controls")),
      DTOutput(ns("settings_table"))
    )
  )
}

results_ui <- function(ns) {
  section_card(
    ns,
    nav_panel("Ranking", DTOutput(ns("ranking_table"))),
    nav_panel(
      "Potency",
      layout_column_wrap(
        width = "430px",
        plotlyOutput(ns("rank_plot"), height = "370px"),
        plotlyOutput(ns("kinact_ki_plot"), height = "370px")
      )
    ),
    nav_panel(
      "Coverage",
      layout_column_wrap(
        width = "430px",
        plotlyOutput(ns("coverage_plot"), height = "370px"),
        plotlyOutput(ns("replicate_plot"), height = "370px")
      )
    ),
    nav_panel(
      "Experiments",
      uiOutput(ns("register_ui")),
      # Above the table rather than below it: a full page of experiments
      # fills the card, and a button under the table is one an operator has
      # to scroll to find.
      div(
        class = "campaign-toolbar",
        actionButton(ns("remove_experiment"), "Remove selected",
                     icon = icon("trash"))
      ),
      DTOutput(ns("experiment_table"))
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
  div(
    class = "session-info-row",
    span(class = "session-info-label", label),
    span(
      class = "session-info-value",
      if (is.null(value) || is.na(value) || !nzchar(as.character(value))) {
        "\u2014"
      } else {
        as.character(value)
      }
    )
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
  div(
    class = "campaign-issues",
    div(class = "issue", sprintf(
      paste(
        "The declared mass differs from the bare sequence by %.0f Da.",
        "Modifications, tags or a cleaved signal peptide explain some of",
        "that; a gap this size is worth checking."
      ),
      gap
    ))
  )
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

plain_table <- function(df, page_length = 10) {
  datatable(
    df,
    rownames = FALSE,
    selection = "single",
    options = list(
      pageLength = page_length,
      scrollX = TRUE,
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
