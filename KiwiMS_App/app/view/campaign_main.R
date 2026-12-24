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
  bslib[card, card_body, card_header, layout_column_wrap, nav_panel,
        navset_card_tab, value_box],
  DT[DTOutput, datatable, renderDT],
  plotly[plotlyOutput, renderPlotly],
  shiny[
    actionButton,
    div,
    downloadButton,
    downloadHandler,
    fileInput,
    h4,
    h5,
    icon,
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
    campaign_db[app_version, campaign_counts, campaign_query,
                with_campaign_tx],
  app / logic / campaign_import[
    add_target,
    count_residues,
    import_library,
    parse_fasta,
    prepare_library,
    sequence_mass,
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
  app / logic / campaign_sheet[plate_sheet_html],
  app / logic / logging[write_log],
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

    output$panels <- renderUI({
      req(has_campaign())
      navset_card_tab(
        id = ns("campaign_tabs"),
        nav_panel("Overview", icon = icon("gauge"), overview_ui(ns)),
        nav_panel("Target", icon = icon("dna"), target_ui(ns)),
        nav_panel("Library", icon = icon("flask"), library_ui(ns)),
        nav_panel("Plan", icon = icon("table-cells"), plan_ui(ns)),
        nav_panel("Results", icon = icon("ranking-star"), results_ui(ns))
      )
    })

    # ---- Overview ---------------------------------------------------------
    output$overview_boxes <- renderUI({
      req(has_campaign())
      tick()
      counts <- campaign_counts(path())
      progress <- campaign_progress(path())

      layout_column_wrap(
        width = "190px",
        fill = FALSE,
        value_box(
          title = "Experiments",
          value = counts$experiments,
          showcase = icon("vial"),
          theme = "primary"
        ),
        value_box(
          title = "Compounds measured",
          value = counts$compounds_measured,
          showcase = icon("flask")
        ),
        value_box(
          title = "kinact/KI fits",
          value = progress$fits,
          showcase = icon("chart-line")
        ),
        value_box(
          title = "Library",
          value = counts$compounds,
          showcase = icon("book")
        ),
        value_box(
          title = "Plates planned",
          value = counts$plates,
          showcase = icon("table-cells")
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
                r.source AS Source
           FROM target_residue r JOIN target t USING (target_id)
          ORDER BY t.name, r.position"
      )
      plain_table(res, page_length = 15)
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
            width = "100%", height = "140px",
            placeholder = ">sp|P00000|RACA_HUMAN\nMKTCCAYK..."
          ),
          p(class = "campaign-note", paste(
            "With a sequence, every cysteine, lysine, serine, tyrosine,",
            "threonine and histidine is listed as a candidate site."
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

      ok <- tryCatch(
        {
          add_target(
            path(),
            name = name,
            role = input$tgt_role %||% "primary",
            uniprot = blank_na(input$tgt_uniprot),
            gene = blank_na(input$tgt_gene),
            declared_masses = blank_na(input$tgt_mass),
            sequence = sequence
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
        p(class = "campaign-note", paste(
          "Values are read as a comma-separated list. The units are stored",
          "with the plate, so the plate sheet can print what goes in the",
          "well rather than a bare number."
        )),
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
        ),
        span(class = "campaign-note", paste(
          "Opens in the browser; Ctrl+P and Save as PDF gives one landscape",
          "page per plate."
        ))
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
      )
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

    reactive(path())
  })
}

# ---- UI builders ---------------------------------------------------------

overview_ui <- function(ns) {
  tagList(
    uiOutput(ns("overview_boxes")),
    card(
      card_header("Progress"),
      card_body(
        uiOutput(ns("overview_progress_text")),
        plotlyOutput(ns("overview_progress"), height = "90px")
      )
    ),
    card(
      card_header("History"),
      card_body(DTOutput(ns("event_log")))
    )
  )
}

target_ui <- function(ns) {
  tagList(
    div(
      class = "campaign-toolbar",
      actionButton(ns("add_target"), "Add target", icon = icon("plus"),
                   class = "btn-primary")
    ),
    uiOutput(ns("target_detail")),
    card(
      card_header("Targets"),
      card_body(DTOutput(ns("target_table")))
    ),
    card(
      card_header("Candidate modification sites"),
      card_body(
        p(class = "campaign-note", paste(
          "Every residue a covalent warhead could reach, listed from the",
          "sequence. Which of them is ligandable is a research question;",
          "KiwiMS does not guess at it."
        )),
        DTOutput(ns("residue_table"))
      )
    )
  )
}

library_ui <- function(ns) {
  tagList(
    card(
      card_header("Import a compound library"),
      card_body(
        p(class = "campaign-note", paste(
          "SDF, SMILES (.smi), CSV or Excel. Columns are matched by name --",
          "catalogue number, SMILES, formula, plate and well are picked up",
          "automatically where they are present."
        )),
        fileInput(
          ns("library_file"), NULL, width = "100%",
          accept = c(".sdf", ".smi", ".smiles", ".csv", ".tsv", ".txt",
                     ".xlsx", ".xls")
        ),
        uiOutput(ns("library_preview")),
        DTOutput(ns("library_preview_table"))
      )
    ),
    card(
      card_header("Compounds in this campaign"),
      card_body(
        p(class = "campaign-note", paste(
          "The mass shift is what the protein gains on modification, derived",
          "from the formula and the warhead class -- the number the",
          "experiment config used to ask for by hand."
        )),
        DTOutput(ns("library_table"))
      )
    )
  )
}

plan_ui <- function(ns) {
  tagList(
    card(
      card_header("Plan plates"),
      card_body(
        uiOutput(ns("plan_controls")),
        uiOutput(ns("plan_summary"))
      )
    ),
    card(
      card_header("Layout"),
      card_body(DTOutput(ns("plan_table")))
    ),
    card(
      card_header("Plates in this campaign"),
      card_body(
        DTOutput(ns("planned_plates")),
        uiOutput(ns("sheet_controls"))
      )
    )
  )
}

results_ui <- function(ns) {
  tagList(
    card(
      card_header("Ranking"),
      card_body(
        p(class = "campaign-note", paste(
          "Compounds ordered by kinact/KI, the second-order rate constant of",
          "the covalent reaction. Occupancy at a single time and",
          "concentration is not comparable between plates run differently;",
          "kinact/KI is."
        )),
        DTOutput(ns("ranking_table"))
      )
    ),
    layout_column_wrap(
      width = "480px",
      card(
        card_header("Potency"),
        card_body(plotlyOutput(ns("rank_plot"), height = "420px"))
      ),
      card(
        card_header("Reactivity against affinity"),
        card_body(
          p(class = "campaign-note", paste(
            "Dotted diagonals are lines of constant kinact/KI. Two compounds",
            "of equal potency can sit far apart along one -- tight binding",
            "and slow chemistry, or the reverse."
          )),
          plotlyOutput(ns("kinact_ki_plot"), height = "420px")
        )
      )
    ),
    layout_column_wrap(
      width = "480px",
      card(
        card_header("Coverage"),
        card_body(plotlyOutput(ns("coverage_plot"), height = "420px"))
      ),
      card(
        card_header("Between plates"),
        card_body(plotlyOutput(ns("replicate_plot"), height = "420px"))
      )
    ),
    card(
      card_header("Add the current analysis"),
      card_body(uiOutput(ns("register_ui")))
    ),
    card(
      card_header("Registered experiments"),
      card_body(
        DTOutput(ns("experiment_table")),
        div(
          class = "campaign-toolbar",
          actionButton(ns("remove_experiment"), "Remove selected",
                       icon = icon("trash"))
        )
      )
    )
  )
}

# ---- small helpers -------------------------------------------------------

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
