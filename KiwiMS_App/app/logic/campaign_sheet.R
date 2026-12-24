# app/logic/campaign_sheet.R
#
# The plate sheet: a planned plate as a piece of paper for the bench.
#
# Planning a plate in the app and then pipetting it from a laptop screen is how
# wells get swapped. What the bench needs is the physical grid, at the size of
# the plate in front of it, with the compound and the concentration in each
# well and the controls marked -- plus enough about the target and the
# compounds to set the run up without going back to the app.
#
# Why HTML and not PDF: the app already renders its deconvolution report with
# quarto, but that is a child process, a .qmd and the quarto CLI, and a real
# PDF of a table needs a LaTeX toolchain that would add hundreds of megabytes
# to an installer that is already 716 MB. A self-contained HTML file with a
# print stylesheet costs nothing, opens in the browser the app is already
# running in, and Ctrl+P gives the operator the PDF -- on their paper size,
# with their printer. The file is one page per plate, landscape, with the
# page breaks set so a plate is never split across two sheets.
#
# The document is built with htmltools tags rather than pasted strings: well
# contents come from vendor library files, and a compound called "A < B" must
# print as "A < B" and not break the grid.

box::use(
  htmltools[
    htmlEscape,
    tagList,
    tags,
  ],
  stats[setNames],
)
box::use(
  app / logic / campaign_db[campaign_info, campaign_query],
  app / logic / campaign_plan[plate_dimensions],
)

# Roles get a tint rather than a colour: a bench sheet is printed, often in
# grey, and a tint survives that where a hue does not. The border weight does
# the work the colour cannot.
# A value, or a stand-in when the column is absent, empty or NA. The rlang
# operator only catches NULL, and every one of these reads a database column
# that can be any of the three.
or_default <- function(x, default) {
  if (is.null(x) || length(x) != 1L || is.na(x)) {
    return(default)
  }
  x
}

ROLE_TINT <- c(
  sample = "#ffffff",
  vehicle = "#eceff1",
  positive = "#dbe9f4",
  blank = "#d6d6d6"
)

# sheet_css(): the whole stylesheet, inlined ----
# Inline because the file has to work from a USB stick in a lab with no
# network, and because a bench sheet that silently loses its grid when a
# stylesheet 404s is worse than no sheet.
sheet_css <- function() {
  "
:root { --ink:#1a1a1a; --rule:#9aa0a6; --faint:#6b7280; }
* { box-sizing: border-box; }
body {
  margin: 0; padding: 12mm;
  font-family: 'Segoe UI', Roboto, Helvetica, Arial, sans-serif;
  font-size: 10pt; color: var(--ink); background: #f3f4f6;
}
.sheet {
  background: #fff; padding: 10mm; margin: 0 auto 8mm;
  max-width: 290mm; box-shadow: 0 1px 4px rgba(0,0,0,.2);
}
.sheet-head { display: flex; justify-content: space-between;
  align-items: flex-start; gap: 8mm; border-bottom: 1.5pt solid var(--ink);
  padding-bottom: 3mm; margin-bottom: 4mm; }
.sheet-head h1 { font-size: 15pt; margin: 0 0 1mm; }
.sheet-head h2 { font-size: 11pt; font-weight: 600; margin: 0; color: var(--faint); }
.sheet-id { text-align: right; font-size: 9pt; color: var(--faint); }
.sheet-id strong { display: block; font-size: 13pt; color: var(--ink); }
.facts { display: flex; flex-wrap: wrap; gap: 2mm 8mm; margin: 0 0 4mm;
  font-size: 9pt; }
.facts div { white-space: nowrap; }
.facts span { color: var(--faint); }
.fill { display: flex; gap: 6mm; margin: 0 0 4mm; font-size: 9pt;
  color: var(--faint); }
.fill div { flex: 1; border-bottom: .75pt solid var(--rule); padding-bottom: 4mm; }

table.plate { border-collapse: collapse; width: 100%; table-layout: fixed;
  margin-bottom: 5mm; }
table.plate th, table.plate td { border: .5pt solid var(--rule);
  text-align: center; vertical-align: middle; overflow: hidden; }
table.plate th { background: #e8eaed; font-size: 8pt; padding: 1mm 0; }
table.plate th.corner { background: #fff; border: none; }
table.plate td { height: 13mm; padding: .5mm; line-height: 1.15; }
table.plate th.rowhead { width: 7mm; }
.w-name { font-weight: 600; font-size: 7.5pt; display: block;
  overflow-wrap: anywhere; }
.w-dose { font-size: 7pt; color: #374151; display: block; }
.w-empty { background: repeating-linear-gradient(45deg, #fafafa, #fafafa 2mm,
  #f0f0f0 2mm, #f0f0f0 4mm); }

/* 384 wells on one landscape page: smaller type, shorter rows. */
.f384 table.plate td { height: 7mm; }
.f384 .w-name { font-size: 5.5pt; }
.f384 .w-dose { font-size: 5pt; }
.f384 table.plate th { font-size: 6pt; }

h3 { font-size: 10pt; margin: 0 0 1.5mm; }
table.info { border-collapse: collapse; width: 100%; font-size: 8.5pt;
  margin-bottom: 4mm; }
table.info th, table.info td { border-bottom: .5pt solid var(--rule);
  padding: 1.2mm 2mm; text-align: left; }
table.info th { background: #f1f3f4; font-weight: 600; }
table.info td.num { text-align: right; font-variant-numeric: tabular-nums; }
.legend { display: flex; gap: 6mm; font-size: 8pt; margin-bottom: 3mm; }
.legend span { display: inline-flex; align-items: center; gap: 1.5mm; }
.swatch { width: 4mm; height: 4mm; border: .5pt solid var(--rule);
  display: inline-block; }
.foot { border-top: .5pt solid var(--rule); padding-top: 2mm;
  font-size: 7.5pt; color: var(--faint); display: flex;
  justify-content: space-between; gap: 4mm; }
.nodata { color: var(--faint); font-style: italic; font-size: 8.5pt; }

@media print {
  body { background: #fff; padding: 0; font-size: 9pt; }
  .sheet { box-shadow: none; margin: 0; padding: 0; max-width: none;
    page-break-after: always; }
  .sheet:last-child { page-break-after: auto; }
  .no-print { display: none; }
}
@page { size: A4 landscape; margin: 10mm; }
"
}

# fmt_num(): a number as the bench reads it ----
# Six significant digits, because this formats protein masses as well as
# concentrations, and four would print a 19285 Da target as 19280. No
# thousands separator: "2 000 nM" on a plate sheet reads as two numbers.
fmt_num <- function(x, digits = 6) {
  if (length(x) != 1L || is.na(x) || !is.numeric(x) || !is.finite(x)) {
    return(NA_character_)
  }
  out <- format(signif(x, digits), scientific = FALSE, trim = TRUE)
  sub("\\.0+$", "", out)
}

# dose_label(): "500 nM / 30 min", or as much of it as is known ----
dose_label <- function(conc, conc_unit, time, time_unit) {
  conc_txt <- fmt_num(conc)
  time_txt <- fmt_num(time)
  if (!is.na(conc_txt) && !is.na(conc_unit) && nzchar(conc_unit)) {
    conc_txt <- paste(conc_txt, conc_unit)
  }
  if (!is.na(time_txt) && !is.na(time_unit) && nzchar(time_unit)) {
    time_txt <- paste(time_txt, time_unit)
  }
  parts <- c(conc_txt, time_txt)
  parts <- parts[!is.na(parts)]
  if (!length(parts)) {
    return(NA_character_)
  }
  paste(parts, collapse = " / ")
}

# well_cell(): one well of the grid ----
well_cell <- function(row) {
  if (is.null(row)) {
    return(tags$td(class = "w-empty", ""))
  }
  label <- row$compound_name
  if (is.na(label) || !nzchar(label)) {
    # A control carries no compound: its role is what has to be in the well.
    label <- row$replicate
  }
  if (is.na(label) || !nzchar(label)) {
    label <- row$role
  }
  dose <- dose_label(row$concentration, row$conc_unit,
                     row$incubation, row$time_unit)
  tint <- unname(ROLE_TINT[or_default(row$role, "sample")])
  if (is.na(tint)) {
    tint <- ROLE_TINT[["sample"]]
  }
  tags$td(
    style = paste0("background:", tint, ";"),
    tags$span(class = "w-name", label),
    if (!is.na(dose)) tags$span(class = "w-dose", dose)
  )
}

# plate_grid(): the wells as the physical plate ----
plate_grid <- function(wells, format) {
  dims <- plate_dimensions(format)
  row_ids <- LETTERS[seq_len(dims$rows)]
  col_ids <- seq_len(dims$cols)

  by_well <- if (nrow(wells)) {
    setNames(split(wells, seq_len(nrow(wells))), wells$well)
  } else {
    list()
  }

  tags$table(
    class = "plate",
    tags$thead(tags$tr(
      tags$th(class = "corner", ""),
      lapply(col_ids, function(cc) tags$th(as.character(cc)))
    )),
    tags$tbody(lapply(row_ids, function(rr) {
      tags$tr(
        tags$th(class = "rowhead", rr),
        lapply(col_ids, function(cc) {
          well_cell(by_well[[paste0(rr, cc)]])
        })
      )
    }))
  )
}

# info_table(): a small table, or a line saying there is nothing to show ----
info_table <- function(df, headers, empty) {
  if (is.null(df) || !nrow(df)) {
    return(tags$p(class = "nodata", empty))
  }
  numeric_col <- vapply(df, is.numeric, logical(1))
  tags$table(
    class = "info",
    tags$thead(tags$tr(lapply(headers, tags$th))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i) {
      tags$tr(lapply(seq_along(df), function(j) {
        value <- df[[j]][i]
        text <- if (is.numeric(value)) fmt_num(value) else as.character(value)
        if (is.na(text)) {
          text <- "\u2014"
        }
        tags$td(class = if (numeric_col[j]) "num" else NULL, text)
      }))
    }))
  )
}

# fact(): one label-value pair of the header strip ----
fact <- function(label, value) {
  if (is.null(value) || length(value) != 1L || is.na(value) ||
        !nzchar(as.character(value))) {
    return(NULL)
  }
  tags$div(tags$span(paste0(label, ": ")), as.character(value))
}

# sheet_data(): everything one sheet needs, in one pass ----
#
# Read once and build from the result, rather than querying per plate: a
# campaign sheet for twenty plates would otherwise open the database eighty
# times for data that has not changed between them.
#' @export
sheet_data <- function(path, plate_ids = NULL) {
  plates <- if (is.null(plate_ids) || !length(plate_ids)) {
    campaign_query(path, "SELECT * FROM plate ORDER BY plate_id")
  } else {
    campaign_query(
      path,
      sprintf(
        "SELECT * FROM plate WHERE plate_id IN (%s) ORDER BY plate_id",
        paste(rep("?", length(plate_ids)), collapse = ",")
      ),
      params = as.list(as.integer(plate_ids))
    )
  }
  if (!nrow(plates)) {
    stop("There are no plates to print.", call. = FALSE)
  }

  wells <- campaign_query(
    path,
    sprintf(
      "SELECT * FROM plate_well WHERE plate_id IN (%s) ORDER BY plate_id, well",
      paste(rep("?", nrow(plates)), collapse = ",")
    ),
    params = as.list(as.integer(plates$plate_id))
  )

  list(
    campaign = campaign_info(path),
    targets = campaign_query(path, "SELECT * FROM target ORDER BY target_id"),
    compounds = campaign_query(
      path,
      "SELECT compound_id, name, catalogue_id, formula, mw_monoiso, warhead,
              delta_mass_monoiso, stock_conc, stock_unit, plate_barcode, well
         FROM compound"
    ),
    plates = plates,
    wells = wells
  )
}

# plate_section(): one plate, one printed page ----
plate_section <- function(plate, wells, data, generated) {
  campaign <- data$campaign
  target <- if (!is.na(plate$target_id) && nrow(data$targets)) {
    hit <- data$targets[data$targets$target_id == plate$target_id, ]
    if (nrow(hit)) hit[1, ] else data$targets[1, ]
  } else if (nrow(data$targets)) {
    data$targets[1, ]
  } else {
    NULL
  }

  samples <- wells[wells$role == "sample", ]
  used <- unique(samples$compound_name[!is.na(samples$compound_name)])
  cmp <- data$compounds[data$compounds$name %in% used, ]
  # Keep the order the plate is pipetted in, not the order of the library.
  if (nrow(cmp)) {
    cmp <- cmp[order(match(cmp$name, used)), ]
  }

  conc_unit <- unique(samples$conc_unit[!is.na(samples$conc_unit)])
  time_unit <- unique(samples$time_unit[!is.na(samples$time_unit)])
  series <- function(column, unit) {
    vals <- sort(unique(samples[[column]][!is.na(samples[[column]])]))
    if (!length(vals)) {
      return(NA_character_)
    }
    txt <- paste(vapply(vals, fmt_num, character(1)), collapse = ", ")
    if (length(unit) == 1L && !is.na(unit) && nzchar(unit)) {
      paste(txt, unit)
    } else {
      txt
    }
  }

  compound_rows <- if (nrow(cmp)) {
    data.frame(
      Compound = cmp$name,
      Catalogue = cmp$catalogue_id,
      Formula = cmp$formula,
      MW = cmp$mw_monoiso,
      Warhead = cmp$warhead,
      `Delta mass` = cmp$delta_mass_monoiso,
      Source = ifelse(
        is.na(cmp$plate_barcode) & is.na(cmp$well),
        NA_character_,
        trimws(paste(
        ifelse(is.na(cmp$plate_barcode), "", cmp$plate_barcode),
        ifelse(is.na(cmp$well), "", cmp$well)
      ))
      ),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  } else {
    NULL
  }

  target_rows <- if (!is.null(target)) {
    data.frame(
      Target = target$name,
      UniProt = target$uniprot,
      Gene = target$gene,
      `Declared mass [Da]` = target$declared_masses,
      `Sequence mass [Da]` = target$mass_monoiso,
      Residues = target$sequence_length,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  } else {
    NULL
  }

  tags$section(
    class = paste0("sheet f", as.integer(plate$format)),
    tags$div(
      class = "sheet-head",
      tags$div(
        tags$h1(plate$label),
        tags$h2(or_default(campaign$name, "Campaign"))
      ),
      tags$div(
        class = "sheet-id",
        tags$strong(paste0(plate$format, "-well")),
        plate$purpose,
        tags$br(),
        plate$status
      )
    ),
    tags$div(
      class = "facts",
      fact("Target", if (!is.null(target)) target$name else NA_character_),
      fact("Concentrations", series("concentration", conc_unit)),
      fact("Time points", series("incubation", time_unit)),
      fact("Samples", nrow(samples)),
      fact("Controls", sum(wells$role != "sample")),
      fact("Wells used", nrow(wells))
    ),
    tags$div(
      class = "fill",
      tags$div("Operator"),
      tags$div("Date"),
      tags$div("Instrument"),
      tags$div("Buffer / lot"),
      tags$div("Protein lot")
    ),
    plate_grid(wells, plate$format),
    tags$div(
      class = "legend",
      lapply(names(ROLE_TINT), function(role) {
        tags$span(
          tags$span(
            class = "swatch",
            style = paste0("background:", ROLE_TINT[[role]], ";")
          ),
          role
        )
      })
    ),
    tags$h3("Target"),
    info_table(
      target_rows,
      c("Target", "UniProt", "Gene", "Declared mass [Da]",
        "Sequence mass [Da]", "Residues"),
      "No target recorded for this campaign."
    ),
    tags$h3("Compounds on this plate"),
    info_table(
      compound_rows,
      c("Compound", "Catalogue", "Formula", "MW [Da]", "Warhead",
        "\u0394 mass [Da]", "Source plate / well"),
      "The compounds on this plate are not in the campaign library."
    ),
    tags$div(
      class = "foot",
      tags$div(paste("KiwiMS campaign sheet \u00b7", generated)),
      tags$div(or_default(campaign$name, "")),
      tags$div(plate$label)
    )
  )
}

# plate_sheet_html(): the printable document ----
#
# Returns a complete, self-contained HTML document. The caller writes it to a
# file; nothing here touches the disk, which is what makes it testable.
#' @export
plate_sheet_html <- function(path, plate_ids = NULL,
                             generated = format(Sys.time(), "%Y-%m-%d %H:%M")) {
  data <- sheet_data(path, plate_ids)

  sections <- lapply(seq_len(nrow(data$plates)), function(i) {
    plate <- data$plates[i, ]
    plate_section(
      plate,
      data$wells[data$wells$plate_id == plate$plate_id, , drop = FALSE],
      data,
      generated
    )
  })

  title <- paste(
    or_default(data$campaign$name, "Campaign"),
    "\u2014 plate sheet"
  )

  body <- tagList(
    tags$p(
      class = "no-print nodata",
      "Print this page (Ctrl+P) and choose Save as PDF.",
      " One plate per page, landscape."
    ),
    sections
  )

  # The shell is written out rather than built with tags$head: htmltools
  # treats a head tag as Shiny's dependency slot and hoists it out of the
  # rendered string, which silently cost this document its stylesheet. Only
  # the title is interpolated, and it is escaped.
  paste0(
    "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n",
    "<meta charset=\"utf-8\">\n",
    "<meta name=\"viewport\" ",
    "content=\"width=device-width, initial-scale=1\">\n",
    "<title>", htmlEscape(title), "</title>\n",
    "<style>", sheet_css(), "</style>\n",
    "</head>\n<body>\n",
    paste(as.character(body), collapse = "\n"),
    "\n</body>\n</html>\n"
  )
}
