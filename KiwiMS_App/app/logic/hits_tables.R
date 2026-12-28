# app/logic/hits_tables.R

# Hits tables: their columns, filters and rendering

box::use(
  app / logic / conversion_colors[get_contrast_color],
  app / logic / conversion_constants[chart_js, hits_col_full_names],
  app / logic / conversion_tables[show_preferred_column],
  app / logic / conversion_units[conc_display],
  app / logic / hit_search[is_complex_row, mass_shift_label],
  app / logic / palette[tint],
)

box::use(
  rlang[`%||%`],
)

# Filter function for table view
#' @export
filter_table_view <- function(table, colors, inputs, units) {
  # Replace NA in color names
  names(colors)[is.na(names(colors))] <- "N/A"

  # Get optional concentration and time cols
  optional_cols <- if (length(units) == 2) {
    c(units[["Concentration"]], units[["Time"]])
  } else {
    NULL
  }

  # Adducts of different proteoforms land on different peaks and stay separate
  # rows, so the mass-shift label has to name the proteoform - otherwise the
  # rows are indistinguishable
  multi_species <- length(unique(table$`Theor. Prot. [Da]`)) > 1

  # Merge non-preferred hits per peak into their preferred counterpart
  table <- table |>
    dplyr::arrange(
      `Sample ID`,
      `Cmp Name`,
      `Peak Signal [Da]`,
      dplyr::desc(Preferred == "TRUE"),
      dplyr::desc(suppressWarnings(as.numeric(`Theor. Cmp [Da]`)))
    ) |>
    dplyr::group_by(`Sample ID`, `Cmp Name`, `Peak Signal [Da]`) |>
    dplyr::reframe(
      truncSample_ID = `truncSample_ID`[1],
      dplyr::across(dplyr::any_of(optional_cols), ~ .x[1]),
      mass_stoich_html = mass_shift_label(
        `Theor. Cmp [Da]`,
        `Bind. Stoich.`,
        species_mass = `Theor. Prot. [Da]`[1],
        multi_species = multi_species,
        sep = "&thinsp;"
      ),
      # Hidden in the table, but the proteoform has to reach the export: the
      # visible Mass Shift column is HTML and is dropped on the way out
      `Theor. Prot. [Da]` = `Theor. Prot. [Da]`[1],
      `Theor. Cmp [Da]` = {
        theor <- `Theor. Cmp [Da]`
        valid <- !is.na(theor) & theor != "N/A"
        if (any(valid)) theor[valid][1] else NA_character_
      },
      `Bind. Stoich.` = {
        theor <- `Theor. Cmp [Da]`
        stoich <- `Bind. Stoich.`
        valid <- !is.na(theor) & theor != "N/A"
        if (any(valid)) stoich[valid][1] else NA_character_
      },
      `Binding [%]` = {
        pref <- `Binding [%]`[Preferred == "TRUE"]
        if (length(pref) > 0) pref[1] else `Binding [%]`[1]
      },
      `Tot. Binding [%]` = `Tot. Binding [%]`[1]
    ) |>
    dplyr::select(-`Peak Signal [Da]`)

  table <- if (length(units) == 2) {
    dplyr::arrange(
      table,
      `Cmp Name`,
      as.numeric(.data[[units[["Concentration"]]]]),
      as.numeric(.data[[units[["Time"]]]])
    )
  } else {
    dplyr::arrange(
      table,
      `Cmp Name`,
      `Tot. Binding [%]`,
      `Binding [%]`,
      `Sample ID`
    )
  }

  # Prepare data frame for table
  tbl <- table |>
    dplyr::ungroup() |>
    dplyr::select(
      `Sample ID` = `Sample ID`,
      `Cmp Name` = `Cmp Name`,
      dplyr::any_of(optional_cols),
      `Mass Shift` = mass_stoich_html,
      `Theor. Prot. [Da]` = `Theor. Prot. [Da]`,
      `Theor. Cmp [Da]` = `Theor. Cmp [Da]`,
      `Bind. Stoich.` = `Bind. Stoich.`,
      `Binding [%]` = `Binding [%]`,
      `Total %` = `Tot. Binding [%]`
    ) |>
    dplyr::mutate(
      # Truncated label used only for color matching / display; original Sample ID kept
      trunc_label = if (inputs$truncate_names) {
        table$`truncSample_ID`
      } else {
        `Sample ID`
      },
      `Cmp Name` = ifelse(is.na(`Cmp Name`), "N/A", `Cmp Name`),
      label_color = get_contrast_color(tint(colors)[match(
        if (
          length(units) == 2 && inputs$color_variable == units["Concentration"]
        ) {
          table[[units["Concentration"]]]
        } else if (inputs$color_variable == "Compounds") {
          `Cmp Name`
        } else if (inputs$color_variable == "Samples") {
          trunc_label
        },
        names(colors)
      )]),
      `Binding [%]` = `Binding [%]`,
      `Total %` = `Total %`,
      # As.character, because the row colour is applied browser side by
      # DT::styleEqual(): a numeric cell is compared against the level string,
      # which JavaScript parses back into a double. After a unit conversion
      # that round trip loses the last bit (0.9375 μM -> 9.375e-07 M reads back
      # one ULP off) and the row silently loses its colour. Comparing the
      # canonical strings on both sides sidesteps the float entirely.
      col_var = as.character(
        !!rlang::sym(
          if (
            length(units) == 2 &&
              inputs$color_variable == units[["Concentration"]]
          ) {
            units[["Concentration"]]
          } else if (inputs$color_variable == "Compounds") {
            "Cmp Name"
          } else if (inputs$color_variable == "Samples") {
            "trunc_label"
          }
        )
      )
    )

  # Show the concentration in the same canonical form. Besides matching the
  # colour key it keeps the column short: the raw double reaches the browser at
  # full precision and renders as 9.374999999999999e-7.
  if (length(units) == 2) {
    conc_col <- units[["Concentration"]]
    if (conc_col %in% names(tbl)) {
      tbl[[conc_col]] <- as.character(tbl[[conc_col]])
    }
  }

  return(tbl)
}

# Rendering function for relative binding table view
#' @export
render_table_view <- function(table, colors, tab, inputs, units) {
  # Replace NA in color names
  names(colors)[is.na(names(colors))] <- "N/A"

  # Apply bar renderer to binding column
  if (
    is.null(inputs$binding_bar) ||
      isTRUE(inputs$binding_bar)
  ) {
    render_binding <- htmlwidgets::JS(chart_js)
  } else {
    render_binding <- NULL
  }

  # Apply bar renderer to total binding column
  if (
    is.null(inputs$tot_binding_bar) ||
      isTRUE(inputs$tot_binding_bar)
  ) {
    render_tot_binding <- htmlwidgets::JS(chart_js)
  } else {
    render_tot_binding <- NULL
  }

  # Determine grouped row variable
  if (tab == "Compounds") {
    group_variable <- "Sample ID"
  } else if (any(tab %in% c("Samples", "Proteins"))) {
    group_variable <- "Cmp Name"
  } else {
    group_variable <- NULL
  }

  if (
    is.null(group_variable) ||
      length(unique(table[[group_variable]])) == nrow(table)
  ) {
    row_group <- NULL
  } else {
    row_group <- list(dataSrc = which(names(table) == group_variable) - 1)
  }

  # Display-only transforms: truncate Sample ID, format Mass Shift, coerce
  # binding columns to character when bar renderer is off
  if (isTRUE(inputs$truncate_names) && "trunc_label" %in% names(table)) {
    table[["Sample ID"]] <- table[["trunc_label"]]
  }
  if (!is.null(inputs$binding_bar) && !isTRUE(inputs$binding_bar)) {
    table[["Binding [%]"]] <- sprintf("%.1f", table[["Binding [%]"]])
  }
  if (!is.null(inputs$tot_binding_bar) && !isTRUE(inputs$tot_binding_bar)) {
    table[["Total %"]] <- sprintf("%.1f", table[["Total %"]])
  }
  # Concentrations as the plots write them (8×10⁻⁵ in molar units); the row
  # colours key on col_var, not on this column
  conc_col <- if ("Concentration" %in% names(units)) units[["Concentration"]]
  if (!is.null(conc_col) && conc_col %in% names(table)) {
    table[[conc_col]] <- conc_display(table[[conc_col]])
  }

  # Add  prefix to group rows
  if (!is.null(row_group)) {
    if (tab == "Compounds") {
      table$`Sample ID` <- paste("Sample:", table$`Sample ID`)
    } else if (any(tab %in% c("Samples", "Proteins"))) {
      table$`Cmp Name` <- paste("Compound:", table$`Cmp Name`)
    }
  }

  DT::datatable(
    data = table,
    # Names come from the user's files; only the mass shift is built as HTML.
    # styleEqual() below escapes the colours' levels to match.
    escape = setdiff(names(table), "Mass Shift"),
    extensions = "RowGroup",
    rownames = FALSE,
    class = "order-column",
    selection = "none",
    options = list(
      dom = 't',
      paging = FALSE,
      ordering = FALSE,
      # A table wider than its card scrolls sideways with its header
      scrollX = TRUE,
      scrollY = TRUE,
      scrollCollapse = TRUE,
      initComplete = htmlwidgets::JS(
        "function(settings, json) {",
        "  var api = this.api();",
        "  setTimeout(function() { api.columns.adjust(); }, 50);",
        "}"
      ),
      rowGroup = row_group,
      columnDefs = Filter(
        Negate(is.null),
        list(
          list(
            visible = ifelse(
              is.null(group_variable) ||
                length(unique(table[[group_variable]])) == nrow(table),
              TRUE,
              FALSE
            ),
            targets = group_variable
          ),
          list(
            visible = FALSE,
            targets = c(
              "col_var",
              "label_color",
              "trunc_label",
              "Theor. Prot. [Da]",
              "Theor. Cmp [Da]",
              "Bind. Stoich.",
              if (tab == "Concentration") "Cmp Name"
            )
          ),
          list(className = 'dt-center', targets = "_all"),
          list(className = 'dt-nowrap', targets = "Mass Shift"),
          list(
            targets = "Binding [%]",
            type = "num",
            className = if (!is.null(render_binding)) "bar-chart-col" else NULL,
            render = render_binding
          ),
          list(
            targets = "Total %",
            type = "num",
            className = if (!is.null(render_tot_binding)) {
              "bar-chart-col"
            } else {
              NULL
            },
            render = render_tot_binding
          ),
          list(
            targets = -1,
            className = 'dt-last-col'
          )
        )
      )
    )
  ) |>
    # Rows in a light tint of the plots' colours, read in black
    DT::formatStyle(
      columns = "col_var",
      target = 'row',
      backgroundColor = DT::styleEqual(
        levels = names(colors),
        values = tint(colors)
      ),
      color = DT::styleEqual(
        levels = names(colors),
        values = get_contrast_color(tint(colors))
      )
    ) |>
    (\(dt) {
      if (tab == "Proteins") {
        na_label <- if (!is.null(row_group)) "Compound: N/A" else "N/A"
        dt |>
          DT::formatStyle(
            "Cmp Name",
            target = "row",
            backgroundColor = DT::styleEqual(na_label, "transparent"),
            color = DT::styleEqual(na_label, "inherit")
          )
      } else {
        dt
      }
    })()
}

# Percentage columns of a hits table, drawn as bars in their cells: those of
# the Adduct View and the binding columns of the Sample View
#' @export
hits_bar_cols <- function(hits) {
  grep("\\[%\\]$", names(hits), value = TRUE)
}

# Columns of the hits table to pick from, and those picked by default. The
# sample, protein, compound, concentration and time are always shown, and so
# is Tot. Binding [%], which follows Binding [%] (see hits_view_table()).
#' @export
hits_col_choices <- function(hits, units) {
  fixed <- c(
    "Sample ID",
    "Protein",
    "Cmp Name",
    "truncSample_ID",
    "Tot. Binding [%]",
    if ("Concentration" %in% names(units)) units[["Concentration"]],
    if ("Time" %in% names(units)) units[["Time"]]
  )
  choices <- setdiff(names(hits), fixed)
  hidden <- c(
    "Well",
    "Replicate",
    "Unmatched [%]",
    # Shown when a peak had a reading that was not preferred
    if (!show_preferred_column(hits)) "Preferred",
    "Meas. Prot. [Da]",
    "Δ Prot. [Da]",
    "Int. Prot. [%]",
    "Int. Cmp [%]",
    "Δ Cmp [Da]"
  )

  list(choices = choices, selected = setdiff(choices, hidden))
}

# Columns of the two Table Views to pick from (those of the hits table), and
# those picked by default: Binding [%], and Preferred when the rows shown
# (`shown`, a subset of `hits`) include a reading that was not preferred
#' @export
table_view_col_choices <- function(hits, shown, units) {
  choices <- hits_col_choices(hits, units)$choices
  list(
    choices = choices,
    selected = intersect(
      c("Binding [%]", if (show_preferred_column(shown)) "Preferred"),
      choices
    )
  )
}

# Hits in the order of the hits table: by protein, then by concentration and
# time
#' @export
sort_hits_table <- function(hits, units) {
  num_sort_cols <- unname(units[intersect(
    c("Concentration", "Time"),
    names(units)
  )])

  dplyr::arrange(
    hits,
    Protein,
    dplyr::across(dplyr::all_of(num_sort_cols), as.numeric)
  )
}

# The hits table, one row per assignment of a peak, at the picked columns with
# Tot. Binding [%] right after Binding [%]. Every view of the hits (the Hits
# interface, the Table View of the Overview and Sample View) is a subset of it.
#' @export
hits_view_table <- function(
  hits,
  selected_cols,
  units,
  compounds = NULL,
  samples = NULL
) {
  binding_pos <- match("Binding [%]", selected_cols)
  selected_cols <- if (is.na(binding_pos)) {
    union(selected_cols, "Tot. Binding [%]")
  } else {
    append(selected_cols, "Tot. Binding [%]", after = binding_pos)
  }

  filter_hits_table(
    sort_hits_table(hits, units),
    selected_cols = selected_cols,
    compounds = compounds,
    samples = samples,
    units = units
  )
}

# The picked columns of a Sample View table (transform_per_adduct()). Binding,
# total and mass-shift columns are always shown; a picked column brings the
# columns of all proteoforms.
#' @export
sample_view_columns <- function(hits_table, selected_cols, units) {
  cols <- names(hits_table)
  shown <- cols == "Tot. Binding [%]" |
    !is.na(sample_view_col_kind(cols)) |
    hits_base_col(cols) %in% selected_cols
  filter_hits_table(hits_table, selected_cols = cols[shown], units = units)
}

# Table View of the Relative Binding interface: a hits_view_table() subset in
# the colours of the plots, with all percentages as bars
#' @export
render_hits_view <- function(
  hits_table,
  colors,
  color_variable,
  truncate_names = FALSE,
  units,
  empty_message = NULL
) {
  if (isTRUE(truncate_names)) {
    hits_table$`Sample ID` <- hits_table$truncSample_ID
  }

  render_hits_table(
    hits_table,
    concentration_colors = NULL,
    bar_chart = hits_bar_cols(hits_table),
    colors = colors,
    color_variable = color_variable,
    truncated = FALSE,
    dom = "t",
    empty_message = empty_message,
    units = units
  )
}

# Selection and filtering of hits table
#' @export
filter_hits_table <- function(
  hits_table,
  selected_cols = NULL,
  compounds = NULL,
  samples = NULL,
  units
) {
  # Filter compounds
  if (!is.null(compounds) && length(compounds) > 0) {
    hits_table <- dplyr::filter(
      hits_table,
      `Cmp Name` %in% compounds | is.na(`Cmp Name`)
    )
  }

  # Filter samples
  if (!is.null(samples) && length(samples) > 0) {
    hits_table <- dplyr::filter(hits_table, `Sample ID` %in% samples)
  }

  # Filter columns
  if (!is.null(selected_cols)) {
    selected_cols <- selected_cols[selected_cols %in% names(hits_table)]
  }

  std_cols <- c(
    "Sample ID",
    "Protein",
    "Cmp Name",
    if ("Concentration" %in% names(units)) units[["Concentration"]] else NULL,
    if ("Time" %in% names(units)) units[["Time"]] else NULL,
    "truncSample_ID"
  )

  hits_table <- hits_table |>
    dplyr::select(
      dplyr::any_of(std_cols),
      all_of(selected_cols)
    )

  return(hits_table)
}

# Columns of the hits table that describe a protein species (proteoform)
sample_view_species_cols <- c(
  "Theor. Prot. [Da]",
  "Meas. Prot. [Da]",
  "Δ Prot. [Da]",
  "Int. Prot. [%]"
)

# Name of a proteoform's column in the Sample View: its number PFk in place
# of "Prot." ("Int. PF2 [%]"), and "PFk [Da]" for its mass (Theor. Prot.
# [Da]). One name per entry of `pf`.
pf_col_name <- function(col, pf) {
  vapply(
    pf,
    function(p) {
      if (col == "Theor. Prot. [Da]") {
        paste0(p, " [Da]")
      } else {
        sub("Prot\\.", p, col)
      }
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# Number of each row's proteoform: the position of its mass among the masses
# declared for its protein (Mass n of the Proteins table), so PF1 is Mass 1
# there. Without the declaration (results loaded on their own) the masses of
# a protein are numbered by size.
proteoform_numbers <- function(protein, species, proteins_table) {
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  out <- rep(NA_integer_, length(species))
  protein <- as.character(protein)
  for (p in unique(protein[!is.na(species)])) {
    at <- which(protein %in% p & !is.na(species))
    row <- if (is.null(proteins_table)) NA else match(p, proteins_table$Protein)
    declared <- if (is.na(row)) {
      numeric(0)
    } else {
      num(unlist(proteins_table[row, -1, drop = FALSE]))
    }
    k <- vapply(
      species[at],
      function(m) {
        hit <- which(abs(declared - m) < 0.01)
        if (length(hit)) hit[which.min(abs(declared[hit] - m))] else NA_integer_
      },
      integer(1)
    )
    if (anyNA(k)) {
      k <- match(species[at], sort(unique(species[at])))
    }
    out[at] <- k
  }
  out
}

# Kind of each column of the Sample View by its name: "binding" ("Binding PF1
# + 2× Mass 1 [%]"), "total" ("Total Binding Mass 1 [%]"), "complex" ("Tot.
# Binding (A) [%]"), "mass" ("Mass 1", "A·Mass 1"), NA for the others
#' @export
sample_view_col_kind <- function(cols) {
  kind <- rep(NA_character_, length(cols))
  kind[grepl("^(.+·)?Mass [0-9]+$", cols)] <- "mass"
  kind[grepl("^Tot\\. Binding \\(.+\\) \\[%\\]$", cols)] <- "complex"
  kind[grepl("^Total Binding (.+·)?Mass [0-9]+ \\[%\\]$", cols)] <- "total"
  kind[grepl(
    "^Binding (P|PF[0-9]+) \\+ [0-9]+× (.+·)?Mass [0-9]+\\*? \\[%\\]$",
    cols
  )] <- "binding"
  kind
}

# Column names of the Sample View without their proteoform, so "Int. PF2
# [%]" reads as "Int. Prot. [%]" and "PF2 [Da]" as "Theor. Prot. [Da]": the
# column pickers, bars and number formats of the hits table name the columns
# this way.
#' @export
hits_base_col <- function(cols) {
  cols <- sub("^PF[0-9]+ \\[Da\\]$", "Theor. Prot. [Da]", cols)
  sub("^(Meas\\.|Δ|Int\\.) PF[0-9]+ \\[", "\\1 Prot. [", cols)
}

# Header tooltip of a hits table column: its full name, with the proteoform,
# compound and mass shift a Sample View column belongs to
#' @export
hits_col_tooltip <- function(cols) {
  of_compound <- function(x) if (nzchar(x)) paste0(" of ", x) else ""
  vapply(
    cols,
    function(col) {
      if (col %in% names(hits_col_full_names)) {
        return(hits_col_full_names[[col]])
      }
      pf_mass <- regmatches(col, regexec("^PF([0-9]+) \\[Da\\]$", col))[[1]]
      if (length(pf_mass)) {
        return(paste0(
          "Proteoform ",
          pf_mass[2],
          ": declared mass ",
          pf_mass[2],
          " of the protein (Proteins table) [Da]"
        ))
      }
      base <- hits_base_col(col)
      if (base != col && base %in% names(hits_col_full_names)) {
        pf <- sub("^.*PF([0-9]+).*$", "\\1", col)
        return(paste0(hits_col_full_names[[base]], ", proteoform ", pf))
      }
      binding <- regmatches(
        col,
        regexec(
          "^Binding (P|PF([0-9]+)) \\+ ([0-9]+)× (([^·]+)·)?Mass ([0-9]+)(\\*?) \\[%\\]$",
          col
        )
      )[[1]]
      if (length(binding)) {
        return(paste0(
          "Binding [%] of ",
          if (nzchar(binding[3])) {
            paste("proteoform", binding[3])
          } else {
            "the protein"
          },
          " carrying ",
          binding[4],
          " × mass shift ",
          binding[7],
          of_compound(binding[6]),
          if (nzchar(binding[8])) {
            ". *: not the preferred reading of its peak, not counted in the totals"
          }
        ))
      }
      total <- regmatches(
        col,
        regexec("^Total Binding (([^·]+)·)?Mass ([0-9]+) \\[%\\]$", col)
      )[[1]]
      if (length(total)) {
        return(paste0(
          "Total binding of mass shift ",
          total[4],
          of_compound(total[3]),
          ": its preferred readings over all proteoforms and stoichiometries"
        ))
      }
      complex <- regmatches(
        col,
        regexec("^Tot\\. Binding \\((.*)\\) \\[%\\]$", col)
      )[[1]]
      if (length(complex)) {
        return(paste0(
          "Total binding of the complex with ",
          complex[2],
          ", all proteoforms and mass shifts pooled"
        ))
      }
      mass <- regmatches(
        col,
        regexec("^(([^·]+)·)?Mass ([0-9]+)$", col)
      )[[1]]
      if (length(mass)) {
        return(paste0(
          "Declared mass shift ",
          mass[4],
          of_compound(mass[3]),
          " [Da]"
        ))
      }
      col
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# Sample View of the hits table: one row per sample. Once a sample holds
# several proteoforms, they are numbered as in the Proteins table (PF1 is the
# protein's Mass 1): PF1 [Da], PF2 [Da] hold their masses in place of Theor.
# Prot. [Da], and their values carry the number ("Int. PF2 [%]"). A sample
# declaring several compounds lists them in Cmp Name, its binding columns
# carry the compound ("A·Mass 1") and each complex gets its own Tot. Binding
# (compound) [%]. Every complex gets a column per declared mass shift of its
# compound (Mass n of the Compounds table), proteoform and stoichiometry,
# written as the complex: "Binding PF1 + 2× Mass 1 [%]" is proteoform 1 with
# two adducts of mass shift 1 ("P" without proteoforms). A reading that is not
# the preferred one of its peak is marked with an asterisk, "Binding P + 1×
# Mass 2* [%]". Total Binding Mass n [%] sums the preferred readings of the
# shift over all proteoforms and stoichiometries, so the totals of a sample add
# up to its Tot. Binding [%] as the rows of the Adduct View do.
# A shift (of a proteoform) a complex was found with gets a column for every
# stoichiometry up to max_multiples, the Max. Stoichiometry of the run, also
# one no sample reached. A measured sample declaring the compound reads 0 %
# where it has no complex, not N/A: no binding is as much a result as binding.
#' @export
transform_per_adduct <- function(
  hits_table,
  proteins_table,
  compounds_table,
  samples_table,
  max_multiples = NULL
) {
  if (!nrow(hits_table)) {
    return(hits_table)
  }

  complex_cols <- c(
    "Peak Signal [Da]",
    "Int. Cmp [%]",
    "Theor. Cmp [Da]",
    "Δ Cmp [Da]",
    "Bind. Stoich.",
    "Preferred",
    "Binding [%]"
  )
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))

  sample <- as.character(hits_table$`Sample ID`)
  samples <- unique(sample)
  species <- if ("Theor. Prot. [Da]" %in% names(hits_table)) {
    num(hits_table$`Theor. Prot. [Da]`)
  } else {
    rep(NA_real_, nrow(hits_table))
  }
  cmp <- as.character(hits_table$`Cmp Name`)

  # Qualified only when one sample holds several, so a table of one
  # proteoform and compound per sample keeps its plain column names
  several <- function(x) {
    known <- !is.na(x)
    any(tapply(x[known], sample[known], function(v) length(unique(v))) > 1)
  }
  by_species <- several(species)
  by_cmp <- several(cmp)

  # Proteoforms by number, PF1 being Mass 1 of the protein in the Proteins
  # table; their masses are the values of the PFk [Da] columns
  pf <- proteoform_numbers(hits_table$Protein, species, proteins_table)
  species_set <- sort(unique(pf[!is.na(pf)]))
  species_lab <- paste0("PF", species_set)

  # Compounds in the order of the Compounds table
  cmp_rank <- function(x) {
    rank <- match(x, compounds_table$Compound)
    rank[is.na(rank)] <- length(compounds_table$Compound) +
      match(x[is.na(rank)], sort(unique(x)))
    rank
  }

  # Values of the sample, from its first row
  sample_cols <- setdiff(
    names(hits_table),
    c(complex_cols, if (by_species) sample_view_species_cols)
  )
  out <- hits_table[!duplicated(sample), sample_cols, drop = FALSE]
  cmp_lists <- split(cmp, factor(sample, levels = samples))
  out$`Cmp Name` <- vapply(
    cmp_lists,
    function(x) {
      x <- unique(x[!is.na(x)])
      if (!length(x)) {
        NA_character_
      } else {
        paste(x[order(cmp_rank(x))], collapse = ", ")
      }
    },
    character(1),
    USE.NAMES = FALSE
  )

  # Values of each proteoform, expanded in place of the plain column: PF1
  # [Da], PF2 [Da] for Theor. Prot. [Da], Int. PF1 [%] for Int. Prot. [%]
  col_order <- names(hits_table)[!names(hits_table) %in% complex_cols]
  if (by_species) {
    first_of_species <- !duplicated(paste(sample, pf)) & !is.na(pf)
    species_cols <- intersect(sample_view_species_cols, names(hits_table))
    col_order <- unlist(lapply(col_order, function(col) {
      if (!col %in% species_cols) {
        return(col)
      }
      pf_col_name(col, species_lab)
    }))
    for (k in seq_along(species_set)) {
      rows <- which(first_of_species & pf == species_set[k])
      at <- match(samples, sample[rows])
      for (col in species_cols) {
        out[[pf_col_name(col, species_lab[k])]] <- hits_table[[col]][
          rows[at]
        ]
      }
    }
  }

  # A sample declaring several compounds gets the binding of each complex -
  # the protein, all its proteoforms pooled, with one compound - next to its
  # Tot. Binding [%], which pools the compounds too. The kinetics of a complex
  # are fitted to this value (complex_hits()).
  is_cx <- is_complex_row(hits_table)
  is_preferred <- if ("Preferred" %in% names(hits_table)) {
    !as.character(hits_table$Preferred) %in% "FALSE"
  } else {
    rep(TRUE, nrow(hits_table))
  }
  if (by_cmp && "Binding [%]" %in% names(hits_table)) {
    named <- which(!is.na(cmp))
    # Rows without a complex carry 0 % (NA for an unmeasured sample)
    share <- ifelse(
      is_cx[named] & !is_preferred[named],
      0,
      num(hits_table$`Binding [%]`[named])
    )
    complexes <- unique(cmp[named])
    complexes <- complexes[order(cmp_rank(complexes))]
    complex_tot_cols <- paste0("Tot. Binding (", complexes, ") [%]")
    summed <- tapply(share, paste(sample[named], cmp[named], sep = "\r"), sum)
    for (k in seq_along(complexes)) {
      out[[complex_tot_cols[k]]] <- as.vector(
        summed[paste(samples, complexes[k], sep = "\r")]
      )
    }
    at <- match("Tot. Binding [%]", col_order)
    col_order <- append(
      col_order,
      complex_tot_cols,
      after = if (is.na(at)) length(col_order) else at
    )
  }

  # Readings of the complexes, one column each
  cx <- which(is_cx)
  binding_cols <- character(0)
  if (length(cx)) {
    shift <- num(hits_table$`Theor. Cmp [Da]`[cx])
    # Position of the shift among the declared shifts of its compound. The
    # Compounds table refuses shifts within 0.01 Da of each other, so the
    # closest one within that is the one assigned.
    # Without its declaration (results loaded on their own) the shifts of a
    # compound are numbered by size
    declared_shifts <- lapply(
      stats::setNames(nm = unique(cmp[cx])),
      function(compound) {
        row <- match(compound, compounds_table$Compound)
        declared <- if (is.na(row)) {
          numeric(0)
        } else {
          num(unlist(compounds_table[row, -1, drop = FALSE]))
        }
        if (!any(!is.na(declared))) {
          declared <- sort(unique(round(shift[cmp[cx] %in% compound], 4)))
        }
        declared
      }
    )
    mass_no <- mapply(
      function(compound, m) {
        declared <- declared_shifts[[compound]]
        hit <- which(abs(declared - m) < 0.01)
        if (length(hit)) hit[which.min(abs(declared[hit] - m))] else NA_integer_
      },
      cmp[cx],
      shift,
      USE.NAMES = FALSE
    )
    keep <- !is.na(mass_no)
    cx <- cx[keep]
    shift <- shift[keep]
    mass_no <- mass_no[keep]
  }

  if (length(cx)) {
    stoich <- as.character(hits_table$`Bind. Stoich.`[cx])
    preferred <- is_preferred[cx]
    binding <- num(hits_table$`Binding [%]`[cx])
    sp_k <- if (by_species) {
      match(pf[cx], species_set)
    } else {
      rep(0, length(cx))
    }

    # Column names write the complex out: the protein (P) or its proteoform
    # (PFk) with k adducts of a mass shift, "Binding PF1 + 2× Mass 1 [%]",
    # "Binding P + 1× A·Mass 2* [%]" (a reading not preferred). The totals
    # pool the proteoforms, as Tot. Binding [%] and the kinetics do: they are
    # forms of one protein.
    shift_name <- function(compound, mass_no) {
      paste0(if (by_cmp) paste0(compound, "·") else "", "Mass ", mass_no)
    }
    binding_name <- function(sp, compound, mass_no, stoich, star = FALSE) {
      paste0(
        "Binding ",
        if (by_species) species_lab[sp] else "P",
        " + ",
        stoich,
        "× ",
        shift_name(compound, mass_no),
        ifelse(star, "*", ""),
        " [%]"
      )
    }
    total_name <- function(compound, mass_no) {
      paste0("Total Binding ", shift_name(compound, mass_no), " [%]")
    }

    # Column order by what the names tell apart. Without the compound (or the
    # proteoform) in the name, the samples of different compounds share a
    # column, which must not take the rank of whichever compound came first.
    rank_cmp <- if (by_cmp) cmp_rank(cmp[cx]) else 0

    readings <- rbind(
      data.frame(
        sample = sample[cx],
        col = shift_name(cmp[cx], mass_no),
        value = shift,
        stat = "first",
        rank_cmp = rank_cmp,
        rank_mass = mass_no,
        rank_species = 0,
        rank_kind = 0,
        rank_stoich = 0,
        rank_star = 0
      ),
      data.frame(
        sample = sample[cx],
        col = binding_name(sp_k, cmp[cx], mass_no, stoich, !preferred),
        value = binding,
        stat = "sum",
        rank_cmp = rank_cmp,
        rank_mass = mass_no,
        rank_species = sp_k,
        rank_kind = 1,
        rank_stoich = num(stoich),
        rank_star = as.numeric(!preferred)
      ),
      data.frame(
        sample = sample[cx],
        col = total_name(cmp[cx], mass_no),
        value = ifelse(preferred, binding, 0),
        stat = "sum",
        rank_cmp = rank_cmp,
        rank_mass = mass_no,
        rank_species = Inf,
        rank_kind = 2,
        rank_stoich = 0,
        rank_star = 0
      )
    )

    # 0 % readings of each stoichiometry, for every measured sample under the
    # columns of its compound (and proteoform): the shifts a complex was found
    # with as preferred reading - of that compound when the names carry it,
    # else of any compound declaring the shift. Summed with the readings above
    # they change nothing where a complex was found.
    seen <- unique(data.frame(
      key = if (by_cmp) cmp[cx] else "",
      mass_no = mass_no,
      sp = sp_k
    )[preferred, , drop = FALSE])
    measured <- which(
      !is.na(cmp) & !is.na(num(hits_table$`Binding [%]`))
    )
    present <- unique(data.frame(
      sample = sample[measured],
      cmp = cmp[measured],
      key = if (by_cmp) cmp[measured] else rep("", length(measured)),
      sp = if (by_species) {
        match(pf[measured], species_set)
      } else {
        rep(0, length(measured))
      }
    ))
    seeds <- merge(present[!is.na(present$sp), ], seen, by = c("key", "sp"))
    # The shift as the sample's compound declares it; a compound without it
    # has nothing to read there
    seeds$shift <- as.numeric(mapply(
      function(compound, k) {
        declared <- declared_shifts[[compound]]
        if (is.null(declared)) {
          row <- match(compound, compounds_table$Compound)
          declared <- if (is.na(row)) {
            numeric(0)
          } else {
            num(unlist(compounds_table[row, -1, drop = FALSE]))
          }
        }
        if (k <= length(declared)) declared[k] else NA_real_
      },
      seeds$cmp,
      seeds$mass_no,
      USE.NAMES = FALSE
    ))
    seeds <- seeds[!is.na(seeds$shift), , drop = FALSE]
    stoichs <- seq_len(max(
      suppressWarnings(as.integer(max_multiples)),
      num(stoich),
      na.rm = TRUE
    ))
    if (nrow(seeds)) {
      seeds <- seeds[rep(seq_len(nrow(seeds)), each = length(stoichs)), ]
      seeds$stoich <- rep(stoichs, length.out = nrow(seeds))
      seed_rank_cmp <- if (by_cmp) cmp_rank(seeds$cmp) else 0
      readings <- rbind(
        readings,
        data.frame(
          sample = seeds$sample,
          col = shift_name(seeds$cmp, seeds$mass_no),
          value = seeds$shift,
          stat = "first",
          rank_cmp = seed_rank_cmp,
          rank_mass = seeds$mass_no,
          rank_species = 0,
          rank_kind = 0,
          rank_stoich = 0,
          rank_star = 0
        ),
        data.frame(
          sample = seeds$sample,
          col = binding_name(
            seeds$sp,
            seeds$cmp,
            seeds$mass_no,
            seeds$stoich
          ),
          value = 0,
          stat = "sum",
          rank_cmp = seed_rank_cmp,
          rank_mass = seeds$mass_no,
          rank_species = seeds$sp,
          rank_kind = 1,
          rank_stoich = seeds$stoich,
          rank_star = 0
        ),
        data.frame(
          sample = seeds$sample,
          col = total_name(seeds$cmp, seeds$mass_no),
          value = 0,
          stat = "sum",
          rank_cmp = seed_rank_cmp,
          rank_mass = seeds$mass_no,
          rank_species = Inf,
          rank_kind = 2,
          rank_stoich = 0,
          rank_star = 0
        )
      )
    }

    first <- !duplicated(readings$col)
    cols <- readings[first, ]
    cols <- cols[
      order(
        cols$rank_cmp,
        cols$rank_mass,
        cols$rank_kind > 0,
        cols$rank_species,
        cols$rank_kind,
        cols$rank_stoich,
        cols$rank_star
      ),
    ]
    binding_cols <- cols$col

    key <- paste(readings$sample, readings$col, sep = "\r")
    summed <- tapply(readings$value, key, sum)
    first_value <- readings$value[!duplicated(key)]
    names(first_value) <- key[!duplicated(key)]
    for (i in seq_len(nrow(cols))) {
      at <- paste(samples, cols$col[i], sep = "\r")
      out[[cols$col[i]]] <- as.vector(
        if (cols$stat[i] == "sum") {
          summed[at]
        } else {
          first_value[at]
        }
      )
    }
  }

  out[, c(col_order, binding_cols), drop = FALSE]
}

# Rendering function of hits table
#' @export
render_hits_table <- function(
  hits_table,
  concentration_colors,
  single_conc = NULL,
  bar_chart = character(),
  colors = NULL,
  color_variable = NULL,
  truncated = NULL,
  clickable = FALSE,
  valid_concentrations = NULL,
  per_adduct = FALSE,
  dom = NULL,
  empty_message = NULL,
  units
) {
  # Bars and number formats are picked by column; a proteoform's column of
  # the Sample View takes those of its plain column (see hits_base_col())
  base_cols <- hits_base_col(names(hits_table))
  bar_chart <- names(hits_table)[
    base_cols %in% bar_chart | names(hits_table) %in% bar_chart
  ]

  # Adapt table layout
  if (!is.null(single_conc)) {
    menu_length <- list(c(25, -1), c('25', 'All'))
    dom_value <- "t"
  } else {
    menu_length <- list(
      c(15, 25, 50, 100, -1),
      c('15', '25', '50', '100', 'All')
    )
    dom_value <- "fti"
  }
  dom_value <- dom %||% dom_value

  # 0-based indices of hidden columns (truncSample_ID); used to align
  # td:eq() visible-index with the data-array index in rowCallback
  hidden_col_json <- jsonlite::toJSON(
    which(names(hits_table) == "truncSample_ID") - 1L
  )

  # Determine clickable cells
  rowCallback <- NULL
  if (!isFALSE(clickable)) {
    if (any(names(hits_table) %in% clickable)) {
      clickable_targets <- which(
        names(hits_table) %in% clickable
      ) -
        1

      valid_conc_js <- if (!is.null(valid_concentrations)) {
        jsonlite::toJSON(as.numeric(valid_concentrations))
      } else {
        "null"
      }

      rowCallback <- c(
        "function(row, data){",
        "  var targets = ",
        jsonlite::toJSON(clickable_targets),
        ";",
        "  var validConc = ",
        valid_conc_js,
        ";",
        "  var hiddenCols = ",
        hidden_col_json,
        ";",
        "  var visOffset = 0;",
        "  for(var i=0; i<data.length; i++){",
        "    if(hiddenCols.includes(i)){ visOffset++; continue; }",
        "    var vi = i - visOffset;",
        "    if(data[i] === null){",
        "      $('td:eq('+vi+')', row).html('N/A').addClass('text-reset');",
        "    }",
        "    if(targets.includes(i) && data[i] !== null){",
        "      var isValid = validConc === null || validConc.includes(parseFloat(data[i]));",
        "      if(isValid) $('td:eq('+vi+')', row).addClass('clickable-column');",
        "    }",
        "  }",
        "}"
      )
    } else {
      clickable_targets <- NULL
    }
  }

  if (is.null(rowCallback)) {
    rowCallback <- c(
      "function(row, data){",
      "  var hiddenCols = ",
      hidden_col_json,
      ";",
      "  var visOffset = 0;",
      "  for(var i=0; i<data.length; i++){",
      "    if(hiddenCols.includes(i)){ visOffset++; continue; }",
      "    if(data[i] === null){",
      "      $('td:eq('+(i-visOffset)+')', row).html('N/A').addClass('text-reset');",
      "    }",
      "  }",
      "}"
    )
  }

  # Percentage columns formatted to 1 d.p. via columnDefs render (not formatRound)
  # so null cells survive rowCallback as "N/A" without post-draw interference.
  binding_fmt_cols <- setdiff(
    names(hits_table)[
      base_cols %in%
        c(
          "Binding [%]",
          "Tot. Binding [%]",
          "Unmatched [%]",
          "Correct [%]",
          "Int. Prot. [%]",
          "Int. Cmp [%]"
        )
    ],
    bar_chart
  )

  # Generate datatable
  hits_datatable <- DT::datatable(
    data = hits_table,
    rownames = FALSE,
    class = "order-column",
    selection = list(
      mode = ifelse(!isFALSE(clickable), "single", "none"),
      target = 'cell'
    ),
    options = list(
      rowCallback = htmlwidgets::JS(rowCallback),
      headerCallback = htmlwidgets::JS({
        visible_cols <- names(hits_table)[names(hits_table) != "truncSample_ID"]
        tooltip_names <- hits_col_tooltip(visible_cols)
        # Breaks only after the first two words, never inside "Mass 1", a
        # proteoform's "21,816.8 Da" or at the hyphen of a compound name
        paste0(
          "function(thead, data, start, end, display) {",
          "  var names = ",
          jsonlite::toJSON(tooltip_names),
          ";",
          "  $(thead).find('th').each(function(i) {",
          "    if (i < names.length) $(this).attr('title', names[i]);",
          "    var h = $(this).html().replace(/Mass (\\d)/g, 'Mass\\u00a0$1')",
          "      .replace(/(\\d) Da\\b/g, '$1\\u00a0Da').replace(/-/g, '\\u2011');",
          "    var n = 0;",
          "    h = h.replace(/ /g, function(m) { return ++n <= 2 ? m : '\\u00a0'; });",
          "    $(this).html(h);",
          "  });",
          "}"
        )
      }),
      scrollX = TRUE,
      scrollY = TRUE,
      scrollCollapse = TRUE,
      stripe = FALSE,
      initComplete = htmlwidgets::JS(
        "function(settings, json) {",
        "  var api = this.api();",
        "  setTimeout(function() { api.columns.adjust(); }, 50);",
        "}"
      ),
      dom = dom_value,
      paging = ifelse(!is.null(single_conc), TRUE, FALSE),
      columnDefs = list(
        list(className = 'dt-center', targets = "_all"),
        list(
          targets = 0,
          className = 'dt-left',
          createdCell = htmlwidgets::JS(
            "function(td) { td.classList.add('text-start'); }"
          )
        ),
        if (length(bar_chart) > 0 & any(bar_chart %in% names(hits_table))) {
          list(
            targets = bar_chart[bar_chart %in% names(hits_table)],
            render = htmlwidgets::JS(chart_js),
            type = "num",
            className = "bar-chart-col"
          )
        } else {
          list()
        },
        if ("truncSample_ID" %in% names(hits_table)) {
          list(
            visible = FALSE,
            targets = "truncSample_ID"
          )
        } else {
          list()
        },
        if (length(binding_fmt_cols) > 0) {
          list(
            targets = binding_fmt_cols,
            render = htmlwidgets::JS(
              "function(data, type, row, meta) {",
              "  if (type !== 'display') return data;",
              "  if (data === null || data === undefined) return null;",
              "  var n = parseFloat(data);",
              "  return isNaN(n) ? data : n.toFixed(1);",
              "}"
            )
          )
        } else {
          list()
        },
        list(
          targets = -1,
          className = 'dt-last-col'
        )
      )
    )
  )

  if (!is.null(empty_message)) {
    hits_datatable$x$options$language <- list(emptyTable = empty_message)
  }

  adduct_fmt_cols <- setdiff(
    names(hits_table)[
      sample_view_col_kind(names(hits_table)) %in% c("binding", "total")
    ],
    bar_chart
  )
  if (length(adduct_fmt_cols) > 0) {
    hits_datatable <- DT::formatRound(
      hits_datatable,
      columns = which(names(hits_table) %in% adduct_fmt_cols),
      digits = 1
    )
  }

  # An empty colour map (e.g. no compound selected) colours nothing: given to
  # DT::styleEqual() it renders a callback that is not valid JavaScript, and
  # the browser then drops the rest of the update it came with
  if (!length(concentration_colors)) {
    concentration_colors <- NULL
  }
  if (!length(colors)) {
    colors <- NULL
  }

  # Rows in a light tint of the plots' colours, read in black
  if (!is.null(concentration_colors)) {
    concentration_colors <- tint(concentration_colors)
  }
  if (!is.null(colors)) {
    colors <- tint(colors)
  }

  if (!is.null(concentration_colors)) {
    if (!is.null(single_conc)) {
      conc_color <- concentration_colors[which(
        names(concentration_colors) == single_conc
      )]

      hits_datatable <- hits_datatable |>
        DT::formatStyle(
          columns = 2,
          target = 'row',
          backgroundColor = conc_color
        )
    } else {
      hits_datatable <- hits_datatable |>
        DT::formatStyle(
          columns = units[["Concentration"]],
          target = 'row',
          backgroundColor = DT::styleEqual(
            levels = names(concentration_colors),
            values = concentration_colors
          ),
          color = DT::styleEqual(
            levels = names(concentration_colors),
            values = get_contrast_color(concentration_colors)
          )
        )
    }
  } else if (!is.null(colors)) {
    if (color_variable == "Compounds" & anyNA(hits_table$`Cmp Name`)) {
      names(colors)[
        names(colors) %in% c("NA", "N/A", as.character(NA))
      ] <- as.character(NA)
    }

    hits_datatable <- hits_datatable |>
      DT::formatStyle(
        columns = ifelse(
          color_variable == "Compounds",
          "Cmp Name",
          ifelse(truncated, "truncSample_ID", "Sample ID")
        ),
        target = 'row',
        backgroundColor = DT::styleEqual(
          levels = names(colors),
          values = colors
        ),
        color = DT::styleEqual(
          levels = names(colors),
          values = get_contrast_color(colors)
        )
      )
  }

  return(hits_datatable)
}

# Define JS to fetch checkbox inputs from table. Runs at every render of the
# table, so it replaces the handler of the one before. Sent as an event: a box
# the server set back is ticked to the same value again.
#' @export
js_code_gen <- function(dtid, cols, ns = identity) {
  code <- vector("list", length(cols))
  for (i in seq_along(cols)) {
    col <- cols[i]
    code[[i]] <- c(
      sprintf(
        "$('body').off('click.%1$s_%2$d').on('click.%1$s_%2$d', '[id^=checkb_%2$d_]', function() {",
        dtid,
        col
      ),
      "  var id = this.getAttribute('id');",
      sprintf("  var i = parseInt(/checkb_%d_(\\d+)/.exec(id)[1]);", col),
      "  var value = $(this).prop('checked');",
      sprintf("  var info = [{row: i, col: %d, value: value}];", col),
      sprintf(
        "  Shiny.setInputValue('%s', info, {priority: 'event'});",
        ns(sprintf("%s_cell_edit:DT.cellInfo", dtid))
      ),
      "});"
    )
  }
  do.call(c, code)
}

# Transform summarized hits into readable table
#' @export
transform_hits <- function(hits_summary) {
  # Stash Replicate before the positional colnames() assignment
  replicate_col <- if ("Replicate" %in% names(hits_summary)) {
    tmp <- hits_summary[["Replicate"]]
    hits_summary <- hits_summary[,
      names(hits_summary) != "Replicate",
      drop = FALSE
    ]
    tmp
  } else {
    NULL
  }

  # Shared transformations
  summary_table <- hits_summary |>
    dplyr::mutate(
      # Convert binding cols to exact percentage — rounding only happens in DT
      # display. A sample without any protein or complex peak stays NA: not
      # measured.
      dplyr::across(
        c(`% Binding`, `Total % Binding`),
        ~ .x * 100
      ),
      # Round protein mass columns (kept numeric for sorting/export)
      dplyr::across(
        dplyr::any_of(c("Mw Protein [Da]", "Measured Mw Protein [Da]")) &
          where(is.numeric),
        ~ round(.x, 1)
      ),
      # Format remaining [Da] columns only if numeric
      dplyr::across(
        dplyr::ends_with("[Da]") &
          where(is.numeric) &
          !dplyr::any_of(c("Mw Protein [Da]", "Measured Mw Protein [Da]")),
        ~ dplyr::if_else(
          is.na(.x),
          "N/A",
          format(.x, nsmall = 1, trim = TRUE)
        )
      ),
      # Global NA cleanup (convert to character, exclude compound and binding
      # cols). The percentage columns (Int. Prot. [%], Int. Cmp [%],
      # Unmatched [%], Correct [%]) stay numeric as well: a missing value
      # written as the string "N/A" makes DataTables read the whole column as
      # text, so it no longer sorts by value. Their NAs reach the browser as
      # null and are drawn as "N/A" by the table's rowCallback, exactly as the
      # binding columns are.
      dplyr::across(
        !dplyr::any_of(c(
          "Compound",
          "% Binding",
          "Total % Binding",
          "Mw Protein [Da]",
          "Protein Intensity",
          "Intensity",
          "% Unmatched",
          "% Correct"
        )),
        ~ tidyr::replace_na(as.character(.x), "N/A")
      )
    ) |>
    dplyr::relocate(dplyr::any_of("Total % Binding"), .after = "% Binding") |>
    dplyr::relocate(
      dplyr::any_of(c("% Unmatched", "% Correct")),
      .after = "Total % Binding"
    )

  # Define column names
  col_names <- c(
    "Well",
    "Sample ID",
    "Protein",
    "Theor. Prot. [Da]",
    "Meas. Prot. [Da]",
    "Δ Prot. [Da]",
    "Int. Prot. [%]",
    "Peak Signal [Da]",
    "Int. Cmp [%]",
    "Cmp Name",
    "Theor. Cmp [Da]",
    "Δ Cmp [Da]",
    "Bind. Stoich.",
    "Preferred",
    "Binding [%]",
    "Tot. Binding [%]",
    "Unmatched [%]",
    "Correct [%]"
  )

  # Interface dependent logic
  conc_time <- sapply(
    c("Concentration", "Time", "binding"),
    grepl,
    names(summary_table)
  )

  if (sum(conc_time) == 3) {
    conc_col <- names(summary_table)[which(conc_time[,
      "Concentration"
    ])]
    time_col <- names(summary_table)[which(conc_time[,
      "Time"
    ])]

    summary_table <- summary_table |>
      dplyr::select(-c("binding")) |>
      dplyr::relocate(
        c(
          !!rlang::sym(conc_col),
          !!rlang::sym(time_col)
        ),
        .before = `Mw Protein [Da]`
      )

    col_names <- append(
      col_names,
      c(gsub("Concentration", "Conc.", conc_col), time_col),
      after = 3
    )
  }

  colnames(summary_table) <- col_names

  # Reattach Replicate right after "Sample ID" with consistent NA handling
  if (!is.null(replicate_col)) {
    summary_table[["Replicate"]] <- tidyr::replace_na(
      as.character(replicate_col),
      "N/A"
    )
    summary_table <- dplyr::relocate(
      summary_table,
      "Replicate",
      .after = "Sample ID"
    )
  }

  return(summary_table)
}
