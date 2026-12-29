# app/logic/conversion_tables.R

# Declaration tables: reading, editing, checking and saving the proteins,
# compounds and samples

box::use(
  app /
    logic /
    conversion_constants[
      paste_hook_js,
      sample_include_js,
      run_limits,
      shift_multiple_limits,
    ],
  app / logic / conversion_input[read_decon_result, read_uploaded_file],
  app /
    logic /
    conversion_labels[
      kinetic_series_labels,
      replicate_suffix,
      sort_series,
    ],
  app /
    logic /
    hit_search[
      declaration_ambiguities,
      format_ambiguities,
      format_compound_pairs,
    ],
  app / logic / ms_formats[ms_sample_base],
)

box::use(
  rlang[`%||%`],
)

# Empty default tables
#' @export
empty_prot_comp_tbl <- function(type) {
  na_num <- matrix(NA_real_, nrow = 9, ncol = 9) |>
    as.data.frame() |>
    stats::setNames(paste("Mass", 1:9))

  if (type == "Protein") {
    cbind(Protein = as.character(rep(NA, 9)), na_num)
  } else {
    cbind(Compound = as.character(rep(NA, 9)), na_num)
  }
}

# Mass cells of an uploaded table as numbers. A cell may carry its unit
# ("23.5 kDa"), which is applied, not stripped — stripping it accepted a mass
# off by a factor of a thousand. A file read with header = FALSE arrives as
# character, so an empty cell is "" rather than NA; both mean "no mass here",
# the ordinary case for a name declared with fewer masses than its neighbours.
# Returns the values alongside the cells that are no mass at all and the units
# that cannot be applied, so the caller can say which of the two it is.
# `default` is the factor of each cell without a unit of its own.
mass_unit_factors <- c("da" = 1, "kda" = 1000)

parse_mass_cells <- function(x, default = rep(1, length(x))) {
  cells <- trimws(as.character(x))
  cells[is.na(cells) | cells == ""] <- NA_character_

  pattern <- "^([-+]?[0-9]*\\.?[0-9]+(?:[eE][-+]?[0-9]+)?)\\s*([A-Za-z]*)$"
  parsed <- regmatches(cells, regexec(pattern, cells))
  values <- rep(NA_real_, length(cells))
  bad_units <- character(0)
  non_numeric <- character(0)

  for (i in which(!is.na(cells))) {
    m <- parsed[[i]]
    if (length(m) != 3) {
      non_numeric <- c(non_numeric, cells[i])
      next
    }
    factor <- if (nzchar(m[3])) {
      unname(mass_unit_factors[tolower(m[3])])
    } else {
      default[i]
    }
    if (is.na(factor)) {
      bad_units <- c(bad_units, m[3])
      next
    }
    values[i] <- as.numeric(m[2]) * factor
  }

  list(values = values, bad_units = bad_units, non_numeric = non_numeric)
}

# The mass unit each header cell names ("Mass [kDa]", "MW (Da)", "mass kDa"),
# "" for a header without one
header_mass_units <- function(header) {
  header[is.na(header)] <- ""
  found <- regmatches(
    header,
    regexec("(?:^|[^A-Za-z])([A-Za-z]?da)(?:[^A-Za-z]|$)", header, ignore.case = TRUE)
  )
  vapply(found, function(m) if (length(m)) m[2] else "", character(1))
}

unknown_mass_unit <- function(units) {
  paste0(
    "Unknown mass unit: ",
    paste(unique(units), collapse = ", "),
    ". Use Da or kDa, or leave the unit out."
  )
}

# Helper function to process uploaded table
#' @export
process_uploaded_table <- function(df, type) {
  # Check if first column contains values
  if (anyNA(df[, 1])) {
    return("First column (name) must contain values.")
  }

  # Skip header row if its mass cells hold no mass. "23.5 kDa" is one, so the
  # row of a protein whose masses all carry their unit is not mistaken for a
  # header and dropped. Nor is one with a mass that cannot be read, which has
  # to be refused.
  first_cells <- as.character(unlist(df[1, -1], use.names = FALSE))
  first_row <- parse_mass_cells(first_cells)
  # A unit in the header holds for the cells below it that name none
  col_factors <- rep(1, 9)
  if (
    all(is.na(first_row$values)) &&
      !length(first_row$bad_units) &&
      !any(grepl("^[-+]?[.,]?[0-9]", first_row$non_numeric))
  ) {
    message(
      "Table appears to contain header text. Skipping first row conversion."
    )
    df <- df[-1, , drop = FALSE]
    units <- utils::head(header_mass_units(first_cells), 9)
    named <- which(nzchar(units))
    col_factors[named] <- mass_unit_factors[tolower(units[named])]
    if (anyNA(col_factors)) {
      return(unknown_mass_unit(units[is.na(col_factors[seq_along(units)])]))
    }
  }

  # Check if table has at least two columns (name and mass)
  if (is.null(df) || nrow(df) == 0 || ncol(df) < 2) {
    return("Table must contain at least two columns: name and mass.")
  }

  # Define expected column names based on type
  expected_cols <- c(
    ifelse(type == "Protein", "Protein", "Compound"),
    paste("Mass", 1:9)
  )

  # Take first up to 10 columns
  num_cols <- min(ncol(df), 10)
  df <- df[, 1:num_cols, drop = FALSE]

  # Rename columns to expected
  colnames(df) <- expected_cols[1:num_cols]

  # Add missing columns with NAs if less than 10
  if (num_cols < 10) {
    for (i in (num_cols + 1):10) {
      df[[expected_cols[i]]] <- NA
    }
  }

  # Convert the mass columns
  masses <- parse_mass_cells(
    unlist(df[, -1], use.names = FALSE),
    default = rep(col_factors, each = nrow(df))
  )

  if (length(masses$bad_units)) {
    return(unknown_mass_unit(masses$bad_units))
  }
  if (length(masses$non_numeric)) {
    return(paste0(
      "Mass fields require numeric values.",
      if (any(grepl("[0-9],[0-9]", masses$non_numeric))) {
        " Write them with a decimal point and without thousands separators."
      }
    ))
  }

  df[, -1] <- as.data.frame(matrix(masses$values, nrow = nrow(df)))

  return(df)
}

# Function to set the selected tab
#' @export
set_selected_tab <- function(tab_name, session, id = "tabs") {
  bslib::nav_select(
    id = id,
    selected = tab_name,
    session = session
  )
}

# The declaration tables have no height of their own: they fill their container,
# which has a definite height and overflow: hidden. Handsontable measures it
# when it draws, so a table shown or resized since is drawn again. Attached once
# per table instance, which outlives re-renders of the widget.
# The rows scroll in an inner element. The container itself must not
# (hot_table(overflow = "hidden")): Handsontable rounds sizes up to whole
# pixels, so at a fractional height a second scroll bar appeared, and focusing
# a cell redrew the table between press and release of the mouse button, which
# lost the click on a checkbox.
# A table that comes into view or is rendered anew also gets its first cell to
# type into selected (the protein in the Samples table), so that typing or
# pasting works without a click. Not while a cell is selected already, the user
# is in another field (the tolerance redraws the tables) or a dialog is open.
fill_height_js <- "function(el, x) {
    var hot = this.hot;
    var selectFirst = function() {
      if (!el.clientHeight || hot.getSelected() || !hot.countRows() ||
          document.querySelector('.modal.show') ||
          document.activeElement.matches(
            'input:not([type=file]), select, textarea:not(.copyPaste):not(.handsontableInput)'
          )) return;
      for (var col = 0; col < hot.countCols(); col++) {
        var meta = hot.getCellMeta(0, col);
        if (meta.readOnly || meta.type === 'checkbox') continue;
        hot.selectCell(0, col);
        return;
      }
    };
    selectFirst();
    if (hot._fillHeightAttached) return;
    hot._fillHeightAttached = true;
    var shown = false;
    new ResizeObserver(function() {
      var appeared = el.clientHeight && !shown;
      shown = el.clientHeight > 0;
      if (shown) hot.render();
      if (appeared) selectFirst();
    }).observe(el);
    // Handsontable opens a cell's list upwards only at the end of the table,
    // not at the end of the part in view
    var editor = Handsontable.editors.AutocompleteEditor.prototype;
    if (editor._flipsInView) return;
    editor._flipsInView = true;
    var flip = editor.flipDropdownIfNeeded;
    editor.flipDropdownIfNeeded = function() {
      if (flip.call(this)) return true;
      var height = this.getDropdownHeight();
      var view = this.instance.rootElement.getBoundingClientRect();
      var cell = this.TEXTAREA.getBoundingClientRect();
      if (cell.bottom + height <= view.bottom || cell.top - view.top <= height) {
        return false;
      }
      this.flipDropdown(height);
      return true;
    };
  }"

# The data of a declaration table's input. Its row names are left out:
# hot_to_r() derives them from those of the last render, and a second row
# inserted since made their number wrong and ended the session.
#' @export
read_hot <- function(input) {
  input$params$rRowHeaders <- NULL
  rhandsontable::hot_to_r(input)
}

# Whether a mass cell of the proteins or compounds table holds text that is no
# number (a decimal comma, a typo). read_hot() hands it on as empty, and the
# table would be saved without that mass.
#' @export
has_text_mass <- function(input) {
  cells <- trimws(unlist(lapply(input$data, function(row) row[-1])))
  cells <- cells[!is.na(cells) & !cells %in% c("", "NA")]
  anyNA(suppressWarnings(as.numeric(cells)))
}

# Render function for protein/compound declaration tables
#' @export
prot_comp_handsontable <- function(
  tab,
  tolerance = NULL,
  disabled = FALSE,
  proteins = NULL,
  compounds = NULL
) {
  if (is.null(tab) || nrow(tab) == 0) {
    return(NULL)
  }
  js_tolerance_value <- if (is.null(tolerance) || is.na(tolerance)) {
    "null"
  } else {
    tolerance
  }

  # Original renderer (no edit detection needed)
  renderer_js <- sprintf(
    "function(instance, td, row, col, prop, value, cellProperties) {
      Handsontable.renderers.TextRenderer.apply(this, arguments);

      var GLOBAL_TOLERANCE = %s; 
      // A peak matches a mass within the tolerance, so two masses can claim
      // the same peak once they are no more than twice the tolerance apart -
      // the window the declaration check uses (small margin for rounding)
      var PROXIMITY = GLOBAL_TOLERANCE === null ? null : 2 * GLOBAL_TOLERANCE + 1e-9;
      
      var getNormalizedValue = function(val) {
        if (val == null || val === '') {
          return { val: '', is_numeric: false };
        }
        var floatVal = parseFloat(val);
        if (isNaN(floatVal)) {
          return { val: String(val).trim(), is_numeric: false }; 
        } else {
          return { val: floatVal, is_numeric: true }; 
        }
      };

      var cellData = getNormalizedValue(value);
      
      if (cellData.val === '') return;

      var isNameDuplicated = false;
      if (col === 0) {
        var colData = instance.getDataAtCol(0); 
        var valueCounts = {};
        for (var i = 0; i < colData.length; i++) {
          var cVal = colData[i];
          var tVal = cVal == null ? '' : String(cVal).trim();
          if (tVal !== '') valueCounts[tVal] = (valueCounts[tVal] || 0) + 1;
        }
        if (valueCounts[cellData.val] > 1) isNameDuplicated = true;
      }
      
      var isSameRowProximate = false;
      var isDiffRowProximate = false;
      
      if (col >= 1 && cellData.is_numeric && GLOBAL_TOLERANCE !== null) {
        var totalRows = instance.countRows();
        var totalCols = instance.countCols();
        var current_val = cellData.val;
        
        for (var r = 0; r < totalRows; r++) {
          if (isSameRowProximate && isDiffRowProximate) break;
          for (var c = 1; c < totalCols; c++) {
            if (r === row && c === col) continue; 
            var other_value = instance.getDataAtCell(r, c);
            var other_data = getNormalizedValue(other_value);
            if (other_data.is_numeric) {
              var diff = Math.abs(current_val - other_data.val);
              if (diff <= PROXIMITY) {
                if (r === row) isSameRowProximate = true;
                else isDiffRowProximate = true;
              }
            }
          }
        }
      }
      
      // The classes of the legend below the table; Handsontable clears them
      // before every rendering
      if (isSameRowProximate) {
        td.classList.add('duplicated-mass');
      } else if (isDiffRowProximate) {
        td.classList.add('duplicated-mass-between');
      } else if (isNameDuplicated) {
        td.classList.add('duplicated-names');
      }
    }",
    js_tolerance_value
  )

  # Build the table
  table <- rhandsontable::rhandsontable(
    tab,
    rowHeaders = NULL,
    stretchH = "all"
  ) |>
    rhandsontable::hot_cols(fixedColumnsLeft = 1, renderer = renderer_js) |>
    rhandsontable::hot_cols(
      cols = 2:ncol(tab),
      format = "0.##########",
    ) |>
    rhandsontable::hot_validate_numeric(
      cols = 2:ncol(tab),
      min = 1,
      allowInvalid = TRUE
    ) |>
    rhandsontable::hot_table(
      # A saved table must stay in step with the saved declaration, so its
      # rows are not only read-only but also fixed in number
      contextMenu = !disabled,
      allowInsertRow = !disabled,
      allowRemoveRow = !disabled,
      allowInsertColumn = FALSE,
      allowRemoveColumn = FALSE,
      highlightCol = TRUE,
      highlightRow = TRUE,
      stretchH = "all",
      overflow = "hidden"
    ) |>
    htmlwidgets::onRender(paste_hook_js) |>
    htmlwidgets::onRender(fill_height_js)

  if (disabled) {
    table <- rhandsontable::hot_cols(table, readOnly = TRUE)
  } else {
    # Only row insertion is offered; the default menu also removes rows and
    # columns
    table <- htmlwidgets::onRender(
      table,
      "function(el, x) {
        this.hot.updateSettings({
          contextMenu: { items: { row_above: {}, row_below: {} } }
        });
      }"
    )
  }

  return(table)
}

#' @export
sample_handsontable <- function(
  tab,
  proteins = NULL,
  compounds = NULL,
  disabled = FALSE
) {
  cmp_cols <- grep("Compound", colnames(tab))

  # Identify Concentration/Time columns (grepl to handle unit-suffixed names)
  conc_time_idx <- grep("^Concentration|^Time", colnames(tab))

  # Identify Replicate column (read-only, excluded from validation)
  replicate_idx <- grep("^Replicate$", colnames(tab))
  has_replicate <- length(replicate_idx) > 0

  # Include checkboxes: a cleared one leaves the sample out of the conversion
  include_idx <- match("Include", colnames(tab))
  has_include <- !is.na(include_idx)

  # All columns that must be skipped by the JS renderer (no validation/duplicate check)
  skip_cols <- c(
    conc_time_idx,
    if (has_replicate) replicate_idx else integer(0)
  )

  # 0-indexed JS positions of the protein, first compound and Include columns
  protein_col_js <- match("Protein", colnames(tab)) - 1L
  compound_col_js <- min(cmp_cols) - 1L
  include_col_js <- if (has_include) include_idx - 1L else -1L

  # Allowed protein and compound values
  if (!is.null(proteins) && !is.null(compounds)) {
    allowed_per_col <- list(
      NULL,
      proteins,
      compounds
    )

    # Custom renderer
    renderer_js <- sprintf(
      "function(instance, td, row, col, prop, value, cellProperties) {
    Handsontable.renderers.TextRenderer.apply(this, arguments);

    // Samples left out of the conversion are not checked
    var includeCol = %d;
    if (includeCol >= 0 && instance.getDataAtCell(row, includeCol) === false) {
      return;
    }

    // Skipped columns: Concentration, Time, and Replicate
    var concTimeCols = %s;
    if (concTimeCols.indexOf(col) !== -1) { return; }

    var allowedPerCol = instance.params ? instance.params.allowed_per_col : null;
    var normalizedValue = value == null ? '' : String(value).trim();

    var allowedRaw;
    if (col === %d) {
      allowedRaw = allowedPerCol ? allowedPerCol[1] : null;
    } else if (col >= %d) {
      allowedRaw = allowedPerCol ? allowedPerCol[2] : null;
    } else {
      return;
    }

    // --- 1. Prepare allowed list ---
    var allowedList = [];
    if (Array.isArray(allowedRaw)) {
      allowedList = allowedRaw;
    } else if (typeof allowedRaw === 'string' && allowedRaw.length > 0) {
      allowedList = [allowedRaw];
    } else if (allowedRaw && Array.isArray(allowedRaw) === false) {
      allowedList = [allowedRaw];
    }

    // --- 2. Check Validity (Red Highlight Logic) ---
    var isValid = true;
    if (allowedList.length > 0) {
      isValid = allowedList.includes(normalizedValue) || normalizedValue === '';
    }

    // --- 3. Check Duplication (Orange Highlight Logic) ---
    // Scan from the protein column on (Include, Sample and Replicate lie
    // before it) and leave out the skipped columns
    var isDuplicated = false;
    if (normalizedValue !== '') {
      var rowData = instance.getDataAtRow(row);
      var valueCounts = {};
      for (var i = %d; i < rowData.length; i++) {
          if (concTimeCols.indexOf(i) !== -1) { continue; }
          var cellValue = rowData[i];
          var trimmedValue = cellValue == null ? '' : String(cellValue).trim();
          if (trimmedValue !== '') {
              valueCounts[trimmedValue] = (valueCounts[trimmedValue] || 0) + 1;
          }
      }
      if (valueCounts[normalizedValue] > 1) {
          isDuplicated = true;
      }
    }

    // --- 4. Mark by Priority, with the classes of the table's legend ---
    if (!isValid) {
      td.classList.add('numeric-mass');
    } else if (isDuplicated) {
      td.classList.add('duplicated-names');
    }
  }",
      include_col_js,
      paste0("[", paste(skip_cols - 1L, collapse = ","), "]"),
      protein_col_js,
      compound_col_js,
      protein_col_js
    )
  } else {
    allowed_per_col <- list(NULL)
    renderer_js <- ""
  }

  # Pre-convert concentration/time columns to character to prevent handsontable
  # numeric type from rounding values in the data source via numeral.js
  display_tab <- tab
  if (length(conc_time_idx) == 2) {
    for (idx in conc_time_idx) {
      display_tab[[idx]] <- as.character(display_tab[[idx]])
    }
  }

  handsontable <- rhandsontable::rhandsontable(
    display_tab,
    rowHeaders = NULL,
    allowed_per_col = allowed_per_col,
    stretchH = "all"
  ) |>
    rhandsontable::hot_cols(
      # Everything up to the protein stays in view
      fixedColumnsLeft = protein_col_js + 1L,
      type = "text",
      readOnly = ifelse(disabled, TRUE, FALSE)
    ) |>
    rhandsontable::hot_col(
      col = "Protein",
      type = "autocomplete",
      source = as.list(proteins),
      strict = FALSE
    ) |>
    rhandsontable::hot_col(
      col = (match("Sample", colnames(tab)) + 1L):max(cmp_cols),
      renderer = renderer_js
    ) |>
    rhandsontable::hot_col("Sample", readOnly = TRUE) |>
    rhandsontable::hot_col(
      col = min(cmp_cols):max(cmp_cols),
      type = "autocomplete",
      source = as.list(compounds),
      strict = FALSE
    ) |>
    rhandsontable::hot_table(
      contextMenu = FALSE,
      stretchH = "all",
      overflow = "hidden"
    ) |>
    htmlwidgets::onRender(fill_height_js)

  if (has_replicate) {
    handsontable <- rhandsontable::hot_col(
      handsontable,
      "Replicate",
      readOnly = TRUE
    )
  }

  if (length(conc_time_idx) == 2) {
    handsontable <- rhandsontable::hot_validate_numeric(
      handsontable,
      cols = conc_time_idx,
      min = 0
    )
  }

  # Include as checkboxes (hot_cols above made every column text), with a
  # select-all box in the header and the left-out rows greyed
  if (has_include) {
    handsontable <- handsontable |>
      rhandsontable::hot_col(
        "Include",
        type = "checkbox",
        halign = "htCenter",
        width = 40
      ) |>
      htmlwidgets::onRender(sample_include_js)
  }

  return(handsontable)
}

# Samples of the Samples table that enter the conversion: all but those whose
# Include box is cleared. Only an explicit FALSE leaves a sample out, so a
# table without the column (as built outside the declaration interface) keeps
# every sample.
#' @export
sample_inclusion <- function(sample_table) {
  if (!"Include" %in% names(sample_table)) {
    return(rep(TRUE, nrow(sample_table)))
  }
  !(as.logical(sample_table$Include) %in% FALSE)
}

# The included rows of a Samples table, without the Include column: the table
# the checks and the conversion work on
#' @export
included_sample_rows <- function(sample_table) {
  out <- sample_table[
    sample_inclusion(sample_table),
    names(sample_table) != "Include",
    drop = FALSE
  ]
  rownames(out) <- NULL
  out
}

# Carry the Include state of an old Samples table over to a rebuilt one,
# matched by sample name. Samples new to the table are included.
#' @export
restore_inclusion <- function(new_table, old_table) {
  if (
    is.null(old_table) ||
      !"Include" %in% names(old_table) ||
      !"Include" %in% names(new_table)
  ) {
    return(new_table)
  }
  old <- sample_inclusion(old_table)[match(new_table$Sample, old_table$Sample)]
  new_table$Include <- is.na(old) | old
  new_table
}

# The tables a confirmed Samples table yields: `shown` keeps every sample, the
# left-out ones unticked so they can be included again, and `converted` holds
# the included samples only and is what the conversion works on. `excluded`
# names the samples left out. Needs at least one included sample.
#' @export
confirm_sample_table <- function(sample_table, units = NULL) {
  included <- sample_inclusion(sample_table)
  list(
    shown = clean_sample_table(sample_table, units = units),
    converted = clean_sample_table(
      included_sample_rows(sample_table),
      units = units
    ),
    excluded = as.character(sample_table$Sample[!included])
  )
}

# The deconvolution result of the samples a conversion screens: read from its
# database, which leaves the other samples unread, or cut from a result held
# in memory. With `samples` NULL every sample is kept.
#' @export
conversion_input_result <- function(result, samples = NULL) {
  if (!is.null(result$.db_path)) {
    return(read_decon_result(result$.db_path, samples = samples))
  }
  if (!is.null(samples) && !is.null(result$deconvolution)) {
    result$deconvolution <- result$deconvolution[
      names(result$deconvolution) %in% samples
    ]
  }
  result
}

# Columns of a Samples table in display order: Include, Sample and Replicate
# lead, the others keep their order
#' @export
order_sample_cols <- function(sample_table) {
  lead <- intersect(c("Include", "Sample", "Replicate"), names(sample_table))
  sample_table[, c(lead, setdiff(names(sample_table), lead)), drop = FALSE]
}

# Function to fill missing columns in sample table
#' @export
fill_sample_table <- function(sample_table, kinact_ki) {
  # Stash Include and Replicate (not part of the 7-col standard) to avoid
  # count mismatch
  lead <- intersect(c("Include", "Replicate"), names(sample_table))
  lead_cols <- sample_table[, lead, drop = FALSE]
  sample_table <- sample_table[, !names(sample_table) %in% lead, drop = FALSE]

  # Empty where the table has no such column yet
  conc_time <- lapply(
    c(Concentration = "^Concentration", Time = "^Time"),
    function(pattern) {
      col <- grep(pattern, names(sample_table))
      if (length(col)) {
        sample_table[[col[1]]]
      } else {
        rep(NA_real_, nrow(sample_table))
      }
    }
  )
  sample_table <- sample_table[,
    !grepl("^Concentration|^Time", names(sample_table)),
    drop = FALSE
  ]

  col_diff <- abs(ncol(sample_table) - 7)

  if (col_diff != 0) {
    sample_table <- cbind(
      sample_table,
      (data.frame(rep(list(rep("", nrow(sample_table))), col_diff)))
    )
    names(sample_table) <- c("Sample", "Protein", paste("Compound", 1:5))
  }

  # Re-attach Concentration/Time outside the col_diff block so they are
  # preserved regardless of whether padding was needed.
  if (kinact_ki) {
    sample_table[names(conc_time)] <- conc_time
  }

  # Reattach Include before and Replicate right after Sample
  if (length(lead)) {
    sample_table <- order_sample_cols(cbind(sample_table, lead_cols))
  }

  return(sample_table)
}

# Construct cleaned-up sample table with only consecutive non-NA entries
#' @export
clean_sample_table <- function(sample_table, units = NULL) {
  # Use grepl so unit-suffixed names like "Concentration [M]" / "Time [s]"
  # are detected correctly alongside plain "Concentration" / "Time"
  conc_col <- grep("^Concentration", names(sample_table), value = TRUE)
  time_col <- grep("^Time", names(sample_table), value = TRUE)
  has_conc_time <- length(conc_col) == 1 && length(time_col) == 1

  no_cmp_cols <- grepl(
    "^Include$|^Sample$|^Protein$|^Replicate$",
    names(sample_table)
  ) |
    (has_conc_time & names(sample_table) %in% c(conc_col, time_col))

  extra_cmp_section <- sample_table[,
    which(!no_cmp_cols),
    drop = FALSE
  ]

  df <- extra_cmp_section[,
    colSums(as.matrix(is.na(extra_cmp_section) | extra_cmp_section == "")) !=
      nrow(extra_cmp_section),
    drop = FALSE
  ]

  # Rebuild data frame with consecutive values
  if (isTRUE(ncol(extra_cmp_section) > 0)) {
    df <- data.frame()
    for (i in seq_len(nrow(extra_cmp_section))) {
      # Extract vector from input table
      row_noNA <- unlist(extra_cmp_section[i, ])[
        !is.na(unlist(extra_cmp_section[i, ])) &
          unlist(extra_cmp_section[i, ]) != ""
      ]

      if (!length(row_noNA)) {
        row_noNA <- ""
      }

      # Adjust column differences
      if (i != 1) {
        col_diff <- ncol(df) - length(row_noNA)
        if (col_diff > 0) {
          row_noNA <- c(row_noNA, rep("", col_diff))
        } else if (col_diff < 0) {
          df <- cbind(df, rep(list(""), abs(col_diff)))
        }
      }

      df <- rbind(df, row_noNA)
    }

    # Correct mass columns to be character
    df <- as.data.frame(apply(df, c(1, 2), as.character))
  }

  # Reattach Include, Sample, Replicate (if present), and Protein; then
  # compound columns
  header_cols <- intersect(
    c("Include", "Sample", "Replicate", "Protein"),
    names(sample_table)
  )
  df <- cbind(sample_table[, header_cols, drop = FALSE], df)
  if (has_conc_time) {
    df <- cbind(df, sample_table[, c(conc_col, time_col), drop = FALSE])
  }

  # Number of compound columns: total minus header cols and optional Conc/Time
  n_header <- length(header_cols)
  n_cmp <- ncol(df) - n_header - ifelse(has_conc_time, 2L, 0L)

  # Rename columns — preserve or apply units to Conc/Time names
  names(df) <- c(
    header_cols,
    if (n_cmp > 0) paste("Compound", seq_len(n_cmp)) else character(0),
    if (has_conc_time) {
      c(
        paste0(
          "Concentration",
          if (!is.null(units)) paste0(" [", units$conc, "]")
        ),
        paste0("Time", if (!is.null(units)) paste0(" [", units$time, "]"))
      )
    }
  )

  return(df)
}

# Construct cleaned-up prot/cmp table with only consecutive non-NA entries
#' @export
clean_prot_comp_table <- function(tab, table, full = FALSE) {
  # Keep only rows without NAs
  table <- table[rowSums(is.na(table) | table == "") != ncol(table), ]

  # If empty return empty table
  if (!nrow(table) | all(is.na(table) | table == "")) {
    return(table)
  }

  # Rebuild data frame with consecutive values
  df <- data.frame()
  for (i in seq_len(nrow(table))) {
    # Extract vector from input table
    row_noNA <- unlist(table[i, ])[!is.na(unlist(table[i, ]))]

    # Case name column is NA
    if (!tab %in% names(row_noNA)) {
      row_noNA <- c(as.character(NA), row_noNA)
      names(row_noNA)[1] <- tab
    }

    # Adjust column differences
    col_diff <- ncol(df) - length(row_noNA)
    if (i != 1 && col_diff > 0) {
      row_noNA <- c(row_noNA, rep(as.numeric(NA), col_diff))
    } else if (i != 1 && col_diff < 0) {
      df <- cbind(df, rep(list(NA), abs(col_diff)))
    }

    df <- rbind(df, row_noNA)
  }

  # Correct mass columns to be numeric and name column character
  df[, -1] <- as.data.frame(apply(
    df[, -1, drop = FALSE],
    c(1, 2),
    as.numeric
  ))
  df[, 1] <- as.character(df[, 1])

  if (nrow(df) > 0 && ncol(df) > 1) {
    if (full) {
      # Get missing columns and rows to achieve target dimension (9, 10)
      missing_cols <- 10 - ncol(df)
      missing_rows <- ifelse(nrow(df) > 9, 0, 9 - nrow(df))

      if (missing_cols != 0 & missing_rows != 0) {
        # Fill up cols with NAs
        df <- cbind(df, rep(list(as.numeric(NA)), missing_cols))

        # Fill up rows with NAs
        df_add_miss_rows <- data.frame(c(
          list(rep(as.character(NA), missing_rows)),
          rep(list(rep(as.numeric(NA), missing_rows)), 9)
        ))

        suppressWarnings({
          df[, -1] <- as.data.frame(apply(
            df[, -1, drop = FALSE],
            c(1, 2),
            as.numeric
          ))
        })

        # Equalize names before merge
        names(df_add_miss_rows) <- names(df)

        # Merge on rows
        df <- rbind(df, df_add_miss_rows)
      } else if (missing_cols != 0 & missing_rows == 0) {
        # Fill up cols with NAs
        df <- cbind(df, rep(list(as.numeric(NA)), missing_cols))
      } else if (missing_cols == 0 & missing_rows != 0) {
        # Fill up rows with NAs
        df_add_miss_rows <- data.frame(c(
          list(rep(as.character(NA), missing_rows)),
          rep(list(rep(as.numeric(NA), missing_rows)), 9)
        ))

        # Equalize names before merge
        names(df_add_miss_rows) <- names(df)

        # Merge on rows
        df <- rbind(df, df_add_miss_rows)
      }
    }
  }

  # Rename columns
  if (ncol(df) == 1 & class(df[1, ]) == "character") {
    names(df) <- tab
  } else {
    names(df) <- c(tab, paste("Mass", 1:(ncol(df) - 1)))
  }

  return(df)
}

# Slice declaration tables column-wise
#' @export
slice_rows <- function(tab) {
  row_contain <- which(rowSums(is.na(tab) | tab == "") != ncol(tab))
  return(tab[row_contain, ])
}

# Slice sample declaration table row-wise
#' @export
slice_cols <- function(sample_table) {
  non_empty <- which(
    colSums(is.na(sample_table) | sample_table == "") != nrow(sample_table)
  )
  return(sample_table[, non_empty])
}

# Validate sample table
#
# With the protein and compound tables, the peak tolerance and the maximum
# stoichiometry it also checks every protein and compound combination for mass
# assignments a peak cannot tell apart (see mass_ambiguities()). Two compounds
# of one sample that are indistinguishable fail the check - the analysis could
# not attribute their binding. The other ambiguities are resolved by a fixed
# rule during the run, so they pass with the reason attached as a
# "warning" attribute.
#' @export
check_sample_table <- function(
  sample_table,
  proteins,
  compounds,
  protein_table = NULL,
  compound_table = NULL,
  tolerance = NULL,
  max_multiples = NULL,
  kinact_ki = FALSE,
  units_missing = character(0)
) {
  # Samples left out of the conversion are not checked: every rule below
  # applies to the samples that are converted
  if ("Include" %in% names(sample_table)) {
    if (!any(sample_inclusion(sample_table))) {
      return(structure(
        "No sample included",
        note = "Tick the samples to convert in the first column of the table."
      ))
    }
    sample_table <- included_sample_rows(sample_table)
  }

  conc_col <- grep("^Concentration", names(sample_table), value = TRUE)
  time_col <- grep("^Time", names(sample_table), value = TRUE)
  has_conc_time <- length(conc_col) == 1 && length(time_col) == 1

  if (has_conc_time) {
    conc_time_tbl <- sample_table[, c(conc_col, time_col), drop = FALSE]
    sample_table <- sample_table[,
      !names(sample_table) %in% c(conc_col, time_col),
      drop = FALSE
    ]
  }

  # The replicate series of each sample (see compute_replicate_labels()),
  # empty where nothing names it
  replicate_col <- if ("Replicate" %in% names(sample_table)) {
    sample_table$Replicate
  }
  series <- kinetic_series_labels(sample_table$Sample, replicate_col)

  # Strip Replicate so positional checks below remain Sample | Protein | Compounds
  sample_table <- sample_table[,
    names(sample_table) != "Replicate",
    drop = FALSE
  ]

  # Hard cap: one 384-well plate per run
  if (nrow(sample_table) > run_limits$max_samples) {
    return(structure(
      paste0(
        "At most ",
        run_limits$max_samples,
        " samples per run (",
        nrow(sample_table),
        " present)"
      ),
      note = paste(
        "Split the samples over several deconvolution databases and convert",
        "them one by one."
      )
    ))
  }

  # Check if protein and compound names present
  if (is.null(proteins) || is.null(compounds)) {
    return("Declare Proteins and Compounds")
  }

  # Check if protein names valid
  proteins_input <- sample_table[, 2][
    !is.na(sample_table[, 2]) & sample_table[, 2] != ""
  ]
  if (length(proteins_input) & any(!proteins_input %in% proteins)) {
    return("Protein name not declared")
  }

  # Check if compound names valid
  compounds_input <- sample_table[, -(1:2)][
    !is.na(sample_table[, -(1:2)]) & sample_table[, -(1:2)] != ""
  ]
  if (length(compounds_input) & any(!compounds_input %in% compounds)) {
    return("Compound name not declared")
  }

  # If all proteins empty
  if (any(sample_table[, 2] == "" | is.na(sample_table[, 2]))) {
    return("Assign proteins")
  }

  # If all compounds empty
  if (
    any(
      rowSums(
        sample_table[, -(1:2), drop = FALSE] != "" &
          !is.na(sample_table[, -(1:2), drop = FALSE])
      ) <
        1
    )
  ) {
    return("Assign compounds")
  }

  # Check for duplicated compounds
  if (
    any(t(apply(
      sample_table[, -(1:2), drop = FALSE],
      1,
      duplicated,
      incomparables = ""
    )))
  ) {
    return("Duplicated compounds")
  }

  # kinact/KI needs both columns, whatever the table looks like
  if (isTRUE(kinact_ki) && !has_conc_time) {
    return("Fill Concentrations and Time")
  }

  if (has_conc_time) {
    # Text that is no number counts as missing
    conc_vals <- suppressWarnings(as.numeric(conc_time_tbl[[conc_col]]))
    time_vals <- suppressWarnings(as.numeric(conc_time_tbl[[time_col]]))

    # Check for missing values
    if (any(is.na(conc_vals))) {
      return("Fill Concentrations")
    }
    if (any(is.na(time_vals))) {
      return("Fill Time")
    }
    # A config is not held to the limits of the table cells
    if (any(!is.finite(c(conc_vals, time_vals)) | c(conc_vals, time_vals) < 0)) {
      return("Concentrations and times must be 0 or above")
    }

    # At least 3 and at most 10 distinct non-zero concentrations required
    # (zero is allowed but does not count toward these limits)
    n_conc <- length(unique(conc_vals[!is.na(conc_vals) & conc_vals != 0]))
    if (n_conc < 3) {
      return(paste0(
        "At least 3 different non-zero concentrations required (",
        n_conc,
        " present)"
      ))
    }
    if (n_conc > 10) {
      return(paste0(
        "At most 10 different non-zero concentrations allowed (",
        n_conc,
        " present)"
      ))
    }

    # kinact/KI describes one compound reacting with one protein, and the
    # concentration column holds a single value per sample: a sample listing
    # several compounds has no concentration for each, and a second compound
    # competing for the site changes k_obs
    declared <- sample_compounds(sample_table)
    several <- lengths(declared) > 1
    if (any(several)) {
      return(structure(
        paste0(
          "One compound per sample for kinact/KI (",
          sum(several),
          if (sum(several) == 1) " sample lists" else " samples list",
          " several)"
        ),
        details = format_listed(sprintf(
          "%s: %s",
          ms_sample_base(sample_table[several, 1]),
          vapply(declared[several], paste, character(1), collapse = ", ")
        )),
        note = paste(
          "k_obs and kinact/KI are fitted per protein-compound complex.",
          "Screen compound mixtures with kinact/KI switched off."
        )
      ))
    }

    # k_obs and kinact/KI are fitted per complex, over its own samples, so the
    # design rules hold for every complex: at least 3 non-zero concentrations,
    # each with at least 3 distinct non-zero time points (concentration 0 is
    # the untreated control and is exempt)
    complex <- paste(
      sample_table[, 2],
      vapply(declared, function(x) x[1], character(1)),
      sep = " + "
    )
    prefix <- if (length(unique(complex)) > 1) {
      function(k) paste0(k, ": ")
    } else {
      function(k) ""
    }
    for (k in unique(complex)) {
      in_k <- complex == k
      k_conc <- conc_vals[in_k]
      k_time <- time_vals[in_k]
      unique_concs <- unique(k_conc[k_conc != 0])
      if (length(unique_concs) < 3) {
        return(paste0(
          prefix(k),
          "At least 3 different non-zero concentrations required (",
          length(unique_concs),
          " present)"
        ))
      }
      for (uc in unique_concs) {
        times_for_conc <- k_time[k_conc == uc]
        n_time <- length(unique(times_for_conc[times_for_conc != 0]))
        if (n_time < 3) {
          return(paste0(
            prefix(k),
            "At least 3 different non-zero time points required per concentration (concentration ",
            uc,
            " has only ",
            n_time,
            ")"
          ))
        }
      }
    }

    # Hard cap on replicate series: each one is fitted on its own and drawn
    # in its own marker fill, and the plots have four of them
    n_series <- sort_series(series[!is.na(series)])
    if (length(n_series) > run_limits$max_series) {
      return(structure(
        paste0(
          "At most ",
          run_limits$max_series,
          " replicate series (",
          length(n_series),
          " present)"
        ),
        details = format_listed(vapply(
          n_series,
          function(s) sprintf("%s: %d samples", s, sum(series %in% s)),
          character(1)
        )),
        note = paste(
          "A replicate series is one complete repeat of the experiment (all R1",
          "samples, all R2 samples, ...). It comes from the Replicate column",
          "of the config or the _R<n> ending of the file names."
        )
      ))
    }
  }

  # Hard cap on replicates per condition. With kinact/KI a condition is the
  # declared protein, compounds, concentration and time (the untreated
  # controls at concentration 0 are exempt, like in the design rules);
  # without, it is the samples named alike up to _R<n>.
  condition <- if (has_conc_time) {
    key <- paste0(
      sample_table[, 2],
      " + ",
      vapply(
        sample_compounds(sample_table),
        function(x) paste(sort(x), collapse = ", "),
        character(1)
      ),
      ", concentration ",
      conc_time_tbl[[1]],
      ", time ",
      conc_time_tbl[[2]]
    )
    key[conc_time_tbl[[1]] == 0] <- NA
    key
  } else {
    stem <- ms_sample_base(sample_table[, 1])
    ifelse(grepl("_[Rr][0-9]+$", stem), sub("_[Rr][0-9]+$", "", stem), NA)
  }
  counts <- table(condition[!is.na(condition)])
  crowded <- counts[counts > run_limits$max_replicates]
  if (length(crowded)) {
    return(structure(
      paste0(
        "At most ",
        run_limits$max_replicates,
        " replicates per condition (",
        length(crowded),
        if (length(crowded) == 1) " condition has" else " conditions have",
        " up to ",
        max(crowded),
        ")"
      ),
      details = format_listed(sprintf(
        "%s: %d samples",
        names(crowded),
        as.integer(crowded)
      )),
      note = if (has_conc_time) {
        paste(
          "Replicates are samples with the same protein, compounds,",
          "concentration and time. Check for a mistyped concentration or time."
        )
      } else {
        "Replicates are samples named alike up to their _R<n> ending."
      }
    ))
  }

  # Bare numbers: without the picked units nothing says what they mean
  if (length(units_missing)) {
    return(paste("Select the", paste(units_missing, collapse = " and "), "unit"))
  }

  # Warnings of a passed check, shown together in the orange hint
  warnings <- list()

  if (
    !is.null(protein_table) &&
      !is.null(compound_table) &&
      !is.null(tolerance) &&
      !is.null(max_multiples)
  ) {
    amb <- declaration_ambiguities(
      sample_table,
      protein_table,
      compound_table,
      tolerance,
      max_multiples
    )

    # The hint above the table holds one short line; the pairs and what the
    # screening does with them go to its tooltip (attributes "details", "note")
    window <- paste0("within 2 \u00d7 peak tolerance (", 2 * tolerance, " Da)")

    blocking <- amb[amb$kind == "compounds", , drop = FALSE]
    if (nrow(blocking)) {
      return(structure(
        paste0(
          "Compounds of one sample are not distinguishable ",
          window,
          ": ",
          format_compound_pairs(blocking)
        ),
        details = format_ambiguities(blocking),
        note = "Assign them to separate samples or revise the mass shifts."
      ))
    }

    if (nrow(amb)) {
      pairs <- length(format_ambiguities(amb, max_listed = Inf))
      warnings$ambiguities <- list(
        warning = paste0(
          "Ambiguous masses ",
          window,
          ": ",
          pairs,
          if (pairs == 1) " pair" else " pairs"
        ),
        details = format_ambiguities(amb),
        note = paste(
          "Unbound readings are kept. A complex shared by proteoforms counts",
          "once in the binding; the per-proteoform binding of those samples is",
          "not resolvable."
        )
      )
    }
  }

  replicates <- replicate_mismatches(
    sample_table,
    if (has_conc_time) conc_time_tbl
  )
  if (length(replicates)) {
    warnings$replicates <- list(
      warning = paste0(
        "Replicates declared differently: ",
        length(replicates),
        if (length(replicates) == 1) " group" else " groups"
      ),
      details = format_listed(replicates),
      note = paste(
        "Samples named alike up to _R<n> are read as replicates of one",
        "condition. Each is analysed as declared, so a mismatch moves it to",
        "another complex, concentration or time point."
      )
    )
  }

  conflicts <- replicate_conflicts(sample_table[, 1], replicate_col)
  if (length(conflicts)) {
    warnings$conflicts <- list(
      warning = paste0(
        "Replicate differs from the file name: ",
        length(conflicts),
        if (length(conflicts) == 1) " sample" else " samples"
      ),
      details = format_listed(conflicts),
      note = paste(
        "The Replicate value from the config is used. Check whether the",
        "config or the file name is wrong."
      )
    )
  }

  if (!length(warnings)) {
    return(TRUE)
  }

  structure(
    TRUE,
    warning = paste(
      vapply(warnings, `[[`, character(1), "warning"),
      collapse = " \u00b7 "
    ),
    details = unlist(lapply(warnings, `[[`, "details"), use.names = FALSE),
    note = paste(vapply(warnings, `[[`, character(1), "note"), collapse = " ")
  )
}

# Tooltip lines of a declaration hint, at most `max_listed` of them
format_listed <- function(lines, max_listed = 12) {
  more <- length(lines) - max_listed
  c(
    utils::head(lines, max_listed),
    if (more > 0) sprintf("and %d more", more)
  )
}

# Compounds declared per row of a sample table (Sample | Protein | Compound ...)
#' @export
sample_compounds <- function(sample_table) {
  cmp <- sample_table[, -(1:2), drop = FALSE]
  lapply(seq_len(nrow(cmp)), function(i) {
    x <- trimws(as.character(unlist(cmp[i, ])))
    unique(x[!is.na(x) & nzchar(x)])
  })
}

# Samples whose Replicate value (from a config) names another series number
# than the _R<n> ending of their file name, e.g. "R2" or "Rep2" for
# "..._R1.raw". A value without a number is a naming of its own, not a
# contradiction. One line per sample.
replicate_conflicts <- function(sample_names, replicate) {
  if (is.null(replicate)) {
    return(character(0))
  }
  suffix <- replicate_suffix(sample_names)
  value <- trimws(as.character(replicate))
  value_n <- suppressWarnings(
    as.integer(sub("^.*?([0-9]+)$", "\\1", value))
  )
  value_n[!grepl("[0-9]$", value)] <- NA
  suffix_n <- as.integer(sub("^R", "", suffix))
  clash <- !is.na(suffix_n) & !is.na(value_n) & value_n != suffix_n
  stem <- ms_sample_base(sample_names)
  sprintf("%s: Replicate %s", stem[clash], value[clash])
}

# Replicate groups whose samples are declared differently. A group is the
# samples whose names differ only in their _R<n> suffix (the Replicate label
# KiwiMS derives from the file name); they are expected to share protein,
# compounds and, with kinact/KI, concentration and time. One line per group,
# naming the first column that differs.
replicate_mismatches <- function(sample_table, conc_time_tbl = NULL) {
  stem <- ms_sample_base(sample_table[, 1])
  group <- ifelse(
    grepl("_[Rr][0-9]+$", stem),
    sub("_[Rr][0-9]+$", "", stem),
    NA_character_
  )

  fields <- list(
    Protein = as.character(sample_table[, 2]),
    Compound = vapply(
      sample_compounds(sample_table),
      function(x) paste(sort(x), collapse = ", "),
      character(1)
    )
  )
  if (!is.null(conc_time_tbl)) {
    fields$Concentration <- as.character(conc_time_tbl[[1]])
    fields$Time <- as.character(conc_time_tbl[[2]])
  }

  groups <- unique(group[!is.na(group) & duplicated(group)])
  out <- lapply(groups, function(g) {
    idx <- which(group == g)
    for (f in names(fields)) {
      values <- unique(fields[[f]][idx])
      if (length(values) > 1) {
        return(sprintf(
          "%s: %s %s",
          g,
          f,
          paste(values, collapse = " \u2194 ")
        ))
      }
    }
    NULL
  })
  unlist(out)
}

# Mass shifts of one compound that are whole multiples of each other ----
#
# One row per pair of shifts in one row of the compound table (name column,
# then Mass 1 ..) where the larger is `factor` times the smaller, within
# shift_multiple_limits$precision, for factors 1 (the same shift twice) up to
# shift_multiple_limits$max_factor. Shifts of opposite sign are never
# multiples; a zero shift only pairs with another zero.
#' @export
shift_multiples <- function(compound_table) {
  empty <- data.frame(
    compound = character(0),
    smaller = character(0),
    larger = character(0),
    factor = integer(0),
    smaller_mass = numeric(0),
    larger_mass = numeric(0)
  )
  if (
    !is.data.frame(compound_table) ||
      !nrow(compound_table) ||
      ncol(compound_table) < 3
  ) {
    return(empty)
  }

  precision <- shift_multiple_limits$precision + 1e-9 # floating-point margin
  cols <- names(compound_table)[-1]

  out <- lapply(seq_len(nrow(compound_table)), function(r) {
    m <- suppressWarnings(as.numeric(unlist(
      compound_table[r, -1, drop = FALSE]
    )))
    idx <- which(!is.na(m))
    if (length(idx) < 2) {
      return(NULL)
    }
    do.call(
      rbind,
      lapply(utils::combn(idx, 2, simplify = FALSE), function(p) {
        # Smaller magnitude first, then declared order
        p <- p[order(abs(m[p]), p)]
        a <- m[p[1]]
        b <- m[p[2]]
        n <- if (abs(a) <= precision) {
          if (abs(b) <= precision) 1 else NA
        } else {
          round(b / a)
        }
        if (
          is.na(n) ||
            n < 1 ||
            n > shift_multiple_limits$max_factor ||
            abs(b - n * a) > precision
        ) {
          return(NULL)
        }
        data.frame(
          compound = as.character(compound_table[[1]][r]),
          smaller = cols[p[1]],
          larger = cols[p[2]],
          factor = as.integer(n),
          smaller_mass = a,
          larger_mass = b
        )
      })
    )
  })

  out <- do.call(rbind, out)
  if (is.null(out)) empty else out
}

# The refusal for shift_multiples(): one line naming at most `max_listed`
# pairs, every pair in the "details" attribute and what to do in "note". The
# Compounds table shows it as its hint, the start of a conversion as a toast.
#' @export
shift_multiples_message <- function(multiples, max_listed = 2) {
  fmt <- function(x) {
    format(x, trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
  }
  pair <- ifelse(
    multiples$factor == 1,
    sprintf("%s = %s", fmt(multiples$larger_mass), fmt(multiples$smaller_mass)),
    sprintf(
      "%s = %d × %s",
      fmt(multiples$larger_mass),
      multiples$factor,
      fmt(multiples$smaller_mass)
    )
  )
  short <- sprintf("%s (%s)", multiples$compound, pair)
  more <- length(short) - max_listed

  structure(
    paste0(
      "Mass shifts that are multiples of each other: ",
      paste(utils::head(short, max_listed), collapse = ", "),
      if (more > 0) sprintf(" and %d more", more) else ""
    ),
    details = sprintf(
      "%s: %s (%s Da) = %s%s (%s Da)",
      multiples$compound,
      multiples$larger,
      fmt(multiples$larger_mass),
      ifelse(
        multiples$factor == 1,
        "",
        paste0(multiples$factor, " × ")
      ),
      multiples$smaller,
      fmt(multiples$smaller_mass)
    ),
    note = paste(
      "Stoichiometry already covers multiples of a mass shift and no",
      "spectrum tells them apart. Remove the multiple."
    )
  )
}

# Show the Preferred column of the hits table by default only when it tells
# something: when at least one peak had a reading that was not preferred
#' @export
show_preferred_column <- function(hits) {
  "Preferred" %in% names(hits) && any(as.character(hits$Preferred) %in% "FALSE")
}

# Validate protein/compound table. `type` is "proteins" or "compounds"; the
# compound table also refuses mass shifts that are multiples of each other.
#' @export
check_table <- function(tab, tolerance, type = NULL) {
  if (!nrow(tab) || ncol(tab) < 2) {
    return("Fill name and mass fields.")
  }

  # Check variable types
  tab_variables <- sapply(tab, class)
  if (tab_variables[1] != "character") {
    return(paste("Only text characters are allowed as name IDs"))
  }
  if (
    !all(tab_variables[-1] == "numeric") |
      !all(rowSums(!is.na(tab[, -1, drop = FALSE])) > 0)
  ) {
    return(paste("Mass fields require numeric values"))
  }

  # Check missing names
  if (any(is.na(tab[, 1]) | tab[, 1] == "")) {
    return(paste("Missing name ID values"))
  }

  # Check duplicated names
  if (any(duplicated(tab[, 1], incomparables = c("", NA)))) {
    return(paste("Duplicated names"))
  }

  # Protein masses and compound mass shifts are both added onto the peaks
  # looked for, so a mass of zero or below declares nothing a spectrum shows
  masses <- as.matrix(tab[, -1, drop = FALSE])
  not_positive <- which(!is.na(masses) & masses <= 0, arr.ind = TRUE)
  if (nrow(not_positive)) {
    not_positive <- not_positive[
      order(not_positive[, 1], not_positive[, 2]),
      ,
      drop = FALSE
    ]
    return(structure(
      "Mass values must be greater than 0",
      details = sprintf(
        "%s: %s (%s Da)",
        tab[[1]][not_positive[, 1]],
        colnames(masses)[not_positive[, 2]],
        format(
          masses[not_positive],
          trim = TRUE,
          scientific = FALSE,
          drop0trailing = TRUE
        )
      ),
      note = "Declare protein masses and compound mass shifts as positive values."
    ))
  }

  # Exact multiples among the shifts of one compound
  if (identical(type, "compounds")) {
    multiples <- shift_multiples(tab)
    if (nrow(multiples)) {
      return(shift_multiples_message(multiples))
    }
  }

  # Masses within the tolerance window of each other are not refused here: the
  # tables colour them (prot_comp_handsontable()) and the Samples-table check
  # reports what they mean for the screening (mass_ambiguities()); within one
  # compound the preferred assignment rule resolves them

  # If all checks passed return TRUE
  return(TRUE)
}

# Define checkbox generator
#' @export
checkboxColumn <- function(len, col, value = TRUE, ...) {
  # Recycled so a per-row state (e.g. included concentrations) survives a
  # re-render of the table
  value <- rep_len(value, len)

  inputs <- character(len)
  for (i in seq_len(len)) {
    inputs[i] <- as.character(shiny::checkboxInput(
      paste0("checkb_", col, "_", i),
      label = NULL,
      value = value[i],
      ...
    ))
  }
  inputs
}

# Empty sample declaration table generator function
#' @export
new_sample_table <- function(
  result,
  protein_table,
  compound_table,
  kinact_ki = FALSE
) {
  # Sample names are stored without an extension, and appending ".raw" here
  # would label a Thermo, mzML or mzXML sample as a Waters folder. Every lookup
  # that matches these against a config runs both sides through ms_sample_base(),
  # so leaving them bare matches exactly as before.
  sample_names <- sort(result$samples %||% names(result$deconvolution))
  sample_tab <- data.frame(
    Include = rep(TRUE, length(sample_names)),
    Sample = sample_names,
    Protein = ifelse(
      length(protein_table$Protein) == 1,
      protein_table$Protein,
      ""
    ),
    Compound = ifelse(
      length(compound_table$Compound) == 1,
      compound_table$Compound,
      ""
    ),
    rep(list(""), 4)
  )

  if (!is.null(kinact_ki) && kinact_ki) {
    sample_tab <- cbind(
      sample_tab,
      Concentration = as.numeric(NA),
      Time = as.numeric(NA)
    )
  }

  colnames(sample_tab) <- c(
    "Include",
    "Sample",
    "Protein",
    paste("Compound", 1:5),
    if (isTRUE(kinact_ki)) c("Concentration", "Time")
  )

  return(sample_tab)
}

# Re-apply Concentration/Time values from an old sample table into a newly
# rebuilt one, matched by Sample name. Rows not present in the old table keep
# their NA values.
#' @export
restore_conc_time <- function(new_table, old_table) {
  if (is.null(old_table)) {
    return(new_table)
  }
  conc_col_old <- grep("^Concentration", names(old_table), value = TRUE)
  time_col_old <- grep("^Time", names(old_table), value = TRUE)
  if (length(conc_col_old) != 1 || length(time_col_old) != 1) {
    return(new_table)
  }
  conc_col_new <- grep("^Concentration", names(new_table), value = TRUE)
  time_col_new <- grep("^Time", names(new_table), value = TRUE)
  if (length(conc_col_new) != 1 || length(time_col_new) != 1) {
    return(new_table)
  }
  idx <- match(new_table$Sample, old_table$Sample)
  new_table[[conc_col_new]] <- old_table[[conc_col_old]][idx]
  new_table[[time_col_new]] <- old_table[[time_col_old]][idx]
  new_table
}

# Carry the protein and compounds assigned in an old Samples table over to a
# rebuilt one, matched by Sample name, as far as they are still declared. The
# compounds of a row belong together: with one no longer declared, the row gets
# those of the rebuilt table. NULL as the declared names keeps every name.
# `was` holds the names declared for the old table: a single one was filled into
# every sample (new_sample_table()), so with several to choose from now, it is
# left to be assigned.
#' @export
restore_assignments <- function(
  new_table,
  old_table,
  proteins = NULL,
  compounds = NULL,
  was = list(proteins = NULL, compounds = NULL)
) {
  idx <- match(new_table$Sample, old_table$Sample)
  restore <- function(tbl, cols, declared, was) {
    if (length(was) == 1 && length(declared) > 1) {
      return(tbl)
    }
    old <- lapply(old_table[idx, cols, drop = FALSE], function(x) {
      x <- trimws(as.character(x))
      ifelse(is.na(x), "", x)
    })
    given <- Reduce(`|`, lapply(old, nzchar), FALSE)
    known <- Reduce(`&`, lapply(old, function(x) {
      !nzchar(x) | is.null(declared) | x %in% declared
    }), TRUE)
    rows <- which(given & known)
    for (col in cols) {
      tbl[[col]][rows] <- old[[col]][rows]
    }
    tbl
  }
  shared <- intersect(names(new_table), names(old_table))
  new_table |>
    restore(intersect("Protein", shared), proteins, was$proteins) |>
    restore(
      intersect(paste("Compound", 1:5), shared),
      compounds,
      was$compounds
    )
}

# UI changes when conversion declaration tab is confirmed
#' @export
confirm_ui_changes <- function(
  tab,
  session,
  output,
  toast = TRUE
) {
  tab_low <- tolower(tab)

  if (toast) {
    shinyWidgets::show_toast(
      "Table saved!",
      text = NULL,
      type = "success",
      timer = 3000,
      timerProgressBar = TRUE
    )
  }

  # Update confirm button
  shiny::updateActionButton(
    session = session,
    paste0("confirm_", tab_low),
    # An empty label would push the icon of the Samples button off centre
    label = if (tab != "Samples") "Saved",
    icon = shiny::icon("check")
  )

  # Disable confirm button
  shinyjs::disable(paste0("confirm_", tab_low))

  # Enable edit button
  shinyjs::enable(paste0("edit_", tab_low))

  # Disable clear button
  shinyjs::disable(paste0("clear_", tab_low))

  lock_tab_inputs(tab_low, TRUE)

  # Show table message
  table_info(output, tab_low, "Table saved!", state = "green")

  # Mark tab as done
  shinyjs::runjs(paste0(
    'document.querySelector(".nav-link[data-value=\'',
    tab,
    '\']").classList.add("done");'
  ))
}

# Lock or unlock the file upload of a declaration tab. Its visible parts are not
# the input itself, so they are greyed out as well.
#' @export
lock_file_input <- function(tab_low, locked) {
  id <- paste0(tab_low, "_fileinput")
  shinyjs::toggleState(id, !locked)
  shinyjs::toggleClass(
    selector = sprintf(
      paste0(
        ".btn-file:has(#app-conversion_main-%1$s), ",
        ".input-group:has(#app-conversion_main-%1$s) > .form-control"
      ),
      id
    ),
    class = "custom-disable",
    condition = locked
  )
}

# The same with the unit selectors of the samples
#' @export
lock_tab_inputs <- function(tab_low, locked) {
  lock_file_input(tab_low, locked)
  if (tab_low != "samples") {
    return(invisible(NULL))
  }
  for (id in c("conc_unit", "time_unit")) {
    shinyjs::toggleState(id, !locked)
    shinyjs::toggleClass(
      selector = sprintf(
        ".shiny-input-container:has(#app-conversion_main-%s) .bootstrap-select",
        id
      ),
      class = "custom-disable",
      condition = locked
    )
  }
}

# UI changes when conversion declaration tab is edited
#' @export
edit_ui_changes <- function(
  tab,
  session,
  output
) {
  tab_low <- tolower(tab)

  # Update confirm button
  shiny::updateActionButton(
    session = session,
    paste0("confirm_", tab_low),
    label = if (tab != "Samples") "Save",
    icon = shiny::icon("bookmark")
  )

  # The confirm button stays off: the check of the reopened table enables it

  # Disable edit button
  shinyjs::disable(paste0("edit_", tab_low))

  # Enable clear button
  shinyjs::enable(paste0("clear_", tab_low))

  lock_tab_inputs(tab_low, FALSE)

  # Mark tab as undone
  shinyjs::runjs(paste0(
    'document.querySelector(".nav-link[data-value=\'',
    tab,
    '\']").classList.remove("done");'
  ))
}

# Text and colour of the hint beside a table's file input. A long explanation
# (`details`, one line each, then `note`) goes into its tooltip, for the hint
# itself is one line; without one the tooltip holds a text that may be cut.
#' @export
table_info <- function(
  output,
  tab_low,
  msg,
  state = "",
  details = NULL,
  note = NULL
) {
  id <- paste0(tab_low, "_table_info")
  for (s in c("green", "warn", "red")) {
    shinyjs::toggleClass(id, paste0("table-info-", s), condition = s == state)
  }
  msg <- as.character(msg)
  output[[id]] <- shiny::renderUI({
    if (!length(details) && !length(note)) {
      return(shiny::span(title = msg, msg))
    }
    bslib::tooltip(
      shiny::span(class = "has-hint", tabindex = "0", msg),
      shiny::tagList(
        shiny::div(class = "fw-semibold", msg),
        lapply(details, shiny::div),
        if (length(note)) shiny::div(class = "mt-2 fst-italic", note)
      ),
      placement = "bottom",
      options = list(customClass = "tooltip-wide")
    )
  })
  invisible(NULL)
}

# Slice sample declaration table row-wise
#' @export
table_observe <- function(
  table,
  tab,
  output,
  ns,
  proteins,
  compounds,
  tolerance = 3,
  protein_table = NULL,
  compound_table = NULL,
  max_multiples = NULL,
  kinact_ki = FALSE,
  units_missing = character(0),
  text_mass = FALSE
) {
  # Loading state on the info panel itself, shown for at least 0.25 seconds;
  # on.exit ensures it is always cleared. (A waiter overlay here switches the
  # panel to position: static and briefly renders it with scrollbars.)
  shinyjs::addClass(paste0(tab, "_table_info"), "table-info-loading")
  on.exit(
    shinyjs::removeClass(paste0(tab, "_table_info"), "table-info-loading"),
    add = TRUE
  )
  Sys.sleep(0.25)

  # If table non-empty check for correctness
  if (nrow(table) < 1) {
    hint <- if (tab == "samples") {
      "Add deconvoluted samples"
    } else {
      "Enter names and masses"
    }
    table_info(output, tab, hint)

    # Disable confirm button
    shinyjs::disable(paste0("confirm_", tab))

    # Set status variable to FALSE, with the reason
    table_status <- structure(FALSE, reason = hint)
  } else {
    # Validate correct input
    if (tab == "samples") {
      check_function <- "check_sample_table"
      args <- list(
        sample_table = table,
        proteins = proteins,
        compounds = compounds,
        protein_table = protein_table,
        compound_table = compound_table,
        tolerance = tolerance,
        max_multiples = max_multiples,
        kinact_ki = kinact_ki,
        units_missing = units_missing
      )
    } else {
      check_function <- "check_table"
      args <- list(tab = table, tolerance = tolerance, type = tab)
    }

    table_check <- if (text_mass) {
      "Mass fields require numeric values"
    } else {
      do.call(what = check_function, args = args)
    }

    if (isTRUE(table_check)) {
      # A passed check can still carry a warning (e.g. ambiguous masses)
      warning <- attr(table_check, "warning")
      table_info(
        output,
        tab,
        paste(c("Table can be saved", warning), collapse = " \u2013 "),
        state = if (is.null(warning)) "green" else "warn",
        details = attr(table_check, "details"),
        note = attr(table_check, "note")
      )

      # Enable confirm button
      shinyjs::enable(paste0("confirm_", tab))

      # Set status variable to TRUE
      table_status <- TRUE
    } else {
      table_info(
        output,
        tab,
        table_check,
        state = "red",
        details = attr(table_check, "details"),
        note = attr(table_check, "note")
      )

      # Disable confirm button
      shinyjs::disable(paste0("confirm_", tab))

      # Set status variable to FALSE, with the reason
      table_status <- structure(FALSE, reason = as.character(table_check))
    }
  }

  return(table_status)
}

# Generalized function to handle file uploads for proteins or compounds
#' @export
handle_file_upload <- function(
  file_input,
  type,
  output,
  declaration_vars
) {
  tryCatch(
    {
      # Read in file
      table_upload <- read_uploaded_file(
        file_input$datapath,
        tolower(tools::file_ext(file_input$name))
      )

      # Process table and check for errors
      table_upload_processed <- process_uploaded_table(table_upload, type)

      # Update UI and status variable based on processing result
      if (is.data.frame(table_upload_processed)) {
        shinyWidgets::show_toast(
          paste0(tools::toTitleCase(type), " table loaded!"),
          type = "success",
          timer = 3000
        )
        return(table_upload_processed)
      } else {
        shinyWidgets::show_toast(
          table_upload_processed,
          type = "error",
          timer = 3000
        )
        return(NULL)
      }
    },
    error = function(e) {
      shinyWidgets::show_toast(
        paste0("Failed to load ", type, " file. Please check the file format."),
        type = "error",
        timer = 4000
      )
      return(NULL)
    }
  )
}
