# app/logic/mass_shifts.R

# Mass shift cards of the Overview

# Declared masses of one protein or compound, read from its declaration table
# row (name column first, then "Mass 1" ...)
#' @export
declared_masses <- function(table, name) {
  if (is.null(table) || !nrow(table)) {
    return(numeric(0))
  }
  row <- table[!is.na(table[[1]]) & table[[1]] == name, -1, drop = FALSE]
  masses <- suppressWarnings(as.numeric(as.character(unlist(row))))
  unique(masses[!is.na(masses)])
}

# Whether each mass in `x` matches one in `ref`. The hits carry masses as
# formatted text, so an exact comparison may miss on rounding.
mass_matched <- function(x, ref, tol = 0.05) {
  vapply(x, function(v) any(abs(ref - v) < tol), logical(1))
}

# Entries of a Mass Shifts card: label, whether it was assigned to a peak and
# in how many samples
mass_entries <- function(
  label = character(0),
  present = logical(0),
  count = integer(0)
) {
  data.frame(label = label, present = present, count = count)
}

# Compound masses for the Mass Shifts card, one line per mass whatever its
# stoichiometry or proteoform: the masses assigned to a peak, followed by the
# declared ones that were not. A peak counts for its preferred hit only, as for
# the binding values - an alternative interpretation of a peak is not an
# occurrence of its mass. Masses only the hits know of are kept, for results
# loaded without their declaration.
#' @export
mass_shift_entries <- function(hits, declared = numeric(0)) {
  theor <- suppressWarnings(as.numeric(as.character(hits$`Theor. Cmp [Da]`)))
  preferred <- !is.na(hits$`Cmp Name`) &
    !is.na(theor) &
    as.character(hits$Preferred) %in% "TRUE"

  masses <- unique(c(declared, theor[preferred]))
  masses <- masses[!duplicated(round(masses, 1))]
  count <- vapply(
    masses,
    function(m) {
      length(unique(hits$`Sample ID`[preferred & abs(theor - m) < 0.05]))
    },
    integer(1)
  )
  order <- order(count == 0, masses)

  mass_entries(
    vapply(
      masses[order],
      function(m) paste(format(m, nsmall = 1, scientific = FALSE), "Da"),
      character(1)
    ),
    count[order] > 0,
    count[order]
  )
}

# Protein masses (its proteoforms) for the Mass Shifts card: the declared
# masses whose species shows a peak, followed by the ones without. Masses only
# the hits know of are kept, for results loaded without their declaration.
#' @export
protein_mass_entries <- function(hits, declared = numeric(0)) {
  theor <- suppressWarnings(as.numeric(as.character(hits$`Theor. Prot. [Da]`)))
  measured <- suppressWarnings(as.numeric(as.character(
    hits$`Meas. Prot. [Da]`
  )))
  detected <- unique(theor[!is.na(theor) & !is.na(measured)])

  masses <- unique(c(declared, theor[!is.na(theor)]))
  masses <- masses[!duplicated(round(masses, 1))]
  present <- mass_matched(masses, detected)
  shows <- !is.na(theor) & !is.na(measured)
  count <- vapply(
    masses,
    function(m) {
      length(unique(hits$`Sample ID`[shows & abs(theor - m) < 0.05]))
    },
    integer(1)
  )
  order <- order(!present, masses)

  mass_entries(
    paste(
      format(
        round(masses[order], 1),
        big.mark = ",",
        nsmall = 1,
        scientific = FALSE
      ),
      "Da"
    ),
    unname(present[order]),
    count[order]
  )
}

# Mass shifts of several compounds for one Mass Shifts card: the entries of
# every compound (see mass_shift_entries()), each label naming its compound
# once there is more than one. The masses assigned to a peak come first, so the
# lines the card has room for show what was found.
#' @export
compound_mass_entries <- function(hits, compounds, compound_table = NULL) {
  compounds <- unique(compounds[!is.na(compounds)])
  entries <- lapply(compounds, function(cmp) {
    e <- mass_shift_entries(
      hits[hits$`Cmp Name` %in% cmp, , drop = FALSE],
      declared = declared_masses(compound_table, cmp)
    )
    if (length(compounds) > 1 && nrow(e)) {
      e$label <- paste(
        htmltools::htmlEscape(cmp),
        "&middot;",
        e$label
      )
    }
    e
  })

  entries <- do.call(rbind, c(list(mass_entries()), entries))
  entries <- entries[order(!entries$present), , drop = FALSE]
  rownames(entries) <- NULL
  entries
}

# Mass Shifts card content from mass_entries(): the first `max_lines` entries,
# then a "N more" hint listing the rest on hover, up to `max_tooltip_lines` of
# them. Entries without a peak are greyed out and say so on hover.
#' @export
mass_shift_card <- function(entries, max_lines = 3, max_tooltip_lines = 20) {
  if (!nrow(entries)) {
    return(shiny::div(class = "stat-text", "N/A"))
  }

  absent_hint <- "Declared, but not assigned to any peak"
  shown <- seq_len(min(nrow(entries), max_lines))
  hidden <- setdiff(seq_len(nrow(entries)), shown)

  count_hint <- function(n) {
    sprintf("Found in %d sample%s", n, if (n == 1) "" else "s")
  }

  line <- function(i) {
    label <- shiny::span(class = "text-truncate", shiny::HTML(entries$label[i]))
    if (entries$present[i]) {
      return(shiny::div(
        class = "mw-100 d-flex align-items-baseline gap-2",
        label,
        shiny::span(
          class = "small opacity-75 has-hint",
          `data-bs-toggle` = "tooltip",
          title = count_hint(entries$count[i]),
          paste0("×", entries$count[i])
        )
      ))
    }
    bslib::tooltip(
      shiny::div(class = "mw-100 d-flex opacity-50 has-hint", label),
      absent_hint,
      placement = "auto"
    )
  }

  # The hover list shows one small line per entry and stops after
  # `max_tooltip_lines`, naming how many are left out - a tooltip cannot scroll
  listed <- utils::head(hidden, max_tooltip_lines)
  unlisted <- length(hidden) - length(listed)

  tooltip_items <- lapply(listed, function(i) {
    present <- entries$present[i]
    tip_item(
      if (present) "info" else "muted",
      shiny::HTML(entries$label[i]),
      count = if (present) entries$count[i]
    )
  })

  shiny::div(
    class = "stat-text d-flex flex-column align-items-center",
    lapply(shown, line),
    if (length(hidden)) {
      bslib::tooltip(
        shiny::div(
          class = "small opacity-75 has-hint",
          shiny::icon("circle-info"),
          sprintf("%d more", length(hidden)),
          if (any(!entries$present[hidden])) {
            sprintf("(%d without peak)", sum(!entries$present[hidden]))
          }
        ),
        shiny::div(
          class = "tip-list tip-list-dense",
          tooltip_items,
          if (unlisted) {
            shiny::div("…", shiny::br(), sprintf("%d more not listed", unlisted))
          },
          if (any(!entries$present[listed])) {
            shiny::div("Grey: declared, but not assigned to any peak")
          }
        ),
        placement = "auto"
      )
    }
  )
}

# An entry of a hover list (.tip-list): its title in the colour of its state,
# how often it occurred, and what there is to say below it
#' @export
tip_item <- function(
  state = c("warn", "err", "info", "muted"),
  title,
  detail = NULL,
  count = NULL
) {
  shiny::div(
    class = paste0("tip-item tip-", match.arg(state)),
    shiny::div(
      class = "tip-title",
      shiny::span(title),
      if (!is.null(count)) shiny::span(class = "tip-count", paste0("×", count))
    ),
    if (!is.null(detail)) shiny::div(detail)
  )
}
