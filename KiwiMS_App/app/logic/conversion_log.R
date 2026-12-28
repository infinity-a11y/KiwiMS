# app/logic/conversion_log.R

# Messages of the protocol log

box::use(
  app / logic / conversion_constants[warning_sym, hit_preference_rules],
  app /
    logic /
    conversion_labels[
      fmt_species_mass,
      hit_preference_rule,
      interpretation_label,
    ],
  app / logic / user_settings[resolve_kinetics_settings],
)

box::use(
  rlang[`%||%`],
)

# Header: The Sample Name
#' @export
log_start <- function(sample_name) {
  message(sprintf("Hit Screening: %s\n  │", sample_name))
}

# Status: Peak Info
#' @export
log_status <- function(n_peaks, mass = NULL) {
  if (n_peaks > 0 && length(mass) > 0) {
    message(sprintf(
      "  ├─ Status: %s peaks detected [%.2f - %.2f Da]",
      n_peaks,
      min(mass),
      max(mass)
    ))
  } else {
    message(sprintf("  ├─ Status: %s peaks detected", n_peaks))
  }
}

# A peak with more than one reading. Readings of one compound on one species
# are resolved by the preference rule, readings of different species share the
# peak (counted once, not resolvable per species); the header says which
# happened and every reading follows,
# the preferred ones ticked. The header is a warning: the Warnings card of the
# Protocol tab lists it, folded per resolution.
#' @export
log_ambiguous_peak <- function(hits, preference) {
  group <- paste(hits$theor_prot, hits$compound, sep = "\r")
  preferred <- hits$preferred %in% TRUE
  n_split <- sum(preferred)
  n_species <- length(unique(hits$theor_prot[preferred]))

  how <- c(
    if (any(duplicated(group))) {
      paste(
        tolower(hit_preference_rules[[hit_preference_rule(preference)]]$label),
        "preferred"
      )
    },
    if (n_split > 1) {
      sprintf(
        "shared by %d %s",
        n_split,
        if (n_species == n_split) "proteoforms" else "readings"
      )
    }
  )
  message(sprintf(
    "  ├─ %s Ambiguous assignment at %.2f Da (%s)",
    .col_warn(warning_sym),
    hits$peak[1],
    paste(how, collapse = "; ")
  ))

  labels <- interpretation_label(data.frame(
    type = "complex",
    species = hits$theor_prot,
    compound = hits$compound,
    cmp_mass = hits$cmp_mass,
    multiple = hits$multiple
  ))
  for (i in seq_len(nrow(hits))) {
    message(sprintf(
      "  │  %s %s %s, Δ %.2f Da",
      if (i == nrow(hits)) "└─" else "├─",
      if (preferred[i]) "✓" else "·",
      labels[i],
      hits$delta_cmp[i]
    ))
  }
}

# A peak read as an unbound species that also fits complexes of other species
#' @export
log_species_complex_overlap <- function(peak_mass, species_mass, alt) {
  message(sprintf(
    "  ├─ %s Peak %s Da read as unbound %s Da, also fits:",
    .col_warn(warning_sym),
    peak_mass,
    fmt_species_mass(species_mass)
  ))
  for (label in interpretation_label(alt)) {
    message(sprintf("  │  └─ %s", label))
  }
}

# Declaration-level ambiguities, logged once at the start of a run
#' @export
log_mass_ambiguities <- function(amb, tolerance) {
  if (!nrow(amb)) {
    return(invisible(NULL))
  }
  kinds <- c(
    species = "read as unbound",
    proteoform = "not resolvable per form",
    compounds = "not distinguishable"
  )
  # Found from the declared masses; each rule only acts on a detected peak
  # that matches both readings of its pair
  message(sprintf(
    "AMBIGUOUS MASS ASSIGNMENTS (within 2 × %s Da)\n  │  rule applied when a peak matches both\n  │",
    tolerance
  ))
  # One short branch per pair, its two readings below it
  for (k in seq_len(nrow(amb))) {
    last <- k == nrow(amb)
    message(sprintf(
      "  %s %s %s (Δ %.1f Da)\n  %s  ├─ %s\n  %s  └─ %s%s",
      if (last) "└─" else "├─",
      .col_warn(warning_sym),
      kinds[[amb$kind[k]]],
      amb$delta[k],
      if (last) " " else "│",
      amb$first[k],
      if (last) " " else "│",
      amb$second[k],
      # Blank line before the first sample's log
      if (last) "\n" else ""
    ))
  }
}

#' @export
.col_warn <- function(x) {
  if (!is.null(shiny::getDefaultReactiveDomain())) {
    # The Alerts and Warnings counts find the lines by this class
    paste0('<span class="log-warn">', x, "</span>")
  } else {
    paste0("\033[33m", x, "\033[39m")
  }
}

#' @export
.col_err <- function(x) {
  if (!is.null(shiny::getDefaultReactiveDomain())) {
    paste0('<span class="log-err">', x, "</span>")
  } else {
    paste0("\033[31m", x, "\033[39m")
  }
}

# Log conversion result per sample
#' @export
log_result <- function(n_hits, unmatched, correct) {
  message(sprintf("  ├─ Result: %s hits detected", n_hits))
  message(sprintf("  │  ├─ Unmatched: %.2f%%", unmatched))
  message(sprintf("  │  ├─ Correct: %.2f%%", correct))
}

#' @export
log_intensities <- function(total, unbound, binding) {
  # Calculate percentages
  perc_unbound <- (unbound / total) * 100
  perc_binding <- (binding / total) * 100

  message(paste0(
    sprintf("  │  ├─ Unbound Protein: %.2f%%\n", perc_unbound),
    sprintf("  │  └─ Total Binding:   %.2f%%", perc_binding)
  ))
}

# No Peaks
#' @export
log_alert <- function(msg = "No protein peak detected") {
  message(sprintf("  ├─ %s %s.  ", .col_warn(warning_sym), msg))
}

# Footer: Closing a successful sample
#' @export
log_done <- function() {
  message(paste0("  │\n", "  └─ ☑ Sample completed.\n  "))
}

# Alert: empty hits argument
#' @export
log_err_no_df <- function() {
  msg <- sprintf(
    "  │  └─ %s ALERT: 'hits' argument must be a data frame with at least one row. Skipping.\n",
    .col_err(warning_sym)
  )
  message(msg)
}

# Alert: discrepancy in expected hits columns
#' @export
log_err_cols <- function(current_cols) {
  msg <- sprintf(
    "  │  └─ %s ALERT: 'hits' data frame has %s columns, but 16 are required.\n",
    .col_err(warning_sym),
    current_cols
  )
  message(msg)
}

# Alert: 100% Tot. Binding [%] plausibility check
#' @export
log_err_binding <- function() {
  msg <- sprintf(
    "  │  └─ %s ALERT: Total relative binding is not 100%%. Check data integrity.\n",
    .col_err(warning_sym)
  )
  message(msg)
}

# Plain-text number formatter for log messages: scientific notation for
# very large (|exp| >= 4) or very small (exp <= -3) values, otherwise signif.
#' @export
fmt_log <- function(x, digits = 4) {
  if (is.na(x) || !is.finite(x)) {
    return(as.character(x))
  }
  abs_x <- abs(x)
  if (abs_x == 0) {
    return("0")
  }
  exp <- floor(log10(abs_x))
  if (exp >= 4 || exp <= -3) {
    formatC(x, format = "e", digits = 2)
  } else {
    as.character(signif(x, digits))
  }
}

# Log binding kinetics analysis initiation
#' @export
log_binding_kinetics <- function(concentrations, times, units) {
  message(paste(
    sprintf(
      "  ├─ %s concentrations present from %s to %s [%s]\n",
      length(unique(concentrations)),
      fmt_log(min(concentrations)),
      fmt_log(max(concentrations)),
      units[1]
    ),
    sprintf(
      " ├─ %s time points present from %s to %s [%s]",
      length(unique(times)),
      fmt_log(min(times)),
      fmt_log(max(times)),
      units[2]
    )
  ))
}

# Log k_obs analysis initiation, the first step of the kinetics of a complex
#' @export
log_kobs_analysis <- function() {
  message("  ├─ Infer observed first-order rate constant k_obs\n  │  │")
}

# Tree lines of the protocol log ----
#
# The kinetics loggers draw one complex's steps as a tree rooted at column 2
# ("  ├─ ..."). These helpers close a branch whose last step was cut short (a
# failed fit, skipped prerequisites) and hang the tree of each complex under
# its own branch when a run has several.

# Node line at column `col`: `col` characters of indentation, then a connector
is_log_node <- function(lines, col) {
  substr(lines, col + 1, col + 2) %in%
    c("├─", "└─") &
    !grepl("[^ │]", substr(lines, 1, col))
}

# Turns the last node at column `col` into a closing one, clearing the
# vertical line it would have continued below
close_log_node <- function(lines, col) {
  nodes <- which(is_log_node(lines, col))
  if (!length(nodes)) {
    return(lines)
  }
  last <- max(nodes)
  substr(lines[last], col + 1, col + 1) <- "└"
  below <- seq_along(lines) > last
  continued <- below & substr(lines, col + 1, col + 1) == "│"
  substr(lines[continued], col + 1, col + 1) <- " "
  lines
}

# One complex's log block, closed at its root and in the last root step
#' @export
close_log_block <- function(lines) {
  # A vertical separator after the last step leads nowhere
  while (length(lines) && grepl("^[ │]*$", lines[length(lines)])) {
    lines <- lines[-length(lines)]
  }
  lines <- close_log_node(lines, 2)
  last <- max(c(0, which(is_log_node(lines, 2))))
  if (last > 0) {
    tail <- seq(last, length(lines))
    lines[tail] <- close_log_node(lines[tail], 5)
  }
  lines
}

# The block hung under a branch of its own, named `title`. The first branch
# needs no separator: the section heading ends in one.
#' @export
nest_log_block <- function(lines, title, last = FALSE, first = FALSE) {
  branch <- if (last) "  └─ " else "  ├─ "
  cont <- if (last) "   " else "│  "
  c(
    if (!first) "  │",
    paste0(branch, title),
    paste0("  ", cont, "│"),
    paste0("  ", cont, substr(lines, 3, nchar(lines)))
  )
}

# Log filtered samples
#' @export
log_filtered_samples <- function(diff) {
  if (diff > 0) {
    message(paste(
      sprintf(
        "  │  ├─ %s %s sample(s) ignored due to missing hits",
        .col_warn(warning_sym),
        diff
      )
    ))
  }
}

# Log filtered concentrations
#' @export
log_filtered_concentrations <- function(initial_tbl, filtered_tbl, conc_time) {
  conc_diff <- unique(initial_tbl[[conc_time[1]]]) %in%
    unique(filtered_tbl[[conc_time[1]]])

  not_present_conc <- unique(initial_tbl[[conc_time[1]]])[!conc_diff]

  if (length(not_present_conc)) {
    n <- length(not_present_conc)
    connectors <- c(rep("├─", max(n - 1, 0)), "└─")
    sub_lines <- paste0(
      sprintf("  │  │  %s %s\n", connectors, not_present_conc),
      collapse = ""
    )
    message(sprintf(
      "  │  ├─ %s Omitted concentrations after filtering\n%s  │  │",
      .col_warn(warning_sym),
      sub_lines
    ))
  }
}

# Log concentrations
#' @export
log_concentration <- function(concentration, unit, last) {
  message(paste(
    sprintf(
      ifelse(
        last,
        "  │  └─ Computing k_obs for %s %s",
        "  │  ├─ Computing k_obs for %s %s"
      ),
      fmt_log(concentration),
      unit
    )
  ))
}

# Log nonlinear fit failure
#' @export
log_fit_failed <- function(last, reason) {
  message(sprintf(
    ifelse(
      last,
      "  │     └─ %s Skipped: %s",
      "  │  │  └─ %s Skipped: %s"
    ),
    .col_warn(warning_sym),
    reason
  ))
}

# Log timepoints
#' @export
log_timepoints <- function(data, unit, last) {
  # Distinct times, matching what can_fit_kobs() counts — replicates sharing a
  # time point must not be reported as separate time points.
  n <- length(unique(data$time))
  tmin <- min(data$time)
  tmax <- max(data$time)
  tp_label <- if (n == 1) "time point" else "time points"
  range_str <- if (tmin == tmax) {
    sprintf("%s %s", fmt_log(tmin), unit)
  } else {
    sprintf("%s - %s %s", fmt_log(tmin), fmt_log(tmax), unit)
  }
  message(paste(
    sprintf(
      ifelse(
        last,
        "  │     ├─ %s %s included (%s)",
        "  │  │  ├─ %s %s included (%s)"
      ),
      n,
      tp_label,
      range_str
    )
  ))
}

# Log kobs result
#' @export
log_kobs_result <- function(result, last, unit) {
  p <- if (last) "  │     " else "  │  │  "
  message(sprintf("%s├─ Nonlinear regression model fitted", p))
  message(sprintf("%s├─ k_obs   = %s %s⁻¹", p, fmt_log(result$kobs), unit))
  message(sprintf("%s├─ v       = %s", p, fmt_log(result$v)))
  message(sprintf("%s└─ Plateau = %s%%", p, fmt_log(result$plateau)))
}

# Longest log row we keep on a single line. The Protocol log renders with
# white-space: pre, so anything past this would run off the side of the card
# instead of wrapping. Long text is broken here and the continuation rows are
# indented to stay lined up under the tree glyphs.
log_wrap_width <- 74

# Break `text` into rows: the first carries `head` (the branch glyph), the
# rest carry `cont`. `head_width` is given separately because a head may hold
# markup (the coloured warning symbol) that takes no visible width.
wrap_log_line <- function(
  head,
  cont,
  text,
  head_width = nchar(head, type = "width")
) {
  parts <- strwrap(text, width = max(28, log_wrap_width - head_width))
  if (length(parts) == 0) {
    parts <- ""
  }
  paste0(c(head, rep(cont, length(parts) - 1L)), parts)
}

# Log kinact/KI warning. The headline sits on the branch, the explanation
# hangs off it one level deeper — the same shape the kobs steps use — so no
# single row grows past the width of the log card.
#' @export
log_kinact_ki_warning <- function(msg, detail = NULL) {
  head <- sprintf("     ├─ %s ", .col_warn(warning_sym))
  lines <- wrap_log_line(head, "     │    ", trimws(msg), head_width = 10)
  if (!is.null(detail) && nzchar(detail)) {
    lines <- c(lines, wrap_log_line("     │  └─ ", "     │     ", detail))
  }
  message(paste(lines, collapse = "\n"))
}

# Log (kinact/KI) analysis initiation
#' @export
log_kinact_ki_analysis <- function() {
  message(paste("  │\n", " └─ Infer second-order rate constant kinact/KI"))
}

# Log kinact/KI results
#' @export
log_kinact_ki_results <- function(results, units) {
  fit <- results$Fit
  # Thresholds the result was fitted with (older stored results carry none)
  ks <- results$Settings %||% resolve_kinetics_settings()
  model_label <- if (results$Model == "hyperbolic") {
    "hyperbolic"
  } else {
    "linear (no saturation)"
  }
  ratio <- results$Ratio
  ci <- if (all(is.na(ratio[c("CI 2.5%", "CI 97.5%")]))) {
    ""
  } else {
    sprintf(
      " [95%% CI %s – %s]",
      fmt_log(ratio[["CI 2.5%"]]),
      fmt_log(ratio[["CI 97.5%"]])
    )
  }

  lines <- c(
    sprintf(
      "     ├─ Global fit: %d samples, %d concentrations, %d plateau(s)",
      fit$n_points,
      fit$n_concentrations,
      max(fit$plateau_groups)
    ),
    sprintf(
      "     │  └─ own plateau where ≥ %d %% of it is reached",
      round(100 * ks$plateau_min_reached)
    ),
    # The remaining thresholds in force for this fit, so the log keeps the
    # settings it was produced with (they can be changed for every run)
    "     ├─ Limits",
    sprintf("     │  ├─ curvature p < %s", ks$curvature_alpha),
    sprintf("     │  ├─ plateau spread ≤ %s %% points", ks$plateau_max_spread),
    sprintf("     │  ├─ KI ± ≤ %s %%", ks$ki_max_rel_se * 100),
    sprintf("     │  ├─ KI ≤ %s × highest conc.", ks$ki_max_over_conc),
    sprintf(
      "     │  └─ ≥ %s %% of refits converged",
      ks$bootstrap_min_success * 100
    ),
    sprintf(
      "     ├─ Model: %s (curvature p = %s)",
      model_label,
      fmt_log(fit$p_curvature, 2)
    ),
    if (!is.null(fit$starts)) {
      sprintf(
        "     │  └─ %d of %d starts converged, %d reached the best fit",
        fit$starts_converged,
        fit$starts,
        fit$starts_at_best
      )
    },
    sprintf(
      "     ├─ Bootstrap: %d of %d refits converged",
      fit$bootstrap_ok,
      fit$bootstrap_n
    ),
    if (results$Status == "saturated") {
      c(
        sprintf(
          "     ├─ kinact = %s ± %s %s⁻¹",
          fmt_log(results$Params[1, 1]),
          fmt_log(results$Params[1, 2]),
          units[["Time"]]
        ),
        sprintf(
          "     ├─ KI = %s ± %s %s",
          fmt_log(results$Params[2, 1]),
          fmt_log(results$Params[2, 2]),
          units[["Concentration"]]
        )
      )
    } else {
      "     ├─ kinact, KI = not determinable"
    },
    sprintf(
      "     %s kinact/KI = %s ± %s %s⁻¹ %s⁻¹%s",
      if (is.null(results$Two_Step)) "└─" else "├─",
      fmt_log(ratio[["Estimate"]]),
      fmt_log(ratio[["Std. Error"]]),
      units[["Concentration"]],
      units[["Time"]],
      ci
    ),
    # The classic result, for comparison only
    if (!is.null(results$Two_Step)) {
      sprintf(
        "     └─ Two-step (classic, comparison only): kinact/KI = %s%s",
        fmt_log(results$Two_Step$ratio),
        if (isFALSE(results$Two_Step$within_ci)) {
          " (outside the 95 % CI)"
        } else {
          ""
        }
      )
    }
  )

  message(paste(lines, collapse = "\n"))
}
