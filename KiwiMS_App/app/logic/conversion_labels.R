# app/logic/conversion_labels.R

# Labels and number formats shared by the conversion modules

box::use(
  app / logic / conversion_constants[hit_preference_rules],
  app / logic / ms_formats[ms_sample_base],
)

# Plain-text name of one predicted interpretation
#' @export
interpretation_label <- function(peaks) {
  species <- paste0(fmt_species_mass(peaks$species), " Da")
  ifelse(
    peaks$type == "unbound",
    paste(species, "unbound"),
    sprintf(
      "%s + %s (%s Da ×%d)",
      species,
      peaks$compound,
      format(peaks$cmp_mass, nsmall = 1, trim = TRUE),
      as.integer(peaks$multiple)
    )
  )
}

# Preferred assignment of an ambiguous peak ----
#
# The rule a setting names (see hit_preference_rules), or the default one for a
# missing or unknown name: a setting saved by another release must not stop a
# run.
#' @export
hit_preference_rule <- function(rule) {
  rule <- as.character(rule)[1]
  if (!is.na(rule) && rule %in% names(hit_preference_rules)) {
    rule
  } else {
    names(hit_preference_rules)[1]
  }
}

# The rules as select-input choices, labels naming values
#' @export
hit_preference_choices <- function() {
  stats::setNames(
    names(hit_preference_rules),
    # Short, to fit the sidebar; the help has the full names
    vapply(hit_preference_rules, `[[`, character(1), "option")
  )
}

# Format a protein species mass for use in a label
#' @export
fmt_species_mass <- function(x) {
  vapply(
    suppressWarnings(as.numeric(x)),
    function(v) {
      if (is.na(v)) {
        "N/A"
      } else {
        format(round(v, 1), big.mark = ",", scientific = FALSE)
      }
    },
    character(1)
  )
}

# Card text for a list of per-species values ----
#
# The summary cards have room for two proteoforms. Beyond that the values are
# cut after `max_shown` and the rest is named in the hover text of a trailing
# ellipsis. `values` may carry HTML; the hover text is its plain-text form.
strip_html <- function(x) {
  x <- gsub("<[^>]+>", "", x)
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  x <- gsub("&ndash;", "–", x, fixed = TRUE)
  trimws(gsub("\\s+", " ", x))
}

ellipsis_html <- function(hidden, sep) {
  sprintf(
    "<span data-bs-toggle=\"tooltip\" class=\"has-hint\" title=\"%s\">…</span>",
    htmltools::htmlEscape(paste(strip_html(hidden), collapse = sep), TRUE)
  )
}

# The separator is bound to the value before it, so a line too long for its
# card breaks after a bar, never before one.
#' @export
collapse_species <- function(values, max_shown = 2, sep = "&nbsp;| ") {
  if (length(values) <= max_shown) {
    return(paste(values, collapse = sep))
  }
  paste(
    c(
      values[seq_len(max_shown)],
      ellipsis_html(values[-seq_len(max_shown)], "\n")
    ),
    collapse = sep
  )
}

# Label / value rows of the Sample View's Protein and Quality cards, one grid
# row each: a value that wraps keeps its label beside it, and the rows below
# stay aligned. `values` are HTML.
#' @export
sample_info_rows <- function(labels, values) {
  htmltools::div(
    class = "stat-text info-rows",
    lapply(seq_along(labels), function(i) {
      htmltools::tagList(
        htmltools::div(class = "text-nowrap text-muted", labels[i]),
        htmltools::div(htmltools::HTML(values[i]))
      )
    })
  )
}

# Fit warnings and log entries are plain text (they also go to the protocol
# log); set the kinetic parameters with their subscripts where shown as HTML
#' @export
kinetic_symbols_html <- function(x) {
  x <- htmltools::htmlEscape(x)
  x <- gsub("\\bkinact\\b", "k<sub>inact</sub>", x, perl = TRUE)
  x <- gsub("(?<![\\w-])KI(?![\\w-])", "K<sub>I</sub>", x, perl = TRUE)
  gsub("\\bk_obs\\b", "k<sub>obs</sub>", x, perl = TRUE)
}

# The messages of the protocol log ----

clean_log_msg <- function(x) {
  x <- gsub("<[^>]+>", "", x)
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- sub("^.*?⚠\\s*", "", x)
  x <- trimws(x)
  x <- sub("^Hit duplicates at .+$", "Hit duplicates", x)
  # One entry per resolution, counted over peaks and samples
  x <- sub(
    "^Ambiguous assignment at .+? Da \\((.+)\\)$",
    "Ambiguous assignment: a peak fits several readings, \\1",
    x
  )
  x <- sub(
    "^(\\d+) sample\\(s\\) ignored due to missing hits$",
    "Samples ignored due to missing hits ×\\1",
    x
  )
  x
}

# parse_log_lines(): Alerts and warnings of a protocol log ----
# n_warn counts the lines, n_warn_total the events: a line may stand for
# several samples or concentrations.
#' @export
parse_log_lines <- function(snapshot) {
  n_err <- 0L
  n_warn <- 0L
  err_msgs <- character(0)
  warn_msgs <- character(0)
  lines <- character(0)
  if (!is.null(snapshot) && nzchar(snapshot)) {
    lines <- strsplit(snapshot, "<br>", fixed = TRUE)[[1]]
    err_idx <- grep("class=\"log-err\"", lines, fixed = TRUE)
    warn_idx <- grep("class=\"log-warn\"", lines, fixed = TRUE)
    excl_idx <- grep("Unmatched:|Correct:", lines)
    warn_idx <- setdiff(warn_idx, excl_idx)
    n_err <- length(err_idx)
    n_warn <- length(warn_idx)
    if (n_err > 0) {
      err_msgs <- clean_log_msg(lines[err_idx])
    }
    if (n_warn > 0) {
      omit_label <- "Omitted concentrations after filtering"
      warn_msgs <- vapply(
        warn_idx,
        function(wi) {
          msg <- clean_log_msg(lines[wi])
          if (msg == omit_label) {
            cnt <- 0L
            j <- wi + 1L
            while (j <= length(lines)) {
              plain <- gsub("<[^>]+>", "", lines[j])
              if (grepl("[├└]─\\s*\\S", plain)) {
                cnt <- cnt + 1L
              } else {
                break
              }
              j <- j + 1L
            }
            if (cnt > 0L) {
              sprintf("%s ×%d", omit_label, cnt)
            } else {
              msg
            }
          } else {
            msg
          }
        },
        character(1)
      )
    }
  }
  # Sum true event counts: messages with embedded ×N contribute N,
  # plain messages contribute 1 each.
  n_warn_total <- if (length(warn_msgs) == 0L) {
    0L
  } else {
    sum(vapply(
      warn_msgs,
      function(msg) {
        m <- regmatches(msg, regexpr("×(\\d+)$", msg))
        if (length(m) > 0L && nzchar(m)) {
          as.integer(sub("^×", "", m))
        } else {
          1L
        }
      },
      integer(1)
    ))
  }
  list(
    n_err = n_err,
    n_warn = n_warn,
    n_warn_total = n_warn_total,
    err_msgs = err_msgs,
    warn_msgs = warn_msgs
  )
}

# Replicate series a sample belongs to, used for the per-series fits: its
# Replicate value (see compute_replicate_labels()), else the _R<n> suffix of
# its name, else NA. Tables saved before 0.7.5 held the condition name in the
# Replicate column (the sample name without _R<n>, the same for R1 and R2);
# such a value is read as missing, so the suffix names the series.
#' @export
kinetic_series_labels <- function(samples, replicate = NULL) {
  suffix <- replicate_suffix(samples)

  if (is.null(replicate)) {
    return(suffix)
  }

  stem <- ms_sample_base(samples)
  rep_chr <- trimws(as.character(replicate))
  missing <- is.na(rep_chr) |
    rep_chr == "" |
    rep_chr == sub("_[Rr][0-9]+$", "", stem)
  ifelse(missing, suffix, rep_chr)
}

# Function to format number in scientific
#' @export
format_scientific <- function(number, digits = 2) {
  # No value, e.g. the parameters of a kinact/KI fit that failed
  if (!is.numeric(number) || length(number) != 1 || !is.finite(number)) {
    return("N/A")
  }

  # Calculate the absolute value and the exponent (log10)
  abs_num <- abs(number)
  exponent <- ifelse(abs_num > 0, floor(log10(abs_num)), 0)

  # Determine if scientific notation is required
  use_scientific <- exponent <= -3 | exponent >= 4

  if (use_scientific) {
    sci_str <- format(number, scientific = TRUE, digits = digits)

    # Split the string at the 'e' or 'E'
    parts <- strsplit(sci_str, "[eE]")[[1]]

    # Extract base number and power
    mantissa <- parts[1]
    # Convert to integer to clean up leading '+' or '0'
    exponent_val <- as.integer(parts[2])

    # Construct the HTML with superscript
    return(
      htmltools::tagList(
        mantissa,
        " \u00D7 10",
        htmltools::tags$sup(exponent_val, .noWS = "outside")
      )
    )
  } else {
    # Determine how many decimal
    if (abs_num < 1 && abs_num > 0) {
      decimals_to_show <- abs(exponent) + digits
    } else {
      decimals_to_show <- digits
    }

    format_string <- paste0("%.", decimals_to_show, "f")
    formatted_num <- sprintf(format_string, number)

    return(formatted_num)
  }
}

# Smart truncation helper function
#' @export
label_smart_clean <- function(files) {
  if (!is.character(files) || length(files) == 0) {
    stop("Input must be a non-empty character vector.")
  }

  n <- length(files)
  if (n == 1) {
    return(files)
  }

  common_prefix <- function(strings) {
    if (length(strings) <= 1) {
      return(strings[1])
    }
    min_len <- min(nchar(strings))
    for (i in 1:min_len) {
      chars <- substr(strings, i, i)
      if (length(unique(chars)) > 1) return(substr(strings[1], 1, i - 1))
    }
    return(substr(strings[1], 1, min_len))
  }

  common_suffix <- function(strings) {
    if (length(strings) <= 1) {
      return(strings[1])
    }
    rev_strings <- sapply(strings, function(s) {
      paste(rev(strsplit(s, "")[[1]]), collapse = "")
    })
    cp <- common_prefix(rev_strings)
    paste(rev(strsplit(cp, "")[[1]]), collapse = "")
  }

  # Detect common extension
  extensions <- character(n)
  bases <- character(n)
  for (i in 1:n) {
    f <- files[i]
    dot_pos <- gregexpr("\\.", f)[[1]]
    if (length(dot_pos) > 0) {
      last_dot <- utils::tail(dot_pos, 1)
      ext <- substr(f, last_dot, nchar(f))
      if (
        nchar(ext) <= 5 && nchar(ext) >= 2 && grepl("^\\.[a-zA-Z0-9]+$", ext)
      ) {
        extensions[i] <- ext
        bases[i] <- substr(f, 1, last_dot - 1)
      } else {
        extensions[i] <- ""
        bases[i] <- f
      }
    } else {
      extensions[i] <- ""
      bases[i] <- f
    }
  }

  common_ext <- NULL
  if (all(extensions != "") && length(unique(extensions)) == 1) {
    common_ext <- unique(extensions)
  } else {
    bases <- files
  }

  # Now, common_prefix and common_base_suffix on bases
  prefix <- common_prefix(bases)
  base_suffix <- common_suffix(bases)
  pre_len <- nchar(prefix)
  suf_len <- nchar(base_suffix)

  pattern <- "[-._+# ]|[^-._+# ]+"
  prefix_parts <- if (nchar(prefix) > 0) {
    regmatches(prefix, gregexpr(pattern, prefix))[[1]]
  } else {
    character(0)
  }

  # Shorten prefix if long
  if (length(prefix_parts) > 6) {
    first_kept <- 2
    last_kept <- 1
    if (
      nchar(prefix_parts[length(prefix_parts)]) != 1 ||
        !grepl("[-._+# ]", prefix_parts[length(prefix_parts)])
    ) {
      last_kept <- 2
    }
    prefix <- paste0(
      paste0(prefix_parts[1:first_kept], collapse = ""),
      "...",
      paste0(
        prefix_parts[
          (length(prefix_parts) - last_kept + 1):length(prefix_parts)
        ],
        collapse = ""
      )
    )
  }

  base_suffix_parts <- if (nchar(base_suffix) > 0) {
    regmatches(base_suffix, gregexpr(pattern, base_suffix))[[1]]
  } else {
    character(0)
  }

  # Shorten base_suffix if long
  if (length(base_suffix_parts) > 6) {
    first_kept <- 1
    if (
      nchar(base_suffix_parts[1]) != 1 ||
        !grepl("[-._+# ]", base_suffix_parts[1])
    ) {
      first_kept <- 2
    }
    last_kept <- 2
    base_suffix <- paste0(
      paste0(base_suffix_parts[1:first_kept], collapse = ""),
      "...",
      paste0(
        base_suffix_parts[
          (length(base_suffix_parts) - last_kept + 1):length(base_suffix_parts)
        ],
        collapse = ""
      )
    )
  }

  middles <- substr(bases, pre_len + 1, nchar(bases) - suf_len)

  middle_parts_list <- lapply(middles, function(m) {
    if (nchar(m) > 0) regmatches(m, gregexpr(pattern, m))[[1]] else character(0)
  })

  long_middle_parts <- middle_parts_list
  left_m_vec <- rep(1, n)
  right_m_vec <- rep(1, n)

  max_loop <- max(0, sapply(long_middle_parts, length))
  loop_count <- 0
  found <- FALSE
  result <- files

  while (loop_count < max_loop) {
    loop_count <- loop_count + 1

    long_labels <- character(n)
    for (j in 1:n) {
      parts <- long_middle_parts[[j]]
      np <- length(parts)
      if (np == 0) {
        long_labels[j] <- ""
        next
      }
      left_m <- left_m_vec[j]
      right_m <- right_m_vec[j]
      if (np <= left_m + right_m) {
        long_labels[j] <- paste0(parts, collapse = "")
      } else {
        left <- paste0(parts[1:left_m], collapse = "")
        right <- paste0(parts[(np - right_m + 1):np], collapse = "")
        long_labels[j] <- paste0(left, "...", right)
      }
    }

    all_labels <- paste0(
      prefix,
      long_labels,
      base_suffix,
      if (is.null(common_ext)) "" else common_ext
    )

    if (length(unique(all_labels)) == n) {
      found <- TRUE
      break
    }

    dup_mask <- duplicated(all_labels) | duplicated(all_labels, fromLast = TRUE)

    dup_labels <- unique(all_labels[dup_mask])
    for (d in dup_labels) {
      group_idx <- which(all_labels == d)
      if (length(group_idx) < 2) {
        next
      }
      group_j <- group_idx
      group_parts <- long_middle_parts[group_j]
      np <- length(group_parts[[1]])
      min_pos <- np + 1
      for (p in 1:np) {
        ps <- sapply(group_parts, function(gp) gp[p])
        if (length(unique(ps)) > 1) {
          min_pos <- p
          break
        }
      }
      if (min_pos > np) {
        next
      }
      is_prev_sep <- min_pos > 1 &&
        nchar(group_parts[[1]][min_pos - 1]) == 1 &&
        grepl("[-._+# ]", group_parts[[1]][min_pos - 1])
      is_next_sep <- min_pos < np &&
        nchar(group_parts[[1]][min_pos + 1]) == 1 &&
        grepl("[-._+# ]", group_parts[[1]][min_pos + 1])
      curr_left <- left_m_vec[group_j[1]]
      curr_right <- right_m_vec[group_j[1]]
      add_left <- max(0, min_pos - curr_left)
      add_right <- max(0, (np - min_pos + 1) - curr_right)
      if (is_next_sep) {
        add_left_next <- max(0, (min_pos + 1) - curr_left)
        add_left <- max(add_left, add_left_next)
      }
      if (is_prev_sep) {
        add_right_prev <- max(0, (np - (min_pos - 1) + 1) - curr_right)
        add_right <- max(add_right, add_right_prev)
      }
      if (add_left == 0 && add_right == 0) {
        next
      }
      if (add_left <= add_right) {
        left_m_vec[group_j] <- curr_left + add_left
      } else {
        right_m_vec[group_j] <- curr_right + add_right
      }
    }
  }

  if (found) {
    # Adjust for right separator
    for (j in 1:n) {
      parts <- long_middle_parts[[j]]
      np <- length(parts)
      left_m <- left_m_vec[j]
      right_m <- right_m_vec[j]
      if (np <= left_m + right_m) {
        next
      }
      first_right <- np - right_m + 1
      if (
        !grepl("[-._+# ]", parts[first_right]) &&
          first_right > 1 &&
          grepl("[-._+# ]", parts[first_right - 1])
      ) {
        right_m_vec[j] <- right_m + 1
      }
    }
    # Adjust for left separator
    for (j in 1:n) {
      parts <- long_middle_parts[[j]]
      np <- length(parts)
      left_m <- left_m_vec[j]
      right_m <- right_m_vec[j]
      if (np <= left_m + right_m) {
        next
      }
      last_left <- left_m
      if (
        !grepl("[-._+# ]", parts[last_left]) &&
          last_left < (np - right_m + 1 - 1) &&
          grepl("[-._+# ]", parts[last_left + 1])
      ) {
        left_m_vec[j] <- left_m + 1
      }
    }
    # Build long_labels
    long_labels <- character(n)
    for (j in 1:n) {
      parts <- long_middle_parts[[j]]
      np <- length(parts)
      if (np == 0) {
        long_labels[j] <- ""
        next
      }
      left_m <- left_m_vec[j]
      right_m <- right_m_vec[j]
      if (np <= left_m + right_m) {
        long_labels[j] <- paste0(parts, collapse = "")
      } else {
        left <- paste0(parts[1:left_m], collapse = "")
        right <- paste0(parts[(np - right_m + 1):np], collapse = "")
        long_labels[j] <- paste0(left, "...", right)
      }
    }
    # Build result conditionally excluding common_ext
    result <- character(n)
    for (j in 1:n) {
      temp <- paste0(prefix, long_labels[j], base_suffix)
      if (
        grepl("...", long_labels[j], fixed = TRUE) && nchar(base_suffix) > 0
      ) {
        result[j] <- temp
      } else {
        result[j] <- paste0(temp, if (is.null(common_ext)) "" else common_ext)
      }
    }
  } else {
    result <- files
  }

  return(result)
}

# Replicate series of each sample: the repeat of the whole experiment it
# belongs to (R1 = first repeat, R2 = second, ...). Resolved per sample, so a
# config that only covers some samples doesn't blind the fallback for the
# rest: (1) the config's Replicate value, as given; (2) the _R<n> suffix of
# the file name, as "R<n>"; (3) otherwise empty - nothing says which repeat
# the sample is, and a made-up label would suggest a series that isn't there.
#' @export
compute_replicate_labels <- function(sample_names, config = NULL) {
  labels <- replicate_suffix(sample_names)
  labels[is.na(labels)] <- ""

  if (!is.null(config) && "Replicate" %in% names(config)) {
    cfg_key <- ms_sample_base(config$Sample)
    samp_key <- ms_sample_base(sample_names)
    matched <- trimws(as.character(config$Replicate[match(samp_key, cfg_key)]))
    from_config <- !is.na(matched) & matched != ""
    labels[from_config] <- matched[from_config]
  }

  labels
}

# "R<n>" from an _R<n> suffix of a sample name (extension ignored), NA without
# one. Leading zeros are dropped, so "_R01" and "_R1" name the same series.
#' @export
replicate_suffix <- function(sample_names) {
  stem <- ms_sample_base(sample_names)
  has_suffix <- grepl("_[Rr][0-9]+$", stem)
  out <- rep(NA_character_, length(stem))
  out[has_suffix] <- paste0(
    "R",
    as.integer(sub("^.*_[Rr]([0-9]+)$", "\\1", stem[has_suffix]))
  )
  out
}

# Series labels in natural order: R2 before R10, labels without a number
# after those with one
#' @export
sort_series <- function(series) {
  series <- unique(as.character(series))
  number <- suppressWarnings(as.numeric(sub("^.*?([0-9]+)$", "\\1", series)))
  number[!grepl("[0-9]$", series)] <- NA
  series[order(sub("[0-9]+$", "", series), is.na(number), number, series)]
}
