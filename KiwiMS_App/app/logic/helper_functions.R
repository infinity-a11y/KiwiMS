# app/logic/helper_functions.R

box::use(
  bslib[tooltip],
  ggplot2,
  grid[gpar, grid.text, unit],
  minpack.lm[nlsLM],
  openxlsx[
    addStyle,
    addWorksheet,
    createStyle,
    createWorkbook,
    freezePane,
    saveWorkbook,
    setColWidths,
    writeData
  ],
  shiny[actionButton, icon, span, tags],
  stringr[str_split_fixed],
)

box::use(
  app / logic / conversion_constants[run_limits],
  app / logic / ui_components[status_line],
)

#' @export
get_kiwims_version <- function(
  path = "resources/version.txt"
) {
  # resources/version.txt is the single source of truth for the app version.
  # Parse it as key=value so the caller is not tied to the line order, and so
  # extra keys can be added later without breaking anything.
  lines <- readLines(path, warn = FALSE)
  lines <- lines[nzchar(trimws(lines))]

  keys <- trimws(sub("=.*$", "", lines))
  values <- trimws(sub("^[^=]*=", "", lines))
  names(values) <- keys

  # Expose the keys under the short names the app has always used.
  c(
    version = unname(values["version"]),
    date = unname(values["release_date"]),
    url = unname(values["zip_url"])
  )
}

# New version of length which can handle NA's
length2 <- function(x, na_rm = FALSE) {
  if (na_rm) sum(!is.na(x)) else length(x)
}

#' @export
summarySE <- function(
  data = NULL,
  measurevar,
  groupvars = NULL,
  na.rm = FALSE,
  conf.interval = .95,
  .drop = TRUE
) {
  # This does the summary. For each group's data frame, return a vector with
  # N, mean, and sd
  fun <- function(xx, col) {
    c(
      N = length2(xx[[col]], na_rm = na.rm),
      mean = mean(xx[[col]], na.rm = na.rm),
      sd = stats::sd(xx[[col]], na.rm = na.rm)
    )
  }

  # One row per combination of groupvars present in the data, in sorted
  # order, with N, mean and sd of measurevar
  groups <- if (length(groupvars)) {
    split(data, data[groupvars], drop = .drop, sep = "\r")
  } else {
    list(data)
  }
  datac <- do.call(rbind, lapply(groups, function(g) {
    cbind(
      g[1, groupvars, drop = FALSE],
      as.data.frame(as.list(fun(g, measurevar)))
    )
  }))
  if (length(groupvars)) {
    datac <- datac[do.call(order, unname(as.list(datac[groupvars]))), , drop = FALSE]
  }
  rownames(datac) <- NULL
  # The mean under the measured variable's own name
  names(datac)[names(datac) == "mean"] <- measurevar
  datac$se <- datac$sd / sqrt(datac$N) # Calculate standard error of the mean
  ciMult <- stats::qt(conf.interval / 2 + .5, datac$N - 1)
  datac$ci <- datac$se * ciMult

  return(datac)
}

#' @export
kobs_matrix <- function(kobs_input, units, tmp_dir) {
  unit_str <- gsub(" ", "", units)
  kobs_matrix <- NULL

  kobs_valid_conc <- kobs_input[which(kobs_input$concentration_plot != 0), ]

  for (sample in unique(kobs_valid_conc$sample_conc)) {
    subset <- kobs_input[which(kobs_input$sample_conc == sample), ]
    subset_dummy <- subset
    subset_dummy$Binding <- 0.0
    subset_dummy$time_plot <- 0
    subset_dummy$Well <- "XX"
    subset <- rbind(subset, subset_dummy)
    nonlin_mod <- nlsLM(
      formula = as.numeric(Binding) ~
        100 *
        (v /
          kobs *
          (1 -
            exp(
              -kobs * as.numeric(time_plot)
            ))),
      start = c(v = 1, kobs = 0.001),
      data = subset
    )

    kobs_matrix <- rbind(
      kobs_matrix,
      data.frame(
        sample_conc = sample,
        kobs = summary(nonlin_mod)$parameters[2, 1]
      )
    )
  }

  kobs_matrix$predict_kinact <- 0
  kobs_matrix$sample <- str_split_fixed(kobs_matrix$sample_conc, "_", 2)[, 1]
  kobs_matrix$conc <- as.numeric(
    str_split_fixed(kobs_matrix$sample_conc, "_", 2)[, 2]
  )
  colnames(kobs_matrix)[1] <- "sampleID"
  write.table(
    kobs_matrix,
    file = paste0(tmp_dir, "/kobs_matrix_", unit_str, ".txt"),
    sep = "\t",
    col.names = TRUE,
    row.names = FALSE,
    quote = FALSE
  )
  # maditr function maditr::dcast() not compatible with project due to license incompatibilities (GPL-2 only)
  # kobs_matrix_final <- dcast(
  #   kobs_matrix,
  #   formula = sample ~ conc,
  #   value.var = "kobs"
  # )
  replace_colnames <- paste0(
    "concentration ",
    colnames(kobs_matrix_final)[2:ncol(kobs_matrix_final)]
  )

  if (units == "M - seconds") {
    colnames(kobs_matrix_final)[2:ncol(kobs_matrix_final)] <- paste0(
      replace_colnames,
      "M"
    )
  } else {
    colnames(kobs_matrix_final)[2:ncol(kobs_matrix_final)] <- paste0(
      replace_colnames,
      "uM"
    )
  }

  write.table(
    kobs_matrix_final,
    file = paste0(tmp_dir, "/kobs_table_", unit_str, ".tab"),
    sep = "\t",
    quote = FALSE,
    col.names = TRUE,
    row.names = FALSE
  )

  return(kobs_matrix)
}

#' @export
kobs_modelled <- function(kobs_input) {
  modelled_values <- NULL
  fitted_values <- NULL

  kobs_valid_conc <- kobs_input[which(kobs_input$concentration_plot != 0), ]

  for (sample in unique(kobs_valid_conc$sample_conc)) {
    subset <- kobs_input[which(kobs_input$sample_conc == sample), ]
    subset_dummy <- subset
    subset_dummy$Binding <- 0.0
    subset_dummy$time_plot <- 0
    subset_dummy$Well <- "XX"
    subset <- rbind(subset, subset_dummy)

    nonlin_mod <- nlsLM(
      formula = as.numeric(Binding) ~
        100 *
        (v /
          kobs *
          (1 -
            exp(
              -kobs * as.numeric(time_plot)
            ))),
      start = c(v = 1, kobs = 0.001),
      data = subset
    )

    fitted_values <- rbind(
      fitted_values,
      data.frame(sample.name = sample, summary(nonlin_mod)$parameters)
    )
    modelled_values <- rbind(
      modelled_values,
      data.frame(
        sample_conc = sample,
        time = seq(
          0,
          max(kobs_input$time_plot),
          1
        ),
        value = predict(
          nonlin_mod,
          data.frame(
            time_plot = seq(
              0,
              max(kobs_input$time_plot),
              1
            )
          )
        )
      )
    )
  }

  modelled_values$conc <- str_split_fixed(modelled_values$sample_conc, "_", 2)[,
    2
  ]
  modelled_values$compound <- str_split_fixed(
    modelled_values$sample_conc,
    "_",
    2
  )[, 1]

  return(modelled_values)
}

#' @export
make_kinact_matrix <- function(kobs, units, tmp_dir) {
  kobs_matrix_predict <- NULL
  kinact_matrix <- NULL
  unit_str <- gsub(" ", "", units)

  if (units == "M - seconds") {
    start_values <- c(kinact = 0.001, KI = 0.000001)
  } else {
    start_values <- c(kinact = 1000, KI = 10)
  }

  for (sample in unique(kobs$sample)) {
    subset <- kobs[which(kobs$sample == sample), ]
    subset_dummy <- subset[1, ]
    subset_dummy$kobs <- 0
    subset_dummy$conc <- 0
    subset <- rbind(subset, subset_dummy)
    subset <- subset[order(subset$conc), ]

    # fix subotopimal workaround
    if (any(subset$kobs > 1)) {
      subset <- subset[-which(subset$kobs > 1), ]
    }

    nonlin_mod2 <- minpack.lm::nlsLM(
      formula = kobs ~ (kinact * conc) / (KI + conc),
      data = subset,
      start = start_values
    )

    kinact_matrix <- rbind(
      kinact_matrix,
      data.frame(
        sample = sample,
        KI = summary(nonlin_mod2)$parameters[2, 1],
        Kinact = summary(nonlin_mod2)$parameters[1, 1]
      )
    )
  }

  kinact_matrix$KI <- kinact_matrix$KI
  kinact_matrix$Kinact_KI <- kinact_matrix$Kinact / kinact_matrix$KI
  write.table(
    kinact_matrix,
    file = paste0(tmp_dir, "/KI_table_", unit_str, ".tab"),
    sep = "\t",
    quote = FALSE,
    col.names = TRUE,
    row.names = FALSE
  )

  return(kinact_matrix)
}

#' @export
modelled_kobs <- function(kobs, kobs_input, units, tmp_dir) {
  kobs_matrix_predict <- NULL
  kinact_matrix <- NULL

  if (units == "M - seconds") {
    start_values <- c(kinact = 0.001, KI = 0.000001)
    steps <- 0.000001
  } else {
    start_values <- c(kinact = 1000, KI = 10)
    steps <- 1
  }

  for (sample in unique(kobs$sample)) {
    subset <- kobs[which(kobs$sample == sample), ]
    subset_dummy <- subset[1, ]
    subset_dummy$kobs <- 0
    subset_dummy$conc <- 0
    subset <- rbind(subset, subset_dummy)
    subset <- subset[order(subset$conc), ]

    #dirty hack (needs to be fixed)
    if (any(subset$kobs > 1)) {
      subset <- subset[-which(subset$kobs > 1), ]
    }

    nonlin_mod2 <- nlsLM(
      formula = kobs ~ (kinact * conc) / (KI + conc),
      data = subset,
      start = start_values
    )

    kobs_matrix_predict <- rbind(
      kobs_matrix_predict,
      data.frame(
        sample = sample,
        conc = seq(0, max(kobs_input$concentration_plot), steps),
        value = predict(
          nonlin_mod2,
          data.frame(
            conc = seq(0, max(kobs_input$concentration_plot), steps)
          )
        )
      )
    )

    #print(kobs_matrix_predict)
  }

  return(kobs_matrix_predict)
}

#' @export
make_kobs_plots <- function(
  kobs_input,
  modelled_values_kobs,
  sele_sample,
  units
) {
  subset_kobs <- kobs_input[which(kobs_input$compound == sele_sample), ]
  subset_kobs_se <- summarySE(
    subset_kobs,
    measurevar = "Binding",
    groupvars = c("time_plot", "concentration"),
    na.rm = TRUE
  )
  subset_kobs_modelled <- modelled_values_kobs[
    which(
      modelled_values_kobs$compound == sele_sample
    ),
  ]

  if (units == "M - seconds") {
    concentration_numbers <- sort(
      unique(as.numeric(as.character(gsub(
        "M",
        "",
        subset_kobs_se$concentration
      ))))
    )
    subset_kobs_se$labels <- factor(
      subset_kobs_se$concentration,
      levels = paste0(concentration_numbers, "M")
    )
    xlab_new <- "time [s]"
    breaks_adjust <- seq(0, 21600, 3600)
  } else {
    concentration_numbers <- sort(
      unique(as.numeric(as.character(gsub(
        "uM",
        "",
        subset_kobs_se$concentration
      ))))
    )
    subset_kobs_se$labels <- factor(
      gsub("uM", "\U003BCM", subset_kobs_se$concentration),
      levels = paste0(concentration_numbers, "\U003BCM")
    )
    xlab_new <- "time [min]"
    breaks_adjust <- seq(0, 360, 60)
  }

  p <- ggplot2$ggplot(
    data = subset_kobs_se,
    ggplot2$aes(x = time_plot, y = Binding, group = labels)
  ) +
    ggplot2$geom_point(ggplot2$aes(shape = labels)) +
    ggplot2$geom_line(
      data = subset_kobs_modelled,
      ggplot2$aes(x = time, y = value, group = conc)
    ) +
    ggplot2$geom_errorbar(
      ggplot2$aes(ymin = Binding - se, ymax = Binding + se),
      colour = "black",
      width = 5
    ) +
    ggplot2$ylab("relative Binding [%]") +
    ggplot2$xlab(xlab_new) +
    ggplot2$ggtitle(sele_sample) +
    ggplot2$expand_limits(y = 0) +
    ggplot2$scale_x_continuous(breaks = breaks_adjust) +
    ggplot2$theme_classic(base_size = 13) +
    ggplot2$theme(
      legend.position = "bottom",
      legend.title = ggplot2$element_blank()
    )

  return(p)
}

#' @export
make_kobs_plots_png <- function(
  kobs_input,
  modelled_values_kobs,
  sele_sample,
  units,
  tmp_dir
) {
  unit_str <- gsub(" ", "", units)
  kobs_input <- kobs_input[which(kobs_input$compound != "protein"), ]

  for (sele_sample in unique(kobs_input$compound)) {
    subset_kobs <- kobs_input[which(kobs_input$compound == sele_sample), ]
    subset_kobs_se <- na.omit(
      summarySE(
        subset_kobs,
        measurevar = "Binding",
        groupvars = c("time_plot", "concentration")
      )
    )
    subset_kobs_modelled <- modelled_values_kobs[
      which(
        modelled_values_kobs$compound == sele_sample
      ),
    ]

    if (units == "M - seconds") {
      concentration_numbers <- sort(
        unique(as.numeric(as.character(gsub(
          "M",
          "",
          subset_kobs_se$concentration
        ))))
      )
      subset_kobs_se$labels <- factor(
        subset_kobs_se$concentration,
        levels = paste0(concentration_numbers, "M")
      )
      xlab_new <- "time [s]"
      breaks_adjust <- seq(0, 21600, 3600)
    } else {
      concentration_numbers <- sort(
        unique(as.numeric(as.character(gsub(
          "uM",
          "",
          subset_kobs_se$concentration
        ))))
      )
      subset_kobs_se$labels <- factor(
        gsub("uM", "\U003BCM", subset_kobs_se$concentration),
        levels = paste0(concentration_numbers, "\U003BCM")
      )
      xlab_new <- "time [min]"
      breaks_adjust <- seq(0, 360, 60)
    }

    p <- ggplot2$ggplot(
      data = subset_kobs_se,
      ggplot2$aes(x = time_plot, y = Binding, group = labels)
    ) +
      ggplot2$geom_point(ggplot2$aes(shape = labels)) +
      ggplot2$geom_line(
        data = subset_kobs_modelled,
        ggplot2$aes(x = time, y = value, group = conc)
      ) +
      ggplot2$geom_errorbar(
        ggplot2$aes(
          ymin = Binding - se,
          ymax = Binding + se
        ),
        colour = "black",
        width = 5
      ) +
      ggplot2$ylab("relative Binding [%]") +
      ggplot2$xlab(xlab_new) +
      ggplot2$ggtitle(sele_sample) +
      ggplot2$expand_limits(y = 0) +
      ggplot2$scale_x_continuous(breaks = breaks_adjust) +
      ggplot2$theme_classic(base_size = 13) +
      ggplot2$theme(
        legend.position = "bottom",
        legend.title = ggplot2$element_blank()
      )

    png(
      file = paste0(tmp_dir, "/plots/Kobs_", sele_sample, unit_str, ".png"),
      bg = "transparent",
      width = 12,
      height = 9,
      units = "cm",
      res = 600,
      pointsize = 12
    )
    print(p)
    dev.off()
  }
}

#' @export
make_KI_plots <- function(
  kobs,
  kobs_matrix_predict,
  kinact_matrix,
  sele_sample,
  units
) {
  subset_kinact <- kobs[which(kobs$sample == sele_sample), ]
  subset_kinact_modelled <- kobs_matrix_predict[
    which(
      kobs_matrix_predict$sample == sele_sample
    ),
  ]

  if (units == "M - seconds") {
    xlab_new <- ~ paste("conc. [M]")
    ylab_new <- ~ paste("k obs [s"^-1, "]")
  } else {
    xlab_new <- ~ paste("conc. [\U003BCM]")
    ylab_new <- ~ paste("k obs [min"^-1, "]")
  }

  if (nrow(subset_kinact_modelled) > 0) {
    q <- ggplot2$ggplot(data = subset_kinact, ggplot2$aes(x = conc, y = kobs)) +
      ggplot2$geom_point() +
      ggplot2$geom_line(
        data = subset_kinact_modelled,
        ggplot2$aes(x = conc, y = value, color = "black")
      ) +
      ggplot2$theme_classic(base_size = 13) +
      ggplot2$labs(x = xlab_new, y = ylab_new) +
      ggplot2$ggtitle(sele_sample) +
      ggplot2$scale_color_manual(values = "black") +
      ggplot2$theme(
        legend.position = "none",
        plot.margin = unit(c(1, 1, 2, 1), "cm")
      )
  } else {
    q <- ggplot2$ggplot(data = subset_kinact, ggplot2$aes(x = conc, y = kobs)) +
      ggplot2$geom_point() +
      ggplot2$theme_classic(base_size = 13) +
      ggplot2$labs(x = xlab_new, y = ylab_new) +
      ggplot2$ggtitle(sele_sample) +
      ggplot2$scale_color_manual(values = "black") +
      ggplot2$theme(
        legend.position = "none",
        plot.margin = unit(c(1, 1, 2, 1), "cm")
      )
  }

  return(q)
}

#' @export
make_KI_plots_png <- function(
  kobs,
  kobs_matrix_predict,
  kinact_matrix,
  sele_sample,
  units,
  tmp_dir
) {
  unit_str <- gsub(" ", "", units)
  kobs <- kobs[which(kobs$sample != "protein"), ]

  for (sele_sample in unique(kobs$sample)) {
    subset_kinact <- kobs[which(kobs$sample == sele_sample), ]
    subset_kinact_modelled <- kobs_matrix_predict[
      which(
        kobs_matrix_predict$sample == sele_sample
      ),
    ]

    if (units == "M - seconds") {
      xlab_new <- ~ paste("conc. [M]")
      ylab_new <- ~ paste("k obs [s"^-1, "]")
    } else {
      xlab_new <- ~ paste("conc. [\U003BCM]")
      ylab_new <- ~ paste("k obs [min"^-1, "]")
    }

    if (nrow(subset_kinact_modelled) > 0) {
      q <- ggplot2$ggplot(
        data = subset_kinact,
        ggplot2$aes(x = conc, y = kobs)
      ) +
        ggplot2$geom_point() +
        ggplot2$geom_line(
          data = subset_kinact_modelled,
          ggplot2$aes(x = conc, y = value, color = "black")
        ) +
        ggplot2$theme_classic(base_size = 13) +
        ggplot2$labs(x = xlab_new, y = ylab_new) +
        ggplot2$ggtitle(sele_sample) +
        ggplot2$scale_color_manual(values = "black") +
        ggplot2$theme(
          legend.position = "none",
          plot.margin = unit(c(1, 1, 2, 1), "cm")
        )
    } else {
      q <- ggplot2$ggplot(
        data = subset_kinact,
        ggplot2$aes(x = conc, y = kobs)
      ) +
        ggplot2$geom_point() +
        ggplot2$theme_classic(base_size = 13) +
        ggplot2$labs(x = xlab_new, y = ylab_new) +
        ggplot2$ggtitle(sele_sample) +
        ggplot2$scale_color_manual(values = "black") +
        ggplot2$theme(
          legend.position = "none",
          plot.margin = unit(c(1, 1, 2, 1), "cm")
        )
    }

    png(
      file = paste0(tmp_dir, "/plots/KI_", sele_sample, unit_str, ".png"),
      bg = "transparent",
      width = 13,
      height = 10,
      units = "cm",
      res = 600,
      pointsize = 12
    )
    print(q)
    if (units == "M - seconds") {
      Kinact <- round(
        kinact_matrix[which(kinact_matrix$sample == sele_sample), "Kinact"],
        4
      )
      KI <- round(
        kinact_matrix[which(kinact_matrix$sample == sele_sample), "KI"],
        8
      )

      grid.text(
        substitute(
          K[inact] == a * "s"^-1 * "       " ~ K[i] == b * "M",
          list(b = KI, a = Kinact)
        ),
        x = unit(.2, "npc"),
        y = unit(.1, "npc"),
        just = c("left", "bottom"),
        gp = gpar(fontface = "bold", fontsize = 13, col = "black")
      )
    } else {
      Kinact <- round(
        kinact_matrix[which(kinact_matrix$sample == sele_sample), "Kinact"],
        2
      )
      KI <- round(
        kinact_matrix[which(kinact_matrix$sample == sele_sample), "KI"],
        4
      )

      grid.text(
        substitute(
          K[inact] == a * "min"^-1 * "       " ~ K[i] == b * ~ mu * "M",
          list(b = KI, a = Kinact)
        ),
        x = unit(.2, "npc"),
        y = unit(.1, "npc"),
        just = c("left", "bottom"),
        gp = gpar(fontface = "bold", fontsize = 13, col = "black")
      )
    }

    dev.off()
  }
}

# ---- Experiment config helpers ----

# The rows offered as a starting point in the upload dialog. One definition
# for both downloads so the .csv and the .xlsx cannot drift apart.
#' @export
example_config <- function() {
  data.frame(
    Sample = c("sample_1", "sample_2", "sample_3"),
    Replicate = c("R1", "R1", "R2"),
    Protein = c("RACA", "RACA", "RACA"),
    Protein_Mass = c("50122", "50122", "50122"),
    Well = c("A1", "A2", "A3"),
    Compound_Concentration = c(100, 200, 100),
    Concentration_Unit = c("nM", "nM", "nM"),
    Incubation_Time = c(120, 120, 60),
    Time_Unit = c("s", "s", "s"),
    Compound_1 = c("Cmp1", "Cmp1", "Cmp2"),
    Compound_2 = c("Cmp2", "Cmp2", "Cmp3"),
    Compound_3 = c("Cmp3", "Cmp3", "Cmp4"),
    Compound_4 = c("Cmp4", "Cmp4", "Cmp5"),
    Compound_5 = c("Cmp5", "Cmp5", "Cmp6"),
    Compound_1_Mass = c("133", "133", "287/133"),
    stringsAsFactors = FALSE
  )
}

# Excel does not open a .csv as a table: it has to be split by delimiter and
# every column retyped by hand, and whether the decimal separator survives
# depends on the locale. The workbook ships the same rows already typed --
# the two numeric columns as numbers, every other column as text, so Well
# "A1" and the unit symbols stay the strings validate_config() expects even
# after the user edits a cell.
#' @export
write_example_config_xlsx <- function(file) {
  df <- example_config()
  numeric_cols <- which(
    names(df) %in% c("Compound_Concentration", "Incubation_Time")
  )
  text_cols <- setdiff(seq_along(df), numeric_cols)
  # Cover every row a config may hold, not just the example rows: cells the
  # user fills in later must be text too, or Excel turns "12-3" into a date
  # and drops the leading zero from "001". +1: the header occupies row 1.
  rows <- seq_len(run_limits$max_samples) + 1

  wb <- createWorkbook()
  addWorksheet(wb, "Config")
  writeData(
    wb,
    1,
    df,
    headerStyle = createStyle(textDecoration = "bold")
  )
  addStyle(
    wb,
    1,
    createStyle(numFmt = "@"),
    rows = rows,
    cols = text_cols,
    gridExpand = TRUE
  )
  setColWidths(wb, 1, seq_along(df), widths = "auto")
  freezePane(wb, 1, firstRow = TRUE)
  saveWorkbook(wb, file, overwrite = TRUE)
}

#' @export
read_config_file <- function(path, ext) {
  if (ext == "xlsx") {
    # sep.names = " ": column names as typed ("Sample ID"), as read.csv(
    # check.names = FALSE) and the earlier readxl reader keep them
    return(openxlsx::read.xlsx(path, sep.names = " "))
  }

  # Excel on Windows commonly saves CSVs in the system codepage (e.g.
  # Windows-1252) rather than UTF-8, so bytes like the micro sign are not
  # valid UTF-8 continuation sequences on their own. read.csv() errors out
  # ("invalid multibyte string") on such files instead of just reading them,
  # so detect that up front and re-decode as Latin-1/CP1252 before parsing.
  raw <- readBin(path, "raw", file.info(path)$size)
  txt <- rawToChar(raw, multiple = FALSE)
  if (validUTF8(txt)) {
    Encoding(txt) <- "UTF-8"
  } else {
    Encoding(txt) <- "latin1"
    txt <- enc2utf8(txt)
  }

  first_line <- strsplit(txt, "\r?\n")[[1]][1]
  sep <- if (grepl(";", first_line)) ";" else ","
  utils::read.csv(text = txt, sep = sep, stringsAsFactors = FALSE)
}

#' @export
normalize_colnames <- function(df) {
  nms <- trimws(names(df))
  nms <- gsub("\\s+", "_", nms)
  nms <- gsub("_+", "_", nms)
  names(df) <- nms
  df
}

# Excel and most keyboards produce the micro sign (U+00B5) for "µ", not
# the Greek mu (U+03BC) that config_unit_choices matches against — the two
# render identically, so real-world uploads were silently rejected as
# "unknown unit". Normalize both unit columns before validation so the rest
# of the app only ever sees the Greek mu.
#' @export
normalize_config_units <- function(df) {
  for (col in c("Concentration_Unit", "Time_Unit")) {
    if (col %in% names(df)) {
      df[[col]] <- canonical_unit(df[[col]], col)
    }
  }
  for (col in names(config_value_columns)) {
    df <- adopt_cell_units(df, col, config_value_columns[[col]])
  }
  df
}

# Optional config columns naming the unit of the numeric column they belong to.
#' @export
config_unit_choices <- list(
  Concentration_Unit = c("M", "mM", "μM", "nM", "pM"),
  Time_Unit = c("s", "min")
)

# The numeric column each unit column belongs to.
config_value_columns <- c(
  Compound_Concentration = "Concentration_Unit",
  Incubation_Time = "Time_Unit"
)

# Unit spellings accepted inside a value cell ("10 uM"), mapped to the
# canonical symbol. Lab notebooks and Excel write micromolar as uM, µM or μM
# and hours as h/hr/hour, none of which the unit pickers offer.
config_unit_synonyms <- list(
  Concentration_Unit = c(
    "M" = "M",
    "mM" = "mM",
    "uM" = "μM",
    "μM" = "μM",
    "nM" = "nM",
    "pM" = "pM"
  ),
  Time_Unit = c(
    "s" = "s",
    "sec" = "s",
    "secs" = "s",
    "second" = "s",
    "seconds" = "s",
    "min" = "min",
    "mins" = "min",
    "minute" = "min",
    "minutes" = "min",
    "h" = "h",
    "hr" = "h",
    "hrs" = "h",
    "hour" = "h",
    "hours" = "h"
  )
)

# The same spellings are accepted in the unit column itself, so "uM" or "hrs"
# typed there is read exactly like "10 uM" in a value cell. Anything that is
# not a known spelling is left untouched for validate_config() to report.
canonical_unit <- function(x, unit_col) {
  txt <- gsub("µ", "μ", trimws(as.character(x)))
  syn <- config_unit_synonyms[[unit_col]]
  hit <- syn[match(tolower(txt), tolower(names(syn)))]
  ifelse(is.na(hit), as.character(x), unname(hit))
}

# Factor to the base of each column (molar, seconds) — only used to put a
# column written in mixed units onto one scale. "h" is recognised in a cell
# but is not a unit the app offers, so it is always converted to minutes.
config_unit_factors <- list(
  Concentration_Unit = c(
    "M" = 1,
    "mM" = 1e-3,
    "μM" = 1e-6,
    "nM" = 1e-9,
    "pM" = 1e-12
  ),
  Time_Unit = c("s" = 1, "min" = 60, "h" = 3600)
)

# Splits "10 uM" into the number and the canonical unit; a bare "10" yields
# NA as its unit. Returns NULL when a non-empty cell is neither, so the caller
# can leave the column alone and let validate_config() report it.
parse_value_unit <- function(x, unit_col) {
  txt <- trimws(as.character(x))
  empty <- is.na(txt) | txt == ""
  value <- rep(NA_real_, length(txt))
  unit <- rep(NA_character_, length(txt))

  syn <- config_unit_synonyms[[unit_col]]
  pattern <- "^([-+]?[0-9]*\\.?[0-9]+(?:[eE][-+]?[0-9]+)?)\\s*([A-Za-zµμ]*)$"
  for (i in which(!empty)) {
    m <- regmatches(txt[i], regexec(pattern, txt[i]))[[1]]
    if (length(m) != 3) {
      return(NULL)
    }
    value[i] <- as.numeric(m[2])
    sym <- gsub("µ", "μ", m[3])
    if (nzchar(sym)) {
      hit <- syn[match(tolower(sym), tolower(names(syn)))]
      if (is.na(hit)) {
        return(NULL)
      }
      unit[i] <- unname(hit)
    }
  }
  list(value = value, unit = unit)
}

# Reads the unit out of the value cells of `value_col` and moves it into
# `unit_col`, leaving the bare number behind. Opt-in by construction: a column
# of plain numbers, or one this cannot read, is returned untouched, so the
# explicit unit column (or the unit picker) still decides. An explicitly
# declared unit is never overwritten — the cells are converted to it instead.
adopt_cell_units <- function(df, value_col, unit_col) {
  if (!value_col %in% names(df)) {
    return(df)
  }
  parsed <- parse_value_unit(df[[value_col]], unit_col)
  if (is.null(parsed)) {
    return(df)
  }

  allowed <- config_unit_choices[[unit_col]]
  factors <- config_unit_factors[[unit_col]]

  declared <- NULL
  if (unit_col %in% names(df)) {
    vals <- trimws(as.character(df[[unit_col]]))
    vals <- unique(vals[!is.na(vals) & vals != ""])
    if (length(vals) > 0) {
      # Anything but one known declared unit is the user's problem to see, not
      # ours to silently fix
      if (length(vals) != 1 || !vals %in% names(factors)) {
        return(df)
      }
      declared <- vals
    }
  }

  # Nothing to adopt: plain numbers under a unit the picker already offers
  if (all(is.na(parsed$unit)) && (is.null(declared) || declared %in% allowed)) {
    return(df)
  }

  target <- declared
  if (is.null(target)) {
    seen <- parsed$unit[!is.na(parsed$unit)]
    target <- names(sort(table(seen), decreasing = TRUE))[1]
  }
  # Hours have no picker entry; express them in the coarsest unit offered
  if (!target %in% allowed) {
    target <- allowed[which.max(factors[allowed])]
  }

  # A cell without a unit is taken to be in the declared unit, or in the
  # target unit when the config declares none
  from <- ifelse(is.na(parsed$unit), if (is.null(declared)) target else declared, parsed$unit)
  df[[value_col]] <- unname(parsed$value * factors[from] / factors[target])
  df[[unit_col]] <- ifelse(is.na(parsed$value), NA_character_, target)
  df
}

#' @export
validate_config <- function(df) {
  issues <- character()
  required_cols <- c("Sample", "Protein")
  numeric_cols <- c("Compound_Concentration", "Incubation_Time")
  compound_pattern <- "^Compound_\\d+$"

  missing_req <- setdiff(required_cols, names(df))
  if (length(missing_req) > 0) {
    issues <- c(issues, paste("Missing required columns:", paste(missing_req, collapse = ", ")))
  }

  compound_cols <- grep(compound_pattern, names(df), value = TRUE)
  if (length(compound_cols) == 0) {
    issues <- c(issues, "No compound columns found (Compound_1 \u2013 Compound_5); at least one required.")
  } else {
    dup_rows <- which(apply(df[compound_cols], 1, function(row) {
      vals <- row[!is.na(row) & trimws(as.character(row)) != ""]
      anyDuplicated(vals) > 0
    }))
    if (length(dup_rows) > 0) {
      issues <- c(issues, paste0("Duplicate compound names in row(s): ", paste(dup_rows, collapse = ", "), "."))
    }
  }

  for (col in required_cols) {
    if (col %in% names(df)) {
      bad <- is.na(df[[col]]) | trimws(as.character(df[[col]])) == ""
      if (any(bad)) {
        issues <- c(issues, paste0("'", col, "': ", sum(bad), " missing value(s)."))
      }
    }
  }

  if ("Sample" %in% names(df)) {
    dups <- df[["Sample"]][duplicated(df[["Sample"]])]
    if (length(dups) > 0) {
      issues <- c(issues, paste0("'Sample': duplicate value(s): ", paste(unique(dups), collapse = ", "), "."))
    }
  }

  if ("Well" %in% names(df)) {
    empty <- is.na(df[["Well"]]) | trimws(as.character(df[["Well"]])) == ""
    if (any(empty) && !all(empty)) {
      issues <- c(issues, paste0("'Well': must be all filled or all empty (", sum(empty), " missing)."))
    } else {
      non_empty <- trimws(as.character(df[["Well"]][!empty]))
      invalid <- !grepl("^[A-Pa-p](1[0-9]|2[0-4]|[1-9])$", non_empty)
      if (any(invalid)) {
        issues <- c(issues, paste0("'Well': invalid well ID (valid range A1\u2013P24): ", paste(non_empty[invalid], collapse = ", "), "."))
      }
    }
  }

  for (col in numeric_cols) {
    if (col %in% names(df)) {
      vals <- df[[col]]
      empty <- is.na(vals) | trimws(as.character(vals)) == ""
      if (any(empty) && !all(empty)) {
        issues <- c(issues, paste0("'", col, "': must be all filled or all empty (", sum(empty), " missing)."))
      } else {
        non_empty <- vals[!empty]
        if (length(non_empty) > 0) {
          converted <- suppressWarnings(as.numeric(as.character(non_empty)))
          if (any(is.na(converted))) {
            issues <- c(issues, paste0("'", col, "' contains non-numeric values."))
          }
        }
      }
    }
  }

  # Optional mass columns: the protein's mass(es) and the mass shift(s) of
  # each compound, so the declaration tables can be filled from the config.
  # A cell may list several values ("50000/50120") for a protein with more
  # than one proteoform, or a compound that binds with and without its
  # leaving group.
  for (col in intersect(config_mass_columns(df), names(df))) {
    vals <- trimws(as.character(df[[col]]))
    vals <- vals[!is.na(vals) & vals != ""]
    masses <- suppressWarnings(unlist(lapply(vals, split_mass_cell)))
    if (length(masses) > 0 && any(is.na(masses) | masses <= 0)) {
      issues <- c(issues, paste0(
        "'", col, "': masses must be positive numbers",
        " (several per cell separated by '/')."
      ))
    }
  }

  # Concentration/time are plain numbers, so the config may name the unit they
  # were measured in. One value for the whole file — a config mixing units in
  # one column would silently misscale the kinetics.
  for (col in names(config_unit_choices)) {
    if (!col %in% names(df)) {
      next
    }
    vals <- trimws(as.character(df[[col]]))
    vals <- vals[!is.na(vals) & vals != ""]
    if (length(vals) == 0) {
      next
    }
    allowed <- config_unit_choices[[col]]
    if (length(unique(vals)) > 1) {
      issues <- c(issues, paste0(
        "'", col, "': must be the same for every row (found ",
        paste(unique(vals), collapse = ", "), ")."
      ))
    } else if (!unique(vals) %in% allowed) {
      issues <- c(issues, paste0(
        "'", col, "': unknown unit '", unique(vals), "' (allowed: ",
        paste(allowed, collapse = ", "), ")."
      ))
    }
  }

  # Hard caps of a run (see run_limits): the samples, and the replicate
  # series named in the Replicate column (optional free text, partial fill
  # allowed; one value per complete repeat of the experiment, e.g. R1, R2)
  if (nrow(df) > run_limits$max_samples) {
    issues <- c(issues, paste0(
      "At most ", run_limits$max_samples, " samples per config (",
      nrow(df), " rows)."
    ))
  }
  if ("Replicate" %in% names(df)) {
    reps <- trimws(as.character(df[["Replicate"]]))
    reps <- unique(reps[!is.na(reps) & reps != ""])
    if (length(reps) > run_limits$max_series) {
      issues <- c(issues, paste0(
        "'Replicate': at most ", run_limits$max_series,
        " replicate series (", length(reps), " found: ",
        paste(utils::head(reps, 8), collapse = ", "),
        if (length(reps) > 8) ", ..." else "", ")."
      ))
    }
  }

  issues
}

# Pulls the declared units out of a confirmed config, as
# list(conc = <symbol or NULL>, time = <symbol or NULL>).
#' @export
config_units <- function(cfg) {
  pick <- function(col) {
    if (is.null(cfg) || !col %in% names(cfg)) {
      return(NULL)
    }
    vals <- trimws(as.character(cfg[[col]]))
    vals <- unique(vals[!is.na(vals) & vals != ""])
    if (length(vals) != 1 || !vals %in% config_unit_choices[[col]]) {
      return(NULL)
    }
    vals
  }
  list(conc = pick("Concentration_Unit"), time = pick("Time_Unit"))
}

# ---- Config mass columns and magic fill ----

# The optional mass columns a config may carry: one for the protein, one per
# compound slot.
#' @export
config_mass_columns <- function(df = NULL) {
  cols <- c("Protein_Mass", paste0("Compound_", 1:5, "_Mass"))
  if (is.null(df)) cols else intersect(cols, names(df))
}

# One mass cell to a numeric vector. Several masses may share a cell,
# separated by / or | — not by ;, which is the CSV separator Excel writes.
split_mass_cell <- function(x) {
  parts <- trimws(unlist(strsplit(trimws(as.character(x)), "[/|]")))
  parts <- parts[!is.na(parts) & nzchar(parts)]
  suppressWarnings(as.numeric(parts))
}

# Name -> masses, collected from one name column and its mass column. A name
# appearing in several rows takes the union of the masses given for it, so a
# config that spells the same protein out per sample does not lose a
# proteoform that only one row names.
collect_config_masses <- function(df, name_col, mass_col) {
  out <- list()
  if (!all(c(name_col, mass_col) %in% names(df))) {
    return(out)
  }
  names_v <- trimws(as.character(df[[name_col]]))
  for (i in seq_len(nrow(df))) {
    nm <- names_v[i]
    if (is.na(nm) || !nzchar(nm)) {
      next
    }
    masses <- split_mass_cell(df[[mass_col]][i])
    masses <- masses[!is.na(masses) & masses > 0]
    if (length(masses) == 0) {
      next
    }
    out[[nm]] <- sort(unique(c(out[[nm]], masses)))
  }
  out
}

# The protein and compound declarations a config carries, as
# list(Protein = list(name = masses), Compound = list(name = shifts)).
#' @export
config_declarations <- function(cfg) {
  if (is.null(cfg) || !is.data.frame(cfg) || nrow(cfg) == 0) {
    return(list(Protein = list(), Compound = list()))
  }
  compounds <- list()
  for (j in 1:5) {
    found <- collect_config_masses(
      cfg,
      paste0("Compound_", j),
      paste0("Compound_", j, "_Mass")
    )
    for (nm in names(found)) {
      compounds[[nm]] <- sort(unique(c(compounds[[nm]], found[[nm]])))
    }
  }
  list(
    Protein = collect_config_masses(cfg, "Protein", "Protein_Mass"),
    Compound = compounds
  )
}

# Fills a declaration table (Protein/Compound + Mass 1 - Mass 9) from
# `decls`. Additive only: a name already in the table is left exactly as the
# user has it, so nothing typed is ever clobbered. Returns the table and the
# names that were added.
#' @export
fill_declaration_table <- function(tbl, decls, type) {
  if (length(decls) == 0) {
    return(list(table = tbl, filled = character(0)))
  }
  present <- trimws(as.character(tbl[[type]]))
  todo <- setdiff(names(decls), present[!is.na(present) & nzchar(present)])
  if (length(todo) == 0) {
    return(list(table = tbl, filled = character(0)))
  }

  mass_cols <- grep("^Mass ", names(tbl), value = TRUE)
  free <- which(is.na(present) | !nzchar(present))
  for (nm in todo) {
    if (length(free) == 0) {
      tbl[nrow(tbl) + 1, ] <- NA
      free <- nrow(tbl)
    }
    row <- free[1]
    free <- free[-1]
    tbl[[type]][row] <- nm
    masses <- utils::head(decls[[nm]], length(mass_cols))
    for (k in seq_along(masses)) {
      tbl[[mass_cols[k]]][row] <- masses[k]
    }
  }
  list(table = tbl, filled = todo)
}

# Fills the empty cells of the sample table `tbl` with those of `config`, the
# same table with the values of the config. The compounds of a row belong
# together: with one that the config does not have there, the others stay as
# they are. Returns the table and the filled columns.
#' @export
fill_sample_cells <- function(tbl, config) {
  empty <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
  compounds <- intersect(paste("Compound", 1:5), names(tbl))
  differs <- rep(FALSE, nrow(tbl))
  for (col in compounds) {
    differs <- differs |
      !empty(tbl[[col]]) &
        trimws(as.character(tbl[[col]])) != as.character(config[[col]])
  }
  filled <- character(0)
  for (col in intersect(c("Protein", compounds, "Concentration", "Time"), names(tbl))) {
    rows <- empty(tbl[[col]]) & !empty(config[[col]])
    if (col %in% compounds) {
      rows <- rows & !differs
    }
    if (any(rows)) {
      tbl[[col]][rows] <- config[[col]][rows]
      filled <- c(filled, col)
    }
  }
  list(table = tbl, filled = filled)
}

# The toast of Magic Fill: what is left to do first, then what was done.
# `todo` has the hints of each table that could not be saved, by its name, and
# `done` the lines on what was filled; `check` marks a hint on a contradiction.
# NULL when there is nothing to report.
#' @export
magic_fill_toast <- function(
  todo = list(),
  done = character(0),
  saved = character(0),
  check = FALSE
) {
  if (length(saved)) {
    done <- c(done, paste("Saved:", paste(saved, collapse = ", ")))
  }
  if (!length(todo) && !length(done)) {
    return(NULL)
  }
  hints <- unlist(lapply(names(todo), function(tab) {
    paste0(if (length(todo) > 1) paste0(tab, ": "), todo[[tab]])
  }))
  list(
    title = if (length(todo)) {
      paste(sub(", ([^,]+)$", " and \\1", toString(names(todo))), "not saved yet")
    } else {
      "Magic Fill complete"
    },
    text = paste(
      c(hints, if (length(hints) && length(done)) "", done),
      collapse = "\n"
    ),
    type = if (check) "warning" else if (length(todo)) "info" else "success"
  )
}

# Samples of the table `tbl` whose protein or compounds are others than in
# `config`, the same table with the values of the config. The order of the
# compounds does not matter, and what the config leaves out is no difference.
#' @export
config_mismatches <- function(tbl, config) {
  names_of <- function(x, i, cols) {
    x <- trimws(as.character(unlist(x[i, cols])))
    unique(x[!is.na(x) & nzchar(x)])
  }
  compounds <- intersect(paste("Compound", 1:5), names(tbl))
  differs <- vapply(
    seq_len(nrow(tbl)),
    function(i) {
      length(setdiff(
        names_of(config, i, "Protein"), names_of(tbl, i, "Protein")
      )) > 0 ||
        length(setdiff(
          names_of(config, i, compounds), names_of(tbl, i, compounds)
        )) > 0
    },
    logical(1)
  )
  as.character(tbl$Sample[differs])
}

# Padding of the deconvolution mass range around the species a config
# describes: wide enough that a modification or adduct the config does not
# name still lands inside, narrow enough to stay a useful constraint.
config_mass_range_pad <- 0.1

# Low/high deconvolution mass bounds implied by a config's masses, or NULL
# when it carries none. The high bound is the heaviest complex looked for, as
# the Mass Range help describes it: the protein plus `max_multiples` of every
# compound named in the same row.
#' @export
config_mass_range <- function(cfg, max_multiples = 1) {
  decls <- config_declarations(cfg)
  if (length(decls$Protein) == 0) {
    return(NULL)
  }
  prot <- unlist(decls$Protein, use.names = FALSE)

  shift <- 0
  if (length(decls$Compound) > 0) {
    per_row <- vapply(
      seq_len(nrow(cfg)),
      function(i) {
        row_names <- unlist(lapply(
          intersect(paste0("Compound_", 1:5), names(cfg)),
          function(col) trimws(as.character(cfg[[col]][i]))
        ))
        row_names <- row_names[row_names %in% names(decls$Compound)]
        sum(vapply(row_names, function(nm) max(decls$Compound[[nm]]), 0))
      },
      0
    )
    shift <- max(per_row, 0) * max(1, max_multiples)
  }

  low <- min(prot) * (1 - config_mass_range_pad)
  high <- (max(prot) + shift) * (1 + config_mass_range_pad)
  list(low = max(1, floor(low / 100) * 100), high = ceiling(high / 100) * 100)
}

# Declared names that occur in `sample_name` as a whole token, i.e. bounded by
# a non-alphanumeric character or by the ends of the name. Identical match
# only, deliberately: a half-matched protein quietly written into the sample
# table is worse than an empty cell the user fills in.
#' @export
match_declared_in_sample <- function(sample_name, declared) {
  declared <- trimws(as.character(declared))
  declared <- unique(declared[!is.na(declared) & nzchar(declared)])
  if (length(declared) == 0 || is.na(sample_name)) {
    return(character(0))
  }
  hit <- vapply(
    declared,
    function(d) {
      grepl(
        paste0("(^|[^[:alnum:]])\\Q", d, "\\E($|[^[:alnum:]])"),
        sample_name,
        perl = TRUE
      )
    },
    logical(1)
  )
  hits <- declared[hit]
  if (length(hits) < 2) {
    return(hits)
  }
  # "P2" and "P2-11" both match "RACA+P2-11": keep only the longest, the one
  # the sample name actually spells out. Compare positions, not strings — a
  # name spelling out two different declared species ("RAC_RACA_1") must keep
  # both hits so the caller sees it as ambiguous and leaves the cell empty.
  spans <- lapply(hits, function(h) {
    m <- gregexpr(
      paste0("(?<![[:alnum:]])\\Q", h, "\\E(?![[:alnum:]])"),
      sample_name,
      perl = TRUE
    )[[1]]
    if (m[1] == -1) list() else Map(function(s, l) c(s, s + l - 1), m, attr(m, "match.length"))
  })
  covered <- function(i) {
    others <- unlist(spans[nchar(hits) > nchar(hits[i])], recursive = FALSE)
    length(spans[[i]]) > 0 && all(vapply(spans[[i]], function(sp) {
      any(vapply(others, function(o) o[1] <= sp[1] && o[2] >= sp[2], logical(1)))
    }, logical(1)))
  }
  hits[!vapply(seq_along(hits), covered, logical(1))]
}

# State of the experiment config; `body` are the details, joined in one line.
# Tags, not pasted HTML: the body quotes the file it reports on (names, wells,
# units, the file name), which shiny escapes this way.
#' @export
config_badge <- function(type, label, body = NULL) {
  status_line(type, tags$b(label), paste(body, collapse = " \u00b7 "))
}

# Experiment config glyph — the same icon everywhere the config appears so it
# is recognisable across modules. `apply = TRUE` adds a wand badge meaning
# "apply the config to the samples table".
#' @export
config_icon <- function(apply = FALSE) {
  if (!apply) {
    return(icon("table-list"))
  }
  span(
    class = "config-icon--apply",
    icon("table-list"),
    icon("wand-magic-sparkles", class = "config-icon-badge")
  )
}

# Opens the experiment configuration, from the sidebar of both modules
#' @export
config_button <- function(ns) {
  tooltip(
    actionButton(
      ns("open_config_btn"),
      "Configuration",
      icon = config_icon(),
      class = "w-100"
    ),
    paste(
      "A table of all samples with their protein, compounds and conditions,",
      "used to select the samples, set the mass range and fill the declaration",
      "tables."
    ),
    placement = "top"
  )
}
