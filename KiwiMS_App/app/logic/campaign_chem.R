# app/logic/campaign_chem.R
#
# The mass bookkeeping of covalent modification, without a cheminformatics
# toolkit.
#
# KiwiMS matches a measured peak against "protein mass + compound mass shift",
# and until now the operator typed that shift into the Compound_N_Mass column
# of the experiment config by hand, per compound, per plate. That is the single
# most error-prone number in the workflow: it is not the compound's molecular
# weight, it is the mass the protein *gains*, which differs from the molecular
# weight whenever the warhead expels a leaving group.
#
#   Michael acceptors (acrylamide, vinyl sulfone, acrylate, cyanoacrylamide)
#   add across a double bond and lose nothing:        delta = M
#   SN2 halo-acetamides lose the halide as HX:        delta = M - HX
#   Sulfonyl fluorides and fluorosulfates lose HF:    delta = M - HF
#   Epoxides, aziridines and beta-lactams ring-open:  delta = M
#
# The arithmetic checks out against the two numbers every mass spectrometrist
# knows: iodoacetamide (C2H4INO, 184.9443) minus HI (127.9123) = +57.0215, the
# canonical carbamidomethyl delta; and acrylamide (C3H5NO, 71.0371) adding
# whole = +71.0371, propionamide. Both are reproduced by the tests.
#
# Why no RDKit, no ChemmineR, no rcdk: all this needs is a molecular formula,
# and vendors ship one. Every SDF carries it, and essentially every library
# spreadsheet has a Formula or MW column. Parsing a formula is forty lines of
# R; adding a cheminformatics stack to a bundled offline installer costs
# hundreds of megabytes and, for rcdk, a Java runtime. When a library arrives
# with SMILES but no formula, the warhead is still guessed from the SMILES
# string and the operator supplies the mass -- the same position they were in
# before, for a minority of libraries, instead of a dependency for everyone.

box::use(
  rlang[`%||%`],
  stats[setNames],
)

# Monoisotopic masses of the most abundant isotope, and standard atomic
# weights, for the elements that occur in small-molecule drug matter. CODATA /
# IUPAC 2021 values, enough digits for a 50 kDa protein measured to 1 Da.
element_masses <- list(
  monoiso = c(
    H = 1.0078250319, D = 2.0141017780, C = 12.0000000000,
    N = 14.0030740052, O = 15.9949146221, F = 18.9984032000,
    Na = 22.9897692809, Mg = 23.9850417000, Si = 27.9769265327,
    P = 30.9737615100, S = 31.9720707000, Cl = 34.9688527100,
    K = 38.9637069000, Ca = 39.9625912000, Fe = 55.9349421000,
    Co = 58.9332002000, Ni = 57.9353479000, Cu = 62.9296011000,
    Zn = 63.9291466000, As = 74.9215964000, Se = 79.9165218000,
    Br = 78.9183376000, I = 126.9044680000, B = 11.0093055000,
    Li = 7.0160045000, Pt = 194.9647740000
  ),
  average = c(
    H = 1.00794, D = 2.01410, C = 12.0107,
    N = 14.0067, O = 15.9994, F = 18.9984032,
    Na = 22.98976928, Mg = 24.3050, Si = 28.0855,
    P = 30.973762, S = 32.065, Cl = 35.453,
    K = 39.0983, Ca = 40.078, Fe = 55.845,
    Co = 58.933195, Ni = 58.6934, Cu = 63.546,
    Zn = 65.38, As = 74.92160, Se = 78.96,
    Br = 79.904, I = 126.90447, B = 10.811,
    Li = 6.941, Pt = 195.084
  )
)

#' @export
known_elements <- function() {
  names(element_masses$monoiso)
}

# parse_formula(): "C9H11ClN2O2" -> c(C = 9, H = 11, Cl = 1, N = 2, O = 2) ----
#
# Handles the three things real vendor formulas do that a naive regex does not:
# nested groups with multipliers, "C6H5.HCl" style salt/hydrate notation (the
# dot-separated components are summed, because the salt is weighed with the
# compound), and a leading stoichiometric coefficient on a component
# ("C6H5NO2.2H2O"). Charges are tolerated and ignored -- "[C9H11N2O2]+" is the
# neutral formula for this purpose, because a protein adduct mass is a neutral
# mass difference.
#
# Returns NULL rather than throwing on anything it cannot read, because this
# runs over whole imported libraries where one malformed cell must not abort
# the import.
#' @export
parse_formula <- function(formula) {
  if (length(formula) != 1L || is.na(formula)) {
    return(NULL)
  }
  txt <- trimws(as.character(formula))
  if (!nzchar(txt)) {
    return(NULL)
  }

  # Strip charge notation and the brackets that usually accompany it.
  txt <- gsub("[\u2212+-]$", "", txt)
  txt <- gsub("\\^?[0-9]*[+-]\\]?$", "", txt)
  txt <- gsub("^\\[|\\]$", "", txt)
  txt <- gsub("\\s", "", txt)
  if (!nzchar(txt)) {
    return(NULL)
  }

  # Salts and hydrates: sum the components. A leading integer multiplies its
  # whole component, as in "2H2O".
  parts <- strsplit(txt, "[.\u00b7*]")[[1]]
  parts <- parts[nzchar(parts)]
  if (!length(parts)) {
    return(NULL)
  }

  total <- c()
  for (part in parts) {
    lead <- regmatches(part, regexpr("^[0-9]+", part))
    multiplier <- if (length(lead)) as.numeric(lead) else 1
    body <- sub("^[0-9]+", "", part)
    counts <- parse_formula_body(body)
    if (is.null(counts)) {
      return(NULL)
    }
    total <- add_counts(total, counts * multiplier)
  }
  total
}

# The recursive part: a formula body with optional nested groups.
parse_formula_body <- function(txt) {
  if (!nzchar(txt)) {
    return(setNames(numeric(0), character(0)))
  }
  counts <- c()
  i <- 1L
  n <- nchar(txt)

  while (i <= n) {
    ch <- substr(txt, i, i)

    if (ch %in% c("(", "[", "{")) {
      close <- matching_bracket(txt, i)
      if (is.na(close)) {
        return(NULL)
      }
      inner <- parse_formula_body(substr(txt, i + 1L, close - 1L))
      if (is.null(inner)) {
        return(NULL)
      }
      i <- close + 1L
      num <- regmatches(substr(txt, i, n), regexpr("^[0-9]+", substr(txt, i, n)))
      mult <- if (length(num)) as.numeric(num) else 1
      i <- i + if (length(num)) nchar(num) else 0L
      counts <- add_counts(counts, inner * mult)
      next
    }

    # An element: one upper-case letter, optionally one or more lower-case.
    sym <- regmatches(
      substr(txt, i, n),
      regexpr("^[A-Z][a-z]*", substr(txt, i, n))
    )
    if (!length(sym)) {
      return(NULL)
    }
    # Greedy lower-case matching would read "Cl" out of "CL" but also invent
    # "Clo" out of "Clo"; fall back to the shorter symbol when the long one is
    # not an element we know.
    if (!sym %in% known_elements() && nchar(sym) > 1L) {
      sym <- substr(sym, 1L, 1L)
    }
    if (!sym %in% known_elements()) {
      return(NULL)
    }
    i <- i + nchar(sym)

    num <- regmatches(substr(txt, i, n), regexpr("^[0-9]+", substr(txt, i, n)))
    count <- if (length(num)) as.numeric(num) else 1
    i <- i + if (length(num)) nchar(num) else 0L

    counts <- add_counts(counts, setNames(count, sym))
  }
  counts
}

matching_bracket <- function(txt, open_at) {
  openers <- c("(", "[", "{")
  closers <- c(")", "]", "}")
  depth <- 0L
  for (i in seq(open_at, nchar(txt))) {
    ch <- substr(txt, i, i)
    if (ch %in% openers) {
      depth <- depth + 1L
    } else if (ch %in% closers) {
      depth <- depth - 1L
      if (depth == 0L) {
        return(i)
      }
    }
  }
  NA_integer_
}

add_counts <- function(a, b) {
  if (!length(a)) {
    return(b)
  }
  if (!length(b)) {
    return(a)
  }
  keys <- union(names(a), names(b))
  out <- setNames(numeric(length(keys)), keys)
  out[names(a)] <- out[names(a)] + a
  out[names(b)] <- out[names(b)] + b
  out
}

# formula_mass(): monoisotopic or average mass of a formula ----
#' @export
formula_mass <- function(formula, type = c("monoiso", "average")) {
  type <- match.arg(type)
  counts <- if (is.numeric(formula)) formula else parse_formula(formula)
  if (is.null(counts) || !length(counts)) {
    return(NA_real_)
  }
  masses <- element_masses[[type]]
  if (!all(names(counts) %in% names(masses))) {
    return(NA_real_)
  }
  sum(counts * masses[names(counts)])
}

# format_formula(): element counts back to a Hill-notation string ----
# Hill order (C, then H, then the rest alphabetically) is what every vendor
# and every database prints, so a delta formula KiwiMS derives looks like one
# the operator could have looked up.
#' @export
format_formula <- function(counts) {
  if (is.null(counts) || !length(counts)) {
    return(NA_character_)
  }
  counts <- counts[counts != 0]
  if (!length(counts)) {
    return("")
  }
  syms <- names(counts)
  order_keys <- ifelse(
    syms == "C", "0", ifelse(syms == "H", "1", paste0("2", syms))
  )
  counts <- counts[order(order_keys)]
  paste0(
    names(counts),
    ifelse(counts == 1, "", formatC(counts, format = "d")),
    collapse = ""
  )
}

# The warhead catalogue ----
#
# `loss` is the neutral fragment the protein does NOT gain, as a formula; ""
# means the whole compound is added. `pattern` is matched against the
# compound's SMILES to guess the class, deliberately loosely -- a guess the
# operator confirms is worth more than a strict matcher that abstains. Order
# matters: the first match wins, so the specific patterns are listed before
# the general Michael acceptor.
#
# Reversible warheads (nitrile, aldehyde, boronic acid) are listed because an
# intact-MS experiment can still see their adduct, but the adduct they form is
# an addition product, so the delta is the whole compound except where water
# leaves (boronic acid forming a boronate ester).
warhead_catalogue <- list(
  list(
    key = "chloroacetamide", label = "Chloroacetamide", loss = "HCl",
    residues = "C", pattern = "Cl[Cc][Cc]\\(=[Oo]\\)[Nn]|[Nn]\\(?[^)]*\\)?[Cc]\\(=[Oo]\\)[Cc]Cl"
  ),
  list(
    key = "bromoacetamide", label = "Bromoacetamide", loss = "HBr",
    residues = "C", pattern = "Br[Cc][Cc]\\(=[Oo]\\)[Nn]|[Cc]\\(=[Oo]\\)[Cc]Br"
  ),
  list(
    key = "iodoacetamide", label = "Iodoacetamide", loss = "HI",
    residues = "C", pattern = "I[Cc][Cc]\\(=[Oo]\\)[Nn]|[Cc]\\(=[Oo]\\)[Cc]I"
  ),
  list(
    key = "chloromethylketone", label = "Chloromethyl ketone", loss = "HCl",
    residues = "C,H", pattern = "[Cc]\\(=[Oo]\\)[Cc]Cl"
  ),
  # Fluorosulfate before sulfonyl fluoride: an -O-SO2F also contains an SO2F,
  # so the more specific pattern has to be offered the string first. Both lose
  # HF, so a mix-up costs the label and not the mass.
  #
  # The alternatives spell out the orderings a SMILES writer actually produces
  # for the same group -- "S(=O)(=O)F" when the sulfur is reached from the
  # ring, "O=S(=O)(F)..." when it starts the string. This is the documented
  # limit of matching SMILES with a regex rather than a substructure engine.
  list(
    key = "fluorosulfate", label = "Fluorosulfate (SuFEx)", loss = "HF",
    residues = "Y,K",
    pattern = paste0(
      "[Oo]S\\(=[Oo]\\)\\(=[Oo]\\)F",
      "|F[Ss]\\(=[Oo]\\)\\(=[Oo]\\)[Oo]",
      "|[Oo]=[Ss]\\(=[Oo]\\)\\(F\\)[Oo]"
    )
  ),
  list(
    key = "sulfonyl_fluoride", label = "Sulfonyl fluoride", loss = "HF",
    residues = "Y,S,K,T,H",
    pattern = paste0(
      "S\\(=[Oo]\\)\\(=[Oo]\\)F",
      "|F[Ss]\\(=[Oo]\\)\\(?=[Oo]\\)?",
      "|[Oo]=[Ss]\\(=[Oo]\\)\\(F\\)",
      "|[Oo]=[Ss]\\(F\\)\\(=[Oo]\\)"
    )
  ),
  list(
    key = "nhs_ester", label = "NHS ester", loss = "C4H5NO3",
    residues = "K", pattern = "[Cc]\\(=[Oo]\\)[Oo][Nn]1[Cc]\\(=[Oo]\\)[Cc][Cc]1=[Oo]"
  ),
  list(
    key = "cyanoacrylamide", label = "Cyanoacrylamide (reversible)", loss = "",
    residues = "C", pattern = "[Cc]#[Nn].{0,4}[Cc]=[Cc]|[Cc]=[Cc].{0,4}[Cc]#[Nn]"
  ),
  list(
    key = "vinyl_sulfone", label = "Vinyl sulfone", loss = "",
    residues = "C", pattern = "[Cc]=[Cc]S\\(=[Oo]\\)\\(=[Oo]\\)"
  ),
  list(
    key = "epoxide", label = "Epoxide", loss = "",
    residues = "C,D,E", pattern = "[Cc]1[Cc][Oo]1|[Oo]1[Cc][Cc]1"
  ),
  list(
    key = "aziridine", label = "Aziridine", loss = "",
    residues = "C", pattern = "[Cc]1[Cc][Nn]1|[Nn]1[Cc][Cc]1"
  ),
  list(
    key = "beta_lactam", label = "Beta-lactam", loss = "",
    residues = "S,K", pattern = "[Nn]1[Cc][Cc][Cc]1=[Oo]|[Oo]=[Cc]1[Cc][Cc][Nn]1"
  ),
  list(
    key = "boronic_acid", label = "Boronic acid (reversible)", loss = "H2O",
    residues = "S,T,K", pattern = "B\\([Oo]\\)[Oo]"
  ),
  list(
    key = "nitrile", label = "Nitrile (reversible)", loss = "",
    residues = "C,S", pattern = "[Cc]#[Nn]"
  ),
  list(
    key = "aldehyde", label = "Aldehyde (reversible)", loss = "",
    residues = "C,K", pattern = "[Cc][Cc]?=[Oo]$|[Cc][Hh]=[Oo]"
  ),
  list(
    key = "acrylamide", label = "Acrylamide", loss = "",
    residues = "C", pattern = "[Cc]=[Cc][Cc]\\(=[Oo]\\)[Nn]|[Nn][Cc]\\(=[Oo]\\)[Cc]=[Cc]"
  ),
  list(
    key = "michael_acceptor", label = "Michael acceptor (other)", loss = "",
    residues = "C", pattern = "[Cc]=[Cc][Cc]\\(=[Oo]\\)"
  ),
  list(
    key = "other", label = "Other / addition", loss = "",
    residues = "", pattern = NA_character_
  ),
  list(
    key = "none", label = "Non-covalent / unknown", loss = NA_character_,
    residues = "", pattern = NA_character_
  )
)

#' @export
warhead_keys <- function() {
  vapply(warhead_catalogue, function(w) w$key, character(1L))
}

# warhead_choices(): named vector for a selectInput ----
#' @export
warhead_choices <- function() {
  setNames(
    warhead_keys(),
    vapply(warhead_catalogue, function(w) w$label, character(1L))
  )
}

#' @export
warhead_entry <- function(key) {
  if (length(key) != 1L || is.na(key)) {
    return(NULL)
  }
  hit <- Filter(function(w) identical(w$key, key), warhead_catalogue)
  if (!length(hit)) NULL else hit[[1]]
}

# warhead_loss_formula(): the neutral fragment a warhead class expels ----
#' @export
warhead_loss_formula <- function(key) {
  entry <- warhead_entry(key)
  if (is.null(entry)) {
    return(NA_character_)
  }
  entry$loss
}

# guess_warhead(): classify an electrophile from its SMILES ----
#
# A regex over SMILES is not substructure matching: it cannot see through ring
# closures or alternative atom orderings, so it will miss warheads written in
# an unusual order. That is accepted. The alternative -- a real SMARTS matcher
# -- means shipping RDKit, and the result here is a *suggestion* the operator
# confirms in the compound table, where a wrong guess costs one click.
# Returns NA when nothing matches, which the UI shows as "please choose".
#' @export
guess_warhead <- function(smiles) {
  if (length(smiles) != 1L || is.na(smiles) || !nzchar(trimws(smiles))) {
    return(NA_character_)
  }
  txt <- trimws(smiles)
  for (w in warhead_catalogue) {
    if (is.na(w$pattern)) {
      next
    }
    if (grepl(w$pattern, txt, perl = TRUE)) {
      return(w$key)
    }
  }
  NA_character_
}

# compound_delta_mass(): the mass the protein gains on modification ----
#
# The one function the rest of KiwiMS cares about. Given a formula and a
# warhead class it returns the monoisotopic and average delta, and the delta's
# own formula, which is what a reviewer checks.
#
# `formula` may be NULL when the library had only a molecular weight, in which
# case `mw_monoiso` is used and the loss is subtracted numerically -- less
# satisfying, because there is no delta formula to show, but still correct.
#' @export
compound_delta_mass <- function(
  formula = NULL,
  warhead = "other",
  mw_monoiso = NA_real_,
  mw_avg = NA_real_
) {
  loss <- warhead_loss_formula(warhead)
  empty <- list(
    delta_formula = NA_character_,
    delta_monoiso = NA_real_,
    delta_avg = NA_real_
  )

  # A warhead that forms no covalent bond has no adduct to predict.
  if (length(loss) != 1L || is.na(loss)) {
    return(empty)
  }

  # `formula` is either the vendor's string or the element counts a caller has
  # already parsed -- annotate_compounds() parses once per row and passes the
  # counts on, so re-parsing here would both waste the work and (because
  # parse_formula() rejects a numeric vector) quietly drop back to the
  # weight-only path with no delta formula to show.
  counts <- if (is.null(formula)) {
    NULL
  } else if (is.numeric(formula)) {
    formula
  } else {
    parse_formula(formula)
  }

  if (!is.null(counts) && length(counts)) {
    lost <- if (nzchar(loss)) parse_formula(loss) else NULL
    if (nzchar(loss) && is.null(lost)) {
      return(empty)
    }
    delta <- if (is.null(lost)) counts else add_counts(counts, -lost)

    # A compound whose formula cannot cover its own leaving group was
    # mis-classified: subtracting would invent negative atoms and a delta that
    # is quietly wrong. Refuse instead, so the operator sees the mismatch.
    if (any(delta < 0)) {
      return(empty)
    }

    return(list(
      delta_formula = format_formula(delta),
      delta_monoiso = formula_mass(delta, "monoiso"),
      delta_avg = formula_mass(delta, "average")
    ))
  }

  # No formula: fall back to the weights the library supplied.
  loss_mono <- if (nzchar(loss)) formula_mass(loss, "monoiso") else 0
  loss_avg <- if (nzchar(loss)) formula_mass(loss, "average") else 0
  list(
    delta_formula = NA_character_,
    delta_monoiso = if (is.na(mw_monoiso)) NA_real_ else mw_monoiso - loss_mono,
    delta_avg = if (is.na(mw_avg)) NA_real_ else mw_avg - loss_avg
  )
}

# annotate_compounds(): fill formula-derived columns over a whole library ----
#
# Runs once at import over a data frame that already has the vendor's columns,
# and fills in whatever it can: monoisotopic and average weight from the
# formula, a warhead guess from the SMILES where the vendor did not say, and
# the delta mass from both. Columns the caller already filled are left alone,
# so a library that ships its own warhead annotation keeps it.
#' @export
annotate_compounds <- function(df) {
  if (!nrow(df)) {
    return(df)
  }
  ensure <- function(name, value) {
    if (is.null(df[[name]])) df[[name]] <- value
    df
  }
  df <- ensure("formula", NA_character_)
  df <- ensure("smiles", NA_character_)
  df <- ensure("warhead", NA_character_)
  df <- ensure("mw_monoiso", NA_real_)
  df <- ensure("mw_avg", NA_real_)

  n <- nrow(df)
  warhead_source <- rep(NA_character_, n)
  delta_formula <- rep(NA_character_, n)
  delta_monoiso <- rep(NA_real_, n)
  delta_avg <- rep(NA_real_, n)

  for (i in seq_len(n)) {
    counts <- parse_formula(df$formula[i])

    if (!is.null(counts)) {
      if (is.na(df$mw_monoiso[i])) {
        df$mw_monoiso[i] <- formula_mass(counts, "monoiso")
      }
      if (is.na(df$mw_avg[i])) {
        df$mw_avg[i] <- formula_mass(counts, "average")
      }
    }

    wh <- df$warhead[i]
    if (is.na(wh) || !nzchar(trimws(wh %||% ""))) {
      wh <- guess_warhead(df$smiles[i])
      warhead_source[i] <- if (is.na(wh)) NA_character_ else "inferred"
      df$warhead[i] <- wh
    } else {
      warhead_source[i] <- "declared"
    }

    if (!is.na(df$warhead[i])) {
      d <- compound_delta_mass(
        formula = if (is.null(counts)) NULL else counts,
        warhead = df$warhead[i],
        mw_monoiso = df$mw_monoiso[i],
        mw_avg = df$mw_avg[i]
      )
      delta_formula[i] <- d$delta_formula
      delta_monoiso[i] <- d$delta_monoiso
      delta_avg[i] <- d$delta_avg
    }
  }

  df$warhead_source <- warhead_source
  df$delta_formula <- delta_formula
  df$delta_mass_monoiso <- delta_monoiso
  df$delta_mass_avg <- delta_avg
  df$delta_source <- ifelse(
    is.na(delta_monoiso),
    NA_character_,
    ifelse(is.na(delta_formula), "weight", "formula")
  )
  df
}
