# Structure files for a campaign's targets.
#
# A campaign carries its target's structure with it: the bytes live in the
# campaign file rather than behind a path into somebody's Downloads folder,
# so the campaign still draws its protein after it moves to another machine.
# This module is the bridge between those bytes and the viewer -- it checks
# an upload, reads one back as text, and turns a set of residue classes into
# an NGL selection string.
#
# Nothing here reaches the network. KiwiMS ships as an offline desktop app,
# so an upload is the only way a structure enters a campaign: there is no
# fetch from RCSB, and the viewer is handed file contents rather than an
# accession code, which is what would trigger one.

box::use(
  stats[setNames],
)

box::use(
  app / logic / campaign_db[campaign_query],
)

# The text formats NGL parses that a protein campaign plausibly has to hand.
# Binary formats (.mmtf, .bcif) are deliberately absent: the viewer refuses
# them outright, and they would have to survive a round trip through the
# campaign file to get there.
STRUCTURE_FORMATS <- c("pdb", "ent", "cif", "mmcif", "mcif")

# A structure is embedded in the page when it is drawn, so an outsized
# upload is paid for on every view. 20 MB is far above any single protein
# and far below a problem.
MAX_STRUCTURE_BYTES <- 20L * 1024L * 1024L

# Residue classes a covalent warhead can reach, as the three-letter names
# NGL selects by. The set matches record_sequence_residues(): what the
# campaign lists as a candidate site is exactly what the viewer can show.
RESIDUE_NAMES <- c(C = "CYS", K = "LYS", S = "SER", Y = "TYR",
                   T = "THR", H = "HIS")

RESIDUE_LABELS <- c("Cysteine", "Lysine", "Serine", "Tyrosine",
                    "Threonine", "Histidine")

# structure_formats(): the extensions a structure may carry ----
#' @export
structure_formats <- function() {
  STRUCTURE_FORMATS
}

# structure_accept(): the same list, as a file input wants it ----
#' @export
structure_accept <- function() {
  paste0(".", STRUCTURE_FORMATS)
}

# structure_format(): the format a file name implies, or NA ----
#' @export
structure_format <- function(name) {
  name <- as.character(name)
  if (length(name) != 1L || is.na(name)) {
    return(NA_character_)
  }
  ext <- tolower(tools::file_ext(name))
  if (!nzchar(ext) || !ext %in% STRUCTURE_FORMATS) {
    return(NA_character_)
  }
  ext
}

# structure_to_text(): stored bytes -> text NGL can be handed ----
#
# Two things happen here that both have to happen everywhere bytes become
# text, which is why it is one function rather than two copies.
#
# iconv() rather than a bare rawToChar(): structures written by modelling
# software carry a Latin-1 byte in an author or REMARK line often enough to
# matter, and declaring those bytes UTF-8 produces a string that grepl()
# refuses to match -- so a file full of ATOM records was rejected with "No
# atom records in that file." Substituting a space rather than dropping the
# byte keeps PDB's fixed columns aligned, and guarantees the text that
# reaches the widget survives JSON serialisation.
structure_to_text <- function(bytes) {
  iconv(rawToChar(as.raw(bytes)), from = "UTF-8", to = "UTF-8", sub = " ")
}

# has_coordinates(): does this text actually carry atoms? ----
#
# Deliberately lenient. The point is to catch the wrong file -- a sequence,
# a spreadsheet, a PDF renamed .pdb -- not to validate the format, which is
# NGL's job and which it does better.
#
# Lenient, but not to the point of accepting a record keyword with no record
# after it. A file whose whole content is "HETATM" matched the old pattern,
# and NGLVieweR reads a short string with no newline as a PDB accession:
# NGLVieweR("HETATM") builds rcsb://HETATM.pdb and the widget goes to the
# network. Requiring the rest of the record keeps that file out, and
# structure_text()'s caller keeps anything already stored out as well.
has_coordinates <- function(text, format) {
  if (format %in% c("pdb", "ent")) {
    return(grepl("(^|\n)(ATOM|HETATM)[ 0-9]", text))
  }
  grepl("_atom_site", text, fixed = TRUE)
}

# read_structure_upload(): check an uploaded structure, return its bytes ----
#
# The checks live here rather than in the view because a blank viewer is a
# terrible error message. By the time NGL reports "no atoms" the target has
# already been saved; refusing the file while the dialog is still open, and
# saying which part of it is wrong, costs the operator one correction
# instead of a delete and a retry.
#' @export
read_structure_upload <- function(datapath, name) {
  fmt <- structure_format(name)
  if (is.na(fmt)) {
    stop(
      sprintf(
        "A structure file must be one of: %s.",
        paste(structure_accept(), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  size <- file.info(datapath)$size
  if (!isTRUE(is.finite(size)) || size <= 0) {
    stop("That structure file is empty.", call. = FALSE)
  }
  if (size > MAX_STRUCTURE_BYTES) {
    stop(
      sprintf(
        "That structure is %.1f MB; the limit is %.0f MB.",
        size / 1024^2, MAX_STRUCTURE_BYTES / 1024^2
      ),
      call. = FALSE
    )
  }

  bytes <- readBin(datapath, "raw", size)
  # A NUL byte means the file is not the text format its name claims, and
  # rawToChar() would fail on it a few lines further down anyway.
  if (any(bytes == as.raw(0))) {
    stop("That file is binary, not a text structure file.", call. = FALSE)
  }

  text <- structure_to_text(bytes)
  if (!has_coordinates(text, fmt)) {
    stop("No atom records in that file.", call. = FALSE)
  }

  list(
    bytes = bytes,
    format = fmt,
    source = basename(as.character(name)),
    text = text
  )
}

# structure_targets(): the targets that carry a structure ----
#
# LENGTH() rather than the column: this runs on every refresh, and the point
# is to learn what can be drawn without dragging every structure out of the
# database to find out.
#' @export
structure_targets <- function(path) {
  campaign_query(
    path,
    "SELECT target_id, name, structure_format AS format,
            LENGTH(structure) AS bytes
       FROM target
      WHERE structure IS NOT NULL AND LENGTH(structure) > 0
      ORDER BY role, name"
  )
}

# structure_text(): one target's structure, in the form the viewer takes ----
#
# The viewer is handed file contents, never a path and never an accession.
# A path would not survive the campaign moving machines; an accession would
# make NGL fetch from RCSB, which an offline app cannot do. Contents plus a
# named format is the one call shape that stays local.
#' @export
structure_text <- function(path, target_id) {
  row <- campaign_query(
    path,
    "SELECT name, structure_format, structure
       FROM target WHERE target_id = ?",
    params = list(as.integer(target_id))
  )
  if (!nrow(row)) {
    return(NULL)
  }

  bytes <- row$structure[[1]]
  # add_target() stores raw(0) when no file was given, so "has a structure"
  # is a question about length -- never about NULL, never about NA.
  if (!length(bytes)) {
    return(NULL)
  }

  text <- structure_to_text(bytes)
  fmt <- as.character(row$structure_format[[1]])
  if (is.na(fmt) || !nzchar(fmt)) {
    fmt <- "pdb"
  }
  # Two elements, never one. NGLVieweR dispatches on the string it is given:
  # a single short string with no newline is read as a PDB accession and
  # turned into rcsb://<it>.pdb, which sends the widget to the network --
  # the one thing this module exists to prevent. A character vector of
  # length > 1 is always joined and treated as file contents, whatever the
  # bytes happen to be, so the empty second element is what makes the
  # offline guarantee hold for anything already stored in a campaign.
  list(name = row$name[[1]], format = tolower(fmt), text = c(text, ""))
}

# residue_choices(): the residue classes offered for highlighting ----
#' @export
residue_choices <- function() {
  setNames(names(RESIDUE_NAMES), RESIDUE_LABELS)
}

# residue_selection(): residue classes -> an NGL selection string ----
#
# Selection is by residue name, never by position, and that is the whole
# point. The campaign numbers residues by where they fall in the sequence it
# was given; a structure numbers them however its author chose, and the two
# agree only by luck -- a construct with a cleaved tag disagrees by a
# constant, a structure with disordered loops disagrees unevenly. Asking NGL
# for "every cysteine" is a question about chemistry, which both sides
# answer the same way, and it is the question a covalent campaign is
# actually asking.
#' @export
residue_selection <- function(classes) {
  codes <- intersect(toupper(as.character(classes)), names(RESIDUE_NAMES))
  if (!length(codes)) {
    return("none")
  }
  paste(unname(RESIDUE_NAMES[codes]), collapse = " or ")
}

# representation_choices(): how the protein can be drawn ----
#
# NGL offers two dozen representations; these are the ones that say
# something a covalent campaign cares about -- the fold, the surface a
# compound has to approach, and the side chains a warhead has to reach.
#' @export
representation_choices <- function() {
  c(
    "Cartoon" = "cartoon",
    "Surface" = "surface",
    "Ball and stick" = "ball+stick",
    "Licorice" = "licorice",
    "Spacefill" = "spacefill",
    "Ribbon" = "ribbon",
    "Backbone" = "backbone",
    "Trace" = "trace"
  )
}

# color_choices(): how the drawing is coloured ----
#' @export
color_choices <- function() {
  c(
    "By chain" = "chainname",
    "By secondary structure" = "sstruc",
    "By residue index" = "residueindex",
    "By element" = "element",
    "By hydrophobicity" = "hydrophobicity",
    "By B-factor" = "bfactor"
  )
}

# The three-letter names that stand for a residue in a sequence. MSE is in
# the list because selenomethionine is how a large share of crystal
# structures spell methionine; dropping it would cost the match every M the
# structure has, which is the difference between a confident offset and a
# guess on a small construct.
AA3 <- c(
  ALA = "A", ARG = "R", ASN = "N", ASP = "D", CYS = "C",
  GLN = "Q", GLU = "E", GLY = "G", HIS = "H", ILE = "I",
  LEU = "L", LYS = "K", MET = "M", PHE = "F", PRO = "P",
  SER = "S", THR = "T", TRP = "W", TYR = "Y", VAL = "V",
  MSE = "M"
)

residue_frame <- function(chain, resno, aa) {
  df <- data.frame(
    chain = as.character(chain),
    resno = as.integer(resno),
    aa = as.character(aa),
    stringsAsFactors = FALSE
  )
  df[!is.na(df$resno) & nzchar(df$aa), , drop = FALSE]
}

empty_residues <- function() {
  residue_frame(character(), integer(), character())
}

# One CA per residue is the whole point: it is the one atom every amino acid
# has exactly once, so counting CAs counts residues without a grouping pass.
# Alternate conformations and insertion codes are dropped rather than
# resolved -- an alternate is the same residue twice, and a residue behind
# an insertion code is by definition one the author could not fit into a
# constant offset, so it has no vote to cast.
pdb_residues <- function(lines) {
  stop_at <- which(startsWith(lines, "ENDMDL"))
  if (length(stop_at)) {
    lines <- lines[seq_len(stop_at[1] - 1L)]
  }
  lines <- lines[nchar(lines) >= 27L &
                   (startsWith(lines, "ATOM  ") | startsWith(lines, "HETATM"))]
  if (!length(lines)) {
    return(empty_residues())
  }

  lines <- lines[trimws(substr(lines, 13, 16)) == "CA" &
                   substr(lines, 17, 17) %in% c(" ", "A") &
                   substr(lines, 27, 27) == " "]
  res3 <- trimws(substr(lines, 18, 20))
  ok <- res3 %in% names(AA3)
  residue_frame(
    chain = trimws(substr(lines[ok], 22, 22)),
    resno = suppressWarnings(as.integer(substr(lines[ok], 23, 26))),
    aa = unname(AA3[res3[ok]])
  )
}

# mmCIF names its columns instead of counting them, so the loop header is
# read first and the fields are looked up by name. auth_* before label_*:
# the author numbering is the one printed in papers, shown by the viewer and
# typed into a selection, and it is the numbering an offset has to explain.
cif_residues <- function(lines) {
  lines <- trimws(lines)
  first <- which(startsWith(lines, "_atom_site."))
  if (!length(first)) {
    return(empty_residues())
  }
  first <- first[1]
  n <- 0L
  while (first + n <= length(lines) &&
           startsWith(lines[first + n], "_atom_site.")) {
    n <- n + 1L
  }
  columns <- sub("^_atom_site\\.", "", lines[seq(first, length.out = n)])

  from <- first + n
  to <- from
  while (to <= length(lines) && nzchar(lines[to]) &&
           !startsWith(lines[to], "#") && !startsWith(lines[to], "_") &&
           !startsWith(lines[to], "loop_") && !startsWith(lines[to], "data_")) {
    to <- to + 1L
  }
  if (to <= from) {
    return(empty_residues())
  }

  # A row whose field count does not match the header wrapped onto a second
  # line, which atom_site rows effectively never do. Dropping those costs
  # nothing and keeps the columns aligned for every row that is kept.
  parts <- strsplit(lines[seq(from, to - 1L)], "[ \t]+")
  parts <- parts[lengths(parts) == length(columns)]
  if (!length(parts)) {
    return(empty_residues())
  }

  pick <- function(...) {
    found <- match(c(...), columns)
    found[!is.na(found)][1]
  }
  field <- function(j) {
    if (is.na(j)) {
      return(rep("", length(parts)))
    }
    gsub("^['\"]|['\"]$", "", vapply(parts, function(p) p[[j]], ""))
  }

  at <- c(
    atom = pick("label_atom_id", "auth_atom_id"),
    comp = pick("label_comp_id", "auth_comp_id"),
    chain = pick("auth_asym_id", "label_asym_id"),
    seq = pick("auth_seq_id", "label_seq_id")
  )
  if (anyNA(at)) {
    return(empty_residues())
  }

  model <- field(pick("pdbx_PDB_model_num"))
  keep <- field(at[["atom"]]) == "CA" &
    field(pick("label_alt_id")) %in% c(".", "?", "", "A") &
    field(pick("pdbx_PDB_ins_code")) %in% c(".", "?", "") &
    model == model[1]

  res3 <- field(at[["comp"]])
  keep <- keep & res3 %in% names(AA3)
  residue_frame(
    chain = field(at[["chain"]])[keep],
    resno = suppressWarnings(as.integer(field(at[["seq"]])[keep])),
    aa = unname(AA3[res3[keep]])
  )
}

# structure_residues(): the residues a structure actually contains ----
#
# Chain, the author's residue number and the one-letter code, one row per
# residue, in file order. This is the observed half of the numbering
# question: what the structure says it has, before anything is matched to
# the sequence the campaign was given.
#' @export
structure_residues <- function(text, format = "pdb") {
  text <- paste(as.character(text), collapse = "\n")
  lines <- strsplit(text, "\r?\n")[[1]]
  out <- if (tolower(format) %in% c("pdb", "ent")) {
    pdb_residues(lines)
  } else {
    cif_residues(lines)
  }
  out[!duplicated(out[c("chain", "resno")]), , drop = FALSE]
}

# sequence_offset(): how a structure's numbering relates to the sequence ----
#
# The campaign numbers a residue by where it falls in the sequence it was
# given. A structure numbers it however its author chose, and the two agree
# only by luck: a cleaved expression tag shifts every number by a constant,
# a construct that starts at the catalytic domain shifts it by more, and a
# disordered loop punches a hole in the numbering without moving the
# constant at all.
#
# So the offset is found by vote rather than by alignment. Every observed
# residue proposes resno - position for each place its own letter appears in
# the sequence, and the offset the most residues agree on wins. A gap costs
# the vote only the residues it swallowed; a point mutation costs one. That
# is what a gapped alignment would cost too, and this needs no alignment
# library -- which matters, because KiwiMS ships none and will not grow a
# dependency to subtract one number from another.
#
# One row per chain. A complex numbers its chains independently, and a
# campaign that asked for one offset across all of them would get a number
# that is wrong for every chain but one.
#
# agreement is reported rather than acted on. Below roughly 0.9 the
# structure is not the sequence -- a different isoform, the wrong accession,
# a homologue -- and that is a judgement for whoever is reading, not for a
# threshold buried here.
#' @export
sequence_offset <- function(residues, sequence) {
  empty <- data.frame(
    chain = character(), offset = integer(), matched = integer(),
    observed = integer(), agreement = numeric(), stringsAsFactors = FALSE
  )
  chars <- toupper(gsub("[^A-Za-z]", "", paste(as.character(sequence),
                                               collapse = "")))
  if (!nzchar(chars) || !nrow(residues)) {
    return(empty)
  }
  chars <- strsplit(chars, "")[[1]]
  where <- split(seq_along(chars), chars)

  found <- lapply(split(residues, residues$chain), function(df) {
    votes <- unlist(
      Map(function(n, a) n - where[[a]], df$resno, df$aa),
      use.names = FALSE
    )
    if (!length(votes)) {
      return(NULL)
    }
    # table() orders numeric names by value, so a tie resolves to the
    # smallest offset rather than to whichever residue happened to be read
    # first -- the same file gives the same answer every time.
    tally <- table(votes)
    best <- which.max(tally)
    data.frame(
      chain = df$chain[1],
      offset = as.integer(names(tally)[best]),
      matched = as.integer(tally[best]),
      observed = nrow(df),
      agreement = as.numeric(tally[best]) / nrow(df),
      stringsAsFactors = FALSE
    )
  })

  found <- do.call(rbind, found)
  if (is.null(found)) empty else found[order(found$chain), , drop = FALSE]
}
