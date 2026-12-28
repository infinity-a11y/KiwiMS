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
  app / logic / campaign_db[campaign_query, with_campaign_tx],
  app / logic / palette[categorical_colors],
)

box::use(
  DBI[dbExecute],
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

# residue_codes(): the one-letter codes, in the order they are offered ----
#' @export
residue_codes <- function() {
  names(RESIDUE_NAMES)
}

# residue_label(): a code as it is shown to an operator ----
#' @export
residue_label <- function(code) {
  hit <- match(toupper(as.character(code)), names(RESIDUE_NAMES))
  ifelse(is.na(hit), as.character(code), RESIDUE_LABELS[hit])
}

# residue_colors(): one fixed colour per residue class ----
#
# Taken from the app's categorical palette rather than picked here, so a
# cysteine is the same blue as the first series of every plot and keeps that
# identity in a light or a dark export. The first six categorical colours are
# the ones palette.R guarantees stay apart from each other under deuteranopia
# and protanopia as well, which is exactly the number of classes there are --
# so the set needs no thinning and no second opinion.
#
# Fixed by class, never by position in the selection: a structure drawn with
# cysteine and lysine ticked and one drawn with lysine alone have to give
# lysine the same colour, or the two pictures cannot be compared.
#' @export
residue_colors <- function(theme = "light") {
  setNames(
    categorical_colors(length(RESIDUE_NAMES), theme),
    names(RESIDUE_NAMES)
  )
}

# residue_sele(): the NGL selection for ONE residue class ----
#
# The per-class twin of residue_selection(). One representation per class is
# what lets each carry its own colour; a single combined selection can only
# be one colour, which is what the viewer did before.
#' @export
residue_sele <- function(code) {
  code <- toupper(as.character(code))
  if (length(code) != 1L || is.na(code) || !code %in% names(RESIDUE_NAMES)) {
    return("none")
  }
  unname(RESIDUE_NAMES[code])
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

# A single table of atoms is what both of this module's structural questions
# are asked of: which residues are present, and -- for anything that has to
# measure a side chain -- where they are. One parser rather than two, so the
# two answers can never disagree about which model, which conformation or
# which chain naming they were reading.
atom_frame <- function(record, name, alt, res3, chain, resno, icode,
                       x, y, z, element) {
  element <- toupper(trimws(element))
  # A file written without the element column is common enough to handle
  # rather than reject: PDB right-justifies the element into the first two
  # of the four atom-name columns, so " CA " is carbon and "CA  " is
  # calcium, and stripping digits turns "1HB" into hydrogen.
  bare <- !nzchar(element)
  if (any(bare)) {
    element[bare] <- gsub("[^A-Z]", "", toupper(substr(name[bare], 1, 2)))
  }
  data.frame(
    record = as.character(record),
    name = trimws(as.character(name)),
    alt = as.character(alt),
    res3 = trimws(toupper(as.character(res3))),
    chain = as.character(chain),
    resno = as.integer(resno),
    icode = as.character(icode),
    x = as.numeric(x), y = as.numeric(y), z = as.numeric(z),
    element = element,
    stringsAsFactors = FALSE
  )
}

empty_atoms <- function() {
  atom_frame(character(), character(), character(), character(), character(),
             integer(), character(), numeric(), numeric(), numeric(),
             character())
}

# PDB counts its columns, so this does too -- splitting on whitespace is the
# classic way to read a PDB file wrongly, because a four-character atom name
# runs into the residue name and a coordinate of -100.000 runs into the one
# before it.
pdb_atoms <- function(lines) {
  # One model. An NMR ensemble is the same protein twenty times over, and
  # reading them all would give every residue twenty votes and every atom
  # twenty neighbours of itself.
  stop_at <- which(startsWith(lines, "ENDMDL"))
  if (length(stop_at)) {
    lines <- lines[seq_len(stop_at[1] - 1L)]
  }
  lines <- lines[nchar(lines) >= 27L &
                   (startsWith(lines, "ATOM  ") | startsWith(lines, "HETATM"))]
  if (!length(lines)) {
    return(empty_atoms())
  }

  # Coordinates come back NA rather than dropping the atom: a truncated line
  # still says the residue is there, which is all the residue list needs,
  # and anything that measures a distance filters on them anyway.
  num <- function(from, to) {
    suppressWarnings(as.numeric(trimws(substr(lines, from, to))))
  }
  atom_frame(
    record = trimws(substr(lines, 1, 6)),
    name = substr(lines, 13, 16),
    alt = trimws(substr(lines, 17, 17)),
    res3 = substr(lines, 18, 20),
    chain = trimws(substr(lines, 22, 22)),
    resno = suppressWarnings(as.integer(trimws(substr(lines, 23, 26)))),
    icode = trimws(substr(lines, 27, 27)),
    x = num(31, 38), y = num(39, 46), z = num(47, 54),
    element = substr(lines, 77, 78)
  )
}

# mmCIF names its columns instead of counting them, so the loop header is
# read first and the fields are looked up by name. auth_* before label_*:
# the author numbering is the one printed in papers, shown by the viewer and
# typed into a selection, and it is the numbering an offset has to explain.
cif_atoms <- function(lines) {
  lines <- trimws(lines)
  first <- which(startsWith(lines, "_atom_site."))
  if (!length(first)) {
    return(empty_atoms())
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
    return(empty_atoms())
  }

  # A row whose field count does not match the header wrapped onto a second
  # line, which atom_site rows effectively never do. Dropping those costs
  # nothing and keeps the columns aligned for every row that is kept.
  parts <- strsplit(lines[seq(from, to - 1L)], "[ \t]+")
  parts <- parts[lengths(parts) == length(columns)]
  if (!length(parts)) {
    return(empty_atoms())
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
  # mmCIF writes an absent value as . or ?, which mean "not applicable" and
  # "unknown". Both are empty as far as anything here is concerned.
  blank <- function(x) ifelse(x %in% c(".", "?"), "", x)

  at <- c(
    atom = pick("label_atom_id", "auth_atom_id"),
    comp = pick("label_comp_id", "auth_comp_id"),
    chain = pick("auth_asym_id", "label_asym_id"),
    seq = pick("auth_seq_id", "label_seq_id")
  )
  if (anyNA(at)) {
    return(empty_atoms())
  }

  model <- field(pick("pdbx_PDB_model_num"))
  keep <- model == model[1]
  num <- function(j) suppressWarnings(as.numeric(blank(field(j))))

  out <- atom_frame(
    record = field(pick("group_PDB")),
    name = field(at[["atom"]]),
    alt = blank(field(pick("label_alt_id"))),
    res3 = field(at[["comp"]]),
    chain = field(at[["chain"]]),
    resno = suppressWarnings(as.integer(blank(field(at[["seq"]])))),
    icode = blank(field(pick("pdbx_PDB_ins_code"))),
    x = num(pick("Cartn_x")), y = num(pick("Cartn_y")),
    z = num(pick("Cartn_z")),
    element = field(pick("type_symbol"))
  )
  out[keep, , drop = FALSE]
}

# structure_atoms(): every atom of the first model, as a table ----
#
# Alternate conformations past the first are dropped here rather than by
# each caller: an alternate is the same atom twice, and both the residue
# list and any distance measured from a side chain want it counted once.
#' @export
structure_atoms <- function(text, format = "pdb") {
  text <- paste(as.character(text), collapse = "\n")
  lines <- strsplit(text, "\r?\n")[[1]]
  out <- if (tolower(format) %in% c("pdb", "ent")) {
    pdb_atoms(lines)
  } else {
    cif_atoms(lines)
  }
  out[out$alt %in% c("", "A"), , drop = FALSE]
}

# structure_residues(): the residues a structure actually contains ----
#
# Chain, the author's residue number and the one-letter code, one row per
# residue, in file order. This is the observed half of the numbering
# question: what the structure says it has, before anything is matched to
# the sequence the campaign was given.
#
# One CA per residue is the whole trick: it is the one atom every amino acid
# has exactly once, so counting CAs counts residues without a grouping pass.
# A residue behind an insertion code is dropped -- by definition it is one
# the author could not fit into a constant numbering, so it has no vote to
# cast -- and so is anything that is not an amino acid, which is what keeps
# waters and ligands out.
#' @export
structure_residues <- function(text, format = "pdb") {
  at <- structure_atoms(text, format)
  at <- at[at$name == "CA" & !nzchar(at$icode) & at$res3 %in% names(AA3), ,
           drop = FALSE]
  out <- residue_frame(at$chain, at$resno, unname(AA3[at$res3]))
  out[!duplicated(out[c("chain", "resno")]), , drop = FALSE]
}

# structure_thumbnail(): a small picture of the fold, as PNG bytes ----
#
# A target card has a name and six numbers on it, and nothing that says
# which protein this is at a glance. A 120 px drawing of the backbone does,
# and it costs no dependency: the alpha carbons are already parsed above,
# and a fold is recognisable from its trace alone.
#
# The view is chosen rather than guessed. Principal components of the CA
# coordinates give the plane the structure is widest in -- the broadside
# view, the one a person would turn it to -- and the third component is
# depth, which the colour follows so the trace reads as an object rather
# than as a tangle. Far segments are drawn first so near ones cover them.
#
# What it is not: a cartoon. There is no secondary structure here, no
# surface and no ligand, because drawing those properly is what NGL is for
# and this has to run server-side in base R. It is a silhouette, and the
# Structure tab is one click away for anything more.
#' @export
structure_thumbnail <- function(text, format = "pdb", px = 240L) {
  at <- structure_atoms(text, format)
  at <- at[at$name == "CA" & at$res3 %in% names(AA3) &
             is.finite(at$x) & is.finite(at$y) & is.finite(at$z), ,
           drop = FALSE]
  if (nrow(at) < 4L) {
    return(NULL)
  }
  at <- at[order(at$chain, at$resno), , drop = FALSE]

  # prcomp() centres for us; no scaling, because the axes are all angstroms
  # and scaling them apart would stretch the protein out of shape.
  proj <- stats::prcomp(
    as.matrix(at[, c("x", "y", "z")]), center = TRUE, scale. = FALSE
  )$x
  if (ncol(proj) < 3L) {
    return(NULL)
  }

  # A segment joins consecutive residues of one chain. Dropping the pairs
  # that cross a chain, or a gap in the numbering, is what keeps a complex
  # from being drawn with a straight line between its subunits and a
  # disordered loop from being bridged across the middle of the picture.
  from <- seq_len(nrow(at) - 1L)
  step <- at$resno[from + 1L] - at$resno[from]
  from <- from[at$chain[from] == at$chain[from + 1L] & step > 0L & step <= 4L]
  if (!length(from)) {
    return(NULL)
  }

  depth <- (proj[from, 3L] + proj[from + 1L, 3L]) / 2
  span <- range(depth)
  level <- if (diff(span) > 0) (depth - span[1]) / diff(span) else
    rep(0.5, length(depth))
  shade <- grDevices::colorRamp(
    c("#A9ADD2", "#2B2B63"), space = "Lab"
  )(level)
  colours <- grDevices::rgb(shade, maxColorValue = 255)

  # Far first, so what is nearer covers it and the trace reads as depth
  # rather than as a flat tangle.
  order_by <- order(depth)

  # One scale for both axes, so the protein is not stretched to fill a
  # square it is not shaped like.
  pad <- 0.04
  wide <- max(diff(range(proj[, 1L])), diff(range(proj[, 2L])), 1e-6)
  half <- wide / 2 * (1 + 2 * pad)
  mid_x <- mean(range(proj[, 1L]))
  mid_y <- mean(range(proj[, 2L]))

  file <- tempfile(fileext = ".png")
  on.exit(unlink(file), add = TRUE)

  # Transparent, so the card's own background shows through it exactly as
  # it does behind the viewer. Graphics parameters are per device, and this
  # device is closed below, so none of them have to be put back.
  grDevices::png(
    filename = file, width = px, height = px, units = "px",
    bg = "transparent", type = "cairo", antialias = "default"
  )
  drawn <- tryCatch(
    {
      graphics::par(mar = c(0, 0, 0, 0))
      graphics::plot.new()
      graphics::plot.window(
        xlim = c(mid_x - half, mid_x + half),
        ylim = c(mid_y - half, mid_y + half),
        asp = 1
      )
      graphics::segments(
        proj[from[order_by], 1L], proj[from[order_by], 2L],
        proj[from[order_by] + 1L, 1L], proj[from[order_by] + 1L, 2L],
        col = colours[order_by],
        lwd = max(1, px / 60),
        lend = "round"
      )
      TRUE
    },
    error = function(e) FALSE
  )
  grDevices::dev.off()

  size <- file.info(file)$size
  if (!drawn || !isTRUE(is.finite(size)) || size <= 0) {
    return(NULL)
  }
  readBin(file, "raw", size)
}

# target_thumbnail(): one target's drawing, made once and kept ----
#
# Computed on demand and written back, so a campaign made before this
# existed grows its pictures the first time its targets are looked at
# rather than needing a migration that re-reads every structure in the file.
#' @export
target_thumbnail <- function(path, target_id) {
  row <- campaign_query(
    path,
    "SELECT thumbnail, structure_format, structure
       FROM target WHERE target_id = ?",
    params = list(as.integer(target_id))
  )
  if (!nrow(row)) {
    return(NULL)
  }
  kept <- row$thumbnail[[1]]
  if (length(kept)) {
    return(as.raw(kept))
  }

  bytes <- row$structure[[1]]
  if (!length(bytes)) {
    return(NULL)
  }
  fmt <- as.character(row$structure_format[[1]])
  if (is.na(fmt) || !nzchar(fmt)) {
    fmt <- "pdb"
  }
  png <- tryCatch(
    structure_thumbnail(structure_to_text(bytes), tolower(fmt)),
    error = function(e) NULL
  )
  if (is.null(png)) {
    return(NULL)
  }
  # Best effort: a campaign open read-only, or on a share that has gone
  # away, still gets its picture -- it just makes it again next time.
  tryCatch(
    with_campaign_tx(path, function(con) {
      dbExecute(
        con, "UPDATE target SET thumbnail = ? WHERE target_id = ?",
        params = list(list(png), as.integer(target_id))
      )
    }),
    error = function(e) NULL
  )
  png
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
