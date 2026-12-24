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
