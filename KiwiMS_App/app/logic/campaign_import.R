# app/logic/campaign_import.R
#
# Getting a compound library, and a protein target, into a campaign.
#
# There is no standard for what a compound library looks like when it arrives.
# The same 320-compound covalent fragment set ships as an SDF from one vendor,
# an .xlsx plate map from another and a two-column .smi from an academic group,
# and the column naming nobody agrees on either: "Catalog ID", "ID", "Compound
# Name", "PlateID", "Well Position". So the import does not demand a format --
# it reads what it is given, guesses which column is which, and shows the
# operator the mapping to correct before anything is written.
#
# Guessing beats demanding here because the alternative is making the operator
# rename columns in Excel before every import, which they will do by hand,
# inconsistently, forever. Guessing wrong is cheap: the mapping is visible and
# editable. Guessing nothing is expensive.
#
# The SDF reader deliberately reads only the header line and the data fields,
# not the connection table. Deriving a molecular formula from the atom block
# means implementing a valence model to place implicit hydrogens, which is a
# cheminformatics toolkit's job; every real SDF carries the formula as a data
# field anyway, and where it does not the operator supplies the mass as they
# always have.

box::use(
  DBI[dbExecute, dbGetQuery, dbListFields, dbWriteTable],
  readxl[read_excel],
  rlang[`%||%`],
  stats[setNames],
  tools[file_ext],
  utils[head, read.csv],
)

box::use(
  app /
    logic /
    campaign_chem[
      annotate_compounds,
      compound_delta_mass,
      formula_mass,
      parse_formula,
    ],
  app /
    logic /
    campaign_db[
      file_sha256,
      log_campaign_event,
      touch_campaign,
      utc_now,
      with_campaign_tx,
    ],
)

# The campaign's own column names, and the header spellings seen in the wild
# that map onto each. Matching is case-insensitive and ignores spaces,
# underscores and dots, so "Catalog_ID", "catalog id" and "CatalogID" are one
# entry rather than three.
column_synonyms <- list(
  name = c(
    "name", "compoundname", "compound", "compoundid", "id", "identifier",
    "productname", "molname", "moleculename", "title", "label"
  ),
  catalogue_id = c(
    "catalogueid", "catalogid", "catalognumber", "cataloguenumber", "catno",
    "cat", "sku", "productid", "productnumber", "vendorid", "enaminid",
    "idnumber"
  ),
  # connectivitysmiles is PubChem's current name for what it used to call
  # CanonicalSMILES. Both spellings are in circulation -- a CSV downloaded
  # last year has one header and the same request today has the other --
  # and a compound whose SMILES is not recognised has no warhead guess and
  # therefore no mass shift, which is the number the campaign exists for.
  smiles = c("smiles", "canonicalsmiles", "connectivitysmiles",
             "isomericsmiles", "structure", "smi"),
  inchikey = c("inchikey", "inchi key", "standardinchikey"),
  formula = c(
    "formula", "molecularformula", "molformula", "chemicalformula",
    "empiricalformula"
  ),
  mw_avg = c(
    "mw", "molecularweight", "molweight", "averagemass", "averagemw",
    "mwavg", "formulaweight", "fw"
  ),
  mw_monoiso = c(
    "monoisotopicmass", "monoisotopicweight", "exactmass", "monoisotopic",
    "mwmonoiso"
  ),
  warhead = c(
    "warhead", "electrophile", "warheadclass", "reactivegroup",
    "electrophileclass", "chemotype", "warheadtype"
  ),
  delta_mass_monoiso = c(
    "deltamass", "massshift", "adductmass", "deltamassmonoiso",
    "modificationmass"
  ),
  plate_barcode = c(
    "platebarcode", "plate", "plateid", "plateidentifier", "barcode",
    "plateno", "platename"
  ),
  well = c("well", "wellposition", "wellid", "position", "wellno"),
  stock_conc = c(
    "stockconcentration", "stockconc", "concentration", "conc", "stockmm"
  ),
  stock_unit = c("stockunit", "concentrationunit", "concunit", "unit"),
  purity = c("purity", "puritypercent", "purityhplc"),
  lot = c("lot", "lotnumber", "batch", "batchnumber")
)

normalise_header <- function(x) {
  out <- gsub("[^a-z0-9]", "", tolower(trimws(as.character(x))))
  # PubChem prefixes every data field in its SDF with PUBCHEM_, so
  # PUBCHEM_MOLECULAR_FORMULA missed `formula` and PUBCHEM_EXACT_MASS missed
  # `mw_monoiso` -- an import straight from PubChem arrived with no formula
  # and therefore no mass shift, which is the one number the campaign needs.
  # Dropping the prefix costs nothing elsewhere: no synonym begins with it.
  sub("^pubchem", "", out)
}

# guess_column_map(): data frame headers -> campaign column names ----
#
# Returns a named list: campaign column -> source header, with NULL where
# nothing matched. The first source column to match a field wins, so a file
# carrying both "ID" and "Catalog ID" does not have them fight over `name`:
# whichever appears first in the synonym list for that field is taken, and
# a column already claimed by an earlier field is not offered to a later one.
#' @export
guess_column_map <- function(headers) {
  norm <- normalise_header(headers)
  claimed <- character(0)
  out <- list()

  for (field in names(column_synonyms)) {
    hit <- NA_character_
    for (syn in column_synonyms[[field]]) {
      idx <- which(norm == syn & !(headers %in% claimed))
      if (length(idx)) {
        hit <- headers[idx[1]]
        break
      }
    }
    out[[field]] <- if (is.na(hit)) NULL else hit
    if (!is.na(hit)) {
      claimed <- c(claimed, hit)
    }
  }
  out
}

#' @export
campaign_compound_fields <- function() {
  names(column_synonyms)
}

# read_library_file(): any supported library file -> a raw data frame ----
# Format is taken from the extension. The returned frame is exactly what the
# file said, with no renaming -- mapping happens afterwards, where the operator
# can see it.
#' @export
read_library_file <- function(path, ext = NULL) {
  ext <- tolower(ext %||% tools::file_ext(path))

  if (ext %in% c("xlsx", "xls", "xlsm")) {
    return(as.data.frame(read_excel(path), stringsAsFactors = FALSE))
  }
  if (ext %in% c("sdf", "sd", "mol")) {
    return(read_sdf(path))
  }
  if (ext %in% c("smi", "smiles")) {
    return(read_smi(path))
  }

  # Everything else is read as delimited text. Excel on a German-locale
  # machine writes CSV with semicolons, which read.csv() would otherwise
  # deliver as one column per row; the same sniffing conversion_functions.R
  # does for experiment configs.
  raw <- readBin(path, "raw", file.info(path)$size)
  txt <- rawToChar(raw, multiple = FALSE)
  if (validUTF8(txt)) {
    Encoding(txt) <- "UTF-8"
  } else {
    Encoding(txt) <- "latin1"
    txt <- enc2utf8(txt)
  }
  first_line <- strsplit(txt, "\r?\n")[[1]][1]
  read.csv(
    text = txt,
    sep = sniff_separator(first_line),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# sniff_separator(): which delimiter a header line is actually using ----
#
# Whichever candidate occurs most often in the header wins, rather than "has a
# semicolon anywhere": a comma-separated file with one semicolon inside a
# compound name would otherwise be split on the semicolon and arrive as a
# single column.
#
# Counting has to go through a helper because gregexpr() reports "no match" as
# the single value -1, so length() alone calls an absent delimiter one
# occurrence -- which made every file look like a tie and fall through to the
# comma.
sniff_separator <- function(line) {
  count_char <- function(ch) {
    m <- gregexpr(ch, line, fixed = TRUE)[[1]]
    if (length(m) == 1L && m[1] == -1L) 0L else length(m)
  }
  candidates <- c("," = count_char(","), ";" = count_char(";"),
                  "\t" = count_char("\t"))
  if (max(candidates) == 0L) {
    return(",")
  }
  names(candidates)[which.max(candidates)]
}

# read_smi(): a SMILES file -> name and smiles columns ----
# The format is "<smiles><whitespace><name>" per line, optionally with a
# header. No header is the common case, so one is only assumed when the first
# line does not parse as a SMILES-plus-name pair.
#' @export
read_smi <- function(path) {
  lines <- readLines(path, warn = FALSE)
  lines <- trimws(lines)
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  if (!length(lines)) {
    return(data.frame(smiles = character(0), name = character(0)))
  }

  first <- normalise_header(strsplit(lines[1], "[ \t]+")[[1]][1])
  if (first %in% c("smiles", "structure", "smi")) {
    lines <- lines[-1]
  }
  if (!length(lines)) {
    return(data.frame(smiles = character(0), name = character(0)))
  }

  parts <- strsplit(lines, "[ \t]+")
  smiles <- vapply(parts, function(p) p[1], character(1L))
  name <- vapply(
    parts,
    function(p) if (length(p) > 1L) paste(p[-1], collapse = " ") else NA_character_,
    character(1L)
  )
  # A file with no names at all still has to give every compound one, or the
  # library cannot be keyed; the line number is as good as anything.
  name[is.na(name)] <- paste0("cmp_", seq_along(name))[is.na(name)]
  data.frame(smiles = smiles, name = name, stringsAsFactors = FALSE)
}

# read_sdf(): an SDF -> one row per record, one column per data field ----
#
# Records are separated by "$$$$". The first line of each is the molecule
# title, which most vendors use for the compound name. Data fields are
# "> <FIELD>" followed by one or more value lines, ending at a blank line.
# Records differ in which fields they carry, so the columns are the union and
# missing values come out NA.
#' @export
read_sdf <- function(path) {
  lines <- readLines(path, warn = FALSE)
  if (!length(lines)) {
    return(data.frame())
  }

  # Split on the record terminator, keeping records that have content.
  ends <- which(trimws(lines) == "$$$$")
  starts <- c(1L, head(ends, -1L) + 1L)
  if (!length(ends)) {
    ends <- length(lines)
    starts <- 1L
  }

  records <- lapply(seq_along(ends), function(i) {
    block <- lines[starts[i]:ends[i]]
    parse_sdf_record(block)
  })
  records <- Filter(function(r) length(r) > 0L, records)
  if (!length(records)) {
    return(data.frame())
  }

  fields <- unique(unlist(lapply(records, names)))
  out <- as.data.frame(
    setNames(
      lapply(fields, function(f) {
        vapply(records, function(r) r[[f]] %||% NA_character_, character(1L))
      }),
      fields
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  out
}

parse_sdf_record <- function(block) {
  if (!length(block)) {
    return(list())
  }
  out <- list()

  title <- trimws(block[1])
  if (nzchar(title)) {
    out[["Title"]] <- title
  }

  # The connection table, kept rather than skipped past.
  #
  # Everything below reads the "> <FIELD>" data and walks over the atom and
  # bond block to get there -- so the coordinates were already in memory and
  # were being thrown away. Keeping them costs one string per record and is
  # the whole of the compound 3D view: NGL parses a molblock directly, and
  # the viewer is already shipped for the protein structures.
  #
  # Stored as the vendor wrote it, through "M  END". Whether those
  # coordinates are a real conformer or a flat 2D drawing is the file's
  # business, not ours: PubChem's default SDF has z = 0 on every atom, its
  # 3d record type does not, and a vendor catalogue is usually 2D. The
  # viewer shows what the file said.
  end <- which(trimws(block) == "M  END")
  if (length(end) && end[1] >= 4L) {
    out[[".molblock"]] <- paste(block[1:end[1]], collapse = "\n")
  }

  i <- 1L
  n <- length(block)
  while (i <= n) {
    line <- block[i]
    if (startsWith(trimws(line), ">")) {
      field <- regmatches(line, regexpr("<[^>]+>", line))
      field <- if (length(field)) gsub("^<|>$", "", field) else NA_character_
      values <- character(0)
      i <- i + 1L
      while (i <= n && nzchar(trimws(block[i])) && trimws(block[i]) != "$$$$") {
        values <- c(values, trimws(block[i]))
        i <- i + 1L
      }
      if (!is.na(field) && length(values)) {
        out[[field]] <- paste(values, collapse = " ")
      }
    }
    i <- i + 1L
  }
  out
}

# apply_column_map(): raw file + mapping -> the campaign's compound columns ----
# Columns the mapping does not name are dropped: a vendor sheet can carry
# forty columns of assay history, and carrying them into the campaign would
# mean a schema that changes with every supplier.
#' @export
apply_column_map <- function(df, map) {
  out <- data.frame(row.names = seq_len(nrow(df)))
  for (field in campaign_compound_fields()) {
    src <- map[[field]]
    out[[field]] <- if (is.null(src) || !src %in% names(df)) {
      if (field %in% c("mw_avg", "mw_monoiso", "stock_conc", "purity",
                       "delta_mass_monoiso")) {
        NA_real_
      } else {
        NA_character_
      }
    } else {
      col <- df[[src]]
      if (field %in% c("mw_avg", "mw_monoiso", "stock_conc", "purity",
                       "delta_mass_monoiso")) {
        suppressWarnings(as.numeric(as.character(col)))
      } else {
        trimws(as.character(col))
      }
    }
  }
  out$name <- blank_to_na(out$name)

  # Carried rather than mapped. The molblock comes from the file's own
  # structure, never from a column an operator could name, so it has no
  # entry in column_synonyms and would otherwise be dropped with the rest
  # of the unmapped columns.
  if (".molblock" %in% names(df)) {
    out$molblock <- as.character(df[[".molblock"]])
  }
  out
}

blank_to_na <- function(x) {
  x <- as.character(x)
  x[is.na(x) | !nzchar(trimws(x))] <- NA_character_
  x
}

# prepare_library(): read, map, annotate and validate in one step ----
#
# Returns the compound frame plus the problems found, rather than throwing:
# an import dialog has to be able to show "14 of 320 rows have no name" and
# let the operator decide, not fail on the first bad row.
#' @export
prepare_library <- function(path, ext = NULL, map = NULL) {
  raw <- read_library_file(path, ext)
  if (!nrow(raw)) {
    return(list(
      compounds = data.frame(),
      raw = raw,
      map = list(),
      issues = "The file contains no rows."
    ))
  }

  map <- map %||% guess_column_map(names(raw))
  compounds <- apply_column_map(raw, map)

  # A compound with no name cannot be keyed, matched to a config, or ranked.
  # Fall back to the catalogue number before giving up on the row.
  missing_name <- is.na(compounds$name)
  if (any(missing_name) && !all(is.na(compounds$catalogue_id))) {
    compounds$name[missing_name] <- blank_to_na(
      compounds$catalogue_id[missing_name]
    )
  }

  issues <- character(0)
  still_missing <- is.na(compounds$name)
  if (any(still_missing)) {
    issues <- c(issues, sprintf(
      "%d row(s) have no name or catalogue number and will be skipped.",
      sum(still_missing)
    ))
    compounds <- compounds[!still_missing, , drop = FALSE]
  }

  dups <- duplicated(tolower(trimws(compounds$name)))
  if (any(dups)) {
    issues <- c(issues, sprintf(
      "%d duplicate compound name(s) will be skipped: %s",
      sum(dups),
      paste(utils::head(unique(compounds$name[dups]), 5), collapse = ", ")
    ))
    compounds <- compounds[!dups, , drop = FALSE]
  }

  if (!nrow(compounds)) {
    return(list(
      compounds = compounds, raw = raw, map = map,
      issues = c(issues, "No usable compounds left after validation.")
    ))
  }

  compounds <- annotate_compounds(compounds)

  no_structure <- is.na(compounds$formula) & is.na(compounds$smiles)
  if (any(no_structure)) {
    issues <- c(issues, sprintf(
      paste(
        "%d compound(s) have neither a formula nor a SMILES: their mass shift",
        "cannot be computed and has to be entered by hand."
      ),
      sum(no_structure)
    ))
  }

  no_warhead <- is.na(compounds$warhead)
  if (any(no_warhead)) {
    issues <- c(issues, sprintf(
      "%d compound(s) have no recognised warhead: choose one to get a mass shift.",
      sum(no_warhead)
    ))
  }

  list(compounds = compounds, raw = raw, map = map, issues = issues)
}

# import_library(): write a prepared library into the campaign ----
#' @export
import_library <- function(
  path,
  compounds,
  name,
  vendor = NA_character_,
  source_file = NA_character_,
  notes = NA_character_
) {
  name <- trimws(as.character(name %||% ""))
  if (!nzchar(name)) {
    stop("The library needs a name.", call. = FALSE)
  }
  if (is.null(compounds) || !nrow(compounds)) {
    stop("There are no compounds to import.", call. = FALSE)
  }

  library_id <- with_campaign_tx(path, function(con) {
    exists <- DBI::dbGetQuery(
      con,
      "SELECT library_id FROM compound_library WHERE name = ?",
      params = list(name)
    )
    if (nrow(exists)) {
      stop(
        "A library called '", name, "' is already in this campaign.",
        call. = FALSE
      )
    }

    DBI::dbExecute(
      con,
      "INSERT INTO compound_library
         (name, vendor, source_file, source_sha256, imported_utc, notes)
       VALUES (?, ?, ?, ?, ?, ?)",
      params = list(
        name,
        as.character(vendor),
        as.character(source_file),
        file_sha256(source_file),
        utc_now(),
        as.character(notes)
      )
    )
    id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[[1]]

    df <- compounds
    df$library_id <- as.integer(id)
    cols <- DBI::dbListFields(con, "compound")
    df <- df[, intersect(cols, names(df)), drop = FALSE]
    DBI::dbWriteTable(con, "compound", df, append = TRUE, row.names = FALSE)
    id
  })

  touch_campaign(path)
  log_campaign_event(
    path, "library_imported", "compound_library", as.character(library_id),
    sprintf("%s - %d compound(s)", name, nrow(compounds))
  )
  library_id
}

# parse_compound_list(): pasted text -> a compound table ----
#
# One compound per line. A line may be a name on its own, or a name and a
# formula separated by a comma, semicolon or tab -- which is what pasting
# two columns out of a spreadsheet produces whether or not it was meant.
#' @export
parse_compound_list <- function(text) {
  lines <- if (length(text) == 1L) {
    strsplit(as.character(text), "\r?\n")[[1]]
  } else {
    as.character(text)
  }
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  if (!length(lines)) {
    return(data.frame(
      name = character(0), formula = character(0),
      stringsAsFactors = FALSE
    ))
  }

  parts <- strsplit(lines, "[,;\t]")
  name <- trimws(vapply(parts, function(p) p[[1]], character(1)))
  formula <- trimws(vapply(
    parts,
    function(p) if (length(p) > 1L) p[[2]] else NA_character_,
    character(1)
  ))
  keep <- nzchar(name)
  formula <- formula[keep]
  data.frame(
    name = name[keep],
    formula = ifelse(is.na(formula) | !nzchar(formula), NA_character_,
                     formula),
    stringsAsFactors = FALSE
  )
}

# add_compounds(): compounds into a campaign without a vendor file ----
#
# A screen does not always start from a vendor plate. A handful of compounds
# from a collaborator, or one more to follow up on a hit, arrives as a list
# of names -- so a name is all this requires, and everything else is
# optional. They accumulate into one library rather than making a new one
# per paste, because "the compounds I entered" is a single set, and the
# alternative is a campaign full of libraries called "Manual 3".
#' @export
add_compounds <- function(path, compounds, library_name = "Added by hand") {
  library_name <- trimws(as.character(library_name %||% ""))
  if (!nzchar(library_name)) {
    stop("The compounds need a library to go into.", call. = FALSE)
  }
  if (is.null(compounds) || !nrow(compounds)) {
    stop("There are no compounds to add.", call. = FALSE)
  }

  compounds$name <- trimws(as.character(compounds$name))
  compounds <- compounds[nzchar(compounds$name), , drop = FALSE]
  compounds <- compounds[
    !duplicated(tolower(compounds$name)), , drop = FALSE
  ]
  if (!nrow(compounds)) {
    stop("There are no compounds to add.", call. = FALSE)
  }
  compounds <- annotate_compounds(compounds)

  result <- with_campaign_tx(path, function(con) {
    found <- DBI::dbGetQuery(
      con, "SELECT library_id FROM compound_library WHERE name = ?",
      params = list(library_name)
    )
    library_id <- if (nrow(found)) {
      found$library_id[[1]]
    } else {
      DBI::dbExecute(
        con,
        "INSERT INTO compound_library
           (name, vendor, source_file, source_sha256, imported_utc, notes)
         VALUES (?, NULL, NULL, NULL, ?, ?)",
        params = list(library_name, utc_now(), "Entered in KiwiMS")
      )
      DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[[1]]
    }

    # UNIQUE (library_id, name) would abort the whole write on one repeat,
    # so names already there are dropped first: pasting a list that overlaps
    # one entered earlier should add what is new, not refuse the lot.
    have <- DBI::dbGetQuery(
      con, "SELECT name FROM compound WHERE library_id = ?",
      params = list(as.integer(library_id))
    )$name
    df <- compounds[
      !tolower(compounds$name) %in% tolower(have), , drop = FALSE
    ]
    if (!nrow(df)) {
      return(list(library_id = library_id, added = 0L))
    }

    df$library_id <- as.integer(library_id)
    cols <- DBI::dbListFields(con, "compound")
    df <- df[, intersect(cols, names(df)), drop = FALSE]
    DBI::dbWriteTable(con, "compound", df, append = TRUE, row.names = FALSE)
    list(library_id = library_id, added = nrow(df))
  })

  if (result$added > 0L) {
    touch_campaign(path)
    log_campaign_event(
      path, "compounds_added", "compound_library",
      as.character(result$library_id),
      sprintf("%s - %d compound(s)", library_name, result$added)
    )
  }
  result$added
}

# add_target(): record a protein target ----
#
# `structure` is the raw bytes of a PDB or mmCIF file, stored in the campaign
# rather than referenced on disk. A campaign is meant to be carried to another
# machine, and a path to the operator's Downloads folder does not survive that
# trip; a structure file is tens to a few hundred kilobytes, which is nothing
# next to keeping the file self-contained.
#' @export
add_target <- function(
  path,
  name,
  role = "primary",
  uniprot = NA_character_,
  gene = NA_character_,
  organism = NA_character_,
  sequence = NA_character_,
  declared_masses = NA_character_,
  pdb_id = NA_character_,
  structure = NULL,
  structure_format = NA_character_,
  structure_source = NA_character_,
  notes = NA_character_
) {
  name <- trimws(as.character(name %||% ""))
  if (!nzchar(name)) {
    stop("The target needs a name.", call. = FALSE)
  }

  seq_clean <- if (is.na(sequence)) NA_character_ else {
    gsub("[^A-Za-z]", "", sequence)
  }
  seq_len_val <- if (is.na(seq_clean)) NA_integer_ else nchar(seq_clean)

  target_id <- with_campaign_tx(path, function(con) {
    exists <- DBI::dbGetQuery(
      con, "SELECT target_id FROM target WHERE name = ?", params = list(name)
    )
    if (nrow(exists)) {
      stop("A target called '", name, "' is already in this campaign.",
           call. = FALSE)
    }

    DBI::dbExecute(
      con,
      "INSERT INTO target
         (name, role, uniprot, gene, organism, sequence, sequence_length,
          declared_masses, pdb_id, structure_format, structure,
          structure_source, added_utc, notes)
       VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list(
        name, as.character(role), as.character(uniprot), as.character(gene),
        as.character(organism), seq_clean, seq_len_val,
        as.character(declared_masses), as.character(pdb_id),
        as.character(structure_format),
        list(structure %||% raw(0)),
        as.character(structure_source), utc_now(), as.character(notes)
      )
    )
    DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[[1]]
  })

  # Cysteines are where a covalent campaign starts, so they are listed the
  # moment a sequence is known rather than waiting for the operator to ask.
  if (!is.na(seq_clean)) {
    record_sequence_residues(path, target_id, seq_clean)
  }

  touch_campaign(path)
  log_campaign_event(
    path, "target_added", "target", as.character(target_id), name
  )
  target_id
}

# ---- taking things back out ---------------------------------------------
#
# A campaign accumulates for months, and everything above only adds to it.
# Without these, a library imported under a misread column mapping is in that
# campaign for good, and the only remedy is to start the campaign again --
# which defeats the point of keeping one.
#
# Removing is safe here in a way it would not be in most schemas. Every
# foreign key into target and compound from a table that holds a measurement
# is ON DELETE SET NULL, and result_* rows carry the protein and compound as
# plain text beside the key. So deleting a target or a compound costs the
# link and never the reading: a measurement keeps its names, and the ranking
# keeps the row.

# remove_target(): delete a target and the sites listed for it ----
# target_residue is ON DELETE CASCADE, so the candidate sites go with it;
# plates and results that named the target keep their rows.
#' @export
remove_target <- function(path, target_id) {
  name <- with_campaign_tx(path, function(con) {
    row <- dbGetQuery(
      con, "SELECT name FROM target WHERE target_id = ?",
      params = list(as.integer(target_id))
    )
    if (!nrow(row)) {
      stop("No such target in this campaign.", call. = FALSE)
    }
    dbExecute(
      con, "DELETE FROM target WHERE target_id = ?",
      params = list(as.integer(target_id))
    )
    row$name[[1]]
  })

  touch_campaign(path)
  log_campaign_event(
    path, "target_removed", "target", as.character(target_id), name
  )
  invisible(name)
}

# remove_library(): delete a library and every compound in it ----
#' @export
remove_library <- function(path, library_id) {
  info <- with_campaign_tx(path, function(con) {
    row <- dbGetQuery(
      con,
      "SELECT l.name AS name,
              (SELECT COUNT(*) FROM compound c
                WHERE c.library_id = l.library_id) AS n
         FROM compound_library l
        WHERE l.library_id = ?",
      params = list(as.integer(library_id))
    )
    if (!nrow(row)) {
      stop("No such library in this campaign.", call. = FALSE)
    }
    dbExecute(
      con, "DELETE FROM compound_library WHERE library_id = ?",
      params = list(as.integer(library_id))
    )
    list(name = row$name[[1]], n = as.integer(row$n[[1]]))
  })

  touch_campaign(path)
  log_campaign_event(
    path, "library_removed", "compound_library", as.character(library_id),
    sprintf("%s - %d compound(s)", info$name, info$n)
  )
  invisible(info$n)
}

# remove_compounds(): delete named compounds, leaving their library ----
#' @export
remove_compounds <- function(path, compound_ids) {
  ids <- unique(as.integer(compound_ids))
  ids <- ids[!is.na(ids)]
  if (!length(ids)) {
    return(invisible(0L))
  }

  placeholders <- paste(rep("?", length(ids)), collapse = ", ")
  removed <- with_campaign_tx(path, function(con) {
    dbExecute(
      con,
      sprintf(
        "DELETE FROM compound WHERE compound_id IN (%s)", placeholders
      ),
      params = as.list(ids)
    )
  })

  if (removed > 0L) {
    touch_campaign(path)
    log_campaign_event(
      path, "compounds_removed", "compound", NA_character_,
      sprintf("%d compound(s)", removed)
    )
  }
  invisible(as.integer(removed))
}

# ---- correcting what is already there ------------------------------------

# update_compound(): fix a compound's warhead or its mass shift ----
#
# The warhead is the field most often wrong after an import, because it is
# guessed from a SMILES when the vendor did not state it, and the mass shift
# follows from it. Setting the warhead therefore recomputes the adduct from
# the formula, exactly as the importer does -- otherwise the two disagree and
# the stored mass shift silently wins.
#
# `delta_mass_monoiso` given explicitly overrides that: a chemist who has
# measured the adduct outranks a formula.
#' @export
update_compound <- function(path, compound_id, warhead = NULL,
                            delta_mass_monoiso = NULL, notes = NULL) {
  id <- as.integer(compound_id)
  name <- with_campaign_tx(path, function(con) {
    row <- dbGetQuery(
      con,
      "SELECT name, formula, mw_monoiso, mw_avg
         FROM compound WHERE compound_id = ?",
      params = list(id)
    )
    if (!nrow(row)) {
      stop("No such compound in this campaign.", call. = FALSE)
    }

    sets <- list()
    if (!is.null(warhead)) {
      sets$warhead <- as.character(warhead)
      sets$warhead_source <- "edited"
      delta <- compound_delta_mass(
        formula = row$formula[[1]],
        warhead = as.character(warhead),
        mw_monoiso = row$mw_monoiso[[1]],
        mw_avg = row$mw_avg[[1]]
      )
      sets$delta_formula <- delta$delta_formula
      sets$delta_mass_monoiso <- delta$delta_monoiso
      sets$delta_mass_avg <- delta$delta_avg
      sets$delta_source <- "warhead (edited)"
    }
    if (!is.null(delta_mass_monoiso)) {
      sets$delta_mass_monoiso <- as.numeric(delta_mass_monoiso)
      sets$delta_source <- "entered by hand"
    }
    if (!is.null(notes)) {
      sets$notes <- as.character(notes)
    }
    if (!length(sets)) {
      return(row$name[[1]])
    }

    dbExecute(
      con,
      sprintf(
        "UPDATE compound SET %s WHERE compound_id = ?",
        paste(paste0(names(sets), " = ?"), collapse = ", ")
      ),
      params = c(unname(sets), list(id))
    )
    row$name[[1]]
  })

  touch_campaign(path)
  log_campaign_event(
    path, "compound_edited", "compound", as.character(id), name
  )
  invisible(name)
}

# update_target(): correct a target's identifiers or its measured mass ----
#
# The sequence and the structure are deliberately not editable here. Changing
# either invalidates the candidate sites listed against the target, and
# replacing a target wholesale is both clearer to the operator and one code
# path rather than two.
TARGET_EDITABLE <- c(
  "name", "role", "uniprot", "gene", "organism", "declared_masses",
  "pdb_id", "notes"
)

#' @export
target_editable_fields <- function() {
  TARGET_EDITABLE
}

#' @export
update_target <- function(path, target_id, fields) {
  id <- as.integer(target_id)
  fields <- fields[names(fields) %in% TARGET_EDITABLE]
  fields <- fields[!vapply(fields, is.null, logical(1))]
  if (!length(fields)) {
    return(invisible(NULL))
  }

  name <- with_campaign_tx(path, function(con) {
    row <- dbGetQuery(
      con, "SELECT name FROM target WHERE target_id = ?", params = list(id)
    )
    if (!nrow(row)) {
      stop("No such target in this campaign.", call. = FALSE)
    }
    dbExecute(
      con,
      sprintf(
        "UPDATE target SET %s WHERE target_id = ?",
        paste(paste0(names(fields), " = ?"), collapse = ", ")
      ),
      # unname(): lapply keeps the names, and RSQLite refuses a named list
      # against the anonymous "?" placeholders built just above.
      params = c(unname(lapply(fields, as.character)), list(id))
    )
    fields$name %||% row$name[[1]]
  })

  touch_campaign(path)
  log_campaign_event(
    path, "target_edited", "target", as.character(id), as.character(name)
  )
  invisible(name)
}

# record_sequence_residues(): list every potentially modifiable residue ----
#
# Cysteine first and foremost -- it is the residue essentially every covalent
# campaign targets -- but lysine, serine, tyrosine, threonine and histidine
# are listed too, because warheads exist for all of them and a campaign that
# switches warhead class should not have to re-import its target.
#
# No score is attached. Deciding which cysteine is ligandable is a research
# question, and a number invented here would be read as an answer.
#' @export
record_sequence_residues <- function(path, target_id, sequence,
                                     residues = c("C", "K", "S", "Y", "T", "H")) {
  seq_clean <- toupper(gsub("[^A-Za-z]", "", sequence))
  if (!nzchar(seq_clean)) {
    return(invisible(0L))
  }
  chars <- strsplit(seq_clean, "")[[1]]
  idx <- which(chars %in% residues)
  if (!length(idx)) {
    return(invisible(0L))
  }

  df <- data.frame(
    target_id = as.integer(target_id),
    chain = NA_character_,
    position = as.integer(idx),
    aa = chars[idx],
    selected = 0L,
    score = NA_real_,
    score_method = NA_character_,
    rationale = NA_character_,
    source = "sequence",
    stringsAsFactors = FALSE
  )

  with_campaign_tx(path, function(con) {
    DBI::dbWriteTable(
      con, "target_residue", df, append = TRUE, row.names = FALSE
    )
  })
  invisible(nrow(df))
}

# parse_fasta(): a FASTA file or pasted text -> header and sequence ----
# Only the first record is read: a target is one protein, and a multi-record
# file is far more likely to be the wrong file than a request to merge.
#' @export
parse_fasta <- function(text) {
  lines <- if (length(text) == 1L && grepl("\n", text)) {
    strsplit(text, "\r?\n")[[1]]
  } else {
    as.character(text)
  }
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  if (!length(lines)) {
    return(NULL)
  }

  header <- NA_character_
  if (startsWith(lines[1], ">")) {
    header <- sub("^>", "", lines[1])
    lines <- lines[-1]
  }
  # Stop at the next record.
  next_header <- which(startsWith(lines, ">"))
  if (length(next_header)) {
    lines <- lines[seq_len(next_header[1] - 1L)]
  }

  sequence <- gsub("[^A-Za-z]", "", paste(lines, collapse = ""))
  if (!nzchar(sequence)) {
    return(NULL)
  }
  list(header = header, sequence = toupper(sequence))
}

# Average and monoisotopic residue masses, for the mass of a sequence.
residue_masses <- list(
  average = c(
    A = 71.0788, R = 156.1875, N = 114.1038, D = 115.0886, C = 103.1388,
    E = 129.1155, Q = 128.1307, G = 57.0519, H = 137.1411, I = 113.1594,
    L = 113.1594, K = 128.1741, M = 131.1926, F = 147.1766, P = 97.1167,
    S = 87.0782, T = 101.1051, W = 186.2132, Y = 163.1760, V = 99.1326,
    U = 150.0388, O = 237.3018
  ),
  monoiso = c(
    A = 71.03711, R = 156.10111, N = 114.04293, D = 115.02694, C = 103.00919,
    E = 129.04259, Q = 128.05858, G = 57.02146, H = 137.05891, I = 113.08406,
    L = 113.08406, K = 128.09496, M = 131.04049, F = 147.06841, P = 97.05276,
    S = 87.03203, T = 101.04768, W = 186.07931, Y = 163.06333, V = 99.06841,
    U = 150.95364, O = 237.14773
  )
)

# sequence_mass(): the unmodified mass of a protein sequence ----
#
# The bare chain only: no disulfide bonds, no signal-peptide cleavage, no
# glycans, no tags. Real intact-MS masses differ from this, often by a lot,
# which is exactly why KiwiMS asks the operator for the measured mass instead
# of computing it. This is here to sanity-check what they type -- a declared
# mass 20 kDa away from the sequence is a transposed digit or the wrong
# construct -- not to replace it.
#' @export
sequence_mass <- function(sequence, type = c("average", "monoiso")) {
  type <- match.arg(type)
  seq_clean <- toupper(gsub("[^A-Za-z]", "", sequence %||% ""))
  if (!nzchar(seq_clean)) {
    return(NA_real_)
  }
  chars <- strsplit(seq_clean, "")[[1]]
  masses <- residue_masses[[type]]
  if (!all(chars %in% names(masses))) {
    return(NA_real_)
  }
  water <- if (type == "average") 18.01528 else 18.0105646
  sum(masses[chars]) + water
}

#' @export
count_residues <- function(sequence, residue = "C") {
  seq_clean <- toupper(gsub("[^A-Za-z]", "", sequence %||% ""))
  if (!nzchar(seq_clean)) {
    return(0L)
  }
  sum(strsplit(seq_clean, "")[[1]] %in% residue)
}
