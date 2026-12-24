box::use(
  app / logic / campaign_db[campaign_query, create_campaign_db],
  app /
    logic /
    campaign_import[
      add_target,
      apply_column_map,
      count_residues,
      guess_column_map,
      import_library,
      parse_fasta,
      prepare_library,
      read_library_file,
      read_sdf,
      read_smi,
      sequence_mass,
    ],
)

new_campaign <- function(envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  path <- file.path(dir, "c.kiwicamp")
  create_campaign_db(path, name = "Import test", kiwims_version = "test")
  path
}

write_tmp <- function(lines, ext, envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  path <- file.path(dir, paste0("lib.", ext))
  writeLines(lines, path)
  path
}

test_that("column guessing copes with the spellings vendors use", {
  map <- guess_column_map(c(
    "Catalog ID", "SMILES", "Molecular Formula", "MW", "Plate ID",
    "Well Position", "Purity (%)", "Lot Number"
  ))

  expect_equal(map$catalogue_id, "Catalog ID")
  expect_equal(map$smiles, "SMILES")
  expect_equal(map$formula, "Molecular Formula")
  expect_equal(map$mw_avg, "MW")
  expect_equal(map$plate_barcode, "Plate ID")
  expect_equal(map$well, "Well Position")
  expect_equal(map$lot, "Lot Number")
  # Nothing in that header names the compound.
  expect_null(map$name)
})

test_that("a column is claimed by one field only", {
  # "ID" is a candidate for `name`; "Catalog ID" for `catalogue_id`. They must
  # not both resolve to the same column.
  map <- guess_column_map(c("ID", "Catalog ID", "SMILES"))
  expect_equal(map$name, "ID")
  expect_equal(map$catalogue_id, "Catalog ID")
  expect_false(identical(map$name, map$catalogue_id))
})

test_that("guessing is insensitive to case, spaces and punctuation", {
  map <- guess_column_map(c("compound_name", "canonical.smiles", "Mol Weight"))
  expect_equal(map$name, "compound_name")
  expect_equal(map$smiles, "canonical.smiles")
  expect_equal(map$mw_avg, "Mol Weight")
})

test_that("apply_column_map keeps only mapped columns and types them", {
  raw <- data.frame(
    `Compound Name` = c("a", "b"),
    MW = c("200.5", "300.1"),
    `Assay history` = c("x", "y"),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  out <- apply_column_map(raw, guess_column_map(names(raw)))

  expect_true(all(c("name", "mw_avg", "smiles") %in% names(out)))
  expect_false("Assay history" %in% names(out))
  expect_equal(out$name, c("a", "b"))
  expect_true(is.numeric(out$mw_avg))
  expect_equal(out$mw_avg, c(200.5, 300.1))
  expect_true(all(is.na(out$smiles)))
})

test_that("a SMILES file is read with and without a header", {
  p <- write_tmp(c("C=CC(=O)Nc1ccccc1 cmp_a", "ClCC(=O)N cmp_b"), "smi")
  out <- read_smi(p)
  expect_equal(nrow(out), 2L)
  expect_equal(out$name, c("cmp_a", "cmp_b"))
  expect_equal(out$smiles[1], "C=CC(=O)Nc1ccccc1")

  headed <- write_tmp(c("smiles\tname", "CCO\tethanol"), "smi")
  expect_equal(nrow(read_smi(headed)), 1L)
  expect_equal(read_smi(headed)$name, "ethanol")
})

test_that("a SMILES file with no names still keys every compound", {
  p <- write_tmp(c("CCO", "CCC"), "smi")
  out <- read_smi(p)
  expect_equal(nrow(out), 2L)
  expect_false(any(is.na(out$name)))
  expect_equal(length(unique(out$name)), 2L)
})

test_that("an SDF is read into one row per record", {
  sdf <- c(
    "CMP-001",
    "  Mrv1234",
    "",
    "  2  1  0  0  0  0            999 V2000",
    "M  END",
    "> <SMILES>",
    "C=CC(=O)Nc1ccccc1",
    "",
    "> <Molecular Formula>",
    "C9H9NO",
    "",
    "> <Catalog ID>",
    "EN300-1",
    "",
    "$$$$",
    "CMP-002",
    "  Mrv1234",
    "",
    "  2  1  0  0  0  0            999 V2000",
    "M  END",
    "> <SMILES>",
    "ClCC(=O)Nc1ccccc1",
    "",
    "> <Molecular Formula>",
    "C8H8ClNO",
    "",
    "$$$$"
  )
  p <- write_tmp(sdf, "sdf")
  out <- read_sdf(p)

  expect_equal(nrow(out), 2L)
  expect_equal(out$Title, c("CMP-001", "CMP-002"))
  expect_equal(out$SMILES[1], "C=CC(=O)Nc1ccccc1")
  expect_equal(out$`Molecular Formula`[2], "C8H8ClNO")
  # A field only the first record carries comes back NA for the second.
  expect_equal(out$`Catalog ID`, c("EN300-1", NA))
})

test_that("read_library_file sniffs the delimiter of a semicolon CSV", {
  p <- write_tmp(c("name;smiles", "a;CCO"), "csv")
  out <- read_library_file(p)
  expect_equal(ncol(out), 2L)
  expect_equal(out$name, "a")
})

test_that("prepare_library maps, annotates and computes the mass shift", {
  p <- write_tmp(
    c(
      "Compound Name,SMILES,Molecular Formula",
      "Cmp1,C=CC(=O)Nc1ccccc1,C9H9NO",
      "Cmp2,ClCC(=O)Nc1ccccc1,C8H8ClNO"
    ),
    "csv"
  )
  res <- prepare_library(p)

  expect_equal(nrow(res$compounds), 2L)
  expect_equal(res$compounds$warhead, c("acrylamide", "chloroacetamide"))

  # The whole point: a number the operator no longer types by hand.
  expect_equal(res$compounds$delta_formula[2], "C8H7NO")
  expect_false(any(is.na(res$compounds$delta_mass_monoiso)))
  expect_true(all(res$compounds$mw_monoiso > 0))
})

test_that("prepare_library reports problems instead of throwing", {
  p <- write_tmp(
    c(
      "Compound Name,SMILES",
      "Cmp1,C=CC(=O)N",
      ",CCO",
      "Cmp1,CCC",
      "Cmp9,"
    ),
    "csv"
  )
  res <- prepare_library(p)

  # The nameless row and the duplicate are dropped, with a sentence each.
  expect_equal(sort(res$compounds$name), c("Cmp1", "Cmp9"))
  expect_true(any(grepl("no name", res$issues)))
  expect_true(any(grepl("duplicate", res$issues)))
  expect_true(any(grepl("warhead", res$issues)))
})

test_that("a nameless row falls back to its catalogue number", {
  p <- write_tmp(
    c("Compound Name,Catalog ID,SMILES", ",EN300-7,CCO"),
    "csv"
  )
  res <- prepare_library(p)
  expect_equal(res$compounds$name, "EN300-7")
})

test_that("an empty file is reported, not crashed on", {
  p <- write_tmp("name,smiles", "csv")
  res <- prepare_library(p)
  expect_equal(nrow(res$compounds), 0L)
  expect_true(length(res$issues) > 0L)
})

test_that("importing a library writes its compounds and refuses a repeat", {
  path <- new_campaign()
  p <- write_tmp(
    c(
      "Compound Name,SMILES,Molecular Formula",
      "Cmp1,C=CC(=O)Nc1ccccc1,C9H9NO",
      "Cmp2,ClCC(=O)Nc1ccccc1,C8H8ClNO"
    ),
    "csv"
  )
  res <- prepare_library(p)

  id <- import_library(path, res$compounds, name = "Covalent set",
                       vendor = "Enamine", source_file = p)
  expect_true(is.numeric(id) || is.integer(id))

  cmp <- campaign_query(path, "SELECT * FROM compound ORDER BY name")
  expect_equal(nrow(cmp), 2L)
  expect_equal(cmp$name, c("Cmp1", "Cmp2"))
  expect_equal(cmp$warhead, c("acrylamide", "chloroacetamide"))
  expect_true(all(cmp$delta_mass_monoiso > 0))

  lib <- campaign_query(path, "SELECT * FROM compound_library")
  expect_equal(lib$vendor, "Enamine")
  expect_equal(nchar(lib$source_sha256), 64L)

  expect_error(
    import_library(path, res$compounds, name = "Covalent set"),
    "already in this campaign"
  )
  expect_error(
    import_library(path, res$compounds, name = ""),
    "needs a name"
  )
})

test_that("FASTA is parsed, and only the first record", {
  f <- parse_fasta(paste(
    ">sp|P12345|TEST_HUMAN Test protein",
    "MKTCCAYK",
    "LLSW",
    ">sp|P99999|OTHER",
    "AAAA",
    sep = "\n"
  ))
  expect_equal(f$sequence, "MKTCCAYKLLSW")
  expect_match(f$header, "P12345")

  expect_null(parse_fasta(""))
  expect_null(parse_fasta(">header only"))
})

test_that("sequence mass and residue counts are computed", {
  # Glycine alone: residue 57.02146 plus water.
  expect_equal(sequence_mass("G", "monoiso"), 57.02146 + 18.0105646,
               tolerance = 1e-6)
  expect_equal(count_residues("MKTCCAYK", "C"), 2L)
  expect_equal(count_residues("MKTCCAYK", "K"), 2L)
  expect_equal(count_residues("", "C"), 0L)
  # An unknown letter means the mass cannot be claimed.
  expect_true(is.na(sequence_mass("MKTXCC")))
})

test_that("adding a target lists its modifiable residues", {
  path <- new_campaign()
  id <- add_target(
    path, name = "RACA", uniprot = "P12345", sequence = "MKTCCAYK"
  )
  expect_true(is.numeric(id) || is.integer(id))

  tgt <- campaign_query(path, "SELECT * FROM target")
  expect_equal(tgt$name, "RACA")
  expect_equal(tgt$sequence, "MKTCCAYK")
  expect_equal(tgt$sequence_length, 8L)

  res <- campaign_query(
    path, "SELECT * FROM target_residue ORDER BY position"
  )
  # M K T C C A Y K -> K2 T3 C4 C5 Y7 K8 are listed; M and A are not.
  expect_equal(res$aa, c("K", "T", "C", "C", "Y", "K"))
  expect_equal(res$position, c(2L, 3L, 4L, 5L, 7L, 8L))
  expect_true(all(res$selected == 0L))
  expect_true(all(res$source == "sequence"))

  expect_error(add_target(path, name = "RACA"), "already in this campaign")
  expect_error(add_target(path, name = " "), "needs a name")
})

test_that("a target without a sequence is still recorded", {
  path <- new_campaign()
  add_target(path, name = "Unknown target", declared_masses = "50122")
  tgt <- campaign_query(path, "SELECT * FROM target")
  expect_equal(tgt$declared_masses, "50122")
  expect_equal(nrow(campaign_query(path, "SELECT * FROM target_residue")), 0L)
})
