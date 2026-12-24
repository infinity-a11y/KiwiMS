# Structure files for a campaign's targets.
#
# Two things are worth protecting here. One is that a bad upload is refused
# while the operator can still fix it, rather than becoming a blank viewer
# later. The other is that highlighting selects residues by name and never
# by position -- the campaign numbers residues from the sequence it was
# given, a structure numbers them however its author chose, and a test is
# the only thing that stops someone "helpfully" wiring the two together.

box::use(
  app / logic / campaign_db[campaign_query, create_campaign_db],
  app / logic / campaign_import[add_target],
  app / logic / campaign_structure,
)

cs <- campaign_structure

# A two-atom cysteine, which is all NGL needs to have something to draw.
mini_pdb <- paste(
  c(
    "HEADER    TEST STRUCTURE",
    paste0(
      "ATOM      1  N   CYS A  12      11.104  13.207  10.000",
      "  1.00 20.00           N"
    ),
    paste0(
      "ATOM      2  SG  CYS A  12      12.104  14.207  11.000",
      "  1.00 20.00           S"
    ),
    "END"
  ),
  collapse = "\n"
)

write_pdb <- function(dir, name = "mini.pdb", text = mini_pdb) {
  file <- file.path(dir, name)
  writeLines(text, file)
  file
}

new_campaign_file <- function(name, envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  file <- file.path(dir, paste0(name, ".kiwicamp"))
  create_campaign_db(file, name = name)
  file
}

test_that("a file name decides the format, and only a known one does", {
  expect_equal(cs$structure_format("protein.pdb"), "pdb")
  expect_equal(cs$structure_format("PROTEIN.PDB"), "pdb")
  expect_equal(cs$structure_format("7xyz.cif"), "cif")
  expect_equal(cs$structure_format("model.mmcif"), "mmcif")

  # Binary formats are refused by name: NGL cannot read them, and the bytes
  # would have to survive a round trip through the campaign file first.
  expect_true(is.na(cs$structure_format("model.mmtf")))
  expect_true(is.na(cs$structure_format("model.bcif")))
  expect_true(is.na(cs$structure_format("notes.txt")))
  expect_true(is.na(cs$structure_format("noextension")))

  # Nothing here may error on the empty states a file input produces.
  expect_true(is.na(cs$structure_format(NULL)))
  expect_true(is.na(cs$structure_format(NA)))
  expect_true(is.na(cs$structure_format(character(0))))
})

test_that("the accepted extensions and the known formats agree", {
  expect_equal(cs$structure_accept(), paste0(".", cs$structure_formats()))
  expect_true("pdb" %in% cs$structure_formats())
  expect_false("mmtf" %in% cs$structure_formats())
})

test_that("a good structure file is read into bytes with its format", {
  dir <- withr::local_tempdir()
  up <- cs$read_structure_upload(write_pdb(dir), "mini.pdb")

  expect_equal(up$format, "pdb")
  expect_equal(up$source, "mini.pdb")
  expect_true(is.raw(up$bytes))
  expect_gt(length(up$bytes), 0)
  expect_match(up$text, "ATOM")
})

test_that("the upload keeps the name the operator uploaded, not the temp one", {
  dir <- withr::local_tempdir()
  # Shiny hands over a temp path and the real name separately; provenance
  # has to come from the name, or every campaign records "0.pdb".
  file <- write_pdb(dir, "0.pdb")
  up <- cs$read_structure_upload(file, "KRAS_G12C_6OIM.pdb")
  expect_equal(up$source, "KRAS_G12C_6OIM.pdb")
  expect_equal(up$format, "pdb")
})

test_that("a bad upload is refused, and says which part is wrong", {
  dir <- withr::local_tempdir()

  wrong_ext <- file.path(dir, "notes.txt")
  writeLines("hello", wrong_ext)
  expect_error(
    cs$read_structure_upload(wrong_ext, "notes.txt"),
    "must be one of"
  )

  empty <- file.path(dir, "empty.pdb")
  file.create(empty)
  expect_error(cs$read_structure_upload(empty, "empty.pdb"), "empty")

  # A PDB with no coordinates renders a blank stage rather than an error,
  # which is the failure this check exists to prevent.
  no_atoms <- file.path(dir, "header.pdb")
  writeLines(c("HEADER    NOTHING", "REMARK  no coordinates here"), no_atoms)
  expect_error(cs$read_structure_upload(no_atoms, "header.pdb"), "No atom")

  binary <- file.path(dir, "binary.pdb")
  writeBin(as.raw(c(1L, 0L, 2L, 3L)), binary)
  expect_error(cs$read_structure_upload(binary, "binary.pdb"), "binary")
})

test_that("an mmCIF is recognised by its atom site loop, not by ATOM lines", {
  dir <- withr::local_tempdir()
  cif <- file.path(dir, "model.cif")
  writeLines(
    c("data_TEST", "loop_", "_atom_site.group_PDB", "ATOM", "#"),
    cif
  )
  up <- cs$read_structure_upload(cif, "model.cif")
  expect_equal(up$format, "cif")

  # A CIF without an atom site loop carries no coordinates.
  bare <- file.path(dir, "bare.cif")
  writeLines(c("data_TEST", "_entry.id TEST"), bare)
  expect_error(cs$read_structure_upload(bare, "bare.cif"), "No atom")
})

test_that("a stored structure comes back as the text the viewer is given", {
  db <- new_campaign_file("Structure read")
  dir <- withr::local_tempdir()
  up <- cs$read_structure_upload(write_pdb(dir), "mini.pdb")

  id <- add_target(
    db, name = "RACA", sequence = "MKTCCAYK",
    structure = up$bytes, structure_format = up$format,
    structure_source = up$source
  )

  got <- cs$structure_text(db, id)
  expect_false(is.null(got))
  expect_equal(got$format, "pdb")
  expect_equal(got$name, "RACA")
  # Byte-for-byte what was uploaded: the viewer parses this text, so any
  # mangling in the round trip shows up as a wrong or missing structure.
  expect_equal(got$text[[1]], up$text)
  # And never a single string: NGLVieweR reads one short string with no
  # newline as a PDB accession and fetches it from RCSB. Length > 1 is the
  # only thing that makes the file branch unconditional, so the app cannot
  # be made to reach the network by what is in a campaign file.
  expect_gt(length(got$text), 1L)
  expect_equal(
    NGLVieweR::NGLVieweR(got$text, format = got$format)$x$structures[[1]]$type,
    "file"
  )
})

test_that("a structure NGL would read as an accession never reaches it", {
  # The hole this closes: NGLVieweR("HETATM") builds rcsb://HETATM.pdb and
  # the widget goes to files.rcsb.org, in an app that is meant to be
  # entirely offline. A truncated download is the realistic way to get such
  # a file. It is refused at upload, and anything already stored is made
  # safe by structure_text() returning more than one element.
  expect_equal(
    NGLVieweR::NGLVieweR("HETATM", format = "pdb")$x$structures[[1]]$type,
    "code"
  )

  dir <- withr::local_tempdir()
  for (junk in c("HETATM", "ATOM", "ATOM\n")) {
    file <- file.path(dir, "truncated.pdb")
    writeBin(charToRaw(junk), file)
    expect_error(
      cs$read_structure_upload(file, "truncated.pdb"),
      "No atom records"
    )
  }

  # A real record is still accepted, including one with no trailing newline.
  file <- file.path(dir, "one_atom.pdb")
  writeBin(charToRaw(substr(mini_pdb, 1, nchar(mini_pdb) - 4)), file)
  expect_silent(cs$read_structure_upload(file, "one_atom.pdb"))
})

test_that("a structure with a non-UTF-8 byte is read, not called empty", {
  # Modelling software writes a Latin-1 byte into an author or REMARK line
  # often enough to matter. Declaring those bytes UTF-8 gives grepl() a
  # string it refuses to match, so the file came back as "No atom records in
  # that file" -- about a file that is nothing but atom records.
  dir <- withr::local_tempdir()
  file <- file.path(dir, "latin1.pdb")
  bytes <- c(
    charToRaw("REMARK   1 AUTHOR Jos"), as.raw(0xE9), charToRaw("\n"),
    charToRaw(mini_pdb)
  )
  writeBin(bytes, file)

  up <- cs$read_structure_upload(file, "latin1.pdb")
  expect_match(up$text, "ATOM")
  expect_true(validUTF8(up$text))
  # The raw bytes are stored unchanged; only the text handed to the widget
  # is sanitised, so nothing is lost from the operator's file.
  expect_equal(up$bytes, bytes)
})

test_that("a target saved without a structure reports none, rather than empty", {
  db <- new_campaign_file("No structure")
  # add_target() writes raw(0) rather than NULL, so a length-zero blob is
  # the shape "no structure" actually takes in the database.
  id <- add_target(db, name = "RACA", sequence = "MKTCCAYK")

  expect_null(cs$structure_text(db, id))
  expect_equal(nrow(cs$structure_targets(db)), 0L)

  # And an id that is not in the campaign at all.
  expect_null(cs$structure_text(db, 999L))
})

test_that("only the targets that carry a structure are offered", {
  db <- new_campaign_file("Mixed targets")
  dir <- withr::local_tempdir()
  up <- cs$read_structure_upload(write_pdb(dir), "mini.pdb")

  add_target(db, name = "No structure", sequence = "MKTCC")
  with_id <- add_target(
    db, name = "Has structure", sequence = "MKTCC",
    structure = up$bytes, structure_format = "pdb",
    structure_source = "mini.pdb"
  )

  got <- cs$structure_targets(db)
  expect_equal(nrow(got), 1L)
  expect_equal(got$name, "Has structure")
  expect_equal(got$target_id, with_id)
  expect_equal(got$format, "pdb")
  # The listing reports size without reading the structure itself.
  expect_equal(got$bytes, length(up$bytes))
  expect_false("structure" %in% names(got))
})

test_that("residue classes become a selection by name, never by position", {
  expect_equal(cs$residue_selection("C"), "CYS")
  expect_equal(cs$residue_selection(c("C", "K")), "CYS or LYS")
  expect_equal(cs$residue_selection(c("c", "y")), "CYS or TYR")

  # No digits anywhere: the campaign's residue positions index the sequence
  # it was given, which agrees with a structure's own numbering only by
  # luck. Selecting by chemistry is a question both sides answer alike.
  #
  # unname(), not names(): residue_choices() is setNames(codes, labels), so
  # names() hands over "Cysteine" and the rest, which residue_selection()
  # does not recognise -- it returns "none" and the assertion passes however
  # the function is rewritten. The codes are what the checkbox group sends.
  every_class <- unname(cs$residue_choices())
  expect_equal(cs$residue_selection(every_class), "CYS or LYS or SER or TYR or THR or HIS")
  expect_false(grepl("[0-9]", cs$residue_selection(every_class)))

  # Nothing selected must select nothing, not everything.
  expect_equal(cs$residue_selection(character(0)), "none")
  expect_equal(cs$residue_selection(NULL), "none")
  expect_equal(cs$residue_selection("Z"), "none")
})

test_that("the residue classes offered match the ones the campaign records", {
  # record_sequence_residues() lists C, K, S, Y, T and H. If the viewer
  # offered a class the campaign never records, it would highlight sites
  # that appear nowhere in the candidate table.
  expect_setequal(
    unname(cs$residue_choices()),
    c("C", "K", "S", "Y", "T", "H")
  )
  expect_true(all(nzchar(names(cs$residue_choices()))))
})

test_that("the representation and colour menus are usable as choices", {
  reps <- cs$representation_choices()
  cols <- cs$color_choices()

  expect_true(length(reps) > 1)
  expect_true(all(nzchar(names(reps))))
  expect_true("cartoon" %in% reps)
  expect_true("surface" %in% reps)
  expect_true(all(nzchar(names(cols))))
  # No duplicate values, which would make a select input ambiguous.
  expect_equal(anyDuplicated(reps), 0L)
  expect_equal(anyDuplicated(cols), 0L)
})
