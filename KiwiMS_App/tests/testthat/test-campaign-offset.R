# How a structure's residue numbering relates to the campaign's sequence.
#
# The campaign numbers a residue by where it falls in the sequence it was
# given; a structure numbers it however its author chose. Everything here
# exists to make that relationship explicit instead of hoping it is the
# identity, which it usually is not: the three real cases below -- a cleaved
# His-tag, a kinase-domain construct, and a chain matched against the wrong
# record of a FASTA -- all came from files that import cleanly today and
# would all have been silently misnumbered.

box::use(
  app / logic / campaign_structure[sequence_offset, structure_residues],
)

# A PDB line is fixed columns, and a test that builds one by pasting is a
# test that drifts. This places every field where the format says it goes,
# so a residue written here is a residue a real parser would read.
atom <- function(serial, atom_name, res3, chain, resno,
                 alt = " ", icode = " ", record = "ATOM  ") {
  paste0(
    record,
    formatC(serial, width = 5),
    " ",
    formatC(atom_name, width = -4),
    alt,
    formatC(res3, width = -3),
    " ",
    chain,
    formatC(resno, width = 4),
    icode,
    "   ",
    "  10.000  10.000  10.000  1.00 20.00           C"
  )
}

# A CA trace for a run of residues, numbered from `start`.
trace <- function(seq, chain = "A", start = 1L, three = NULL) {
  codes <- strsplit(seq, "")[[1]]
  names3 <- c(
    A = "ALA", R = "ARG", N = "ASN", D = "ASP", C = "CYS", Q = "GLN",
    E = "GLU", G = "GLY", H = "HIS", I = "ILE", L = "LEU", K = "LYS",
    M = "MET", F = "PHE", P = "PRO", S = "SER", T = "THR", W = "TRP",
    Y = "TYR", V = "VAL"
  )
  if (!is.null(three)) {
    names3[names(three)] <- three
  }
  vapply(
    seq_along(codes),
    function(i) {
      atom(i, "CA", names3[[codes[i]]], chain, start + i - 1L)
    },
    ""
  )
}

test_that("a structure numbered from one gives offset zero", {
  pdb <- trace("MACDEFGHIK")
  res <- structure_residues(pdb, "pdb")

  expect_equal(nrow(res), 10L)
  expect_equal(res$aa, strsplit("MACDEFGHIK", "")[[1]])
  expect_equal(res$resno, 1:10)

  off <- sequence_offset(res, "MACDEFGHIK")
  expect_equal(nrow(off), 1L)
  expect_equal(off$offset, 0L)
  expect_equal(off$agreement, 1)
})

test_that("a cleaved tag shows up as a negative offset", {
  # The structure holds the mature protein; the campaign was given the
  # construct that was expressed. This is 6OIM against its own FASTA.
  mature <- "MACDEFGHIKLMNPQRSTVWY"
  res <- structure_residues(trace(mature), "pdb")

  off <- sequence_offset(res, paste0("MKHHHHHHHDEVDG", mature))
  expect_equal(off$offset, -14L)
  expect_equal(off$agreement, 1)
})

test_that("a domain construct shows up as a large positive offset", {
  # 4G5J is the EGFR kinase domain numbered by full-length EGFR: the
  # structure starts at 695 while the sequence given starts at 1.
  domain <- "MACDEFGHIKLMNPQRSTVWY"
  res <- structure_residues(trace(domain, start = 695L), "pdb")

  off <- sequence_offset(res, domain)
  expect_equal(off$offset, 694L)
  expect_equal(off$matched, nrow(res))
})

test_that("a disordered loop costs the residues it swallowed and no more", {
  # The author numbers by the construct, so a gap removes residues without
  # moving the offset. An alignment that insisted on contiguity would
  # either fail here or shift everything after the gap.
  seq <- "MACDEFGHIKLMNPQRSTVWY"
  front <- trace(substr(seq, 1, 6), start = 101L)
  back <- trace(substr(seq, 13, 21), start = 113L)

  res <- structure_residues(c(front, back), "pdb")
  expect_equal(nrow(res), 15L)
  expect_false(any(res$resno %in% 107:112))

  off <- sequence_offset(res, seq)
  expect_equal(off$offset, 100L)
  expect_equal(off$matched, 15L)
  expect_equal(off$agreement, 1)
})

test_that("each chain gets its own offset", {
  seq <- "MACDEFGHIKLMNPQRSTVWY"
  res <- structure_residues(
    c(trace(seq, chain = "A", start = 1L),
      trace(seq, chain = "B", start = 501L)),
    "pdb"
  )

  off <- sequence_offset(res, seq)
  expect_equal(off$chain, c("A", "B"))
  expect_equal(off$offset, c(0L, 500L))
  expect_true(all(off$agreement == 1))
})

test_that("a sequence that is not this protein reports low agreement", {
  # 6LU7 chain A against the first record of its FASTA, which is the
  # inhibitor peptide rather than the protease: 0.98% agreement. Nothing
  # here refuses the file -- deciding it is the wrong accession is a
  # judgement for whoever is reading the number.
  res <- structure_residues(trace("MACDEFGHIKLMNPQRSTVWY"), "pdb")

  off <- sequence_offset(res, "AQQQQQQQQQ")
  expect_equal(nrow(off), 1L)
  expect_lt(off$agreement, 0.1)

  # Not one letter in common: no vote is cast at all.
  expect_equal(nrow(sequence_offset(structure_residues(trace("MACD"), "pdb"),
                                    "QQQQ")), 0L)
})

test_that("selenomethionine counts as methionine", {
  seq <- "MACDEFGHIKM"
  pdb <- trace(seq, three = c(M = "MSE"))
  pdb <- sub("^ATOM  ", "HETATM", pdb)

  res <- structure_residues(pdb, "pdb")
  expect_equal(sum(res$aa == "M"), 2L)
  expect_equal(sequence_offset(res, seq)$agreement, 1)
})

test_that("waters and ligands are not residues", {
  pdb <- c(
    trace("MACDEFGHIK"),
    atom(90, "O", "HOH", "A", 2001L, record = "HETATM"),
    atom(91, "C1", "STI", "A", 3001L, record = "HETATM")
  )

  res <- structure_residues(pdb, "pdb")
  expect_equal(nrow(res), 10L)
  expect_false(any(res$resno > 10L))
})

test_that("an alternate conformation is one residue, not two", {
  pdb <- c(
    atom(1, "CA", "CYS", "A", 12L, alt = "A"),
    atom(2, "CA", "CYS", "A", 12L, alt = "B"),
    atom(3, "CA", "LYS", "A", 13L)
  )

  res <- structure_residues(pdb, "pdb")
  expect_equal(nrow(res), 2L)
  expect_equal(res$resno, c(12L, 13L))
})

test_that("a residue behind an insertion code casts no vote", {
  # 100A cannot be explained by a constant offset, so letting it vote would
  # only add noise to the tally it cannot join.
  pdb <- c(
    trace("MACDEFGHIK", start = 100L),
    atom(99, "CA", "TRP", "A", 100L, icode = "A")
  )

  res <- structure_residues(pdb, "pdb")
  expect_equal(nrow(res), 10L)
  expect_false("W" %in% res$aa)
})

test_that("only the first model of an NMR ensemble is read", {
  # 2K39 is ubiquitin as 20 models of the same 76 residues. Reading them
  # all would give one residue twenty votes and report twenty times the
  # residues the protein has.
  one <- trace("MACDEFGHIK")
  pdb <- c("MODEL        1", one, "ENDMDL",
           "MODEL        2", one, "ENDMDL")

  res <- structure_residues(pdb, "pdb")
  expect_equal(nrow(res), 10L)
})

test_that("mmCIF reads the same residues as PDB", {
  cif <- c(
    "data_TEST",
    "#",
    "loop_",
    "_atom_site.group_PDB",
    "_atom_site.id",
    "_atom_site.label_atom_id",
    "_atom_site.label_alt_id",
    "_atom_site.label_comp_id",
    "_atom_site.label_asym_id",
    "_atom_site.label_seq_id",
    "_atom_site.pdbx_PDB_ins_code",
    "_atom_site.auth_seq_id",
    "_atom_site.auth_asym_id",
    "_atom_site.pdbx_PDB_model_num",
    "ATOM 1 CA . MET A 1 ? 101 A 1",
    "ATOM 2 N  . ALA A 2 ? 102 A 1",
    "ATOM 3 CA . ALA A 2 ? 102 A 1",
    "ATOM 4 CA A CYS A 3 ? 103 A 1",
    "ATOM 5 CA B CYS A 3 ? 103 A 1",
    "HETATM 6 CA . MSE A 4 ? 104 A 1",
    "HETATM 7 O  . HOH A . ? 201 A 1",
    "ATOM 8 CA . MET A 1 ? 101 A 2",
    "#"
  )

  res <- structure_residues(cif, "cif")
  expect_equal(res$aa, c("M", "A", "C", "M"))
  expect_equal(res$resno, 101:104)
  # auth_asym_id, not label_asym_id: the author numbering is what the
  # viewer shows and what an operator types into a selection.
  expect_equal(unique(res$chain), "A")

  expect_equal(sequence_offset(res, "MACM")$offset, 100L)
})

test_that("a file with no coordinates gives no residues and no offset", {
  for (text in list("", "HEADER    NOTHING", c("data_X", "#"))) {
    expect_equal(nrow(structure_residues(text, "pdb")), 0L)
    expect_equal(nrow(structure_residues(text, "cif")), 0L)
  }

  res <- structure_residues(trace("MACDEFGHIK"), "pdb")
  expect_equal(nrow(sequence_offset(res, "")), 0L)
  expect_equal(nrow(sequence_offset(structure_residues("", "pdb"), "MACD")), 0L)
})

test_that("the sequence is read the way the rest of the campaign reads it", {
  # record_sequence_residues() strips anything that is not a letter and
  # upper-cases the rest. An offset computed against a differently-cleaned
  # sequence would point at the wrong row of target_residue.
  res <- structure_residues(trace("MACDEFGHIK"), "pdb")

  expect_equal(
    sequence_offset(res, "macd efghik\n")$offset,
    sequence_offset(res, "MACDEFGHIK")$offset
  )
  expect_equal(sequence_offset(res, c("MACDE", "FGHIK"))$offset, 0L)
})

test_that("a tie between two offsets resolves to the same one every time", {
  # MW appears twice in the sequence, so offsets -5 and 0 are each backed
  # by two votes. table() orders its names by value rather than by the
  # order the votes arrived, so the smaller offset wins -- arbitrary, but
  # arbitrary the same way on every machine and every read of the file.
  res <- structure_residues(trace("MW"), "pdb")

  off <- sequence_offset(res, "MWQQQMW")
  expect_equal(off$matched, 2L)
  expect_equal(off$offset, -5L)
  expect_equal(off$offset, sequence_offset(res, "MWQQQMW")$offset)
})
