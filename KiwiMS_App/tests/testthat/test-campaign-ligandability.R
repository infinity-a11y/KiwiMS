# Ranking the cysteines of a target by how ligandable the structure makes
# them look.
#
# The arithmetic is checked against shapes whose answer is known in advance
# -- a lone atom has the surface of a sphere, two sulfurs 2 A apart are a
# disulfide -- because the published model's own validation says nothing
# about whether this implementation of it adds up. What the model is worth
# is a separate question, settled against real structures and recorded in
# the commit that added this.

box::use(
  app / logic / campaign_db[campaign_query, create_campaign_db],
  app / logic / campaign_import[add_target],
  app / logic / campaign_ligandability[score_cysteines, store_ligandability,
                                       target_ligandability],
)

# A PDB ATOM line with coordinates that matter, unlike the numbering tests
# next door where only the columns did.
atom <- function(serial, name, res3, chain, resno, x, y, z,
                 record = "ATOM  ", element = "") {
  paste0(
    record, formatC(serial, width = 5), " ",
    formatC(name, width = -4), " ", formatC(res3, width = -3), " ",
    chain, formatC(resno, width = 4), "    ",
    formatC(round(x, 3), format = "f", digits = 3, width = 8),
    formatC(round(y, 3), format = "f", digits = 3, width = 8),
    formatC(round(z, 3), format = "f", digits = 3, width = 8),
    "  1.00 20.00          ", formatC(element, width = 2)
  )
}

# A cysteine as its backbone plus the thiol sulfur, which is the only atom
# any of this measures.
cys <- function(serial, chain, resno, x, y, z) {
  c(
    atom(serial, "CA", "CYS", chain, resno, x, y, z, element = "C"),
    atom(serial + 1L, "SG", "CYS", chain, resno, x + 2.8, y, z, element = "S")
  )
}

# A sphere of atoms close enough to actually shade what sits at the centre:
# an SG reaches 1.80 + 1.40 = 3.2 A and a CA 1.70 + 1.40 = 3.1, so anything
# past 6.3 A occludes nothing at all. The cube's corners are the far ones,
# which is why the spacing is chosen from them rather than from the faces.
burying_shell <- function(centre = c(0, 0, 0), at = 3, from = 100L) {
  grid <- as.matrix(expand.grid(x = c(-at, 0, at), y = c(-at, 0, at),
                                z = c(-at, 0, at)))
  grid <- grid[rowSums(abs(grid)) > 0, , drop = FALSE]
  vapply(
    seq_len(nrow(grid)),
    function(i) {
      atom(from + i, "CA", "LEU", "A", from + i,
           centre[1] + grid[i, 1], centre[2] + grid[i, 2],
           centre[3] + grid[i, 3], element = "C")
    },
    ""
  )
}

test_that("an all but lone sulfur has the surface the geometry predicts", {
  # A cysteine is never truly alone: its own CA sits 2.8 A away and shades
  # part of the thiol. Two overlapping spheres cut a cap whose size is
  # exact arithmetic, so this checks the count against the geometry rather
  # than against a number read off a previous run.
  r_sg <- 1.80 + 1.4
  r_ca <- 1.70 + 1.4
  d <- 2.8
  buried <- (1 - (r_sg^2 + d^2 - r_ca^2) / (2 * r_sg * d)) / 2

  res <- score_cysteines(cys(1L, "A", 1L, 0, 0, 0))

  expect_equal(nrow(res), 1L)
  expect_equal(res$sasa, 4 * pi * r_sg^2 * (1 - buried), tolerance = 0.01)
})

test_that("a buried sulfur has almost no surface", {
  lone <- score_cysteines(cys(1L, "A", 1L, 0, 0, 0))$sasa
  res <- score_cysteines(c(cys(1L, "A", 1L, -2.8, 0, 0), burying_shell()))

  expect_lt(res$sasa, 0.1 * lone)
})

test_that("a shell too far away shades nothing", {
  # The guard on the test above: at 8 A the shell is outside every radius
  # involved, so a shell that buried the sulfur there would mean the
  # neighbour search, not the geometry, was doing the burying.
  lone <- score_cysteines(cys(1L, "A", 1L, -2.8, 0, 0))$sasa
  res <- score_cysteines(c(cys(1L, "A", 1L, -2.8, 0, 0),
                           burying_shell(at = 8)))

  expect_equal(res$sasa, lone)
})

test_that("two sulfurs a bond apart are a disulfide, and sort last", {
  # 2.05 A is the length of a disulfide bond. Both ends are flagged.
  pdb <- c(
    cys(1L, "A", 10L, 0, 0, 0),
    cys(3L, "A", 20L, 2.05, 0, 0)
  )

  res <- score_cysteines(pdb)
  expect_equal(nrow(res), 2L)
  expect_true(all(res$disulfide))

  # Six angstrom apart is two free cysteines that happen to be near.
  apart <- score_cysteines(c(cys(1L, "A", 10L, 0, 0, 0),
                             cys(3L, "A", 20L, 6, 0, 0)))
  expect_false(any(apart$disulfide))
})

test_that("a cysteine in a disulfide is ranked below every free one", {
  # The model knows nothing about disulfides and would put the exposed
  # cystine first. A bonded thiol has nothing for a warhead to react with,
  # so the filter has to sit in front of the score, not inside it.
  pdb <- c(
    cys(1L, "A", 10L, 0, 0, 0),
    cys(3L, "A", 20L, 2.05, 0, 0),
    cys(5L, "A", 30L, 40, 0, 0)
  )

  res <- score_cysteines(pdb)
  expect_equal(res$disulfide, c(FALSE, TRUE, TRUE))
  expect_equal(res$resno[1], 30L)
})

test_that("neighbours are counted from the sulfur, not from the backbone", {
  # The published model measures each residue's CA against the cysteine's
  # SG. These two tryptophans straddle 8 A from the SG but are both inside
  # 8 A of the CA, so a CA-to-CA count would report three and a correct
  # one reports two -- the cysteine itself included.
  base <- cys(1L, "A", 10L, 0, 0, 0)
  pdb <- c(
    base,
    atom(50L, "CA", "TRP", "A", 50L, 2.8 + 7.0, 0, 0, element = "C"),
    atom(51L, "CA", "TRP", "A", 51L, 2.8 + 9.0, 0, 0, element = "C")
  )

  res <- score_cysteines(pdb)
  expect_equal(res$neighbours, 2L)
})

test_that("lysine, arginine and histidine are counted as basic", {
  pdb <- c(
    cys(1L, "A", 10L, 0, 0, 0),
    atom(50L, "CA", "LYS", "A", 50L, 2.8, 3, 0, element = "C"),
    atom(51L, "CA", "ARG", "A", 51L, 2.8, -3, 0, element = "C"),
    atom(52L, "CA", "HIS", "A", 52L, 2.8, 0, 3, element = "C"),
    atom(53L, "CA", "ASP", "A", 53L, 2.8, 0, -3, element = "C")
  )

  res <- score_cysteines(pdb)
  expect_equal(res$neighbours, 5L)
  expect_equal(res$basic, 3L)
})

test_that("a bound ligand is measured, not counted as protein", {
  # Leaving the ligand in would bury the very cysteine it is bound to, so
  # the structure that proves a cysteine ligandable would score as the
  # least ligandable in the file. It is excluded from the surface and
  # reported as a distance instead.
  lone <- score_cysteines(cys(1L, "A", 10L, 0, 0, 0))
  pdb <- c(
    cys(1L, "A", 10L, 0, 0, 0),
    atom(80L, "C1", "STI", "A", 900L, 2.8 + 1.8, 0, 0,
         record = "HETATM", element = "C")
  )

  res <- score_cysteines(pdb)
  expect_equal(res$sasa, lone$sasa)
  expect_equal(res$ligand, 1.8)
})

test_that("water is neither protein nor ligand", {
  pdb <- c(
    cys(1L, "A", 10L, 0, 0, 0),
    atom(80L, "O", "HOH", "A", 2001L, 2.8 + 3.0, 0, 0,
         record = "HETATM", element = "O")
  )

  res <- score_cysteines(pdb)
  expect_equal(res$sasa, score_cysteines(cys(1L, "A", 10L, 0, 0, 0))$sasa)
  expect_true(is.na(res$ligand))
})

test_that("a structure with no ligand reports no distance", {
  expect_true(is.na(score_cysteines(cys(1L, "A", 10L, 0, 0, 0))$ligand))
})

test_that("with the same neighbours, more surface scores higher", {
  # The model's only continuous term is log(SASA + 1), and it is the
  # smaller of its two voices: a dense neighbourhood is worth far more
  # than an exposed thiol, which is why "exposed outscores buried" is not
  # the claim being tested. Both cysteines below see four leucines, so the
  # residue-count terms cancel and the surface is all that is left.
  #
  # 5 A occludes, because an SG reaches 3.2 and a CA 3.1; 7 A does not.
  ring <- function(resno, at, from) {
    centre <- c(resno * 40, 0, 0)
    c(
      cys(from, "A", resno, centre[1] - 2.8, 0, 0),
      vapply(1:4, function(i) {
        angle <- i * pi / 2
        atom(from + 1L + i, "CA", "LEU", "A", from + 10L + i,
             centre[1], at * cos(angle), at * sin(angle), element = "C")
      }, "")
    )
  }

  res <- score_cysteines(c(ring(1L, 7, 1L), ring(2L, 5, 20L)))

  expect_equal(nrow(res), 2L)
  expect_equal(res$neighbours, c(5L, 5L))
  expect_gt(res$sasa[1], res$sasa[2])
  expect_equal(res$resno[1], 1L)
  expect_gt(res$score[1], res$score[2])
})

test_that("a structure with no cysteine gives an empty table", {
  pdb <- atom(1L, "CA", "ALA", "A", 1L, 0, 0, 0, element = "C")

  res <- score_cysteines(pdb)
  expect_equal(nrow(res), 0L)
  expect_true(all(c("chain", "resno", "sasa", "disulfide", "neighbours",
                    "basic", "ligand", "score") %in% names(res)))
})

test_that("an empty file gives an empty table rather than an error", {
  expect_equal(nrow(score_cysteines("")), 0L)
  expect_equal(nrow(score_cysteines("HEADER   NOTHING")), 0L)
  expect_equal(nrow(score_cysteines(c("data_X", "#"), "cif")), 0L)
})

test_that("mmCIF and PDB of the same atoms score identically", {
  pdb <- c(cys(1L, "A", 10L, 0, 0, 0),
           atom(50L, "CA", "TRP", "A", 50L, 5, 0, 0, element = "C"))
  cif <- c(
    "data_TEST", "#", "loop_",
    "_atom_site.group_PDB", "_atom_site.id", "_atom_site.label_atom_id",
    "_atom_site.label_alt_id", "_atom_site.label_comp_id",
    "_atom_site.label_asym_id", "_atom_site.label_seq_id",
    "_atom_site.pdbx_PDB_ins_code", "_atom_site.Cartn_x",
    "_atom_site.Cartn_y", "_atom_site.Cartn_z", "_atom_site.type_symbol",
    "_atom_site.auth_seq_id", "_atom_site.auth_asym_id",
    "_atom_site.pdbx_PDB_model_num",
    "ATOM 1 CA . CYS A 1 ? 0.000 0.000 0.000 C 10 A 1",
    "ATOM 2 SG . CYS A 1 ? 2.800 0.000 0.000 S 10 A 1",
    "ATOM 3 CA . TRP A 2 ? 5.000 0.000 0.000 C 50 A 1",
    "#"
  )

  expect_equal(score_cysteines(cif, "cif"), score_cysteines(pdb, "pdb"))
})

test_that("a target's scores land on the residues the sequence listed", {
  db <- withr::local_tempfile(fileext = ".kiwicamp")
  create_campaign_db(db, "Ligandability")

  # The structure numbers from 101; the sequence starts at 1. The cysteine
  # the structure calls 103 is position 3 of the sequence, and that is the
  # row the score has to reach.
  sequence <- "MACDEFGHIK"
  pdb <- c(
    atom(1L, "CA", "MET", "A", 101L, 0, 0, 0, element = "C"),
    atom(2L, "CA", "ALA", "A", 102L, 3.8, 0, 0, element = "C"),
    cys(3L, "A", 103L, 7.6, 0, 0),
    atom(5L, "CA", "ASP", "A", 104L, 11.4, 0, 0, element = "C")
  )
  id <- add_target(
    db, name = "RACA", sequence = sequence,
    structure = charToRaw(paste(pdb, collapse = "\n")),
    structure_format = "pdb", structure_source = "test.pdb"
  )

  scored <- target_ligandability(db, id)
  expect_equal(nrow(scored), 1L)
  expect_equal(scored$resno, 103L)
  expect_equal(scored$position, 3L)
  expect_equal(scored$agreement, 1)

  expect_equal(store_ligandability(db, id, scored), 1L)
  row <- campaign_query(
    db, "SELECT * FROM target_residue WHERE position = 3 AND target_id = ?",
    params = list(id)
  )
  expect_equal(nrow(row), 1L)
  expect_equal(row$aa, "C")
  expect_equal(row$source, "structure")
  expect_true(grepl("CovCysPredictor", row$score_method))
  expect_true(grepl("Cys A/103", row$rationale, fixed = TRUE))
  expect_false(is.na(row$score))

  # Every other residue is untouched: a score is an annotation on the
  # campaign's own list, not a second list beside it.
  rest <- campaign_query(
    db, "SELECT * FROM target_residue WHERE position <> 3 AND target_id = ?",
    params = list(id)
  )
  expect_gt(nrow(rest), 0L)
  expect_true(all(is.na(rest$score)))
  expect_true(all(rest$source == "sequence"))
})

test_that("a cysteine the sequence does not have lands nowhere", {
  db <- withr::local_tempfile(fileext = ".kiwicamp")
  create_campaign_db(db, "Stray")

  pdb <- c(
    atom(1L, "CA", "MET", "A", 1L, 0, 0, 0, element = "C"),
    atom(2L, "CA", "ALA", "A", 2L, 3.8, 0, 0, element = "C"),
    cys(3L, "A", 3L, 7.6, 0, 0)
  )
  # The sequence has no cysteine at all, so record_sequence_residues()
  # listed no row for one to land on.
  id <- add_target(
    db, name = "RACA", sequence = "MAD",
    structure = charToRaw(paste(pdb, collapse = "\n")),
    structure_format = "pdb", structure_source = "test.pdb"
  )

  expect_equal(store_ligandability(db, id, target_ligandability(db, id)), 0L)
  expect_equal(
    campaign_query(
      db, "SELECT COUNT(*) AS n FROM target_residue WHERE source = 'structure'"
    )$n,
    0L
  )
})

test_that("a disulfide is stored with its reason and no score", {
  db <- withr::local_tempfile(fileext = ".kiwicamp")
  create_campaign_db(db, "Bonded")

  pdb <- c(cys(1L, "A", 1L, 0, 0, 0), cys(3L, "A", 2L, 2.05, 0, 0))
  id <- add_target(
    db, name = "RACA", sequence = "CC",
    structure = charToRaw(paste(pdb, collapse = "\n")),
    structure_format = "pdb", structure_source = "test.pdb"
  )

  store_ligandability(db, id, target_ligandability(db, id))
  rows <- campaign_query(
    db, "SELECT * FROM target_residue WHERE target_id = ? ORDER BY position",
    params = list(id)
  )
  expect_equal(nrow(rows), 2L)
  expect_true(all(is.na(rows$score)))
  expect_true(all(rows$score_method == "disulfide"))
  expect_true(all(grepl("in a disulfide", rows$rationale)))
})

test_that("a target with no structure says so rather than returning nothing", {
  db <- withr::local_tempfile(fileext = ".kiwicamp")
  create_campaign_db(db, "Bare")
  id <- add_target(db, name = "RACA", sequence = "MACD")

  expect_error(target_ligandability(db, id), "no structure")
})

test_that("a structure with no sequence to match gives no position", {
  db <- withr::local_tempfile(fileext = ".kiwicamp")
  create_campaign_db(db, "Unsequenced")

  pdb <- cys(1L, "A", 42L, 0, 0, 0)
  id <- add_target(
    db, name = "RACA",
    structure = charToRaw(paste(pdb, collapse = "\n")),
    structure_format = "pdb", structure_source = "test.pdb"
  )

  scored <- target_ligandability(db, id)
  expect_equal(nrow(scored), 1L)
  expect_true(is.na(scored$position))
  expect_equal(store_ligandability(db, id, scored), 0L)
})

test_that("each chain of a complex is matched on its own numbering", {
  db <- withr::local_tempfile(fileext = ".kiwicamp")
  create_campaign_db(db, "Complex")

  sequence <- "MACD"
  pdb <- c(
    atom(1L, "CA", "MET", "A", 1L, 0, 0, 0, element = "C"),
    atom(2L, "CA", "ALA", "A", 2L, 3.8, 0, 0, element = "C"),
    cys(3L, "A", 3L, 7.6, 0, 0),
    atom(5L, "CA", "ASP", "A", 4L, 11.4, 0, 0, element = "C"),
    atom(6L, "CA", "MET", "B", 501L, 0, 30, 0, element = "C"),
    atom(7L, "CA", "ALA", "B", 502L, 3.8, 30, 0, element = "C"),
    cys(8L, "B", 503L, 7.6, 30, 0),
    atom(10L, "CA", "ASP", "B", 504L, 11.4, 30, 0, element = "C")
  )
  id <- add_target(
    db, name = "RACA", sequence = sequence,
    structure = charToRaw(paste(pdb, collapse = "\n")),
    structure_format = "pdb", structure_source = "test.pdb"
  )

  scored <- target_ligandability(db, id)
  expect_equal(sort(scored$chain), c("A", "B"))
  # Both chains are the same protein, so both cysteines are position 3 --
  # the one row the campaign has for that residue, written once.
  expect_true(all(scored$position == 3L))
  expect_equal(store_ligandability(db, id, scored), 1L)

  row <- campaign_query(
    db, "SELECT rationale FROM target_residue
          WHERE target_id = ? AND position = 3",
    params = list(id)
  )
  expect_equal(nrow(row), 1L)
  expect_true(grepl("Cys A/3", row$rationale, fixed = TRUE))
})
