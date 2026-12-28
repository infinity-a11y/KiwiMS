# Which cysteine on a target is worth aiming a covalent warhead at.
#
# This is a ranking, not an answer. Every number here is measured from the
# structure the campaign was given, and a structure is one conformation of
# one construct in one crystal: a cysteine buried in that snapshot may be
# exposed in solution, and a cysteine the model likes may be chemically
# inert for reasons no geometry shows. The module exists so an operator
# starts with the four or five cysteines worth a plate rather than with all
# nineteen, and it is wrong to read it as more than that.
#
# Nothing here reaches the network and nothing new is installed. The whole
# of it is arithmetic over the atom table campaign_structure already parses.

box::use(
  stats[dist, setNames],
)

box::use(
  app / logic / campaign_db[campaign_query, with_campaign_tx],
  app / logic / campaign_structure[sequence_offset, structure_atoms,
                                   structure_residues, structure_text],
)

# Bondi van der Waals radii, in angstrom. The elements a protein structure
# actually contains plus selenium, which selenomethionine brings with it.
VDW <- c(H = 1.20, C = 1.70, N = 1.55, O = 1.52, S = 1.80, SE = 1.90,
         P = 1.80, F = 1.47, CL = 1.75, BR = 1.85, I = 1.98)

# The radius of a water, which is what "solvent accessible" means.
PROBE <- 1.4

# Points per sphere in the Shrake-Rupley count. Shrake and Rupley used 92;
# modern implementations use a few hundred. 200 puts the error on a single
# atom well under a square angstrom, which is far finer than the question
# being asked, and keeps a 20-cysteine protein under a second.
SPHERE_POINTS <- 200L

# Two SG atoms this close are a disulfide. A disulfide bond is 2.05 A; the
# nearest two free cysteines get in a folded protein is well over 3. The
# cutoff is generous on purpose -- a strained bond in a mediocre structure
# should still be caught, because the cost of missing one is ranking a
# cysteine that is not free to react.
DISULFIDE_MAX <- 2.5

# CovCysPredictor, Reimer et al., J Chem Inf Model 2025;65(2):544-553
# (doi:10.1021/acs.jcim.4c01281), Novartis, Apache-2.0. The published model
# is a logistic regression and these twenty-four numbers are the whole of
# it -- the repository ships them as a 306-byte coefficients.json, so
# inlining them here costs nothing and adds no dependency.
#
# One term is missing: any_fpocket, worth 2.7912, which says whether the
# cysteine falls inside a pocket fpocket found. fpocket has no Windows
# build, so KiwiMS cannot compute it. Dropping it subtracts the same
# constant from every cysteine, which leaves the ranking between them
# untouched and makes the published 0.1413 cutoff meaningless. That is why
# this module reports a rank and never a yes or a no.
COVCYS <- list(
  intercept = -6.4907,
  log_exp = 1.0365,
  aa = c(
    G = 0.5901, A = 0.1668, V = -0.2504, L = 0.2643, I = -0.3090,
    P = -0.3429, M = -0.2541, C = -0.6485, F = 0.3005, Y = 0.2883,
    W = 1.0838, H = 0.7619, K = 0.1071, R = 0.0143, Q = -0.1464,
    N = 0.0996, E = -0.0117, D = -0.3649, S = 0.2423, T = -0.0546
  )
)

# The radius of the neighbourhood the model counts residues in. Measured
# from the cysteine's SG to each residue's CA -- not CA to CA, which is
# what the name "neighbouring residues" suggests and is not what the
# published code does.
NEIGHBOUR_RADIUS <- 8.0

SCORE_METHOD <- "CovCysPredictor-1.0 rank (no fpocket term)"

# sphere_points(): points spread evenly over the unit sphere ----
#
# The golden-section spiral. Exact even spacing on a sphere is an unsolved
# problem for most point counts; this is within a percent of it, is one
# line of arithmetic, and -- the part that matters for a reproducible
# score -- gives the identical set of points on every run and every machine.
sphere_points <- function(n = SPHERE_POINTS) {
  i <- seq_len(n) - 0.5
  phi <- acos(1 - 2 * i / n)
  theta <- pi * (1 + sqrt(5)) * i
  cbind(cos(theta) * sin(phi), sin(theta) * sin(phi), cos(phi))
}

radii <- function(element) {
  r <- unname(VDW[element])
  # An element the table does not list is almost always a metal or a
  # modified residue's exotic atom. Carbon is the commonest radius in a
  # protein and the error from using it is a fraction of an angstrom.
  r[is.na(r)] <- VDW[["C"]]
  r
}

# atom_sasa(): solvent accessible surface of chosen atoms ----
#
# Shrake-Rupley: roll a water over each atom's expanded sphere and count
# the points it can still touch. Only the atoms named in `which` are
# measured, because this module asks about a dozen SG atoms rather than
# about every atom in the protein, and measuring the dozen is a hundred
# times less work.
atom_sasa <- function(atoms, which, points = sphere_points()) {
  r <- radii(atoms$element) + PROBE
  xyz <- as.matrix(atoms[c("x", "y", "z")])
  reach <- max(r) + max(r[which])

  vapply(which, function(i) {
    d2 <- colSums((t(xyz) - xyz[i, ])^2)
    near <- which(d2 <= reach^2 & d2 > 0)
    if (!length(near)) {
      return(4 * pi * r[i]^2)
    }
    # The test sphere, then one neighbour at a time: a point is buried as
    # soon as any neighbour covers it, so the surviving points can only
    # shrink and most neighbours are tested against a handful of them.
    test <- points * r[i]
    test <- cbind(test[, 1] + xyz[i, 1], test[, 2] + xyz[i, 2],
                  test[, 3] + xyz[i, 3])
    open <- rep(TRUE, nrow(test))
    for (j in near) {
      if (!any(open)) {
        break
      }
      live <- which(open)
      inside <- (test[live, 1] - xyz[j, 1])^2 +
        (test[live, 2] - xyz[j, 2])^2 +
        (test[live, 3] - xyz[j, 3])^2 < r[j]^2
      open[live[inside]] <- FALSE
    }
    4 * pi * r[i]^2 * sum(open) / nrow(test)
  }, numeric(1))
}

# score_cysteines(): rank the free cysteines of one structure ----
#
# One row per cysteine, best first. The columns are the measurements, not
# the verdict: an operator who disagrees with the ranking can read why.
#
#   chain, resno   where the structure says the cysteine is
#   sasa           solvent accessible surface of SG, square angstrom
#   disulfide      SG within 2.5 A of another SG
#   neighbours     residues with a CA within 8 A of SG
#   basic          how many of those are lysine, arginine or histidine
#   ligand         distance to the nearest non-water heteroatom, or NA
#   score          CovCysPredictor's logistic score, rank only
#
#' @export
score_cysteines <- function(text, format = "pdb") {
  empty <- data.frame(
    chain = character(), resno = integer(), sasa = numeric(),
    disulfide = logical(), neighbours = integer(), basic = integer(),
    ligand = numeric(), score = numeric(), stringsAsFactors = FALSE
  )

  atoms <- structure_atoms(text, format)
  atoms <- atoms[is.finite(atoms$x) & is.finite(atoms$y) & is.finite(atoms$z), ,
                 drop = FALSE]
  if (!nrow(atoms)) {
    return(empty)
  }

  # Everything that is not the protein comes out before the surface is
  # measured. Leaving a bound ligand in buries the very cysteine it is
  # bound to, so a co-crystal -- the one structure that proves a cysteine
  # is ligandable -- would score as the least ligandable in the file.
  # Waters do the same thing more weakly and to everything at once.
  residues <- structure_residues(text, format)
  key <- function(df) paste(df$chain, df$resno, sep = ":")
  protein <- atoms[key(atoms) %in% key(residues), , drop = FALSE]
  hetero <- atoms[!key(atoms) %in% key(residues) & atoms$res3 != "HOH" &
                    atoms$element != "H", , drop = FALSE]

  sg <- which(protein$name == "SG" & protein$res3 == "CYS")
  if (!length(sg)) {
    return(empty)
  }
  xyz <- as.matrix(protein[c("x", "y", "z")])
  sg_xyz <- xyz[sg, , drop = FALSE]

  # Disulfides, as a matrix of SG-to-SG distances. A protein has tens of
  # cysteines at most, so the full matrix is cheaper than being clever.
  d_sg <- as.matrix(dist(sg_xyz))
  diag(d_sg) <- Inf
  bonded <- apply(d_sg, 1, min) < DISULFIDE_MAX

  # The model counts neighbouring residues by type, so each needs its
  # one-letter code. MSE counts as methionine, as it does everywhere else
  # in the campaign.
  three <- setNames(names(COVCYS$aa), c(
    "GLY", "ALA", "VAL", "LEU", "ILE", "PRO", "MET", "CYS", "PHE", "TYR",
    "TRP", "HIS", "LYS", "ARG", "GLN", "ASN", "GLU", "ASP", "SER", "THR"
  ))
  three["MSE"] <- "M"
  ca <- protein[protein$name == "CA" & protein$res3 %in% names(three), ,
                drop = FALSE]
  ca_aa <- unname(three[ca$res3])
  ca_xyz <- as.matrix(ca[c("x", "y", "z")])

  het_xyz <- if (nrow(hetero)) {
    as.matrix(hetero[c("x", "y", "z")])
  } else {
    NULL
  }

  sasa <- atom_sasa(protein, sg)

  per <- lapply(seq_along(sg), function(k) {
    here <- sg_xyz[k, ]
    d_ca <- sqrt(colSums((t(ca_xyz) - here)^2))
    near <- ca_aa[d_ca <= NEIGHBOUR_RADIUS]
    near <- near[!is.na(near)]
    counts <- table(factor(near, levels = names(COVCYS$aa)))

    # The published formula, minus the term this machine cannot compute.
    # The cysteine's own CA is 2.8 A from its own SG, so every cysteine
    # counts itself -- as the published code does, and as costs the
    # ranking nothing, since it is the same one for all of them.
    nu <- COVCYS$intercept +
      COVCYS$log_exp * log(sasa[k] + 1) +
      sum(as.numeric(counts) * COVCYS$aa[names(counts)])

    data.frame(
      chain = protein$chain[sg[k]],
      resno = protein$resno[sg[k]],
      sasa = round(sasa[k], 2),
      disulfide = unname(bonded[k]),
      neighbours = length(near),
      basic = sum(near %in% c("K", "R", "H")),
      ligand = if (is.null(het_xyz)) {
        NA_real_
      } else {
        round(min(sqrt(colSums((t(het_xyz) - here)^2))), 2)
      },
      score = round(1 / (1 + exp(-nu)), 4),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, per)
  # A disulfide is a hard filter, not a penalty. A cysteine already in a
  # bond has no free thiol, so no warhead reaches it however exposed it
  # looks -- and the model knows nothing about disulfides, which is why it
  # happily puts a lysozyme cystine at the top of the list. Sorting them
  # last keeps them visible, so an operator sees a structure is
  # disulfide-rich rather than wondering where the cysteines went.
  out[order(out$disulfide, -out$score), , drop = FALSE]
}

# target_ligandability(): score one campaign target's stored structure ----
#
# Returns the table score_cysteines() produced with a `position` column
# added: where each cysteine falls in the sequence the campaign was given,
# which is the number target_residue is keyed by. NA where the structure's
# numbering could not be matched, or where the target has no sequence.
#
# The offset is per chain, so a complex is handled without the operator
# having to know its chains disagree.
#' @export
target_ligandability <- function(path, target_id) {
  st <- structure_text(path, target_id)
  if (is.null(st)) {
    stop("That target has no structure stored.", call. = FALSE)
  }
  out <- score_cysteines(st$text, st$format)
  if (!nrow(out)) {
    return(cbind(out, position = integer(), agreement = numeric()))
  }

  row <- campaign_query(
    path, "SELECT sequence FROM target WHERE target_id = ?",
    params = list(as.integer(target_id))
  )
  sequence <- if (nrow(row)) as.character(row$sequence[[1]]) else NA_character_
  if (is.na(sequence) || !nzchar(sequence)) {
    return(cbind(out, position = NA_integer_, agreement = NA_real_))
  }

  off <- sequence_offset(structure_residues(st$text, st$format), sequence)
  hit <- match(out$chain, off$chain)
  cbind(
    out,
    position = out$resno - off$offset[hit],
    agreement = off$agreement[hit]
  )
}

# store_ligandability(): write the scores onto the campaign's residues ----
#
# UPDATE, never INSERT. record_sequence_residues() already listed every
# cysteine the sequence has, and that list is the campaign's own: a score
# is an annotation on a row that exists, not a new candidate site. A
# cysteine the structure has and the sequence does not -- a tag, a fusion
# partner, the wrong accession -- lands nowhere, and the count returned
# says how many did land.
#
# `source` is set to "structure" so the Residues table can say where a
# number came from, and the measurements go into `rationale` because a
# score with no reasoning behind it is a number nobody can argue with.
#' @export
store_ligandability <- function(path, target_id, scores) {
  scores <- scores[!is.na(scores$position), , drop = FALSE]
  # A homodimer offers the same residue twice, once per chain, and the
  # campaign has one row for it. score_cysteines() has already put the
  # best copy first, so the best observation of a residue is the one
  # kept -- the alternative is that whichever chain the file happened to
  # list last decides what the campaign knows.
  scores <- scores[!duplicated(scores$position), , drop = FALSE]
  if (!nrow(scores)) {
    return(invisible(0L))
  }

  # The structure's own numbering, because that is what the operator will
  # type into the viewer, and it is not the number this row is keyed by.
  rationale <- sprintf(
    "Cys %s%d, SASA %.1f A2, %d residues within %.0f A (%d basic)%s",
    ifelse(nzchar(scores$chain), paste0(scores$chain, "/"), ""), scores$resno,
    scores$sasa, scores$neighbours, NEIGHBOUR_RADIUS, scores$basic,
    ifelse(scores$disulfide, ", in a disulfide",
           ifelse(is.na(scores$ligand), "",
                  sprintf(", %.1f A from a heteroatom", scores$ligand)))
  )
  # A cysteine in a disulfide keeps its measurements and loses its score:
  # the model never saw a disulfide and the number it produces for one is
  # not about reactivity at all.
  score <- ifelse(scores$disulfide, NA_real_, scores$score)

  changed <- with_campaign_tx(path, function(con) {
    sum(unlist(Map(
      function(s, m, r, p, sasa, nb, ba, lig, di) {
        DBI::dbExecute(
          con,
          "UPDATE target_residue
              SET score = ?, score_method = ?, rationale = ?,
                  source = 'structure', sasa = ?, neighbours = ?,
                  basic = ?, ligand_dist = ?, disulfide = ?
            WHERE target_id = ? AND position = ? AND aa = 'C'",
          params = list(s, m, r, sasa, nb, ba, lig, di,
                        as.integer(target_id), as.integer(p))
        )
      },
      score,
      ifelse(scores$disulfide, "disulfide", SCORE_METHOD),
      rationale,
      scores$position,
      # The same numbers the rationale spells out, kept as numbers too: the
      # sentence is for reading, these are for sorting.
      scores$sasa,
      as.integer(scores$neighbours),
      as.integer(scores$basic),
      scores$ligand,
      as.integer(scores$disulfide)
    )))
  })
  invisible(as.integer(changed))
}

# score_method(): what the Residues table should call this number ----
#' @export
score_method <- function() {
  SCORE_METHOD
}
