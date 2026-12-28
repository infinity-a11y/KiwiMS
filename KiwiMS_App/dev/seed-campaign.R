# seed-campaign.R -- fill a campaign with a synthetic screen.
#
# A real campaign is hundreds of compound x target fits. Producing those from
# instrument data means hundreds of Conversion runs, which is not a test, it
# is a career. This writes the far end of that pipeline directly: targets
# with structures, compound libraries, plates, and the kinetics a screen of
# them would have produced.
#
#   Rscript dev/seed-campaign.R <campaign.kiwicamp> [options]
#
#     --create         build the campaign file first: targets, structures,
#                      plates and settings. Refuses an existing file.
#     --targets T      targets to create, with --create          (default 2)
#     --compounds N    library size when the campaign has none   (default 48)
#     --libraries L    spread those compounds over L libraries   (default 1)
#     --experiments M  independent runs of the whole screen      (default 3)
#     --plates         plan plates for the deck, with --create
#     --seed S         RNG seed, so a run is reproducible        (default 1)
#     --library NAME   library name                 (default "Synthetic screen")
#
# The committed demo campaign (dev/fixtures/demo-campaign.kiwicamp) is
# this, and nothing else:
#
#   Rscript dev/seed-campaign.R demo-campaign.kiwicamp --create --plates \
#     --targets 3 --compounds 120 --libraries 2 --experiments 4 --seed 7
#
# Everything it writes goes through the app's own modules -- create_campaign_db,
# add_target, add_compounds, save_plates -- so there is one definition of the
# schema and of what a valid row is, and a seeded campaign cannot drift away
# from one the app wrote. Only result_kinetics and the experiment rows are
# written here directly, because the alternative is a second, worse copy of
# campaign_register.R.
#
# What it does NOT do, on purpose:
#
#   * It does not touch result_binding or result_kobs. Registration writes
#     them, but nothing in the campaign UI reads them back -- Ranking,
#     Potency, Coverage and Experiments all come from result_kinetics joined
#     to experiment.
#   * It does not go through the Conversion tab, so it does not exercise
#     registration itself. Test that once, by hand, with one real run
#     (dev/CAMPAIGN-TESTING.md). This is for everything downstream of it.

args <- commandArgs(trailingOnly = TRUE)
if (!length(args) || args[1] %in% c("-h", "--help")) {
  cat("Usage: Rscript dev/seed-campaign.R <campaign.kiwicamp> [--create]",
      "[--targets T] [--compounds N] [--libraries L] [--experiments M]",
      "[--plates] [--seed S] [--library NAME]\n")
  quit(status = if (length(args)) 0 else 1)
}

opt <- function(flag, default) {
  hit <- match(flag, args)
  if (is.na(hit) || hit == length(args)) default else args[hit + 1L]
}
flag <- function(name) name %in% args

path <- args[1]
create <- flag("--create")
n_targets <- as.integer(opt("--targets", 2))
n_compounds <- as.integer(opt("--compounds", 48))
n_libraries <- max(1L, as.integer(opt("--libraries", 1)))
n_experiments <- as.integer(opt("--experiments", 3))
library_name <- opt("--library", "Synthetic screen")
set.seed(as.integer(opt("--seed", 1)))

options(box.path = normalizePath(getwd()))
box::use(
  app / logic / campaign_db[app_version, campaign_query, create_campaign_db],
  app / logic / campaign_import[add_compounds, add_target],
  app / logic / campaign_ligandability[store_ligandability,
                                       target_ligandability],
  app / logic / campaign_plan[plan_plates, plan_samples, save_plates],
  app / logic / campaign_settings[campaign_settings_write],
  app / logic / campaign_structure[target_thumbnail],
  app / logic / user_settings[get_default_user_settings],
)

utc <- function() {
  format(as.POSIXct(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ")
}

# ---- A target that the viewer and the site scoring can both use ------------
#
# Real PDB entries are the honest test and the testing guide downloads them.
# What this needs instead is something that costs no network, carries no
# licence question and is the same on every machine: a sequence, and a chain
# of CA atoms following a gentle superhelix, with an SG beside every
# cysteine so the ligandability scoring has what it reads. It will not fool
# a structural biologist, and it does not have to -- it exercises the
# parsing, the depth shading, the residue selections and the burial terms.

AA <- c(A = "ALA", R = "ARG", N = "ASN", D = "ASP", C = "CYS", Q = "GLN",
        E = "GLU", G = "GLY", H = "HIS", I = "ILE", L = "LEU", K = "LYS",
        M = "MET", F = "PHE", P = "PRO", S = "SER", T = "THR", W = "TRP",
        Y = "TYR", V = "VAL")

synthetic_sequence <- function(n) {
  # Cysteine at about the frequency a proteome has it, so a 300-residue
  # target gets a handful of sites rather than one or thirty.
  weights <- ifelse(names(AA) == "C", 0.022, 0.0515)
  paste(sample(names(AA), n, TRUE, weights), collapse = "")
}

synthetic_pdb <- function(sequence, chain = "A") {
  res <- strsplit(sequence, "")[[1]]
  n <- length(res)
  i <- seq_len(n)
  # 3.6 residues per turn at 1.5 A rise, the helix wound onto a slow arc so
  # the fold has a near face and a far one and the depth ramp has something
  # to shade.
  ang <- i * 2 * pi / 3.6
  arc <- i * 2 * pi / 95
  x <- 2.3 * cos(ang) + 18 * cos(arc)
  y <- 2.3 * sin(ang) + 18 * sin(arc)
  z <- 1.5 * i - 0.75 * n

  lines <- character(0)
  serial <- 0L
  atom <- function(name, resn, resi, x, y, z, element) {
    serial <<- serial + 1L
    sprintf(
      "ATOM  %5d  %-3s %3s %s%4d    %8.3f%8.3f%8.3f  1.00  0.00          %2s",
      serial, name, resn, chain, resi, x, y, z, element
    )
  }
  for (k in i) {
    resn <- unname(AA[res[k]])
    lines <- c(lines, atom("CA", resn, k, x[k], y[k], z[k], "C"))
    if (identical(res[k], "C")) {
      # SG points away from the arc centre, which is what puts a surface
      # cysteine on the outside and a buried one between turns.
      out <- c(x[k], y[k]) / sqrt(x[k]^2 + y[k]^2)
      lines <- c(lines, atom(
        "SG", resn, k, x[k] + 1.8 * out[1], y[k] + 1.8 * out[2], z[k], "S"
      ))
    }
  }
  c(lines, "TER", "END")
}

# ---- A drawing for a seeded compound ---------------------------------------
#
# Without one the Library's Structure tab has nothing to show, because
# KiwiMS does not invent coordinates for a compound given only a name -- and
# a seeded deck is given only names. So the seed draws, per warhead class,
# the fragment that class actually is: a benzene ring with the warhead on it.
# It is the real connectivity of the class, not the real compound, which is
# the same bargain the rest of this script makes with the kinetics.

# Each class as its chain off the ring: element, and the order of the bond
# that attaches it to the atom before it.
WARHEAD_CHAINS <- list(
  acrylamide      = list(c("C", 1), c("O", 2), c("N", 1), c("C", 1),
                         c("C", 2)),
  chloroacetamide = list(c("C", 1), c("O", 2), c("N", 1), c("C", 1),
                         c("Cl", 1)),
  vinylsulfone    = list(c("S", 1), c("O", 2), c("C", 1), c("C", 2)),
  acrylate        = list(c("C", 1), c("O", 2), c("O", 1), c("C", 1),
                         c("C", 2)),
  butynamide      = list(c("C", 1), c("O", 2), c("N", 1), c("C", 1),
                         c("C", 3), c("C", 1))
)

warhead_molblock <- function(class) {
  chain <- WARHEAD_CHAINS[[class]]
  if (is.null(chain)) {
    chain <- WARHEAD_CHAINS$acrylamide
  }

  # The ring: six carbons on a hexagon of 1.4 A bonds.
  ang <- (seq_len(6L) - 1L) * pi / 3
  atoms <- data.frame(
    element = rep("C", 6L),
    x = 1.4 * cos(ang), y = 1.4 * sin(ang), z = 0,
    stringsAsFactors = FALSE
  )
  # Aromatic drawn as alternating single and double: a molblock has a bond
  # order 4, but not every reader honours it and NGL does not need it.
  bonds <- data.frame(
    a = seq_len(6L), b = c(2:6, 1L),
    order = c(2L, 1L, 2L, 1L, 2L, 1L)
  )

  # The chain, laid out along +x from ring atom 1. A branch (the carbonyl
  # oxygen, the sulfonyl oxygens) hangs off the atom before it rather than
  # extending the chain, which is what a double bond to O means here.
  previous <- 1L
  step <- 0
  for (part in chain) {
    element <- part[1]
    order <- as.integer(part[2])
    branch <- identical(element, "O") && order == 2L
    if (!branch) {
      step <- step + 1
    }
    atoms <- rbind(atoms, data.frame(
      element = element,
      x = 1.4 + 1.3 * step,
      y = if (branch) 1.2 else 0,
      z = 0,
      stringsAsFactors = FALSE
    ))
    bonds <- rbind(bonds, data.frame(
      a = previous, b = nrow(atoms), order = order
    ))
    if (!branch) {
      previous <- nrow(atoms)
    }
  }

  c(
    paste0("KWS-", class),
    "  seed-campaign.R  generated, not a real compound",
    "",
    sprintf("%3d%3d  0  0  0  0  0  0  0  0999 V2000",
            nrow(atoms), nrow(bonds)),
    sprintf("%10.4f%10.4f%10.4f %-3s 0  0  0  0  0  0  0  0  0  0  0  0",
            atoms$x, atoms$y, atoms$z, atoms$element),
    sprintf("%3d%3d%3d  0  0  0  0", bonds$a, bonds$b, bonds$order),
    "M  END"
  ) |>
    paste(collapse = "\n")
}

# ---- Creating the campaign -------------------------------------------------

if (create) {
  if (file.exists(path)) {
    stop("A file already exists at: ", path, call. = FALSE)
  }
  create_campaign_db(
    path,
    name = "Synthetic covalent screen",
    objective = paste(
      "A generated campaign for trying the interface out:",
      "no instrument data was involved in any number here."
    ),
    created_by = "seed-campaign.R",
    kiwims_version = app_version()
  )
  campaign_settings_write(path, get_default_user_settings())

  gene <- c("RACA", "PROTB", "KIND3", "MLKL", "CDK12", "EGFR", "BTK", "KRAS")
  for (t in seq_len(n_targets)) {
    # A spread of sizes: a 90-residue target and a 480-residue one crowd the
    # Sites table and the structure viewer very differently.
    len <- round(seq(90, 480, length.out = max(2L, n_targets))[
      min(t, max(2L, n_targets))
    ])
    sequence <- synthetic_sequence(len)
    add_target(
      path,
      name = gene[(t - 1L) %% length(gene) + 1L],
      role = if (t == 1L) "primary" else "counterscreen",
      gene = gene[(t - 1L) %% length(gene) + 1L],
      organism = "Homo sapiens (synthetic)",
      sequence = sequence,
      structure = charToRaw(paste(synthetic_pdb(sequence), collapse = "\n")),
      structure_format = "pdb",
      structure_source = "seed-campaign.R",
      notes = "Generated structure; not a real fold."
    )
  }
  # The thumbnail and the site scores are what the app would produce on its
  # own the first time each target is looked at. Doing it here means a
  # seeded campaign opens on a Target area and a Sites table that are
  # already filled, and that the renderer and the scoring were exercised
  # against these structures before anyone relies on them.
  ids <- campaign_query(path, "SELECT target_id FROM target")$target_id
  for (id in ids) {
    target_thumbnail(path, id)
    found <- target_ligandability(path, id)
    if (nrow(found)) {
      store_ligandability(path, id, found)
    }
  }
  message(sprintf("Created %s with %d target(s).", basename(path), n_targets))
}

if (!file.exists(path)) stop("No campaign at: ", path)

con <- DBI::dbConnect(RSQLite::SQLite(), path)
on.exit(DBI::dbDisconnect(con), add = TRUE)
invisible(DBI::dbExecute(con, "PRAGMA foreign_keys = ON"))
invisible(DBI::dbExecute(con, "PRAGMA busy_timeout = 5000"))

targets <- DBI::dbGetQuery(
  con, "SELECT target_id, name FROM target ORDER BY target_id"
)
if (!nrow(targets)) {
  stop("This campaign has no targets. Add one, or seed with --create.")
}

# ---- The libraries ---------------------------------------------------------
# Only built when the campaign has none, so seeding a campaign you imported a
# real library into ranks YOUR compounds rather than quietly adding strangers.

existing <- DBI::dbGetQuery(con, "SELECT compound_id, name FROM compound")

if (!nrow(existing)) {
  # Warhead classes in roughly the proportion a covalent screening deck has
  # them, with the monoisotopic mass each one adds to the protein.
  warheads <- c(acrylamide = 55.0184, chloroacetamide = 57.0215,
                vinylsulfone = 106.0088, acrylate = 56.0262,
                butynamide = 67.0184)
  weights <- c(0.52, 0.22, 0.08, 0.10, 0.08)

  wh <- sample(names(warheads), n_compounds, TRUE, weights)
  blocks <- vapply(wh, warhead_molblock, character(1), USE.NAMES = FALSE)
  compounds <- data.frame(
    name = sprintf("KWS-%04d", seq_len(n_compounds)),
    catalogue_id = sprintf("CAT%05d", sample(10000:99999, n_compounds)),
    warhead = wh,
    # Fragment-to-lead range; covalent decks skew small.
    mw_monoiso = round(runif(n_compounds, 180, 520), 4),
    delta_mass_monoiso = unname(warheads[wh]),
    molblock = blocks,
    stringsAsFactors = FALSE
  )

  # Several libraries, because a campaign that only ever sees one never
  # finds out whether the Library picker, the plate planner and the
  # ranking cope with compounds from more than one source.
  part <- cut(seq_len(n_compounds), n_libraries, labels = FALSE)
  for (l in seq_len(n_libraries)) {
    name <- if (n_libraries == 1L) {
      library_name
    } else {
      sprintf("%s %d", library_name, l)
    }
    add_compounds(path, compounds[part == l, , drop = FALSE],
                  library_name = name)
  }

  existing <- DBI::dbGetQuery(con, "SELECT compound_id, name FROM compound")
  message(sprintf("%d compound(s) in %d librar%s.", nrow(existing),
                  n_libraries, if (n_libraries == 1L) "y" else "ies"))
} else {
  message(sprintf("Using the %d compound(s) already in the campaign.",
                  nrow(existing)))
}

n <- nrow(existing)
nt <- nrow(targets)

# ---- The plates ------------------------------------------------------------

if (flag("--plates")) {
  planned <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM plate")$n
  if (planned) {
    message(sprintf("%d plate(s) already planned; left alone.", planned))
  } else {
    samples <- plan_samples(
      compounds = existing$name,
      concentrations = c(1, 3, 10, 30, 100),
      times = c(5, 15, 30, 60),
      replicates = 2L,
      protein = targets$name[1]
    )
    layout <- plan_plates(samples, format = 384)
    save_plates(
      path, layout, format = 384, purpose = "primary",
      target_id = targets$target_id[1], conc_unit = "\u00b5M", time_unit = "min"
    )
    message(sprintf("%d sample(s) planned over %d plate(s).",
                    nrow(samples), length(unique(layout$plate_index))))
  }
}

# ---- What the screen found -------------------------------------------------
# One number decides everything downstream: log10(kinact/KI) in M^-1 s^-1.
# A real covalent screen is mostly nothing. Potent covalent inhibitors reach
# 1e4-1e6; moderate ones 1e2-1e4; the rest of the plate is noise around 1e1.

tier <- sample(c("inactive", "weak", "moderate", "potent"), n, TRUE,
               prob = c(0.62, 0.22, 0.12, 0.04))
base <- c(inactive = 0.8, weak = 2.2, moderate = 3.6, potent = 5.0)[tier] +
  rnorm(n, 0, 0.35)

# Selectivity. Most compounds behave about the same on every target; roughly
# one in six strongly prefers one of them, which is what makes a Coverage
# grid worth looking at.
offset <- matrix(rnorm(n * nt, 0, 0.22), n, nt)
selective <- sample(seq_len(n), max(1L, round(n / 6)))
for (i in selective) {
  offset[i, ] <- -runif(nt, 0.8, 1.8)
  offset[i, sample(nt, 1)] <- runif(1, 0.3, 0.9)
}

rows <- list()

for (e in seq_len(n_experiments)) {
  # Each run is the whole deck again, with the spread kinetics actually have
  # between runs -- about 25% on the ratio, which is a quarter of a log.
  noise <- matrix(rnorm(n * nt, 0, 0.12), n, nt)
  lr <- base + offset + noise

  ratio <- 10^lr
  # kinact and KI are not independent of it: pick kinact, derive KI.
  kinact <- 10^matrix(runif(n * nt, -4, -2), n, nt)
  ki <- kinact / ratio

  # Occupancy tracks potency but saturates; a dead compound still shows a
  # few percent because the deconvolution has a floor.
  max_binding <- pmin(99, 100 / (1 + 10^(3.3 - lr)) + runif(n * nt, 1, 6))

  # A fit needs curvature. Inactive compounds often have none, so the fit
  # fails -- that is the single most common warning in a real campaign.
  dead <- matrix(tier == "inactive", n, nt) &
    matrix(runif(n * nt) < 0.22, n, nt)

  fit_ok <- ifelse(dead, 0L, 1L)
  warn <- ifelse(dead, "No curvature: kobs flat across concentrations", NA)
  ratio[dead] <- NA
  kinact[dead] <- NA
  ki[dead] <- NA

  rows[[e]] <- data.frame(
    experiment = e,
    protein = rep(targets$name, each = n),
    compound = rep(existing$name, nt),
    compound_id = rep(existing$compound_id, nt),
    kinact = as.vector(kinact),
    ki_m = as.vector(ki),
    ratio = as.vector(ratio),
    max_binding = as.vector(max_binding),
    fit_ok = as.vector(fit_ok),
    warnings = as.vector(warn),
    stringsAsFactors = FALSE
  )
}

# ---- Write it --------------------------------------------------------------
#
# The provenance columns are filled as registration fills them. An experiment
# that says nothing about the build and the settings it ran under is exactly
# the experiment a campaign cannot rank, so a seeded one must not look
# healthier than a real one by leaving them empty.

settings <- get_default_user_settings()
settings_json <- as.character(jsonlite::toJSON(
  settings, auto_unbox = TRUE, na = "null", digits = NA
))
stamp <- format(Sys.time(), "%Y%m%d-%H%M%S")
invisible(DBI::dbExecute(con, "BEGIN IMMEDIATE"))

for (e in seq_len(n_experiments)) {
  k <- rows[[e]]
  name <- sprintf("Synthetic run %d (%s)", e, stamp)
  # Runs a few days apart, as a campaign's would be.
  run_date <- format(Sys.Date() - (n_experiments - e) * 7, "%Y-%m-%d")

  invisible(DBI::dbExecute(
    con,
    "INSERT INTO experiment
       (name, purpose, run_date, operator, method, buffer, temperature_c,
        decon_db_path, decon_db_sha256, kiwims_version, settings_json,
        peak_tolerance, max_multiples, hit_preference,
        conc_unit, time_unit, n_samples, n_hits, registered_utc, notes)
     VALUES (?, 'doseresponse', ?, 'seed', 'C4 2.1x50mm', 'PBS pH 7.4', 25,
             ?, ?, ?, ?, ?, ?, ?,
             ?, 'min', ?, ?, ?, 'Generated by dev/seed-campaign.R')",
    list(
      name, run_date,
      sprintf("(synthetic) run-%02d.db", e),
      # A hash of nothing real, but the right shape: a column that is
      # sometimes empty teaches the UI nothing about how it looks when full.
      paste(sprintf("%02x", as.integer(sample(0:255, 32, TRUE))),
            collapse = ""),
      app_version(), settings_json,
      settings$peak_tolerance, settings$max_multiples,
      settings$hit_preference, "\u03bcM",
      nrow(k), sum(k$fit_ok == 1L & k$ratio > 1e3, na.rm = TRUE), utc()
    )
  ))
  id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id

  k$experiment_id <- id
  k$model <- "two-step"
  k$n_concentrations <- 6L
  k$n_points <- 24L
  k$ratio_se <- k$ratio * 0.18
  k$ki_se <- k$ki_m * 0.22
  k$kinact_se <- k$kinact * 0.15
  k$ratio_ci_lo <- k$ratio * 0.72
  k$ratio_ci_hi <- k$ratio * 1.39

  DBI::dbWriteTable(
    con, "result_kinetics",
    k[c("experiment_id", "protein", "compound", "compound_id", "model",
        "n_concentrations", "n_points", "kinact", "kinact_se", "ki_m",
        "ki_se", "ratio", "ratio_se", "ratio_ci_lo", "ratio_ci_hi",
        "max_binding", "fit_ok", "warnings")],
    append = TRUE
  )

  invisible(DBI::dbExecute(
    con,
    "INSERT INTO event_log (utc, actor, action, entity, entity_id, detail)
     VALUES (?, 'seed-campaign.R', 'experiment_registered', 'experiment',
             ?, ?)",
    list(utc(), as.character(id),
         sprintf("%d fit(s) seeded across %d target(s)", nrow(k), nt))
  ))
}

invisible(DBI::dbExecute(con, "COMMIT"))

total <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM result_kinetics")$n
hits <- DBI::dbGetQuery(
  con, "SELECT COUNT(*) AS n FROM result_kinetics WHERE ratio > 1e4"
)$n

message(sprintf(
  "%d experiment(s), %d fit(s) over %d compound(s) x %d target(s).",
  n_experiments, total, n, nt
))
message(sprintf("%d fit(s) above 1e4 M-1 s-1 -- the end of the ranking.", hits))
message("Open the campaign and look at Results.")
