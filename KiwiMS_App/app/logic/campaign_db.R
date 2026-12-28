# app/logic/campaign_db.R
#
# The screening-campaign database: one SQLite file per campaign.
#
# KiwiMS analysed one plate at a time and kept nothing afterwards -- close the
# session and the kinetics were gone, with only the exported spreadsheet left.
# A screening campaign is dozens of such plates against one target, and the
# question it has to answer ("which compound is the best binder, and how sure
# are we") can only be asked across them. So the campaign is a file: open it,
# add experiments to it, carry it to another machine. Everything the app knows
# about a campaign lives in that one file, which is what makes a campaign
# portable and a result reproducible.
#
# Why SQLite and not a folder of RDS: the deconvolution pipeline already writes
# its per-run results into SQLite (deconvolution_execute.R), so the idioms, the
# driver and the operator's mental model are in place. Relational storage also
# gets the cross-experiment questions for free -- ranking compounds over plates
# is a GROUP BY, not a bespoke merge of twenty result lists.
#
# Units: a campaign spans experiments declared in different units (one plate in
# nM and minutes, the next in uM and seconds). Comparing them means storing one
# canonical scale, so every concentration goes in as M, every time as seconds,
# and every rate in the units that follow from those (kinact 1/s, KI M,
# kinact/KI 1/(M*s)). The unit the operator declared is kept alongside, so a
# view can show the numbers the way they were measured.

box::use(
  DBI[
    dbConnect,
    dbDisconnect,
    dbExecute,
    dbGetQuery,
    dbListTables
  ],
  openssl[sha256],
  rlang[`%||%`],
  RSQLite[SQLite, SQLITE_RO, SQLITE_RW],
)
box::use(
  app / logic / helper_functions[get_kiwims_version],
)

# The schema version this build writes. Bump it, and add a step to
# migrate_campaign_db(), whenever the shape below changes.
#' @export
CAMPAIGN_SCHEMA_VERSION <- 1L

# File extension of a campaign. SQLite does not care, but the operator does:
# a distinct extension keeps a campaign apart from the per-run .db files the
# deconvolution writes, which otherwise look identical in a file dialog.
#' @export
CAMPAIGN_EXT <- "kiwicamp"

#' @export
campaign_file_filter <- function() {
  paste0(
    "KiwiMS campaign (*.", CAMPAIGN_EXT, ")|*.", CAMPAIGN_EXT
  )
}

# The tables, in creation order (parents before children, so the foreign keys
# they declare already exist).
#
# Deliberately denormalised in two places:
#  - result_* rows carry `protein` and `compound` as the plain text the
#    experiment declared, not only a foreign key. An experiment may be
#    registered before its compounds are in a library, or name a compound the
#    library never had; losing the result because the key does not resolve
#    would be worse than storing the name twice. compound_id is filled in when
#    it can be resolved and stays NULL when it cannot.
#  - the canonical SI value and the declared unit sit side by side, so no read
#    path has to re-derive one from the other.
schema_statements <- function() {
  c(
    "CREATE TABLE meta (
       key   TEXT PRIMARY KEY,
       value TEXT
     )",

    # One row, id = 1: the file is the campaign.
    "CREATE TABLE campaign (
       id              INTEGER PRIMARY KEY CHECK (id = 1),
       name            TEXT NOT NULL,
       description     TEXT,
       objective       TEXT,
       status          TEXT NOT NULL DEFAULT 'planning',
       created_utc     TEXT NOT NULL,
       created_by      TEXT,
       modified_utc    TEXT,
       kiwims_version  TEXT,
       notes           TEXT
     )",

    # Targets. More than one because selectivity counter-screens are part of a
    # campaign: the same compounds run against an off-target protein.
    "CREATE TABLE target (
       target_id        INTEGER PRIMARY KEY AUTOINCREMENT,
       name             TEXT NOT NULL UNIQUE,
       role             TEXT NOT NULL DEFAULT 'primary',
       uniprot          TEXT,
       gene             TEXT,
       organism         TEXT,
       sequence         TEXT,
       sequence_length  INTEGER,
       mass_avg         REAL,
       mass_monoiso     REAL,
       declared_masses  TEXT,
       pdb_id           TEXT,
       structure_format TEXT,
       structure        BLOB,
       structure_source TEXT,
       thumbnail        BLOB,
       added_utc        TEXT,
       notes            TEXT
     )",

    # Candidate covalent modification sites on a target.
    "CREATE TABLE target_residue (
       residue_id   INTEGER PRIMARY KEY AUTOINCREMENT,
       target_id    INTEGER NOT NULL REFERENCES target(target_id) ON DELETE CASCADE,
       chain        TEXT,
       position     INTEGER NOT NULL,
       aa           TEXT NOT NULL,
       selected     INTEGER NOT NULL DEFAULT 0,
       score        REAL,
       score_method TEXT,
       rationale    TEXT,
       source       TEXT,
       sasa         REAL,
       neighbours   INTEGER,
       basic        INTEGER,
       ligand_dist  REAL,
       disulfide    INTEGER,
       UNIQUE (target_id, chain, position)
     )",

    "CREATE TABLE compound_library (
       library_id    INTEGER PRIMARY KEY AUTOINCREMENT,
       name          TEXT NOT NULL UNIQUE,
       vendor        TEXT,
       catalogue     TEXT,
       version       TEXT,
       source_file   TEXT,
       source_sha256 TEXT,
       imported_utc  TEXT,
       notes         TEXT
     )",

    # One compound. `delta_mass_monoiso` is the column the rest of KiwiMS
    # actually needs: the mass the protein gains on modification, which the
    # operator used to type into the experiment config by hand.
    "CREATE TABLE compound (
       compound_id        INTEGER PRIMARY KEY AUTOINCREMENT,
       library_id         INTEGER REFERENCES compound_library(library_id) ON DELETE CASCADE,
       name               TEXT NOT NULL,
       catalogue_id       TEXT,
       smiles             TEXT,
       inchikey           TEXT,
       formula            TEXT,
       mw_avg             REAL,
       mw_monoiso         REAL,
       warhead            TEXT,
       warhead_source     TEXT,
       delta_formula      TEXT,
       delta_mass_monoiso REAL,
       delta_mass_avg     REAL,
       delta_source       TEXT,
       plate_barcode      TEXT,
       well               TEXT,
       stock_conc         REAL,
       stock_unit         TEXT,
       purity             REAL,
       lot                TEXT,
       notes              TEXT,
       molblock           TEXT,
       UNIQUE (library_id, name)
     )",

    "CREATE TABLE instrument (
       instrument_id INTEGER PRIMARY KEY AUTOINCREMENT,
       name          TEXT NOT NULL UNIQUE,
       manufacturer  TEXT,
       model         TEXT,
       serial        TEXT,
       ionisation    TEXT,
       notes         TEXT
     )",

    # A plate: planned, in progress or done. A campaign is planned in plates
    # before any data exists, which is what makes the progress view possible.
    "CREATE TABLE plate (
       plate_id     INTEGER PRIMARY KEY AUTOINCREMENT,
       barcode      TEXT,
       label        TEXT NOT NULL,
       format       INTEGER NOT NULL DEFAULT 96,
       purpose      TEXT NOT NULL DEFAULT 'primary',
       target_id    INTEGER REFERENCES target(target_id) ON DELETE SET NULL,
       status       TEXT NOT NULL DEFAULT 'planned',
       planned_date TEXT,
       created_utc  TEXT,
       notes        TEXT
     )",

    "CREATE TABLE plate_well (
       plate_id       INTEGER NOT NULL REFERENCES plate(plate_id) ON DELETE CASCADE,
       well           TEXT NOT NULL,
       role           TEXT NOT NULL DEFAULT 'sample',
       compound_id    INTEGER REFERENCES compound(compound_id) ON DELETE SET NULL,
       compound_name  TEXT,
       target_id      INTEGER REFERENCES target(target_id) ON DELETE SET NULL,
       concentration  REAL,
       conc_unit      TEXT,
       conc_m         REAL,
       incubation     REAL,
       time_unit      TEXT,
       incubation_s   REAL,
       replicate      TEXT,
       sample_name    TEXT,
       PRIMARY KEY (plate_id, well)
     )",

    # One registered KiwiMS run. The checksums are the point: they say which
    # bytes produced these numbers, so a result can be traced back to the
    # deconvolution database and the config that made it even after both have
    # been moved.
    "CREATE TABLE experiment (
       experiment_id   INTEGER PRIMARY KEY AUTOINCREMENT,
       plate_id        INTEGER REFERENCES plate(plate_id) ON DELETE SET NULL,
       name            TEXT NOT NULL UNIQUE,
       purpose         TEXT,
       run_date        TEXT,
       operator        TEXT,
       instrument_id   INTEGER REFERENCES instrument(instrument_id) ON DELETE SET NULL,
       method          TEXT,
       buffer          TEXT,
       temperature_c   REAL,
       decon_db_path   TEXT,
       decon_db_sha256 TEXT,
       config_path     TEXT,
       config_sha256   TEXT,
       kiwims_version  TEXT,
       settings_json   TEXT,
       peak_tolerance  REAL,
       max_multiples   INTEGER,
       hit_preference  TEXT,
       conc_unit       TEXT,
       time_unit       TEXT,
       n_samples       INTEGER,
       n_hits          INTEGER,
       registered_utc  TEXT NOT NULL,
       notes           TEXT
     )",

    # The config rows as the experiment actually ran them.
    "CREATE TABLE experiment_sample (
       experiment_id INTEGER NOT NULL REFERENCES experiment(experiment_id) ON DELETE CASCADE,
       sample        TEXT NOT NULL,
       replicate     TEXT,
       well          TEXT,
       protein       TEXT,
       compounds     TEXT,
       concentration REAL,
       conc_unit     TEXT,
       conc_m        REAL,
       incubation    REAL,
       time_unit     TEXT,
       incubation_s  REAL,
       included      INTEGER NOT NULL DEFAULT 1,
       PRIMARY KEY (experiment_id, sample)
     )",

    # One measured binding point: sample x protein-compound complex.
    "CREATE TABLE result_binding (
       experiment_id INTEGER NOT NULL REFERENCES experiment(experiment_id) ON DELETE CASCADE,
       sample        TEXT NOT NULL,
       replicate     TEXT,
       protein       TEXT NOT NULL,
       compound      TEXT NOT NULL,
       compound_id   INTEGER REFERENCES compound(compound_id) ON DELETE SET NULL,
       conc_m        REAL,
       incubation_s  REAL,
       pct_binding   REAL,
       stoichiometry INTEGER
     )",

    # The headline result: one row per experiment x protein x compound.
    "CREATE TABLE result_kinetics (
       experiment_id   INTEGER NOT NULL REFERENCES experiment(experiment_id) ON DELETE CASCADE,
       protein         TEXT NOT NULL,
       compound        TEXT NOT NULL,
       compound_id     INTEGER REFERENCES compound(compound_id) ON DELETE SET NULL,
       model           TEXT,
       n_concentrations INTEGER,
       n_points        INTEGER,
       kinact          REAL,
       kinact_se       REAL,
       ki_m            REAL,
       ki_se           REAL,
       ratio           REAL,
       ratio_se        REAL,
       ratio_ci_lo     REAL,
       ratio_ci_hi     REAL,
       max_binding     REAL,
       fit_ok          INTEGER NOT NULL DEFAULT 1,
       warnings        TEXT,
       PRIMARY KEY (experiment_id, protein, compound)
     )",

    # Per-concentration k_obs behind each fit, so a campaign can redraw the
    # binding curves without reopening the run.
    "CREATE TABLE result_kobs (
       experiment_id INTEGER NOT NULL REFERENCES experiment(experiment_id) ON DELETE CASCADE,
       protein       TEXT NOT NULL,
       compound      TEXT NOT NULL,
       conc_m        REAL NOT NULL,
       kobs          REAL,
       kobs_se       REAL,
       plateau       REAL,
       skip_reason   TEXT
     )",

    # Append-only. Nobody is audited here, but 'when was this experiment
    # registered, and by whom, with which build' is the cheapest possible
    # answer to 'why do these two numbers differ'.
    "CREATE TABLE event_log (
       event_id  INTEGER PRIMARY KEY AUTOINCREMENT,
       utc       TEXT NOT NULL,
       actor     TEXT,
       action    TEXT NOT NULL,
       entity    TEXT,
       entity_id TEXT,
       detail    TEXT
     )",

    # Indexes for the cross-experiment views: every campaign screen groups by
    # compound or by experiment.
    "CREATE INDEX idx_kinetics_compound ON result_kinetics (compound)",
    "CREATE INDEX idx_kinetics_protein ON result_kinetics (protein)",
    "CREATE INDEX idx_binding_compound ON result_binding (compound)",
    "CREATE INDEX idx_binding_experiment ON result_binding (experiment_id)",
    "CREATE INDEX idx_kobs_compound ON result_kobs (compound)",
    "CREATE INDEX idx_compound_name ON compound (name)",
    "CREATE INDEX idx_plate_well_compound ON plate_well (compound_id)"
  )
}

# campaign_connect(): an open connection with the pragmas this app relies on ----
# Foreign keys are off by default in SQLite and are a per-connection setting,
# so every connection has to turn them on or the ON DELETE CASCADE clauses
# above are decoration. busy_timeout matches the deconvolution's: a campaign
# file can legitimately be read by a second KiwiMS window while one writes.
#
# `create` is off by default, and deliberately so: SQLITE_RWC would happily
# conjure an empty database at any path handed to it, so a campaign file that
# has been moved or deleted since the operator last opened it would come back
# as an empty campaign rather than an error. Only create_campaign_db() asks
# for it.
#' @export
campaign_connect <- function(path, read_only = FALSE, create = FALSE) {
  flags <- if (read_only) {
    RSQLite::SQLITE_RO
  } else if (create) {
    RSQLite::SQLITE_RWC
  } else {
    RSQLite::SQLITE_RW
  }
  con <- DBI::dbConnect(RSQLite::SQLite(), path, flags = flags)
  DBI::dbExecute(con, "PRAGMA busy_timeout=5000")
  DBI::dbExecute(con, "PRAGMA foreign_keys=ON")
  con
}

# with_campaign_db(): run `fn` against the campaign, always disconnecting ----
# Every read and write in the campaign modules goes through here. Without it,
# an error inside a handler leaks the connection, and on Windows a leaked
# SQLite handle keeps a lock on the file until the R process ends -- the
# operator then cannot move or delete their own campaign.
#' @export
with_campaign_db <- function(path, fn, read_only = FALSE, create = FALSE) {
  con <- campaign_connect(path, read_only = read_only, create = create)
  on.exit(try(DBI::dbDisconnect(con), silent = TRUE), add = TRUE)
  fn(con)
}

# campaign_meta_get() / campaign_meta_set(): the campaign's key-value shelf ----
#
# meta already exists at schema version 1 and takes any key, which is why
# settings go here rather than into a table of their own. A new table would
# mean a schema bump, and migrate_campaign_db() refuses a file newer than
# the build reading it -- so bumping would make every campaign written by
# this version unopenable on an older install. A key an older build has
# never heard of is simply ignored by it, and costs nothing.
#' @export
campaign_meta_get <- function(path, key) {
  row <- with_campaign_db(
    path,
    function(con) {
      DBI::dbGetQuery(
        con, "SELECT value FROM meta WHERE key = ?", params = list(key)
      )
    },
    read_only = TRUE
  )
  if (!nrow(row)) {
    return(NULL)
  }
  row$value[[1]]
}

#' @export
campaign_meta_set <- function(path, key, value) {
  with_campaign_tx(path, function(con) {
    DBI::dbExecute(
      con,
      "INSERT OR REPLACE INTO meta (key, value) VALUES (?, ?)",
      params = list(as.character(key), as.character(value))
    )
  })
  invisible(TRUE)
}

# with_campaign_tx(): `fn` inside one transaction, rolled back on error ----
# Registering an experiment writes to five tables. Half of that landing is
# worse than none of it: the campaign would show an experiment with no results.
#' @export
with_campaign_tx <- function(path, fn) {
  with_campaign_db(path, function(con) {
    DBI::dbExecute(con, "BEGIN IMMEDIATE")
    ok <- FALSE
    on.exit(
      if (!ok) try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE),
      add = TRUE
    )
    out <- fn(con)
    DBI::dbExecute(con, "COMMIT")
    ok <- TRUE
    out
  })
}

# utc_now(): the timestamp format every column in this file uses ----
#' @export
utc_now <- function() {
  format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

# app_version(): the build that wrote a row, for provenance only ----
# get_kiwims_version() reads resources/version.txt relative to the working
# directory and raises an error when it cannot. That is the right behaviour for
# the title bar, but a campaign write must not be refused because a version
# file is missing: the version is a note about who wrote the row, not part of
# the row's meaning. So failure here is NA, and the experiment is still saved.
#' @export
app_version <- function() {
  # The failing read warns before it errors; both are expected here.
  suppressWarnings(tryCatch(
    unname(get_kiwims_version()["version"]),
    error = function(e) NA_character_
  ))
}

# create_campaign_db(): a new, empty campaign ----
# Refuses to overwrite: a campaign is months of work and the file dialog makes
# it far too easy to pick an existing one.
#' @export
create_campaign_db <- function(
  path,
  name,
  description = NULL,
  objective = NULL,
  created_by = Sys.getenv("USERNAME"),
  kiwims_version = NA_character_
) {
  if (file.exists(path)) {
    stop("A file already exists at: ", path, call. = FALSE)
  }
  dir <- dirname(path)
  if (!dir.exists(dir)) {
    stop("Folder does not exist: ", dir, call. = FALSE)
  }
  if (!nzchar(trimws(name %||% ""))) {
    stop("A campaign needs a name.", call. = FALSE)
  }

  created <- FALSE
  on.exit(if (!created) try(unlink(path), silent = TRUE), add = TRUE)

  with_campaign_db(path, create = TRUE, fn = function(con) {
    # WAL survives the process being killed mid-write, which on a desktop app
    # means the machine going to sleep or the launcher being closed.
    DBI::dbExecute(con, "PRAGMA journal_mode=WAL")
    DBI::dbExecute(con, "BEGIN IMMEDIATE")
    for (stmt in schema_statements()) {
      DBI::dbExecute(con, stmt)
    }
    DBI::dbExecute(
      con,
      "INSERT INTO meta (key, value) VALUES ('schema_version', ?)",
      params = list(as.character(CAMPAIGN_SCHEMA_VERSION))
    )
    DBI::dbExecute(
      con,
      "INSERT INTO meta (key, value) VALUES ('created_with', ?)",
      params = list(as.character(kiwims_version))
    )
    DBI::dbExecute(
      con,
      "INSERT INTO campaign
         (id, name, description, objective, status, created_utc, created_by,
          modified_utc, kiwims_version)
       VALUES (1, ?, ?, ?, 'planning', ?, ?, ?, ?)",
      params = list(
        trimws(name),
        description %||% NA_character_,
        objective %||% NA_character_,
        utc_now(),
        created_by %||% NA_character_,
        utc_now(),
        as.character(kiwims_version)
      )
    )
    DBI::dbExecute(con, "COMMIT")
  })

  log_campaign_event(path, "campaign_created", "campaign", "1", name)
  created <- TRUE
  path
}

# is_campaign_db(): does this file look like a campaign at all? ----
# Used by the file picker before anything else touches it, so picking a
# deconvolution .db or a holiday photo gives a sentence rather than a stack
# trace out of the SQLite driver.
#' @export
is_campaign_db <- function(path) {
  if (!length(path) || !nzchar(path) || !file.exists(path) || dir.exists(path)) {
    return(FALSE)
  }
  # Handed a file that is not SQLite at all, RSQLite warns ("Couldn't set
  # synchronous mode: file is not a database") before it errors. Here that is
  # pure noise -- "it is not a database" is precisely the answer being asked
  # for -- and left alone it reaches the operator's log every time they glance
  # at the wrong file in the picker.
  suppressWarnings(tryCatch(
    with_campaign_db(
      path,
      function(con) {
        tables <- DBI::dbListTables(con)
        all(c("campaign", "meta", "experiment") %in% tables)
      },
      read_only = TRUE
    ),
    error = function(e) FALSE
  ))
}

# campaign_schema_version(): the version stored in the file, 0 when absent ----
#' @export
campaign_schema_version <- function(path) {
  suppressWarnings(tryCatch(
    with_campaign_db(
      path,
      function(con) {
        v <- DBI::dbGetQuery(
          con,
          "SELECT value FROM meta WHERE key = 'schema_version'"
        )
        if (!nrow(v)) 0L else as.integer(v$value[[1]])
      },
      read_only = TRUE
    ),
    error = function(e) 0L
  ))
}

# migrate_campaign_db(): bring an older campaign file up to this build ----
# Mirrors migrate_settings() in user_settings.R: each step runs only against
# files written before it, and the version is stamped at the end.
#
# A file from a NEWER build is refused rather than migrated. Opening it would
# silently ignore whichever tables this build does not know, and the operator
# would see an incomplete campaign with no hint that anything was missing;
# worse, the first write would save that incomplete picture back.
# Columns added since a campaign may have been written, as table -> column ->
# declaration. These are deliberately NOT a schema bump.
#
# A bump makes every campaign this build writes unopenable on an older
# install, because migrate_campaign_db() refuses a file newer than itself --
# far too high a price for one nullable column. An extra column costs an
# older build nothing: every read in this module names its columns, so a
# column it has never heard of is simply never selected.
#
# Only ever additive, and only ever nullable. A column that something
# depends on being present is a bump, and belongs below with the rest.
ADDED_COLUMNS <- list(
  compound = c(molblock = "TEXT"),
  # A small drawing of the fold, kept beside the structure it was made
  # from. Rendering it costs a parse of every atom, which is far too much
  # to pay each time a card is drawn, and the campaign file is where
  # anything derived from the structure belongs -- it travels with it.
  target = c(thumbnail = "BLOB"),
  # The ligandability measurements. They used to exist only inside the
  # rationale sentence, which reads well and sorts not at all; as columns a
  # campaign can rank its own candidate sites by exposure or by how close a
  # ligand already comes, which is the question the Sites view is asked.
  target_residue = c(
    sasa = "REAL",
    neighbours = "INTEGER",
    basic = "INTEGER",
    ligand_dist = "REAL",
    disulfide = "INTEGER"
  )
)

add_missing_columns <- function(con) {
  for (table in names(ADDED_COLUMNS)) {
    if (!DBI::dbExistsTable(con, table)) {
      next
    }
    have <- DBI::dbListFields(con, table)
    wanted <- ADDED_COLUMNS[[table]]
    for (column in setdiff(names(wanted), have)) {
      DBI::dbExecute(
        con,
        sprintf(
          "ALTER TABLE %s ADD COLUMN %s %s", table, column, wanted[[column]]
        )
      )
    }
  }
  invisible(NULL)
}

#' @export
migrate_campaign_db <- function(path) {
  version <- campaign_schema_version(path)

  # Before the version gate, because these run for a campaign already at the
  # current version -- that is the whole point of keeping them out of it.
  if (version > 0L && version <= CAMPAIGN_SCHEMA_VERSION) {
    with_campaign_db(path, add_missing_columns)
  }

  if (version > CAMPAIGN_SCHEMA_VERSION) {
    stop(
      "This campaign was created by a newer version of KiwiMS ",
      "(campaign format ", version, ", this build reads ",
      CAMPAIGN_SCHEMA_VERSION, "). Please update KiwiMS to open it.",
      call. = FALSE
    )
  }
  if (version == CAMPAIGN_SCHEMA_VERSION) {
    return(invisible(FALSE))
  }
  if (version == 0L) {
    stop("Not a KiwiMS campaign file: ", path, call. = FALSE)
  }

  # Future steps go here, each guarded by `if (version < n)`, followed by the
  # stamp below. There is nothing to migrate to version 1 -- it is the first.

  with_campaign_db(path, function(con) {
    DBI::dbExecute(
      con,
      "INSERT OR REPLACE INTO meta (key, value) VALUES ('schema_version', ?)",
      params = list(as.character(CAMPAIGN_SCHEMA_VERSION))
    )
  })
  invisible(TRUE)
}

# open_campaign_db(): validate, migrate, and return the campaign row ----
# The single entry point the UI uses to open a file the operator picked.
#' @export
open_campaign_db <- function(path) {
  if (!is_campaign_db(path)) {
    stop(
      "This is not a KiwiMS campaign file: ", basename(path),
      call. = FALSE
    )
  }
  migrate_campaign_db(path)
  campaign_info(path)
}

# campaign_info(): the single campaign row, as a one-row data frame ----
#' @export
campaign_info <- function(path) {
  with_campaign_db(
    path,
    function(con) DBI::dbGetQuery(con, "SELECT * FROM campaign WHERE id = 1"),
    read_only = TRUE
  )
}

# touch_campaign(): record that something changed ----
#' @export
touch_campaign <- function(path) {
  with_campaign_db(path, function(con) {
    DBI::dbExecute(
      con,
      "UPDATE campaign SET modified_utc = ? WHERE id = 1",
      params = list(utc_now())
    )
  })
  invisible(path)
}

# log_campaign_event(): append one line to the campaign's history ----
# Never throws: an audit line failing to write must not take down the action
# it was describing.
#' @export
log_campaign_event <- function(
  path,
  action,
  entity = NA_character_,
  entity_id = NA_character_,
  detail = NA_character_,
  actor = Sys.getenv("USERNAME")
) {
  try(
    with_campaign_db(path, function(con) {
      DBI::dbExecute(
        con,
        "INSERT INTO event_log (utc, actor, action, entity, entity_id, detail)
         VALUES (?, ?, ?, ?, ?, ?)",
        params = list(
          utc_now(),
          as.character(actor),
          as.character(action),
          as.character(entity),
          as.character(entity_id),
          as.character(detail)
        )
      )
    }),
    silent = TRUE
  )
  invisible(NULL)
}

# campaign_query(): read-only query, as a data frame ----
#' @export
campaign_query <- function(path, sql, params = NULL) {
  with_campaign_db(
    path,
    function(con) DBI::dbGetQuery(con, sql, params = params),
    read_only = TRUE
  )
}

# campaign_counts(): row counts the overview header shows ----
# One query rather than seven round trips, because the overview redraws on
# every campaign change.
#' @export
campaign_counts <- function(path) {
  as.list(campaign_query(
    path,
    "SELECT
       (SELECT COUNT(*) FROM target)            AS targets,
       (SELECT COUNT(*) FROM compound_library)  AS libraries,
       (SELECT COUNT(*) FROM compound)          AS compounds,
       (SELECT COUNT(*) FROM plate)             AS plates,
       (SELECT COUNT(*) FROM plate WHERE status = 'done') AS plates_done,
       (SELECT COUNT(*) FROM experiment)        AS experiments,
       (SELECT COUNT(*) FROM result_kinetics)   AS fits,
       (SELECT COUNT(DISTINCT compound) FROM result_kinetics) AS compounds_measured"
  ))
}

# file_sha256(): checksum of a source file, or NA when it cannot be read ----
# Stamped onto an experiment so a result can be tied to the exact bytes it came
# from: a deconvolution database that has since been re-run against different
# parameters has a different checksum, which is the only reliable way to notice
# that two registered experiments are not what they claim to be.
#
# openssl::sha256() is given a connection rather than the file's contents, so a
# multi-gigabyte deconvolution database is streamed in blocks instead of read
# into memory whole. A .raw *directory* (Waters) has no single set of bytes to
# hash and returns NA.
#' @export
file_sha256 <- function(path) {
  if (!length(path) || !nzchar(path) || !file.exists(path) || dir.exists(path)) {
    return(NA_character_)
  }
  tryCatch(
    {
      con <- file(path, open = "rb")
      on.exit(close(con), add = TRUE)
      as.character(openssl::sha256(con))
    },
    error = function(e) NA_character_
  )
}
