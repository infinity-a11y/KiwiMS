box::use(
  app / logic / campaign_db[
    CAMPAIGN_SCHEMA_VERSION,
    campaign_counts,
    campaign_info,
    campaign_query,
    campaign_schema_version,
    create_campaign_db,
    file_sha256,
    is_campaign_db,
    log_campaign_event,
    migrate_campaign_db,
    open_campaign_db,
    touch_campaign,
    with_campaign_tx,
  ],
)

# The temp directory is tied to the *caller's* frame, not this helper's:
# withr::local_tempdir() would otherwise delete the directory the moment
# new_campaign() returned, taking the campaign with it.
new_campaign <- function(name = "Test campaign", envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  path <- file.path(dir, "test.kiwicamp")
  create_campaign_db(path, name = name, kiwims_version = "0.9.0-test")
  path
}

test_that("a new campaign is created, stamped and readable", {
  path <- new_campaign("RACA covalent screen")

  expect_true(file.exists(path))
  expect_true(is_campaign_db(path))
  expect_equal(campaign_schema_version(path), CAMPAIGN_SCHEMA_VERSION)

  info <- campaign_info(path)
  expect_equal(nrow(info), 1L)
  expect_equal(info$name, "RACA covalent screen")
  expect_equal(info$status, "planning")
  expect_equal(info$kiwims_version, "0.9.0-test")
  expect_true(nzchar(info$created_utc))
})

test_that("creating over an existing file is refused", {
  path <- new_campaign()
  expect_error(create_campaign_db(path, name = "Second"), "already exists")
})

test_that("a campaign needs a name and a folder that exists", {
  dir <- withr::local_tempdir()
  expect_error(
    create_campaign_db(file.path(dir, "a.kiwicamp"), name = "  "),
    "needs a name"
  )
  expect_error(
    create_campaign_db(file.path(dir, "nope", "a.kiwicamp"), name = "x"),
    "Folder does not exist"
  )
})

test_that("a failed creation leaves no half-built file behind", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "bad.kiwicamp")
  expect_error(create_campaign_db(path, name = ""))
  expect_false(file.exists(path))
})

test_that("is_campaign_db rejects anything that is not one", {
  dir <- withr::local_tempdir()

  expect_false(is_campaign_db(file.path(dir, "missing.kiwicamp")))
  expect_false(is_campaign_db(""))
  expect_false(is_campaign_db(dir))

  # A plain file that is not SQLite at all.
  plain <- file.path(dir, "notes.txt")
  writeLines("hello", plain)
  expect_false(is_campaign_db(plain))

  # A SQLite database that is not a campaign -- what a deconvolution run
  # writes, and the file an operator is most likely to pick by mistake.
  other <- file.path(dir, "run.db")
  con <- DBI::dbConnect(RSQLite::SQLite(), other)
  DBI::dbExecute(con, "CREATE TABLE metadata (sample TEXT)")
  DBI::dbDisconnect(con)
  expect_false(is_campaign_db(other))
})

test_that("opening a non-campaign file says so instead of failing obscurely", {
  dir <- withr::local_tempdir()
  plain <- file.path(dir, "notes.txt")
  writeLines("hello", plain)
  expect_error(open_campaign_db(plain), "not a KiwiMS campaign")
})

test_that("a campaign from a newer build is refused, not silently opened", {
  path <- new_campaign()
  with_campaign_tx(path, function(con) {
    DBI::dbExecute(
      con,
      "INSERT OR REPLACE INTO meta (key, value) VALUES ('schema_version', ?)",
      params = list(as.character(CAMPAIGN_SCHEMA_VERSION + 10L))
    )
  })
  expect_error(migrate_campaign_db(path), "newer version of KiwiMS")
  expect_error(open_campaign_db(path), "newer version of KiwiMS")
})

test_that("migrating a current campaign is a no-op", {
  path <- new_campaign()
  expect_false(migrate_campaign_db(path))
  expect_equal(campaign_schema_version(path), CAMPAIGN_SCHEMA_VERSION)
})

test_that("foreign keys cascade, so deleting a target takes its residues", {
  path <- new_campaign()

  with_campaign_tx(path, function(con) {
    DBI::dbExecute(
      con,
      "INSERT INTO target (name, role) VALUES ('RACA', 'primary')"
    )
    DBI::dbExecute(
      con,
      "INSERT INTO target_residue (target_id, chain, position, aa, source)
       VALUES (1, 'A', 42, 'C', 'manual')"
    )
  })
  expect_equal(nrow(campaign_query(path, "SELECT * FROM target_residue")), 1L)

  with_campaign_tx(path, function(con) {
    DBI::dbExecute(con, "DELETE FROM target WHERE target_id = 1")
  })
  # Without PRAGMA foreign_keys=ON per connection the residue would survive its
  # target -- the pragma is off by default in SQLite, so this is the test that
  # campaign_connect() really sets it.
  expect_equal(nrow(campaign_query(path, "SELECT * FROM target_residue")), 0L)
})

test_that("a transaction that throws leaves nothing behind", {
  path <- new_campaign()

  expect_error(
    with_campaign_tx(path, function(con) {
      DBI::dbExecute(con, "INSERT INTO target (name) VALUES ('kept?')")
      stop("boom")
    }),
    "boom"
  )
  expect_equal(nrow(campaign_query(path, "SELECT * FROM target")), 0L)
})

test_that("the campaign table holds exactly one row", {
  path <- new_campaign()
  expect_error(
    with_campaign_tx(path, function(con) {
      DBI::dbExecute(
        con,
        "INSERT INTO campaign (id, name, created_utc) VALUES (2, 'x', 'y')"
      )
    })
  )
})

test_that("campaign_counts reports an empty campaign as empty", {
  counts <- campaign_counts(new_campaign())
  expect_equal(counts$targets, 0L)
  expect_equal(counts$compounds, 0L)
  expect_equal(counts$experiments, 0L)
  expect_equal(counts$fits, 0L)
})

test_that("events are appended and creation is already logged", {
  path <- new_campaign("Logged")
  log_campaign_event(path, "test_action", "target", "1", "detail here")

  ev <- campaign_query(path, "SELECT * FROM event_log ORDER BY event_id")
  expect_true(nrow(ev) >= 2L)
  expect_equal(ev$action[1], "campaign_created")
  expect_equal(ev$action[nrow(ev)], "test_action")
  expect_equal(ev$detail[nrow(ev)], "detail here")
})

test_that("logging an event never throws, even against a missing file", {
  expect_silent(log_campaign_event(
    file.path(withr::local_tempdir(), "gone.kiwicamp"),
    "orphan"
  ))
})

test_that("touch_campaign moves the modified stamp", {
  path <- new_campaign()
  before <- campaign_info(path)$modified_utc
  Sys.sleep(1.1)
  touch_campaign(path)
  expect_true(campaign_info(path)$modified_utc > before)
})

test_that("file_sha256 hashes a file and degrades on anything else", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "a.txt")
  writeLines("kiwi", f)

  hash <- file_sha256(f)
  expect_true(is.character(hash))
  expect_equal(nchar(hash), 64L)
  # Same bytes, same hash; different bytes, different hash.
  g <- file.path(dir, "b.txt")
  writeLines("kiwi", g)
  expect_equal(file_sha256(g), hash)
  writeLines("kiwis", g)
  expect_false(identical(file_sha256(g), hash))

  expect_true(is.na(file_sha256(file.path(dir, "missing"))))
  expect_true(is.na(file_sha256(dir)))
  expect_true(is.na(file_sha256("")))
})
