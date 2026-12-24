box::use(
  app / logic / campaign_chem[
    annotate_compounds,
    compound_delta_mass,
    format_formula,
    formula_mass,
    guess_warhead,
    parse_formula,
    warhead_choices,
    warhead_loss_formula,
  ],
)

test_that("parse_formula reads plain formulas", {
  expect_equal(parse_formula("H2O")[["H"]], 2)
  expect_equal(parse_formula("H2O")[["O"]], 1)

  co <- parse_formula("C9H11ClN2O2")
  expect_equal(co[["C"]], 9)
  expect_equal(co[["H"]], 11)
  expect_equal(co[["Cl"]], 1)
  expect_equal(co[["N"]], 2)
  expect_equal(co[["O"]], 2)
})

test_that("parse_formula tells two-letter elements from two one-letter ones", {
  # "Cl" is chlorine, not carbon + lanthanum-ish nonsense; "CN" is carbon and
  # nitrogen, because "Cn" (copernicium) is not in the table.
  expect_true("Cl" %in% names(parse_formula("CCl4")))
  expect_equal(parse_formula("CCl4")[["Cl"]], 4)
  expect_setequal(names(parse_formula("CN")), c("C", "N"))
})

test_that("parse_formula handles nested groups and salts", {
  g <- parse_formula("Ca(OH)2")
  expect_equal(g[["Ca"]], 1)
  expect_equal(g[["O"]], 2)
  expect_equal(g[["H"]], 2)

  # A hydrochloride salt is weighed with its HCl.
  salt <- parse_formula("C9H11N2O2.HCl")
  expect_equal(salt[["Cl"]], 1)
  expect_equal(salt[["H"]], 12)

  # A leading coefficient multiplies its whole component.
  hydrate <- parse_formula("C6H5NO2.2H2O")
  expect_equal(hydrate[["H"]], 9)
  expect_equal(hydrate[["O"]], 4)
})

test_that("parse_formula refuses what it cannot read", {
  expect_null(parse_formula("not a formula"))
  expect_null(parse_formula("C9H11(N2O2"))
  expect_null(parse_formula(""))
  expect_null(parse_formula(NA))
})

test_that("formula_mass reproduces reference masses", {
  expect_equal(formula_mass("H2O", "monoiso"), 18.0105646, tolerance = 1e-6)
  expect_equal(formula_mass("C", "monoiso"), 12, tolerance = 1e-9)
  # Iodoacetamide, C2H4INO
  expect_equal(formula_mass("C2H4INO", "monoiso"), 184.93376, tolerance = 1e-4)
  expect_equal(formula_mass("C2H4INO", "average"), 184.9609, tolerance = 1e-3)
})

test_that("format_formula writes Hill notation", {
  expect_equal(format_formula(parse_formula("H2O")), "H2O")
  expect_equal(format_formula(parse_formula("C2H3NO")), "C2H3NO")
  # Carbon first, hydrogen second, the rest alphabetical -- whatever order the
  # vendor wrote them in.
  expect_equal(format_formula(parse_formula("O2NC2H3")), "C2H3NO2")
  # A count of one is written bare.
  expect_equal(format_formula(parse_formula("CH4")), "CH4")
})

test_that("the delta of an SN2 halo-acetamide is the canonical +57.0215", {
  # The number every mass spectrometrist knows: iodoacetamide alkylating a
  # cysteine leaves carbamidomethyl, C2H3NO, +57.02146 monoisotopic.
  d <- compound_delta_mass("C2H4INO", "iodoacetamide")
  expect_equal(d$delta_formula, "C2H3NO")
  expect_equal(d$delta_monoiso, 57.02146, tolerance = 1e-4)

  # Chloroacetamide gets to the same adduct by the same route.
  cl <- compound_delta_mass("C2H4ClNO", "chloroacetamide")
  expect_equal(cl$delta_formula, "C2H3NO")
  expect_equal(cl$delta_monoiso, 57.02146, tolerance = 1e-4)
})

test_that("a Michael acceptor adds whole", {
  # Acrylamide adds across its double bond and loses nothing: +71.03711,
  # propionamide.
  d <- compound_delta_mass("C3H5NO", "acrylamide")
  expect_equal(d$delta_formula, "C3H5NO")
  expect_equal(d$delta_monoiso, 71.03711, tolerance = 1e-4)
})

test_that("a sulfonyl fluoride loses HF", {
  d <- compound_delta_mass("C6H5FO2S", "sulfonyl_fluoride")
  expect_equal(d$delta_formula, "C6H4O2S")
  expect_equal(
    d$delta_monoiso,
    formula_mass("C6H5FO2S", "monoiso") - formula_mass("HF", "monoiso"),
    tolerance = 1e-9
  )
})

test_that("a delta that would need atoms the compound does not have is refused", {
  # Water has no chlorine to lose, so calling it a chloroacetamide must not
  # quietly produce a negative-atom delta.
  d <- compound_delta_mass("H2O", "chloroacetamide")
  expect_true(is.na(d$delta_monoiso))
  expect_true(is.na(d$delta_formula))
})

test_that("a non-covalent warhead has no adduct", {
  d <- compound_delta_mass("C3H5NO", "none")
  expect_true(is.na(d$delta_monoiso))
})

test_that("delta falls back to the supplied weight when there is no formula", {
  d <- compound_delta_mass(
    formula = NULL,
    warhead = "chloroacetamide",
    mw_monoiso = 200,
    mw_avg = 200.5
  )
  expect_equal(
    d$delta_monoiso,
    200 - formula_mass("HCl", "monoiso"),
    tolerance = 1e-9
  )
  expect_true(is.na(d$delta_formula))
})

test_that("guess_warhead recognises the common electrophiles", {
  expect_equal(guess_warhead("C=CC(=O)Nc1ccccc1"), "acrylamide")
  expect_equal(guess_warhead("ClCC(=O)Nc1ccccc1"), "chloroacetamide")
  expect_equal(guess_warhead("O=S(=O)(F)c1ccccc1"), "sulfonyl_fluoride")
  expect_true(is.na(guess_warhead("c1ccccc1")))
  expect_true(is.na(guess_warhead(NA)))
  expect_true(is.na(guess_warhead("")))
})

test_that("every catalogue entry has a loss formula that parses", {
  for (key in warhead_choices()) {
    loss <- warhead_loss_formula(key)
    if (is.na(loss) || !nzchar(loss)) {
      next
    }
    expect_false(
      is.null(parse_formula(loss)),
      label = paste("loss formula of", key, "parses")
    )
  }
})

test_that("annotate_compounds fills a library in one pass", {
  df <- data.frame(
    name = c("cmp_a", "cmp_b", "cmp_c"),
    smiles = c("C=CC(=O)Nc1ccccc1", "ClCC(=O)Nc1ccccc1", NA),
    formula = c("C9H9NO", "C8H8ClNO", NA),
    stringsAsFactors = FALSE
  )
  out <- annotate_compounds(df)

  expect_equal(out$warhead[1], "acrylamide")
  expect_equal(out$warhead_source[1], "inferred")
  expect_equal(out$delta_mass_monoiso[1], formula_mass("C9H9NO", "monoiso"),
               tolerance = 1e-6)

  expect_equal(out$warhead[2], "chloroacetamide")
  expect_equal(out$delta_formula[2], "C8H7NO")

  # Nothing to work from: no guess, no delta, and no error.
  expect_true(is.na(out$warhead[3]))
  expect_true(is.na(out$delta_mass_monoiso[3]))

  expect_equal(out$delta_source[1], "formula")
})

test_that("annotate_compounds keeps a warhead the library declared", {
  df <- data.frame(
    name = "cmp",
    smiles = "C=CC(=O)N",
    formula = "C3H5NO",
    warhead = "nitrile",
    stringsAsFactors = FALSE
  )
  out <- annotate_compounds(df)
  expect_equal(out$warhead, "nitrile")
  expect_equal(out$warhead_source, "declared")
})
