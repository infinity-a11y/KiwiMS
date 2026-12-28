box::use(
  app /
    logic /
    campaign_plots[
      campaign_ranking,
      coverage_plot,
      fmt_sci,
      kinact_ki_plot,
      progress_plot,
      rank_plot,
      replicate_plot,
    ],
)

fits_frame <- function() {
  data.frame(
    experiment = c("Plate 01", "Plate 01", "Plate 02", "Plate 02", "Plate 03"),
    protein = "RACA",
    compound = c("Cmp1", "Cmp2", "Cmp1", "Cmp3", "Cmp4"),
    compound_id = c(1L, 2L, 1L, 3L, NA),
    kinact = c(3.3e-5, NA, 4.0e-5, 1.0e-4, NA),
    ki_m = c(5.0e-7, NA, 6.0e-7, 2.0e-5, NA),
    ratio = c(66.6, NA, 66.6, 5.0, NA),
    ratio_se = c(5, NA, 6, 1, NA),
    max_binding = c(61, 2, 58, 95, 1),
    warnings = c(NA, NA, "Plateaus differ", NA, NA),
    stringsAsFactors = FALSE
  )
}

test_that("fmt_sci writes readable numbers and tolerates nonsense", {
  expect_equal(fmt_sci(0), "0")
  expect_equal(fmt_sci(NA_real_), "n/a")
  expect_equal(fmt_sci(Inf), "n/a")
  expect_match(fmt_sci(1.23e-7), "10")
  # Numbers in everyday range stay plain rather than going exponential.
  expect_false(grepl("10", fmt_sci(66.6)))
})

test_that("ranking collapses a compound's experiments into one row", {
  r <- campaign_ranking(fits_frame())

  expect_equal(nrow(r), 4L)
  expect_setequal(r$compound, c("Cmp1", "Cmp2", "Cmp3", "Cmp4"))

  cmp1 <- r[r$compound == "Cmp1", ]
  expect_equal(cmp1$n_experiments, 2L)
  expect_equal(cmp1$n_fits, 2L)
  expect_equal(cmp1$ratio, 66.6)
  expect_equal(cmp1$kinact, median(c(3.3e-5, 4.0e-5)))
  expect_match(cmp1$warnings, "Plateaus differ")
})

test_that("ranking puts the strongest compound first and keeps the rest", {
  r <- campaign_ranking(fits_frame())

  expect_equal(r$compound[1], "Cmp1")
  # A compound that was tested and did not react must still be listed, or the
  # campaign would look as though it had never been screened.
  expect_true("Cmp2" %in% r$compound)
  expect_true(is.na(r$ratio[r$compound == "Cmp2"]))
  # Unfitted compounds sort below every fitted one.
  expect_true(which(r$compound == "Cmp2") > which(r$compound == "Cmp3"))
})

test_that("ranking an empty campaign gives an empty frame, not an error", {
  r <- campaign_ranking(NULL)
  expect_equal(nrow(r), 0L)
  expect_true("ratio" %in% names(r))
  expect_equal(nrow(campaign_ranking(fits_frame()[0, ])), 0L)
})

test_that("a median, not a mean, combines repeats", {
  # One wild fit among three must not drag the compound's number with it.
  fits <- data.frame(
    experiment = c("a", "b", "c"),
    protein = "P", compound = "X", compound_id = 1L,
    kinact = c(1e-5, 1.1e-5, 1e-5), ki_m = c(1e-6, 1e-6, 1e-6),
    ratio = c(10, 11, 100000), ratio_se = NA_real_,
    max_binding = c(50, 51, 52), warnings = NA_character_,
    stringsAsFactors = FALSE
  )
  expect_equal(campaign_ranking(fits)$ratio, 11)
})

test_that("every plot returns a plotly object for real data", {
  fits <- fits_frame()
  r <- campaign_ranking(fits)

  for (p in list(
    rank_plot(r),
    kinact_ki_plot(r),
    coverage_plot(fits),
    replicate_plot(fits),
    progress_plot(list(library_compounds = 320L, compounds_tested = 4L))
  )) {
    expect_s3_class(p, "plotly")
  }
})

test_that("every plot survives an empty campaign", {
  empty <- campaign_ranking(NULL)
  for (p in list(
    rank_plot(empty),
    kinact_ki_plot(empty),
    coverage_plot(NULL),
    replicate_plot(NULL),
    progress_plot(list())
  )) {
    expect_s3_class(p, "plotly")
  }
})

test_that("plots say why they are empty rather than drawing nothing", {
  # Results exist, but none of them fitted: the message has to distinguish
  # that from "no experiments yet", or the analyst goes looking for a bug.
  unfitted <- data.frame(
    experiment = "Plate 01", protein = "P", compound = "X",
    compound_id = NA_integer_, kinact = NA_real_, ki_m = NA_real_,
    ratio = NA_real_, ratio_se = NA_real_, max_binding = 3,
    warnings = NA_character_, stringsAsFactors = FALSE
  )
  r <- campaign_ranking(unfitted)

  text <- paste(capture.output(str(rank_plot(r)$x$layoutAttrs)), collapse = " ")
  expect_match(text, "kinact/KI fit yet|No compound")
})

test_that("the kinact-KI plot leaves out compounds with no resolved KI", {
  # Without saturation KI is unidentifiable; plotting such a compound would
  # put it at an invented affinity.
  partial <- data.frame(
    experiment = c("a", "b"), protein = "P",
    compound = c("Resolved", "Unresolved"), compound_id = c(1L, 2L),
    kinact = c(1e-4, NA), ki_m = c(1e-6, NA), ratio = c(100, 50),
    ratio_se = c(1, 1), max_binding = c(80, 70), warnings = NA_character_,
    stringsAsFactors = FALSE
  )
  r <- campaign_ranking(partial)
  p <- kinact_ki_plot(r)
  expect_s3_class(p, "plotly")

  # Both are still ranked -- only the two-parameter plot drops one.
  expect_equal(nrow(r), 2L)
})

test_that("coverage caps the compounds it draws and keeps the strongest", {
  many <- do.call(rbind, lapply(seq_len(80), function(i) {
    data.frame(
      experiment = "Plate 01", protein = "P",
      compound = sprintf("Cmp%02d", i), compound_id = i,
      kinact = NA_real_, ki_m = NA_real_, ratio = NA_real_,
      ratio_se = NA_real_, max_binding = i, warnings = NA_character_,
      stringsAsFactors = FALSE
    )
  }))
  p <- coverage_plot(many, max_compounds = 10)
  expect_s3_class(p, "plotly")
  # The ten strongest, not the first ten alphabetically.
  drawn <- p$x$attrs[[1]]$y
  expect_equal(length(drawn), 10L)
  expect_true("Cmp80" %in% drawn)
  expect_false("Cmp01" %in% drawn)
})

test_that("replicate_plot only draws compounds measured more than once", {
  p <- replicate_plot(fits_frame())
  expect_s3_class(p, "plotly")

  # Only Cmp1 appears on two plates with a fit.
  single <- fits_frame()[fits_frame()$experiment == "Plate 01", ]
  expect_s3_class(replicate_plot(single), "plotly")
})

test_that("the ranking plot survives a compound screened against two targets", {
  # Every other fixture here is one protein, which is the one shape that
  # cannot produce this: the bar labels are factor levels, and a compound
  # reaching the top against two targets gives the same level twice.
  both <- rbind(fits_frame(), transform(fits_frame(), protein = "RACB"))

  r <- campaign_ranking(both)
  expect_equal(nrow(r), 8L)
  expect_equal(sum(duplicated(r$compound)), 4L)

  p <- rank_plot(r)
  expect_s3_class(p, "plotly")

  # A clashing name carries its target so the two bars can be told apart,
  # and the labels stay unique, which is what the factor needs.
  labels <- as.character(plotly::plotly_build(p)$x$data[[1]]$y)
  expect_false(any(duplicated(labels)))
  expect_true(any(grepl("Cmp1 (RACA)", labels, fixed = TRUE)))
  expect_true(any(grepl("Cmp1 (RACB)", labels, fixed = TRUE)))
})

test_that("one target leaves the ranking plot's labels as bare names", {
  p <- rank_plot(campaign_ranking(fits_frame()))
  labels <- as.character(plotly::plotly_build(p)$x$data[[1]]$y)

  expect_true(all(labels %in% c("Cmp1", "Cmp2", "Cmp3", "Cmp4")))
  expect_false(any(grepl("(", labels, fixed = TRUE)))
})

# A campaign the size of a real library is the case these views are least
# likely to have been tried on, and the one where a per-compound trace or a
# per-point label stops being a plot and becomes a wall.

many_fits <- function(n_compounds = 400L, n_experiments = 3L) {
  compounds <- sprintf("KWS-%04d", seq_len(n_compounds))
  do.call(rbind, lapply(seq_len(n_experiments), function(e) {
    data.frame(
      experiment = sprintf("Plate %02d", e),
      protein = "RACA",
      compound = compounds,
      compound_id = seq_len(n_compounds),
      kinact = 1e-4 * seq_len(n_compounds) / n_compounds,
      ki_m = 1e-6 * seq_len(n_compounds) / n_compounds,
      ratio = 10^(seq_len(n_compounds) / n_compounds * 4) * (1 + e / 10),
      ratio_se = NA_real_,
      max_binding = 50,
      warnings = NA_character_,
      stringsAsFactors = FALSE
    )
  }))
}

test_that("replicate_plot caps its traces and says that it has", {
  built <- plotly::plotly_build(replicate_plot(many_fits(), top_n = 25L))
  # One trace per compound, so the cap is the trace count.
  expect_equal(length(built$x$data), 25L)
  expect_match(built$x$layout$title$text, "25 of 400")

  # Below the cap nothing is dropped and nothing is claimed.
  small <- plotly::plotly_build(replicate_plot(many_fits(5L), top_n = 25L))
  expect_equal(length(small$x$data), 5L)
  expect_null(small$x$layout$title$text)
})

test_that("kinact_ki_plot labels only the head of the ranking", {
  # Past the point where every marker can carry its name, which is also
  # past the point where the GPU should be drawing them.
  r <- campaign_ranking(many_fits(2500L, 1L))
  built <- plotly::plotly_build(kinact_ki_plot(r, label_n = 30L))
  points <- built$x$data[[length(built$x$data)]]
  expect_equal(length(points$text), nrow(r))
  expect_equal(sum(nzchar(points$text)), 30L)
  # The named ones are the strongest, which is the order ranking arrives in.
  expect_equal(points$text[seq_len(30)], r$compound[seq_len(30)])
  # Above a couple of thousand points it is drawn by the GPU; webgl.js turns
  # that back into SVG where there is none.
  expect_equal(points$type, "scattergl")
})

test_that("ranking a library-sized campaign stays interactive", {
  fits <- many_fits(1000L, 4L)
  elapsed <- system.time(r <- campaign_ranking(fits))[["elapsed"]]
  expect_equal(nrow(r), 1000L)
  # Generous: this ran at 13 s before it was rewritten, and the point of the
  # bound is to catch a return to per-group data frames, not to time a
  # particular machine.
  expect_lt(elapsed, 5)
})

# More than one target is the shape these three views were least exercised
# on, and all three collapsed it: a compound screened against three targets
# has three fits per experiment, orders of magnitude apart, and treating
# them as one series turns selectivity into apparent irreproducibility.

two_targets <- function() {
  one <- many_fits(6L, 3L)
  other <- one
  other$protein <- "RACB"
  # A different potency on the second target, which is the whole point of
  # screening against it.
  other$ratio <- other$ratio / 500
  other$kinact <- other$kinact / 500
  other$max_binding <- 5
  rbind(one, other)
}

test_that("replicate_plot keeps a compound's targets apart", {
  built <- plotly::plotly_build(replicate_plot(two_targets(), top_n = 50L))

  # Six compounds on two targets: twelve series, not six.
  expect_equal(length(built$x$data), 12L)
  # One point per experiment in each, not one per experiment per target.
  expect_true(all(vapply(built$x$data, function(d) length(d$x), integer(1)) == 3L))
  # And the legend says which target each one is.
  names <- vapply(built$x$data, function(d) d$name, character(1))
  expect_true(all(grepl(" \u00b7 (RACA|RACB)$", names)))
  expect_false(anyDuplicated(names) > 0L)

  # A single-target campaign keeps bare compound names.
  plain <- plotly::plotly_build(replicate_plot(many_fits(6L, 3L), top_n = 50L))
  expect_true(all(grepl("^KWS-", vapply(plain$x$data, function(d) d$name, ""))))
})

test_that("coverage_plot gives every target its own row", {
  fits <- two_targets()
  built <- plotly::plotly_build(coverage_plot(fits))
  rows <- unlist(built$x$data[[1]]$y)

  expect_equal(length(rows), 12L)
  expect_false(anyDuplicated(rows) > 0L)
  # Every cell filled, and the second target's own binding kept rather than
  # overwritten by whichever row happened to be written last.
  z <- built$x$data[[1]]$z
  expect_false(any(is.na(unlist(z))))
  racb <- unlist(z)[rep(grepl("RACB", rows), length(unique(fits$experiment)))]
  expect_true(all(racb == 5))
})

test_that("the potency plot names a compound once and resolves its hover", {
  r <- campaign_ranking(two_targets())
  built <- plotly::plotly_build(kinact_ki_plot(r, label_n = 10L))
  points <- built$x$data[[length(built$x$data)]]

  # Twelve rows, six compounds: a name is written once, at its best target.
  named <- points$text[nzchar(points$text)]
  expect_equal(length(named), 6L)
  expect_false(anyDuplicated(named) > 0L)

  # customdata indexing is flattened by plotly and leaves the placeholder
  # showing in the hover box, so the hover text is built in full here.
  expect_false(any(grepl("%{", points$hovertext, fixed = TRUE)))
  expect_true(all(grepl("RACA|RACB", points$hovertext)))

  # Each iso-potency diagonal carries its value; an unlabelled one is just
  # a line.
  diagonals <- Filter(function(d) identical(d$mode, "lines+text"),
                      built$x$data)
  expect_gt(length(diagonals), 0L)
  expect_true(all(vapply(diagonals, function(d) nzchar(d$text[2]),
                         logical(1))))
})
