# app/logic/kinetics_fields.R

box::use(
  shiny[tagList],
)

box::use(
  app / logic / ui_components[sym],
)

# Kinetics fitting thresholds, for the fields of the settings modal and of the
# conversion sidebar. `key` is the name in the user settings.
# strict_min/strict_max mark bounds the value must stay inside (an alpha of 0
# or 1 decides nothing).
#' @export
kinetics_fields <- list(
  list(
    key = "kinetics_curvature_alpha",
    label = "Curvature significance level",
    tip = "Significance level of the F-test that prefers the curved (hyperbolic) global model over the straight line. Below it, kinact and KI are told apart; above it only kinact/KI is reported.",
    min = 0,
    max = 1,
    step = 0.01,
    strict_min = TRUE,
    strict_max = TRUE,
    integer = FALSE
  ),
  list(
    key = "kinetics_plateau_min_reached",
    label = "Own plateau from [fraction reached]",
    tip = "Fraction of its plateau a concentration's curve must reach within the measured time to get a plateau of its own in the global fit. Curves still rising share one plateau.",
    min = 0,
    max = 1,
    step = 0.05,
    strict_min = TRUE,
    strict_max = TRUE,
    integer = FALSE
  ),
  list(
    key = "kinetics_plateau_max_spread",
    label = "Max. plateau spread [% points]",
    tip = "Spread between the fitted plateaus above which the 'Plateaus differ' warning is raised. The kinetic model assumes one maximum occupancy.",
    min = 0,
    max = 100,
    step = 1,
    strict_min = TRUE,
    strict_max = FALSE,
    integer = FALSE
  ),
  list(
    key = "kinetics_ki_max_rel_se",
    label = tagList("Max. relative SE of", sym("K", "I")),
    tip = "Largest relative standard error of KI at which kinact and KI are still reported separately. 0.5 means ±50 %.",
    min = 0,
    max = 5,
    step = 0.05,
    strict_min = TRUE,
    strict_max = FALSE,
    integer = FALSE
  ),
  list(
    key = "kinetics_ki_max_over_conc",
    label = tagList("Max.", sym("K", "I"), "/ highest concentration"),
    tip = "How far above the highest tested concentration KI may lie and still be reported separately. Beyond it KI is an extrapolation.",
    min = 0,
    max = 100,
    step = 0.5,
    strict_min = TRUE,
    strict_max = FALSE,
    integer = FALSE
  ),
  list(
    key = "kinetics_bootstrap_n",
    label = "Bootstrap refits",
    tip = "Residual-bootstrap refits behind the 95 % confidence intervals. 999 makes the interval ends whole order statistics; more refits cost fit time.",
    min = 99,
    max = 9999,
    step = 100,
    strict_min = FALSE,
    strict_max = FALSE,
    integer = TRUE
  ),
  list(
    key = "kinetics_bootstrap_min_success",
    label = "Min. converged refits [fraction]",
    tip = "Fraction of the bootstrap refits that must converge before a confidence interval is reported at all.",
    min = 0,
    max = 1,
    step = 0.05,
    strict_min = TRUE,
    strict_max = FALSE,
    integer = FALSE
  )
)

kinetics_value_ok <- function(f, v) {
  !is.null(v) &&
    length(v) == 1L &&
    !is.na(v) &&
    (if (f$strict_min) v > f$min else v >= f$min) &&
    (if (f$strict_max) v < f$max else v <= f$max) &&
    (!f$integer || v == floor(v))
}

# What is wrong with a value, NULL if nothing is
#' @export
kinetics_problem <- function(f, v) {
  if (kinetics_value_ok(f, v)) {
    NULL
  } else if (f$integer && isTRUE(v != floor(v))) {
    "Must be a whole number"
  } else {
    sprintf(
      "Must be %s %s and %s %s",
      if (f$strict_min) "greater than" else "at least",
      f$min,
      if (f$strict_max) "below" else "at most",
      f$max
    )
  }
}
