#' Cycling efficiency
#'
#' Gross efficiency of each step of a cycling step test, and delta efficiency across the steps.
#'
#' @param .data The data of a cycling step test, retrieved either from `incremental_normalize()` (with
#' `work_rate_magic = TRUE`) or `detect_outliers()`.
#' @inheritParams fatmax
#'
#' @details
#' VO2 and VCO2 are averaged over the last minute of each completed step (`average_last`), and the energy
#' expenditure is calculated from them with [substrate_oxidation()].
#'
#' * **Gross efficiency**: the work rate divided by the energy expenditure (Moseley and Jeukendrup, 2001; Ettema
#'   and Loras, 2009). It is the expression of efficiency that Ettema and Loras (2009) consider the most relevant.
#' * **Delta efficiency**: the reciprocal of the slope of the energy expenditure against the work rate, across the
#'   steps (Moseley and Jeukendrup, 2001). It is protocol-independent only if that relation is linear (Ettema and
#'   Loras, 2009).
#'
#' Steps with a respiratory exchange ratio above 1 are marked as not valid and left out of delta efficiency:
#' above it, energy that is not measured by the gas exchange contributes (Moseley and Jeukendrup, 2001).
#'
#' In 17 men, gross efficiency was 19.8% (standard deviation 0.6) and delta efficiency 25.8% (1.5), with a
#' coefficient of variation between three tests of 4.2% and 6.7% (Moseley and Jeukendrup, 2001). They took the
#' energy expenditure from the equation of Brouwer, which gives values about 0.4% lower than the default here.
#'
#' @return a [tibble][tibble::tibble-package] with one row per completed step: `step`, `work_rate` (W),
#' `vo2`, `rer`, `energy_expenditure` (W), `gross_efficiency` (%) and `valid`. Delta efficiency (%) is in the
#' `delta_efficiency` attribute.
#'
#' @references
#' Ettema, G., & Loras, H. W. (2009). Efficiency in cycling: a review. European Journal of Applied Physiology, 106(1),
#' 1-14. \doi{10.1007/s00421-009-1008-7}
#'
#' Moseley, L., & Jeukendrup, A. E. (2001). The reliability of cycling efficiency. Medicine & Science in Sports &
#' Exercise, 33(4), 621-627. \doi{10.1097/00005768-200104000-00017}
#'
#' @export
#'
#' @examples
#' df <- read_data(system.file("step_cortex.xlsx", package = "whippr"))
#' step_test <- incremental_normalize(
#'   df,
#'   incremental_type = "step",
#'   baseline_length = 120,
#'   work_rate_magic = TRUE,
#'   baseline_intensity = 0,
#'   step_start = 50,
#'   step_increase = 25,
#'   step_length = 180
#' )
#' cycling_efficiency(step_test, vo2_column = "V'O2 (STPD)", vco2_column = "V'CO2", verbose = FALSE)
cycling_efficiency <- function(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  equation = c("jeukendrup", "frayn", "peronnet"),
  average_last = 60,
  verbose = TRUE
) {
  equation <- match.arg(equation)
  steps <- step_energy(.data, vo2_column, vco2_column, equation, average_last)
  steps$energy_expenditure <- steps$energy_expenditure * 4186.8 / 60
  steps$gross_efficiency <- 100 * steps$work_rate / steps$energy_expenditure

  valid <- steps[steps$valid, ]
  delta <- if (nrow(valid) >= 3) {
    100 / (stats::cov(valid$work_rate, valid$energy_expenditure) / stats::var(valid$work_rate))
  } else {
    NA_real_
  }
  if (verbose) {
    message(if (is.na(delta)) {
      "Delta efficiency needs at least three steps with a respiratory exchange ratio of 1 or less."
    } else {
      sprintf(
        "Delta efficiency: %.1f%%, from %d steps (%g to %g W). Gross efficiency at the last of them: %.1f%%.",
        delta, nrow(valid), min(valid$work_rate), max(valid$work_rate), valid$gross_efficiency[nrow(valid)]
      )
    })
  }

  out <- tibble::as_tibble(steps[c(
    "step", "work_rate", "vo2", "rer", "energy_expenditure", "gross_efficiency", "valid"
  )])
  attr(out, "delta_efficiency") <- delta
  out
}

#' Running economy
#'
#' The oxygen cost and the energy cost of running at each step of a treadmill step test.
#'
#' @param .data The data of a treadmill step test, retrieved either from `incremental_normalize()` or
#' `detect_outliers()`. Give the speeds in km/h in `step_start`, `step_increase` and `baseline_intensity` of
#' `incremental_normalize()`, with `work_rate_magic = TRUE`: the work rate of each step is then its speed.
#' @param body_mass The body mass, in kg.
#' @inheritParams fatmax
#'
#' @details
#' VO2 and VCO2 are averaged over the last minute of each completed step (`average_last`).
#'
#' * **Oxygen cost**: the VO2 per kilogram of body mass and per kilometre run, in mL/kg/km.
#' * **Energy cost**: the energy expenditure ([substrate_oxidation()]) per kilogram and per kilometre, in
#'   kcal/kg/km (Fletcher et al., 2009).
#'
#' The energy cost is the measure to use: the oxygen cost does not take into account the change from fat to
#' carbohydrate as running gets faster, which changes the energy that each litre of oxygen yields. In 172 trained
#' runners the energy cost rose by 3.7% from the slowest to the fastest step below the lactate turn point, while
#' the oxygen cost did not change (Shaw et al., 2014). The typical error of either was about 3% (Shaw et al.,
#' 2014).
#'
#' Steps with a respiratory exchange ratio above 1 are marked as not valid: above the maximal lactate steady
#' state, energy that is not measured by the gas exchange contributes (Fletcher et al., 2009).
#'
#' @return a [tibble][tibble::tibble-package] with one row per completed step: `step`, `speed` (km/h), `vo2`,
#' `rer`, `oxygen_cost` (mL/kg/km), `energy_cost` (kcal/kg/km) and `valid`.
#'
#' @references
#' Fletcher, J. R., Esau, S. P., & MacIntosh, B. R. (2009). Economy of running: beyond the measurement of oxygen
#' uptake. Journal of Applied Physiology, 107(6), 1918-1922. \doi{10.1152/japplphysiol.00307.2009}
#'
#' Shaw, A. J., Ingham, S. A., & Folland, J. P. (2014). The valid measurement of running economy in runners. Medicine
#' & Science in Sports & Exercise, 46(10), 1968-1973. \doi{10.1249/MSS.0000000000000311}
#'
#' @export
running_economy <- function(
  .data,
  body_mass,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  equation = c("jeukendrup", "frayn", "peronnet"),
  average_last = 60
) {
  equation <- match.arg(equation)
  if (missing(body_mass) || !is.numeric(body_mass) || length(body_mass) != 1 || body_mass <= 0) {
    stop("`body_mass` must be one number of kilograms.", call. = FALSE)
  }
  steps <- step_energy(.data, vo2_column, vco2_column, equation, average_last)
  ## km/h to km/min
  per_minute <- steps$work_rate / 60
  vo2_ml <- steps$vo2 * if (in_litres(.data, vo2_column)) 1000 else 1

  tibble::tibble(
    step = steps$step,
    speed = steps$work_rate,
    vo2 = steps$vo2,
    rer = steps$rer,
    oxygen_cost = vo2_ml / body_mass / per_minute,
    energy_cost = steps$energy_expenditure / body_mass / per_minute,
    valid = steps$valid
  )
}

## The energy expenditure of each completed step of a step test, in kcal/min
step_energy <- function(.data, vo2_column, vco2_column, equation, average_last) {
  if (is.null(attr(.data, "normalized")) || !identical(
    attr(.data, "incremental_type"), "step"
  ) || !"step_work_rate" %in% names(.data)) {
    stop(
      "This is for step tests: use `incremental_normalize(incremental_type = \"step\", work_rate_magic = TRUE)` first.",
      call. = FALSE
    )
  }
  unknown <- setdiff(c(vo2_column, vco2_column), names(.data))
  if (length(unknown) > 0) {
    stop("It looks like the column ", paste(unknown, collapse = ", "), " does not exist.", call. = FALSE)
  }
  in_test <- .data$protocol_phase == "step" & if ("outlier" %in% names(.data)) !.data$outlier else TRUE
  breaths <- data.frame(
    time = .data[[attr(.data, "time_column")]], vo2 = .data[[vo2_column]], vco2 = .data[[vco2_column]],
    work_rate = .data$step_work_rate
  )[in_test, ]
  steps <- step_values(breaths, attr(.data, "step_length"), average_last)
  if (nrow(steps) == 0) {
    stop("No step of the test was completed.", call. = FALSE)
  }
  ## the unit of VO2 travels with the columns, so that L/min or mL/min are recognised
  gases <- substrate_oxidation(
    structure(data.frame(steps$vo2, steps$vco2), names = c(vo2_column, vco2_column), units = attr(.data, "units")),
    vo2_column, vco2_column, equation = equation
  )
  steps$rer <- gases$rer
  steps$energy_expenditure <- gases$energy_expenditure
  steps$valid <- steps$rer <= 1
  steps
}
