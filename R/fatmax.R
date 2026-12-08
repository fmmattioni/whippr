#' Maximal fat oxidation and Fatmax
#'
#' From a step test, finds the highest rate of fat oxidation (MFO) and the intensity at which it occurs (Fatmax),
#' with the Fatmax zone, Fatmin and the crossover point.
#'
#' @param .data The data of a step test, retrieved either from `incremental_normalize()` or `detect_outliers()`.
#' @param vo2_column,vco2_column The names (quoted) of the columns containing the oxygen uptake and the carbon
#' dioxide output (not per kg). Default to `"VO2"` and `"VCO2"`.
#' @param heart_rate_column The name (quoted) of the column containing the heart rate. Default to `"HR"`; left out
#' when the data have no such column, or no heart rate in it.
#' @param vo2max The VO2max of the participant, in the unit of the VO2 column, to express the intensities as a
#' percentage of it: a number, or the result of `vo2_max()` or `perform_max()`. Default to `NULL`, and `NA` is taken
#' too: no percentage.
#' @param average_last How many seconds at the end of each step are averaged. Default to `60`.
#' @param zone The Fatmax zone: the intensities at which fat oxidation is within this fraction of the maximum, between
#' 0 and 1. Default to `0.1`.
#' @param crossover The percentage of the energy from carbohydrate that defines the crossover point. Default to
#' `50`. See `Details`.
#' @param verbose A boolean indicating whether messages should be printed in the console. Default to `TRUE`.
#' @inheritParams substrate_oxidation
#'
#' @details
#' VO2 and VCO2 are averaged over the last minute of each completed step (`average_last`), and the fat and
#' carbohydrate oxidation of each step are calculated from them ([substrate_oxidation()]). Steps with a respiratory
#' exchange ratio above 1 are left out: there fat oxidation is zero, and Achten et al. (2002) shortened the steps to 2
#' minutes once it reached 1.0, to reach exhaustion.
#'
#' **Maximal fat oxidation and Fatmax.** A third-order polynomial through zero is fitted to fat oxidation against
#' VO2, and its highest point within the steps of the test gives both (Cheneviere et al., 2009; Croci et al.,
#' 2014). The highest measured step is given beside it (`"Fatmax (measured)"`): it is what Achten et al. (2002)
#' defined, and it can be off by one step. A fitted curve is recommended by Chrzanowski-Smith et al. (2020) and
#' Hogan et al. (2026).
#'
#' **Fatmax zone**: the intensities at which the fitted fat oxidation is within 10% of the maximum (Achten et al.,
#' 2002).
#'
#' **Fatmin**: the intensity at which fat oxidation reaches zero, where the respiratory exchange ratio reaches 1
#' (Achten et al., 2002). It is read between the steps on either side.
#'
#' **Crossover**: the intensity at which carbohydrate gives `crossover` percent of the energy. Brooks and Mercier
#' (1994) defined it as the intensity from which the energy from carbohydrate "predominates" over the energy from fat:
#' 50%, the default. The Montpellier group places it where carbohydrate gives 70% of the energy, at a respiratory
#' exchange ratio of about 0.90 (Michallet et al., 2008; Brun et al., 2022): use `crossover = 70` to compare with
#' their studies. It is read between the steps on either side with a straight line, whippr's choice: no source gives
#' a method, and Michallet et al. (2008) smoothed the steps first. With the 70% definition, the crossover varied by
#' 9% between two treadmill tests of 12 young men, four days apart (Marzouki et al., 2014), and by 14% between two
#' cycling tests of 14 adults measured with Douglas bags, and by 21% with a breath-by-breath cart (Michallet et al.,
#' 2008).
#'
#' Each intensity is given as VO2, and as the work rate and the heart rate that go with that VO2 in the test.
#'
#' **What to keep in mind.**
#'
#' * The test protocol matters. The test was developed after an overnight fast, with steps of three or five
#'   minutes (Achten et al., 2002), and an overnight fast is recommended (Hogan et al., 2026).
#' * One test is not precise. Between two tests of the same 97 adults, maximal fat oxidation varied by 21% and
#'   Fatmax by 26% (Chrzanowski-Smith et al., 2020); in 15 trained men by 23% and 21% with this polynomial (Croci et
#'   al., 2014).
#' * Fatmax is not a threshold. Across 42 studies it was lower than the first threshold by 6% of VO2max, or 22 W, on
#'   average, and the two "should not be used interchangeably" (Hogan et al., 2026).
#' * From about 75% of VO2max the calculation of fat oxidation may not be accurate (Jeukendrup and Wallis, 2005).
#'
#' @return a [tibble][tibble::tibble-package] with one row per marker: `marker`, `vo2` (in the unit of the VO2
#' column), `percent_vo2max` (with `vo2max`), `work_rate` (W), `heart_rate` (beats/min, with a heart rate column) and
#' `fat_oxidation` (g/min) at that intensity. The maximal fat oxidation is the `fat_oxidation` of the `"Fatmax"` row.
#' The attribute `units` gives the unit of each column. The values of the steps are in the `steps` attribute, and
#' [autoplot()] draws them with the fitted curve.
#'
#' @references
#' Achten, J., Gleeson, M., & Jeukendrup, A. E. (2002). Determination of the exercise intensity that elicits maximal
#' fat oxidation. Medicine & Science in Sports & Exercise, 34(1), 92-97. \doi{10.1097/00005768-200201000-00015}
#'
#' Brooks, G. A., & Mercier, J. (1994). Balance of carbohydrate and lipid utilization during exercise: the "crossover"
#' concept. Journal of Applied Physiology, 76(6), 2253-2261. \doi{10.1152/jappl.1994.76.6.2253}
#'
#' Brun, J.-F., Myzia, J., Varlet-Marie, E., Raynaud de Mauverger, E., & Mercier, J. (2022). Beyond the calorie
#' paradigm: taking into account in practice the balance of fat and carbohydrate oxidation during exercise?
#' Nutrients, 14(8), 1605. \doi{10.3390/nu14081605}
#'
#' Cheneviere, X., Malatesta, D., Peters, E. M., & Borrani, F. (2009). A mathematical model to describe fat oxidation
#' kinetics during graded exercise. Medicine & Science in Sports & Exercise, 41(8), 1615-1625.
#' \doi{10.1249/MSS.0b013e31819e2f91}
#'
#' Chrzanowski-Smith, O. J., Edinburgh, R. M., Thomas, M. P., Haralabidis, N., Williams, S., Betts, J. A., & Gonzalez,
#' J. T. (2020). The day-to-day reliability of peak fat oxidation and FATMAX. European Journal of Applied Physiology,
#' 120(8), 1745-1759. \doi{10.1007/s00421-020-04397-3}
#'
#' Croci, I., Borrani, F., Byrne, N., Wood, R., Hickman, I., Cheneviere, X., & Malatesta, D. (2014). Reproducibility
#' of Fatmax and fat oxidation rates during exercise in recreationally trained males. PLoS ONE, 9(6), e97930.
#' \doi{10.1371/journal.pone.0097930}
#'
#' Hogan, C., Cross, T. J., Tiong, M., Pratheepan, P., Blaxland, A., Machan, E., & Rooney, K. (2026). The agreement
#' between Fatmax and the gas-exchange and blood lactate thresholds: a systematic review and meta-analysis. Medicine &
#' Science in Sports & Exercise, 58(9), 2145-2162. \doi{10.1249/mss.0000000000004027}
#'
#' Jeukendrup, A. E., & Wallis, G. A. (2005). Measurement of substrate oxidation during exercise by means of gas
#' exchange measurements. International Journal of Sports Medicine, 26(Suppl 1), S28-S37. \doi{10.1055/s-2004-830512}
#'
#' Marzouki, H., Farhani, Z., Gmada, N., Tabka, Z., Shephard, R. J., & Bouhlel, E. (2014). Relative and absolute
#' reliability of the crossover and maximum fat oxidation points during treadmill running. Science & Sports, 29(6),
#' e107-e114. \doi{10.1016/j.scispo.2014.07.013}
#'
#' Michallet, A.-S., Tonini, J., Regnier, J., Guinot, M., Favre-Juvin, A., Bricout, V., Halimi, S., Wuyam, B., &
#' Flore, P. (2008). Methodological aspects of crossover and maximum fat-oxidation rate point determination. Diabetes
#' & Metabolism, 34(5), 514-523. \doi{10.1016/j.diabet.2008.04.004}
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
#' fatmax(step_test, vo2_column = "V'O2 (STPD)", vco2_column = "V'CO2", verbose = FALSE)
fatmax <- function(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  heart_rate_column = "HR",
  vo2max = NULL,
  equation = c("jeukendrup", "frayn", "peronnet"),
  average_last = 60,
  zone = 0.1,
  crossover = 50,
  verbose = TRUE
) {
  equation <- match.arg(equation)
  if (!is.numeric(crossover) || length(crossover) != 1 || is.na(crossover) || crossover <= 0 || crossover >= 100) {
    stop("`crossover` must be a percentage between 0 and 100.", call. = FALSE)
  }
  if (!is.numeric(zone) || length(zone) != 1 || is.na(zone) || zone <= 0 || zone >= 1) {
    stop("`zone` must be a fraction between 0 and 1: 0.1 for within 10% of the maximum.", call. = FALSE)
  }
  if (is.null(attr(.data, "normalized")) || !identical(attr(.data, "incremental_type"), "step")) {
    stop(
      "Fatmax is found from a step test: use `incremental_normalize(incremental_type = \"step\")` first.", call. = FALSE
    )
  }
  check_vo2_column(.data, vo2_column)
  check_vo2_column(.data, vco2_column)
  if (is.data.frame(vo2max)) vo2max <- vo2max$vo2max_absolute
  if (!is.null(vo2max) && (length(vo2max) != 1 || !(is.na(vo2max) || (is.numeric(vo2max) && vo2max > 0)))) {
    stop("`vo2max` must be the result of `vo2_max()` or `perform_max()`, one positive number, or NA.", call. = FALSE)
  }
  check_vo2_unit(vo2max, .data, vo2_column, "vo2max")
  step_length <- attr(.data, "step_length")
  heart_rate <- heart_rate_values(.data, heart_rate_column)
  if (!is.null(heart_rate)) .data[[heart_rate_column]] <- heart_rate

  ## the values of each completed step, from the breaths of the test that were kept
  breaths <- step_breaths(
    .data, c(vo2 = vo2_column, vco2 = vco2_column, heart_rate = if (!is.null(heart_rate)) heart_rate_column)
  )
  steps <- step_values(breaths, step_length, average_last)
  ## the unit of VO2 travels with the columns, so that L/min or mL/min are recognised
  attr(steps, "units") <- c(vo2 = unit_of(.data, vo2_column), vco2 = unit_of(.data, vco2_column))
  steps <- substrate_oxidation(steps, "vo2", "vco2", equation = equation)
  for (missing in setdiff(c("work_rate", "heart_rate"), names(steps))) steps[[missing]] <- NA_real_
  steps <- steps[c(
    "step", "time", "vo2", "work_rate", "heart_rate", "rer", "fat_oxidation", "carbohydrate_oxidation", "fat_energy"
  )]

  ## the tests this analysis comes from stop at a respiratory exchange ratio of 1
  fitted <- steps[which(steps$rer <= 1), ]
  if (nrow(fitted) < 4) {
    stop(
      "Fatmax needs at least four completed steps with a respiratory exchange ratio of 1 or less: there ",
      if (nrow(fitted) == 1) "is 1." else paste0("are ", nrow(fitted), "."),
      call. = FALSE
    )
  }

  ## a third-order polynomial through zero (Cheneviere et al., 2009); VO2 is scaled so that its powers stay small
  scale <- max(fitted$vo2)
  x <- fitted$vo2 / scale
  polynomial <- stats::lm.fit(cbind(x, x^2, x^3), fitted$fat_oxidation)$coefficients
  curve <- data.frame(vo2 = seq(min(fitted$vo2), max(fitted$vo2), length.out = 1000))
  curve$fat_oxidation <- as.vector(cbind(
    curve$vo2 / scale, (curve$vo2 / scale)^2, (curve$vo2 / scale)^3
  ) %*% polynomial)
  top <- which.max(curve$fat_oxidation)
  in_zone <- range(curve$vo2[curve$fat_oxidation >= (1 - zone) * curve$fat_oxidation[top]])
  highest <- which.max(fitted$fat_oxidation)

  markers <- data.frame(
    marker = c("Fatmax", "Fatmax zone, lower", "Fatmax zone, upper", "Fatmax (measured)", "Fatmin", "Crossover"),
    vo2 = c(
      curve$vo2[top], in_zone, fitted$vo2[highest],
      first_crossing(steps$vo2, steps$rer, 1),
      ## shortcut: a straight line between the two steps, whippr's choice; no source gives a method
      first_crossing(steps$vo2, 100 - steps$fat_energy, crossover)
    )
  )
  ## the work rate and the heart rate that go with each VO2 in the test
  at_vo2 <- function(values) {
    if (all(is.na(values))) rep(NA_real_, nrow(markers)) else stats::approx(
      steps$vo2, values, markers$vo2, ties = mean
    )$y
  }
  out <- tibble::tibble(
    marker = markers$marker,
    vo2 = markers$vo2,
    percent_vo2max = if (is.null(vo2max)) NA_real_ else 100 * markers$vo2 / vo2max,
    work_rate = at_vo2(steps$work_rate),
    heart_rate = at_vo2(steps$heart_rate),
    fat_oxidation = c(
      curve$fat_oxidation[top], curve$fat_oxidation[match(in_zone, curve$vo2)], fitted$fat_oxidation[highest],
      if (is.na(markers$vo2[5])) NA_real_ else 0, at_vo2(steps$fat_oxidation)[6]
    )
  )

  if (verbose) {
    message(sprintf(
      "Maximal fat oxidation: %.2f g/min at a VO2 of %.4g%s.", out$fat_oxidation[1], out$vo2[1],
      if (is.na(out$work_rate[1])) "" else sprintf(" (%.0f W)", out$work_rate[1])
    ))
    if (top %in% c(1, nrow(curve))) {
      message(
        "Fat oxidation was highest at the ", if (top == 1) "first" else "last",
        " step that was analysed: the test may not have reached Fatmax on that side."
      )
    }
    if (is.na(out$vo2[6])) {
      from_start <- 100 - steps$fat_energy[1] >= crossover
      message(
        "There is no crossover in this test: carbohydrate gave ", if (from_start) "at least " else "less than ",
        crossover, "% of the energy ", if (from_start) "from the first step on." else "at every step."
      )
    }
    if (step_length < 180) {
      message("The steps lasted ", step_length, " s: Fatmax tests use steps of at least 3 min (Achten et al., 2002).")
    }
    if (isTRUE(out$percent_vo2max[1] > 75)) {
      message(
        "Fatmax is above 75% of VO2max, where the calculation of fat oxidation may not be accurate ",
        "(Jeukendrup and Wallis, 2005)."
      )
    }
  }

  structure(
    out, steps = tibble::as_tibble(steps), curve = curve, crossover = crossover, zone = zone,
    units = c(
      vo2 = unit_of(.data, vo2_column), percent_vo2max = "%", work_rate = "W", heart_rate = "beats/min",
      fat_oxidation = "g/min"
    ),
    class = c("whippr_fatmax", class(out))
  )
}

## The x at which y first reaches `level` from below, read between the points on either side; missing when it never
## does, or does from the first point on
first_crossing <- function(x, y, level) {
  first <- which(y >= level)[1]
  if (is.na(first) || first == 1) return(NA_real_)
  x[first - 1] + (level - y[first - 1]) / (y[first] - y[first - 1]) * (x[first] - x[first - 1])
}

#' @rdname fatmax
#' @param object The result of [fatmax()].
#' @param ... Not used.
#' @export
autoplot.whippr_fatmax <- function(object, ...) {
  colours <- whippr_colours()
  steps <- as.data.frame(attr(object, "steps"))
  curve <- attr(object, "curve")
  marker <- function(name) as.data.frame(object)[object$marker == name, ]
  top <- marker("Fatmax")
  cross <- marker("Crossover")
  zone <- c(marker("Fatmax zone, lower")$vo2, marker("Fatmax zone, upper")$vo2)
  width <- diff(range(steps$vo2))
  height <- max(steps$fat_oxidation, curve$fat_oxidation)
  unit <- attr(object, "units")[["vo2"]]
  ## the labels have several lines, which cannot hold the symbols of gas_label(): they give the VO2 by its value
  where <- c(
    if (!is.na(top$work_rate)) sprintf("%.0f W", top$work_rate),
    if (!is.na(top$heart_rate)) sprintf("%.0f beats/min", top$heart_rate),
    if (!is.na(top$percent_vo2max)) sprintf("%.0f%% of maximum", top$percent_vo2max)
  )
  ## the crossover: a dashed line down to the axis, labelled under the curve, on the side of Fatmax where it is higher
  crossing <- if (!is.na(cross$vo2)) {
    left <- cross$vo2 > top$vo2
    list(
      ggplot2::annotate(
        "segment", x = cross$vo2, xend = cross$vo2, y = 0, yend = cross$fat_oxidation, colour = colours[["second"]],
        linewidth = 0.5, linetype = "22"
      ),
      ggplot2::annotate(
        "point", x = cross$vo2, y = cross$fat_oxidation, shape = 21, size = 2.4, stroke = 0.8,
        colour = colours[["paper"]], fill = colours[["second"]]
      ),
      ggplot2::annotate(
        "text", x = cross$vo2 + (if (left) -0.02 else 0.02) * width, y = cross$fat_oxidation / 2,
        hjust = as.numeric(left), size = 3, lineheight = 1, colour = colours[["second"]],
        label = sprintf(
          "Crossover at %s\n%g%% of the energy\nfrom carbohydrate", vo2_with_unit(cross$vo2, unit),
          attr(object, "crossover")
        )
      )
    )
  }

  ggplot2::ggplot(steps, ggplot2::aes(vo2, fat_oxidation)) +
    ggplot2::annotate(
      "rect", xmin = zone[1], xmax = zone[2], ymin = -Inf, ymax = Inf, fill = colours[["faint"]], alpha = 0.3
    ) +
    ggplot2::annotate(
      "text", x = mean(zone), y = 1.3 * height, label = sprintf("Fatmax zone\nwithin %g%%", 100 * attr(object, "zone")),
      size = 3, lineheight = 1, vjust = 1, colour = colours[["muted"]]
    ) +
    ggplot2::geom_line(data = curve, colour = colours[["curve"]], linewidth = 0.9) +
    ggplot2::geom_point(shape = 21, size = 2.4, stroke = 0.8, colour = colours[["curve"]], fill = colours[["paper"]]) +
    crossing +
    label_layers(
      top$vo2, top$fat_oxidation, label_x = top$vo2 + 0.2 * width, label_y = 1.16 * top$fat_oxidation,
      value = sprintf("%.2f g/min", top$fat_oxidation),
      detail = paste0(
        sprintf("Fatmax at %s", vo2_with_unit(top$vo2, unit)),
        if (length(where)) paste0("\n", paste(where, collapse = " \u00b7 "))
      ),
      colours = colours, bend = 0.25
    ) +
    ## the curve can dip below zero outside the steps: it is cut at the axis, not dropped
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::coord_cartesian(ylim = c(-0.04 * height, 1.32 * height)) +
    ggplot2::labs(
      title = "Maximal fat oxidation",
      subtitle = "Third-order polynomial through zero, fitted to the steps with an RER of 1 or less",
      x = gas_label(axis_label("VO2", unit)), y = "Fat oxidation (g/min)"
    ) +
    theme_whippr()
}
