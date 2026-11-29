#' Maximal fat oxidation and Fatmax
#'
#' From a step test, finds the highest rate of fat oxidation (MFO) and the intensity at which it occurs (Fatmax),
#' with the Fatmax zone, Fatmin and the crossover point.
#'
#' @param .data The data of a step test, retrieved either from `incremental_normalize()` or `detect_outliers()`.
#' @param vo2_column,vco2_column The names (quoted) of the columns containing the oxygen uptake and the carbon
#' dioxide output. Default to `"VO2"` and `"VCO2"`.
#' @param heart_rate_column The name (quoted) of the column containing the heart rate. Default to `NULL`.
#' @param vo2_max The VO2max of the person, in the unit of the file, to express the intensities as a percentage of
#' it: a number, or the result of `vo2_max()`. Default to `NULL`.
#' @param average_last How many seconds at the end of each step are averaged. Default to `60`.
#' @param zone The Fatmax zone: the intensities at which fat oxidation is within this fraction of the maximum.
#' Default to `0.1`.
#' @param verbose A boolean indicating whether messages should be printed in the console. Default to `TRUE`.
#' @inheritParams substrate_oxidation
#'
#' @details
#' VO2 and VCO2 are averaged over the last minute of each completed step (`average_last`), and the fat and
#' carbohydrate oxidation of each step are calculated from them ([substrate_oxidation()]). Steps with a respiratory
#' exchange ratio above 1 are left out, as in the tests this analysis comes from, which stop there (Achten et al.,
#' 2002).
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
#' **Crossover**: the intensity from which more energy comes from carbohydrate than from fat (Brooks and Mercier,
#' 1994), read between the steps on either side.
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
#' @return a [tibble][tibble::tibble-package] with one row per marker: `marker`, `vo2`, `percent_vo2max` (with
#' `vo2_max`), `work_rate`, `heart_rate` (with `heart_rate_column`) and `fat_oxidation` (g/min) at that intensity.
#' The maximal fat oxidation is the `fat_oxidation` of the `"Fatmax"` row. The values of the steps are in the
#' `steps` attribute, and [autoplot()] draws them with the fitted curve.
#'
#' @references
#' Achten, J., Gleeson, M., & Jeukendrup, A. E. (2002). Determination of the exercise intensity that elicits maximal
#' fat oxidation. Medicine & Science in Sports & Exercise, 34(1), 92-97. \doi{10.1097/00005768-200201000-00015}
#'
#' Brooks, G. A., & Mercier, J. (1994). Balance of carbohydrate and lipid utilization during exercise: the "crossover"
#' concept. Journal of Applied Physiology, 76(6), 2253-2261. \doi{10.1152/jappl.1994.76.6.2253}
#'
#' Cheneviere, X., Malatesta, D., Peters, E. M., & Borrani, F. (2009). A mathematical model to describe fat oxidation
#' kinetics during graded exercise. Medicine & Science in Sports & Exercise, 41(8), 1615-1625.
#' \doi{10.1249/MSS.0b013e31819e2f91}
#'
#' Chrzanowski-Smith, O. J., Edinburgh, R. M., Thomas, M. P., Haralabidis, N., Williams, S., Betts, J. A., & Gonzalez,
#' J. T. (2020). The day-to-day reliability of peak fat oxidation and FATMAX. European Journal of Applied Physiology,
#' 120, 1745-1759. \doi{10.1007/s00421-020-04397-3}
#'
#' Croci, I., Borrani, F., Byrne, N., Wood, R., Hickman, I., Cheneviere, X., & Malatesta, D. (2014). Reproducibility
#' of Fatmax and fat oxidation rates during exercise in recreationally trained males. PLoS ONE, 9, e97930.
#' \doi{10.1371/journal.pone.0097930}
#'
#' Hogan, C., Cross, T. J., Tiong, M., Pratheepan, P., Blaxland, A., Machan, E., & Rooney, K. (2026). The agreement
#' between Fatmax and the gas-exchange and blood lactate thresholds: a systematic review and meta-analysis. Medicine &
#' Science in Sports & Exercise, 58, 2145-2162. \doi{10.1249/mss.0000000000004027}
#'
#' Jeukendrup, A. E., & Wallis, G. A. (2005). Measurement of substrate oxidation during exercise by means of gas
#' exchange measurements. International Journal of Sports Medicine, 26(Suppl 1), S28-S37. \doi{10.1055/s-2004-830512}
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
  heart_rate_column = NULL,
  vo2_max = NULL,
  equation = c("jeukendrup", "frayn", "peronnet"),
  average_last = 60,
  zone = 0.1,
  verbose = TRUE
) {
  equation <- match.arg(equation)
  if (is.null(attr(.data, "normalized")) || !identical(attr(.data, "incremental_type"), "step")) {
    stop(
      "Fatmax is found from a step test: use `incremental_normalize(incremental_type = \"step\")` first.", call. = FALSE
    )
  }
  columns <- c(vo2_column, vco2_column, heart_rate_column)
  unknown <- setdiff(columns, names(.data))
  if (length(unknown) > 0) {
    stop("It looks like the column ", paste(unknown, collapse = ", "), " does not exist.", call. = FALSE)
  }
  if (is.data.frame(vo2_max)) vo2_max <- vo2_max$VO2max_absolute
  step_length <- attr(.data, "step_length")

  ## the values of each completed step, from the breaths of the test that were kept
  in_test <- .data$protocol_phase == "step" & if ("outlier" %in% names(.data)) !.data$outlier else TRUE
  breaths <- data.frame(time = .data[[attr(.data, "time_column")]], as.data.frame(.data)[columns], check.names = FALSE)
  if ("step_work_rate" %in% names(.data)) breaths$work_rate <- .data$step_work_rate
  steps <- step_values(breaths[in_test, , drop = FALSE], step_length, average_last)
  steps <- substrate_oxidation(steps, vo2_column, vco2_column, equation = equation)
  names(steps)[match(
    c(vo2_column, heart_rate_column), names(steps)
  )] <- c("vo2", if (!is.null(heart_rate_column)) "heart_rate")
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
      first_crossing(steps$vo2, steps$rer, 1, rising = TRUE),
      first_crossing(steps$vo2, steps$fat_energy, 50, rising = FALSE)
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
    percent_vo2max = if (is.null(vo2_max)) NA_real_ else 100 * markers$vo2 / vo2_max,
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
    if (steps$fat_energy[1] <= 50) {
      message(
        "More energy came from carbohydrate than from fat from the first step on: ",
        "there is no crossover in this test."
      )
    }
    if (step_length < 180) {
      message("The steps lasted ", step_length, " s: Fatmax tests use steps of at least 3 min (Achten et al., 2002).")
    }
    if (!is.null(vo2_max) && out$percent_vo2max[1] > 75) {
      message(
        "Fatmax is above 75% of VO2max, where the calculation of fat oxidation may not be accurate ",
        "(Jeukendrup and Wallis, 2005)."
      )
    }
  }

  structure(out, steps = tibble::as_tibble(steps), curve = curve, class = c("whippr_fatmax", class(out)))
}

## The x at which y first reaches `level`, read between the points on either side; missing when it never does,
## or does from the first point on
first_crossing <- function(x, y, level, rising) {
  beyond <- if (rising) y >= level else y <= level
  first <- which(beyond)[1]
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
  zone <- c(marker("Fatmax zone, lower")$vo2, marker("Fatmax zone, upper")$vo2)
  width <- diff(range(steps$vo2))
  height <- max(steps$fat_oxidation, curve$fat_oxidation)
  where <- c(
    if (!is.na(top$work_rate)) sprintf("%.0f W", top$work_rate),
    if (!is.na(top$heart_rate)) sprintf("%.0f beats/min", top$heart_rate),
    if (!is.na(top$percent_vo2max)) sprintf("%.0f%% of VO2max", top$percent_vo2max)
  )

  ggplot2::ggplot(steps, ggplot2::aes(vo2, fat_oxidation)) +
    ggplot2::annotate(
      "rect", xmin = zone[1], xmax = zone[2], ymin = -Inf, ymax = Inf, fill = colours[["faint"]], alpha = 0.3
    ) +
    ggplot2::annotate(
      "text", x = mean(zone), y = 0.04 * height, label = "Fatmax zone\nwithin 10%", size = 3, lineheight = 1,
      colour = colours[["muted"]]
    ) +
    ggplot2::geom_line(data = curve, colour = colours[["curve"]], linewidth = 0.9) +
    ggplot2::geom_point(shape = 21, size = 2.4, stroke = 0.8, colour = colours[["curve"]], fill = colours[["paper"]]) +
    label_layers(
      top$vo2, top$fat_oxidation, label_x = top$vo2 + 0.2 * width, label_y = 1.16 * top$fat_oxidation,
      value = sprintf("%.2f g/min", top$fat_oxidation),
      detail = paste0(
        sprintf("Fatmax at a VO2 of %.3g", top$vo2),
        if (length(where)) paste0("\n", paste(where, collapse = " \u00b7 "))
      ),
      colours = colours, bend = 0.25
    ) +
    ggplot2::scale_y_continuous(limits = c(0, 1.32 * height), expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::labs(
      title = "Maximal fat oxidation",
      subtitle = "Third-order polynomial through zero, fitted to the steps with an RER of 1 or less",
      x = "VO2", y = "Fat oxidation (g/min)"
    ) +
    theme_whippr()
}
