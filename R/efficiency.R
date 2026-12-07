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
#' @return a `whippr_efficiency` [tibble][tibble::tibble-package] with one row per completed step: `step`,
#' `work_rate` (W), `vo2`, `rer`, `energy_expenditure` (W), `gross_efficiency` (%) and `valid`. Delta efficiency (%)
#' is in the `delta_efficiency` attribute. [autoplot()] draws the energy expenditure against the work rate, with
#' the line of delta efficiency, the gross efficiency of each step, and the steps left out in red.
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
#' efficiency <- cycling_efficiency(
#'   step_test, vo2_column = "V'O2 (STPD)", vco2_column = "V'CO2", verbose = FALSE
#' )
#' efficiency
#' autoplot(efficiency)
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
  ## kcal/min to W
  steps$energy_expenditure <- steps$energy_expenditure * kj_per_kcal * 1000 / 60
  steps$gross_efficiency <- 100 * steps$work_rate / steps$energy_expenditure

  valid <- steps[steps$valid, ]
  delta <- if (nrow(valid) >= 3) {
    100 / straight_line(valid$work_rate, valid$energy_expenditure)[["slope"]]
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
  class(out) <- c("whippr_efficiency", class(out))
  out
}

#' @export
autoplot.whippr_efficiency <- function(object, ...) {
  colours <- whippr_colours()
  steps <- data.frame(x = object$work_rate, y = object$energy_expenditure)
  valid <- steps[object$valid, ]
  width <- diff(range(steps$x))
  height <- diff(range(steps$y))
  delta <- attr(object, "delta_efficiency")
  ## the answer, in green: the line whose slope gives delta efficiency, named in the empty corner above it
  answer <- if (!is.na(delta)) {
    line <- straight_line(valid$x, valid$y)
    at <- function(x) line[["intercept"]] + line[["slope"]] * x
    list(
      ggplot2::annotate(
        "segment", x = min(valid$x), xend = max(valid$x), y = at(min(valid$x)), yend = at(max(valid$x)),
        colour = colours[["accent"]], linewidth = 0.9
      ),
      ## the label ends above the middle of the line, far enough from the left edge for its text
      label_layers(
        mean(range(valid$x)), at(mean(range(valid$x))),
        label_x = max(mean(range(valid$x)) + 0.03 * width, min(steps$x) + 0.25 * width),
        label_y = max(steps$y) - 0.12 * height, value = sprintf("%.1f%%", delta),
        detail = sprintf("delta efficiency\n1 / slope, %d steps", nrow(valid)), colours = colours, hjust = 1,
        bend = 0.2, dot = FALSE
      )
    )
  }
  left_out <- steps[!object$valid, ]

  ggplot2::ggplot(steps, ggplot2::aes(x, y)) +
    answer +
    ggplot2::geom_point(
      shape = 21, size = 2.4, stroke = 0.8, fill = colours[["paper"]],
      colour = ifelse(object$valid, colours[["curve"]], colours[["outlier"]])
    ) +
    ## under each step, where the rising line leaves room
    ggplot2::annotate(
      "text", x = steps$x, y = steps$y, hjust = 0, vjust = 2.2, size = 2.8, colour = colours[["muted"]],
      label = paste0(c("gross efficiency ", rep("", nrow(steps) - 1)), sprintf("%.1f%%", object$gross_efficiency))
    ) +
    ## the steps left out are named once, above and left of the first of them
    (if (nrow(left_out) > 0) {
      ggplot2::annotate(
        "text", x = left_out$x[1], y = left_out$y[1], hjust = 1.12, vjust = -0.4, size = 3, lineheight = 1,
        colour = colours[["outlier"]], label = "RER above 1:\nleft out of the line"
      )
    }) +
    ## room for the texts under the first step and right of the last one
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.12))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.12, 0.05))) +
    ggplot2::labs(
      title = "Cycling efficiency",
      subtitle = "Energy expenditure of each step against its work rate",
      x = axis_label("Work rate", "W"), y = axis_label("Energy expenditure", "W")
    ) +
    theme_whippr()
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
#' @return a `whippr_economy` [tibble][tibble::tibble-package] with one row per completed step: `step`, `speed`
#' (km/h), `vo2`, `rer`, `oxygen_cost` (mL/kg/km), `energy_cost` (kcal/kg/km) and `valid`. [autoplot()] draws the
#' energy cost and the oxygen cost against the speed, with the steps that are not valid in red.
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

  out <- tibble::tibble(
    step = steps$step,
    speed = steps$work_rate,
    vo2 = steps$vo2,
    rer = steps$rer,
    oxygen_cost = vo2_ml / body_mass / per_minute,
    energy_cost = steps$energy_expenditure / body_mass / per_minute,
    valid = steps$valid
  )
  class(out) <- c("whippr_economy", class(out))
  out
}

#' @export
autoplot.whippr_economy <- function(object, ...) {
  colours <- whippr_colours()
  ## one panel per cost: the steps joined by a line, each with its value above it, the steps left out in red
  panel <- function(cost, digits, colour, ...) {
    steps <- data.frame(x = object$speed, y = cost)
    left_out <- steps[!object$valid, ]
    ggplot2::ggplot(steps, ggplot2::aes(x, y)) +
      ggplot2::geom_line(colour = colours[["faint"]], linewidth = 0.6) +
      ggplot2::geom_point(
        shape = 21, size = 2.4, stroke = 0.8, fill = colours[["paper"]],
        colour = ifelse(object$valid, colour, colours[["outlier"]])
      ) +
      ggplot2::annotate(
        "text", x = steps$x, y = steps$y, vjust = -1.1, size = 3, fontface = "bold",
        label = formatC(steps$y, format = "f", digits = digits),
        colour = ifelse(object$valid, colours[["ink"]], colours[["outlier"]])
      ) +
      ## the steps left out are named once, under and right of the first of them, where a rising line leaves room
      (if (nrow(left_out) > 0) {
        ggplot2::annotate(
          "text", x = left_out$x[1], y = left_out$y[1], hjust = -0.05, vjust = 2.2, size = 3,
          colour = colours[["outlier"]], label = "RER above 1"
        )
      }) +
      ggplot2::scale_x_continuous(breaks = object$speed, expand = ggplot2::expansion(mult = 0.06)) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.25, 0.25))) +
      ggplot2::labs(...) +
      theme_whippr() +
      ## the panels are short: a smaller axis title stays below the subtitle
      ggplot2::theme(axis.title.y = ggplot2::element_text(size = 8))
  }
  wrap_on_paper(
    ## the answer, in green: the energy cost of each valid step
    panel(
      object$energy_cost, 3, colours[["accent"]], title = "Running economy",
      subtitle = "Energy cost of each step: the measure to use", x = NULL, y = "Energy cost (kcal/kg/km)"
    ),
    panel(
      object$oxygen_cost, 0, colours[["curve"]],
      subtitle = gas_label("O2 cost: it does not see the change from fat to carbohydrate"),
      x = axis_label("Speed", "km/h"), y = gas_label("O2 cost (mL/kg/km)")
    ),
    ncol = 1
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
