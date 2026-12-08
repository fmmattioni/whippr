#' Resting metabolic rate
#'
#' From a measurement at rest, finds the steadiest minutes and calculates the resting metabolic rate (RMR) from their
#' VO2 and VCO2, with the equation of Weir (1949). With the body mass, height, age and sex of the participant, it also
#' gives the RMR predicted by the equation of Mifflin et al. (1990).
#'
#' @param .data The data of a measurement at rest, breath by breath or from a mixing chamber, retrieved from
#' `read_data()`.
#' @param vo2_column,vco2_column The names (quoted) of the columns containing the oxygen uptake and the carbon
#' dioxide output, both in L/min or both in mL/min. Default to `"VO2"` and `"VCO2"`.
#' @param body_mass,height,age,sex The body mass (kg), height (cm), age (years) and sex (`"female"` or `"male"`) of
#' the participant, for the predicted RMR. Default to `NULL`: no prediction.
#' @param urinary_nitrogen The urinary nitrogen excretion, in g/day, to take the oxidation of protein into account:
#' one number from 1 to 50. Default to `NULL`. See `Details`.
#' @param discard How many minutes at the start are left out. Default to `5`.
#' @param window The length of the steady state, in minutes. Default to `5`.
#' @param cv The highest coefficient of variation of VO2 and of VCO2 in a steady state, in %. Default to `10`.
#' @param verbose A boolean indicating whether messages should be printed in the console. Default to `TRUE`.
#'
#' @details
#' **The steady state.** VO2 and VCO2 are averaged over each minute, counted from time zero of the file. The first
#' `discard` minutes are left out, and every run of `window` minutes after them is tested: it is a steady state when
#' the coefficient of variation of its minute values (the standard deviation over the mean) is `cv` or less, for VO2
#' and for VCO2. The defaults are those of Compher et al. (2006): leave out the first 5 minutes, then find 5 minutes
#' with a coefficient of variation of 10% or less in VO2 and VCO2. Fullmer et al. (2015) accept 4 minutes, and define
#' a steady state by the variation of the gases "from one minute to the next". When several runs qualify, the
#' steadiest is kept, the one whose larger coefficient of variation is the lowest: no source says which to keep, so
#' this is whippr's choice. When none qualifies, the steadiest run is kept anyway, `steady` is `FALSE`, and a message
#' says so: without a steady state, Compher et al. (2006) advise two or three measurements.
#'
#' **Energy.** With VO2 and VCO2 in L/min, the RMR in kcal/day is `1440 * (3.9 * VO2 + 1.1 * VCO2)` (Weir, 1949,
#' equation 12). This equation takes protein to give about 1/8 of the energy, which Weir found usual, and its error is
#' below 1 in 500 when protein gives 10 to 14% of the energy. With the urinary nitrogen `n` (g/day) the protein is
#' measured instead: `1440 * (3.941 * VO2 + 1.106 * VCO2) - 2.17 * n` (Weir, 1949, equation 10). The first part of it
#' alone takes protein to give no energy, and gives about 1% more than equation 12 (1% for each 12.3% of the energy
#' from protein; Weir, 1949), which is why equation 12 is used without the urinary nitrogen.
#'
#' **The respiratory quotient (RQ)**, VCO2 over VO2, checks the measurement. Below 0.67 or above 1.3 it is outside
#' the physiological range: suspect an error and repeat the measurement. From 0.91 to 1.3 in an adult who fasted,
#' suspect a problem and consider repeating it (Fullmer et al., 2015). A message says so.
#'
#' **The predicted RMR**, in kcal/day, is `9.99 * body_mass + 6.25 * height - 4.92 * age + 5` for men, and the same
#' `- 161` for women (Mifflin et al., 1990), from 498 healthy adults aged 19 to 78 years, of normal weight or obese. In
#' the strongest validation study reviewed by Frankenfield et al. (2005), it predicted the measured RMR within 10% in
#' 82% of nonobese adults and in 70% of obese adults (body mass index above 30), with errors of up to 18% and 20%.
#' Its accuracy in adults over 60 is not known (Frankenfield et al., 2005).
#'
#' **Before the measurement**: a fast of at least 7 hours, no caffeine for 4 hours, no moderate or vigorous exercise
#' for 12 to 48 hours, and 30 minutes of quiet rest (20 may be enough), lying in a quiet room at 22 to 25 °C (Fullmer
#' et al., 2015).
#'
#' @return a [tibble][tibble::tibble-package] with the `rmr` (kcal/day), and the `vo2`, `vco2` (in the unit of the
#' file) and `rq` of the window that was kept; the `window_start` and `window_end` of that window (s); its `cv_vo2`
#' and `cv_vco2` (%); `steady`, whether both are `cv` or less; the `predicted` RMR (kcal/day) and the RMR as a
#' `percent_predicted`. [autoplot()] draws the measurement, with the minutes left out and the minutes kept.
#'
#' @references
#' Compher, C., Frankenfield, D., Keim, N., & Roth-Yousey, L. (2006). Best practice methods to apply to measurement of
#' resting metabolic rate in adults: a systematic review. Journal of the American Dietetic Association, 106(6),
#' 881-903. \doi{10.1016/j.jada.2006.02.009}
#'
#' Frankenfield, D., Roth-Yousey, L., & Compher, C. (2005). Comparison of predictive equations for resting metabolic
#' rate in healthy nonobese and obese adults: a systematic review. Journal of the American Dietetic Association,
#' 105(5), 775-789. \doi{10.1016/j.jada.2005.02.005}
#'
#' Fullmer, S., Benson-Davies, S., Earthman, C. P., Frankenfield, D. C., Gradwell, E., Lee, P. S. P., Piemonte, T., &
#' Trabulsi, J. (2015). Evidence analysis library review of best practices for performing indirect calorimetry in
#' healthy and non-critically ill individuals. Journal of the Academy of Nutrition and Dietetics, 115(9), 1417-1446.
#' \doi{10.1016/j.jand.2015.04.003}
#'
#' Mifflin, M. D., St Jeor, S. T., Hill, L. A., Scott, B. J., Daugherty, S. A., & Koh, Y. O. (1990). A new predictive
#' equation for resting energy expenditure in healthy individuals. American Journal of Clinical Nutrition, 51(2),
#' 241-247. \doi{10.1093/ajcn/51.2.241}
#'
#' Weir, J. B. de V. (1949). New methods for calculating metabolic rate with special reference to protein metabolism.
#' Journal of Physiology, 109(1-2), 1-9. \doi{10.1113/jphysiol.1949.sp004363}
#'
#' @export
#'
#' @examples
#' ## a file of 20 minutes at rest, breath by breath: a VO2 of about 250 mL/min and an RQ of 0.82
#' set.seed(1)
#' time <- seq(4, 1200, by = 4)
#' vo2 <- 250 + 60 * exp(-time / 120) + rnorm(length(time), 0, 25)
#' path <- tempfile(fileext = ".csv")
#' resting <- data.frame(t = time, VO2 = vo2, VCO2 = 0.82 * vo2 + rnorm(length(time), 0, 15))
#' write.csv(resting, path, row.names = FALSE)
#'
#' rest <- read_data(path)
#' rmr <- resting_metabolic_rate(rest, body_mass = 70, height = 175, age = 30, sex = "male")
#' autoplot(rmr)
resting_metabolic_rate <- function(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  body_mass = NULL,
  height = NULL,
  age = NULL,
  sex = NULL,
  urinary_nitrogen = NULL,
  discard = 5,
  window = 5,
  cv = 10,
  verbose = TRUE
) {
  check_read_data(.data)
  check_vo2_column(.data, vo2_column)
  check_vo2_column(.data, vco2_column)
  if (discard < 0 || discard != round(discard) || window < 2 || window != round(window)) {
    stop("`discard` and `window` must be whole minutes, and `window` at least 2.", call. = FALSE)
  }
  if (!is.null(sex)) sex <- match.arg(sex, c("female", "male"))
  check_urinary_nitrogen(urinary_nitrogen)

  ## the mean of each complete minute, counted from the minute the measurement starts in (a clock may start at any
  ## hour)
  time <- .data[[attr(.data, "time_column")]]
  start <- floor(min(time, na.rm = TRUE) / 60) * 60
  breaths <- data.frame(time = time - start, vo2 = .data[[vo2_column]], vco2 = .data[[vco2_column]])
  breaths <- breaths[kept_rows(.data), ]
  all_minutes <- step_values(breaths, step_length = 60)
  ## a minute without values breaks the runs of minutes, as a gap does
  all_minutes <- all_minutes[stats::complete.cases(all_minutes), ]
  minutes <- all_minutes[all_minutes$step > discard, ]
  ## every run of `window` minutes in a row
  starts <- seq_len(max(nrow(minutes) - window + 1, 0))
  starts <- starts[minutes$step[starts + window - 1] - minutes$step[starts] == window - 1]
  if (length(starts) == 0) {
    stop("There are no ", window, " complete minutes in a row after the first ", discard, " minutes.", call. = FALSE)
  }
  cv_of <- function(values) {
    vapply(starts, function(i) {
      run <- values[i:(i + window - 1)]
      100 * stats::sd(run) / mean(run)
    }, numeric(1))
  }
  ## not named like the columns of the result: inside `tibble()` a name refers to the column that was just made
  cvs <- cbind(cv_of(minutes$vo2), cv_of(minutes$vco2))
  ## shortcut: when several runs qualify, the steadiest one (lowest larger CV); no source says which to keep
  best <- which.min(pmax(cvs[, 1], cvs[, 2]))
  kept <- starts[best] + seq_len(window) - 1
  vo2 <- mean(minutes$vo2[kept])
  vco2 <- mean(minutes$vco2[kept])

  ## Weir (1949): equation 10 with the urinary nitrogen, equation 12 (protein 1/8 of the energy) without
  litres <- c(vo2, vco2) / if (in_litres(.data, vo2_column)) 1 else 1000
  rmr <- if (is.null(urinary_nitrogen)) {
    1440 * sum(weir_kcal * litres)
  } else {
    1440 * (3.941 * litres[1] + 1.106 * litres[2]) - 2.17 * urinary_nitrogen
  }
  ## Mifflin et al. (1990)
  predicted <- if (is.null(body_mass) || is.null(height) || is.null(age) || is.null(sex)) {
    NA_real_
  } else {
    9.99 * body_mass + 6.25 * height - 4.92 * age + if (sex == "male") 5 else -161
  }

  out <- tibble::tibble(
    rmr = rmr,
    vo2 = vo2,
    vco2 = vco2,
    rq = vco2 / vo2,
    window_start = start + (minutes$step[kept[1]] - 1) * 60,
    window_end = start + minutes$step[kept[window]] * 60,
    cv_vo2 = cvs[best, 1],
    cv_vco2 = cvs[best, 2],
    steady = max(cvs[best, ]) <= cv,
    predicted = predicted,
    percent_predicted = 100 * rmr / predicted
  )

  if (verbose) {
    message(sprintf(
      "Resting metabolic rate: %.0f kcal/day (RQ %.2f), from minute %g to %g.", out$rmr, out$rq,
      out$window_start / 60, out$window_end / 60
    ))
    if (!out$steady) {
      message(sprintf(
        paste0(
          "No %g minutes after the first %g had a coefficient of variation of %g%% or less in both VO2 and VCO2: the ",
          "steadiest were kept (%.1f%% and %.1f%%). Without a steady state, two or three measurements are advised ",
          "(Compher et al., 2006)."
        ),
        window, discard, cv, out$cv_vo2, out$cv_vco2
      ))
    }
    if (out$rq < 0.67 || out$rq > 1.3) {
      message(sprintf(
        "The RQ of %.2f is outside 0.67 to 1.3: suspect an error and repeat the measurement (Fullmer et al., 2015).",
        out$rq
      ))
    } else if (out$rq >= 0.91) {
      message(sprintf(
        "An RQ of %.2f (0.91 to 1.3) in an adult who fasted suggests a problem: consider repeating the measurement %s",
        out$rq, "(Fullmer et al., 2015)."
      ))
    }
  }

  ## what autoplot() draws
  attr(out, "behind") <- list(
    breaths = breaths, minutes = all_minutes, discard = discard, window = window, unit = unit_of(.data, vo2_column)
  )
  class(out) <- c("whippr_rmr", class(out))
  out
}

#' @rdname resting_metabolic_rate
#' @param object The result of `resting_metabolic_rate()`.
#' @param ... Not used.
#' @export
autoplot.whippr_rmr <- function(object, ...) {
  behind <- attr(object, "behind")
  plot_rmr(behind$breaths, behind$minutes, object, behind$discard, behind$window, behind$unit)
}

## The breaths and the minute values over time, with the minutes left out, the window kept and the RMR
plot_rmr <- function(breaths, minutes, result, discard, window, unit) {
  colours <- whippr_colours()
  breaths$time <- breaths$time / 60
  minutes$time <- minutes$step - 0.5
  values <- c(breaths$vo2, breaths$vco2)
  low <- min(values, na.rm = TRUE)
  high <- max(values, na.rm = TRUE)
  height <- high - low
  width <- max(breaths$time)
  start <- result$window_start / 60
  end <- result$window_end / 60
  ## the label goes over the side of the plot that has more room
  right <- (start + end) / 2 < width / 2
  label_x <- (start + end) / 2 + (if (right) 0.06 else -0.06) * width
  label_y <- high + 0.25 * height
  percent <- result$percent_predicted
  percent <- if (is.na(percent)) "" else sprintf(" \u00b7 %.0f%% of predicted", percent)
  series <- function(column, colour) {
    list(
      ggplot2::geom_point(
        data = data.frame(time = breaths$time, y = breaths[[column]]), ggplot2::aes(time, y), shape = 21, size = 1.2,
        stroke = 0.3, colour = colour, fill = colours[["paper"]], na.rm = TRUE
      ),
      ggplot2::geom_line(
        data = data.frame(time = minutes$time, y = minutes[[column]]), ggplot2::aes(time, y), colour = colour,
        linewidth = 0.9
      ),
      ggplot2::annotate(
        "text", x = max(minutes$time) + 0.02 * width, y = utils::tail(minutes[[column]], 1),
        label = gas_code(toupper(column), bold = TRUE), parse = TRUE, hjust = 0, size = 3, colour = colour
      )
    )
  }
  ## the shaded minutes, named under the breaths
  span <- function(from, to, fill, alpha, label) {
    list(
      ggplot2::annotate("rect", xmin = from, xmax = to, ymin = -Inf, ymax = Inf, fill = fill, alpha = alpha),
      ggplot2::annotate(
        "text", x = (from + to) / 2, y = low - 0.08 * height, label = label, size = 3, colour = colours[["muted"]]
      )
    )
  }

  ggplot2::ggplot() +
    (if (discard > 0) span(0, discard, colours[["faint"]], 0.3, "left out")) +
    span(start, end, colours[["accent"]], 0.12, sprintf("steadiest %g min", window)) +
    series("vo2", colours[["curve"]]) +
    series("vco2", colours[["second"]]) +
    label_layers(
      (start + end) / 2, result$vo2, label_x = label_x, label_y = label_y,
      value = paste(formatC(result$rmr, format = "f", digits = 0, big.mark = ","), "kcal/day"),
      detail = sprintf("RQ %.2f%s\n%s", result$rq, percent, if (result$steady) "steady state" else "no steady state"),
      ## the arrow leaves the corner of the label and bows away from its text, so it never crosses it
      colours = colours, hjust = as.numeric(!right), bend = if (right) -0.25 else 0.25
    ) +
    ggplot2::expand_limits(x = 1.06 * width, y = c(low - 0.12 * height, label_y + 0.12 * height)) +
    ggplot2::labs(
      title = "Resting metabolic rate",
      subtitle = gas_label(sprintf(
        "Weir (1949), from the steadiest minutes: CV %.1f%% (VO2) and %.1f%% (VCO2)", result$cv_vo2, result$cv_vco2
      )),
      x = axis_label("Time", "min"), y = gas_label(axis_label("VO2 and VCO2", unit))
    ) +
    theme_whippr()
}
