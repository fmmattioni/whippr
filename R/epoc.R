#' Excess post-exercise oxygen consumption
#'
#' Measures the excess post-exercise oxygen consumption (EPOC): the oxygen taken up after exercise above a baseline,
#' the area between VO2 and the baseline from the end of exercise to the end of the data (Gaesser and Brooks, 1984).
#' It also fits one or two exponentials to the fall of VO2, as Özyener et al. (2001) did, and gives the volume of
#' oxygen under each.
#'
#' VO2 is a rate (mL/min or L/min) and the EPOC is a volume: a rate added up over time. The volumes are given in
#' litres (L) whatever the unit of the file, as the studies report the EPOC; the rates stay in the unit of the file.
#'
#' @param .data Data retrieved from `read_data()` (or `simulate_vo2()`) that hold the last 30 s of exercise and the
#'   recovery after it.
#' @param exercise_end The time in the file, in seconds, at which exercise ended.
#' @param baseline_vo2 The VO2 that recovery is compared with, a rate in the unit of `.data` (mL/min in a file in
#'   mL/min, although the EPOC comes out in L): for example resting VO2 measured before exercise, or the VO2 of the
#'   same recovery activity on a day without exercise. See `Details`.
#' @param recovery_end The time in the file, in seconds, at which the recovery ends. Default (`NULL`) is the end of
#'   the data.
#' @param vo2_column The name (quoted) of the VO2 column. Default to `"VO2"`.
#' @param fit_phase_1_length How many seconds after the end of exercise are left out of the fit. Default to `20`,
#'   as in Özyener et al. (2001).
#' @param verbose A boolean indicating whether messages should be printed in the console. Default to `TRUE`.
#'
#' @details # The EPOC
#'
#' The EPOC is the area between the breaths and `baseline_vo2`, from `exercise_end` to `recovery_end`, the breaths
#' joined by straight lines. An area of VO2 over time is a volume of oxygen: 300 mL/min above the baseline for 10 min
#' are 3000 mL, an EPOC of 3 L. Every breath counts, and stretches below the baseline count against it, so that the
#' noise of the breaths partly cancels out. Partly: in 30 recoveries of 20 min after 10 min of moderate cycling,
#' simulated with the noise of breaths ([simulate_vo2()]), an EPOC of about 0.49 L came out with an error of 0.07 L
#' (one standard deviation). An error in `baseline_vo2` counts for every minute of the recovery: 10 mL/min too high
#' takes 0.2 L off 20 min. Bahr and Sejersted (1991) instead stopped where VO2 first fell to the control level; with
#' breath-by-breath noise that happens by chance long before VO2 has recovered.
#'
#' **The baseline.** Studies define it differently (Børsheim and Bahr, 2003). The most careful is a control day:
#' the same hours at rest without exercise, so that the time of day cancels out (Bahr and Sejersted, 1991; LaForgia
#' et al., 2006). A single resting value measured before exercise is the usual shortcut, which may suffice for a
#' short recovery without a meal (LaForgia et al., 2006), but it can be too high when the test is anticipated, which
#' makes the EPOC too small (Børsheim and Bahr, 2003). Measure baseline and recovery in the same position: resting
#' VO2 is lower lying down than seated (Børsheim and Bahr, 2003). Gaesser and Brooks (1984) caution that subtracting a
#' baseline is a convention: the oxygen taken up below it may serve recovery too.
#'
#' **How long to measure.** Until VO2 is back at the baseline. In Özyener et al. (2001) it took a few minutes after
#' moderate cycling and up to about 20 min after heavy and severe cycling. After long and hard exercise a prolonged
#' component lasts hours: after 80 min at 29, 50 and 75% of VO2max, VO2 stayed above a control day for 0.3, 3.3 and
#' 10.5 h, and the EPOC was 1.3, 5.7 and 30.1 L (6 young men; Bahr and Sejersted, 1991). A recording that stops
#' earlier misses part of the EPOC: a message says so when VO2 was still above the baseline in the last minute (its
#' 95% confidence interval above it).
#'
#' **Its size.** It grows with the intensity of exercise along a curve, and with its duration more along a straight
#' line; in cycling, an EPOC that lasts hours needs more than about 50 to 60% of VO2max (Børsheim and Bahr, 2003).
#' Even then it is only 6 to 15% of the net oxygen cost of the exercise (LaForgia et al., 2006).
#'
#' @details # The exponentials
#'
#' The model is the one of Özyener et al. (2001), [vo2_kinetics()] with `protocol_transient = "off"`: VO2 falls from
#' its level at the end of exercise (the mean of the last 30 s) after a time delay, with one exponential, or with two
#' that start together. The first 20 s of recovery are left out of the fit (`fit_phase_1_length`), as Özyener et al.
#' did. The level that VO2 heads to is fitted, so it may stay above `baseline_vo2` when the recording is short.
#'
#' Two exponentials always follow the data at least as closely as one, so they are kept only when the F test of
#' Motulsky and Ransnas (1987), used for VO2 kinetics by Bell et al. (2001), says they are better (p < 0.05), as in
#' [kinetics_checks()]. It is run on the breaths, which are independent of each other (Lamarra et al., 1987). In
#' Özyener et al. (2001) one exponential described the recovery from moderate and heavy cycling, and two from very
#' heavy and severe cycling; the first time constant averaged 29 to 42 s at every intensity, the second 460 and 539
#' s.
#'
#' The volume of each exponential (`volume_fast`, `volume_slow`) is the area under it from the end of exercise: its
#' amplitude times the sum of the time delay and its time constant, since the curve holds at the level of the end of
#' exercise until the time delay. Without a time delay it is the amplitude times the time constant. With a negative
#' time delay, when VO2 began to fall before the end of exercise, it is the part of the curve after the end of
#' exercise: the amplitude times the time constant times `exp(time delay / time constant)`. With the amplitude
#' in mL/min and the times in seconds, it is divided by 60 and by 1000 to give litres. Their sum is the EPOC above the
#' level the fit heads to; the measured `epoc` also counts the gap between that level and the baseline.
#'
#' @return a [tibble][tibble::tibble-package] with one row. Two kinds of columns hold oxygen: the volumes (`epoc`,
#'   `volume_fast`, `volume_slow`) are in litres (L) whatever the unit of the file, and the rates (the columns that end
#'   in `_vo2`, and the amplitudes) are in the unit of `vo2_column`, mL/min or L/min. The attribute `units` of the
#'   result gives the unit of every column, and a message gives the EPOC with its unit. [autoplot()] draws the
#'   recovery.
#' \item{epoc}{The EPOC, a volume of oxygen, in L.}
#' \item{recovery_duration}{The length of the recovery that was measured, in s.}
#' \item{baseline_vo2}{The baseline as it was given, a rate, in the unit of VO2.}
#' \item{end_exercise_vo2}{The VO2 of the last 30 s of exercise, a rate, in the unit of VO2.}
#' \item{model}{`"mono"` for one exponential, `"bi"` for two.}
#' \item{f_p}{The p-value of the F test of two exponentials against one.}
#' \item{recovery_vo2}{The level that the fitted curve heads to, a rate, in the unit of VO2.}
#' \item{time_delay}{The time delay of the fit, in s.}
#' \item{amplitude_fast, tau_fast, volume_fast}{The first exponential: its amplitude (a rate, in the unit of VO2), its
#' time constant (s) and the volume of oxygen under it (L).}
#' \item{amplitude_slow, tau_slow, volume_slow}{The same for the second exponential, when there is one.}
#'
#' @references
#' Bahr, R., & Sejersted, O. M. (1991). Effect of intensity of exercise on excess postexercise O2 consumption.
#' Metabolism, 40(8), 836-841. \doi{10.1016/0026-0495(91)90012-l}
#'
#' Bell, C., Paterson, D. H., Kowalchuk, J. M., Padilla, J., & Cunningham, D. A. (2001). A comparison of modelling
#' techniques used to characterise oxygen uptake kinetics during the on-transient of exercise. Experimental
#' Physiology, 86(5), 667-676. \doi{10.1113/eph8602150}
#'
#' Børsheim, E., & Bahr, R. (2003). Effect of exercise intensity, duration and mode on post-exercise oxygen
#' consumption. Sports Medicine, 33(14), 1037-1060. \doi{10.2165/00007256-200333140-00002}
#'
#' Gaesser, G. A., & Brooks, G. A. (1984). Metabolic bases of excess post-exercise oxygen consumption: a review.
#' Medicine & Science in Sports & Exercise, 16(1), 29-43. \doi{10.1249/00005768-198401000-00008}
#'
#' LaForgia, J., Withers, R. T., & Gore, C. J. (2006). Effects of exercise intensity and duration on the excess
#' post-exercise oxygen consumption. Journal of Sports Sciences, 24(12), 1247-1264.
#' \doi{10.1080/02640410600552064}
#'
#' Lamarra, N., Whipp, B. J., Ward, S. A., & Wasserman, K. (1987). Effect of interbreath fluctuations on
#' characterizing exercise gas exchange kinetics. Journal of Applied Physiology, 62(5), 2003-2012.
#' \doi{10.1152/jappl.1987.62.5.2003}
#'
#' Motulsky, H. J., & Ransnas, L. A. (1987). Fitting curves to data using nonlinear regression: a practical and
#' nonmathematical review. The FASEB Journal, 1(5), 365-374. \doi{10.1096/fasebj.1.5.3315805}
#'
#' Özyener, F., Rossiter, H. B., Ward, S. A., & Whipp, B. J. (2001). Influence of exercise intensity on the on- and
#' off-transient kinetics of pulmonary oxygen uptake in humans. Journal of Physiology, 533(3), 891-902.
#' \doi{10.1111/j.1469-7793.2001.t01-1-00891.x}
#'
#' @export
#'
#' @examples
#' ## 10 min at 200 W (heavy), then 20 min of recovery at 20 W
#' heavy <- simulate_vo2(duration = c(360, 600, 1200), work_rate = c(20, 200, 20), seed = 1)
#' ## the baseline is the VO2 of cycling at 20 W in the simulation
#' recovery <- epoc(heavy, exercise_end = 960, baseline_vo2 = 5.89 * 70 + 140 + 10 * 20)
#' autoplot(recovery)
epoc <- function(
  .data,
  exercise_end,
  baseline_vo2,
  recovery_end = NULL,
  vo2_column = "VO2",
  fit_phase_1_length = 20,
  verbose = TRUE
) {
  check_read_data(.data)
  check_vo2_column(.data, vo2_column)
  if (!is.numeric(baseline_vo2) || length(baseline_vo2) != 1 || is.na(baseline_vo2) || baseline_vo2 <= 0) {
    stop("`baseline_vo2` must be one positive number, in the unit of VO2.", call. = FALSE)
  }
  check_vo2_unit(baseline_vo2, .data, vo2_column, "baseline_vo2")
  time <- .data[[attr(.data, "time_column")]]
  vo2 <- without_outliers(.data, vo2_column)
  if (is.null(recovery_end)) recovery_end <- max(time, na.rm = TRUE)
  if (recovery_end <= exercise_end + fit_phase_1_length) {
    stop("`recovery_end` must come after `exercise_end` and the `fit_phase_1_length` left out.", call. = FALSE)
  }
  ## the level of the end of exercise, as for `end_exercise_vo2` in vo2_kinetics()
  last_exercise <- !is.na(time) & time >= exercise_end - 30 & time <= exercise_end
  if (sum(last_exercise) < 3) {
    stop("The data must hold the last 30 s of exercise, before `exercise_end`.", call. = FALSE)
  }
  end_exercise_vo2 <- mean(vo2[last_exercise], na.rm = TRUE)
  recovery <- !is.na(time) & !is.na(vo2) & time > exercise_end & time <= recovery_end
  since <- time[recovery] - exercise_end
  in_fit <- since >= fit_phase_1_length

  fits <- lapply(c(mono = "mono", bi = "bi"), function(model) {
    tryCatch(
      fit_exponential(since[in_fit], vo2[recovery][in_fit], end_exercise_vo2, model, "off"),
      error = function(e) NULL
    )
  })
  if (is.null(fits$mono)) stop("One exponential could not be fitted to the recovery.", call. = FALSE)
  f_p <- NA_real_
  ## the F test of kinetics_fit_quality()
  if (!is.null(fits$bi)) f_p <- f_test(fits$mono, fits$bi)[["p"]]
  model <- if (isTRUE(f_p < 0.05)) "bi" else "mono"
  estimate <- stats::coef(fits[[model]])
  delay <- estimate[["TD"]]
  ## the fall of each exponential, the faster first; with one, the second is NA
  amplitude <- -estimate[names(estimate) %in% c("Amp", "Amp_sc")]
  tau <- estimate[names(estimate) %in% c("tau", "tau_sc")]
  amplitude <- unname(amplitude[order(tau)])
  tau <- unname(sort(tau))

  ## VO2 is a rate in the unit of the file; its areas over time are volumes, given in litres
  per_litre <- if (in_litres(.data, vo2_column)) 1 else 1000
  rate <- if (per_litre == 1) "L/min" else "mL/min"
  ## the volume under each exponential from the end of exercise; it holds at its start until a positive time delay
  volume <- amplitude * (max(delay, 0) + tau * exp(min(delay, 0) / tau)) / 60 / per_litre
  out <- tibble::tibble(
    epoc = area_under(time, vo2 - baseline_vo2, exercise_end, recovery_end) / per_litre,
    recovery_duration = recovery_end - exercise_end,
    baseline_vo2 = baseline_vo2,
    end_exercise_vo2 = end_exercise_vo2,
    model = model,
    f_p = f_p,
    recovery_vo2 = end_exercise_vo2 - sum(amplitude),
    time_delay = delay,
    amplitude_fast = amplitude[1],
    tau_fast = tau[1],
    volume_fast = volume[1],
    amplitude_slow = amplitude[2],
    tau_slow = tau[2],
    volume_slow = volume[2]
  )
  attr(out, "units") <- c(
    epoc = "L", recovery_duration = "s", baseline_vo2 = rate, end_exercise_vo2 = rate, recovery_vo2 = rate,
    time_delay = "s", amplitude_fast = rate, tau_fast = "s", volume_fast = "L", amplitude_slow = rate, tau_slow = "s",
    volume_slow = "L"
  )

  ## shortcut: the last minute, against the 95% confidence interval of its mean; a rule of our own
  last <- vo2[recovery][since > max(since) - 60]
  still_above <- length(last) >= 3 &&
    mean(last) - stats::qt(0.975, length(last) - 1) * stats::sd(last) / sqrt(length(last)) > baseline_vo2
  if (verbose) {
    message(sprintf(
      "EPOC: %.2f L of O2 in %.1f min of recovery, above a baseline of %s (VO2 at the end of exercise: %s).",
      out$epoc, out$recovery_duration / 60, vo2_with_unit(baseline_vo2, rate), vo2_with_unit(end_exercise_vo2, rate)
    ))
    if (still_above) {
      message(
        "VO2 was still above the baseline in the last minute of the data: the EPOC is larger than measured ",
        "(LaForgia et al., 2006)."
      )
    }
  }

  ## what autoplot() draws: the breaths from the last 30 s of exercise, and the fit
  shown <- !is.na(time) & time >= exercise_end - 30 & time <= recovery_end
  attr(out, "behind") <- list(
    data = data.frame(x = time[shown] - exercise_end, y = vo2[shown]), fit = fits[[model]],
    fit_phase_1_length = fit_phase_1_length, vo2_column = vo2_column
  )
  class(out) <- c("whippr_epoc", class(out))
  out
}

#' @rdname epoc
#' @param object The result of `epoc()`.
#' @param ... Not used.
#' @export
autoplot.whippr_epoc <- function(object, ...) {
  behind <- attr(object, "behind")
  plot_epoc(
    behind$data, behind$fit, object, behind$fit_phase_1_length, behind$vo2_column,
    attr(object, "units")[["baseline_vo2"]]
  )
}

## The breaths of the recovery, the fitted curve, and the area above the baseline
plot_epoc <- function(data, fit, result, fit_start, vo2_column, unit) {
  colours <- whippr_colours()
  delay <- result$time_delay
  curve <- data.frame(x = seq(0, result$recovery_duration, length.out = 400))
  ## the curve holds at the level of the end of exercise until the time delay
  curve$y <- ifelse(
    curve$x < delay, result$end_exercise_vo2, as.vector(stats::predict(fit, newdata = data.frame(t = curve$x)))
  )
  curve$lwr <- pmin(curve$y, result$baseline_vo2)
  curve$upr <- curve$y
  curve$part <- ifelse(curve$x < fit_start, "left out", "fitted")
  width <- max(data$x) - min(data$x)
  height <- result$end_exercise_vo2 - result$baseline_vo2

  ## inside the shaded area, at the mean response time of the first exponential
  at <- delay + result$tau_fast
  dot <- c(at, (result$baseline_vo2 + curve$y[which.min(abs(curve$x - at))]) / 2)
  litres <- function(x) sprintf("%.2f L", x)
  detail <- if (result$model == "bi") {
    sprintf(
      "two exponentials, above their own level:\nfast %s (\u03c4 %.0f s), slow %s (\u03c4 %.0f s)",
      litres(result$volume_fast), result$tau_fast, litres(result$volume_slow), result$tau_slow
    )
  } else {
    sprintf("one exponential, \u03c4 %.0f s", result$tau_fast)
  }

  ggplot2::ggplot(data, ggplot2::aes(x, y)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(x, ymin = lwr, ymax = upr), data = curve, inherit.aes = FALSE, fill = colours[["accent"]],
      alpha = 0.15
    ) +
    ggplot2::geom_vline(xintercept = 0, colour = colours[["faint"]], linewidth = 0.4) +
    ggplot2::geom_hline(
      yintercept = result$baseline_vo2, colour = colours[["second"]], linewidth = 0.6, linetype = "22"
    ) +
    ggplot2::annotate(
      "text", x = min(data$x), y = result$baseline_vo2, label = "baseline", hjust = 0, vjust = 1.6, size = 3,
      colour = colours[["second"]]
    ) +
    ggplot2::geom_point(shape = 21, size = 1.4, stroke = 0.4, colour = colours[["muted"]], fill = colours[["paper"]]) +
    ggplot2::geom_line(
      data = curve[curve$part == "left out", ], colour = colours[["curve"]], linewidth = 0.5, linetype = "22"
    ) +
    ggplot2::geom_line(data = curve[curve$part == "fitted", ], colour = colours[["curve"]], linewidth = 0.9) +
    label_layers(
      dot[1], dot[2], label_x = at + 0.12 * width, label_y = result$baseline_vo2 + 0.6 * height,
      value = sprintf("EPOC %s", litres(result$epoc)),
      detail = paste0(sprintf("litres of oxygen, over %.0f min\n", result$recovery_duration / 60), detail),
      ## the arrow bows away from the text of the label
      colours = colours, bend = -0.2, dot = FALSE
    ) +
    ggplot2::labs(
      title = "Excess post-exercise oxygen consumption",
      subtitle = sprintf(
        "The EPOC, in litres (L), is the area between the breaths (%s) and the baseline of %s;\n%s",
        unit, vo2_with_unit(result$baseline_vo2, unit), "shaded, the fitted curve"
      ),
      x = axis_label("Time from the end of exercise", "s"), y = gas_label(axis_label(vo2_column, unit))
    ) +
    theme_whippr()
}
