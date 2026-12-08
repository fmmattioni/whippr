#' VO2 from heart rate
#'
#' Estimates VO2 from heart rate with a calibration of the same athlete: the heart rate and VO2 of a few steady stages
#' give a straight line, and the line turns new heart rates, such as those of a training session, into VO2. It is the
#' individual calibration of the FLEX heart rate method (Spurr et al., 1988; Ceesay et al., 1989), used for exercise.
#' Read `How wrong it can be` before you use the result for one athlete.
#'
#' @param calibration The stages that calibrate the line: a data frame with one row per steady stage, or a step test
#'   retrieved from `incremental_normalize()` or `detect_outliers()`, from which the end of each completed step is
#'   taken.
#' @param heart_rate The heart rates to turn into VO2, in beats/min: a vector, or a data frame with the column
#'   `heart_rate_column`, such as a training session.
#' @param heart_rate_column,vo2_column The names (quoted) of the columns of heart rate and VO2. Default to `"HR"` and
#'   `"VO2"`. `heart_rate_column` is also looked for in `heart_rate` when it is a data frame.
#' @param average_last For a step test, how many seconds at the end of each step are averaged. Default to `60`: the
#'   last minute of each 3-minute stage, as in Spurr et al. (1988).
#' @param verbose A boolean indicating whether messages should be printed in the console. Default to `TRUE`.
#'
#' @details # The calibration
#'
#' VO2 is fitted on heart rate by least squares: a straight line through the stages (Spurr et al., 1988; Ceesay et
#' al., 1989). Each stage must be a steady state. Spurr et al. (1988) raised the load every 3 minutes and took the last
#' minute of each stage; Ceesay et al. (1989) waited 3 minutes and measured for 3 more. Short steps, and steps above
#' the thresholds, where neither VO2 nor heart rate settles, do not make a good calibration. Breaths from a file are
#' only taken from a step test, never from a ramp test. Make the calibration in the kind of exercise you want to
#' estimate: Spurr et al. (1988) thought that heart rate followed the cycling bouts well partly because the
#' calibration was cycling too.
#'
#' At least three stages with different heart rates are needed, whippr's choice: a line through two points always
#' fits. The line is only known between the lowest and the highest heart rate of the stages. Outside that range the
#' VO2 is extrapolated: the heart rates are marked in the `extrapolated` column and a warning says how many there are.
#'
#' @details # No FLEX point
#'
#' The FLEX heart rate method was made for the energy expenditure of a whole day. Below FLEX, the mean of the highest
#' heart rate at rest and the lowest in exercise, heart rate says little about VO2, so the resting energy expenditure
#' is used instead of the line (Spurr et al., 1988; Ceesay et al., 1989; Livingstone et al., 1990). It needs a
#' calibration at rest, lying, sitting and standing, and in exercise most of its error came from bouts that did not
#' raise heart rate above FLEX: the energy of 2 hours of exercise was underestimated by 11.6% on average (Ceesay et al.,
#' 1989). whippr estimates VO2 during exercise from a calibration made during exercise, so it has no FLEX point: it
#' uses the line within its range and says when heart rates fall outside it.
#'
#' @details # How wrong it can be
#'
#' The estimate holds on average for a group much better than for one athlete.
#'
#' * **For one athlete, even with a calibration.** The energy of 2 hours of cycling, rowing, stepping and jogging was
#'   off by -40% to +19% for single participants (18 adults; Ceesay et al., 1989). Heart rate missed 7 of 65 cycling
#'   bouts of 25 to 75 W, and in the 30 minutes after exercise, when heart rate returns to rest more slowly than VO2, it
#'   gave 30% more energy than was measured (12.5 against 9.6 kJ/min; Spurr et al., 1988).
#' * **From day to day.** In 12 adults calibrated on two mornings, the energy of the same day of heart rates varied
#'   with a mean coefficient of variation of 4.9% (0.9 to 12.7%), and for some of them the slope of the line differed
#'   between sessions (McCrory et al., 1997).
#' * **During a long bout.** Heart rate drifts up during constant exercise, more than VO2 does. In 20-minute bouts
#'   below the gas exchange threshold, heart rate kept rising by 25% of its response, while VO2 had no slow component
#'   (17 young men; Zuccarelli et al., 2018). In 9-minute bouts, heart rate rose by about 0.2 to 0.6 beats/min every
#'   minute in the moderate domain and by 1.0 to 1.4 in the heavy domain (mean values of women and of men, 66 adults;
#'   Teso et al., 2025). A calibration from short stages gives more and more VO2 as a long session goes on.
#' * **Without a calibration it is worse.** With a group equation from heart rate, age, sex and body mass, the 95%
#'   limits of agreement for one participant were -12.7 to +25.2 kJ/min (17 regularly exercising adults, in a 20-minute
#'   session of their choice; Keytel et al., 2005), about -0.6 to +1.2 L/min of oxygen at 20.5 kJ per litre (Ceesay et
#'   al., 1989). The rule that a percentage of heart rate reserve equals the same percentage of VO2 reserve (Swain,
#'   2000) held poorly for single participants: at a predicted 50% of VO2 reserve the two were correlated with r = 0.31
#'   (28 students; Solheim et al., 2014).
#'
#' @return a [tibble][tibble::tibble-package] with the `heart_rate`, the `vo2_estimated` (in the unit of
#'   `vo2_column`) and `extrapolated`, a heart rate outside the calibrated range. When `heart_rate` is a data frame,
#'   the last two columns are added to it. The attribute `units` gives the unit of `vo2_estimated`. The line is in the
#'   `calibration` attribute (`intercept`, `slope`, `r`, `heart_rate_min`, `heart_rate_max` and `n_stages`) and its
#'   points are in the `stages` attribute. [autoplot()] draws them.
#'
#' @references
#' Ceesay, S. M., Prentice, A. M., Day, K. C., Murgatroyd, P. R., Goldberg, G. R., Scott, W., & Spurr, G. B. (1989).
#' The use of heart rate monitoring in the estimation of energy expenditure: a validation study using indirect
#' whole-body calorimetry. British Journal of Nutrition, 61(2), 175-186. \doi{10.1079/bjn19890107}
#'
#' Keytel, L. R., Goedecke, J. H., Noakes, T. D., Hiiloskorpi, H., Laukkanen, R., van der Merwe, L., & Lambert, E. V.
#' (2005). Prediction of energy expenditure from heart rate monitoring during submaximal exercise. Journal of Sports
#' Sciences, 23(3), 289-297. \doi{10.1080/02640410470001730089}
#'
#' Livingstone, M. B. E., Prentice, A. M., Coward, W. A., Ceesay, S. M., Strain, J. J., McKenna, P. G., Nevin, G. B.,
#' Barker, M. E., & Hickey, R. J. (1990). Simultaneous measurement of free-living energy expenditure by the doubly
#' labeled water method and heart-rate monitoring. American Journal of Clinical Nutrition, 52(1), 59-65.
#' \doi{10.1093/ajcn/52.1.59}
#'
#' McCrory, M. A., Molé, P. A., Nommsen-Rivers, L. A., & Dewey, K. G. (1997). Between-day and within-day variability
#' in the relation between heart rate and oxygen consumption: effect on the estimation of energy expenditure by
#' heart-rate monitoring. American Journal of Clinical Nutrition, 66(1), 18-25. \doi{10.1093/ajcn/66.1.18}
#'
#' Solheim, T. J., Keller, B. G., & Fountaine, C. J. (2014). VO2 reserve vs. heart rate reserve during moderate
#' intensity treadmill exercise. International Journal of Exercise Science, 7(4), 311-317. \doi{10.70252/lmxo6754}
#'
#' Spurr, G. B., Prentice, A. M., Murgatroyd, P. R., Goldberg, G. R., Reina, J. C., & Christman, N. T. (1988). Energy
#' expenditure from minute-by-minute heart-rate recording: comparison with indirect calorimetry. American Journal of
#' Clinical Nutrition, 48(3), 552-559. \doi{10.1093/ajcn/48.3.552}
#'
#' Swain, D. P. (2000). Energy cost calculations for exercise prescription: an update. Sports Medicine, 30(1), 17-22.
#' \doi{10.2165/00007256-200030010-00002}
#'
#' Teso, M., Colosio, A. L., Loi, M., Boone, J., & Pogliaghi, S. (2025). Predicting heart rate slow component
#' dynamics: a model across exercise intensities, age, and sex. Sports, 13(2), 45. \doi{10.3390/sports13020045}
#'
#' Zuccarelli, L., Porcelli, S., Rasica, L., Marzorati, M., & Grassi, B. (2018). Comparison between slow components of
#' HR and VO2 kinetics: functional significance. Medicine & Science in Sports & Exercise, 50(8), 1649-1657.
#' \doi{10.1249/MSS.0000000000001612}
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
#' ## the VO2 (L/min) of heart rates of 110, 130 and 150 beats/min
#' vo2_from_heart_rate(
#'   step_test, c(110, 130, 150), heart_rate_column = "HF", vo2_column = "V'O2 (STPD)"
#' )
#'
#' ## or from stages measured one by one, for a session recorded every minute
#' stages <- data.frame(HR = c(95, 112, 128, 141), VO2 = c(1.05, 1.55, 1.95, 2.38))
#' session <- data.frame(t = 0:4 * 60, HR = c(98, 118, 131, 135, 138))
#' estimated <- vo2_from_heart_rate(stages, session)
#' autoplot(estimated)
vo2_from_heart_rate <- function(
  calibration,
  heart_rate,
  heart_rate_column = "HR",
  vo2_column = "VO2",
  average_last = 60,
  verbose = TRUE
) {
  unknown <- setdiff(c(heart_rate_column, vo2_column), names(calibration))
  if (length(unknown) > 0) {
    stop(
      "It looks like the column ", paste(unknown, collapse = ", "), " does not exist in `calibration`.", call. = FALSE
    )
  }
  heart_rate_recorded <- heart_rate_values(calibration, heart_rate_column)
  if (!is.null(heart_rate_recorded)) calibration[[heart_rate_column]] <- heart_rate_recorded
  stages <- data.frame(heart_rate = calibration[[heart_rate_column]], vo2 = calibration[[vo2_column]])
  ## breaths, from a file, are averaged by step; only a step test has steady stages to average
  if (!is.null(attr(calibration, "read_data")) || !is.null(attr(calibration, "normalized"))) {
    if (!identical(attr(calibration, "incremental_type"), "step")) {
      stop(
        "The calibration needs steady stages: a step test (`incremental_normalize(incremental_type = \"step\")`) ",
        "or a data frame with one row per stage.", call. = FALSE
      )
    }
    ## the end of each completed step, from the breaths of the test that were kept
    stages <- step_values(
      step_breaths(calibration, c(heart_rate = heart_rate_column, vo2 = vo2_column)), attr(calibration, "step_length"),
      average_last
    )
  }
  stages <- stages[stats::complete.cases(stages[c("heart_rate", "vo2")]), c("heart_rate", "vo2")]
  ## shortcut: at least three heart rates, our own minimum; a line through two points always fits
  if (length(unique(stages$heart_rate)) < 3) {
    stop(
      "The calibration needs at least three stages with different heart rates and a VO2: there are ",
      length(unique(stages$heart_rate)), ".", call. = FALSE
    )
  }
  fit <- straight_line(stages$heart_rate, stages$vo2)
  slope <- fit[["slope"]]
  intercept <- fit[["intercept"]]
  calibrated <- range(stages$heart_rate)

  if (is.data.frame(heart_rate)) {
    if (!heart_rate_column %in% names(heart_rate)) {
      stop("It looks like the column ", heart_rate_column, " does not exist in `heart_rate`.", call. = FALSE)
    }
    out <- heart_rate
    hr <- heart_rate[[heart_rate_column]]
  } else {
    out <- tibble::tibble(heart_rate = heart_rate)
    hr <- heart_rate
    heart_rate_column <- "heart_rate"
  }
  out$vo2_estimated <- intercept + slope * hr
  out$extrapolated <- hr < calibrated[1] | hr > calibrated[2]

  outside <- sum(out$extrapolated, na.rm = TRUE)
  if (outside > 0) {
    warning(sprintf(
      "%d of %d heart rates are outside the calibrated range of %g to %g beats/min: their VO2 is extrapolated.",
      outside, sum(!is.na(hr)), round(calibrated[1]), round(calibrated[2])
    ), call. = FALSE)
  }
  r <- stats::cor(stages$heart_rate, stages$vo2)
  if (verbose) {
    message(sprintf(
      "VO2 = %.4g + %.4g x heart rate (r = %.3f), from %d stages between %g and %g beats/min.",
      intercept, slope, r, nrow(stages), round(calibrated[1]), round(calibrated[2])
    ))
  }

  structure(
    out,
    calibration = tibble::tibble(
      intercept = intercept, slope = slope, r = r, heart_rate_min = calibrated[1], heart_rate_max = calibrated[2],
      n_stages = nrow(stages)
    ),
    stages = tibble::as_tibble(stages),
    heart_rate_column = heart_rate_column,
    units = c(attr(out, "units"), vo2_estimated = unit_of(calibration, vo2_column)),
    class = c("whippr_heart_rate", class(out))
  )
}

#' @rdname vo2_from_heart_rate
#' @param object The result of [vo2_from_heart_rate()].
#' @param ... Not used.
#' @export
autoplot.whippr_heart_rate <- function(object, ...) {
  colours <- whippr_colours()
  line <- attr(object, "calibration")
  stages <- attr(object, "stages")
  hr <- object[[attr(object, "heart_rate_column")]]
  at <- function(x) data.frame(x = x, y = line$intercept + line$slope * x)
  calibrated <- at(c(line$heart_rate_min, line$heart_rate_max))
  ## the line beyond the stages, where heart rates were extrapolated
  beyond <- Filter(Negate(is.null), list(
    if (any(hr < line$heart_rate_min, na.rm = TRUE)) at(c(min(hr, na.rm = TRUE), line$heart_rate_min)),
    if (any(hr > line$heart_rate_max, na.rm = TRUE)) at(c(line$heart_rate_max, max(hr, na.rm = TRUE)))
  ))

  ggplot2::ggplot(data.frame(x = stages$heart_rate, y = stages$vo2), ggplot2::aes(x, y)) +
    lapply(beyond, function(part) {
      ggplot2::geom_line(data = part, colour = colours[["curve"]], linewidth = 0.6, linetype = "22")
    }) +
    ggplot2::geom_line(data = calibrated, colour = colours[["curve"]], linewidth = 0.9) +
    ggplot2::geom_point(shape = 21, size = 2.4, stroke = 0.8, colour = colours[["curve"]], fill = colours[["paper"]]) +
    ggplot2::labs(
      title = "Heart rate calibration",
      subtitle = gas_label(sprintf(
        "VO2 = %.4g + %.4g x heart rate, r = %.3f, from %d stages", line$intercept, line$slope, line$r, line$n_stages
      )),
      caption = if (length(beyond)) "Dashed: heart rates outside the stages",
      x = axis_label("Heart rate", "beats/min"),
      y = gas_label(axis_label("VO2", attr(object, "units")[["vo2_estimated"]]))
    ) +
    theme_whippr()
}
