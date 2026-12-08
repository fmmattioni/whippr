#' Mean response time of a ramp test
#'
#' At the start of a ramp, VO2 does not rise at once, and it then follows the work rate with a constant lag: the
#' mean response time (MRT). A VO2 measured during the ramp therefore belongs to a work rate that was reached
#' earlier. This function estimates the lag, and [incremental_work_rate()] uses it.
#'
#' @param .data The data retrieved either from `incremental_normalize()` or `detect_outliers()`, for a ramp test
#' with a baseline and a work rate.
#' @param method `"step"`, `"linear"`, `"extrapolation"` or `"exponential"`. Default to `"step"` when `step_vo2`
#' is given, and to `"linear"` otherwise. See `Details`.
#' @param vo2_get The VO2 at the gas exchange threshold (lactate threshold), which you have identified. All
#' methods but `"exponential"` fit the ramp up to it.
#' @param step_vo2,step_work_rate For `method = "step"`: the steady-state VO2 of a moderate constant work rate bout
#' (the mean of its last two minutes), and its work rate in watts.
#' @param fit_start For `method = "extrapolation"`: how many seconds of the ramp are left out before the straight
#' rise is fitted. Default to `120`.
#' @param fit_level The confidence level of the interval. Default to `0.95`.
#' @param vo2_column The name (quoted) of the column containing the absolute oxygen uptake (VO2) data. Default to
#' `"VO2"`.
#'
#' @details
#' **`"step"`** (Iannetta et al., 2019a). A bout at a constant work rate below the gas exchange threshold is
#' performed before the ramp, for example six minutes at 100 W. Its steady-state VO2 is looked up on the line of
#' the ramp, and the work rate found there is above the work rate of the bout by the lag. It was the most
#' reproducible of the three in their test and retest of 12 men: the lag of a participant varied by 15% between two
#' tests, against 56% (`"linear"`) and 58% (`"exponential"`). The line of the ramp is the one of the `"linear"`
#' method.
#'
#' **`"linear"`**. A flat baseline followed by a straight rise is fitted to VO2 against time, from 180 seconds
#' before the ramp to the gas exchange threshold, and the lag is where the two meet (Iannetta et al., 2019a). It
#' is a form of the back-extrapolation, in which the straight rise below the threshold is drawn back to the
#' baseline (Boone and Bourgois, 2012). Above the threshold the slope of VO2 changes, which is why the fit stops
#' there.
#'
#' **`"extrapolation"`**, the classical back-extrapolation (Hughson and Inman, 1986; Boone and Bourgois, 2012). A
#' straight line is fitted to VO2 against time from two minutes into the ramp (`fit_start`) to the gas exchange
#' threshold, and drawn back to the baseline VO2, the mean of the last two minutes before the ramp. The lag is where
#' it gets there. The start of the ramp, when VO2 bends, is not in the fit. One to three minutes have been left out
#' (Wilcox et al., 2016; Markovitz et al., 2004).
#'
#' **`"exponential"`** (Whipp et al., 1981). The response of a first-order system to a ramp,
#' \deqn{VO_{2}(t) = baseline + S \cdot (t - \tau' \cdot (1 - e^{-t / \tau'}))}{
#' VO2(t) = baseline + S * (t - tau' * (1 - exp(-t / tau')))}
#' is fitted from 180 seconds before the ramp to the end of the test, with `t` counted from the start of the ramp.
#' `S` is the rise in VO2 per second and \eqn{\tau'} the effective time constant, which is the lag (Keir et al.,
#' 2016; Iannetta et al., 2019a). Iannetta et al. (2019a) fitted it from the start of the ramp (`t = 0`) on; whippr
#' also fits the last 3 minutes of the baseline, as a flat line, so that the baseline is measured rather than
#' estimated from the ramp.
#'
#' The lag is not a constant of the participant. It grows with the slope of the ramp when it is counted in watts: 1, 2,
#' 5, 10 and 15 W in ramps of 5, 10, 15, 25 and 30 W/min, or 7, 14, 21, 24 and 29 seconds (Iannetta et al., 2019b).
#' A fixed value, such as the 40 seconds that have been assumed for a 30 W/min ramp (Wilcox et al., 2016), is
#' therefore not offered as a default: give it to [incremental_work_rate()] as a number if you want to use one.
#' From a single test, the `"linear"` and `"exponential"` estimates are uncertain (Hughson and Inman, 1986;
#' Markovitz et al., 2004): look at the interval.
#'
#' The methods do not measure quite the same thing. On ramps simulated with [simulate_vo2()] with a lag of 35 seconds
#' and a slow component above the gas exchange threshold, `"step"`, `"linear"` and `"extrapolation"` came within a
#' few seconds of the lag on average, while `"exponential"` was off by 10 seconds or more, high or low: its curve is
#' fitted to the whole ramp, so it follows how the end of the test bends (up with a slow component, flat at a
#' plateau). See the article on the ramp response time. `"linear"` fits its straight line while
#' VO2 may still be bending towards its final slope; `"extrapolation"` leaves that part out and pays for it with a
#' wider interval. A real response is not first order (Keir et al., 2016), which the `"step"` method does not
#' assume.
#'
#' @return a `whippr_mrt` [tibble][tibble::tibble-package] with one row: `method`, `mrt` (the lag in seconds),
#' `mrt_work_rate` (the lag in watts), `conf_low` and `conf_high` (the confidence interval of `mrt`, not for
#' `"step"`), `baseline_vo2`, `gain` (the rise in VO2 per watt of the fitted ramp) and `fit_end` (the end of the
#' fitted data, in seconds from the start of the ramp). [autoplot()] draws the breaths that were fitted, the fit and
#' the mean response time.
#'
#' @references
#' Boone, J., & Bourgois, J. (2012). The oxygen uptake response to incremental ramp exercise: methodogical and
#' physiological issues. Sports Medicine, 42(6), 511-526. \doi{10.2165/11599690-000000000-00000}
#'
#' Hughson, R. L., & Inman, M. D. (1986). Oxygen uptake kinetics from ramp work tests: variability of single test
#' values. Journal of Applied Physiology, 61(1), 373-376. \doi{10.1152/jappl.1986.61.1.373}
#'
#' Iannetta, D., Murias, J. M., & Keir, D. A. (2019a). A simple method to quantify the VO2 mean response time of
#' ramp-incremental exercise. Medicine & Science in Sports & Exercise, 51(5), 1080-1086.
#' \doi{10.1249/MSS.0000000000001880}
#'
#' Iannetta, D., de Almeida Azevedo, R., Keir, D. A., & Murias, J. M. (2019b). Establishing the VO2 versus
#' constant-work-rate relationship from ramp-incremental exercise: simple strategies for an unsolved problem. Journal
#' of Applied Physiology, 127(6), 1519-1527. \doi{10.1152/japplphysiol.00508.2019}
#'
#' Keir, D. A., Benson, A. P., Love, L. K., Robertson, T. C., Rossiter, H. B., & Kowalchuk, J. M. (2016). Influence of
#' muscle metabolic heterogeneity in determining the VO2p kinetic response to ramp-incremental exercise. Journal of
#' Applied Physiology, 120(5), 503-513. \doi{10.1152/japplphysiol.00804.2015}
#'
#' Markovitz, G. H., Sayre, J. W., Storer, T. W., & Cooper, C. B. (2004). On issues of confidence in determining the
#' time constant for oxygen uptake kinetics. British Journal of Sports Medicine, 38(5), 553-560.
#' \doi{10.1136/bjsm.2003.004721}
#'
#' Whipp, B. J., Davis, J. A., Torres, F., & Wasserman, K. (1981). A test to determine parameters of aerobic function
#' during exercise. Journal of Applied Physiology, 50(1), 217-221. \doi{10.1152/jappl.1981.50.1.217}
#'
#' Wilcox, S. L., Broxterman, R. M., & Barstow, T. J. (2016). Constructing quasi-linear VO2 responses from nonlinear
#' parameters. Journal of Applied Physiology, 120(2), 121-129. \doi{10.1152/japplphysiol.00507.2015}
#'
#' @export
#'
#' @examples
#' df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
#' ramp <- incremental_normalize(
#'   df,
#'   incremental_type = "ramp",
#'   baseline_length = 240,
#'   work_rate_magic = TRUE,
#'   baseline_intensity = 20,
#'   ramp_increase = 25
#' )
#' ramp <- detect_outliers(ramp, test_type = "incremental", verbose = FALSE)
#'
#' ## with a gas exchange threshold of 2000 mL/min, identified elsewhere
#' mrt <- incremental_mrt(ramp, vo2_get = 2000)
#' mrt
#' autoplot(mrt)
#' incremental_mrt(ramp, method = "exponential")
incremental_mrt <- function(
  .data,
  method = NULL,
  vo2_get = NULL,
  step_vo2 = NULL,
  step_work_rate = NULL,
  fit_start = 120,
  fit_level = 0.95,
  vo2_column = "VO2"
) {
  if (is.null(method)) method <- if (is.null(step_vo2)) "linear" else "step"
  method <- match.arg(method, c("step", "linear", "extrapolation", "exponential"))
  ramp <- ramp_breaths(.data, vo2_column)
  if (method != "exponential" && is.null(vo2_get)) {
    stop(
      "`method = \"", method, "\"` fits the ramp up to the gas exchange threshold: give its VO2 in `vo2_get`.",
      call. = FALSE
    )
  }
  if (method == "step" && (is.null(step_vo2) || is.null(step_work_rate))) {
    stop(
      "`method = \"step\"` needs the steady-state VO2 of the bout (`step_vo2`) and its work rate (`step_work_rate`).",
      call. = FALSE
    )
  }

  breaths <- ramp$breaths
  fit_end <- if (method == "exponential") max(breaths$time) else time_of_vo2(breaths, vo2_get)
  fitted <- breaths[breaths$time >= -180 & breaths$time <= fit_end, ]
  fit <- if (method == "extrapolation") {
    back_extrapolate(fitted$time, fitted$vo2, fit_start, fit_level)
  } else {
    fit_ramp(fitted$time, fitted$vo2, if (method == "exponential") "exponential" else "linear") |>
      ramp_estimates(range(fitted$time), fit_level)
  }
  lag <- fit$mrt
  interval <- lag + c(-1, 1) * fit$half_width

  if (method == "step") {
    if (step_vo2 <= fit$baseline || step_vo2 >= vo2_get) {
      stop(
        "`step_vo2` must lie between the baseline VO2 of the ramp (", signif(fit$baseline, 4), ") and `vo2_get`.",
        call. = FALSE
      )
    }
    ## the time at which the line of the ramp reaches the VO2 of the bout, and the work rate of the ramp then
    time_on_ramp <- lag + (step_vo2 - fit$baseline) / fit$slope
    lag <- (ramp$start + ramp$rate * time_on_ramp - step_work_rate) / ramp$rate
    interval <- c(NA_real_, NA_real_)
  }

  out <- tibble::tibble(
    method = method,
    mrt = lag,
    mrt_work_rate = lag * ramp$rate,
    conf_low = interval[1],
    conf_high = interval[2],
    baseline_vo2 = fit$baseline,
    gain = fit$slope / ramp$rate,
    fit_end = fit_end
  )
  ## what autoplot() draws
  attr(out, "behind") <- list(
    fitted = fitted, curve = fit$curve, step_vo2 = step_vo2, vo2_column = vo2_column, unit = unit_of(.data, vo2_column)
  )
  class(out) <- c("whippr_mrt", class(out))
  out
}

#' @rdname incremental_mrt
#' @param object The result of `incremental_mrt()`.
#' @param ... Not used.
#' @export
autoplot.whippr_mrt <- function(object, ...) {
  behind <- attr(object, "behind")
  plot_mrt(behind$fitted, behind$curve, object, behind$step_vo2, behind$vo2_column, behind$unit)
}

## What `incremental_mrt()` needs from a fit of `fit_ramp()`: the estimates, half the width of the
## interval of the lag, and the fitted curve
ramp_estimates <- function(model, time_range, level) {
  estimate <- stats::coef(model)
  curve <- data.frame(t = seq(time_range[1], time_range[2], length.out = 300))
  curve$vo2 <- as.vector(stats::predict(model, newdata = curve))

  list(
    baseline = estimate[["baseline"]],
    slope = estimate[["slope"]],
    mrt = estimate[["mrt"]],
    half_width = stats::qt(
      (1 + level) / 2, stats::df.residual(model)
    ) * summary(model)$coefficients["mrt", "Std. Error"],
    curve = curve
  )
}

#' The back-extrapolation of the ramp to its baseline
#'
#' A straight line is fitted to VO2 against time from `start` on and drawn back to the baseline VO2, the mean of
#' the last two minutes before the ramp. The lag is the time at which the line is at the baseline. Its interval
#' comes from the uncertainty of the baseline and of the line, by the delta method.
#'
#' @param time Time from the start of the ramp, in seconds; the baseline has negative times.
#' @param vo2 The oxygen uptake at each time.
#' @param start The time from which the line is fitted.
#' @param level The confidence level.
#'
#' @return a list with `baseline`, `slope` (per second), `mrt`, `half_width` (half the width of the confidence
#'   interval of `mrt`) and the `curve` to draw
#' @keywords internal
back_extrapolate <- function(time, vo2, start, level) {
  in_baseline <- time >= -120 & time <= 0
  rise <- data.frame(time = time, vo2 = vo2)[time >= start, ]
  if (sum(in_baseline) < 3 || nrow(rise) < 10) {
    stop(
      "There are too few breaths in the baseline, or between `fit_start` (", start, " s) and the gas exchange ",
      "threshold (", round(max(time)), " s), to draw the ramp back to its baseline.",
      call. = FALSE
    )
  }
  baseline <- mean(vo2[in_baseline])
  line <- stats::lm(vo2 ~ time, data = rise)
  intercept <- stats::coef(line)[[1]]
  slope <- stats::coef(line)[[2]]
  if (slope <= 0) {
    stop("VO2 does not rise between `fit_start` and the gas exchange threshold.", call. = FALSE)
  }
  lag <- (baseline - intercept) / slope

  ## the lag is (baseline - intercept) / slope: its variance from those of the three, and the covariance of
  ## intercept and slope
  covariance <- stats::vcov(line)
  variance <- (
    stats::var(vo2[in_baseline]) / sum(in_baseline) + covariance[1, 1] + lag^2 * covariance[2, 2] +
      2 * lag * covariance[1, 2]
  ) / slope^2

  list(
    baseline = baseline,
    slope = slope,
    mrt = lag,
    half_width = stats::qt((1 + level) / 2, stats::df.residual(line)) * sqrt(variance),
    curve = data.frame(
      t = c(min(time), lag, max(time)), vo2 = c(baseline, baseline, baseline + slope * (max(time) - lag))
    )
  )
}

#' Constant work rates from a ramp test
#'
#' Gives the constant work rate at which a VO2 of the ramp test is reached, for example the VO2 at a threshold.
#' Below the gas exchange threshold the work rate of the ramp is corrected for the mean response time. Above it,
#' that is not enough, and one of two published corrections is applied.
#'
#' @param .data The data retrieved either from `incremental_normalize()` or `detect_outliers()`, for a ramp test
#' with a work rate.
#' @param vo2 The VO2 values to translate, for example `c(GET = 2000, RCP = 2900)`.
#' @param mrt The mean response time: the result of [incremental_mrt()], or a number of seconds.
#' @param vo2_get The VO2 at the gas exchange threshold (lactate threshold), which you have identified.
#' @param vo2_rcp The VO2 at the respiratory compensation point, when you have identified it: the line above the
#' gas exchange threshold ends there. Default to `NULL`.
#' @param method What is done above the gas exchange threshold: `"step"`, `"gap"` or `"shift"`. Default to `"step"`
#' when a heavy bout is given, and to `"gap"` otherwise. See `Details`.
#' @param heavy_gain For `method = "gap"`: the rise in VO2 per watt of constant work rate exercise above the gas
#' exchange threshold, in mL/min/W. Default to `14.2`.
#' @param heavy_step_vo2,heavy_step_work_rate For `method = "step"`: the VO2 at the end of a constant work rate
#' bout between the two thresholds (the mean of its last two minutes), and its work rate in watts.
#' @param vo2_column The name (quoted) of the column containing the absolute oxygen uptake (VO2) data. Default to
#' `"VO2"`.
#' @param verbose A boolean indicating whether messages should be printed in the console. Default to `TRUE`.
#'
#' @details
#' Two lines are fitted to VO2 against the work rate of the ramp, below and above the gas exchange threshold, and
#' the work rate of the ramp at each VO2 is read from them (Caen et al., 2020). A plateau of VO2 at the end of the
#' test is left out of the line above the threshold, as in Caen et al. (2020): the line ends at the respiratory
#' compensation point (`vo2_rcp`) when it is given, and before the final 50 W of the ramp when VO2 reached a
#' plateau there (see `Plateau` in [perform_max()]).
#'
#' **Up to the gas exchange threshold**, the mean response time, in watts, is taken off. Caen et al. (2020) found
#' this to be right within 0.4 W on average, with a standard deviation of 7.3 W.
#'
#' **Above it**, during constant work rate exercise VO2 keeps rising for minutes (the slow component), so that a
#' given VO2 is reached at a lower work rate than the ramp says, beyond the mean response time. Taking only the
#' mean response time off gave work rates 17 W too high on average (standard deviation 16 W; Caen et al., 2020),
#' and more with steeper ramps (Iannetta et al., 2019). Keir et al. (2018) conclude that the ramp shifted by its
#' mean response time cannot be used above the threshold.
#'
#' * `"gap"` (Caen et al., 2020). The work rate is lowered further by
#'   \deqn{(PO_{ramp} - PO_{GET}) \cdot (G_{heavy} - s_{2}) / G_{heavy}}{(PO_ramp - PO_GET) * (G_heavy - s2) / G_heavy}
#'   where `PO_ramp` and `PO_GET` are the work rates of the ramp at the VO2 and at the gas exchange threshold,
#'   `s2` the slope of the ramp above the threshold and `G_heavy` (`heavy_gain`) the rise in VO2 per watt of constant
#'   work rate exercise above the threshold. Caen et al. (2020) measured 14.2 mL/min/W (standard deviation 2.4) in
#'   nine young men. With each man's own value the work rates were right within 2.9 W on average (standard
#'   deviation 16 W); with 14.2 for everyone, within 0.9 W (11 W) in a second group of eight women, and within 2 W
#'   (12 W) of the maximal lactate steady state in 19 adults (Caen et al., 2021). Stuer et al. (2025) measured 12.4
#'   (2.1) in seven men and seven women. One mL/min/W changes the result by 3 to 4 W (Caen et al., 2021).
#' * `"step"`, the step-ramp-step protocol (Iannetta et al., 2020). A bout at a constant work rate between the two
#'   thresholds is performed after the ramp, for example 12 minutes at 50 to 65% of the peak work rate. A line is
#'   drawn from the gas exchange threshold, at its corrected work rate, to the VO2 and work rate of that bout, and
#'   the work rate of each VO2 is read from it. All ten participants held the work rate found for the respiratory
#'   compensation point for 30 minutes with stable VO2 and lactate. It needs no assumed value.
#' * `"shift"`: the mean response time only. For comparison.
#'
#' The corrections are for VO2 values up to the respiratory compensation point: above it there is no constant
#' work rate at which VO2 stays at that value (Caen et al., 2020).
#'
#' @return a [tibble][tibble::tibble-package] with one row per VO2: `name`, `vo2`, `domain` (`"moderate"` up to the
#' gas exchange threshold, `"heavy"` above it), `ramp_work_rate` (the work rate of the ramp at that VO2),
#' `work_rate` (the constant work rate) and `method`.
#'
#' @references
#' Caen, K., Boone, J., Bourgois, J. G., Colosio, A. L., & Pogliaghi, S. (2020). Translating ramp VO2 into constant
#' power output: a novel strategy that minds the gap. Medicine & Science in Sports & Exercise, 52(9), 2020-2028.
#' \doi{10.1249/MSS.0000000000002328}
#'
#' Caen, K., Pogliaghi, S., Lievens, M., Vermeire, K., Bourgois, J. G., & Boone, J. (2021). Ramp vs. step tests: valid
#' alternatives to determine the maximal lactate steady-state intensity? European Journal of Applied Physiology, 121(7),
#' 1899-1907. \doi{10.1007/s00421-021-04620-9}
#'
#' Iannetta, D., de Almeida Azevedo, R., Keir, D. A., & Murias, J. M. (2019). Establishing the VO2 versus
#' constant-work-rate relationship from ramp-incremental exercise: simple strategies for an unsolved problem. Journal
#' of Applied Physiology, 127(6), 1519-1527. \doi{10.1152/japplphysiol.00508.2019}
#'
#' Iannetta, D., Inglis, E. C., Pogliaghi, S., Murias, J. M., & Keir, D. A. (2020). A "step-ramp-step" protocol to
#' identify the maximal metabolic steady state. Medicine & Science in Sports & Exercise, 52(9), 2011-2019.
#' \doi{10.1249/MSS.0000000000002343}
#'
#' Keir, D. A., Paterson, D. H., Kowalchuk, J. M., & Murias, J. M. (2018). Using ramp-incremental VO2 responses for
#' constant-intensity exercise selection. Applied Physiology, Nutrition, and Metabolism, 43(9), 882-892.
#' \doi{10.1139/apnm-2017-0826}
#'
#' Stuer, L., Boone, J., Mucci, P., Colosio, A. L., Bourgois, J. G., & Caen, K. (2025). Linear modelling of the
#' VO2/PO-relationship during constant work rate exercise. Medicine & Science in Sports & Exercise, 57(6), 1275-1283.
#' \doi{10.1249/MSS.0000000000003647}
#'
#' @export
#'
#' @examples
#' df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
#' ramp <- incremental_normalize(
#'   df,
#'   incremental_type = "ramp",
#'   baseline_length = 240,
#'   work_rate_magic = TRUE,
#'   baseline_intensity = 20,
#'   ramp_increase = 25
#' )
#' ramp <- detect_outliers(ramp, test_type = "incremental", verbose = FALSE)
#'
#' ## with thresholds at 2000 and 2900 mL/min, identified elsewhere
#' mrt <- incremental_mrt(ramp, vo2_get = 2000)
#' incremental_work_rate(
#'   ramp, vo2 = c(GET = 2000, RCP = 2900), mrt = mrt, vo2_get = 2000, vo2_rcp = 2900
#' )
incremental_work_rate <- function(
  .data,
  vo2,
  mrt,
  vo2_get,
  vo2_rcp = NULL,
  method = NULL,
  heavy_gain = 14.2,
  heavy_step_vo2 = NULL,
  heavy_step_work_rate = NULL,
  vo2_column = "VO2",
  verbose = TRUE
) {
  if (is.null(method)) method <- if (is.null(heavy_step_vo2)) "gap" else "step"
  method <- match.arg(method, c("step", "gap", "shift"))
  ramp <- ramp_breaths(.data, vo2_column)
  if (is.data.frame(mrt)) mrt <- mrt$mrt
  if (!is.numeric(mrt) || length(mrt) != 1 || is.na(mrt)) {
    stop("`mrt` must be the result of `incremental_mrt()` or a number of seconds.", call. = FALSE)
  }
  if (!is.numeric(vo2) || !is.numeric(vo2_get) || length(vo2_get) != 1) {
    stop("`vo2` and `vo2_get` must be VO2 values, in the unit of the file.", call. = FALSE)
  }
  if (!is.null(vo2_rcp) && (!is.numeric(vo2_rcp) || length(vo2_rcp) != 1 || vo2_rcp <= vo2_get)) {
    stop("`vo2_rcp` must be a VO2 above `vo2_get`.", call. = FALSE)
  }
  if (method == "step" && (is.null(heavy_step_vo2) || is.null(heavy_step_work_rate) || heavy_step_vo2 <= vo2_get)) {
    stop(
      "`method = \"step\"` needs the VO2 of a bout above the gas exchange threshold (`heavy_step_vo2`) and its work ",
      "rate (`heavy_step_work_rate`).", call. = FALSE
    )
  }

  breaths <- ramp$breaths
  ## the line above the threshold leaves out a plateau at the end of the test (Caen et al., 2020): it ends at the
  ## RCP, or before the final 50 W when VO2 reached a plateau there
  on_ramp <- breaths[breaths$time > 0, ]
  until <- if (!is.null(vo2_rcp)) {
    time_of_vo2(breaths, vo2_rcp)
  } else if (isTRUE(vo2_plateau(on_ramp$time, on_ramp$work_rate, on_ramp$vo2, attributes(.data))$plateau)) {
    max(on_ramp$time[on_ramp$work_rate < max(on_ramp$work_rate) - 50])
  } else {
    Inf
  }
  lines <- ramp_lines(breaths, vo2_get, mrt, until)
  below <- lines$below
  above <- lines$above
  heavy <- unname(vo2 > vo2_get)
  ramp_work_rate <- ifelse(
    heavy, (vo2 - above[["intercept"]]) / above[["slope"]], (vo2 - below[["intercept"]]) / below[["slope"]]
  )
  threshold_work_rate <- (vo2_get - below[["intercept"]]) / below[["slope"]]
  lag <- mrt * ramp$rate

  work_rate <- ramp_work_rate - lag
  if (method == "gap") {
    ## the gain of the paper is in mL/min/W
    gain <- heavy_gain / if (in_litres(.data, vo2_column)) 1000 else 1
    beyond_threshold <- ramp_work_rate[heavy] - threshold_work_rate
    work_rate[heavy] <- work_rate[heavy] - beyond_threshold * (gain - above[["slope"]]) / gain
  }
  if (method == "step") {
    ## the line from the threshold, at its corrected work rate, to the heavy bout
    per_vo2 <- (heavy_step_work_rate - (threshold_work_rate - lag)) / (heavy_step_vo2 - vo2_get)
    work_rate[heavy] <- threshold_work_rate - lag + (vo2[heavy] - vo2_get) * per_vo2
  }

  if (verbose && method == "shift" && any(heavy)) {
    message(
      "Above the gas exchange threshold the mean response time alone gives work rates that are too high, ",
      "by 17 W on average in Caen et al. (2020)."
    )
  }
  if (verbose && any(vo2 > max(breaths$vo2))) {
    message("Some VO2 values are above the highest VO2 of the test.")
  }

  tibble::tibble(
    name = if (is.null(names(vo2))) rep(NA_character_, length(vo2)) else names(vo2),
    vo2 = unname(vo2),
    domain = ifelse(heavy, "heavy", "moderate"),
    ramp_work_rate = unname(ramp_work_rate),
    work_rate = unname(work_rate),
    method = ifelse(heavy, method, "shift")
  )
}

## VO2 against the work rate of the ramp, below and above the gas exchange threshold (Caen et al., 2020); the start
## of the ramp, when VO2 has not risen yet, is left out, and so is what comes after `until` (a time)
ramp_lines <- function(breaths, vo2_get, mrt, until = Inf) {
  threshold_time <- time_of_vo2(breaths, vo2_get)
  line <- function(rows) straight_line(breaths$work_rate[rows], breaths$vo2[rows])
  list(
    below = line(breaths$time >= max(mrt, 0) & breaths$time <= threshold_time),
    above = line(breaths$time > threshold_time & breaths$time <= until)
  )
}

## The breaths of a ramp test, without recovery and outliers, the work rate at the start of the ramp
## and its slope in watts per second
ramp_breaths <- function(.data, vo2_column) {
  if (is.null(attr(.data, "normalized")) || !identical(attr(.data, "incremental_type"), "ramp")) {
    stop(
      "The mean response time is for ramp tests: use `incremental_normalize(incremental_type = \"ramp\")` first.",
      call. = FALSE
    )
  }
  if (!isTRUE(attr(.data, "has_baseline")) || !"work_rate" %in% names(.data)) {
    stop(
      "The ramp test needs a baseline and a work rate: see `has_baseline` and `work_rate_magic` in ",
      "`incremental_normalize()`.", call. = FALSE
    )
  }
  check_columns(.data, vo2_column)
  keep <- .data$protocol_phase %in% c("baseline", "ramp") & kept_rows(.data)
  breaths <- data.frame(
    time = .data[[attr(.data, "time_column")]], vo2 = .data[[vo2_column]], work_rate = .data$work_rate
  )[keep, ]
  breaths <- breaths[!is.na(breaths$vo2), ]
  on_ramp <- breaths$time > 0

  ## the work rate of the ramp as a line against time: its slope, and its value at time zero
  ramp <- straight_line(breaths$time[on_ramp], breaths$work_rate[on_ramp])
  list(breaths = breaths, start = ramp[["intercept"]], rate = ramp[["slope"]])
}

## The least-squares line of y on x
straight_line <- function(x, y) {
  slope <- stats::cov(x, y) / stats::var(x)
  c(intercept = mean(y) - slope * mean(x), slope = slope)
}

## The time at which the VO2 of the ramp first reaches a value: from its 30-s rolling average
time_of_vo2 <- function(breaths, vo2) {
  averaged <- average_rows(breaths[breaths$time > 0, c("time", "vo2")], "rolling", 30, "seconds")
  reached <- which(averaged$vo2 >= vo2)
  if (length(reached) == 0 || reached[1] == 1) {
    stop(
      "A VO2 of ", vo2, " is not reached during the ramp: its 30-s average goes from ", signif(min(averaged$vo2), 4),
      " to ", signif(max(averaged$vo2), 4), ".",
      call. = FALSE
    )
  }
  averaged$time[reached[1]]
}

#' Fit the VO2 of a ramp test against time
#'
#' `"linear"`: a flat baseline followed by a straight rise, which meet at `mrt`. `"exponential"`: the response of
#' a first-order system to a ramp that starts at time zero, with the time constant `mrt`. The fit is started from
#' several values of `mrt` and the best one is kept.
#'
#' @param time Time from the start of the ramp, in seconds; the baseline has negative times.
#' @param vo2 The oxygen uptake at each time.
#' @param model `"linear"` or `"exponential"`.
#'
#' @return a `nls` object with the parameters `baseline`, `slope` (per second) and `mrt`
#' @keywords internal
fit_ramp <- function(time, vo2, model = c("linear", "exponential")) {
  model <- match.arg(model)
  if (sum(time <= 0) < 3 || sum(time > 0) < 10) {
    stop(
      "There are too few breaths before or after the start of the ramp to fit the mean response time.", call. = FALSE
    )
  }
  data <- data.frame(t = time, vo2 = vo2)
  baseline <- mean(vo2[time <= 0])
  slope <- (max(vo2) - baseline) / max(time)
  formula <- if (model == "linear") {
    vo2 ~ baseline + slope * pmax(t - mrt, 0)
  } else {
    vo2 ~ baseline + slope * (pmax(t, 0) - mrt * (1 - exp(-pmax(t, 0) / mrt)))
  }

  best_fit(
    formula, data, lapply(c(30, 10, 60), function(start) list(baseline = baseline, slope = slope, mrt = start)),
    ## a time constant is positive; the meeting point of two lines can be anywhere
    lower = c(-Inf, 0, if (model == "linear") -Inf else 1), name = paste("The", model, "model of the ramp")
  )
}

## Whether the VO2 of the file is in litres: from its unit, or from its size when the unit is not known
in_litres <- function(.data, vo2_column) {
  unit <- unit_of(.data, vo2_column)
  if (unit == "") stats::median(.data[[vo2_column]], na.rm = TRUE) < 20 else grepl("^l", tolower(unit))
}

## The breaths that were fitted, the fit, and the mean response time
plot_mrt <- function(fitted, curve, result, step_vo2, vo2_column, unit) {
  colours <- whippr_colours()
  width <- diff(range(fitted$time))
  height <- diff(range(fitted$vo2))
  method <- c(
    step = "from the moderate bout", linear = "flat baseline and straight rise", extrapolation = "back-extrapolation",
    exponential = "exponential"
  )[[result$method]]

  out <- ggplot2::ggplot(fitted, ggplot2::aes(time, vo2)) +
    ggplot2::geom_vline(xintercept = 0, colour = colours[["faint"]], linewidth = 0.4) +
    ggplot2::geom_point(shape = 21, size = 1.6, stroke = 0.5, colour = colours[["muted"]], fill = colours[["paper"]]) +
    ggplot2::geom_line(data = curve, ggplot2::aes(t, vo2), colour = colours[["curve"]], linewidth = 0.9)
  if (result$method == "step") {
    out <- out +
      ggplot2::geom_hline(yintercept = step_vo2, colour = colours[["second"]], linewidth = 0.5, linetype = "22") +
      ggplot2::annotate(
        "text", x = max(fitted$time), y = step_vo2, label = "the moderate bout", hjust = 1, vjust = -0.5, size = 3,
        colour = colours[["second"]]
      )
  }
  out +
    ## where VO2 starts to follow the ramp
    label_layers(
      result$mrt, result$baseline_vo2,
      ## left of the onset, above the baseline, where the plot is empty
      label_x = min(0, result$mrt) - 0.04 * width, label_y = result$baseline_vo2 + 0.3 * height,
      value = sprintf("%.0f s", result$mrt),
      detail = paste0(
        sprintf("%.0f W of the ramp", result$mrt_work_rate),
        if (!is.na(result$conf_low)) sprintf("\nCI %.0f to %.0f s", result$conf_low, result$conf_high)
      ),
      colours = colours, hjust = 1, bend = -0.25
    ) +
    ggplot2::labs(
      title = "Mean response time of the ramp",
      subtitle = paste0("Method: ", method),
      x = axis_label("Time from the start of the ramp", "s"), y = gas_label(axis_label(vo2_column, unit))
    ) +
    theme_whippr()
}
