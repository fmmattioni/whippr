#' Fit an exponential model to a transition
#'
#' The baseline is given, not fitted. The fit is started from several values
#' of the time constant and the best one is kept, so that it does not stop at
#' a poor local solution (Bell et al., 2001). The solution of every start is
#' kept in the `starts` attribute of the result.
#'
#' @param time Time from the onset of the transition, in seconds.
#' @param vo2 The oxygen uptake at each time.
#' @param baseline The baseline oxygen uptake.
#' @param model `"mono"` for one exponential (phase II), `"bi"` for a second,
#'   delayed exponential (the slow component) on top of it, `"tri"` for these
#'   two and an exponential for phase I before them.
#' @param transient `"on"` for the onset of exercise, `"off"` for the recovery.
#' @param time_delay Whether the model has a time delay.
#'
#' @return a `nls` object
#' @keywords internal
fit_exponential <- function(
  time, vo2, baseline, model = c("mono", "bi", "tri"), transient = c("on", "off"), time_delay = TRUE
) {
  model <- match.arg(model)
  transient <- match.arg(transient)
  data <- data.frame(t = time, vo2 = vo2)
  ## how far the response goes from the baseline: upwards at the onset of exercise, downwards in recovery
  amplitude <- if (transient == "on") max(vo2) - baseline else min(vo2) - baseline
  lower <- upper <- NULL

  if (model == "mono" && time_delay) {
    formula <- vo2 ~ baseline + Amp * (1 - exp(-(t - TD) / tau))
    starts <- lapply(c(30, 15, 70), function(tau) list(Amp = amplitude, TD = 20, tau = tau))
  } else if (model == "mono") {
    formula <- vo2 ~ baseline + Amp * (1 - exp(-t / tau))
    starts <- lapply(c(30, 15, 70), function(tau) list(Amp = amplitude, tau = tau))
  } else if (!time_delay) {
    stop("`fit_time_delay = FALSE` is for `fit_model = \"mono\"`.", call. = FALSE)
  } else if (transient == "off") {
    if (model == "tri") {
      stop(
        "`fit_model = \"tri\"` is for the onset of exercise. Use \"mono\" or \"bi\" for the recovery.", call. = FALSE
      )
    }
    ## in recovery both exponentials start together (Ozyener et al., 2001)
    formula <- vo2 ~ baseline + Amp * (1 - exp(-(t - TD) / tau)) + Amp_sc * (1 - exp(-(t - TD) / tau_sc))
    starts <- lapply(c(200, 500), function(tau_sc) {
      list(Amp = 0.8 * amplitude, TD = 10, tau = 30, Amp_sc = 0.2 * amplitude, tau_sc = tau_sc)
    })
    lower <- c(-Inf, 0, 1, -Inf, 60)
    upper <- c(0, 60, 200, 0, 5000)
  } else {
    ## the slow component is looked for after the first minute and before the last one
    slow_starts <- expand.grid(TD_sc = seq(90, max(90, max(time) - 60), length.out = 3), tau_sc = c(120, 250))

    if (model == "bi") {
      formula <- vo2 ~ baseline + Amp * (1 - exp(-(t - TD) / tau)) +
        (t > TD_sc) * Amp_sc * (1 - exp(-(t - TD_sc) / tau_sc))
      starts <- lapply(seq_len(nrow(slow_starts)), function(i) {
        list(
          Amp = 0.8 * amplitude, TD = 20, tau = 30, Amp_sc = 0.2 * amplitude, TD_sc = slow_starts$TD_sc[i],
          tau_sc = slow_starts$tau_sc[i]
        )
      })
      lower <- c(0, 0, 1, 0, 60, 10)
      upper <- c(Inf, 60, 200, Inf, max(time) - 30, 2000)
    } else {
      ## phase I rises from the onset and stops where phase II starts (Barstow et al., 1996)
      formula <- vo2 ~ baseline + Amp_p1 * (1 - exp(-pmin(t, TD) / tau_p1)) +
        (t > TD) * Amp * (1 - exp(-(t - TD) / tau)) +
        (t > TD_sc) * Amp_sc * (1 - exp(-(t - TD_sc) / tau_sc))
      starts <- lapply(seq_len(nrow(slow_starts)), function(i) {
        list(
          Amp_p1 = 0.25 * amplitude, tau_p1 = 5, Amp = 0.6 * amplitude, TD = 20, tau = 30,
          Amp_sc = 0.15 * amplitude, TD_sc = slow_starts$TD_sc[i], tau_sc = slow_starts$tau_sc[i]
        )
      })
      lower <- c(0, 1, 0, 5, 5, 0, 60, 10)
      upper <- c(Inf, 30, Inf, 45, 200, Inf, max(time) - 30, 2000)
    }
  }

  best_fit(formula, data, starts, lower, upper, paste0("The ", model, "-exponential model"))
}

#' Fit a model from several first values, and keep the best
#'
#' @param formula,data The model and the data, as for [minpack.lm::nlsLM()].
#' @param starts A list of first values of the parameters, one set per start.
#' @param lower,upper The bounds of the parameters, or `NULL`.
#' @param name What is fitted, for the error when no start can be fitted.
#'
#' @return the `nls` object with the smallest residual sum of squares. Its `starts` attribute holds, for each start,
#'   the parameters and the residual sum of squares (`deviance`) it ended at, missing where the fit failed.
#' @keywords internal
best_fit <- function(formula, data, starts, lower = NULL, upper = NULL, name = "The model") {
  fits <- lapply(starts, function(start) {
    tryCatch(
      minpack.lm::nlsLM(
        formula, data = data, start = start, lower = lower, upper = upper,
        control = minpack.lm::nls.lm.control(maxiter = 200)
      ),
      error = function(e) NULL
    )
  })
  if (all(vapply(fits, is.null, logical(1)))) stop(name, " could not be fitted to these data.", call. = FALSE)

  ended <- t(vapply(fits, function(fit) {
    if (is.null(fit)) rep(NA_real_, length(starts[[1]]) + 1) else c(stats::coef(fit), stats::deviance(fit))
  }, numeric(length(starts[[1]]) + 1)))
  colnames(ended) <- c(names(starts[[1]]), "deviance")
  ended <- as.data.frame(ended)

  best <- fits[[which.min(ended$deviance)]]
  attr(best, "starts") <- ended
  best
}

## Which data are the baseline, and which are fitted: time is counted from the onset. A fit that starts at the
## onset does not take the onset itself, which belongs to the baseline.
is_baseline <- function(time, fit_baseline_length) time >= -fit_baseline_length & time <= 0
is_fitted <- function(time, fit_start, fit_end) time <= fit_end & if (fit_start == 0) time > 0 else time >= fit_start

#' The parameters of a fit, with their confidence intervals
#'
#' @param model A `nls` object from `fit_exponential()`.
#' @param level The confidence level.
#'
#' @return a data frame with one row per parameter
#' @keywords internal
fit_summary <- function(model, level) {
  coefficients <- summary(model)$coefficients
  half_width <- stats::qt((1 + level) / 2, stats::df.residual(model)) * coefficients[, "Std. Error"]

  data.frame(
    term = rownames(coefficients),
    estimate = coefficients[, "Estimate"],
    std_error = coefficients[, "Std. Error"],
    statistic = coefficients[, "t value"],
    p_value = coefficients[, "Pr(>|t|)"],
    conf_low = coefficients[, "Estimate"] - half_width,
    conf_high = coefficients[, "Estimate"] + half_width,
    row.names = NULL
  )
}

#' Fit phase II over windows of growing length
#'
#' The mono-exponential is fitted from the end of phase I to 60 s, then to
#' each later time in turn, as in Rossiter et al. (2002). While the window
#' only holds phase II, the time constant stays the same. Once it reaches the
#' slow component, the time constant, its confidence interval and the scatter
#' of the data around the fit start to rise (Murgatroyd et al., 2011).
#'
#' @param time Time from the onset of the transition, in seconds.
#' @param vo2 The oxygen uptake at each time.
#' @param baseline The baseline oxygen uptake.
#' @param start The time at which the window starts (the end of phase I).
#' @param level The confidence level.
#'
#' @return a data frame with one row per window: where it ends (`end`), the
#'   time constant (`tau`), half the width of its confidence interval
#'   (`tau_interval`), the `amplitude`, the `time_delay` and the mean squared
#'   residual (`chi_square`)
#' @keywords internal
phase2_windows <- function(time, vo2, baseline, start, level) {
  ends <- time[time >= max(60, start + 40)]

  windows <- lapply(ends, function(end) {
    in_window <- time >= start & time <= end
    model <- tryCatch(fit_exponential(time[in_window], vo2[in_window], baseline), error = function(e) NULL)
    if (is.null(model)) return(NULL)

    fit <- fit_summary(model, level)
    estimate <- stats::setNames(fit$estimate, fit$term)
    data.frame(
      end = end,
      tau = estimate[["tau"]],
      tau_interval = (fit$conf_high - fit$conf_low)[fit$term == "tau"] / 2,
      amplitude = estimate[["Amp"]],
      time_delay = estimate[["TD"]],
      chi_square = stats::deviance(model) / stats::df.residual(model)
    )
  })

  do.call(rbind, windows)
}

#' Where phase II ends
#'
#' Looks for the window length from which the time constant rises: a flat
#' level followed by a straight rise is fitted to the time constants of
#' `phase2_windows()`, for every possible place of the bend, and the best one
#' is kept (`phase2_hinge()`). A slow component is taken to be there when the
#' rising line ends more than `rise` above the flat level.
#'
#' The published criteria are judged by eye and give no numbers: this rule,
#' and the 15% of its default, are choices of this package.
#'
#' @param windows The result of `phase2_windows()`.
#' @param rise How much the time constant must rise, as a fraction of its flat
#'   level, for a slow component to be taken as present.
#'
#' @return `phase2_end()` the time at which phase II ends, or `NA` when no slow
#'   component is found. `phase2_hinge()` the two lines: where they meet
#'   (`end`), the flat `level`, the `slope` of the rise and where the rising
#'   line ends (`last`); `NULL` with too few windows.
#' @keywords internal
phase2_end <- function(windows, rise = 0.15) {
  hinge <- phase2_hinge(windows)
  ## shortcut: 15% is a choice of this package, the published criteria are judged by eye
  if (!is.null(hinge) && hinge$last > hinge$level * (1 + rise)) hinge$end else NA_real_
}

#' @rdname phase2_end
phase2_hinge <- function(windows) {
  end <- windows$end
  tau <- windows$tau
  n <- length(tau)
  ## a few windows are needed on each side of the bend
  if (n < 9) return(NULL)

  best <- NULL
  for (bend in 5:(n - 3)) {
    level <- mean(tau[1:bend])
    after <- (bend + 1):n
    slope <- sum((end[after] - end[bend]) * (tau[after] - level)) / sum((end[after] - end[bend])^2)
    misfit <- sum((tau[1:bend] - level)^2) + sum((tau[after] - level - slope * (end[after] - end[bend]))^2)

    if (is.null(best) || misfit < best$misfit) {
      best <- list(
        misfit = misfit, end = end[bend], level = level, slope = slope, last = level + slope * (end[n] - end[bend])
      )
    }
  }

  best
}

#' Values derived from the fit
#'
#' The mean response time is the area between the response and the level it is heading to, over the amplitude: TD +
#' tau for one exponential, each exponential weighted by its amplitude when there are more (Bell et al., 2001). The
#' time to steady state is when the response has covered 1 - exp(-4), 98%, of the amplitude: TD + 4 tau for one
#' exponential. The response is phase II, with phase I when it is in the model, and with the second exponential in
#' recovery, where both lead to the final level.
#'
#' @param fit The result of `fit_summary()`, with the baseline.
#' @param amplitude The rise above baseline that phase II is heading to.
#' @param time,vo2 The transition that was analysed.
#' @param intensity_domain The intensity domain of the transition.
#' @param transient `"on"` for the onset of exercise, `"off"` for the recovery.
#' @param work_rates The work rate of the baseline and of the transition, or `NULL`.
#' @param vo2max The maximal oxygen uptake of the participant, or `NULL`.
#' @param o2_deficit The O2 deficit, or `NULL`.
#' @param unit The unit of VO2, `""` when it is not known.
#'
#' @return a data frame with the columns `term`, `estimate` and `unit`
#' @keywords internal
derived_values <- function(
  fit, amplitude, time, vo2, intensity_domain, transient = "on", work_rates = NULL, vo2max = NULL,
  o2_deficit = NULL, unit = ""
) {
  estimate <- stats::setNames(fit$estimate, fit$term)
  ## the level that phase II is heading to
  primary <- estimate[["baseline"]] + amplitude
  time_delay <- if ("TD" %in% fit$term) estimate[["TD"]] else 0
  tau <- estimate[["tau"]]
  phase_1 <- "Amp_p1" %in% fit$term
  together <- transient == "off" && "Amp_sc" %in% fit$term

  ## the response, and the area between it and its level
  rise <- function(amplitude, tau, t) amplitude * (t > time_delay) * (1 - exp(-(t - time_delay) / tau))
  response <- function(t) {
    out <- rise(estimate[["Amp"]], tau, t)
    if (phase_1) out <- out + estimate[["Amp_p1"]] * (1 - exp(-pmin(t, time_delay) / estimate[["tau_p1"]]))
    if (together) out <- out + rise(estimate[["Amp_sc"]], estimate[["tau_sc"]], t)
    out
  }
  area <- estimate[["Amp"]] * (time_delay + tau)
  if (phase_1) {
    stops <- exp(-time_delay / estimate[["tau_p1"]])
    area <- area + estimate[["Amp_p1"]] * (estimate[["tau_p1"]] * (1 - stops) - time_delay * stops)
  }
  if (together) area <- area + estimate[["Amp_sc"]] * (time_delay + estimate[["tau_sc"]])
  slowest <- max(tau, if (together) estimate[["tau_sc"]])
  steady_state <- stats::uniroot(
    function(t) response(t) / amplitude - (1 - exp(-4)), c(min(0, time_delay), time_delay + 5 * slowest), tol = 1e-9
  )$root

  out <- data.frame(
    term = c("mean_response_time", "time_to_steady_state"),
    estimate = c(area / amplitude, steady_state),
    unit = "s"
  )
  add <- function(term, estimate, unit) rbind(out, data.frame(term = term, estimate = estimate, unit = unit))
  per_watt <- if (unit == "") "" else paste0(unit, "/W")

  if (transient == "off") {
    ## the level that the recovery is heading to
    return(add("recovery_vo2", primary, unit))
  }

  if (!is.null(o2_deficit)) {
    ## a volume: the rate per minute times minutes
    out <- add("o2_deficit", o2_deficit, sub("/min$", "", unit))
  }
  if (!is.null(work_rates)) {
    out <- add("gain", amplitude / diff(work_rates), per_watt)
  }

  if (intensity_domain != "moderate") {
    end_exercise <- mean(vo2[time > max(time) - 30])
    slow_component <- end_exercise - primary

    out <- add("end_exercise_vo2", end_exercise, unit)
    out <- add("slow_component", slow_component, unit)
    out <- add("slow_component_percent", 100 * slow_component / (end_exercise - estimate[["baseline"]]), "%")
    if (!is.null(work_rates)) {
      out <- add("end_exercise_gain", (end_exercise - estimate[["baseline"]]) / diff(work_rates), per_watt)
    }
    if (!is.null(vo2max)) {
      out <- add("slow_component_reserve_percent", 100 * slow_component / (vo2max - primary), "%")
      out <- add("end_exercise_percent_max", 100 * end_exercise / vo2max, "%")
    }
  }

  out
}

#' How many transitions are needed
#'
#' It gives the confidence interval of the time constant that can be expected
#' from a number of repeated transitions, before any of them is performed.
#'
#' @param noise_sd The standard deviation of the breath-to-breath
#'   fluctuations, in the unit of VO2. It can be measured from a few minutes of
#'   steady-state breathing.
#' @param amplitude The expected rise in VO2 from baseline to the steady
#'   state, in the same unit.
#' @param target Half the width of the confidence interval of the time
#'   constant that is wanted, in seconds. Default to `5`. See `Details`.
#' @param tau The expected time constant, in seconds. Default to `30`.
#' @param time_delay The expected time delay of phase II, in seconds. Default to `15`. The earlier phase II starts,
#'   the more of its rise falls before `fit_phase_1_length` and is left out of the fit, and the wider the interval.
#' @param breath_interval The expected time between breaths, in seconds.
#'   Default to `3`.
#' @param fit_level The confidence level. Default to `0.95`.
#' @param fit_phase_1_length,fit_transition_length The start and the end of
#'   the data that will be fitted, in seconds from the onset. Default to `20`
#'   and `240`.
#' @param max_transitions The largest number of transitions to look at.
#'   Default to `10`.
#'
#' @details
#' Breath-to-breath fluctuations make the time constant uncertain. The
#' uncertainty grows with the fluctuations relative to the rise in VO2, and
#' shrinks with the square root of the number of transitions that are
#' averaged (Lamarra et al., 1987). A small rise or a noisy breathing pattern
#' therefore needs more transitions.
#'
#' The interval is the one of a mono-exponential fitted to the breaths of all
#' the transitions, computed from the model for breaths at regular times. It
#' assumes that the fluctuations are independent from breath to breath and
#' follow a Gaussian distribution, which Lamarra et al. (1987) found to hold.
#'
#' Benson et al. (2017) propose 5 seconds as the smallest difference in the
#' time constant that matters, and found four transitions to be enough for
#' typical data.
#'
#' @references
#' Benson, A. P., Bowen, T. S., Ferguson, C., Murgatroyd, S. R., & Rossiter, H. B. (2017). Data collection, handling,
#' and fitting strategies to optimize accuracy and precision of oxygen uptake kinetics estimation from
#' breath-by-breath measurements. Journal of Applied Physiology, 123(1), 227-242.
#' \doi{10.1152/japplphysiol.00988.2016}
#'
#' Lamarra, N., Whipp, B. J., Ward, S. A., & Wasserman, K. (1987). Effect of interbreath fluctuations on
#' characterizing exercise gas exchange kinetics. Journal of Applied Physiology, 62(5), 2003-2012.
#' \doi{10.1152/jappl.1987.62.5.2003}
#'
#' @return a [tibble][tibble::tibble-package] with the number of transitions
#'   (`transitions`), half the width of the confidence interval of the time
#'   constant that can be expected (`tau_interval`), and whether it reaches the
#'   `target` (`enough`).
#' @export
#'
#' @examples
#' ## a rise of 1000 mL/min with fluctuations of 100 mL/min
#' transitions_needed(noise_sd = 100, amplitude = 1000)
#'
#' ## a smaller rise needs more transitions
#' transitions_needed(noise_sd = 100, amplitude = 500)
transitions_needed <- function(
  noise_sd,
  amplitude,
  target = 5,
  tau = 30,
  time_delay = 15,
  breath_interval = 3,
  fit_level = 0.95,
  fit_phase_1_length = 20,
  fit_transition_length = 240,
  max_transitions = 10
) {
  is_positive <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0
  if (!all(vapply(list(noise_sd, amplitude, target, tau, breath_interval), is_positive, logical(1)))) {
    stop(
      "`noise_sd`, `amplitude`, `target`, `tau` and `breath_interval` must each be one positive number.", call. = FALSE
    )
  }

  time <- seq(fit_phase_1_length, fit_transition_length, by = breath_interval)
  ## how much the fitted curve moves with each parameter, at each breath
  decay <- exp(-(time - time_delay) / tau)
  gradient <- cbind(
    Amp = 1 - decay, TD = -amplitude * decay / tau, tau = -amplitude * decay * (time - time_delay) / tau^2
  )
  tau_variance <- solve(crossprod(gradient))["tau", "tau"]

  transitions <- seq_len(max_transitions)
  ## the breaths of all transitions are fitted together, three parameters are estimated
  degrees_of_freedom <- transitions * length(time) - 3
  tau_interval <- stats::qt((1 + fit_level) / 2, degrees_of_freedom) * noise_sd * sqrt(tau_variance / transitions)

  tibble::tibble(transitions = transitions, tau_interval = tau_interval, enough = tau_interval <= target)
}
