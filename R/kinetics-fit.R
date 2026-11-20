#' Fit an exponential model to a transition
#'
#' The baseline is given, not fitted. The fit is started from several values
#' of the time constant and the best one is kept, so that it does not stop at
#' a poor local solution (Bell et al., 2001).
#'
#' @param time Time from the onset of the transition, in seconds.
#' @param vo2 The oxygen uptake at each time.
#' @param baseline The baseline oxygen uptake.
#' @param model `"mono"` for one exponential, `"bi"` for a second, delayed
#'   exponential (the slow component) on top of it.
#'
#' @return a `nls` object
#' @keywords internal
fit_exponential <- function(time, vo2, baseline, model = c("mono", "bi")) {
  model <- match.arg(model)
  data <- data.frame(t = time, vo2 = vo2)
  amplitude <- max(vo2) - baseline

  if (model == "mono") {
    formula <- vo2 ~ baseline + Amp * (1 - exp(-(t - TD) / tau))
    starts <- lapply(c(30, 15, 70), function(tau) list(Amp = amplitude, TD = 20, tau = tau))
    lower <- upper <- NULL
  } else {
    formula <- vo2 ~ baseline + Amp * (1 - exp(-(t - TD) / tau)) +
      (t > TD_sc) * Amp_sc * (1 - exp(-(t - TD_sc) / tau_sc))
    ## the slow component is looked for after the first minute and before the last one
    delays <- seq(90, max(90, max(time) - 60), length.out = 3)
    starts <- unlist(lapply(delays, function(delay) {
      lapply(c(120, 250), function(tau_sc) {
        list(Amp = 0.8 * amplitude, TD = 20, tau = 30, Amp_sc = 0.2 * amplitude, TD_sc = delay, tau_sc = tau_sc)
      })
    }), recursive = FALSE)
    lower <- c(0, 0, 1, 0, 60, 10)
    upper <- c(Inf, 60, 200, Inf, max(time) - 30, 2000)
  }

  fits <- lapply(starts, function(start) {
    tryCatch(
      if (is.null(lower)) {
        minpack.lm::nlsLM(formula, data = data, start = start, control = minpack.lm::nls.lm.control(maxiter = 200))
      } else {
        minpack.lm::nlsLM(formula, data = data, start = start, lower = lower, upper = upper, control = minpack.lm::nls.lm.control(maxiter = 200))
      },
      error = function(e) NULL
    )
  })
  fits <- fits[!vapply(fits, is.null, logical(1))]
  if (length(fits) == 0) {
    stop("The ", model, "-exponential model could not be fitted to these data.", call. = FALSE)
  }

  fits[[which.min(vapply(fits, stats::deviance, numeric(1)))]]
}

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
    std.error = coefficients[, "Std. Error"],
    statistic = coefficients[, "t value"],
    p.value = coefficients[, "Pr(>|t|)"],
    conf.low = coefficients[, "Estimate"] - half_width,
    conf.high = coefficients[, "Estimate"] + half_width,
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
#'   (`tau_interval`), the amplitude (`Amp`), the time delay (`TD`) and the
#'   mean squared residual (`chi_square`)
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
      tau_interval = (fit$conf.high - fit$conf.low)[fit$term == "tau"] / 2,
      Amp = estimate[["Amp"]],
      TD = estimate[["TD"]],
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
#' is kept. A slow component is taken to be there when the time constant of
#' the longest window is more than `rise` above the flat level.
#'
#' The published criteria are judged by eye and give no numbers: this rule,
#' and the 15% of its default, are choices of this package.
#'
#' @param windows The result of `phase2_windows()`.
#' @param rise How much the time constant must rise, as a fraction of its flat
#'   level, for a slow component to be taken as present.
#'
#' @return the time at which phase II ends, or `NA` when no slow component is found
#' @keywords internal
phase2_end <- function(windows, rise = 0.15) {
  end <- windows$end
  tau <- windows$tau
  n <- length(tau)
  ## a few windows are needed on each side of the bend
  if (n < 9) return(NA_real_)

  best <- NULL
  for (bend in 5:(n - 3)) {
    level <- mean(tau[1:bend])
    after <- (bend + 1):n
    slope <- sum((end[after] - end[bend]) * (tau[after] - level)) / sum((end[after] - end[bend])^2)
    misfit <- sum((tau[1:bend] - level)^2) + sum((tau[after] - level - slope * (end[after] - end[bend]))^2)

    if (is.null(best) || misfit < best$misfit) {
      best <- list(misfit = misfit, end = end[bend], level = level, last = level + slope * (end[n] - end[bend]))
    }
  }

  if (best$last > best$level * (1 + rise)) best$end else NA_real_
}

#' Values derived from the fit
#'
#' @param fit The result of `fit_summary()`, with the baseline.
#' @param time,vo2 The transition that was analysed.
#' @param intensity_domain The intensity domain of the transition.
#' @param work_rates The work rate of the baseline and of the transition, or `NULL`.
#' @param vo2_max The maximal oxygen uptake of the participant, or `NULL`.
#'
#' @return a data frame with the columns `value`, `estimate` and `unit`
#' @keywords internal
derived_values <- function(fit, time, vo2, intensity_domain, work_rates = NULL, vo2_max = NULL) {
  estimate <- stats::setNames(fit$estimate, fit$term)
  ## the level that phase II is heading to
  primary <- estimate[["baseline"]] + estimate[["Amp"]]
  response_time <- estimate[["TD"]] + estimate[["tau"]]

  out <- data.frame(
    value = c("mean_response_time", "time_to_steady_state"),
    estimate = c(response_time, estimate[["TD"]] + 4 * estimate[["tau"]]),
    unit = "s"
  )
  add <- function(value, estimate, unit) rbind(out, data.frame(value = value, estimate = estimate, unit = unit))

  if (intensity_domain == "moderate") {
    ## the oxygen that was not taken up while the response lagged behind its final level
    out <- add("o2_deficit", estimate[["Amp"]] * response_time / 60, "VO2 unit x min")
  }
  if (!is.null(work_rates)) {
    out <- add("gain", estimate[["Amp"]] / diff(work_rates), "VO2 unit / W")
  }

  if (intensity_domain != "moderate") {
    end_exercise <- mean(vo2[time > max(time) - 30])
    slow_component <- end_exercise - primary

    out <- add("end_exercise_vo2", end_exercise, "VO2 unit")
    out <- add("slow_component", slow_component, "VO2 unit")
    out <- add("slow_component_percent", 100 * slow_component / (end_exercise - estimate[["baseline"]]), "% of the response")
    if (!is.null(work_rates)) {
      out <- add("end_exercise_gain", (end_exercise - estimate[["baseline"]]) / diff(work_rates), "VO2 unit / W")
    }
    if (!is.null(vo2_max)) {
      out <- add("slow_component_reserve_percent", 100 * slow_component / (vo2_max - primary), "% of the reserve")
      out <- add("end_exercise_percent_max", 100 * end_exercise / vo2_max, "% of VO2max")
    }
  }

  out
}
