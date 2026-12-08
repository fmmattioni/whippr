#' Bands around the response of one transition, from a model
#'
#' The baseline and the transition are fitted on their own, and each breath
#' gets the value the model gives and the band around it. A breath outside the
#' band is an outlier. A breath without VO2 is left out of the fit and gets no
#' band.
#'
#' @param time Time in seconds, with the onset of the transition at zero.
#' @param vo2 The oxygen uptake of each breath.
#' @param sd Half the width of the band, in standard deviations.
#' @param baseline_fit How the baseline is fitted: `"linear"` (a flat line) or
#'   `"exponential"` (for a baseline that is the recovery of the transition
#'   before it).
#'
#' @return a data frame with the columns `fitted`, `pred_low` and `pred_high`
#' @keywords internal
model_bands <- function(time, vo2, sd, baseline_fit) {
  bands <- data.frame(fitted = rep(NA_real_, length(vo2)), pred_low = NA_real_, pred_high = NA_real_)
  has_vo2 <- !is.na(vo2)
  time <- time[has_vo2]
  vo2 <- vo2[has_vo2]

  is_baseline <- time <= 0
  baseline <- phase_bands(time[is_baseline], vo2[is_baseline], sd, baseline_fit)

  ## the transition starts from the level reached at the end of the baseline
  start_level <- mean(utils::tail(baseline$fitted, 10))
  transition <- phase_bands(time[!is_baseline], vo2[!is_baseline], sd, "exponential", start_level)

  fitted <- rbind(baseline, transition)
  bands[has_vo2, ] <- fitted[order(c(which(is_baseline), which(!is_baseline))), ]
  bands
}

phase_bands <- function(time, vo2, sd, fit, start_level = mean(utils::head(vo2, 3))) {
  if (fit == "linear") {
    fitted <- rep(mean(vo2), length(vo2))
    n <- length(vo2)
    ## the band for a new breath around a mean
    half_width <- stats::qt(stats::pnorm(sd), n - 1) * stats::sd(vo2) * sqrt(1 + 1 / n)
    return(data.frame(fitted = fitted, pred_low = fitted - half_width, pred_high = fitted + half_width))
  }

  ## time from the start of the phase, so that the same start values suit baseline and transition
  data <- data.frame(t = time - min(time), vo2 = vo2)
  rises <- start_level < mean(utils::tail(vo2, 10))
  start <- list(Amp = if (rises) max(vo2) - start_level else min(vo2) - start_level, TD = 10, tau = 30)

  ## flat until the time delay: before it the exponential would dip below the start level. The gradient is written
  ## out: numericDeriv() steps each parameter by a fraction of its value, which for a time delay fitted at about zero
  ## does not change the model, and the fit would stop as singular
  response <- function(t, amp, td, tau) {
    after <- pmax(t - td, 0)
    decay <- exp(-after / tau)
    value <- start_level + amp * (1 - decay)
    attr(value, "gradient") <- cbind(
      Amp = 1 - decay, TD = -(after > 0) * amp * decay / tau, tau = -amp * decay * after / tau^2
    )
    value
  }

  model <- tryCatch(
    minpack.lm::nlsLM(
      vo2 ~ response(t, Amp, TD, tau), data = data, start = start,
      control = minpack.lm::nls.lm.control(maxiter = 200)
    ),
    error = function(e) {
      stop(
        "The exponential model could not be fitted to one of the phases (", conditionMessage(e), "). ",
        "Use `cleaning_method = \"local\"`, which needs no model.",
        call. = FALSE
      )
    }
  )

  ## the variance of the fitted value comes from the gradient of the model at each breath
  gradient <- model$m$gradient()
  fit_variance <- rowSums((gradient %*% stats::vcov(model)) * gradient)
  half_width <- stats::qt(stats::pnorm(sd), stats::df.residual(model)) * sqrt(fit_variance + stats::sigma(model)^2)
  fitted <- as.vector(stats::fitted(model))

  data.frame(fitted = fitted, pred_low = fitted - half_width, pred_high = fitted + half_width)
}

#' Bands around a response, from the breaths around each breath
#'
#' For each breath, a line is fitted to the breaths around it (the breath
#' itself is left out). The band is the prediction band of that line at the
#' breath, `sd` standard deviations wide on each side, as for `model_bands()`.
#' No model of the response is needed, so it suits any test.
#'
#' @param time Time in seconds.
#' @param vo2 The oxygen uptake of each breath.
#' @param sd Half the width of the band, in standard deviations.
#' @param window How many breaths make the neighbourhood of a breath (the
#'   breath itself counted).
#'
#' @return a data frame with the columns `fitted`, `pred_low` and `pred_high`
#' @keywords internal
local_bands <- function(time, vo2, sd, window = 31) {
  n <- length(vo2)
  half <- (window - 1) %/% 2
  fitted <- half_width <- rep(NA_real_, n)

  for (i in seq_len(n)) {
    around <- setdiff(max(1, i - half):min(n, i + half), i)
    around <- around[!is.na(vo2[around])]
    ## a line needs a few breaths to be worth anything
    if (length(around) < 5) next

    x <- time[around]
    n_around <- length(around)
    line <- stats::lm.fit(cbind(1, x), vo2[around])
    fitted[i] <- sum(line$coefficients * c(1, time[i]))
    ## the band for a new breath around the line: the scatter of the breaths and the uncertainty of the line there
    leverage <- 1 / n_around + (time[i] - mean(x))^2 / sum((x - mean(x))^2)
    sigma <- sqrt(sum(line$residuals^2) / (n_around - 2))
    half_width[i] <- stats::qt(stats::pnorm(sd), n_around - 2) * sigma * sqrt(1 + leverage)
  }

  data.frame(fitted = fitted, pred_low = fitted - half_width, pred_high = fitted + half_width)
}
