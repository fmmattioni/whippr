#' Check a VO2 kinetics analysis
#'
#' Runs a set of checks on the result of [vo2_kinetics()], so that problems that are easy to miss in a table of
#' numbers are flagged. None of them changes the analysis: each one says what was found and what can be done.
#'
#' @param x The result of [vo2_kinetics()].
#'
#' @details
#' * **Transitions** (moderate domain): the time constant of one or two transitions differed by about 8 seconds
#'   from one day to the next, and by about 5 seconds with three or more (Spencer et al., 2011).
#' * **Time constant**: its confidence interval, against the 5 seconds that Benson et al. (2017) propose as the
#'   smallest difference that matters.
#' * **Bins**: bins shorter than the time between breaths repeat information, which makes the interval too narrow
#'   (Francescato et al., 2015; Benson et al., 2017).
#' * **Residuals**: a runs test. A run is a stretch of residuals on the same side of the curve. When the curve
#'   misses the shape of the data, the residuals stay on one side for long stretches, so there are fewer runs than
#'   random noise gives (Motulsky and Ransnas, 1987). It is run on the breaths, see `Details` of
#'   [kinetics_diagnostics()].
#' * **Fit window** (moderate domain and recovery): the data that were fitted should reach the steady state,
#'   `time_to_steady_state` in `model_derived`: four time constants after the time delay for one exponential (Bell et
#'   al., 2001).
#' * **Slow component**: in the moderate domain, whether a second exponential describes the transition better
#'   than one (the F test of Bell et al., 2001, see [kinetics_fit_quality()]). In the heavy and severe domains,
#'   whether a slow component was found at all.
#' * **Starts**: the fit is started from several first guesses of the parameters. When they do not all reach the
#'   same curve, the one reported is the best that was found (Bell et al., 2001).
#' * **Single transitions**: whether one transition differs from the others, from the flags of
#'   [kinetics_transitions()].
#' * **Prior exercise** (heavy and severe domains): heavy exercise changed the response to the next bout after 10
#'   to 45 minutes of rest, and no longer after 60 (Burnley et al., 2006), so bouts less than 60 minutes apart are
#'   not repeats. The time is
#'   counted from the end of `protocol_transition_length`: when the bout went on after it, the rest was shorter.
#'   With several files, only the bouts of the same file are compared: the time between two files is not known,
#'   and a note says so when every bout is in its own file.
#'
#' @return a [tibble][tibble::tibble-package] with one row per check: `check`, `status` (`"ok"`, `"note"` or
#' `"warning"`) and `details`. It prints as a checklist.
#'
#' @references
#' Bell, C., Paterson, D. H., Kowalchuk, J. M., Padilla, J., & Cunningham, D. A. (2001). A comparison of modelling
#' techniques used to characterise oxygen uptake kinetics during the on-transient of exercise. Experimental
#' Physiology, 86(5), 667-676. \doi{10.1113/eph8602150}
#'
#' Benson, A. P., Bowen, T. S., Ferguson, C., Murgatroyd, S. R., & Rossiter, H. B. (2017). Data collection, handling,
#' and fitting strategies to optimize accuracy and precision of oxygen uptake kinetics estimation from
#' breath-by-breath measurements. Journal of Applied Physiology, 123(1), 227-242.
#' \doi{10.1152/japplphysiol.00988.2016}
#'
#' Burnley, M., Doust, J. H., & Jones, A. M. (2006). Time required for the restoration of normal heavy exercise VO2
#' kinetics following prior heavy exercise. Journal of Applied Physiology, 101(5), 1320-1327.
#' \doi{10.1152/japplphysiol.00475.2006}
#'
#' Francescato, M. P., Cettolo, V., & Bellio, R. (2015). Interpreting the confidence intervals of model parameters of
#' breath-by-breath pulmonary O2 uptake. Experimental Physiology, 100(4), 475. \doi{10.1113/EP085043}
#'
#' Motulsky, H. J., & Ransnas, L. A. (1987). Fitting curves to data using nonlinear regression: a practical and
#' nonmathematical review. The FASEB Journal, 1(5), 365-374. \doi{10.1096/fasebj.1.5.3315805}
#'
#' Spencer, M. D., Murias, J. M., Lamb, H. P., Kowalchuk, J. M., & Paterson, D. H. (2011). Are the parameters of VO2,
#' heart rate and muscle deoxygenation kinetics affected by serial moderate-intensity exercise transitions in a single
#' day? European Journal of Applied Physiology, 111(4), 591-600. \doi{10.1007/s00421-010-1653-x}
#'
#' @export
#'
#' @examples
#' df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
#' results <- vo2_kinetics(
#'   .data = df,
#'   intensity_domain = "moderate",
#'   protocol_onsets = c(360, 1080, 1800),
#'   protocol_baseline_length = 360,
#'   protocol_transition_length = 360,
#'   cleaning_baseline_fit = c("linear", "exponential", "exponential"),
#'   verbose = FALSE
#' )
#' kinetics_checks(results)
kinetics_checks <- function(x) {
  info <- kinetics_info(x)
  fit <- x$model_summary[[1]]
  tau <- fit[fit$term == "tau", ]
  tau_interval <- (tau$conf_high - tau$conf_low) / 2
  n <- length(info$protocol_onsets)
  moderate <- info$intensity_domain == "moderate"
  onset <- info$protocol_transient == "on"
  check <- function(name, ok, problem, status = "note", fine = "") {
    data.frame(check = name, status = if (ok) "ok" else status, details = if (ok) fine else problem)
  }

  runs <- runs_test(breath_residuals(
    clean_breaths(x), x$model[[1]], info$fit_start, info$fit_end, info$fit_bin_average
  )$residual)
  derived <- x$model_derived[[1]]
  steady_state <- derived$estimate[derived$term == "time_to_steady_state"]
  same <- reached_best(attr(x$model[[1]], "starts"))
  transitions <- kinetics_transitions(x)
  flagged <- transitions[transitions$flags != "", ]

  out <- rbind(
    check(
      "Transitions", n >= 3 || !moderate,
      sprintf(
        paste(
          "%d transition%s: the time constant differed by about 8 s between days with one or two transitions,",
          "and by about 5 s with three or more (Spencer et al., 2011)."
        ),
        n, if (n == 1) "" else "s"
      ),
      fine = sprintf("%d transition%s.", n, if (n == 1) "" else "s")
    ),
    check(
      "Time constant", isTRUE(tau_interval <= 5),
      sprintf(
        paste(
          "%.1f s, known to within %.1f s either way: wider than the 5 s taken as the smallest difference that",
          "matters (Benson et al., 2017). `transitions_needed()` shows what more transitions would give."
        ),
        tau$estimate, tau_interval
      ),
      fine = sprintf(
        "%.1f s, known to within %.1f s either way (%g%% interval %.1f to %.1f s).", tau$estimate, tau_interval,
        100 * info$fit_level, tau$conf_low, tau$conf_high
      )
    ),
    if (info$fit_data == "bins") {
      ## each transition is interpolated on its own, so it is the breaths of one transition that count
      data <- x$data_outliers[[1]]
      between_breaths <- mean(tapply(
        data[[attr(data, "time_column")]], data$transition, function(time) diff(range(time)) / (length(time) - 1)
      ))
      check(
        "Bins", info$fit_bin_average >= between_breaths,
        sprintf(
          paste(
            "The %g-s bins are shorter than the %.1f s between breaths: they repeat information, so the interval",
            "of the time constant is too narrow. Use longer bins or `fit_data = \"breaths\"`."
          ),
          info$fit_bin_average, between_breaths
        ),
        fine = sprintf(
          "The %g-s bins are longer than the %.1f s between breaths, so bins do not repeat the same breath.",
          info$fit_bin_average, between_breaths
        )
      )
    },
    check(
      "Residuals", !isTRUE(runs$p_value < 0.05),
      sprintf(
        paste(
          "The residuals stay above or below the curve for long stretches: %d stretches where random noise would",
          "give about %.0f (%s). The curve misses part of the shape of the data. See `kinetics_diagnostics()`."
        ),
        runs$runs, runs$expected, format_p(runs$p_value)
      ),
      status = "warning",
      fine = sprintf(
        paste(
          "The residuals cross the curve about as often as random noise would: %d stretches above or below it,",
          "about %.0f expected (%s). The curve follows the shape of the data."
        ),
        runs$runs, runs$expected, format_p(runs$p_value)
      )
    ),
    if (moderate || !onset) {
      check(
        "Fit window", info$fit_end >= steady_state,
        sprintf(
          paste(
            "The fit ends at %.0f s, before the steady state (%.0f s, when the model has covered 98%% of its",
            "change): the amplitude rests on where the curve is heading. Give a longer `fit_transition_length`."
          ),
          info$fit_end, steady_state
        ),
        fine = sprintf("The fit ends at %.0f s, after the steady state (%.0f s).", info$fit_end, steady_state)
      )
    },
    if (onset) slow_component_check(x, info, check),
    check(
      "Starts", all(same),
      sprintf(
        paste(
          "The fit was started from %d different first guesses and %d of them reached the curve that is reported,",
          "the best that was found (Bell et al., 2001)."
        ),
        length(same), sum(same)
      ),
      fine = sprintf(
        "The fit was started from %d different first guesses and all reached the same curve.", length(same)
      )
    ),
    check(
      "Single transitions", nrow(flagged) == 0,
      paste0(
        paste0("Transition ", flagged$transition, " ", flagged$flags, collapse = "; "),
        ". See `kinetics_transitions()`."
      ),
      fine = if (n == 1) {
        "One transition, so there is nothing to compare."
      } else {
        paste(
          "The transitions are alike: none has another baseline, a drifting baseline, another time constant, or",
          "much more noise than the others."
        )
      }
    ),
    if (!moderate && onset && n > 1) {
      ## from the end of one transition, as it was analysed, to the start of the next
      rest <- (diff(info$protocol_onsets) - info$protocol_transition_length) / 60
      ## the time between two files is not known
      same_file <- diff(info$protocol_files) == 0
      soon <- which(same_file & rest < 60) + 1
      if (!any(same_file)) {
        check(
          "Prior exercise", FALSE,
          paste(
            "Each transition is in its own file, so the rest between them is not known: heavy exercise changed the",
            "response to the next bout for up to 45 min, not after 60 (Burnley et al., 2006)."
          )
        )
      } else {
        check(
          "Prior exercise", length(soon) == 0,
          sprintf(
            paste(
              "Transition %s started %s min after the end of the transition before: heavy exercise changed the",
              "response to the next bout for up to 45 min, not after 60 (Burnley et al., 2006), so these are not",
              "repeats."
            ),
            paste(soon, collapse = ", "), paste(round(rest[soon - 1]), collapse = ", ")
          ),
          status = "warning",
          fine = paste0(
            "At least 60 min from the end of each transition to the next", if (all(same_file)) "." else " of its file."
          )
        )
      }
    }
  )

  out <- tibble::as_tibble(out)
  class(out) <- c("whippr_checks", class(out))
  out
}

## Whether the transition has a slow component where none is expected, or none where one is
slow_component_check <- function(x, info, check) {
  if (info$intensity_domain == "moderate") {
    models <- kinetics_fit_quality(x)
    second <- models[models$model == "bi", ]
    return(check(
      "Slow component", !isTRUE(second$f_p < 0.05),
      sprintf(
        paste(
          "A second exponential describes the whole transition better than one (F = %.1f, %s): there may be a",
          "slow component, so the work rate may be above the moderate domain. See `kinetics_fit_quality()`."
        ),
        second$f, format_p(second$f_p)
      ),
      status = "warning",
      fine = "No slow component: one exponential describes the whole transition as well as two."
    ))
  }

  windows <- x$fit_window[[1]]
  derived <- x$model_derived[[1]]
  found <- if (is.null(windows)) {
    derived$estimate[derived$term %in% c("slow_component", "slow_component_model")][1] > 0
  } else {
    !is.na(phase2_end(windows))
  }
  check(
    "Slow component", found,
    "No slow component was found: the work rate may be in the moderate domain.",
    fine = "A slow component was found."
  )
}

## The starts of `fit_exponential()` that reached the curve that is reported: its residual sum of squares, to a hair
reached_best <- function(starts) {
  !is.na(starts$deviance) & starts$deviance <= min(starts$deviance, na.rm = TRUE) * (1 + 1e-4)
}

#' @export
print.whippr_checks <- function(x, ...) {
  if (!all(c("check", "status", "details") %in% names(x))) return(NextMethod())
  symbols <- if (l10n_info()[["UTF-8"]]) {
    c(ok = "\u2714", note = "\u2139", warning = "\u26a0")
  } else {
    c(ok = "v", note = "i", warning = "!")
  }
  counts <- table(factor(x$status, names(symbols)))
  cat(sprintf(
    "%d check%s: %d passed, %d note%s, %d warning%s\n", nrow(x), if (nrow(x) == 1) "" else "s", counts[["ok"]],
    counts[["note"]], if (counts[["note"]] == 1) "" else "s", counts[["warning"]],
    if (counts[["warning"]] == 1) "" else "s"
  ))
  cat(sprintf("%s %s  %s\n", symbols[x$status], formatC(x$check, width = -max(nchar(x$check))), x$details), sep = "")
  invisible(x)
}

#' One exponential against two
#'
#' Fits one exponential and two exponentials to the same data, the breaths of the whole transition after phase I,
#' and compares them. A second exponential always follows the data more closely, so the question is whether it
#' does so by more than its extra parameters explain.
#'
#' @param x The result of [vo2_kinetics()].
#'
#' @details
#' The F test is the one of Motulsky and Ransnas (1987), used for VO2 kinetics by Bell et al. (2001):
#' \deqn{F = \frac{(SS_1 - SS_2) / (df_1 - df_2)}{SS_2 / df_2}}{F = ((SS1 - SS2) / (df1 - df2)) / (SS2 / df2)}
#' where `SS` is the residual sum of squares and `df` the degrees of freedom of the model with one (1) and two (2)
#' exponentials. The AIC, lower for the better model, was used by Keir et al. (2016).
#'
#' Both take the data points as independent of each other. Breaths are (Lamarra et al., 1987); the bins of an
#' interpolated response are not. The two models are therefore fitted to the breaths of all the transitions,
#' whatever `fit_data` was, from the end of phase I to the end of the transition. Where phase II was fitted on its
#' own, its fit is not one of the two rows.
#'
#' @return a [tibble][tibble::tibble-package] with one row per model: `model`, `n_points` (breaths), `parameters`,
#' `residual_sd` (the scatter of the breaths around the curve), `aic`, `runs_p` (the runs test of the residuals,
#' see [kinetics_checks()]), and for the two exponentials the F test against one (`f`, `f_p`).
#'
#' @references
#' Bell, C., Paterson, D. H., Kowalchuk, J. M., Padilla, J., & Cunningham, D. A. (2001). A comparison of modelling
#' techniques used to characterise oxygen uptake kinetics during the on-transient of exercise. Experimental
#' Physiology, 86(5), 667-676. \doi{10.1113/eph8602150}
#'
#' Keir, D. A., Benson, A. P., Love, L. K., Robertson, T. C., Rossiter, H. B., & Kowalchuk, J. M. (2016). Influence of
#' muscle metabolic heterogeneity in determining the VO2p kinetic response to ramp-incremental exercise. Journal of
#' Applied Physiology, 120(5), 503-513. \doi{10.1152/japplphysiol.00804.2015}
#'
#' Lamarra, N., Whipp, B. J., Ward, S. A., & Wasserman, K. (1987). Effect of interbreath fluctuations on
#' characterizing exercise gas exchange kinetics. Journal of Applied Physiology, 62(5), 2003-2012.
#' \doi{10.1152/jappl.1987.62.5.2003}
#'
#' Motulsky, H. J., & Ransnas, L. A. (1987). Fitting curves to data using nonlinear regression: a practical and
#' nonmathematical review. The FASEB Journal, 1(5), 365-374. \doi{10.1096/fasebj.1.5.3315805}
#'
#' @export
#'
#' @examples
#' df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
#' results <- vo2_kinetics(
#'   .data = df,
#'   intensity_domain = "moderate",
#'   protocol_onsets = c(360, 1080, 1800),
#'   protocol_baseline_length = 360,
#'   protocol_transition_length = 360,
#'   cleaning_baseline_fit = c("linear", "exponential", "exponential"),
#'   verbose = FALSE
#' )
#' kinetics_fit_quality(results)
kinetics_fit_quality <- function(x) {
  info <- kinetics_info(x)
  fit_quality(x, info, whole_transition_fits(x, info))
}

fit_quality <- function(x, info, fits) {
  breaths <- clean_breaths(x)

  rows <- lapply(names(fits), function(model) {
    fit <- fits[[model]]
    if (is.null(fit)) {
      return(data.frame(
        model = model, n_points = NA_integer_, parameters = NA_integer_, residual_sd = NA_real_, aic = NA_real_,
        runs_p = NA_real_, f = NA_real_, f_p = NA_real_
      ))
    }
    residuals <- breath_residuals(breaths, fit, info$fit_phase_1_length, Inf, info$fit_bin_average)
    data.frame(
      model = model, n_points = length(stats::residuals(fit)), parameters = length(stats::coef(fit)),
      residual_sd = stats::sigma(fit), aic = stats::AIC(fit), runs_p = runs_test(residuals$residual)$p_value,
      f = NA_real_, f_p = NA_real_
    )
  })
  out <- do.call(rbind, rows)

  if (!is.null(fits$mono) && !is.null(fits$bi)) {
    test <- f_test(fits$mono, fits$bi)
    out$f[2] <- test[["f"]]
    out$f_p[2] <- test[["p"]]
  }

  tibble::as_tibble(out)
}

## The F test of two exponentials against one (Motulsky and Ransnas, 1987)
f_test <- function(mono, bi) {
  ss <- c(stats::deviance(mono), stats::deviance(bi))
  df <- c(stats::df.residual(mono), stats::df.residual(bi))
  ## a second exponential that adds nothing can end a hair above the first
  f <- max(0, ((ss[1] - ss[2]) / (df[1] - df[2])) / (ss[2] / df[2]))
  c(f = f, p = stats::pf(f, df[1] - df[2], df[2], lower.tail = FALSE))
}

## One and two exponentials fitted to the same data: the breaths of the whole transition after phase I
whole_transition_fits <- function(x, info) {
  breaths <- clean_breaths(x)
  breaths <- breaths[breaths$time >= info$fit_phase_1_length, ]
  baseline <- x$model_summary[[1]]$estimate[1]

  lapply(c(mono = "mono", bi = "bi"), function(model) {
    tryCatch(
      fit_exponential(breaths$time, breaths$vo2, baseline, model, info$protocol_transient),
      error = function(e) NULL
    )
  })
}

## The breaths that were kept and have a VO2, with their time from the onset, in the order of time
clean_breaths <- function(x) {
  data <- x$data_outliers[[1]]
  breaths <- data.frame(time = data[[attr(data, "time_column")]], vo2 = data[[attr(data, "vo2_column")]])
  breaths <- breaths[kept_rows(data) & !is.na(breaths$vo2), ]
  breaths[order(breaths$time), ]
}

#' The residuals of the breaths around a fitted curve, averaged in bins
#'
#' Breath-to-breath fluctuations are independent of each other (Lamarra et al., 1987) and no breath is in two
#' bins, so these residuals are independent too. The bins are those of `process_data()`: with 5-s bins, the breaths
#' after 0 s and up to 5 s are in one bin. The residuals of a fit to an interpolated response are not:
#' interpolation ties each second to the next.
#'
#' @param breaths The result of `clean_breaths()`.
#' @param model A `nls` object from `fit_exponential()`.
#' @param from,to The time window, in seconds from the onset.
#' @param width The length of the bins, in seconds.
#'
#' @return a data frame with the mean `time`, the mean `residual` and the number of `breaths` of each bin
#' @keywords internal
breath_residuals <- function(breaths, model, from, to, width) {
  breaths <- breaths[breaths$time >= from & breaths$time <= to, ]
  residual <- breaths$vo2 - as.vector(stats::predict(model, newdata = data.frame(t = breaths$time)))
  bin <- ceiling(breaths$time / width)

  data.frame(
    time = as.vector(tapply(breaths$time, bin, mean)),
    residual = as.vector(tapply(residual, bin, mean)),
    breaths = as.vector(table(bin))
  )
}

#' The quality of each transition
#'
#' Describes each transition of a [vo2_kinetics()] analysis: its baseline, its fluctuations, its time constant
#' when it is analysed alone, and what the analysis gives without it.
#'
#' @param x The result of [vo2_kinetics()].
#'
#' @details
#' No rule has been published for leaving a transition out, so none is left out for you. The `flags` column says
#' what stands out, and the choice is yours: to analyse without a transition, leave its onset out of
#' `protocol_onsets`, and say so when you report the result.
#'
#' The flags:
#'
#' * `"has another baseline"`: its baseline is away from the median baseline of the transitions, by more than
#'   the breath-to-breath fluctuations explain and by more than 10% of the amplitude. The time constant is longer
#'   when exercise starts from a higher metabolic rate (Brittain et al., 2001; Bowen et al., 2011), so transitions
#'   from different baselines are not repeats of each other.
#' * `"has a drifting baseline"`: VO2 rises or falls over the baseline, by more than the fluctuations explain
#'   (p < 0.01) and by more than 10% of the amplitude over the baseline that is used. VO2 may not have recovered
#'   from the bout before.
#' * `"has another time constant"`: its own time constant is away from the median of the transitions by more
#'   than its confidence interval explains. The difference between two transitions is `sqrt(2)` times as uncertain
#'   as one of them, so the flag comes up beyond `sqrt(2)` times half the width of the interval.
#' * `"adds noise"`: its breaths fluctuate so much more than those of the other transitions that the average is
#'   noisier with it than without it. Averaging `n` transitions divides the variance of the fluctuations by `n`
#'   when they fluctuate alike (Lamarra et al., 1987); a transition adds more than it takes away when its variance
#'   is above `(2n - 1) / (n - 1)` times the mean variance of the others. The fluctuations do differ from one
#'   trial to the next in the same participant (Keir et al., 2014).
#'
#' The 10% in the first two flags is a choice of this package: no cut-off has been published. The flags are
#' prompts to look at a transition, and they also come up by chance: in simulated tests of three to six
#' transitions that were all alike, `"has another time constant"` came up in 7 to 12% of the tests, a baseline
#' flag in 2 to 5%, and `"adds noise"` in none.
#'
#' @return a [tibble][tibble::tibble-package] with one row per transition: `transition`, `file` (which file it is
#' in, when the data came from several files), `onset` (in seconds, in the time of its file), `breaths`,
#' `outliers` (the breaths left out), `baseline` and `baseline_slope` (per minute) over the baseline
#' that is used in the fit, `noise_sd` (the standard deviation of the breaths around the response, after the
#' onset), `amplitude_to_noise` (the amplitude of the analysis over `noise_sd`), `tau` and `tau_interval` (the
#' time constant of this transition alone, and half the width of its confidence interval), `tau_without` and
#' `tau_interval_without` (the same when the analysis is repeated without this transition) and `flags`. The
#' transitions are fitted over the window of the whole analysis.
#'
#' @references
#' Bowen, T. S., Murgatroyd, S. R., Cannon, D. T., Cuff, T. J., Lainey, A. F., Marjerrison, A. D., Spencer, M. D.,
#' Benson, A. P., Paterson, D. H., Kowalchuk, J. M., & Rossiter, H. B. (2011). A raised metabolic rate slows pulmonary
#' O2 uptake kinetics on transition to moderate-intensity exercise in humans independently of work rate. Experimental
#' Physiology, 96(10), 1049-1061. \doi{10.1113/expphysiol.2011.058321}
#'
#' Brittain, C. J., Rossiter, H. B., Kowalchuk, J. M., & Whipp, B. J. (2001). Effect of prior metabolic rate on the
#' kinetics of oxygen uptake during moderate-intensity exercise. European Journal of Applied Physiology, 86(2),
#' 125-134. \doi{10.1007/s004210100514}
#'
#' Keir, D. A., Murias, J. M., Paterson, D. H., & Kowalchuk, J. M. (2014). Breath-by-breath pulmonary O2 uptake
#' kinetics: effect of data processing on confidence in estimating model parameters. Experimental Physiology, 99(11),
#' 1511-1522. \doi{10.1113/expphysiol.2014.080812}
#'
#' Lamarra, N., Whipp, B. J., Ward, S. A., & Wasserman, K. (1987). Effect of interbreath fluctuations on
#' characterizing exercise gas exchange kinetics. Journal of Applied Physiology, 62(5), 2003-2012.
#' \doi{10.1152/jappl.1987.62.5.2003}
#'
#' @export
#'
#' @examples
#' df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
#' results <- vo2_kinetics(
#'   .data = df,
#'   intensity_domain = "moderate",
#'   protocol_onsets = c(360, 1080, 1800),
#'   protocol_baseline_length = 360,
#'   protocol_transition_length = 360,
#'   cleaning_baseline_fit = c("linear", "exponential", "exponential"),
#'   verbose = FALSE
#' )
#' kinetics_transitions(results)
kinetics_transitions <- function(x) {
  info <- kinetics_info(x)
  data <- x$data_outliers[[1]]
  time <- data[[attr(data, "time_column")]]
  vo2 <- data[[attr(data, "vo2_column")]]
  fit <- x$model_summary[[1]]
  amplitude <- abs(fit$estimate[fit$term == "Amp"])
  kept <- kept_rows(data) & !is.na(vo2)
  names <- unique(data$transition)
  n <- length(names)
  ## the time constant and half the width of its interval, of the analysis of some of the transitions
  tau_of <- function(keep) {
    refitted <- if (n > 1) refit(x, info, keep) else fit
    if (is.null(refitted)) return(c(NA_real_, NA_real_))
    tau <- refitted[refitted$term == "tau", ]
    c(tau$estimate, (tau$conf_high - tau$conf_low) / 2)
  }

  rows <- lapply(names, function(name) {
    this <- data$transition == name
    rest <- this & kept & time >= -info$fit_baseline_length & time <= 0
    slope <- if (sum(rest) > 2) {
      summary(stats::lm(vo2[rest] ~ time[rest]))$coefficients[2, ]
    } else {
      c(Estimate = NA_real_, `Pr(>|t|)` = NA_real_)
    }
    alone <- tau_of(data$transition == name)
    without <- if (n > 1) tau_of(data$transition != name) else c(NA_real_, NA_real_)

    data.frame(
      breaths = sum(this),
      outliers = sum(this & !kept_rows(data)),
      baseline = mean(vo2[rest]),
      baseline_se = stats::sd(vo2[rest]) / sqrt(sum(rest)),
      baseline_slope = 60 * slope[["Estimate"]],
      slope_p = slope[["Pr(>|t|)"]],
      noise_sd = stats::sd(data$residual[this & kept & time > 0]),
      tau = alone[1],
      tau_interval = alone[2],
      tau_without = without[1],
      tau_interval_without = without[2]
    )
  })
  out <- do.call(rbind, rows)

  ## shortcut: 10% of the amplitude is a judgement call, no cut-off has been published
  matters <- 0.1 * amplitude
  flags <- cbind(
    ## against the median, which one odd transition does not move
    "has another baseline" = abs(out$baseline - stats::median(out$baseline)) > pmax(3 * out$baseline_se, matters),
    "has a drifting baseline" = out$slope_p < 0.01 & abs(out$baseline_slope) * info$fit_baseline_length / 60 > matters,
    "has another time constant" = abs(out$tau - stats::median(out$tau, na.rm = TRUE)) > sqrt(2) * out$tau_interval,
    ## the variance of the mean of n transitions is sum(variance) / n^2: it falls without a transition whose
    ## variance is above (2n - 1) / (n - 1) times the mean variance of the others
    "adds noise" = n > 1 & out$noise_sd^2 > (2 * n - 1) / (n - 1) * (sum(out$noise_sd^2) - out$noise_sd^2) / (n - 1)
  )
  flags[is.na(flags)] <- FALSE

  transitions <- tibble::tibble(
    transition = seq_len(n),
    onset = info$protocol_onsets,
    breaths = out$breaths,
    outliers = out$outliers,
    baseline = out$baseline,
    baseline_slope = out$baseline_slope,
    noise_sd = out$noise_sd,
    amplitude_to_noise = amplitude / out$noise_sd,
    tau = out$tau,
    tau_interval = out$tau_interval,
    tau_without = out$tau_without,
    tau_interval_without = out$tau_interval_without,
    flags = apply(flags, 1, function(flag) paste(colnames(flags)[flag], collapse = ", "))
  )
  ## with several files, which file each transition is in
  if (any(info$protocol_files != 1)) {
    transitions <- tibble::add_column(transitions, file = info$protocol_files, .after = "transition")
  }
  transitions
}

## The parameters of the analysis repeated on some of the transitions, over the same window
refit <- function(x, info, keep) {
  data <- x$data_outliers[[1]]
  ## only the time and the response are processed
  columns <- c(attr(data, "time_column"), attr(data, "vo2_column"), "transition", "outlier")
  processed <- process_data(data[keep, columns], info$fit_bin_average, info$fit_data)
  time <- processed[[1]]
  vo2 <- processed[[2]]
  in_fit <- is_fitted(time, info$fit_start, info$fit_end)

  tryCatch(
    fit_summary(
      fit_exponential(
        time[in_fit], vo2[in_fit], mean(vo2[is_baseline(time, info$fit_baseline_length)]),
        info$fit_model, info$protocol_transient, info$fit_time_delay
      ),
      info$fit_level
    ),
    error = function(e) NULL
  )
}

#' The runs test
#'
#' A run is a series of consecutive residuals of the same sign. A curve that misses the shape of the data leaves
#' fewer runs than chance gives (Motulsky and Ransnas, 1987). The probability comes from the normal approximation
#' to the number of runs (Wald and Wolfowitz, 1940).
#'
#' @param residuals The residuals, in the order of the data.
#'
#' @return a list with the number of `runs`, the number `expected` by chance, and the probability of so few runs
#'   or fewer (`p_value`, missing when all the residuals are on one side)
#' @keywords internal
runs_test <- function(residuals) {
  above <- residuals[residuals != 0] > 0
  n1 <- sum(above)
  n2 <- sum(!above)
  runs <- 1 + sum(diff(above) != 0)
  expected <- 2 * n1 * n2 / (n1 + n2) + 1
  variance <- 2 * n1 * n2 * (2 * n1 * n2 - n1 - n2) / ((n1 + n2)^2 * (n1 + n2 - 1))

  ## with every residual on one side there is nothing to count
  p <- if (n1 == 0 || n2 == 0) NA_real_ else stats::pnorm((runs - expected) / sqrt(variance))
  list(runs = runs, expected = expected, p_value = p)
}

format_p <- function(p) if (is.na(p)) "no p-value" else if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)

kinetics_info <- function(x) {
  info <- attr(x, "kinetics")
  if (is.null(info) || !"data_outliers" %in% names(x)) {
    stop("`x` must be the result of `vo2_kinetics()`, as it was returned.", call. = FALSE)
  }
  info
}
