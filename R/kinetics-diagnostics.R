#' Check the fit of a VO2 kinetics analysis
#'
#' Puts together what is needed to judge the fit of [vo2_kinetics()]: the residuals and their runs test, the
#' parameters, the solutions of the different starts, one exponential against two ([kinetics_fit_quality()]) and
#' the analysis without each transition ([kinetics_transitions()]). Print it for a short summary, and plot it with
#' [autoplot()] for panels that each say what to look for; they need a tall plot, about 9 x 10 inches.
#'
#' @param x The result of [vo2_kinetics()].
#'
#' @details
#' * **The fit**: the data that were fitted, and the curve.
#' * **Residuals over time**: the data minus the curve. Stretches on one side of zero mean that the curve misses
#'   the shape of the data: a window that reaches into the slow component, or a phase I that was not left out
#'   (Rossiter et al., 2002; Murgatroyd et al., 2011). The runs test puts a number on it (Motulsky and Ransnas,
#'   1987).
#' * **Normality of the residuals**: the confidence intervals take the fluctuations to be Gaussian, which Lamarra
#'   et al. (1987) found breath-to-breath fluctuations to be.
#' * **One exponential against two**: both fitted to the whole transition. See [kinetics_fit_quality()].
#' * **Where the fit ends**: the time constant against the end of the fitted window, for a mono-exponential with a
#'   time delay at the onset of exercise. When the end of phase II was looked for, the level line and the rising line
#'   that were fitted to it are drawn, and the time constant should be level up to the end that was chosen. Otherwise
#'   it should stay level whatever the end: one that keeps rising suggests a slow component, from a work rate above
#'   the moderate domain (Murgatroyd et al., 2011).
#' * **Each transition alone** (with more than one): the time constant and its interval of each transition, over
#'   the interval of the whole analysis. See [kinetics_transitions()].
#'
#' The residuals are those of the breaths around the curve, averaged in bins of `fit_bin_average` seconds. The
#' runs test takes the residuals as independent of each other. Breath-to-breath fluctuations are (Lamarra et al.,
#' 1987), and so are means of different breaths. The residuals of the fit itself are not when the fitted data were
#' interpolated, because interpolation ties each second to the next: in simulated tests that one exponential
#' described, the runs test rejected 13 to 16% of them on the residuals of the fit, and 1 to 5% on the breaths.
#'
#' @return a `kinetics_diagnostics` object: a list with `fit` (the data points that were fitted and the curve:
#' `time`, `vo2`, `fitted`), `residuals` (one row per bin: `time`, `residual`, `breaths`, `standardized`), `runs`
#' (the runs test), `parameters`, `starts` (the time constant and the residual sum of squares that each start ended
#' at), `models` ([kinetics_fit_quality()]), `curves` (the two models over the whole transition), `transitions`
#' ([kinetics_transitions()]) and `windows` (the time constant for each end of the fitted window, when it applies).
#'
#' @references
#' Lamarra, N., Whipp, B. J., Ward, S. A., & Wasserman, K. (1987). Effect of interbreath fluctuations on
#' characterizing exercise gas exchange kinetics. Journal of Applied Physiology, 62(5), 2003-2012.
#' \doi{10.1152/jappl.1987.62.5.2003}
#'
#' Motulsky, H. J., & Ransnas, L. A. (1987). Fitting curves to data using nonlinear regression: a practical and
#' nonmathematical review. The FASEB Journal, 1(5), 365-374. \doi{10.1096/fasebj.1.5.3315805}
#'
#' Murgatroyd, S. R., Ferguson, C., Ward, S. A., Whipp, B. J., & Rossiter, H. B. (2011). Pulmonary O2 uptake kinetics
#' as a determinant of high-intensity exercise tolerance in humans. Journal of Applied Physiology, 110(6), 1598-1606.
#' \doi{10.1152/japplphysiol.01092.2010}
#'
#' Rossiter, H. B., Ward, S. A., Kowalchuk, J. M., Howe, F. A., Griffiths, J. R., & Whipp, B. J. (2002). Dynamic
#' asymmetry of phosphocreatine concentration and O2 uptake between the on- and off-transients of moderate- and
#' high-intensity exercise in humans. The Journal of Physiology, 541(3), 991-1002. \doi{10.1113/jphysiol.2001.012910}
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
#' diagnostics <- kinetics_diagnostics(results)
#' diagnostics
#' ## draw the panels in a tall window, about 9 x 10 inches
#' if (interactive()) autoplot(diagnostics)
kinetics_diagnostics <- function(x) {
  info <- kinetics_info(x)
  model <- x$model[[1]]
  ## not called `fitted`: inside `tibble()` a name refers to the column that was just made
  points <- x$data_fitted[[1]]
  points <- points[points[[1]] > 0, ]
  residuals <- breath_residuals(clean_breaths(x), model, info$fit_start, info$fit_end, info$fit_bin_average)
  ## a bin of more breaths fluctuates less
  residuals$standardized <- residuals$residual * sqrt(residuals$breaths)
  residuals$standardized <- residuals$standardized / stats::sd(residuals$standardized)

  ## the two models over the whole transition, for the plot
  processed <- x$data_processed[[1]]
  time <- processed[[attr(processed, "time_column")]]
  after_phase_1 <- time >= info$fit_phase_1_length
  curves <- data.frame(time = time[after_phase_1], vo2 = processed[[attr(processed, "vo2_column")]][after_phase_1])
  fits <- whole_transition_fits(x, info)
  for (name in names(fits)) {
    curves[[name]] <- if (is.null(fits[[name]])) {
      NA_real_
    } else {
      as.vector(stats::predict(fits[[name]], newdata = data.frame(t = curves$time)))
    }
  }

  ## the time constant for each end of the fitted window: taken from the analysis when it looked for the end of phase
  ## II, computed here otherwise, so that every analysis shows whether its time constant depends on where the fit ends
  windows <- x$fit_window[[1]]
  searched <- !is.null(windows)
  if (!searched && info$fit_model == "mono" && isTRUE(info$fit_time_delay) && info$protocol_transient == "on") {
    vo2 <- processed[[attr(processed, "vo2_column")]]
    baseline <- x$model_summary[[1]]$estimate[x$model_summary[[1]]$term == "baseline"]
    windows <- tryCatch(
      phase2_windows(time[time > 0], vo2[time > 0], baseline, info$fit_phase_1_length, info$fit_level),
      error = function(e) NULL
    )
    if (!is.null(windows)) windows <- tibble::as_tibble(windows)
  }

  structure(
    list(
      fit = tibble::tibble(time = points[[1]], vo2 = points[[2]], fitted = points$fitted),
      residuals = tibble::as_tibble(residuals),
      runs = runs_test(residuals$residual),
      parameters = x$model_summary[[1]],
      starts = tibble::as_tibble(attr(model, "starts")),
      models = fit_quality(x, info, fits),
      curves = tibble::as_tibble(curves),
      transitions = kinetics_transitions(x),
      windows = windows,
      info = c(info, list(end_searched = searched))
    ),
    class = "kinetics_diagnostics"
  )
}

#' @export
print.kinetics_diagnostics <- function(x, ...) {
  info <- x$info
  n <- nrow(x$transitions)
  tau <- x$parameters[x$parameters$term == "tau", ]
  same <- !is.na(x$starts$deviance) & x$starts$deviance <= min(x$starts$deviance, na.rm = TRUE) * (1 + 1e-4)
  second <- x$models[x$models$model == "bi", ]

  cat(sprintf(
    paste(
      "%s-exponential fitted to %d points from %.0f to %.0f s (%d transition%s);",
      "the data scatter %.3g around the curve.\n"
    ),
    c(mono = "Mono", bi = "Bi", tri = "Tri")[[info$fit_model]], nrow(x$fit), min(x$fit$time),
    max(x$fit$time), n, if (n == 1) "" else "s", stats::sd(x$fit$vo2 - x$fit$fitted)
  ))
  cat(sprintf(
    "Residuals: %d stretches above or below the curve, about %.0f expected from random noise (%s): %s.\n",
    x$runs$runs, x$runs$expected, format_p(x$runs$p_value),
    if (isTRUE(x$runs$p_value < 0.05)) {
      "the curve misses the shape of the data"
    } else {
      "no sign that the curve misses the shape of the data"
    }
  ))
  cat(sprintf(
    "Time constant: %.1f s (%g%% interval %.1f to %.1f s); %d of %d first guesses reached this curve.\n",
    tau$estimate, 100 * info$fit_level, tau$conf_low, tau$conf_high, sum(same), length(same)
  ))
  if (!is.na(second$f_p)) {
    cat(sprintf(
      "Two exponentials against one over the whole transition: F = %.1f, %s; the AIC is lower for %s.\n",
      second$f, format_p(second$f_p), if (second$aic < x$models$aic[x$models$model == "mono"]) "two" else "one"
    ))
  }
  if (n > 1) {
    cat(sprintf(
      "Each transition alone: %s s. Without each in turn: %s s.\n",
      paste(sprintf("%.1f", x$transitions$tau), collapse = ", "),
      paste(sprintf("%.1f", x$transitions$tau_without), collapse = ", ")
    ))
  }
  invisible(x)
}

#' @rdname kinetics_diagnostics
#' @param object The result of [kinetics_diagnostics()].
#' @param ... Not used.
#' @export
autoplot.kinetics_diagnostics <- function(object, ...) {
  colours <- whippr_colours()
  info <- object$info
  residuals <- as.data.frame(object$residuals)
  curves <- as.data.frame(object$curves)
  tau <- object$parameters[object$parameters$term == "tau", ]
  dot <- function(..., colour = colours[["curve"]]) {
    ggplot2::geom_point(..., shape = 21, size = 1.6, stroke = 0.6, colour = colour, fill = colours[["paper"]])
  }
  reference <- function(...) ggplot2::geom_hline(..., colour = colours[["muted"]], linewidth = 0.4, linetype = "22")
  panel <- function(title, subtitle) {
    list(ggplot2::labs(title = title, subtitle = subtitle), theme_whippr(base_size = 10))
  }

  fit <- ggplot2::ggplot(as.data.frame(object$fit), ggplot2::aes(time, vo2)) +
    dot(colour = colours[["muted"]]) +
    ggplot2::geom_line(ggplot2::aes(y = fitted), colour = colours[["curve"]], linewidth = 0.8) +
    ggplot2::labs(x = "Time (s)", y = NULL) +
    panel("The fit", "Dots scatter evenly around the curve")

  over_time <- ggplot2::ggplot(residuals, ggplot2::aes(time, residual)) +
    reference(yintercept = 0) +
    dot() +
    ggplot2::labs(x = "Time (s)", y = "Residual of the breaths, in bins") +
    panel(
      "Residuals over time",
      sprintf("%d runs, %.0f expected. No stretches on one side of zero", object$runs$runs, object$runs$expected)
    )

  quantiles <- stats::qqnorm(residuals$standardized, plot.it = FALSE)
  normal <- ggplot2::ggplot(data.frame(x = quantiles$x, y = quantiles$y), ggplot2::aes(x, y)) +
    ggplot2::geom_abline(intercept = 0, slope = 1, colour = colours[["muted"]], linewidth = 0.4, linetype = "22") +
    dot() +
    ggplot2::labs(x = "Theoretical quantiles", y = "Standardized residuals") +
    panel("Normality of the residuals", "Dots on the line: Gaussian fluctuations, as the intervals assume")

  ## the two curves named where they end
  ends <- curves[nrow(curves), ]
  models <- ggplot2::ggplot(curves, ggplot2::aes(time, vo2)) +
    dot(colour = colours[["faint"]]) +
    ggplot2::geom_line(ggplot2::aes(y = bi), colour = colours[["second"]], linewidth = 0.8, na.rm = TRUE) +
    ggplot2::geom_line(ggplot2::aes(y = mono), colour = colours[["curve"]], linewidth = 0.8, na.rm = TRUE) +
    ggplot2::annotate(
      "text", x = ends$time, y = c(ends$mono, ends$bi), label = c("one", "two"), hjust = -0.2,
      vjust = ifelse(c(ends$mono, ends$bi) >= max(ends$mono, ends$bi, na.rm = TRUE), -0.3, 1.3), size = 3,
      colour = colours[["ink"]], na.rm = TRUE
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.03, 0.12))) +
    ggplot2::labs(x = "Time (s)", y = NULL) +
    panel("One exponential against two", "Curves that part: one exponential is not enough")

  windows <- if (!is.null(object$windows)) {
    ggplot2::ggplot(as.data.frame(object$windows), ggplot2::aes(end, tau)) +
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = tau - tau_interval, ymax = tau + tau_interval), fill = colours[["faint"]], alpha = 0.35
      ) +
      ggplot2::geom_line(colour = colours[["curve"]], linewidth = 0.7) +
      ggplot2::geom_vline(xintercept = info$fit_end, colour = colours[["accent"]], linewidth = 0.6, linetype = "22") +
      (if (isTRUE(info$end_searched)) hinge_line(object$windows, colours)) +
      ggplot2::labs(x = "End of the fitted window (s)", y = "Time constant (s)") +
      if (isTRUE(info$end_searched)) {
        panel("The end of phase II", "Green, the level line and the rising line fitted to it; dashed, the end used")
      } else {
        panel("Where the fit ends", "Level whatever the end; a rise suggests a slow component")
      }
  }

  transitions <- as.data.frame(object$transitions)
  alone <- if (nrow(transitions) > 1) {
    ggplot2::ggplot(transitions, ggplot2::aes(tau, factor(transition))) +
      ggplot2::annotate(
        "rect", xmin = tau$conf_low, xmax = tau$conf_high, ymin = -Inf, ymax = Inf, fill = colours[["faint"]],
        alpha = 0.35
      ) +
      ggplot2::geom_vline(xintercept = tau$estimate, colour = colours[["muted"]], linewidth = 0.4, linetype = "22") +
      ggplot2::geom_segment(
        ggplot2::aes(x = tau - tau_interval, xend = tau + tau_interval, yend = factor(transition)),
        colour = colours[["curve"]], linewidth = 0.6, na.rm = TRUE
      ) +
      dot(na.rm = TRUE) +
      ggplot2::labs(x = "Time constant (s)", y = "Transition") +
      panel("Each transition alone", "Bars that reach the band of the whole analysis")
  }

  wrap_in_pairs(Filter(Negate(is.null), list(fit, over_time, normal, models, windows, alone)))
}
