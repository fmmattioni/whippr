#' Plot a VO2 kinetics analysis
#'
#' The plot is drawn when it is asked for, in the style set at that time (see [theme_whippr()]).
#'
#' * `type = "fit"` (the default): the fitted model over the data, with the residuals under it.
#' * `type = "outliers"`: each transition with the breaths flagged as outliers (the result of [vo2_kinetics()]).
#' * `type = "window"`: the fits over windows of growing length, when the end of phase II was looked for
#'   (`fit_transition_length = "auto"`). See `?vo2_kinetics`.
#' * `type = "derived"`: each value of `model_derived` on the data, one panel each:
#'
#'   * **Mean response time**: the model at the mean response time, TD + \eqn{\tau} for one exponential, where it has
#'     covered 63% of its rise.
#'   * **Time to steady state**: the model where it has covered 98% of its rise, TD + 4\eqn{\tau} for one
#'     exponential, and the level it is heading to.
#'   * **O2 deficit** (moderate domain): the area between the step in what the work needs and the data, from the
#'     onset to the end of the fit.
#'   * **Gain** (with `protocol_work_rates`): the rise to the level of phase II per watt of the step, against the 10
#'     mL/min per W that moderate cycling costs (Rossiter, 2011) when VO2 is in mL/min. In the heavy and severe
#'     domains, also the gain at the end of exercise, with the slow component.
#'   * **Slow component** (heavy and severe domains): VO2 at the end of exercise above the level of phase II.
#'
#' @param object The result of [vo2_kinetics()] or [perform_kinetics()].
#' @param type `"fit"`, `"derived"`, `"outliers"` or `"window"`.
#' @param ... Not used.
#'
#' @references
#' Rossiter, H. B. (2011). Exercise: kinetic considerations for gas exchange. Comprehensive Physiology, 1(1), 203-244.
#' \doi{10.1002/cphy.c090010}
#'
#' @return a `patchwork` object.
#' @export
#'
#' @examples
#' df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
#' kinetics <- vo2_kinetics(
#'   df,
#'   intensity_domain = "moderate",
#'   protocol_onsets = c(360, 1080, 1800),
#'   protocol_baseline_length = 360,
#'   protocol_transition_length = 360,
#'   cleaning_baseline_fit = c("linear", "exponential", "exponential"),
#'   verbose = FALSE
#' )
#' if (interactive()) autoplot(kinetics, type = "derived")
autoplot.whippr_kinetics <- function(object, type = c("fit", "derived", "outliers", "window"), ...) {
  type <- match.arg(type)
  settings <- attr(object, "kinetics")
  if (type == "fit") return(plot_kinetics(object))
  if (type == "outliers") {
    if (!"data_outliers" %in% names(object)) {
      stop("The outliers are in the result of `vo2_kinetics()`.", call. = FALSE)
    }
    return(plot_outliers(object$data_outliers[[1]]))
  }
  if (type == "window") {
    if (is.null(object$fit_window[[1]])) {
      stop(
        "The end of phase II was not looked for, so there are no windows to plot: use ",
        "`fit_transition_length = \"auto\"`.", call. = FALSE
      )
    }
    return(plot_fit_window(object$fit_window[[1]], settings$fit_end))
  }

  colours <- whippr_colours()
  data <- object$data_processed[[1]]
  vo2_column <- attr(data, "vo2_column")
  unit <- unit_of(data, vo2_column)
  time <- data[[attr(data, "time_column")]]
  vo2 <- data[[vo2_column]]
  model <- object$model[[1]]
  estimate <- stats::setNames(object$model_summary[[1]]$estimate, object$model_summary[[1]]$term)
  derived <- stats::setNames(object$model_derived[[1]]$estimate, object$model_derived[[1]]$term)
  units <- stats::setNames(object$model_derived[[1]]$unit, object$model_derived[[1]]$term)
  on <- settings$protocol_transient == "on"
  baseline <- estimate[["baseline"]]
  ## the level that phase II is heading to
  level <- if (!on) {
    derived[["recovery_vo2"]]
  } else if ("primary_amplitude" %in% names(derived)) {
    baseline + derived[["primary_amplitude"]]
  } else {
    baseline + estimate[["Amp"]]
  }
  rise <- level - baseline
  change <- if (on) "rise" else "fall"
  model_at <- function(t) as.vector(stats::predict(model, newdata = data.frame(t = t)))

  ## the data from a minute before the onset, and the model where it was fitted: the baseline until the time delay
  points <- data.frame(x = time, y = vo2)[time >= -60, ]
  width <- diff(range(points$x))
  td <- if ("TD" %in% names(estimate)) estimate[["TD"]] else 0
  ## the three exponentials also fit phase I, from the onset
  grid <- seq(if (settings$fit_model == "tri") 0 else td, settings$fit_end, length.out = 400)
  curve <- data.frame(x = c(-60, grid), y = c(baseline, model_at(grid)))
  model_line <- ggplot2::geom_line(data = curve, colour = colours[["curve"]], linewidth = 0.8)
  dashed <- function(...) {
    ggplot2::annotate("segment", ..., colour = colours[["muted"]], linewidth = 0.4, linetype = "22")
  }

  response <- function(title, subtitle, until = max(time)) {
    ggplot2::ggplot(points[points$x <= until, ], ggplot2::aes(x, y)) +
      ggplot2::geom_vline(xintercept = 0, colour = colours[["faint"]], linewidth = 0.4) +
      ggplot2::geom_point(
        shape = 21, size = 1.3, stroke = 0.4, colour = colours[["muted"]], fill = colours[["paper"]]
      ) +
      ggplot2::labs(
        title = gas_label(title, bold = TRUE), subtitle = gas_label(subtitle),
        x = axis_label(if (on) "Time from the onset" else "Time from the end of exercise", "s"),
        y = gas_label(axis_label(vo2_column, unit))
      ) +
      theme_whippr(base_size = 10)
  }

  ## the time read off the model, with dashed lines to the axes
  read_off <- function(at, title, subtitle, value, detail, label_rise, across = TRUE) {
    y <- model_at(at)
    ## the label on the side with room
    left <- at > min(points$x) + 0.55 * width
    response(title, subtitle) +
      (if (across) dashed(x = -Inf, xend = at, y = y, yend = y)) +
      dashed(x = at, xend = at, y = -Inf, yend = y) +
      model_line +
      label_layers(
        at, y, label_x = at + (if (left) -0.06 else 0.12) * width,
        label_y = baseline + (if (left) 0.2 else label_rise) * rise,
        value = value, detail = detail, colours = colours, hjust = as.numeric(left),
        bend = if (on && !left) 0.25 else -0.25
      )
  }

  response_time <- read_off(
    derived[["mean_response_time"]], "Mean response time",
    paste("TD + \u03c4, when the model has covered 63% of its", change),
    value = sprintf("%.1f s", derived[["mean_response_time"]]),
    detail = sprintf("TD %.1f s + \u03c4 %.1f s", td, estimate[["tau"]]), label_rise = 0.35
  )

  steady_state <- read_off(
    derived[["time_to_steady_state"]], "Time to steady state",
    paste("TD + 4 \u03c4, when the model has covered 98% of its", change),
    value = sprintf("%.0f s", derived[["time_to_steady_state"]]),
    detail = sprintf("TD %.1f s + 4 \u00d7 \u03c4 %.1f s", td, estimate[["tau"]]), label_rise = 0.45,
    across = FALSE
  ) +
    dashed(x = -60, xend = max(time), y = level, yend = level) +
    ggplot2::annotate(
      "text", x = -60, y = level, label = sprintf("level %s %s", number(level), unit), hjust = 0,
      vjust = if (on) -0.6 else 1.6, size = 3, colour = colours[["muted"]]
    )

  deficit <- if ("o2_deficit" %in% names(derived) && is.finite(derived[["o2_deficit"]])) {
    no_delay <- if (settings$fit_model == "mono" && !isTRUE(settings$fit_time_delay)) {
      model
    } else {
      deficit_model(time, vo2, baseline, settings$fit_end)
    }
    coefs <- stats::coef(no_delay)
    need <- baseline + coefs[["Amp"]]
    area <- data.frame(x = seq(0, settings$fit_end, length.out = 300))
    area$y <- baseline + coefs[["Amp"]] * (1 - exp(-area$x / coefs[["tau"]]))
    area$need <- need
    demand <- data.frame(x = c(-60, 0, 0, settings$fit_end), y = c(baseline, baseline, need, need))
    ## a volume: the unit of VO2 times minutes
    volume <- if (unit == "") "" else if (grepl("/min$", unit)) sub("/min$", "", unit) else paste(unit, "x min")
    response("O2 deficit", "The oxygen not taken up while VO2 lags behind the step", until = settings$fit_end) +
      ggplot2::geom_ribbon(
        ggplot2::aes(x, ymin = y, ymax = need), data = area, inherit.aes = FALSE, fill = colours[["accent"]],
        alpha = 0.25
      ) +
      ggplot2::geom_path(data = demand, colour = colours[["second"]], linewidth = 0.7) +
      ggplot2::geom_line(data = area, colour = colours[["curve"]], linewidth = 0.8) +
      ggplot2::annotate(
        "text", x = 4, y = need, label = "what the work needs", hjust = 0, vjust = -0.7, size = 3,
        colour = colours[["second"]]
      ) +
      label_layers(
        0.4 * coefs[["tau"]], baseline + 0.8 * coefs[["Amp"]], label_x = coefs[["tau"]] + 20,
        label_y = baseline + 0.35 * coefs[["Amp"]], value = trimws(paste(number(derived[["o2_deficit"]]), volume)),
        detail = sprintf("the green area: the rise\n\u00d7 \u03c4 %.1f s, with no delay", coefs[["tau"]]),
        colours = colours, bend = 0.25, dot = FALSE
      )
  }

  gain <- if ("gain" %in% names(derived)) {
    per_watt <- function(x) paste(trimws(paste(number(x), unit)), "per W")
    rates <- settings$protocol_work_rates
    step <- diff(rates)
    ## the rise over the step, and what moderate cycling costs when the unit allows the comparison
    triangle <- data.frame(x = c(rates, rates[2]), y = c(baseline, level, baseline))
    at_end <- if ("end_exercise_gain" %in% names(derived)) {
      last <- derived[["end_exercise_vo2"]]
      list(
        ggplot2::annotate(
          "point", x = rates[2], y = last, shape = 21, size = 2.4, stroke = 0.8, colour = colours[["second"]],
          fill = colours[["paper"]]
        ),
        ggplot2::annotate(
          "text", x = rates[2], y = last, hjust = 1.1, size = 3, colour = colours[["second"]],
          label = paste(per_watt(derived[["end_exercise_gain"]]), "at the end of exercise")
        )
      )
    }
    ggplot2::ggplot(triangle[1:2, ], ggplot2::aes(x, y)) +
      (if (unit == "mL/min") dashed(x = rates[1], xend = rates[2], y = baseline, yend = baseline + 10 * step)) +
      ggplot2::geom_path(data = triangle[c(1, 3, 2), ], colour = colours[["faint"]], linewidth = 0.4) +
      ggplot2::geom_line(colour = colours[["curve"]], linewidth = 0.8) +
      ggplot2::annotate(
        "point", x = rates, y = c(baseline, level), shape = 21, size = 2.4, stroke = 0.8, colour = colours[["curve"]],
        fill = colours[["paper"]]
      ) +
      at_end +
      ## the gain is the slope: a short arrow to the line, from under it
      label_layers(
        rates[1] + 0.22 * step, baseline + 0.22 * rise, label_x = rates[1] + 0.35 * step,
        label_y = baseline + 0.18 * rise, value = per_watt(derived[["gain"]]),
        detail = sprintf("the rise of phase II, %s,\nover the step of %g W", trimws(paste(number(rise), unit)), step),
        colours = colours, bend = 0.25, dot = FALSE, gap = 0.6
      ) +
      ggplot2::scale_x_continuous(breaks = rates, expand = ggplot2::expansion(mult = 0.08)) +
      ggplot2::labs(
        title = "Gain",
        subtitle = if (unit == "mL/min") {
          "Dashed, the 10 mL/min per W of moderate cycling"
        } else {
          gas_label("The rise in VO2 per watt of the step")
        },
        x = "Work rate (W)", y = gas_label(axis_label(vo2_column, unit))
      ) +
      theme_whippr(base_size = 10)
  }

  slow <- if ("slow_component" %in% names(derived)) {
    end <- max(time)
    last <- derived[["end_exercise_vo2"]]
    response("Slow component", "VO2 at the end of exercise above the level of phase II") +
      model_line +
      ggplot2::annotate(
        "segment", x = min(settings$fit_end, derived[["time_to_steady_state"]]), xend = end, y = level, yend = level,
        colour = colours[["second"]], linewidth = 0.5, linetype = "22"
      ) +
      ggplot2::annotate(
        "segment", x = end - 30, xend = end, y = last, yend = last, colour = colours[["second"]], linewidth = 0.8
      ) +
      ggplot2::annotate(
        "segment", x = end, xend = end, y = level, yend = last, colour = colours[["second"]], linewidth = 0.8
      ) +
      label_layers(
        end, last, label_x = end - 0.1 * width, label_y = level - 0.25 * rise, hjust = 1,
        value = paste(number(derived[["slow_component"]]), unit),
        detail = sprintf(
          "%.0f%% of the response: the last 30 s\nabove the level of phase II (dashed)",
          derived[["slow_component_percent"]]
        ),
        colours = colours, bend = 0.25
      )
  }

  wrap_in_pairs(Filter(Negate(is.null), list(response_time, steady_state, deficit, gain, slow)))
}
