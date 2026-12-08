#' Wasserman nine-panel plot
#'
#' Draws the nine-panel plot of Wasserman of an incremental test, in the arrangement of 2012, as described by
#' Glaab and Taube (2022). It shows on one page how the heart, the lungs and the gas exchange respond to the test.
#'
#' @param .data The data of an incremental test, retrieved either from `incremental_normalize()` or
#' `detect_outliers()`. A work rate (`work_rate_magic = TRUE`) is drawn in panels 1 and 5.
#' @param vo2_column,vco2_column,ve_column,heart_rate_column,vt_column,peto2_column,petco2_column The names
#' (quoted) of the columns of the oxygen uptake, carbon dioxide output, ventilation, heart rate, tidal volume, and
#' end-tidal pressures of O2 and CO2. The defaults are the names of COSMED files. A panel whose columns are missing
#' is left out.
#' @param mvv The maximal voluntary ventilation, in L/min, drawn in panel 5 with 85% of it. Default to `NULL`.
#' @param age The age, in years, for the predicted maximal heart rate (202 - 0.72 age) in panel 2. Default to `NULL`.
#' @param bins The length of the averages that are drawn, in seconds. Default to `10`.
#'
#' @details
#' The whole file is drawn, baseline and recovery included, without the outliers; the grey lines mark the start and
#' the end of the test.
#'
#' Dashed lines and grey bands mark the target values of Glaab and Taube (2022, Table 1), so that each panel can be
#' read against them:
#'
#' * Panel 1: the work rate axis is scaled at 10 mL/min of VO2 per W, from the VO2 and the work rate of the last
#'   minute before the test. A VO2 that rises parallel to the grey work rate line rises by 10 mL/min per W. In a
#'   ramp test, the rise that was measured, the VO2 per watt (dVO2/dWR, the slope of VO2 against the work rate over
#'   the ramp, as in [incremental_indices()]), is written in the panel.
#' * Panel 2: the predicted maximal heart rate, 202 - 0.72 age, when `age` is given: the equation of Jones et al.
#'   (1985) for cycle ergometry, which the ATS/ACCP (2003, Table 14) lists. Glaab and Taube (2022) give no equation.
#' * Panel 3: the band of 50 to 65% of the peak VO2, where the gas exchange threshold usually lies.
#' * Panel 4: the band of 20 to 30, the ventilatory equivalents at the threshold, and 35, too high at the threshold.
#' * Panel 5: the work rate axis is scaled by the rule of thumb of 9 L/min at rest plus 9 L/min for each 25 W, so
#'   that the work rate line is the expected VE; and the MVV and 85% of it (a breathing reserve of 15%), when `mvv`
#'   is given.
#' * Panel 6: lines of slopes 25 to 30 (normal) and 35 (steep), from the last minute before the test.
#' * Panel 7: 40 mmHg, the PETCO2 during exercise, and 90 mmHg, the PETO2 at rest. Pressures in kPa are drawn in
#'   mmHg.
#' * Panel 8: an RER of 1.0 and 1.1.
#' * Panel 9: breathing frequencies of 20 and 50 per minute.
#'
#' @details # How to read it
#'
#' The panels are read in three groups of three, each from rest through exercise to recovery (Glaab and Taube,
#' 2022). The number of a panel in the original arrangement is in brackets. What follows is the clinical reading of
#' Glaab and Taube (2022, Figures 2 to 4 and Table 1), with the response of a healthy adult on a cycle ergometer
#' first and what to look for after it. Their target values are for orientation only: no generally accepted ones
#' exist. This is for learning to read the plot, not for a diagnosis.
#'
#' **Panels 1, 2 and 3: the cardiovascular response and the transport of oxygen.**
#'
#' 1. (3) *VO2 and VCO2 against time, with the work rate.* Normal: VO2 rises with the work rate, by 9 to 10 mL/min
#'    per watt or more, to its peak at the end of the test, and falls back quickly in the recovery. Look for a low
#'    peak VO2 (below 85% of the predicted value), a rise of 8 mL/min per watt or less or one that flattens early
#'    (oxygen delivery is impaired), and a slow return of VO2 to baseline after the test.
#' 2. (2) *Heart rate and O2 pulse against time.* The O2 pulse is VO2 divided by heart rate: the oxygen taken up
#'    per heartbeat, which follows the stroke volume. Normal: heart rate rises steadily to within 15 beats/min of
#'    its predicted maximum, and the O2 pulse rises through the test. Look for an O2 pulse that is low or levels
#'    off early, a heart rate that rises steeply for the VO2 or stays low (chronotropic incompetence), and a
#'    heart rate that jumps (arrhythmia).
#' 3. (5) *VCO2 and heart rate against VO2.* The V-slope: the gas exchange threshold (the anaerobic threshold of
#'    the paper) is where VCO2 starts to rise more steeply than VO2. Normal: one bend, usually at 50 to 65% of the
#'    peak VO2, and a heart rate that rises in a straight line with VO2. Look for a low threshold (below 40% of
#'    the predicted VO2max), and check it against panels 4 and 7.
#'
#' **Panels 4, 6 and 7: gas exchange, and the match of ventilation to perfusion.**
#'
#' 4. (6) *The ventilatory equivalents VE/VO2 and VE/VCO2 against time.* How many litres are breathed to take up one
#'    litre of O2 or to give off one litre of CO2: the lower, the more efficient the gas exchange. Normal: both fall
#'    from rest to the threshold, where VE/VO2 is 20 to 30 and VE/VCO2 25 to 30; the threshold is the lowest point
#'    of VE/VO2 before it rises for good while VE/VCO2 does not rise yet. Look for high values at rest or during
#'    exercise (35 or more at the threshold): too much ventilation for the gas exchanged, from hyperventilation or
#'    from a mismatch of ventilation and perfusion.
#' 6. (4) *VE against VCO2.* The same information as a line: its slope is the VE/VCO2 slope (see
#'    [incremental_indices()]). Normal: a slope of 25 to 30. Look for a steep line (35 or more): a mismatch of
#'    ventilation and perfusion or hyperventilation; a steep start that levels off suggests hyperventilation
#'    from anxiety; a slope below 20 suggests too little ventilation.
#' 7. (9) *The end-tidal pressures of O2 and CO2 against time.* The more is breathed, the lower PETCO2 and the
#'    higher PETO2. Normal: PETCO2 above 35 mmHg at rest and above 40 mmHg during exercise; PETO2 of 90 mmHg or
#'    more at rest, rising by 20 to 30 mmHg during exercise. The threshold is the lowest point of PETO2 before it
#'    rises for good while PETCO2 stays constant. Look for a PETCO2 that is low at rest (below 33 mmHg), rises by
#'    less than 3 mmHg or falls during exercise (mismatch or hyperventilation), a PETCO2 above 50 mmHg at the peak
#'    (too little ventilation), and a PETO2 that does not rise.
#'
#' **Panels 5, 8 and 9: the limits of ventilation.**
#'
#' 5. (1) *VE against time, with the work rate and the MVV.* Normal: VE follows the work rate (as a rule of thumb, 9
#'    L/min at rest plus 9 L/min for each 25 W) and ends 15 to 20% or more below the maximal voluntary ventilation
#'    (the breathing reserve): exercise is usually not limited by breathing. Look for a VE that reaches the MVV, a
#'    VE that is high for the work rate from the start, and a VE that does not follow the work rate (a leaking mask,
#'    or poor effort).
#' 8. (8) *The respiratory exchange ratio against time.* Normal: between 0.7 and 1.0 at rest, above 1.0 late in the
#'    test, 1.1 or more at the end with a good effort, and higher still (1.1 to 1.5) early in the recovery. Look for
#'    a value above 1 at rest or early in the test (hyperventilation before the test), and a value below 1 at the
#'    end (poor effort, or a limitation that ends the test early). The paper also draws the breathing reserve here;
#'    whippr gives it in [incremental_indices()].
#' 9. (7) *Tidal volume against VE, with the lines of breathing frequencies of 20 and 50 per minute.* Normal: VE
#'    rises first by deeper breaths, until the tidal volume is about 60% of the vital capacity, and then by faster
#'    breaths, up to 50 per minute. Look for a tidal volume that stays low and flat, toward the 50 per minute line
#'    (fast, shallow breathing: a restrictive pattern), and a tidal volume that is used up early and falls off while
#'    the frequency cannot rise (slow, deep breathing: an obstructive pattern).
#'
#' The threshold is found with panels 3, 4 and 7 together (Glaab and Taube, 2022): see [plot_thresholds()].
#'
#' @return a `patchwork` object.
#'
#' @references
#' American Thoracic Society, & American College of Chest Physicians (2003). ATS/ACCP statement on cardiopulmonary
#' exercise testing. American Journal of Respiratory and Critical Care Medicine, 167(2), 211-277.
#' \doi{10.1164/rccm.167.2.211}
#'
#' Glaab, T., & Taube, C. (2022). Practical guide to cardiopulmonary exercise testing in adults. Respiratory Research,
#' 23(1), 9. \doi{10.1186/s12931-021-01895-6}
#'
#' Jones, N. L., Makrides, L., Hitchcock, C., Chypchar, T., & McCartney, N. (1985). Normal standards for an
#' incremental progressive cycle ergometer test. American Review of Respiratory Disease, 131(5), 700-708.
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
#' ## draw it in a large window, about 12 x 10 inches
#' if (interactive()) plot_wasserman(ramp)
plot_wasserman <- function(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  ve_column = "VE",
  heart_rate_column = "HR",
  vt_column = "VT",
  peto2_column = "PetO2",
  petco2_column = "PetCO2",
  mvv = NULL,
  age = NULL,
  bins = 10
) {
  check_normalized(.data)
  ## a heart rate column without values (zeros, when no chest strap was worn) is left out
  heart_rate <- heart_rate_values(.data, heart_rate_column)
  wanted <- c(
    vo2 = vo2_column, vco2 = vco2_column, ve = ve_column, vt = vt_column, peto2 = peto2_column, petco2 = petco2_column
  )
  present <- wanted[wanted %in% names(.data)]
  if (!all(c("vo2", "vco2", "ve") %in% names(present))) {
    stop(
      "The nine-panel plot needs at least VO2, VCO2 and VE: see `vo2_column`, `vco2_column` and `ve_column`.",
      call. = FALSE
    )
  }

  ## VO2, VCO2 and VE in L/min, as in the papers, and the end-tidal pressures in mmHg
  per_litre <- if (in_litres(.data, vo2_column)) 1 else 1000
  kept <- kept_rows(.data)
  breaths <- data.frame(time = .data[[attr(.data, "time_column")]])
  for (name in names(present)) breaths[[name]] <- .data[[present[[name]]]]
  breaths$vo2 <- breaths$vo2 / per_litre
  breaths$vco2 <- breaths$vco2 / per_litre
  breaths$ve <- ve_litres(.data, ve_column)
  if (!is.null(heart_rate)) breaths$hr <- heart_rate
  if ("vt" %in% names(breaths) && grepl("^ml", tolower(unit_of(.data, vt_column)))) breaths$vt <- breaths$vt / 1000
  for (name in intersect(c("peto2", "petco2"), names(breaths))) {
    if (grepl("kpa", tolower(unit_of(.data, present[[name]])))) breaths[[name]] <- breaths[[name]] * 7.50062
  }
  if ("work_rate" %in% names(.data)) breaths$work_rate <- .data$work_rate
  ## averaged data have no protocol phase: all their rows are the test
  in_test <- if ("protocol_phase" %in% names(.data)) .data$protocol_phase %in% c("ramp", "step") else TRUE
  test <- breaths$time[in_test]
  data <- as.data.frame(perform_average(as.data.frame(interpolate(breaths[kept, ])), type = "bin", bins = bins))
  data$minute <- data$time / 60
  marks <- c(if (isTRUE(attr(.data, "has_baseline"))) 0, max(test)) / 60
  has <- function(...) all(c(...) %in% names(data))

  colours <- whippr_colours()
  end <- max(marks)
  panel <- function(number, title, x, ..., x_label = "Time (min)", y_label = NULL, against_time = TRUE) {
    ## the theme first: the layers may change parts of it, such as the color of a second axis
    out <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[x]])) +
      theme_whippr(base_size = 9) +
      ggplot2::theme(plot.margin = ggplot2::margin_auto(6)) +
      ## labels may reach past a small panel (the names at the end of a pair, MVV, 20/min): no panel clips them
      ggplot2::coord_cartesian(clip = "off")
    if (against_time) out <- out + ggplot2::geom_vline(xintercept = marks, colour = colours[["faint"]], linewidth = 0.4)
    for (layer in list(...)) out <- out + layer
    out + ggplot2::labs(
      title = gas_label(paste0(number, ". ", title), bold = TRUE), x = gas_label(x_label), y = gas_label(y_label)
    )
  }
  points <- function(y, colour, data_points = data) {
    ggplot2::geom_point(
      data = data_points, ggplot2::aes(y = .data[[y]]), colour = colour, shape = 21, size = 1.1, stroke = 0.5,
      fill = colours[["paper"]], na.rm = TRUE
    )
  }
  ## two series of the same unit, named where they end: the upper one above its end, the lower one below
  ## `room`: the share of the time axis left after the data for the names, more where a second axis is on the right
  pair <- function(first, second, names, room = 0.26) {
    last_minute <- data$minute > max(data$minute) - 1
    last <- c(mean(data[[first]][last_minute], na.rm = TRUE), mean(data[[second]][last_minute], na.rm = TRUE))
    ## names at least a fifth of the axis apart: the symbols have subscripts, and the panels are small
    span <- diff(range(c(data[[first]], data[[second]]), na.rm = TRUE))
    gap <- 0.2 * span - abs(diff(last))
    if (gap > 0) last <- last + c(-1, 1) * sign(last[2] - last[1] + 1e-12) * gap / 2
    list(
      points(first, colours[["curve"]]),
      points(second, colours[["second"]]),
      ggplot2::annotate(
        "text", x = max(data$minute) + 0.03 * diff(range(data$minute)), y = last, hjust = 0, size = 2.8,
        label = vapply(names, gas_code, character(1), USE.NAMES = FALSE), parse = TRUE, colour = colours[["ink"]]
      ),
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.03, room)))
    )
  }
  ## a second variable on the right-hand axis, rescaled to the range of the first; the axis takes its color. `per`
  ## (units of the first per unit of the second) and `at` (a point, as c(second, first)) fix the scale instead
  second_axis <- function(first, second, name, colour, as_line = FALSE, per = NULL, at = NULL) {
    from <- range(data[[second]], na.rm = TRUE)
    to <- range(data[[first]], na.rm = TRUE)
    scale <- if (is.null(per)) diff(to) / diff(from) else per
    if (!is.finite(scale) || scale == 0) scale <- 1
    if (is.null(at)) at <- c(from[1], to[1])
    scaled <- data
    scaled[[second]] <- (data[[second]] - at[1]) * scale + at[2]
    list(
      if (as_line) {
        ggplot2::geom_line(
          data = scaled, ggplot2::aes(y = .data[[second]]), colour = colour, linewidth = 0.5, na.rm = TRUE
        )
      } else {
        points(second, colour, scaled)
      },
      ggplot2::scale_y_continuous(
        sec.axis = ggplot2::sec_axis(~ (. - at[2]) / scale + at[1], name = gas_label(name))
      ),
      ggplot2::theme(
        axis.title.y.right = ggplot2::element_text(colour = colour),
        axis.text.y.right = ggplot2::element_text(colour = colour)
      )
    )
  }
  ## the target values: a dashed line, or a band, named at the left, or at the right where the rest is crowded
  name_at <- function(y, label, right, vjust) {
    ggplot2::annotate(
      "text", x = if (right) Inf else -Inf, y = y, label = label, hjust = if (right) 1.1 else -0.1, vjust = vjust,
      size = 2.6, colour = colours[["muted"]]
    )
  }
  target <- function(y, label, right = FALSE) {
    list(
      ggplot2::geom_hline(yintercept = y, colour = colours[["muted"]], linewidth = 0.4, linetype = "22"),
      name_at(y, label, right, vjust = -0.5)
    )
  }
  band <- function(lower, upper, label, right = FALSE) {
    list(
      ggplot2::annotate(
        "rect", xmin = -Inf, xmax = Inf, ymin = lower, ymax = upper, fill = colours[["faint"]], alpha = 0.35
      ),
      name_at(upper, label, right, vjust = 1.5)
    )
  }
  ## the last minute before the test (or its first bin): where the scaled work rate and the slopes start
  before <- data$time >= min(test) - 60 & data$time < min(test)
  if (!any(before)) before <- data$time == min(data$time[data$time >= min(test)])
  start <- vapply(data[before, , drop = FALSE], mean, numeric(1), na.rm = TRUE)

  data$eq_o2 <- data$ve / data$vo2
  data$eq_co2 <- data$ve / data$vco2
  data$rer <- data$vco2 / data$vo2
  if (has("vo2", "hr")) data$o2_pulse <- 1000 * data$vo2 / data$hr
  work_rate <- has("work_rate")
  ## the rise of VO2 per watt over a ramp, in mL/min per W, as in incremental_indices()
  gain <- ramp_gain(.data, vo2_column)$slope
  peak <- max(data$vo2, na.rm = TRUE)
  end_vco2 <- max(data$vco2, na.rm = TRUE)
  slope_end <- function(slope) start[["ve"]] + slope * (end_vco2 - start[["vco2"]])

  panels <- list(
    panel(
      1, "VO2 and VCO2", "minute",
      if (work_rate) {
        second_axis(
          "vo2", "work_rate", "Work rate (W), at 10 mL/min per W", colours[["muted"]], as_line = TRUE, per = 0.01,
          at = start[c("work_rate", "vo2")]
        )
      },
      pair("vo2", "vco2", c("VO2", "VCO2"), room = if (work_rate) 0.55 else 0.26),
      ## the measured rise at the top, right of the start of the test, where a ramp leaves room: in short lines
      if (!is.null(gain)) {
        at <- max(0, min(data$minute)) + 0.02 * diff(range(data$minute))
        list(
          ggplot2::annotate(
            "text", x = at, y = Inf, hjust = 0, vjust = 1.4, size = 2.8, colour = colours[["ink"]], parse = TRUE,
            label = gas_code(sprintf("VO2 per watt %.1f", gain), bold = TRUE)
          ),
          ggplot2::annotate(
            "text", x = at, y = Inf, hjust = 0, vjust = c(3, 4.5), size = 2.6, colour = colours[["muted"]],
            label = c("mL/min per W", "grey line: 10")
          )
        )
      },
      y_label = "L/min"
    ),
    if (has("hr")) {
      panel(
        2, "Heart rate and O2 pulse", "minute",
        if (!is.null(age)) target(202 - 0.72 * age, sprintf("202 - 0.72 age: %.0f", 202 - 0.72 * age)),
        points("hr", colours[["curve"]]),
        second_axis("hr", "o2_pulse", "O2 pulse (mL/beat)", colours[["second"]]),
        y_label = "Heart rate (beats/min)"
      )
    },
    panel(
      3, "VCO2 and heart rate against VO2", "vo2",
      ggplot2::annotate(
        "rect", xmin = 0.5 * peak, xmax = 0.65 * peak, ymin = -Inf, ymax = Inf, fill = colours[["faint"]], alpha = 0.35
      ),
      ggplot2::annotate(
        "text", x = 0.5 * peak, y = Inf, label = "50\u201365%\nof the peak", hjust = 1.1, vjust = 1.3, size = 2.6,
        colour = colours[["muted"]], lineheight = 0.9
      ),
      points("vco2", colours[["curve"]]),
      if (has("hr")) second_axis("vco2", "hr", "Heart rate (beats/min)", colours[["second"]]),
      x_label = "VO2 (L/min)", y_label = "VCO2 (L/min)", against_time = FALSE
    ),
    panel(
      4, "Ventilatory equivalents", "minute", band(20, 30, "20\u201330", right = TRUE),
      target(35, "35", right = TRUE),
      pair("eq_o2", "eq_co2", c("VE/VO2", "VE/VCO2"))
    ),
    panel(
      5, "Ventilation", "minute",
      if (work_rate) {
        second_axis(
          "ve", "work_rate", "Work rate (W), at 9 L/min per 25 W", colours[["muted"]], as_line = TRUE, per = 9 / 25,
          at = c(0, 9)
        )
      },
      if (!is.null(mvv)) list(target(mvv, "MVV"), target(0.85 * mvv, "85% of MVV")),
      points("ve", colours[["curve"]]),
      y_label = "VE (L/min)"
    ),
    panel(
      6, "VE against VCO2", "vco2",
      ggplot2::annotate(
        "polygon", x = c(start[["vco2"]], end_vco2, end_vco2), y = slope_end(c(0, 25, 30)), fill = colours[["faint"]],
        alpha = 0.35
      ),
      ggplot2::annotate(
        "segment", x = start[["vco2"]], xend = end_vco2, y = start[["ve"]], yend = slope_end(35),
        colour = colours[["muted"]], linewidth = 0.4, linetype = "22"
      ),
      ggplot2::annotate(
        "text", x = end_vco2, y = slope_end(c(25, 35)), label = c("slope 25\u201330", "35"), hjust = 1,
        vjust = c(1.6, -0.5), size = 2.6, colour = colours[["muted"]]
      ),
      points("ve", colours[["curve"]]), x_label = "VCO2 (L/min)", y_label = "VE (L/min)", against_time = FALSE
    ),
    if (has("peto2", "petco2")) {
      panel(
        7, "End-tidal pressures", "minute", target(40, "40", right = TRUE), target(90, "90", right = TRUE),
        pair("peto2", "petco2", c("PETO2", "PETCO2")), y_label = "Pressure (mmHg)"
      )
    },
    panel(
      8, "Respiratory exchange ratio", "minute", target(1, "1.0"), target(1.1, "1.1"),
      points("rer", colours[["curve"]]), y_label = "RER"
    ),
    if (has("vt")) {
      panel(
        9, "Tidal volume against VE", "ve", points("vt", colours[["curve"]]),
        ggplot2::geom_abline(
          slope = 1 / c(20, 50), intercept = 0, linetype = "22", colour = colours[["faint"]], linewidth = 0.4
        ),
        ggplot2::annotate(
          "text", x = max(data$ve, na.rm = TRUE), y = max(data$ve, na.rm = TRUE) / c(20, 50),
          label = c("20/min", "50/min"), hjust = 1, vjust = -0.5, size = 2.6, colour = colours[["muted"]]
        ),
        x_label = "VE (L/min)", y_label = "Tidal volume (L)", against_time = FALSE
      )
    }
  )
  wrap_on_paper(Filter(Negate(is.null), panels), ncol = 3)
}
