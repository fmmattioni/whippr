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
#' @param mvv The maximal voluntary ventilation, in L/min, drawn in panel 5. Default to `NULL`.
#' @param bins The length of the averages that are drawn, in seconds. Default to `10`.
#'
#' @details
#' The whole file is drawn, baseline and recovery included, without the outliers; the grey lines mark the start and
#' the end of the test.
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
#' Glaab, T., & Taube, C. (2022). Practical guide to cardiopulmonary exercise testing in adults. Respiratory Research,
#' 23(1), 9. \doi{10.1186/s12931-021-01895-6}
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
  bins = 10
) {
  if (is.null(attr(.data, "normalized"))) {
    stop(
      "It looks like you did not normalize your incremental data. Did you forget to use `incremental_normalize()`?",
      call. = FALSE
    )
  }
  wanted <- c(
    vo2 = vo2_column, vco2 = vco2_column, ve = ve_column, hr = heart_rate_column, vt = vt_column,
    peto2 = peto2_column, petco2 = petco2_column
  )
  present <- wanted[wanted %in% names(.data)]
  if (!all(c("vo2", "vco2", "ve") %in% names(present))) {
    stop(
      "The nine-panel plot needs at least VO2, VCO2 and VE: see `vo2_column`, `vco2_column` and `ve_column`.",
      call. = FALSE
    )
  }

  ## VO2 and VCO2 in L/min, as in the papers
  per_litre <- if (in_litres(.data, vo2_column)) 1 else 1000
  kept <- if ("outlier" %in% names(.data)) !.data$outlier else rep(TRUE, nrow(.data))
  breaths <- data.frame(time = .data[[attr(.data, "time_column")]])
  for (name in names(present)) breaths[[name]] <- .data[[present[[name]]]]
  breaths$vo2 <- breaths$vo2 / per_litre
  breaths$vco2 <- breaths$vco2 / per_litre
  if ("vt" %in% names(breaths) && grepl("^ml", tolower(unit_of(.data, vt_column)))) breaths$vt <- breaths$vt / 1000
  if ("work_rate" %in% names(.data)) breaths$work_rate <- .data$work_rate
  test <- breaths$time[.data$protocol_phase %in% c("ramp", "step")]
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
  ## a second variable on the right-hand axis, rescaled to the range of the first; the axis takes its color
  second_axis <- function(first, second, name, colour, as_line = FALSE) {
    from <- range(data[[second]], na.rm = TRUE)
    to <- range(data[[first]], na.rm = TRUE)
    scale <- diff(to) / diff(from)
    if (!is.finite(scale) || scale == 0) scale <- 1
    scaled <- data
    scaled[[second]] <- (data[[second]] - from[1]) * scale + to[1]
    list(
      if (as_line) {
        ggplot2::geom_line(
          data = scaled, ggplot2::aes(y = .data[[second]]), colour = colour, linewidth = 0.5, na.rm = TRUE
        )
      } else {
        points(second, colour, scaled)
      },
      ggplot2::scale_y_continuous(
        sec.axis = ggplot2::sec_axis(~ (. - to[1]) / scale + from[1], name = gas_label(name))
      ),
      ggplot2::theme(
        axis.title.y.right = ggplot2::element_text(colour = colour),
        axis.text.y.right = ggplot2::element_text(colour = colour)
      )
    )
  }

  data$eq_o2 <- data$ve / data$vo2
  data$eq_co2 <- data$ve / data$vco2
  data$rer <- data$vco2 / data$vo2
  if (has("vo2", "hr")) data$o2_pulse <- 1000 * data$vo2 / data$hr
  work_rate <- has("work_rate")

  panels <- list(
    panel(
      1, "VO2 and VCO2", "minute",
      if (work_rate) second_axis("vo2", "work_rate", "Work rate (W)", colours[["muted"]], as_line = TRUE),
      pair("vo2", "vco2", c("VO2", "VCO2"), room = if (work_rate) 0.55 else 0.26),
      y_label = "L/min"
    ),
    if (has("hr")) {
      panel(
        2, "Heart rate and O2 pulse", "minute", points("hr", colours[["curve"]]),
        second_axis("hr", "o2_pulse", "O2 pulse (mL/beat)", colours[["second"]]),
        y_label = "Heart rate (beats/min)"
      )
    },
    panel(
      3, "VCO2 and heart rate against VO2", "vo2", points("vco2", colours[["curve"]]),
      if (has("hr")) second_axis("vco2", "hr", "Heart rate (beats/min)", colours[["second"]]),
      x_label = "VO2 (L/min)", y_label = "VCO2 (L/min)", against_time = FALSE
    ),
    panel(4, "Ventilatory equivalents", "minute", pair("eq_o2", "eq_co2", c("VE/VO2", "VE/VCO2"))),
    panel(
      5, "Ventilation", "minute",
      if (work_rate) second_axis("ve", "work_rate", "Work rate (W)", colours[["muted"]], as_line = TRUE),
      points("ve", colours[["curve"]]),
      if (!is.null(mvv)) {
        list(
          ggplot2::geom_hline(yintercept = mvv, colour = colours[["ink"]], linewidth = 0.4, linetype = "22"),
          ggplot2::annotate(
            "text", x = min(data$minute), y = mvv, label = "MVV", hjust = 0, vjust = -0.5, size = 2.6,
            colour = colours[["ink"]]
          )
        )
      },
      y_label = "VE (L/min)"
    ),
    panel(
      6, "VE against VCO2", "vco2", points("ve", colours[["curve"]]), x_label = "VCO2 (L/min)", y_label = "VE (L/min)",
      against_time = FALSE
    ),
    if (has("peto2", "petco2")) {
      panel(7, "End-tidal pressures", "minute", pair("peto2", "petco2", c("PETO2", "PETCO2")), y_label = "mmHg")
    },
    panel(8, "Respiratory exchange ratio", "minute", points("rer", colours[["curve"]]), y_label = "RER"),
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
