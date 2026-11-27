#' Nine-panel plot
#'
#' Draws the nine-panel plot of Wasserman of an incremental test, in the arrangement of 2012, as described by
#' Glaab and Taube (2022).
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
#' The panels (Glaab and Taube, 2022), with the number of the original arrangement in brackets:
#'
#' 1. (3) VO2 and VCO2 against time, with the work rate.
#' 2. (2) Heart rate and O2 pulse against time.
#' 3. (5) VCO2 and heart rate against VO2.
#' 4. (6) The ventilatory equivalents VE/VO2 and VE/VCO2 against time.
#' 5. (1) VE against time, with the work rate and the MVV.
#' 6. (4) VE against VCO2.
#' 7. (9) The end-tidal pressures of O2 and CO2 against time.
#' 8. (8) The respiratory exchange ratio against time.
#' 9. (7) Tidal volume against VE, with the lines of breathing frequencies of 20 and 50 per minute.
#'
#' They are read in threes: 1, 2 and 3 for the cardiovascular response; 4, 6 and 7 for the match of ventilation
#' and perfusion; 5, 8 and 9 for the ventilatory limitation (Glaab and Taube, 2022). The whole file is drawn,
#' baseline and recovery included, without the outliers; the dashed lines mark the start and the end of the test.
#'
#' @return a `patchwork` object.
#'
#' @references
#' Glaab, T., & Taube, C. (2022). Practical guide to cardiopulmonary exercise testing in adults. Respiratory Research, 23, 9. \doi{10.1186/s12931-021-01895-6}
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
#' if (interactive()) plot_nine_panel(ramp)
plot_nine_panel <- function(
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
    stop("It looks like you did not normalize your incremental data. Did you forget to use `incremental_normalize()`?", call. = FALSE)
  }
  wanted <- c(
    vo2 = vo2_column, vco2 = vco2_column, ve = ve_column, hr = heart_rate_column, vt = vt_column,
    peto2 = peto2_column, petco2 = petco2_column
  )
  present <- wanted[wanted %in% names(.data)]
  if (!all(c("vo2", "vco2", "ve") %in% names(present))) {
    stop("The nine-panel plot needs at least VO2, VCO2 and VE: see `vo2_column`, `vco2_column` and `ve_column`.", call. = FALSE)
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

  panel <- function(number, title, x, ..., x_label = "Time (min)", y_label = NULL, against_time = TRUE) {
    lines <- list(...)
    out <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[x]]))
    if (against_time) out <- out + ggplot2::geom_vline(xintercept = marks, linetype = "dashed", colour = "grey60")
    for (line in lines) out <- out + line
    out +
      ggplot2::labs(title = paste0(number, ". ", title), x = x_label, y = y_label) +
      theme_whippr(base_size = 9)
  }
  points <- function(y, colour, data_points = data) {
    ggplot2::geom_point(
      data = data_points, ggplot2::aes(y = .data[[y]]), colour = colour, shape = 21, size = 1.2, fill = "white",
      na.rm = TRUE
    )
  }
  ## a second variable on the right-hand axis, rescaled to the range of the first
  second_axis <- function(first, second, name, colour) {
    from <- range(data[[second]], na.rm = TRUE)
    to <- range(data[[first]], na.rm = TRUE)
    scale <- diff(to) / diff(from)
    if (!is.finite(scale) || scale == 0) scale <- 1
    scaled <- data
    scaled[[second]] <- (data[[second]] - from[1]) * scale + to[1]
    list(
      points(second, colour, scaled),
      ggplot2::scale_y_continuous(sec.axis = ggplot2::sec_axis(~ (. - to[1]) / scale + from[1], name = name))
    )
  }

  data$eq_o2 <- data$ve / data$vo2
  data$eq_co2 <- data$ve / data$vco2
  data$rer <- data$vco2 / data$vo2
  if (has("vo2", "hr")) data$o2_pulse <- 1000 * data$vo2 / data$hr
  work_rate <- has("work_rate")

  panels <- list(
    panel(
      1, "VO2 (black) and VCO2 (red)", "minute", points("vo2", "black"), points("vco2", "red"),
      if (work_rate) second_axis("vo2", "work_rate", "Work rate (W)", "grey50"),
      y_label = "L/min"
    ),
    if (has("hr")) {
      panel(
        2, "Heart rate (black) and O2 pulse (red)", "minute", points("hr", "black"),
        second_axis("hr", "o2_pulse", "O2 pulse (mL/beat)", "red"),
        y_label = "Heart rate (beats/min)"
      )
    },
    panel(
      3, "VCO2 (black) and heart rate (red) against VO2", "vo2", points("vco2", "black"),
      if (has("hr")) second_axis("vco2", "hr", "Heart rate (beats/min)", "red"),
      x_label = "VO2 (L/min)", y_label = "VCO2 (L/min)", against_time = FALSE
    ),
    panel(4, "VE/VO2 (black) and VE/VCO2 (red)", "minute", points("eq_o2", "black"), points("eq_co2", "red")),
    panel(
      5, "VE (black)", "minute", points("ve", "black"),
      if (work_rate) second_axis("ve", "work_rate", "Work rate (W)", "grey50"),
      if (!is.null(mvv)) ggplot2::geom_hline(yintercept = mvv, colour = "blue"),
      y_label = "VE (L/min)"
    ),
    panel(6, "VE against VCO2", "vco2", points("ve", "black"), x_label = "VCO2 (L/min)", y_label = "VE (L/min)", against_time = FALSE),
    if (has("peto2", "petco2")) {
      panel(7, "PETO2 (black) and PETCO2 (red)", "minute", points("peto2", "black"), points("petco2", "red"), y_label = "mmHg")
    },
    panel(8, "Respiratory exchange ratio", "minute", points("rer", "black"), y_label = "RER"),
    if (has("vt")) {
      panel(
        9, "Tidal volume against VE", "ve", points("vt", "black"),
        ggplot2::geom_abline(slope = 1 / c(20, 50), intercept = 0, linetype = "dotted", colour = "grey50"),
        x_label = "VE (L/min)", y_label = "Tidal volume (L)", against_time = FALSE
      )
    }
  )
  patchwork::wrap_plots(Filter(Negate(is.null), panels), ncol = 3)
}
