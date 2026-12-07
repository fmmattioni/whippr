#' Maximal accumulated oxygen deficit
#'
#' Estimates the anaerobic capacity as the maximal accumulated O2 deficit (MAOD) of Medbø et al. (1988): the oxygen
#' that a supramaximal bout to exhaustion needed, minus the oxygen taken up during it. Above VO2max the oxygen needed
#' (the O2 demand) cannot be measured, so it is read from a straight line of VO2 on work rate through steady states
#' at lower work rates, extended to the work rate of the bout.
#'
#' VO2 and the O2 demand are rates (mL/min or L/min); the deficit is a volume, a rate added up over the bout. The
#' volumes are given in litres (L) whatever the unit of the file, and the rates stay in the unit of the file.
#'
#' @param .data Data retrieved from `read_data()` (or `simulate_vo2()`) that hold the supramaximal bout.
#' @param steady_state A data frame with one row per submaximal bout: its work rate in W, in a column `work_rate`,
#'   and its steady-state VO2, in a column named as `vo2_column`, in the unit of `.data`.
#' @param bout_start,bout_end The time in the file, in seconds, at which the supramaximal bout started and ended.
#' @param bout_work_rate The work rate of the supramaximal bout, in W.
#' @param vo2_rest The resting VO2, in the unit of `.data`. When given, the line goes through it at 0 W (Noordhof et
#'   al., 2010). Default (`NULL`) fits the intercept too, as Medbø et al. (1988) did.
#' @param body_mass Body mass, in kg, for the MAOD in mL/kg. Default to `NULL`.
#' @param vo2_column The name (quoted) of the VO2 column. Default to `"VO2"`.
#' @param plot Whether to draw the line and the bout. Default to `TRUE`.
#' @param verbose A boolean indicating whether messages should be printed in the console. Default to `TRUE`.
#'
#' @details # The method
#'
#' A straight line, `VO2 = intercept + slope * work rate`, is fitted by least squares to the steady states. The O2
#' demand of the bout is the line at its work rate, taken as the same from the first second to the last (Medbø et
#' al., 1988). The accumulated demand is the demand times the duration of the bout, and the accumulated VO2 is the
#' area under the breaths from the start to the end of the bout. Every breath counts, as in the Douglas bags of Medbø
#' et al. The MAOD is the accumulated demand minus the accumulated VO2.
#'
#' Medbø et al. (1988) fitted the intercept: in 11 men running on a treadmill it averaged 5.1 mL/kg/min (4.2 to
#' 5.9). Noordhof et al. (2010) recommend fixing it at the resting VO2 you measured (`vo2_rest`). In 15 trained male
#' cyclists, of three lines through 10 bouts, the one through resting VO2 gave the narrowest 95% confidence interval
#' of the demand: 9.6 mL/kg/min on average, against 16.9 and 17.7 with a fitted intercept (Noordhof et al., 2011).
#'
#' @details # The protocol
#'
#' * **Steady states.** Medbø et al. (1988) used about 20 bouts of 10 min between 35 and 100% of VO2max, and found
#'   that the MAOD settles with 10 to 15 of them: 10 is the minimum for a reliable line, and fewer give a warning.
#'   Noordhof et al. (2010) recommend about 10 bouts spread evenly between 30 and 90% of VO2max, and short ones, of
#'   4 min: above the lactate threshold VO2 keeps rising after the 3rd minute (the slow component), which bends the
#'   line. Give the VO2 you take as the steady state of each bout, for example the mean of its 4th minute (Noordhof
#'   et al., 2011) or of the last 2 min of a 10-min bout (Medbø et al., 1988).
#' * **The bout.** A constant work rate to exhaustion that lasts 2 to 3 min. The deficit rose with the duration of
#'   the bout up to 2 min and was the same from 2 min on, and the error grows with the duration, so the bout should
#'   not last more than 3 min (Medbø et al., 1988). A bout outside 2 to 3 min gives a message.
#'
#' @details # Precision and reliability
#'
#' Most of the error comes from the line: 93% of the variance of the MAOD of a 2-min bout, for a total error of 3
#' mL/kg, about 4% (Medbø et al., 1988, Table 4). The interval of the result is that part: the 95% confidence
#' interval of the demand on the line, times the duration, as in Noordhof et al. (2011). The error of the
#' accumulated VO2 is not in it; Medbø et al. found it below 1 mL/kg.
#'
#' Repeated, the MAOD varies more than this. In the review of Noordhof et al. (2010), the 95% limits of agreement of
#' Doherty et al. (2000) were ratios of 0.80 to 1.28: a MAOD of 70 mL/kg could come out anywhere from 56 to 90 mL/kg
#' on the retest. Noordhof et al. (2010) conclude that the MAOD may not be a reliable measure of the anaerobic
#' capacity, and that its validity is hard to establish, because the muscle mass that works is not known. Compare
#' MAODs of one athlete only when the protocol was the same.
#'
#' For scale: 52 to 90 mL/kg in 11 men running (Medbø et al., 1988), and 43 ± 16 mL/kg in 15 trained male cyclists
#' with the line through resting VO2 (Noordhof et al., 2011).
#'
#' @return a [tibble][tibble::tibble-package] with one row. Two kinds of columns hold oxygen: the rates (`slope`,
#'   `intercept`, `demand`) are in the unit of `vo2_column`, mL/min or L/min, and the volumes (`accumulated_demand`,
#'   `accumulated_vo2`, `maod`, `maod_low`, `maod_high`) are in litres (L) whatever the unit of the file. The attribute
#'   `units` of the result gives the unit of every column, and a message gives the MAOD with its unit.
#' \item{slope}{The slope of the line, in the unit of VO2 per W.}
#' \item{intercept}{The VO2 of the line at 0 W, a rate, in the unit of VO2.}
#' \item{n_points}{The number of steady states.}
#' \item{demand}{The O2 demand of the bout, a rate, in the unit of VO2.}
#' \item{bout_duration}{The length of the bout, in s.}
#' \item{accumulated_demand}{The oxygen needed during the bout, a volume, in L: `demand` times the duration.}
#' \item{accumulated_vo2}{The oxygen taken up during the bout, a volume, in L.}
#' \item{maod}{The deficit, a volume, in L.}
#' \item{maod_low, maod_high}{The limits of its confidence interval from the line (95 percent), in L.}
#' \item{maod_relative}{The deficit per kg of body mass, in mL/kg, with `body_mass`.}
#' \item{plot}{The plot, with `plot = TRUE`.}
#'
#' @references
#' Medbø, J. I., Mohn, A.-C., Tabata, I., Bahr, R., Vaage, O., & Sejersted, O. M. (1988). Anaerobic capacity
#' determined by maximal accumulated O2 deficit. Journal of Applied Physiology, 64(1), 50-60.
#' \doi{10.1152/jappl.1988.64.1.50}
#'
#' Noordhof, D. A., de Koning, J. J., & Foster, C. (2010). The maximal accumulated oxygen deficit method: a valid and
#' reliable measure of anaerobic capacity? Sports Medicine, 40(4), 285-302. \doi{10.2165/11530390-000000000-00000}
#'
#' Noordhof, D. A., Vink, A. M. T., de Koning, J. J., & Foster, C. (2011). Anaerobic capacity: effect of
#' computational method. International Journal of Sports Medicine, 32(6), 422-427. \doi{10.1055/s-0031-1271676}
#'
#' @export
#'
#' @examples
#' ## a bout of 2.5 min at 350 W, after 5 min at 20 W
#' bout <- simulate_vo2(duration = c(300, 150), work_rate = c(20, 350), seed = 1)
#' ## ten steady states between 30 and 160 W, with the noise of real measurements
#' set.seed(1)
#' steady <- data.frame(work_rate = seq(30, 160, length.out = 10))
#' steady$VO2 <- 552 + 10 * steady$work_rate + rnorm(10, 0, 40)
#'
#' maod(
#'   bout, steady, bout_start = 300, bout_end = 450, bout_work_rate = 350, vo2_rest = 552,
#'   body_mass = 70
#' )
maod <- function(
  .data,
  steady_state,
  bout_start,
  bout_end,
  bout_work_rate,
  vo2_rest = NULL,
  body_mass = NULL,
  vo2_column = "VO2",
  plot = TRUE,
  verbose = TRUE
) {
  if (is.null(attr(.data, "read_data"))) {
    stop("You need to read your data with `read_data()` first.", call. = FALSE)
  }
  check_vo2_column(.data, vo2_column)
  one_number <- function(x) is.null(x) || (is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0)
  if (is.null(bout_work_rate) || !one_number(bout_work_rate) || !one_number(vo2_rest) || !one_number(body_mass)) {
    stop("`bout_work_rate`, `vo2_rest` and `body_mass` must each be one positive number.", call. = FALSE)
  }
  if (!is.data.frame(steady_state) || !all(c("work_rate", vo2_column) %in% names(steady_state))) {
    stop("`steady_state` must be a data frame with the columns `work_rate` and `", vo2_column, "`.", call. = FALSE)
  }
  time <- .data[[attr(.data, "time_column")]]
  vo2 <- without_outliers(.data, vo2_column)
  in_bout <- !is.na(time) & !is.na(vo2) & time >= bout_start & time <= bout_end
  if (sum(in_bout) < 3) {
    stop(
      "There are fewer than 3 breaths from `bout_start` to `bout_end`. The data go from ",
      round(min(time, na.rm = TRUE)), " to ", round(max(time, na.rm = TRUE)), " s.", call. = FALSE
    )
  }

  points <- data.frame(work_rate = steady_state$work_rate, vo2 = steady_state[[vo2_column]])
  line <- if (is.null(vo2_rest)) {
    stats::lm(vo2 ~ work_rate, points)
  } else {
    stats::lm(I(vo2 - vo2_rest) ~ 0 + work_rate, points)
  }
  if (stats::df.residual(line) < 1) {
    stop("The line needs at least one steady state more than it has parameters, for its interval.", call. = FALSE)
  }
  if (stats::nobs(line) < 10) {
    warning(
      "There are ", stats::nobs(line), " steady states: Medb\u00f8 et al. (1988) found 10 to be the fewest for a ",
      "reliable line.", call. = FALSE
    )
  }
  rest <- if (is.null(vo2_rest)) 0 else vo2_rest
  ## the demand and its 95% confidence interval (Noordhof et al., 2011)
  demand <- rest + stats::predict(line, data.frame(work_rate = bout_work_rate), interval = "confidence")[1, ]
  duration <- bout_end - bout_start
  if (verbose && (duration < 120 || duration > 180)) {
    message(
      "The bout lasted ", round(duration), " s: Medb\u00f8 et al. (1988) found the deficit to be maximal from 2 min ",
      "on, and its error smallest in bouts of 3 min or less."
    )
  }

  ## VO2 and the demand are rates in the unit of the file; added up over the bout they are volumes, given in litres
  per_litre <- if (in_litres(.data, vo2_column)) 1 else 1000
  rate <- if (per_litre == 1) "L/min" else "mL/min"
  accumulated_demand <- demand * duration / 60 / per_litre
  accumulated_vo2 <- area_under(time, vo2, bout_start, bout_end) / per_litre
  deficit <- accumulated_demand - accumulated_vo2
  out <- tibble::tibble(
    slope = stats::coef(line)[["work_rate"]],
    intercept = if (is.null(vo2_rest)) stats::coef(line)[[1]] else vo2_rest,
    n_points = stats::nobs(line),
    demand = demand[["fit"]],
    bout_duration = duration,
    accumulated_demand = accumulated_demand[["fit"]],
    accumulated_vo2 = accumulated_vo2,
    maod = deficit[["fit"]],
    maod_low = deficit[["lwr"]],
    maod_high = deficit[["upr"]],
    maod_relative = if (is.null(body_mass)) NA_real_ else 1000 * deficit[["fit"]] / body_mass
  )
  attr(out, "units") <- c(
    slope = paste0(rate, "/W"), intercept = rate, demand = rate, bout_duration = "s", accumulated_demand = "L",
    accumulated_vo2 = "L", maod = "L", maod_low = "L", maod_high = "L", maod_relative = "mL/kg"
  )
  if (verbose) {
    message(sprintf(
      "MAOD: %.2f L of O2 (95%% CI %.2f to %.2f L)%s: a demand of %s for %.0f s is %.2f L, and %.2f L were taken up.",
      out$maod, out$maod_low, out$maod_high,
      if (is.null(body_mass)) "" else sprintf(", %.0f mL/kg", out$maod_relative),
      vo2_with_unit(out$demand, rate), duration, out$accumulated_demand, out$accumulated_vo2
    ))
  }

  if (plot) {
    bout <- data.frame(x = time[in_bout] - bout_start, y = vo2[in_bout])
    out$plot <- list(plot_maod(points, bout, out, bout_work_rate, vo2_rest, vo2_column, rate))
  }
  out
}

## The VO2 column must exist and be absolute: a VO2 per kg would give the volumes in L/kg
check_vo2_column <- function(.data, vo2_column) {
  if (!vo2_column %in% names(.data)) stop("It looks like the column ", vo2_column, " does not exist.", call. = FALSE)
  if (grepl("kg", tolower(unit_of(.data, vo2_column)))) {
    stop("`", vo2_column, "` is per kg: give the column of absolute VO2.", call. = FALSE)
  }
}

## The area under a rate per minute (VO2, or g/min of fat) from `from` to `to`, with the time in seconds: the values
## joined by straight lines, in time order, read at `from` and `to` between the values on either side
area_under <- function(time, rate, from, to) {
  keep <- !is.na(time) & !is.na(rate)
  edges <- stats::approx(time[keep], rate[keep], xout = c(from, to), ties = mean, rule = 2)$y
  inside <- which(keep & time > from & time < to)
  inside <- inside[order(time[inside])]
  x <- c(from, time[inside], to)
  y <- c(edges[1], rate[inside], edges[2])
  sum(diff(x) * (y[-1] + y[-length(y)]) / 2) / 60
}

## A column with the breaths flagged as outliers (by `detect_outliers()`) set to missing
without_outliers <- function(.data, column) {
  values <- .data[[column]]
  if ("outlier" %in% names(.data)) values[.data$outlier %in% TRUE] <- NA
  values
}

## A value of VO2 for a label, without decimals in mL/min
vo2_with_unit <- function(x, unit) {
  trimws(paste(formatC(x, format = "f", digits = if (abs(x) < 20) 2 else 0, big.mark = ","), unit))
}

## The line through the steady states extended to the bout, and the bout against its demand
plot_maod <- function(points, bout, result, bout_work_rate, vo2_rest, vo2_column, unit) {
  colours <- whippr_colours()
  at <- function(x) result$intercept + result$slope * x
  range_w <- range(points$work_rate)

  line <- ggplot2::ggplot(points, ggplot2::aes(work_rate, vo2)) +
    ggplot2::annotate(
      "segment", x = 0, xend = bout_work_rate, y = at(0), yend = result$demand, colour = colours[["curve"]],
      linewidth = 0.5, linetype = "22"
    ) +
    ggplot2::annotate(
      "segment", x = range_w[1], xend = range_w[2], y = at(range_w[1]), yend = at(range_w[2]),
      colour = colours[["curve"]], linewidth = 0.9
    ) +
    ggplot2::geom_point(shape = 21, size = 2.2, stroke = 0.6, colour = colours[["ink"]], fill = colours[["paper"]]) +
    ggplot2::annotate(
      "point", x = bout_work_rate, y = result$demand, shape = 21, size = 3.2, stroke = 1, fill = colours[["curve"]],
      colour = colours[["paper"]]
    ) +
    ggplot2::annotate(
      "text", x = bout_work_rate, y = result$demand, hjust = 1.08, vjust = -0.6, size = 3, colour = colours[["ink"]],
      label = sprintf("demand %s at %.0f W", vo2_with_unit(result$demand, unit), bout_work_rate)
    ) +
    ggplot2::labs(
      title = gas_label("O2 demand", bold = TRUE),
      subtitle = paste0(
        result$n_points, " steady states and the line through them", if (!is.null(vo2_rest)) " and rest",
        ";\ndashed, the line extended"
      ),
      x = axis_label("Work rate", "W"), y = gas_label(axis_label(vo2_column, unit))
    ) +
    theme_whippr()
  if (!is.null(vo2_rest)) {
    line <- line + ggplot2::annotate(
      "point", x = 0, y = vo2_rest, shape = 21, size = 2.6, stroke = 0.6, colour = colours[["paper"]],
      fill = colours[["second"]]
    )
  }

  ## the deficit: between the demand and the breaths
  duration <- result$bout_duration
  height <- result$demand - min(bout$y)
  shade <- data.frame(x = bout$x, lwr = pmin(bout$y, result$demand), upr = result$demand)
  early <- bout$y[bout$x <= 0.3 * duration]
  if (length(early) == 0) early <- bout$y
  dot <- c(0.15 * duration, (stats::median(early) + result$demand) / 2)
  detail <- c(
    if (!is.na(result$maod_relative)) sprintf("%.0f mL/kg", result$maod_relative),
    sprintf("95%% CI %.2f to %.2f L", result$maod_low, result$maod_high)
  )
  deficit <- ggplot2::ggplot(bout, ggplot2::aes(x, y)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(x, ymin = lwr, ymax = upr), data = shade, inherit.aes = FALSE, fill = colours[["accent"]],
      alpha = 0.15
    ) +
    ggplot2::geom_hline(yintercept = result$demand, colour = colours[["curve"]], linewidth = 0.9) +
    ggplot2::geom_point(shape = 21, size = 1.6, stroke = 0.5, colour = colours[["muted"]], fill = colours[["paper"]]) +
    label_layers(
      dot[1], dot[2], label_x = 0.4 * duration, label_y = result$demand + 0.22 * height,
      ## the arrow bows away from the text of the label
      value = sprintf("%.2f L", result$maod), detail = paste(detail, collapse = "\n"), colours = colours, bend = -0.2,
      dot = FALSE
    ) +
    ggplot2::expand_limits(y = result$demand + 0.36 * height) +
    ggplot2::labs(
      title = gas_label("Maximal accumulated O2 deficit", bold = TRUE),
      subtitle = sprintf("The demand of the bout and the breaths (%s);\nshaded, the deficit, in litres (L)", unit),
      x = axis_label("Time from the start of the bout", "s"), y = gas_label(axis_label(vo2_column, unit))
    ) +
    theme_whippr()

  wrap_on_paper(line, deficit, ncol = 2)
}
