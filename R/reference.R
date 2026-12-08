#' FRIEND reference values for VO2max
#'
#' Percentiles, mean and standard deviation of the VO2peak of adults without known cardiovascular or chronic
#' obstructive lung disease, by sex and age group, measured on a treadmill or a cycle ergometer in 34 laboratories
#' of the United States (FRIEND registry; Kaminsky et al., 2022).
#'
#' @format A tibble with one row per mode, sex and age group:
#' \describe{
#'   \item{mode}{`"treadmill"` or `"cycle"`.}
#'   \item{sex}{`"male"` or `"female"`.}
#'   \item{age_group}{Age in years, by decade from `"20-29"` to `"80-89"`.}
#'   \item{n}{The number of tests.}
#'   \item{mean, sd}{The mean and standard deviation of VO2peak, in mL/kg/min.}
#'   \item{p10, p20, p30, p40, p50, p60, p70, p80, p90}{The percentiles of VO2peak, in mL/kg/min.}
#' }
#'
#' @details
#' The tests reached a respiratory exchange ratio of at least 1.0. The laboratories used their own protocols, and
#' averaged VO2 over 15 to 60 seconds. On a cycle ergometer the values are lower than on a treadmill. See
#' [vo2max_percentile()].
#'
#' @source Tables 3 and 4 of Kaminsky, L. A., Arena, R., Myers, J., Peterman, J. E., Bonikowske, A. R., Harber, M.
#' P., Medina Inojosa, J. R., Lavie, C. J., & Squires, R. W. (2022). Updated reference standards for
#' cardiorespiratory fitness measured with cardiopulmonary exercise testing: data from the Fitness Registry and the
#' Importance of Exercise National Database (FRIEND). Mayo Clinic Proceedings, 97(2), 285-293.
#' \doi{10.1016/j.mayocp.2021.08.020}
"friend_reference"

#' Reference values for maximal fat oxidation and Fatmax
#'
#' Mean, standard deviation and percentiles of maximal fat oxidation (MFO) and Fatmax in five groups, pooled from
#' studies on a cycle ergometer after an overnight fast (Maunder et al., 2018).
#'
#' @format A tibble with one row per measure and group:
#' \describe{
#'   \item{measure}{`"mfo"` (maximal fat oxidation, g/min) or `"fatmax"` (% of VO2max).}
#'   \item{population}{`"endurance-trained, lean"`, `"recreationally active, lean"` or `"overweight or obese"`.}
#'   \item{sex}{`"male"` or `"female"`.}
#'   \item{n}{The number of participants.}
#'   \item{mean, sd}{The mean and standard deviation.}
#'   \item{p20, p40, p60, p80}{The percentiles, from a normal distribution with that mean and standard deviation.}
#' }
#'
#' @details
#' Endurance-trained: a mean VO2max above 55 mL/kg/min and training for endurance events. Recreationally active:
#' active, not training for endurance events, a VO2max below 55 mL/kg/min. Overweight or obese: a body fat above
#' 25% (men) or 30% (women), or a body mass index of 25 or more. See [fatmax()].
#'
#' @source Tables 1 and 2 of Maunder, E., Plews, D. J., & Kilding, A. E. (2018). Contextualising maximal fat
#' oxidation during exercise: determinants and normative values. Frontiers in Physiology, 9, 599.
#' \doi{10.3389/fphys.2018.00599}
"fatmax_reference"

#' Where a VO2max lies among the FRIEND reference values
#'
#' Gives the percentile of a VO2max among the adults of the same sex and age group in the FRIEND registry
#' ([friend_reference]), and draws it on the distribution of that group with [autoplot()].
#'
#' @param vo2max The VO2max relative to body mass, in mL/kg/min: numbers, or the result of [vo2_max()] (its
#' `vo2max_relative` column).
#' @param age The age, in years.
#' @param sex `"male"` or `"female"`, in any case.
#' @param mode `"treadmill"` or `"cycle"`: the mode of the test.
#'
#' @details
#' The percentile is read between the tabulated percentiles, from the 10th to the 90th, as if the tests within each
#' tenth of the group were spread evenly. Below the 10th or above the 90th it is not known, and `position` says so.
#'
#' The registry is of adults in the United States without known cardiovascular or chronic obstructive lung
#' disease, tested in 34 laboratories with their own protocols. No set of reference values suits every population:
#' each laboratory should choose the one that best reflects the population it tests (Takken et al., 2019). The
#' FRIEND values are not norms for athletes.
#'
#' **The plot.** [autoplot()] draws the reference group as a bell curve, with its nine percentiles as white lines,
#' and shades the area left of the value. The curve is a normal curve given a smooth skew (Johnson, 1949), fitted to
#' the nine percentiles: it lies within 0.4 mL/kg/min of each on the treadmill and within 1.8 on the cycle ergometer.
#' A normal curve from the mean and the standard deviation of the registry is not drawn: it misplaces the percentile
#' by up to 14 points, as the values of some groups are skewed. The registry does not say how far the tails reach
#' beyond the 10th and the 90th percentile, so there the curve keeps close to the tails of a normal curve. The
#' percentile is still read from the tabulated values, not from the curve.
#'
#' @return a `whippr_percentile` [tibble][tibble::tibble-package] with one row per VO2max: `vo2max`, `age_group`,
#' `n` (the size of the reference group), `percentile`, and `position`: the percentile in words, such as `"higher
#' than 45% of the group"`, and `"lower than 90% of the group"` below the 10th percentile or `"higher than 90% of the
#' group"` above the 90th. The row of [friend_reference] that was used is in the `reference` attribute.
#'
#' @references
#' Kaminsky, L. A., Arena, R., Myers, J., Peterman, J. E., Bonikowske, A. R., Harber, M. P., Medina Inojosa, J. R.,
#' Lavie, C. J., & Squires, R. W. (2022). Updated reference standards for cardiorespiratory fitness measured with
#' cardiopulmonary exercise testing: data from the Fitness Registry and the Importance of Exercise National Database
#' (FRIEND). Mayo Clinic Proceedings, 97(2), 285-293. \doi{10.1016/j.mayocp.2021.08.020}
#'
#' Johnson, N. L. (1949). Systems of frequency curves generated by methods of translation. Biometrika, 36(1-2),
#' 149-176. \doi{10.1093/biomet/36.1-2.149}
#'
#' Takken, T., Mylius, C. F., Paap, D., Broeders, W., Hulzebos, H. J., Van Brussel, M., & Bongers, B. C. (2019).
#' Reference values for cardiopulmonary exercise testing in healthy subjects - an updated systematic review. Expert
#' Review of Cardiovascular Therapy, 17(6), 413-426. \doi{10.1080/14779072.2019.1627874}
#'
#' @export
#'
#' @examples
#' vo2max_percentile(c(35, 50, 65), age = 34, sex = "male")
#' placed <- vo2max_percentile(30, age = 52, sex = "female", mode = "cycle")
#' placed
#' autoplot(placed)
vo2max_percentile <- function(vo2max, age, sex, mode = c("treadmill", "cycle")) {
  if (missing(sex)) stop("`sex` must be \"male\" or \"female\".", call. = FALSE)
  sex <- check_sex(sex)
  mode <- match.arg(mode)
  if (is.data.frame(vo2max)) vo2max <- vo2max$vo2max_relative
  if (!is.numeric(vo2max) || !is.numeric(age) || length(age) != 1) {
    stop("`vo2max` must be numbers, in mL/kg/min, and `age` one number of years.", call. = FALSE)
  }
  if (age < 20 || age >= 90) {
    stop("The FRIEND reference values are for ages 20 to 89.", call. = FALSE)
  }
  if (any(vo2max > 100, na.rm = TRUE)) {
    stop("`vo2max` must be relative to body mass, in mL/kg/min.", call. = FALSE)
  }

  decade <- 10 * floor(age / 10)
  reference <- friend_reference[
    friend_reference$mode == mode & friend_reference$sex == sex &
      friend_reference$age_group == paste0(decade, "-", decade + 9),
  ]
  tabulated <- unlist(reference[paste0("p", seq(10, 90, 10))])
  percentile <- stats::approx(tabulated, seq(10, 90, 10), vo2max)$y

  out <- tibble::tibble(
    vo2max = vo2max,
    age_group = reference$age_group,
    n = reference$n,
    percentile = percentile,
    position = ifelse(
      vo2max < tabulated[1], "lower than 90% of the group",
      ifelse(
        vo2max > tabulated[9], "higher than 90% of the group", sprintf("higher than %.0f%% of the group", percentile)
      )
    )
  )
  attr(out, "reference") <- reference
  class(out) <- c("whippr_percentile", class(out))
  out
}

#' @export
autoplot.whippr_percentile <- function(object, ...) {
  colours <- whippr_colours()
  reference <- attr(object, "reference")
  tenths <- seq(0.1, 0.9, 0.1)
  edges <- unlist(reference[paste0("p", 100 * tenths)], use.names = FALSE)
  ## a bell curve fitted to the nine percentiles: a normal curve given a smooth skew (Johnson's SU curves), as the
  ## values of some groups are skewed; the percentiles do not say how far the tails reach, and these are kept near
  ## those of a normal curve. Drawn where it is above 1% of its peak, and above 0.
  stretch <- function(a, z) a[1] + exp(a[2]) * sinh((z - a[3]) / (1.5 + exp(a[4])))
  fit <- stats::optim(
    c(edges[5], log(edges[9] - edges[1]), 0, 0), function(a) sum((stretch(a, stats::qnorm(tenths)) - edges)^2),
    control = list(maxit = 10000, reltol = 1e-12)
  )$par
  z <- seq(-5, 5, length.out = 1000)
  ## the density: that of z over the slope of the stretch
  curve <- data.frame(x = stretch(fit, z), y = stats::dnorm(z) / cosh((z - fit[3]) / (1.5 + exp(fit[4]))))
  curve <- curve[curve$y > max(curve$y) / 100 & curve$x > 0, ]
  top <- max(curve$y)
  kept <- !is.na(object$vo2max)
  values <- object$vo2max[kept]
  percentile <- object$percentile[kept]
  ordinal <- function(n) {
    n <- round(n)
    paste0(n, if (n %% 100 %in% 11:13) "th" else c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1])
  }
  place <- ifelse(
    is.na(percentile), ifelse(values < edges[1], "below the 10th percentile", "above the 90th percentile"),
    paste(vapply(percentile, ordinal, character(1)), "percentile")
  )
  ## the area left of a single value; with several values, the curve only
  below <- curve[0, ]
  if (length(values) == 1) {
    below <- rbind(curve[curve$x < values, ], data.frame(x = values, y = stats::approx(curve$x, curve$y, values)$y))
    below <- below[!is.na(below$y), ]
  }
  ## the labels beside each value, on the side of the median that has room, one above the other
  left <- values > edges[5]
  label_y <- top * (1.18 + 0.22 * (seq_along(values) - 1))
  nudge <- ifelse(left, -0.012, 0.012) * diff(range(c(edges, values)))
  area <- function(data, fill) {
    ggplot2::geom_ribbon(ggplot2::aes(x, ymin = 0, ymax = y), data = data, inherit.aes = FALSE, fill = fill)
  }

  ggplot2::ggplot() +
    area(curve, colours[["faint"]]) +
    area(below, colours[["accent"]]) +
    ## the nine percentiles of the registry
    ggplot2::annotate(
      "segment", x = edges, xend = edges, y = 0, yend = stats::approx(curve$x, curve$y, edges)$y,
      colour = colours[["paper"]], linewidth = 0.6
    ) +
    ggplot2::annotate(
      "segment", x = values, xend = values, y = 0, yend = label_y, colour = colours[["ink"]], linewidth = 0.5
    ) +
    ggplot2::annotate(
      "text", x = values + nudge, y = label_y, hjust = as.numeric(left), vjust = 0.2, size = 4.2, fontface = "bold",
      colour = colours[["ink"]], label = place
    ) +
    ggplot2::annotate(
      "text", x = values + nudge, y = label_y, hjust = as.numeric(left), vjust = 1.6, size = 3,
      colour = colours[["muted"]], label = sprintf("%.1f mL/kg/min: %s", values, object$position[kept])
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.03)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::labs(
      title = gas_label("VO2max among the FRIEND reference values", bold = TRUE),
      subtitle = sprintf(
        "%s aged %s, %s, n = %s: a bell curve fitted to its percentiles, the white lines",
        if (reference$sex == "male") "Men" else "Women", sub("-", " to ", reference$age_group),
        if (reference$mode == "cycle") "cycle ergometer" else reference$mode, format(reference$n, big.mark = ",")
      ),
      x = gas_label("VO2max (mL/kg/min)"), y = NULL
    ) +
    theme_whippr() +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(),
      axis.line.y = ggplot2::element_blank()
    )
}
