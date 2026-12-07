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
#' @param sex `"male"` or `"female"`.
#' @param mode `"treadmill"` or `"cycle"`: the mode of the test.
#'
#' @details
#' The percentile is read between the tabulated percentiles, from the 10th to the 90th. Below the 10th or above the
#' 90th it is not known, and `position` says so.
#'
#' The registry is of adults in the United States without known cardiovascular or chronic obstructive lung
#' disease, tested in 34 laboratories with their own protocols. No set of reference values suits every population:
#' each laboratory should choose the one that best reflects the population it tests (Takken et al., 2019). The
#' FRIEND values are not norms for athletes.
#'
#' **The plot.** [autoplot()] draws the percentile curve of the reference group: its nine tabulated percentiles
#' against VO2max, joined by straight lines, with each value marked on it. This is the distribution as the registry
#' gives it, and the lines are how the percentile is read. A smooth density is not drawn: it would need a shape for
#' the distribution, which nine percentiles do not give, least of all below the 10th and above the 90th percentile,
#' where the curve stops. Where the curve is steep, many of the group lie close together and a small difference in
#' VO2max moves the percentile a lot.
#'
#' @return a `whippr_percentile` [tibble][tibble::tibble-package] with one row per VO2max: `vo2max`, `age_group`,
#' `n` (the size of the reference group), `percentile`, and `position` (`"below the 10th percentile"`, `"between
#' the 10th and the 90th percentile"` or `"above the 90th percentile"`). The row of [friend_reference] that was used
#' is in the `reference` attribute.
#'
#' @references
#' Kaminsky, L. A., Arena, R., Myers, J., Peterman, J. E., Bonikowske, A. R., Harber, M. P., Medina Inojosa, J. R.,
#' Lavie, C. J., & Squires, R. W. (2022). Updated reference standards for cardiorespiratory fitness measured with
#' cardiopulmonary exercise testing: data from the Fitness Registry and the Importance of Exercise National Database
#' (FRIEND). Mayo Clinic Proceedings, 97(2), 285-293. \doi{10.1016/j.mayocp.2021.08.020}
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
vo2max_percentile <- function(vo2max, age, sex = c("male", "female"), mode = c("treadmill", "cycle")) {
  sex <- match.arg(sex)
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
      vo2max < tabulated[1], "below the 10th percentile",
      ifelse(vo2max > tabulated[9], "above the 90th percentile", "between the 10th and the 90th percentile")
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
  curve <- data.frame(x = unlist(reference[paste0("p", seq(10, 90, 10))]), y = seq(10, 90, 10))
  placed <- data.frame(x = object$vo2max, y = object$percentile)[!is.na(object$vo2max), ]
  known <- !is.na(placed$y)
  ## a value outside the curve is drawn at its VO2max, level with the end of the curve it lies beyond
  placed$y[!known] <- ifelse(placed$x[!known] < curve$x[1], 10, 90)
  ordinal <- function(n) {
    n <- round(n)
    paste0(n, if (n %% 100 %in% 11:13) "th" else c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1])
  }
  place <- ifelse(known, paste(vapply(placed$y, ordinal, character(1)), "percentile"), sub(" percentile", "", sub(
    "the ", "", object$position[!is.na(object$vo2max)]
  )))
  ## the label on the side of the curve that is empty: left of the value above the curve, right of it below
  left <- placed$y > 50
  width <- diff(range(c(curve$x, placed$x)))

  ggplot2::ggplot(curve, ggplot2::aes(x, y)) +
    ggplot2::geom_line(colour = colours[["curve"]], linewidth = 0.9) +
    ggplot2::geom_point(shape = 21, size = 2, stroke = 0.8, colour = colours[["curve"]], fill = colours[["paper"]]) +
    ggplot2::annotate(
      "segment", x = placed$x, xend = placed$x, y = -14, yend = placed$y, colour = colours[["accent"]], linewidth = 0.5,
      linetype = "22"
    ) +
    ggplot2::annotate(
      "point", x = placed$x, y = placed$y, shape = 21, size = 3.6, stroke = 1.1, colour = colours[["paper"]],
      fill = ifelse(known, colours[["accent"]], colours[["muted"]])
    ) +
    ## two lines beside each value: above its level left of the curve, below it right of the curve
    ggplot2::annotate(
      "text", x = placed$x + ifelse(left, -0.025, 0.025) * width, y = placed$y, hjust = as.numeric(left),
      vjust = ifelse(left, -1.6, 1.4), size = 4.2, fontface = "bold", colour = colours[["ink"]], label = place
    ) +
    ggplot2::annotate(
      "text", x = placed$x + ifelse(left, -0.025, 0.025) * width, y = placed$y, hjust = as.numeric(left),
      vjust = ifelse(left, -0.6, 3.8), size = 3, colour = colours[["muted"]],
      label = sprintf("%.1f mL/kg/min", placed$x)
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.12)) +
    ## room under the 10th and above the 90th percentile for the labels of the values beyond the curve
    ggplot2::scale_y_continuous(breaks = seq(10, 90, 20), limits = c(-14, 108), expand = c(0, 0)) +
    ggplot2::labs(
      title = gas_label("VO2max among the FRIEND reference values", bold = TRUE),
      subtitle = sprintf(
        "%s aged %s, %s, n = %s: the tabulated percentiles, joined by straight lines",
        if (reference$sex == "male") "Men" else "Women", sub("-", " to ", reference$age_group),
        if (reference$mode == "cycle") "cycle ergometer" else reference$mode, format(reference$n, big.mark = ",")
      ),
      x = gas_label("VO2max (mL/kg/min)"), y = "Percentile of the reference group"
    ) +
    theme_whippr()
}
