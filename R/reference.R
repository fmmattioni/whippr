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
#'   \item{n}{The number of people.}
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
#' Gives the percentile of a VO2max among people of the same sex and age group in the FRIEND registry
#' ([friend_reference]).
#'
#' @param vo2max The VO2max relative to body mass, in mL/kg/min: numbers, or the result of [vo2_max()] (its
#' `VO2max_relative` column).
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
#' each laboratory should choose the one that best reflects the people it tests (Takken et al., 2019). The FRIEND
#' values are not norms for athletes.
#'
#' @return a [tibble][tibble::tibble-package] with one row per VO2max: `vo2max`, `age_group`, `n` (the people in
#' the reference group), `percentile`, and `position` (`"below the 10th percentile"`, `"between the 10th and the
#' 90th percentile"` or `"above the 90th percentile"`).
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
#' vo2max_percentile(30, age = 52, sex = "female", mode = "cycle")
vo2max_percentile <- function(vo2max, age, sex = c("male", "female"), mode = c("treadmill", "cycle")) {
  sex <- match.arg(sex)
  mode <- match.arg(mode)
  if (is.data.frame(vo2max)) vo2max <- vo2max$VO2max_relative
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

  tibble::tibble(
    vo2max = vo2max,
    age_group = reference$age_group,
    n = reference$n,
    percentile = percentile,
    position = ifelse(
      vo2max < tabulated[1], "below the 10th percentile",
      ifelse(vo2max > tabulated[9], "above the 90th percentile", "between the 10th and the 90th percentile")
    )
  )
}
