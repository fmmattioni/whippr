#' ACSM metabolic equations
#'
#' Predicts the VO2 of walking, running, leg cycling, arm cycling and stepping from the speed and grade, the work
#' rate or the stepping rate, with the equations of the American College of Sports Medicine (ACSM). They are meant
#' for steady, submaximal exercise. They give the average VO2 of a group, and a measured VO2 can sit far from them:
#' see `Accuracy`.
#'
#' @param mode `"walking"`, `"running"`, `"leg_cycling"`, `"arm_cycling"` or `"stepping"`.
#' @param speed The speed of walking or running, in m/min (km/h times 1000 / 60).
#' @param grade The grade of the treadmill, as a fraction: 0.05 for 5%. Default to `0`. The equations are for level
#'   and uphill walking and running: a downhill (negative) grade gives an error.
#' @param work_rate The work rate of cycling, in W.
#' @param step_rate The stepping rate, in complete four-cycle steps per minute (Swain, 2000).
#' @param step_height The height of the bench, in m.
#' @param body_mass Body mass, in kg. Needed for cycling; for the other modes it adds VO2 in L/min.
#'
#' @details # Equations
#'
#' The ACSM book is not cited here: each equation is taken from a peer-reviewed paper that prints it. VO2 is in
#' mL/kg/min, the speed in m/min and the grade a fraction. The cycling equations take the work rate in kg·m/min:
#' 1 W is 6.12 kg·m/min, as in Kokkinos et al. (2018). Swain (2000), with 10.8 mL/min per watt for leg cycling, and
#' Mookerjee et al. (2005), with 18 times the watts for arm cycling, take 1 W as 6 kg·m/min: a load term 2% smaller.
#'
#' * **Walking**: `3.5 + 0.1 * speed + 1.8 * speed * grade` (Hall et al., 2004, p. 2130; Ludlow and Weyand, 2016,
#'   Table 2). Hall et al. print the speed in m/s, but their worked example, 88 and 137 kcal for 1600 m walked at
#'   1.41 m/s and run at 2.82 m/s with a body mass of 80 kg (p. 2128), fits m/min, the unit given by Ludlow and Weyand.
#' * **Running**: `3.5 + 0.2 * speed + 0.9 * speed * grade` (Hall et al., 2004, p. 2130).
#' * **Leg cycling**: `7 + 1.8 * work rate / body mass` (Swain, 2000, Eq. 2): 3.5 for rest, 3.5 for pedalling
#'   without a load, and 1.8 mL of oxygen per kg·m of work. It is most accurate at 50 to 60 rpm and reasonably
#'   accurate from 50 to 90 rpm (Swain, 2000).
#' * **Arm cycling**: `3.5 + 3 * work rate / body mass` (Mookerjee et al., 2005, p. 115), stated for 25 to 125 W
#'   (Mookerjee et al., 2005, quoting the ACSM).
#' * **Stepping**: `3.5 + 0.2 * step rate + 1.33 * 1.8 * step height * step rate` (Swain, 2000, Eq. 3): 0.2 for the
#'   movement back and forth, 1.8 for stepping up, and 1.33 to add stepping down. Latin et al. (2001) round
#'   1.33 * 1.8 to 2.4, and give the range of 12 to 30 steps/min and 0.04 to 0.40 m (p. 1785, quoting the ACSM).
#'
#' The ranges of speed for walking and running are in the ACSM book, not checked here.
#'
#' @details # Accuracy
#'
#' How far a measured VO2 sat from the prediction in the studies that tested each equation:
#'
#' * **Walking.** In 24 young adults walking at 1.41 m/s (85 m/min) on a level treadmill, the equation gave 3.8% less
#'   than measured on average, and single participants were within ±68.7 kJ over 1600 m (±2 SD), about 20% of the 340 kJ
#'   measured (Hall et al., 2004). Across the means of adult groups of the literature, walking on the level, it gave
#'   less than measured for nearly every value, with a standard error of estimate (SEE) of 2.69
#'   mL/kg/min (Ludlow and Weyand, 2016). Walking at 80 m/min up a grade, it gave 1.5 mL/kg/min more than measured
#'   (27.1 against 25.6), with an SEE of 0.94 mL/kg/min (28 students; Solheim et al., 2014).
#' * **Running.** In the same 24 adults running at 2.82 m/s (169 m/min) on the level, the equation gave 4.3% more than
#'   measured on average, and single participants were within ±92.1 kJ over 1600 m, about 19% of the 481 kJ measured
#'   (Hall et al., 2004).
#' * **Leg cycling.** No test of this equation at steady state was among the papers read for whippr. At the peak of
#'   graded tests, where it is often used to estimate VO2max, it gave 15.5% more than measured on average (11.2% in
#'   men, 23.8% in women; 5100 adults aged 18 to 87; Kokkinos et al., 2018): the equation assumes a steady state that
#'   is not reached at the peak of a test.
#' * **Arm cycling.** In 60 active women it gave less than measured at every work rate from 0 to 40 W, by 28% on
#'   average. In 20 of them, the measured VO2 was between 0.5 mL/kg/min below and 11.8 above the prediction (95%
#'   limits of agreement), and during 30 minutes at 8 to 24 W it was 15 to 36% above it (13 women; Mookerjee et al.,
#'   2005). Most of these work rates are below the stated range.
#' * **Stepping.** In 55 adults aged 19 to 35, stepping at 20 and 25 steps/min on benches of 0.1 to 0.3 m, it gave
#'   0.6 mL/kg/min less than measured on average (0.2 to 1.1 by stage), with an SEE of 1.7 mL/kg/min (Latin et al.,
#'   2001).
#'
#' @return a [tibble][tibble::tibble-package] with one row per value: the inputs the equation uses (`speed` and
#'   `grade`, `work_rate`, or `step_rate` and `step_height`), `body_mass` when given, `vo2_relative` (mL/kg/min), and
#'   `vo2_absolute` (L/min) when `body_mass` is given.
#'
#' @references
#' Hall, C., Figueroa, A., Fernhall, B., & Kanaley, J. A. (2004). Energy expenditure of walking and running:
#' comparison with prediction equations. Medicine & Science in Sports & Exercise, 36(12), 2128-2134.
#' \doi{10.1249/01.mss.0000147584.87788.0e}
#'
#' Kokkinos, P., Kaminsky, L. A., Arena, R., Zhang, J., & Myers, J. (2018). A new generalized cycle ergometry equation
#' for predicting maximal oxygen uptake: the Fitness Registry and the Importance of Exercise National Database
#' (FRIEND). European Journal of Preventive Cardiology, 25(10), 1077-1082. \doi{10.1177/2047487318772667}
#'
#' Latin, R. W., Berg, K., Kissinger, K., Sinnett, A., & Parks, L. (2001). The accuracy of the ACSM stair-stepping
#' equation. Medicine & Science in Sports & Exercise, 33(10), 1785-1788. \doi{10.1097/00005768-200110000-00026}
#'
#' Ludlow, L. W., & Weyand, P. G. (2016). Energy expenditure during level human walking: seeking a simple and accurate
#' predictive solution. Journal of Applied Physiology, 120(5), 481-494. \doi{10.1152/japplphysiol.00864.2015}
#'
#' Mookerjee, S., Surmacz, C., Till, M., & Weller, B. (2005). Validation of an equation for predicting energy cost of
#' arm ergometry in women. European Journal of Applied Physiology, 95(2-3), 115-120. \doi{10.1007/s00421-005-1397-1}
#'
#' Solheim, T. J., Keller, B. G., & Fountaine, C. J. (2014). VO2 reserve vs. heart rate reserve during moderate
#' intensity treadmill exercise. International Journal of Exercise Science, 7(4), 311-317. \doi{10.70252/lmxo6754}
#'
#' Swain, D. P. (2000). Energy cost calculations for exercise prescription: an update. Sports Medicine, 30(1), 17-22.
#' \doi{10.2165/00007256-200030010-00002}
#'
#' @export
#'
#' @examples
#' ## walking at 5 km/h up a 5% grade
#' acsm_vo2("walking", speed = 5 * 1000 / 60, grade = 0.05)
#'
#' ## running at 10, 12 and 14 km/h on the level, for a runner of 70 kg
#' acsm_vo2("running", speed = c(10, 12, 14) * 1000 / 60, body_mass = 70)
#'
#' ## leg cycling from 50 to 200 W, for a cyclist of 75 kg
#' acsm_vo2("leg_cycling", work_rate = seq(50, 200, by = 50), body_mass = 75)
#'
#' ## stepping at 24 steps/min on a bench of 0.2 m
#' acsm_vo2("stepping", step_rate = 24, step_height = 0.2)
acsm_vo2 <- function(
  mode = c("walking", "running", "leg_cycling", "arm_cycling", "stepping"),
  speed = NULL,
  grade = 0,
  work_rate = NULL,
  step_rate = NULL,
  step_height = NULL,
  body_mass = NULL
) {
  mode <- match.arg(mode)
  inputs <- switch(mode,
    walking = , running = list(speed = speed, grade = grade),
    leg_cycling = , arm_cycling = list(work_rate = work_rate, body_mass = body_mass),
    stepping = list(step_rate = step_rate, step_height = step_height)
  )
  missing <- names(inputs)[vapply(inputs, is.null, logical(1))]
  if (length(missing) > 0) {
    stop("The ", mode, " equation needs `", paste(missing, collapse = "` and `"), "`.", call. = FALSE)
  }
  if (any(inputs$grade > 1, na.rm = TRUE)) stop("`grade` is a fraction: 0.05 for a 5% grade.", call. = FALSE)
  if (any(inputs$grade < 0, na.rm = TRUE)) {
    stop("`grade` must be 0 or more: the equations are for level and uphill walking and running.", call. = FALSE)
  }
  inputs$body_mass <- body_mass
  out <- tibble::as_tibble(inputs)

  out$vo2_relative <- switch(mode,
    walking = 3.5 + 0.1 * out$speed + 1.8 * out$speed * out$grade,
    running = 3.5 + 0.2 * out$speed + 0.9 * out$speed * out$grade,
    ## the work rate in kg·m/min per kg of body mass
    leg_cycling = 7 + 1.8 * out$work_rate * 6.12 / out$body_mass,
    arm_cycling = 3.5 + 3 * out$work_rate * 6.12 / out$body_mass,
    stepping = 3.5 + 0.2 * out$step_rate + 1.33 * 1.8 * out$step_height * out$step_rate
  )
  if (!is.null(body_mass)) out$vo2_absolute <- out$vo2_relative * out$body_mass / 1000
  out
}
