## test-retest coefficients of variation (%) of each measure, from the sources in Details of incremental_compare()
compare_cv <- c(vo2max_absolute = 2.5, vo2max_relative = 2.5, work_rate_peak = 1.7, GET = 6.8, RCP = 5.7)

#' Compare two incremental tests
#'
#' Compares two incremental tests of the same athlete (for example before and after a training block): the change in
#' VO2max, in peak work rate and in the VO2 at the thresholds, and whether each change is larger than two tests
#' differ by when nothing changed.
#'
#' A value moves between two tests even when fitness did not change, by the day-to-day variation of the athlete and the
#' error of the measurement. Each change is therefore given with an interval, change ± z × \eqn{\sqrt{2}}{sqrt(2)} ×
#' typical error, where the typical error is the coefficient of variation (`cv`) times the value before: when nothing
#' changed, the difference between two tests of the same athlete scatters by \eqn{\sqrt{2}}{sqrt(2)} typical errors
#' (Hopkins, 2000). The `verdict` is
#' `"beyond the noise"` when the whole interval lies beyond the smallest worthwhile change (`swc`; beyond zero by
#' default), and `"within the noise"` otherwise. At the default 90%, an unchanged value is called beyond the noise in
#' 10% of comparisons. A change within the noise is not a sign that nothing changed: one pair of tests cannot tell.
#' Graded words such as "likely" are not used, because they read a confidence interval as the probability of the true
#' change (Sainani, 2018).
#'
#' @param before,after The results of [vo2_max()] or [perform_max()] for the two tests.
#' @param thresholds_before,thresholds_after The VO2 at the thresholds of each test, as a named vector in the unit of
#'   VO2, for example `c(GET = 2000, RCP = 2900)`. Thresholds found in both are compared. Default to `NULL`.
#' @param cv The test-retest coefficient of variation (%): one number for every measure, or a named vector that adds
#'   to or replaces the defaults, for example `c(RCP = 4, VT1 = 6)`. See `Details`.
#' @param swc The smallest worthwhile change, in % of the value before. Default to `0`.
#' @param level The confidence level of the interval. Default to `0.9`.
#'
#' @details # Default coefficients of variation
#'
#' The best `cv` is the one of your own lab: your analyzer, protocol, averaging and participants. Measure it from tests
#' repeated over a short time, a few days apart, with no true change in between (Hopkins, 2000). The defaults are
#' typical errors expressed as a percentage of the value, from the studies below, each from a small group, so read them
#' as a rough guide.
#'
#' * **VO2max, absolute: 2.5%.** Knaier et al. (2019), Table 3: 13 young athletes (8 men, 5 women), cycling ramps
#'   of 25 W/min (20 for the women), highest 30 s, on two days at the same time of day.
#' * **VO2max, relative: 2.5%.** Martin-Rincon et al. (2019), Table 4: 2.0 and 2.5% in two groups of 9 participants of
#'   the same fitness (about 49 mL/kg/min), with 30-s averages.
#' * **Peak work rate: 1.7%.** Knaier et al. (2019), Table 3, as above.
#' * **GET: 6.8%.** Amann et al. (2004), Table 5: the VO2 at the V-slope threshold, in 20 trained male cyclists, ramp
#'   of 25 W/min, 48 h apart.
#' * **RCP: 5.7%.** Caen et al. (2022), Table 3: the VO2 at the RCP, in 10 active women, ramp of 30 W/min, 4 weeks
#'   apart.
#'
#' Other values show how much the noise depends on the participants and the lab:
#'
#' * **VO2max.** Martin-Rincon et al. (2019, Table 2) found 2.2% in 11 endurance-trained participants tested twice on
#'   the same day, and 6.8% in 62 participants of a wide range of fitness tested at least 48 h apart, each group on its
#'   own analyzer; with fitness matched, the two analyzers gave the same (2.0 and 2.5%), so the difference came from the
#'   participants. Katch et al. (1982) found 5.6% in 5 trained runners over 8 to 20 tests in 2 to 4 weeks, 90% of it
#'   biological variation rather than error of the equipment. Kuipers et al. (1985) found 7.9% in 10 active men tested
#'   every week for 9 to 12 months. Amann et al. (2004) found 2.7%.
#' * **Peak work rate.** About 1 to 2% in trained male cyclists (Hopkins et al., 2001, Table VIII), 2.6% in Amann et
#'   al. (2004), and 5.0% over a year in Kuipers et al. (1985). Across studies, VO2peak varied 1.5 times as much as
#'   the peak work rate of the same test (Hopkins et al., 2001, Table X).
#' * **Thresholds.** Amann et al. (2004) found 5.5% for the VO2 at the threshold of VE/VO2, and 10.6% at the first rise
#'   of VE/VCO2 (closer to the RCP). The thresholds have no default under other names: give one in `cv`, or their
#'   `verdict` is `NA`.
#'
#' Compare tests averaged the same way: the highest VO2 falls as the average gets longer (Martin-Rincon et al.,
#' 2019). A warning says so when the `averaging` of the two results differs.
#'
#' @return a [tibble][tibble::tibble-package] with one row per measure found in both tests: `measure`, `before`,
#'   `after`, `change`, `change_percent`, the interval of the change (`change_low`, `change_high`), the `cv` (%) it
#'   was computed with, the `noise` (`sqrt(2)` times the typical error: the usual difference between two tests when
#'   nothing changed), the `ratio` of the change to that noise (at 1, the change is as large as two tests usually
#'   differ by anyway) and the `verdict`. The units are those of the results: VO2 as in the file, relative VO2 per kg,
#'   work rate in W.
#'
#' @references
#' Amann, M., Subudhi, A. W., Walker, J., Eisenman, P., Shultz, B., & Foster, C. (2004). An evaluation of the
#' predictive validity and reliability of ventilatory threshold. Medicine & Science in Sports & Exercise, 36(10),
#' 1716-1722. \doi{10.1249/01.MSS.0000142305.18543.34}
#'
#' Caen, K., Bourgois, J. G., Stassijns, E., & Boone, J. (2022). A longitudinal study on the interchangeable use of
#' whole-body and local exercise thresholds in cycling. European Journal of Applied Physiology, 122(7), 1657-1670.
#' \doi{10.1007/s00421-022-04942-2}
#'
#' Hopkins, W. G. (2000). Measures of reliability in sports medicine and science. Sports Medicine, 30(1), 1-15.
#' \doi{10.2165/00007256-200030010-00001}
#'
#' Hopkins, W. G., Schabort, E. J., & Hawley, J. A. (2001). Reliability of power in physical performance tests.
#' Sports Medicine, 31(3), 211-234. \doi{10.2165/00007256-200131030-00005}
#'
#' Katch, V. L., Sady, S. S., & Freedson, P. (1982). Biological variability in maximum aerobic power. Medicine &
#' Science in Sports & Exercise, 14(1), 21-25. \doi{10.1249/00005768-198201000-00004}
#'
#' Knaier, R., Niemeyer, M., Wagner, J., Infanger, D., Hinrichs, T., Klenk, C., Frutig, S., Cajochen, C., &
#' Schmidt-Trucksass, A. (2019). Which cutoffs for secondary VO2max criteria are robust to diurnal variations?
#' Medicine & Science in Sports & Exercise, 51(5), 1006-1013. \doi{10.1249/MSS.0000000000001869}
#'
#' Kuipers, H., Verstappen, F. T. J., Keizer, H. A., Geurten, P., & van Kranenburg, G. (1985). Variability of aerobic
#' performance in the laboratory and its physiologic correlates. International Journal of Sports Medicine, 6(4),
#' 197-201. \doi{10.1055/s-2008-1025839}
#'
#' Martin-Rincon, M., Gonzalez-Henriquez, J. J., Losa-Reyna, J., Perez-Suarez, I., Ponce-Gonzalez, J. G., de La
#' Calle-Herrero, J., Perez-Valera, M., Perez-Lopez, A., Curtelin, D., Cherouveim, E. D., Morales-Alamo, D., & Calbet,
#' J. A. L. (2019). Impact of data averaging strategies on VO2max assessment: mathematical modelling and reliability.
#' Scandinavian Journal of Medicine & Science in Sports, 29(10), 1473-1488. \doi{10.1111/sms.13495}
#'
#' Sainani, K. L. (2018). The problem with "magnitude-based inference". Medicine & Science in Sports & Exercise,
#' 50(10), 2166-2176. \doi{10.1249/MSS.0000000000001645}
#'
#' @export
#'
#' @examples
#' ## two ramp tests, the second after training: a higher VO2max and a later threshold
#' ramp <- function(vo2max, seed) {
#'   simulate_vo2(c(240, 840), c(20, 20), c(20, 370), vo2max = vo2max, seed = seed) |>
#'     vo2_max(
#'       incremental_type = "ramp", has_baseline = TRUE, baseline_length = 240, work_rate_magic = TRUE,
#'       baseline_intensity = 20, ramp_increase = 25, verbose = FALSE
#'     )
#' }
#' incremental_compare(
#'   ramp(3300, 1), ramp(3600, 2),
#'   thresholds_before = c(GET = 1900, RCP = 2700), thresholds_after = c(GET = 2050, RCP = 2950)
#' )
incremental_compare <- function(
  before,
  after,
  thresholds_before = NULL,
  thresholds_after = NULL,
  cv = NULL,
  swc = 0,
  level = 0.9
) {
  maximal <- c("vo2max_absolute", "vo2max_relative", "work_rate_peak")
  is_max <- function(x) is.data.frame(x) && nrow(x) == 1 && all(maximal %in% names(x))
  if (!is_max(before) || !is_max(after)) {
    stop("`before` and `after` must each be the result of `vo2_max()` or `perform_max()`.", call. = FALSE)
  }
  is_named <- function(x) is.null(x) || (is.numeric(x) && !is.null(names(x)) && all(names(x) != ""))
  if (!is_named(thresholds_before) || !is_named(thresholds_after)) {
    stop("The thresholds must be named numbers, for example `c(GET = 2000, RCP = 2900)`.", call. = FALSE)
  }
  if (!is.null(cv) && (!is.numeric(cv) || anyNA(cv) || any(cv <= 0) || (length(cv) > 1 && !is_named(cv)))) {
    stop("`cv` must be one positive number or a named vector of them.", call. = FALSE)
  }
  if (!is.numeric(level) || length(level) != 1 || is.na(level) || level <= 0 || level >= 1) {
    stop("`level` must be one number between 0 and 1, for example 0.9.", call. = FALSE)
  }
  if (!is.numeric(swc) || length(swc) != 1 || is.na(swc) || swc < 0) {
    stop("`swc` must be one number of 0 or more, in % of the value before.", call. = FALSE)
  }
  if (!identical(before$averaging, after$averaging)) {
    warning(
      "The two tests were averaged differently (", before$averaging, ", ", after$averaging, "): their VO2max are ",
      "not comparable.", call. = FALSE
    )
  }

  value_before <- c(unlist(before[maximal]), thresholds_before)
  value_after <- c(unlist(after[maximal]), thresholds_after)
  ## VO2 in L/min in one test and in mL/min in the other cannot be compared
  vo2s <- intersect(c("vo2max_absolute", "GET", "RCP"), intersect(names(value_before), names(value_after)))
  in_litres <- c(value_before[vo2s], value_after[vo2s]) < 20
  if (any(in_litres, na.rm = TRUE) && !all(in_litres, na.rm = TRUE)) {
    stop("The VO2 values of the two tests are in different units (L/min and mL/min).", call. = FALSE)
  }
  measures <- intersect(names(value_before)[!is.na(value_before)], names(value_after)[!is.na(value_after)])
  unknown <- setdiff(names(cv), measures)
  if (length(unknown) > 0) {
    warning("`cv` names no measure found in both tests: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
  }
  value_before <- unname(value_before[measures])
  value_after <- unname(value_after[measures])
  cvs <- if (length(cv) == 1 && is.null(names(cv))) {
    rep(cv, length(measures))
  } else {
    unname(replace(compare_cv, names(cv), cv)[measures])
  }

  ## when nothing changed, the difference of two tests scatters by sqrt(2) typical errors (Hopkins, 2000)
  ## (not named `noise`: inside `tibble()` a name refers to the column that was just made)
  noise_sd <- sqrt(2) * cvs / 100 * value_before
  half_width <- stats::qnorm(1 - (1 - level) / 2) * noise_sd
  difference <- value_after - value_before
  worthwhile <- swc / 100 * value_before
  beyond <- difference - half_width > worthwhile | difference + half_width < -worthwhile
  tibble::tibble(
    measure = measures,
    before = value_before,
    after = value_after,
    change = difference,
    change_percent = 100 * difference / value_before,
    change_low = difference - half_width,
    change_high = difference + half_width,
    cv = cvs,
    noise = noise_sd,
    ratio = difference / noise_sd,
    verdict = ifelse(beyond, "beyond the noise", "within the noise")
  )
}
