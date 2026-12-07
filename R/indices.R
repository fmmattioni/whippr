#' Indices of an incremental test
#'
#' Calculates the indices of ventilatory efficiency, of the cardiovascular response and of the breathing pattern
#' of an incremental test, with their predicted values where an equation is published.
#'
#' @param .data The data of an incremental test, retrieved either from `incremental_normalize()` or
#' `detect_outliers()`.
#' @param vo2_column,vco2_column,ve_column The names (quoted) of the columns of the oxygen uptake, the carbon
#' dioxide output and the ventilation. Default to `"VO2"`, `"VCO2"` and `"VE"`.
#' @param heart_rate_column,rf_column The names (quoted) of the columns of the heart rate and the breathing
#' frequency. Default to `NULL`: the indices that need them are left out, as they are when the column has no
#' values.
#' @param vo2_get,vo2_rcp The VO2 at the gas exchange threshold and at the respiratory compensation point, which
#' you have identified, in the unit of the file. Default to `NULL`.
#' @param age,sex,height The age (years), sex (`"male"` or `"female"`) and height (cm), for the predicted values.
#' @param heart_rate_rest The heart rate at rest, for the heart rate reserve.
#' @param mvv The maximal voluntary ventilation, in L/min, for the breathing reserve.
#'
#' @details
#' Only the test itself is analysed (not the baseline or the recovery), without the outliers. An index is given
#' when the data and the inputs it needs are there.
#'
#' **Ventilatory efficiency**
#'
#' * `OUES`, the oxygen uptake efficiency slope (Baba et al., 1996): the slope of VO2 (mL/min) against the
#'   logarithm of VE (L/min), from five-breath moving averages, over the whole test and over its first 90%. The two
#'   did not differ in Baba et al. (1996). No reference equation is printed in the papers read for this package.
#' * `VE/VCO2 slope`: the slope of VE against VCO2 (both in L/min), from 10-s averages, over the whole test as
#'   recommended in patients (Guazzi et al., 2012, 2016), and up to the respiratory compensation point as in
#'   healthy adults (Sun et al., 2002), after which VE rises faster. Averages of 10 to 60 s gave the same slope;
#'   the breaths themselves gave a lower one (Arena et al., 2003).
#' * `VE/VCO2 nadir`: the lowest mean of three consecutive 30-s averages of VE/VCO2, and `VE/VCO2 at GET`: the mean
#'   over the minute from the gas exchange threshold on (Sun et al., 2002). Sun et al. (2002) found the nadir no
#'   different from the value at the threshold and less variable than the slope, and it needs no threshold.
#'
#' The predicted values are those of Sun et al. (2002), from 474 healthy adults aged 17 to 78, with the
#' ventilation of the apparatus dead space taken off; the upper limit of normal is the predicted value plus 1.66
#' standard deviations (3.03 for the slope, 2.43 for the nadir, 2.39 at the threshold). Their slope runs from the
#' start of exercise to the ventilatory compensation point, so it is predicted for the slope up to the RCP only:
#'
#' * slope = 34.38 + 0.082 age - 0.0723 height
#' * nadir = 27.94 + 0.108 age + 0.97 (if female) - 0.0376 height
#' * at the threshold = 28.25 + 0.105 age + 1.00 (if female) - 0.0375 height
#'
#' **Cardiovascular**
#'
#' * `dVO2/dWR`: the slope of VO2 against the work rate over the whole of a ramp test (Guazzi et al., 2012). It is
#'   about 10 mL/min/W whatever the age, sex or height (Balady et al., 2010). Not given for step tests.
#' * `O2 pulse`: VO2 over heart rate, in the 30 s of the highest VO2.
#' * `peak heart rate`, and `heart rate reserve used`: the rise of heart rate from rest to peak as a percentage of
#'   the rise to 220 - age (Brubaker and Kitzman, 2011).
#' * `heart rate recovery, 1 min`: the fall of heart rate in the first minute after the end of the test, which
#'   needs the recovery in the data (`test_end` in `incremental_normalize()`).
#'
#' **Breathing**
#'
#' * `peak breathing frequency`: the highest 10-s average (Nicolo et al., 2017).
#' * `breathing reserve`: 1 - peak VE / MVV, with the peak VE from the highest 30-s average (Balady et al., 2010).
#'
#' **Clinical cut-offs.** These come from patients, and are given here only to be recognised: a VE/VCO2 slope above
#' 34 marks a worse prognosis in heart failure (Balady et al., 2010); a heart rate reserve used below 80% marks
#' chronotropic incompetence, and a heart rate recovery of 12 beats or less at one minute is abnormal (Brubaker and
#' Kitzman, 2011; Guazzi et al., 2016); a breathing reserve below 15% marks a ventilatory limitation (Balady et al.,
#' 2010). They do not transfer to athletes: athletes may have a breathing reserve below 15% without disease
#' (Balady et al., 2010), and their heart rate can fall by 30 to 50 beats in the first minute (Brubaker and
#' Kitzman, 2011).
#'
#' @return a [tibble][tibble::tibble-package] with one row per index: `index`, `value`, `unit` and `predicted`.
#'
#' @references
#' Arena, R., Myers, J., Aslam, S. S., Varughese, E. B., & Peberdy, M. A. (2003). Technical considerations related
#' to the minute ventilation/carbon dioxide output slope in patients with heart failure. Chest, 124(2), 720-727.
#' \doi{10.1378/chest.124.2.720}
#'
#' Baba, R., Nagashima, M., Goto, M., Nagano, Y., Yokota, M., Tauchi, N., & Nishibata, K. (1996). Oxygen uptake
#' efficiency slope: a new index of cardiorespiratory functional reserve derived from the relation between oxygen
#' uptake and minute ventilation during incremental exercise. Journal of the American College of Cardiology, 28(6),
#' 1567-1572. \doi{10.1016/S0735-1097(96)00412-3}
#'
#' Balady, G. J., Arena, R., Sietsema, K., et al. (2010). Clinician's guide to cardiopulmonary exercise testing in
#' adults: a scientific statement from the American Heart Association. Circulation, 122(2), 191-225.
#' \doi{10.1161/CIR.0b013e3181e52e69}
#'
#' Brubaker, P. H., & Kitzman, D. W. (2011). Chronotropic incompetence: causes, consequences, and management.
#' Circulation, 123(9), 1010-1020. \doi{10.1161/CIRCULATIONAHA.110.940577}
#'
#' Guazzi, M., Adams, V., Conraads, V., et al. (2012). Clinical recommendations for cardiopulmonary exercise testing
#' data assessment in specific patient populations. Circulation, 126(18), 2261-2274.
#' \doi{10.1161/CIR.0b013e31826fb946}
#'
#' Guazzi, M., Arena, R., Halle, M., Piepoli, M. F., Myers, J., & Lavie, C. J. (2016). 2016 focused update: clinical
#' recommendations for cardiopulmonary exercise testing data assessment in specific patient populations. Circulation,
#' 133(24), e694-e711. \doi{10.1161/CIR.0000000000000406}
#'
#' Nicolo, A., Massaroni, C., & Passfield, L. (2017). Respiratory frequency during exercise: the neglected
#' physiological measure. Frontiers in Physiology, 8, 922. \doi{10.3389/fphys.2017.00922}
#'
#' Sun, X. G., Hansen, J. E., Garatachea, N., Storer, T. W., & Wasserman, K. (2002). Ventilatory efficiency during
#' exercise in healthy subjects. American Journal of Respiratory and Critical Care Medicine, 166(11), 1443-1448.
#' \doi{10.1164/rccm.2202033}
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
#' ramp <- detect_outliers(ramp, test_type = "incremental", verbose = FALSE)
#' incremental_indices(ramp, heart_rate_column = "HR", age = 30, sex = "male", height = 180)
incremental_indices <- function(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  ve_column = "VE",
  heart_rate_column = NULL,
  rf_column = NULL,
  vo2_get = NULL,
  vo2_rcp = NULL,
  age = NULL,
  sex = NULL,
  height = NULL,
  heart_rate_rest = NULL,
  mvv = NULL
) {
  if (is.null(attr(.data, "normalized"))) {
    stop(
      "It looks like you did not normalize your incremental data. Did you forget to use `incremental_normalize()`?",
      call. = FALSE
    )
  }
  columns <- c(vo2_column, vco2_column, ve_column, heart_rate_column, rf_column)
  unknown <- setdiff(columns, names(.data))
  if (length(unknown) > 0) {
    stop("It looks like the column ", paste(unknown, collapse = ", "), " does not exist.", call. = FALSE)
  }
  if (!is.null(sex)) sex <- match.arg(sex, c("male", "female"))

  ## the breaths with VO2 in mL/min and VCO2 and VE in L/min, as in the papers
  kept <- if ("outlier" %in% names(.data)) !.data$outlier else rep(TRUE, nrow(.data))
  per_litre <- if (in_litres(.data, vo2_column)) 1 else 1000
  ve_per_litre <- if (grepl("^ml", tolower(unit_of(.data, ve_column)))) 1000 else 1
  all_breaths <- data.frame(
    time = .data[[attr(.data, "time_column")]],
    vo2 = .data[[vo2_column]] * 1000 / per_litre,
    vco2 = .data[[vco2_column]] / per_litre,
    ve = .data[[ve_column]] / ve_per_litre
  )
  ## a column without values (some carts write zeros when no heart rate is recorded) is left out
  recorded <- function(column) !is.null(column) && any(.data[[column]] > 0, na.rm = TRUE)
  has_hr <- recorded(heart_rate_column)
  has_rf <- recorded(rf_column)
  if (has_hr) all_breaths$hr <- .data[[heart_rate_column]]
  if (has_rf) all_breaths$rf <- .data[[rf_column]]
  in_test <- .data$protocol_phase %in% c("ramp", "step")
  breaths <- all_breaths[in_test & kept, ]
  breaths <- breaths[stats::complete.cases(breaths[c("time", "vo2", "vco2", "ve")]), ]
  start <- if (isTRUE(attr(.data, "has_baseline"))) 0 else min(breaths$time)
  end <- max(breaths$time)
  seconds <- as.data.frame(interpolate(breaths))
  ## the time at which a VO2, in the unit of the file, is first reached
  reached <- function(vo2) {
    time_of_vo2(data.frame(time = breaths$time - start, vo2 = breaths$vo2), vo2 * 1000 / per_litre) + start
  }

  ## each index is added to this environment as it is calculated
  found <- new.env()
  found$rows <- list()
  add <- function(index, value, unit, predicted = NA_real_) {
    found$rows[[length(found$rows) + 1]] <- data.frame(index = index, value = value, unit = unit, predicted = predicted)
  }
  slope <- function(x, y) straight_line(x, y)[["slope"]]
  predicted <- function(constant, per_age, if_female, per_height) {
    if (is.null(age) || is.null(sex) || is.null(height)) return(NA_real_)
    constant + per_age * age + if_female * (sex == "female") + per_height * height
  }

  # ventilatory efficiency -------------------------------------------------------------------------------
  smoothed <- as.data.frame(rolling_rows(breaths[c("time", "vo2", "ve")], 5))
  oues <- function(until) {
    rows <- smoothed$time <= until
    slope(log10(smoothed$ve[rows]), smoothed$vo2[rows])
  }
  add("OUES", oues(end), "mL/min per log10(L/min)")
  add("OUES, first 90% of the test", oues(start + 0.9 * (end - start)), "mL/min per log10(L/min)")

  ten <- as.data.frame(perform_average(seconds, type = "bin", bins = 10))
  ## Sun et al. (2002) predicted the slope up to the ventilatory compensation point, not over the whole test
  add("VE/VCO2 slope", slope(ten$vco2, ten$ve), "")
  if (!is.null(vo2_rcp)) {
    to_rcp <- ten$time <= reached(vo2_rcp)
    add(
      "VE/VCO2 slope, up to the RCP", slope(ten$vco2[to_rcp], ten$ve[to_rcp]), "", predicted(34.38, 0.082, 0, -0.0723)
    )
  }
  thirty <- as.data.frame(perform_average(seconds, type = "bin", bins = 30))
  three <- stats::filter(thirty$ve / thirty$vco2, rep(1 / 3, 3), sides = 1)
  add("VE/VCO2 nadir", min(three, na.rm = TRUE), "", predicted(27.94, 0.108, 0.97, -0.0376))
  if (!is.null(vo2_get)) {
    from <- reached(vo2_get)
    minute <- seconds$time >= from & seconds$time < from + 60
    add(
      "VE/VCO2 at GET", mean(seconds$ve[minute]) / mean(seconds$vco2[minute]), "",
      predicted(28.25, 0.105, 1.00, -0.0375)
    )
  }

  # cardiovascular ---------------------------------------------------------------------------------------
  if ("work_rate" %in% names(.data) && identical(attr(.data, "incremental_type"), "ramp")) {
    on_ramp <- data.frame(work_rate = .data$work_rate, vo2 = all_breaths$vo2)[in_test & kept, ]
    on_ramp <- on_ramp[stats::complete.cases(on_ramp), ]
    add("dVO2/dWR", slope(on_ramp$work_rate, on_ramp$vo2), "mL/min/W")
  }
  if (has_hr) {
    rolling <- as.data.frame(rolling_rows(seconds[c("vo2", "hr")], 30))
    top <- which.max(rolling$vo2)
    add("O2 pulse", rolling$vo2[top] / rolling$hr[top], "mL/beat")
    peak <- highest_value(breaths$hr)
    add("peak heart rate", peak, "beats/min")
    if (!is.null(heart_rate_rest) && !is.null(age)) {
      add("heart rate reserve used", 100 * (peak - heart_rate_rest) / (220 - age - heart_rate_rest), "%")
    }
    recovery <- all_breaths[.data$protocol_phase %in% "recovery" & kept & !is.na(all_breaths$hr), ]
    if (nrow(recovery) > 0 && max(recovery$time) >= end + 65) {
      at_end <- mean(seconds$hr[seconds$time > end - 10])
      after_minute <- recovery$hr[recovery$time >= end + 55 & recovery$time <= end + 65]
      add("heart rate recovery, 1 min", at_end - mean(after_minute), "beats/min")
    }
  }

  # breathing --------------------------------------------------------------------------------------------
  if (has_rf) {
    add("peak breathing frequency", max(rolling_rows(seconds["rf"], 10)$rf, na.rm = TRUE), "breaths/min")
  }
  if (!is.null(mvv)) {
    add("breathing reserve", 100 * (1 - max(rolling_rows(seconds["ve"], 30)$ve, na.rm = TRUE) / mvv), "%")
  }

  tibble::as_tibble(do.call(rbind, found$rows))
}
