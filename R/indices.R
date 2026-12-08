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
#' frequency. Default to `"HR"` and `NULL`. The indices that need them are left out when the column is `NULL`, not
#' in the data, or has no values (a heart rate of 0 counts as missing).
#' @param vo2_get,vo2_rcp The VO2 at the gas exchange threshold and at the respiratory compensation point, which
#' you have identified, in the unit of the file. Default to `NULL`.
#' @param age,sex,height The age (years), sex (`"male"` or `"female"`, in any case) and height (cm), for the predicted
#' values.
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
#'   [autoplot()] draws the data behind each index, with its predicted value, upper limit or usual value.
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
#' incremental_indices(ramp, age = 30, sex = "male", height = 180)
incremental_indices <- function(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  ve_column = "VE",
  heart_rate_column = "HR",
  rf_column = NULL,
  vo2_get = NULL,
  vo2_rcp = NULL,
  age = NULL,
  sex = NULL,
  height = NULL,
  heart_rate_rest = NULL,
  mvv = NULL
) {
  check_normalized(.data)
  check_breaths(.data)
  check_columns(.data, c(vo2_column, vco2_column, ve_column))
  if (!is.null(sex)) sex <- check_sex(sex)

  ## the breaths with VO2 in mL/min and VCO2 and VE in L/min, as in the papers
  kept <- kept_rows(.data)
  per_litre <- if (in_litres(.data, vo2_column)) 1 else 1000
  all_breaths <- data.frame(
    time = .data[[attr(.data, "time_column")]],
    vo2 = .data[[vo2_column]] * 1000 / per_litre,
    vco2 = .data[[vco2_column]] / per_litre,
    ve = ve_litres(.data, ve_column)
  )
  ## a column without values (some carts write zeros when no heart rate is recorded) is left out
  heart_rate <- heart_rate_values(.data, heart_rate_column)
  has_hr <- !is.null(heart_rate)
  has_rf <- !is.null(rf_column) && rf_column %in% names(.data) && any(.data[[rf_column]] > 0, na.rm = TRUE)
  if (has_hr) all_breaths$hr <- heart_rate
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
  at_get <- at_rcp <- on_ramp <- rolling <- recovery <- NULL
  if (!is.null(vo2_rcp)) {
    at_rcp <- reached(vo2_rcp)
    to_rcp <- ten$time <= at_rcp
    add(
      "VE/VCO2 slope, up to the RCP", slope(ten$vco2[to_rcp], ten$ve[to_rcp]), "", predicted(34.38, 0.082, 0, -0.0723)
    )
  }
  thirty <- as.data.frame(perform_average(seconds, type = "bin", bins = 30))
  three <- stats::filter(thirty$ve / thirty$vco2, rep(1 / 3, 3), sides = 1)
  add("VE/VCO2 nadir", min(three, na.rm = TRUE), "", predicted(27.94, 0.108, 0.97, -0.0376))
  if (!is.null(vo2_get)) {
    at_get <- reached(vo2_get)
    minute <- seconds$time >= at_get & seconds$time < at_get + 60
    add(
      "VE/VCO2 at GET", mean(seconds$ve[minute]) / mean(seconds$vco2[minute]), "",
      predicted(28.25, 0.105, 1.00, -0.0375)
    )
  }

  # cardiovascular ---------------------------------------------------------------------------------------
  gain <- ramp_gain(.data, vo2_column)
  if (!is.null(gain)) {
    on_ramp <- gain$breaths
    add("dVO2/dWR", gain$slope, "mL/min/W")
  }
  if (has_hr) {
    rolling <- as.data.frame(rolling_rows(seconds[c("time", "vo2", "hr")], 30))
    top <- which.max(rolling$vo2)
    add("O2 pulse", rolling$vo2[top] / rolling$hr[top], "mL/beat")
    peak <- highest_value(breaths$hr)
    add("peak heart rate", peak, "beats/min")
    if (!is.null(heart_rate_rest) && !is.null(age)) {
      add("heart rate reserve used", 100 * (peak - heart_rate_rest) / (220 - age - heart_rate_rest), "%")
    }
    recovery <- all_breaths[.data$protocol_phase %in% "recovery" & kept & !is.na(all_breaths$hr), ]
    if (nrow(recovery) > 0 && max(recovery$time) >= end + 65) {
      at_end <- mean(seconds$hr[seconds$time > end - 10], na.rm = TRUE)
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

  out <- do.call(rbind, found$rows)
  ## the data behind the indices, for autoplot()
  behind <- list(
    smoothed = smoothed, ten = ten, thirty = cbind(thirty, three = as.vector(three)), on_ramp = on_ramp,
    rolling = rolling, recovery = recovery, end = end, at_get = at_get, at_rcp = at_rcp, age = age, mvv = mvv
  )
  tibble::new_tibble(out, nrow = nrow(out), class = "whippr_indices", behind = behind)
}

#' @rdname incremental_indices
#' @param object The result of `incremental_indices()`.
#' @param ... Not used.
#' @export
autoplot.whippr_indices <- function(object, ...) {
  colours <- whippr_colours()
  behind <- attr(object, "behind")
  has <- function(name) name %in% object$index
  value <- function(name) object$value[object$index == name]
  expected <- function(name) object$predicted[object$index == name]
  ## the upper limit of normal of Sun et al. (2002): the predicted value plus 1.66 standard deviations
  limit <- function(name) {
    expected(name) + 1.66 * c("VE/VCO2 slope, up to the RCP" = 3.03, "VE/VCO2 nadir" = 2.43)[[name]]
  }
  dots <- function() {
    ggplot2::geom_point(shape = 21, size = 1.3, stroke = 0.4, colour = colours[["muted"]], fill = colours[["paper"]])
  }
  line <- function(...) ggplot2::geom_line(..., colour = colours[["curve"]], linewidth = 0.8, na.rm = TRUE)
  ## a reference line with its name, written at the left end, where the data of a test are low
  reference <- function(y, label, x) {
    list(
      ggplot2::geom_hline(yintercept = y, colour = colours[["muted"]], linewidth = 0.4, linetype = "22"),
      ggplot2::annotate(
        "text", x = x, y = y, label = label, hjust = 0, vjust = -0.5, size = 3, colour = colours[["muted"]]
      )
    )
  }
  titled <- function(title, subtitle, x, y) {
    list(
      ggplot2::labs(title = gas_label(title, bold = TRUE), subtitle = gas_label(subtitle), x = gas_label(x),
                    y = gas_label(y)),
      theme_whippr(base_size = 10)
    )
  }
  ## the answer at the end of a rise, labelled below and to the left of it
  late <- function(x, y, data_x, data_y, value, detail, dot = TRUE) {
    label_layers(
      x, y, label_x = x - 0.05 * diff(range(data_x)), label_y = min(data_y) + 0.18 * diff(range(data_y)), hjust = 1,
      value = value, detail = detail, colours = colours, bend = 0.25, dot = dot
    )
  }
  ## a straight line over the range of x
  fitted_line <- function(x, y, transform = identity) {
    fit <- straight_line(transform(x), y)
    ends <- range(x)
    data.frame(x = ends, y = fit[["intercept"]] + fit[["slope"]] * transform(ends))
  }

  ten <- behind$ten
  thirty <- behind$thirty
  thirty$ratio <- thirty$ve / thirty$vco2
  start <- min(thirty$time)

  ## the slope up to the RCP when it is known, over the whole test when not
  to_rcp <- if (is.null(behind$at_rcp)) rep(TRUE, nrow(ten)) else ten$time <= behind$at_rcp
  answer <- if (is.null(behind$at_rcp)) "VE/VCO2 slope" else "VE/VCO2 slope, up to the RCP"
  part <- fitted_line(ten$vco2[to_rcp], ten$ve[to_rcp])
  middle <- colMeans(part)
  slope <- ggplot2::ggplot(ten, ggplot2::aes(vco2, ve)) +
    dots() +
    ggplot2::geom_line(
      ggplot2::aes(x, y), data = fitted_line(ten$vco2, ten$ve), colour = colours[["muted"]], linewidth = 0.4,
      linetype = "22"
    ) +
    line(ggplot2::aes(x, y), data = part) +
    label_layers(
      middle[["x"]], middle[["y"]], label_x = min(ten$vco2), label_y = min(ten$ve) + 0.85 * diff(range(ten$ve)),
      value = number(value(answer)),
      detail = paste0(
        if (is.null(behind$at_rcp)) {
          "over the whole test"
        } else {
          sprintf("up to the RCP; whole test %s", number(value("VE/VCO2 slope")))
        },
        if (!is.na(expected(answer))) {
          sprintf("\npredicted %s, upper limit %s", number(expected(answer)), number(limit(answer)))
        }
      ),
      colours = colours, bend = -0.25, dot = FALSE
    ) +
    titled("VE/VCO2 slope", "10-s averages; dashed, the line over the whole test", "VCO2 (L/min)", "VE (L/min)")

  low <- which.min(thirty$three)
  ## the label on the side with room
  right <- thirty$time[low] > mean(range(thirty$time))
  nadir <- ggplot2::ggplot(thirty, ggplot2::aes(time, ratio)) +
    (if (!is.null(behind$at_get)) {
      ggplot2::geom_vline(xintercept = behind$at_get, colour = colours[["faint"]], linewidth = 0.4)
    }) +
    (if (!is.na(expected("VE/VCO2 nadir"))) {
      c(
        reference(expected("VE/VCO2 nadir"), "predicted", start),
        reference(limit("VE/VCO2 nadir"), "upper limit of normal", start)
      )
    }) +
    dots() +
    line(ggplot2::aes(y = three)) +
    ## room for the name of the upper limit, above its line
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.12))) +
    label_layers(
      thirty$time[low], thirty$three[low], label_x = thirty$time[low],
      label_y = thirty$three[low] + 0.55 * diff(range(thirty$ratio)), value = number(value("VE/VCO2 nadir")),
      detail = if (has("VE/VCO2 at GET")) sprintf("%s at the GET (grey line)", number(value("VE/VCO2 at GET"))) else "",
      colours = colours, hjust = as.numeric(right), bend = if (right) 0.2 else -0.2
    ) +
    titled("VE/VCO2 nadir", "30-s averages, and the mean of three in a row", "Time (s)", "VE/VCO2")

  smoothed <- behind$smoothed
  oues <- ggplot2::ggplot(smoothed, ggplot2::aes(ve, vo2)) +
    dots() +
    line(ggplot2::aes(x, y), data = fitted_line(smoothed$ve, smoothed$vo2, log10)) +
    late(
      max(smoothed$ve), max(smoothed$vo2), smoothed$ve, smoothed$vo2, value = number(value("OUES")),
      detail = sprintf(
        "mL/min of oxygen for each tenfold\nrise in ventilation; first 90%%: %s",
        number(value("OUES, first 90% of the test"))
      ),
      dot = FALSE
    ) +
    ggplot2::scale_x_log10() +
    titled("Oxygen uptake efficiency slope", "Five-breath averages, ventilation on a log scale", "VE (L/min)",
           "VO2 (mL/min)")

  per_watt <- if (!is.null(behind$on_ramp)) {
    on_ramp <- behind$on_ramp
    centre <- colMeans(on_ramp)
    ramp_line <- fitted_line(on_ramp$work_rate, on_ramp$vo2)
    ## a point 60% along the line, which the label points at
    along <- colSums(ramp_line * c(0.4, 0.6))
    ggplot2::ggplot(on_ramp, ggplot2::aes(work_rate, vo2)) +
      dots() +
      ggplot2::geom_abline(
        intercept = centre[["vo2"]] - 10 * centre[["work_rate"]], slope = 10, colour = colours[["muted"]],
        linewidth = 0.4, linetype = "22"
      ) +
      line(ggplot2::aes(x, y), data = ramp_line) +
      ## the breaths of a ramp spread wide: the label goes above them, on the left
      label_layers(
        along[["x"]], along[["y"]], label_x = min(on_ramp$work_rate),
        label_y = min(on_ramp$vo2) + 0.88 * diff(range(on_ramp$vo2)),
        value = paste(number(value("dVO2/dWR")), "mL/min per W"),
        detail = "dashed, the usual 10 mL/min per W,\nwhatever the age, sex or height", colours = colours, bend = -0.25,
        dot = FALSE
      ) +
      titled("VO2 per watt", "The breaths of the ramp", "Work rate (W)", "VO2 (mL/min)")
  }

  heart <- if (has("peak heart rate")) {
    hr <- ten[!is.na(ten$hr), ]
    top <- hr$time[which.max(hr$hr)]
    recovery <- behind$recovery
    ggplot2::ggplot(hr, ggplot2::aes(time, hr)) +
      (if (!is.null(behind$age)) reference(220 - behind$age, sprintf("220 - age: %g", 220 - behind$age), start)) +
      (if (!is.null(recovery) && nrow(recovery) > 0) {
        list(
          ggplot2::geom_vline(xintercept = behind$end, colour = colours[["faint"]], linewidth = 0.4),
          ggplot2::geom_point(
            data = recovery, shape = 21, size = 1.3, stroke = 0.4, colour = colours[["muted"]],
            fill = colours[["paper"]]
          )
        )
      }) +
      line() +
      late(
        top, value("peak heart rate"), hr$time, hr$hr, value = sprintf("%.0f beats/min", value("peak heart rate")),
        detail = paste(c(
          "the highest breath",
          if (has("heart rate reserve used")) sprintf("%.0f%% of the reserve used", value("heart rate reserve used")),
          if (has("heart rate recovery, 1 min")) {
            sprintf("%.0f beats less 1 min after", value("heart rate recovery, 1 min"))
          }
        ), collapse = "\n")
      ) +
      ## room above the line of 220 - age for its name
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.15))) +
      titled("Heart rate", "10-s averages", "Time (s)", "Heart rate (beats/min)")
  }

  pulse <- if (has("O2 pulse")) {
    rolling <- behind$rolling
    rolling$pulse <- rolling$vo2 / rolling$hr
    top <- which.max(rolling$vo2)
    ggplot2::ggplot(rolling, ggplot2::aes(time, pulse)) +
      line() +
      late(
        rolling$time[top], rolling$pulse[top], rolling$time, rolling$pulse,
        value = paste(number(value("O2 pulse")), "mL/beat"),
        detail = "oxygen per heartbeat, in the 30 s\nof the highest oxygen uptake"
      ) +
      titled("O2 pulse", "30-s averages; look for a level reached early", "Time (s)", "O2 pulse (mL/beat)")
  }

  reserve <- if (has("breathing reserve")) {
    top <- which.max(ten$ve)
    peak <- behind$mvv * (1 - value("breathing reserve") / 100)
    ggplot2::ggplot(ten, ggplot2::aes(time, ve)) +
      reference(behind$mvv, sprintf("MVV %g L/min", behind$mvv), start) +
      reference(0.85 * behind$mvv, "a reserve of 15%, the lower limit of normal", start) +
      ggplot2::expand_limits(y = 1.15 * behind$mvv) +
      line() +
      late(
        ten$time[top], peak, ten$time, ten$ve, value = sprintf("%.0f%% reserve", value("breathing reserve")),
        detail = sprintf("the highest 30 s: %.0f L/min", peak)
      ) +
      titled("Breathing reserve", "10-s averages", "Time (s)", "VE (L/min)")
  }

  frequency <- if (has("peak breathing frequency")) {
    rf <- ten[!is.na(ten$rf), ]
    top <- which.max(rf$rf)
    ggplot2::ggplot(rf, ggplot2::aes(time, rf)) +
      line() +
      late(
        rf$time[top], value("peak breathing frequency"), rf$time, rf$rf,
        value = sprintf("%.0f breaths/min", value("peak breathing frequency")), detail = "the highest 10 s"
      ) +
      titled("Breathing frequency", "10-s averages", "Time (s)", "Breathing frequency (breaths/min)")
  }

  wrap_in_pairs(Filter(Negate(is.null), list(slope, nadir, oues, per_watt, heart, pulse, reserve, frequency)))
}

## dVO2/dWR: the slope of VO2, in mL/min, against the work rate over a ramp test, from the breaths that were kept;
## `NULL` for a test that is not a ramp or has no work rate
ramp_gain <- function(.data, vo2_column) {
  if (!"work_rate" %in% names(.data) || !identical(attr(.data, "incremental_type"), "ramp")) return(NULL)
  ## averaged data have no protocol phase: all their rows are the test
  in_test <- if ("protocol_phase" %in% names(.data)) .data$protocol_phase %in% "ramp" else TRUE
  breaths <- data.frame(
    work_rate = .data$work_rate, vo2 = .data[[vo2_column]] * if (in_litres(.data, vo2_column)) 1000 else 1
  )[in_test & kept_rows(.data), ]
  breaths <- breaths[stats::complete.cases(breaths), ]
  list(breaths = breaths, slope = straight_line(breaths$work_rate, breaths$vo2)[["slope"]])
}

## VE in L/min: some carts write it in mL/min
ve_litres <- function(.data, ve_column) {
  .data[[ve_column]] / if (grepl("^ml", tolower(unit_of(.data, ve_column)))) 1000 else 1
}

## `"male"` or `"female"`, in any case
check_sex <- function(sex) {
  if (!is.character(sex) || length(sex) != 1 || !tolower(sex) %in% c("male", "female")) {
    stop("`sex` must be \"male\" or \"female\".", call. = FALSE)
  }
  tolower(sex)
}
