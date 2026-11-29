#' VO2max
#'
#' It performs the whole analysis of a maximal incremental test: the protocol is recognised
#' (`incremental_normalize()`), the outliers are found (`detect_outliers()`), and the highest values are
#' calculated, with a test for a plateau in VO2 (`perform_max()`).
#'
#' @param .data Data retrieved from `read_data()`.
#' @param detect_outliers A boolean indicating whether to detect outliers. Default to `TRUE`.
#' @param cleaning_sd Half the width of the band that finds the outliers, in standard deviations. Default to `3`. See
#' `?detect_outliers`.
#' @param ... Arguments passed onto `incremental_normalize()`: the protocol of the test.
#' @inheritParams perform_max
#' @inherit perform_max return details references
#'
#' @export
#'
#' @examples
#' ## get file path from example data
#' path_example <- system.file("ramp_cosmed.xlsx", package = "whippr")
#'
#' ## read data from ramp test
#' df <- read_data(path = path_example)
#'
#' results <- vo2_max(
#'   df,
#'   vo2_relative_column = "VO2/Kg",
#'   heart_rate_column = "HR",
#'   rer_column = "R",
#'   incremental_type = "ramp",
#'   baseline_length = 240,
#'   work_rate_magic = TRUE,
#'   baseline_intensity = 20,
#'   ramp_increase = 25,
#'   verbose = FALSE
#' )
#' results
vo2_max <- function(
  .data,
  vo2_column = "VO2",
  vo2_relative_column = NULL,
  heart_rate_column = NULL,
  rer_column = NULL,
  detect_outliers = TRUE,
  cleaning_sd = 3,
  average_method = c("rolling", "bin"),
  average_length = 30,
  average_unit = c("seconds", "breaths"),
  plateau_interval = 50,
  plateau_cutoff = NULL,
  plot = TRUE,
  verbose = TRUE,
  ...
) {
  if (is.null(attr(.data, "read_data"))) {
    stop("You need to read your data with `read_data()` first.", call. = FALSE)
  }

  data_normalized <- incremental_normalize(.data = .data, ...)

  if (detect_outliers) {
    data_normalized <- detect_outliers(
      .data = data_normalized,
      test_type = "incremental",
      vo2_column = vo2_column,
      cleaning_sd = cleaning_sd,
      verbose = verbose
    )
  }

  perform_max(
    .data = data_normalized,
    vo2_column = vo2_column,
    vo2_relative_column = vo2_relative_column,
    heart_rate_column = heart_rate_column,
    rer_column = rer_column,
    average_method = average_method,
    average_length = average_length,
    average_unit = average_unit,
    plateau_interval = plateau_interval,
    plateau_cutoff = plateau_cutoff,
    plot = plot,
    verbose = verbose
  )
}

#' Perform VO2max calculation
#'
#' It calculates the highest VO2, heart rate and respiratory exchange ratio (RER) of an incremental test and its
#' peak work rate, and tests whether VO2 reached a plateau.
#'
#' @param .data The data retrieved either from `incremental_normalize()` or `detect_outliers()`.
#' @param vo2_column The name (quoted) of the column containing the absolute oxygen uptake (VO2) data. Default to
#' `"VO2"`.
#' @param vo2_relative_column The name (quoted) of the column containing the relative to body weight oxygen uptake
#' (VO2) data. Default to `NULL`.
#' @param heart_rate_column The name (quoted) of the column containing the heart rate (HR) data. Default to `NULL`. If
#' `NULL`, this parameter will not be calculated.
#' @param rer_column The name (quoted) of the column containing the respiratory exchange ratio (RER) data. Default to
#' `NULL`. If `NULL`, this parameter will not be calculated.
#' @param average_method `"rolling"` (the default) for the highest mean of `average_length` consecutive seconds or
#' breaths, or `"bin"` for the highest of the bins of that length, counted from the start of the test. Only full
#' bins are used.
#' @param average_length The length of the average. Default to `30`.
#' @param average_unit What `average_length` counts: `"seconds"` (the default) or `"breaths"`.
#' @param plateau_interval The work rate range at the end of a ramp test, in watts, over which a plateau is looked
#' for. Default to `50`. See `Plateau`.
#' @param plateau_cutoff The increase in VO2 below which there is a plateau, in the unit of VO2 per watt for a ramp
#' test and per step for a step test. Default to `NULL`: half of the increase of the test itself before its end.
#' @param plot A boolean indicating whether to produce a plot with the summary results. Default to `TRUE`.
#' @param verbose A boolean indicating whether messages should be printed in the console. Default to `TRUE`.
#'
#' @details # The highest values
#'
#' Only the test itself is analysed: the baseline and the recovery (see `test_end` in `incremental_normalize()`)
#' are left out, and so are the outliers.
#'
#' The highest VO2 depends on how the breaths are averaged: it fell by 7 to 10% from averages of 6 to averages of
#' 60 breaths in the tests of Martin-Rincon et al. (2019). An average of 30 seconds or of 15 breaths is recommended by
#' Robergs et al. (2010), and 15 to 20 seconds or breaths by Martin-Rincon et al. (2019). The default is the highest
#' mean of 30 consecutive seconds, a common choice (Knaier et al., 2019; Wagner et al., 2020), which does not depend
#' on where the bins start. The `averaging` column of the result says what was done: report it with the value.
#'
#' The highest RER is taken from the same averages. The highest heart rate is the highest value recorded, and the
#' peak work rate is the work rate at the end of the test. In a step test a step that was not completed counts for
#' the part of it that was: the peak work rate is the work rate of the last completed step, plus the increment
#' times the fraction of the last step that was sustained (Kuipers et al., 1985).
#'
#' @details # Plateau
#'
#' A plateau is a rise in VO2 at the end of the test that is clearly smaller than the rise before it. Breath-to-breath
#' fluctuations produce such a levelling off by chance when it is looked for over a short time or against a fixed
#' cut-off such as 150 mL/min (Niemeyer et al., 2020, 2021).
#'
#' **Ramp test.** The definition of Niemeyer et al. (2020) is used: a line is fitted to VO2 against work rate over
#' the final 50 W (`plateau_interval`), and there is a plateau when its slope is less than half of the slope before
#' the end of the test. In their 30 W/min ramp tests this found a plateau in 36% of the tests, and by chance in 1.4%
#' of the intervals below the maximum. The slope before the end is taken from the test itself, as in Bruggisser et al.
#' (2024), over the work rates from 200 to 60 W below the peak, and not earlier than two minutes into the ramp, when
#' VO2 has not caught up with the work rate yet. Give `plateau_cutoff = 5` for the fixed 5 mL/min/W that Niemeyer et
#' al. (2020) propose for VO2 in mL/min. The definition was derived for ramps of 20 to 40 W/min.
#'
#' **Step test.** The mean VO2 of the last minute of each completed step is taken, and there is a plateau when the
#' rise from the next-to-last to the last completed step is less than half of the mean rise between the steps before.
#' Following Niemeyer et al. (2020), this is done for steps of at least 25 W and one minute only. It is the classic
#' comparison of Taylor et al. (1955) with a cut-off relative to the test, and it has not been validated like the
#' ramp definition.
#'
#' Without a plateau the value is a VO2peak: it may or may not be the highest that the person can reach (Day et al.,
#' 2003; Poole and Jones, 2017). A verification bout can be compared with [vo2_verification()]. The highest RER and
#' heart rate are reported, and not used to accept or reject a test: cut-offs for them are reached well below VO2max
#' by many people (Poole et al., 2008; Midgley et al., 2009).
#'
#' @references
#' Bruggisser, F., Wagner, J., Niemeyer, M., Schoch, R., Schwendinger, F., Schmidt-Trucksass, A., & Knaier, R. (2024).
#' A verification phase adds little value to the determination of maximum oxygen uptake in well-trained adults.
#' European Journal of Applied Physiology, 124(6), 1669-1681. \doi{10.1007/s00421-023-05388-w}
#'
#' Day, J. R., Rossiter, H. B., Coats, E. M., Skasick, A., & Whipp, B. J. (2003). The maximally attainable VO2 during
#' exercise in humans: the peak vs. maximum issue. Journal of Applied Physiology, 95(5), 1901-1907.
#' \doi{10.1152/japplphysiol.00024.2003}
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
#' Midgley, A. W., Carroll, S., Marchant, D., McNaughton, L. R., & Siegler, J. (2009). Evaluation of true maximal
#' oxygen uptake based on a novel set of standardized criteria. Applied Physiology, Nutrition, and Metabolism, 34(2),
#' 115-123. \doi{10.1139/H08-146}
#'
#' Niemeyer, M., Bergmann, T. G. J., & Beneke, R. (2020). Oxygen uptake plateau: calculation artifact or physiological
#' reality? European Journal of Applied Physiology, 120(1), 231-242. \doi{10.1007/s00421-019-04267-7}
#'
#' Niemeyer, M., Knaier, R., & Beneke, R. (2021). The oxygen uptake plateau - a critical review of the frequently
#' misunderstood phenomenon. Sports Medicine, 51(9), 1815-1834. \doi{10.1007/s40279-021-01471-4}
#'
#' Poole, D. C., & Jones, A. M. (2017). Measurement of the maximum oxygen uptake VO2max: VO2peak is no longer
#' acceptable. Journal of Applied Physiology, 122(4), 997-1002. \doi{10.1152/japplphysiol.01063.2016}
#'
#' Poole, D. C., Wilkerson, D. P., & Jones, A. M. (2008). Validity of criteria for establishing maximal O2 uptake
#' during ramp exercise tests. European Journal of Applied Physiology, 102(4), 403-410.
#' \doi{10.1007/s00421-007-0596-3}
#'
#' Robergs, R. A., Dwyer, D., & Astorino, T. (2010). Recommendations for improved data processing from expired gas
#' analysis indirect calorimetry. Sports Medicine, 40(2), 95-111. \doi{10.2165/11319670-000000000-00000}
#'
#' Taylor, H. L., Buskirk, E., & Henschel, A. (1955). Maximal oxygen intake as an objective measure of
#' cardio-respiratory performance. Journal of Applied Physiology, 8(1), 73-80. \doi{10.1152/jappl.1955.8.1.73}
#'
#' Wagner, J., Niemeyer, M., Infanger, D., Hinrichs, T., Streese, L., Hanssen, H., Myers, J., Schmidt-Trucksass, A., &
#' Knaier, R. (2020). New data-based cutoffs for maximal exercise criteria across the lifespan. Medicine & Science in
#' Sports & Exercise, 52(9), 1915-1923. \doi{10.1249/MSS.0000000000002344}
#'
#' @return a [tibble][tibble::tibble-package] containing one row and the following columns:
#' \item{VO2max_absolute}{The highest VO2. It is a VO2max when `plateau` is `TRUE`, and a VO2peak otherwise.}
#' \item{VO2max_relative}{The same for the VO2 relative to body mass.}
#' \item{POpeak}{The peak work rate.}
#' \item{HRmax}{The highest heart rate.}
#' \item{RERmax}{The highest RER.}
#' \item{plateau}{Whether VO2 reached a plateau; missing when it could not be assessed.}
#' \item{final_increase}{The increase in VO2 at the end of the test: per watt over the final `plateau_interval` of a
#' ramp test, from the next-to-last to the last completed step of a step test.}
#' \item{expected_increase}{The increase in VO2 before the end of the test, in the same unit.}
#' \item{test_duration}{The duration of the test, in seconds, without the baseline.}
#' \item{averaging}{How VO2 and RER were averaged.}
#' \item{plot}{The plot, if `plot = TRUE`.}
#' The units of the columns of the file are in the `units` attribute.
#'
#' @export
#'
#' @examples
#' ## get file path from example data
#' path_example <- system.file("ramp_cosmed.xlsx", package = "whippr")
#'
#' ## read data from ramp test
#' df <- read_data(path = path_example)
#'
#' ## normalize incremental test data
#' ramp_normalized <- incremental_normalize(
#'   df,
#'   incremental_type = "ramp",
#'   has_baseline = TRUE,
#'   baseline_length = 240,
#'   work_rate_magic = TRUE,
#'   baseline_intensity = 20,
#'   ramp_increase = 25
#' )
#'
#' ## detect outliers
#' data_ramp_outliers <- detect_outliers(
#'   .data = ramp_normalized,
#'   test_type = "incremental",
#'   vo2_column = "VO2",
#'   verbose = FALSE
#' )
#'
#' ## analyze VO2max
#' perform_max(
#'   .data = data_ramp_outliers,
#'   vo2_column = "VO2",
#'   vo2_relative_column = "VO2/Kg",
#'   heart_rate_column = "HR",
#'   rer_column = "R",
#'   plot = FALSE,
#'   verbose = FALSE
#' )
perform_max <- function(
  .data,
  vo2_column = "VO2",
  vo2_relative_column = NULL,
  heart_rate_column = NULL,
  rer_column = NULL,
  average_method = c("rolling", "bin"),
  average_length = 30,
  average_unit = c("seconds", "breaths"),
  plateau_interval = 50,
  plateau_cutoff = NULL,
  plot = TRUE,
  verbose = TRUE
) {
  average_method <- match.arg(average_method)
  average_unit <- match.arg(average_unit)
  if (is.null(attr(.data, "normalized"))) {
    stop(
      "It looks like you did not normalize your incremental data. Did you forget to use `incremental_normalize()`?",
      call. = FALSE
    )
  }
  columns <- c(vo2_column, vo2_relative_column, heart_rate_column, rer_column)
  unknown <- setdiff(columns, names(.data))
  if (length(unknown) > 0) {
    stop("It looks like the column ", paste(unknown, collapse = ", "), " does not exist.", call. = FALSE)
  }

  clean <- if (is.null(attr(.data, "outliers_detected"))) {
    warning(
      "You did not identify any outliers prior to using this function. You should consider using `detect_outliers()` ",
      "before.", call. = FALSE
    )
    TRUE
  } else {
    !.data$outlier
  }

  ## the test itself: the baseline and the recovery are left out
  time_column <- attr(.data, "time_column")
  exercise <- .data$protocol_phase %in% c("ramp", "step")
  has_work_rate <- "work_rate" %in% names(.data)
  breaths <- as.data.frame(.data)[exercise & clean, c(
    time_column, columns, if (has_work_rate) "work_rate"
  ), drop = FALSE]

  averaged <- average_rows(breaths, average_method, average_length, average_unit)
  highest <- function(column) if (is.null(column)) NA_real_ else highest_value(averaged[[column]])
  ## not called `plateau`: inside `tibble()` a name refers to the column that was just made
  level <- if (has_work_rate) {
    vo2_plateau(
      breaths[[1]], breaths$work_rate, breaths[[vo2_column]], attributes(.data), plateau_interval, plateau_cutoff
    )
  } else {
    list(
      plateau = NA, final_increase = NA_real_, expected_increase = NA_real_,
      note = "There is no work rate, so a plateau was not looked for."
    )
  }

  ## taken before the result is built: inside `tibble()`, `.data` is not the data
  test <- as.data.frame(.data)[exercise, , drop = FALSE]
  peak_work_rate <- if (has_work_rate) max(test$work_rate, na.rm = TRUE) else NA_real_
  highest_heart_rate <- if (is.null(heart_rate_column)) NA_real_ else highest_value(test[[heart_rate_column]])
  ## with a baseline, time zero is the start of the test
  test_duration <- max(test[[time_column]]) - if (isTRUE(attr(.data, "has_baseline"))) 0 else min(test[[time_column]])

  out <- tibble::tibble(
    VO2max_absolute = highest(vo2_column),
    VO2max_relative = highest(vo2_relative_column),
    POpeak = peak_work_rate,
    HRmax = highest_heart_rate,
    RERmax = highest(rer_column),
    plateau = level$plateau,
    final_increase = level$final_increase,
    expected_increase = level$expected_increase,
    test_duration = test_duration,
    averaging = describe_average(average_method, average_length, average_unit)
  )
  attr(out, "units") <- attr(.data, "units")[intersect(columns, names(attr(.data, "units")))]

  if (verbose) {
    message(
      max_label(out$plateau), ": ", signif(out$VO2max_absolute, 4), " ", unit_of(.data, vo2_column), " (",
      out$averaging, ")."
    )
    if (!is.null(level$note)) message(level$note)
    ## shortcut: 8 to 12 min is the usual recommendation (Yoon et al., 2007; Poole and Jones, 2017), not a limit of
    #validity
    if (out$test_duration < 480 || out$test_duration > 720) {
      message(
        "The test lasted ", round(out$test_duration / 60, 1), " min: 8 to 12 min are usually recommended, ",
        "and tests of 5 to 26 min have given the same VO2max (Poole and Jones, 2017)."
      )
    }
  }

  if (plot) {
    ## where the highest average was, on the axis of the plot
    top <- which.max(averaged[[vo2_column]])
    peak_x <- if (has_work_rate) averaged$work_rate[top] else averaged[[1]][top]
    max_plot <- plot_max(breaths, vo2_column, out, level$lines, unit_of(.data, vo2_column), peak_x)
    out$plot <- list(max_plot)
  }

  out
}

## The highest value of a column; missing when the column has no values (or was left out for having none)
highest_value <- function(values) if (all(is.na(values))) NA_real_ else max(values, na.rm = TRUE)

## The unit of a column of the file, or an empty string
unit_of <- function(.data, column) {
  unit <- attr(.data, "units")[column]
  if (is.null(unit) || is.na(unit)) "" else unname(unit)
}

max_label <- function(plateau) {
  if (isTRUE(plateau)) "VO2max" else if (is.na(plateau)) "VO2peak (plateau not assessed)" else "VO2peak (no plateau)"
}

describe_average <- function(method, length, unit) {
  what <- paste(length, if (unit == "seconds") "s" else "breaths")
  if (method == "rolling") paste0("highest ", what, ", rolling") else paste0("highest bin of ", what)
}

#' Average the rows of a test for its highest values
#'
#' @param breaths A data frame with the time in its first column.
#' @param method `"rolling"` or `"bin"`.
#' @param length The length of the average.
#' @param unit `"seconds"`, for which the breaths are interpolated to every second first, or `"breaths"`.
#'
#' @return a data frame with the averaged columns; with `"bin"`, full bins only
#' @keywords internal
average_rows <- function(breaths, method, length, unit) {
  if (!is.numeric(length) || length(length) != 1 || is.na(length) || length < 1 || length != round(length)) {
    stop("`average_length` must be a positive whole number.", call. = FALSE)
  }
  rows <- if (unit == "seconds") as.data.frame(interpolate(breaths)) else breaths
  if (nrow(rows) < length) {
    stop("There are fewer than `average_length` ", unit, " to average.", call. = FALSE)
  }
  if (method == "rolling") {
    return(as.data.frame(rolling_rows(rows, length), check.names = FALSE))
  }

  ## bins are counted from the start of the test, in seconds or in breaths; a shorter bin
  ## at the end is noisier and could be picked as the maximum
  if (unit == "breaths") rows[[1]] <- seq_len(nrow(rows))
  bin <- ceiling(rows[[1]] / length)
  full <- bin %in% names(which(table(bin) == max(table(bin))))
  as.data.frame(perform_average(rows[full, , drop = FALSE], type = "bin", bins = length))
}

#' Whether VO2 reached a plateau at the end of an incremental test
#'
#' See `Plateau` in `?perform_max`.
#'
#' @param time,work_rate,vo2 The breaths of the test, without baseline, recovery and outliers.
#' @param protocol The attributes of the data from `incremental_normalize()`.
#' @param interval The work rate range at the end of a ramp test, in watts.
#' @param cutoff The increase below which there is a plateau, or `NULL` for half of the increase before the end.
#'
#' @return a list with `plateau`, `final_increase`, `expected_increase`, a `note` when there is something to say,
#'   and for a ramp test the two fitted `lines`
#' @keywords internal
vo2_plateau <- function(time, work_rate, vo2, protocol, interval = 50, cutoff = NULL) {
  not_assessed <- function(note) {
    list(plateau = NA, final_increase = NA_real_, expected_increase = NA_real_, note = note)
  }
  decide <- function(final, expected, note = NULL, lines = NULL) {
    if (is.null(cutoff)) cutoff <- expected / 2
    list(plateau = final < cutoff, final_increase = final, expected_increase = expected, note = note, lines = lines)
  }

  if (protocol$incremental_type == "ramp") {
    peak <- max(work_rate)
    ## from 200 to 60 W below the peak (Niemeyer et al., 2020)
    ## shortcut: and not in the first two minutes, when VO2 has not caught up with the ramp; a judgement call
    from <- max(peak - 200, min(work_rate[time >= 120], peak))
    to <- peak - 60
    if (to - from < interval) {
      return(not_assessed(paste0(
        "The test is too short for the plateau definition: it needs ", interval,
        " W between two minutes into the ramp and 60 W below the peak."
      )))
    }
    line <- function(from, to) {
      rows <- work_rate >= from & work_rate <= to
      slope <- stats::cov(work_rate[rows], vo2[rows]) / stats::var(work_rate[rows])
      data.frame(from = from, to = to, intercept = mean(vo2[rows]) - slope * mean(work_rate[rows]), slope = slope)
    }
    lines <- rbind(line(from, to), line(peak - interval, peak))
    rate <- protocol$ramp_increase
    return(decide(
      lines$slope[2], lines$slope[1], lines = lines,
      note = if (!is.null(rate) && (rate < 20 || rate > 40)) {
        paste0("The plateau definition was derived for ramps of 20 to 40 W/min; this one was ", rate, " W/min.")
      }
    ))
  }

  ## step test: the last minute of each completed step
  step_length <- protocol$step_length
  if (protocol$step_increase < 25 || step_length < 60) {
    return(not_assessed(
      "A plateau is looked for in steps of at least 25 W and one minute only (Niemeyer et al., 2020)."
    ))
  }
  steps <- step_values(data.frame(time = time, vo2 = vo2), step_length)
  if (nrow(steps) < 4) {
    return(not_assessed("A plateau is looked for in tests of at least four completed steps."))
  }
  rises <- diff(steps$vo2)
  decide(
    rises[length(rises)], mean(rises[-length(rises)]),
    note = if (!attr(steps, "all_completed")) {
      "The last step was not completed: the plateau was looked for in the steps before it."
    }
  )
}

#' The values of each completed step of a step test
#'
#' @param breaths A data frame with the `time` from the start of the first step, in seconds, and the columns to
#'   average.
#' @param step_length The length of the steps, in seconds.
#' @param last How many seconds at the end of each step are averaged.
#'
#' @return a data frame with one row per completed step: `step` and the mean of each column, the time included.
#'   Its attribute `all_completed` says whether the test ended with a completed step.
#' @keywords internal
step_values <- function(breaths, step_length, last = 60) {
  step <- pmax(ceiling(breaths$time / step_length), 1)
  ## shortcut: a step counts as completed when the test went on to within 5 s of its end
  completed <- step * step_length <= max(breaths$time) + 5
  averaged <- completed & breaths$time > step * step_length - last
  out <- if (any(averaged)) {
    stats::aggregate(breaths[averaged, , drop = FALSE], list(step = step[averaged]), mean, na.rm = TRUE)
  } else {
    ## no step was completed
    cbind(step = integer(), breaths[0, , drop = FALSE])
  }
  attr(out, "all_completed") <- all(completed)
  out
}

## VO2 against work rate with the two lines of the plateau test, or against time without a work rate
plot_max <- function(breaths, vo2_column, result, lines, unit, peak_x) {
  colours <- whippr_colours()
  has_work_rate <- "work_rate" %in% names(breaths)
  data <- data.frame(x = if (has_work_rate) breaths$work_rate else breaths[[1]], y = breaths[[vo2_column]])
  width <- diff(range(data$x))
  height <- diff(range(data$y))
  digits <- if (result$VO2max_absolute < 20) 2 else 0
  values <- c(
    if (!is.na(result$POpeak)) sprintf("peak work rate %.0f W", result$POpeak),
    if (!is.na(result$HRmax)) sprintf("highest heart rate %.0f", result$HRmax),
    if (!is.na(result$RERmax)) sprintf("highest RER %.2f", result$RERmax)
  )
  plateau <- if (isTRUE(result$plateau)) {
    "plateau"
  } else if (is.na(result$plateau)) {
    "plateau not assessed"
  } else {
    "no plateau"
  }

  out <- ggplot2::ggplot(data, ggplot2::aes(x, y)) +
    ggplot2::geom_point(shape = 21, size = 1.6, stroke = 0.5, colour = colours[["muted"]], fill = colours[["paper"]])

  if (!is.null(lines)) {
    ## the line of the work rates before the end, drawn on to the peak: a plateau falls below it
    line_y <- function(k, x) lines$intercept[k] + lines$slope[k] * x
    out <- out +
      ggplot2::annotate(
        "segment", x = lines$from[1], xend = lines$to[1], y = line_y(1, lines$from[1]), yend = line_y(1, lines$to[1]),
        colour = colours[["curve"]], linewidth = 0.9
      ) +
      ggplot2::annotate(
        "segment", x = lines$to[1], xend = lines$to[2], y = line_y(1, lines$to[1]), yend = line_y(1, lines$to[2]),
        colour = colours[["curve"]], linewidth = 0.5, linetype = "22"
      ) +
      ggplot2::annotate(
        "segment", x = lines$from[2], xend = lines$to[2], y = line_y(2, lines$from[2]), yend = line_y(2, lines$to[2]),
        colour = colours[["second"]], linewidth = 0.9
      ) +
      ## the key, in the empty corner under the end of the test: a short line of each color, then its slope
      ggplot2::annotate(
        "segment", x = max(data$x) - 0.42 * width, xend = max(data$x) - 0.38 * width,
        y = min(data$y) + c(0.2, 0.12) * height, yend = min(data$y) + c(0.2, 0.12) * height,
        colour = c(colours[["curve"]], colours[["second"]]), linewidth = 0.9
      ) +
      ggplot2::annotate(
        "text", x = max(data$x) - 0.36 * width, y = min(data$y) + c(0.2, 0.12) * height, hjust = 0, size = 3,
        colour = colours[["ink"]],
        label = c(
          sprintf("%.1f %s per W before the end", lines$slope[1], unit),
          sprintf("%.1f over the final %g W: %s", lines$slope[2], lines$to[2] - lines$from[2], plateau)
        )
      )
  }

  out +
    ## above the rising cloud of breaths, to the left of the peak, the plot is empty
    label_layers(
      peak_x, result$VO2max_absolute, label_x = peak_x - 0.3 * width, label_y = result$VO2max_absolute + 0.04 * height,
      value = trimws(paste(formatC(result$VO2max_absolute, format = "f", digits = digits, big.mark = ","), unit)),
      detail = paste0(result$averaging, "\n", plateau), colours = colours, hjust = 1, bend = -0.25
    ) +
    ggplot2::labs(
      title = if (isTRUE(result$plateau)) "VO2max" else "VO2peak",
      subtitle = paste(values, collapse = " \u00b7 "),
      x = if (has_work_rate) axis_label("Work rate", "W") else axis_label("Time", "s"),
      y = axis_label(vo2_column, unit)
    ) +
    theme_whippr()
}

#' Compare a verification bout with the incremental test
#'
#' A verification bout is a constant work rate bout to exhaustion performed after the incremental test, to check
#' that VO2 does not go higher than it did in the test. This function finds the highest VO2 of the bout, averaged as
#' for the incremental test, and compares the two.
#'
#' @param .data Data retrieved from `read_data()` that hold the bout: the file of the test, or another file.
#' @param vo2_max The result of `vo2_max()` or `perform_max()` for the incremental test, or its highest VO2 as a number.
#' @param bout_start,bout_end The time in the file, in seconds, at which the bout started and ended. Default of
#' `bout_end` to the end of the file.
#' @param tolerance By how much the VO2 of the bout may be above the VO2 of the test, in percent, for the test to
#' count as verified. Default to `3`. See `Details`.
#' @inheritParams vo2_max
#'
#' @details
#' No rule is agreed on for when one test is verified. The cut-off used most is that the VO2 of the bout is not more
#' than 3% above the VO2 of the test, and 2%, 5% and absolute differences are used as well (Costa et al., 2021). 3% is
#' the default here, and the result gives the difference so that another rule can be applied.
#'
#' Across 54 studies the two values did not differ on average (0.03 L/min, 95% confidence interval -0.01 to 0.06;
#' Costa et al., 2021). Whether the bout is needed is debated: Murias et al. (2018), Wagner et al. (2021) and
#' Bruggisser et al. (2024) found it to add little in healthy adults, and Poole and Jones (2017) recommend it. A bout
#' that is too short does not
#' reach VO2max whatever the effort: two to three minutes should be adequate (Schaun, 2017). A lower VO2 in a
#' shorter bout therefore does not confirm the test.
#'
#' @return a [tibble][tibble::tibble-package] with one row: `VO2max_incremental`, `VO2_verification`, `difference`
#' (the bout minus the test), `difference_percent`, `bout_duration` (in seconds), `verified` (whether the
#' difference is within `tolerance`) and `averaging`.
#'
#' @references
#' Bruggisser, F., Wagner, J., Niemeyer, M., Schoch, R., Schwendinger, F., Schmidt-Trucksass, A., & Knaier, R. (2024).
#' A verification phase adds little value to the determination of maximum oxygen uptake in well-trained adults.
#' European Journal of Applied Physiology, 124(6), 1669-1681. \doi{10.1007/s00421-023-05388-w}
#'
#' Costa, V. A. B., Midgley, A. W., Carroll, S., Astorino, T. A., de Paula, T., Farinatti, P., & Cunha, F. A. (2021).
#' Is a verification phase useful for confirming maximal oxygen uptake in apparently healthy adults? A systematic
#' review and meta-analysis. PLOS ONE, 16(2), e0247057. \doi{10.1371/journal.pone.0247057}
#'
#' Murias, J. M., Pogliaghi, S., & Paterson, D. H. (2018). Measurement of a true VO2max during a ramp incremental test
#' is not confirmed by a verification phase. Frontiers in Physiology, 9, 143. \doi{10.3389/fphys.2018.00143}
#'
#' Poole, D. C., & Jones, A. M. (2017). Measurement of the maximum oxygen uptake VO2max: VO2peak is no longer
#' acceptable. Journal of Applied Physiology, 122(4), 997-1002. \doi{10.1152/japplphysiol.01063.2016}
#'
#' Schaun, G. Z. (2017). The maximal oxygen uptake verification phase: a light at the end of the tunnel? Sports
#' Medicine - Open, 3, 44. \doi{10.1186/s40798-017-0112-1}
#'
#' Wagner, J., Niemeyer, M., Infanger, D., Hinrichs, T., Guerra, C., Klenk, C., Konigstein, K., Cajochen, C.,
#' Schmidt-Trucksass, A., & Knaier, R. (2021). Verification-phase tests show low reliability and add little value in
#' determining VO2max in young trained adults. PLOS ONE, 16(1), e0245306. \doi{10.1371/journal.pone.0245306}
#'
#' @export
#'
#' @examples
#' ## the last three minutes of the example file stand in for a verification bout
#' df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
#' vo2_verification(df, vo2_max = 3500, bout_start = 740, verbose = FALSE)
vo2_verification <- function(
  .data,
  vo2_max,
  bout_start,
  bout_end = NULL,
  vo2_column = "VO2",
  tolerance = 3,
  cleaning_sd = 3,
  average_method = c("rolling", "bin"),
  average_length = 30,
  average_unit = c("seconds", "breaths"),
  verbose = TRUE
) {
  average_method <- match.arg(average_method)
  average_unit <- match.arg(average_unit)
  if (is.null(attr(.data, "read_data"))) {
    stop("You need to read your data with `read_data()` first.", call. = FALSE)
  }
  time <- .data[[attr(.data, "time_column")]]
  if (is.null(bout_end)) bout_end <- max(time, na.rm = TRUE)
  in_bout <- !is.na(time) & time >= bout_start & time <= bout_end
  if (sum(in_bout) < 3) {
    stop(
      "There are no breaths between `bout_start` and `bout_end`. The data go from ", round(min(time)), " to ",
      round(max(time)), " s.", call. = FALSE
    )
  }
  averaging <- describe_average(average_method, average_length, average_unit)
  if (is.data.frame(vo2_max)) {
    if (!identical(vo2_max$averaging, averaging)) {
      warning(
        "The incremental test was averaged differently (", vo2_max$averaging, "): the two values are not comparable.",
        call. = FALSE
      )
    }
    vo2_max <- vo2_max$VO2max_absolute
  }
  if (!is.numeric(vo2_max) || length(vo2_max) != 1 || is.na(vo2_max) || vo2_max <= 0) {
    stop("`vo2_max` must be the result of `vo2_max()` or `perform_max()`, or one positive number.", call. = FALSE)
  }

  breaths <- data.frame(time = time[in_bout], vo2 = .data[[vo2_column]][in_bout])
  band <- local_bands(breaths$time, breaths$vo2, cleaning_sd)
  breaths <- breaths[breaths$vo2 >= band$lwr_pred & breaths$vo2 <= band$upr_pred, ]
  bout <- highest_value(average_rows(breaths, average_method, average_length, average_unit)$vo2)

  out <- tibble::tibble(
    VO2max_incremental = vo2_max,
    VO2_verification = bout,
    difference = bout - vo2_max,
    difference_percent = 100 * (bout - vo2_max) / vo2_max,
    bout_duration = bout_end - bout_start,
    verified = 100 * (bout - vo2_max) / vo2_max <= tolerance,
    averaging = averaging
  )

  if (verbose) {
    message(sprintf(
      "The bout reached %.4g, %+.1f%% against the incremental test: %s.", bout, out$difference_percent,
      if (out$verified) paste0(
        "not more than ", tolerance, "% above it"
      ) else paste0("more than ", tolerance, "% above it, so the test was not maximal")
    ))
    ## two to three minutes are needed (Schaun, 2017)
    if (out$bout_duration < 120 && out$difference < 0) {
      message(
        "The bout lasted ", round(out$bout_duration),
        " s: under two minutes VO2 may not reach its maximum, so a lower value does not confirm the test."
      )
    }
  }

  out
}
