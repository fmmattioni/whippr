#' VO2 kinetics
#'
#' It performs the whole process of the VO2 kinetics data analysis, which includes:
#' data cleaning (`detect_outliers()`); outliers removal, interpolation, ensemble-averaging transitions and
#' bin-averaging the final dataset (`process_data()`),
#' and modelling VO2 kinetics (`perform_kinetics()`). This function is a general function that will call these
#' separate functions.
#' You can also call each one of them separately if you want.
#'
#' @param .data Data retrieved from `read_data()`. When the transitions are in several files, a list with the data
#' of each file. See `Several files` below.
#' @param intensity_domain The exercise-intensity domain that the test was performed. Either *moderate*, *heavy*, or
#' *severe*.
#' @param vo2_column The name (quoted) of the column containing the absolute oxygen uptake (VO2) data. Default to
#' `"VO2"`.
#' @param protocol_onsets The time, in seconds, at which each transition started. For example, `c(360, 1080, 1800)`
#' for three transitions that started 6, 18 and 30 minutes into the file. With several files, a list with the onsets
#' of each file, or one onset per file.
#' @param protocol_baseline_length How many seconds before each onset are used as baseline.
#' @param protocol_transition_length How many seconds after each onset are used as transition.
#' @param protocol_transient `"on"` (the default) for the onset of exercise, or `"off"` for the recovery. With `"off"`,
#' `protocol_onsets` are the times at which exercise stopped, the baseline is the end of exercise, and the
#' transition is the recovery. See `Recovery` below.
#' @param protocol_work_rates The work rate of the baseline and of the transition, in watts, for example `c(20, 150)`.
#' Default (`NULL`) leaves out the gain.
#' @param cleaning_method How the band that finds the outliers is drawn: `"model"` or `"local"`.
#' Default (`NULL`) is `"model"` for the moderate domain and `"local"` for the heavy and severe domains,
#' where one exponential does not describe the transition. See `?detect_outliers`.
#' @param cleaning_sd Half the width of that band, in standard deviations. Breaths outside the band are excluded.
#' Default to `3`.
#' @param cleaning_baseline_fit How each baseline is fitted during the data cleaning: `"linear"` or `"exponential"`.
#' Either one value for all the transitions, or one value per transition, in the order of `protocol_onsets`.
#' @param cleaning_keep_early For how many seconds after each onset no breath is flagged as an outlier. Default to
#' `20`. See `?detect_outliers`.
#' @param fit_level A numeric scalar between 0 and 1 giving the confidence level for the parameter estimates in the
#' final VO2 kinetics fit. Default to `0.95`.
#' @param fit_data The data that are fitted: `"bins"` (the default) for the ensemble average of the transitions in bins,
#' or `"breaths"` for the breaths of all the transitions together. See `Confidence intervals` below.
#' @param fit_bin_average The length of the bins, in seconds, for `fit_data = "bins"`. Default to `5`.
#' @param fit_model The model of the transition: `"mono"` (the default), `"bi"` or `"tri"`. See `VO2 kinetics` below.
#' @param fit_time_delay Whether the model has a time delay. Default to `TRUE`. With `FALSE` a mono-exponential
#' without delay is fitted from the onset. See `Other signals` below.
#' @param fit_phase_1_length The length of the phase I that you wish to exclude from the final exponential fit, in
#' seconds. Default to `20`.
#' @param fit_baseline_length The length of the baseline that gives the baseline value, in seconds. Default to `120`.
#' @param fit_transition_length The length of the transition to perform the final exponential fit, in seconds,
#' or `"auto"` to find where phase II ends. Default (`NULL`) is `240` for the moderate domain and `"auto"` for the
#' heavy and severe domains. See `VO2 kinetics` below.
#' @param vo2max The maximal oxygen uptake of the participant, in the unit of the VO2 column. Default (`NULL`) leaves
#' out the values that are relative to it.
#' @param verbose A boolean indicating whether messages should be printed in the console. Default to `TRUE`.
#'
#' @details
#' The function is a wrapper of smaller functions and has important arguments:
#'
#' * \strong{protocol_} = sets arguments related to the protocol used.
#' * \strong{cleaning_} = sets arguments related to data cleaning.
#' * \strong{fit_} = sets arguments related to VO2 kinetics fitting.
#'
#' The function works like the following sequence:
#'
#' **`vo2_kinetics( )`**:
#'
#' * `detect_outliers( )` = separates the data into the transitions, draws a band around the response of each one,
#' and flags the breaths outside the band as outliers.
#' * `process_data( )` = removes the outliers, interpolates each transition,
#' ensemble-averages all the transitions into one, and performs a bin-average.
#' Time zero is the onset of the transition.
#' * `perform_kinetics( )` = performs the VO2 kinetics fitting based on the \strong{fit_} parameters given.
#'
#' [autoplot()][autoplot.whippr_kinetics] draws the fit, the derived values, the outliers of each transition and the
#' search for the end of phase II.
#'
#' @details # VO2 kinetics
#'
#' Three phases are seen in the VO2 response to a step increase in work rate (Whipp et al., 1982):
#'
#' **Phase I**: the first 15 to 20 seconds, when VO2 rises because more blood flows through the lungs, before
#' the blood from the working muscles arrives. It is left out of the fit (**`fit_phase_1_length`**). Benson et al.
#' (2017) found that removing more than 20 seconds made the estimates worse.
#'
#' **Phase II**: the exponential rise that follows, which reflects the oxygen uptake of the muscles. It is
#' described by its time constant (\eqn{\tau}), the time needed to cover 63% of the rise.
#'
#' **Phase III**: a steady state in the moderate domain, or the slow component in the heavy and severe domains.
#'
#' Phase II is fitted with a mono-exponential model:
#' \deqn{VO_{2}(t) = baseline + Amp \cdot (1 - e^{-(t - TD) / \tau})}{
#' VO2(t) = baseline + Amp * (1 - exp(-(t - TD) / tau))}
#'
#' where `baseline` is the VO2 before the transition, `Amp` the rise above it that phase II is heading to,
#' `TD` the time delay and \eqn{\tau} the time constant. The baseline is not fitted: it is the mean of the last
#' **`fit_baseline_length`** seconds before the onset.
#'
#' ## Moderate-intensity domain
#' VO2 reaches a steady state: 98% of the rise is covered after four time constants. The fit does not need the
#' whole transition, and steady-state data add nothing to it (Bell et al., 2001), so by default the first 240
#' seconds are fitted (**`fit_transition_length`**).
#'
#' ## Heavy- and severe-intensity domains
#' VO2 keeps rising after phase II: the slow component. If the mono-exponential were fitted to the whole
#' transition, the slow component would lengthen the time constant. Phase II is therefore fitted on its own,
#' up to where the slow component starts, and the slow component is the VO2 at the end of exercise (the mean of
#' the last 30 seconds) above the level that phase II is heading to (Rossiter et al., 2002; Murgatroyd et al.,
#' 2011).
#'
#' Where phase II ends is found by fitting windows of growing length, from 60 seconds on (Rossiter et al., 2002).
#' While the window only holds phase II the time constant stays the same; once it reaches the slow component the
#' time constant, its confidence interval and the scatter around the fit rise (Murgatroyd et al., 2011). In those
#' studies the end of phase II is judged by eye from these curves. With `fit_transition_length = "auto"` it is
#' found from the time constant: a flat level followed by a straight rise is fitted to it, and phase II ends at
#' the bend when the time constant rises by more than 15%. This rule is a choice of this package, so always look
#' at `autoplot(x, type = "window")`, which draws the level line and the rising line over the time constants, and
#' give `fit_transition_length` in seconds if you read the curves differently.
#'
#' With `fit_model = "bi"` a second exponential with its own time delay is fitted for the slow component, over
#' the whole transition (Barstow and Mole, 1991; Bell et al., 2001), so `fit_transition_length` is not used. The
#' amplitude of the slow component is then its value at the end of exercise. With `fit_model = "tri"` phase I is not
#' left out: it is fitted with an exponential of its own, which starts at the onset and stops where phase II starts
#' (Barstow et al., 1996). The rise that phase II is heading to is then the rise of phase I plus the amplitude of phase
#' II.
#'
#' @details # Several files
#'
#' The transitions of one analysis are often recorded in several files, one per transition or one per visit. Read
#' each file with `read_data()` and give them together as a list. Each file keeps its own time, so
#' `protocol_onsets` are given per file: one onset per file, or a list with the onsets of each file.
#'
#' ```r
#' files <- lapply(c("visit_1.xlsx", "visit_2.xlsx", "visit_3.xlsx"), read_data)
#'
#' ## one transition in each file
#' vo2_kinetics(files, protocol_onsets = c(360, 360, 400), ...)
#'
#' ## two transitions in the first file
#' vo2_kinetics(files, protocol_onsets = list(c(360, 1080), 360, 400), ...)
#' ```
#'
#' The transitions are numbered across the files, in the order of the files, and the analysis is the same as for
#' one file. Only the columns that every file has are kept, and what the first file says about the participant is
#' kept for all of them. [kinetics_transitions()] says which file each transition is in. The time between two files
#' is not known, so [kinetics_checks()] looks at the rest between heavy bouts within each file only.
#'
#' @details # Recovery
#'
#' With `protocol_transient = "off"` the recovery from exercise is analysed in the same way: VO2 falls from the
#' level at the end of exercise (the baseline) with a time delay and a time constant. The first 20 seconds are
#' left out, as at the onset (Ozyener et al., 2001). The whole recovery is fitted unless `fit_transition_length`
#' is given. Ozyener et al. (2001) found one exponential to describe the recovery from moderate and heavy
#' exercise, and two exponentials that start together (`fit_model = "bi"`) to be needed after very heavy and
#' severe exercise.
#'
#' @details # Other signals
#'
#' The same analysis applies to any signal that is measured over the transitions: give its column in
#' `vo2_column`. For heart rate, Gravelle et al. (2012) fitted a mono-exponential without time delay from the
#' onset (`fit_time_delay = FALSE`). Fitted to VO2, the time constant of that model is not the mean response time: a
#' curve without delay fitted to a response with one comes out slower, by 11 to 21% in simulated responses without
#' noise fitted to 240 s. The mean response time is in `model_derived`.
#'
#' @details # Confidence intervals
#'
#' The time constant is the same whether the breaths of all transitions are fitted together, or their ensemble
#' average, in bins or not (Keir et al., 2014). The confidence interval is not: interpolation to every second adds
#' data points without adding information, which makes the interval too narrow (Francescato et al., 2015; Benson
#' et al., 2017). With `fit_data = "breaths"` the interval held the simulated value as often as it says; with bins of
#' 5 seconds, close to the time between breaths, it is slightly narrow. Differences in the time constant below
#' about 5 seconds are within the error of the method (Benson et al., 2017).
#'
#' @references
#' Barstow, T. J., Jones, A. M., Nguyen, P. H., & Casaburi, R. (1996). Influence of muscle fiber type and pedal
#' frequency on oxygen uptake kinetics of heavy exercise. Journal of Applied Physiology, 81(4), 1642-1650.
#' \doi{10.1152/jappl.1996.81.4.1642}
#'
#' Barstow, T. J., & Mole, P. A. (1991). Linear and nonlinear characteristics of oxygen uptake kinetics during heavy
#' exercise. Journal of Applied Physiology, 71(6), 2099-2106. \doi{10.1152/jappl.1991.71.6.2099}
#'
#' Bell, C., Paterson, D. H., Kowalchuk, J. M., Padilla, J., & Cunningham, D. A. (2001). A comparison of modelling
#' techniques used to characterise oxygen uptake kinetics during the on-transient of exercise. Experimental
#' Physiology, 86(5), 667-676. \doi{10.1113/eph8602150}
#'
#' Benson, A. P., Bowen, T. S., Ferguson, C., Murgatroyd, S. R., & Rossiter, H. B. (2017). Data collection, handling,
#' and fitting strategies to optimize accuracy and precision of oxygen uptake kinetics estimation from
#' breath-by-breath measurements. Journal of Applied Physiology, 123(1), 227-242.
#' \doi{10.1152/japplphysiol.00988.2016}
#'
#' Francescato, M. P., Cettolo, V., & Bellio, R. (2015). Interpreting the confidence intervals of model parameters of
#' breath-by-breath pulmonary O2 uptake. Experimental Physiology, 100(4), 475. \doi{10.1113/EP085043}
#'
#' Gravelle, B. M. R., Murias, J. M., Spencer, M. D., Paterson, D. H., & Kowalchuk, J. M. (2012). Adjustments of
#' pulmonary O2 uptake and muscle deoxygenation during ramp incremental exercise and constant-load moderate-intensity
#' exercise in young and older adults. Journal of Applied Physiology, 113(9), 1466-1475.
#' \doi{10.1152/japplphysiol.00884.2011}
#'
#' Keir, D. A., Murias, J. M., Paterson, D. H., & Kowalchuk, J. M. (2014). Breath-by-breath pulmonary O2 uptake
#' kinetics: effect of data processing on confidence in estimating model parameters. Experimental Physiology, 99(11),
#' 1511-1522. \doi{10.1113/expphysiol.2014.080812}
#'
#' Murgatroyd, S. R., Ferguson, C., Ward, S. A., Whipp, B. J., & Rossiter, H. B. (2011). Pulmonary O2 uptake kinetics
#' as a determinant of high-intensity exercise tolerance in humans. Journal of Applied Physiology, 110(6), 1598-1606.
#' \doi{10.1152/japplphysiol.01092.2010}
#'
#' Ozyener, F., Rossiter, H. B., Ward, S. A., & Whipp, B. J. (2001). Influence of exercise intensity on the on- and
#' off-transient kinetics of pulmonary oxygen uptake in humans. The Journal of Physiology, 533(3), 891-902.
#' \doi{10.1111/j.1469-7793.2001.t01-1-00891.x}
#'
#' Rossiter, H. B., Ward, S. A., Kowalchuk, J. M., Howe, F. A., Griffiths, J. R., & Whipp, B. J. (2002). Dynamic
#' asymmetry of phosphocreatine concentration and O2 uptake between the on- and off-transients of moderate- and
#' high-intensity exercise in humans. The Journal of Physiology, 541(3), 991-1002. \doi{10.1113/jphysiol.2001.012910}
#'
#' Whipp, B. J., Ward, S. A., Lamarra, N., Davis, J. A., & Wasserman, K. (1982). Parameters of ventilatory and gas
#' exchange dynamics during exercise. Journal of Applied Physiology, 52(6), 1506-1513.
#' \doi{10.1152/jappl.1982.52.6.1506}
#'
#' @return a [tibble][tibble::tibble-package] of class `whippr_kinetics` containing one row and the nested columns:
#' \item{data_outliers}{The raw data containing additional columns that identify breaths as outliers.}
#' \item{data_processed}{The processed data that were fitted.}
#' \item{data_fitted}{The time and VO2 that were fitted, with the fitted values and the residuals.}
#' \item{model}{A `nls` object. The model used in the VO2 kinetics fitting.}
#' \item{model_summary}{The parameters of the model, with their confidence intervals.}
#' \item{model_derived}{The values derived from the parameters (`term`, `estimate` and `unit`). See
#' `?perform_kinetics`.}
#' \item{fit_window}{The fits over windows of growing length, when the end of phase II was looked for.}
#'
#' Plot it with [autoplot()][autoplot.whippr_kinetics], and check the analysis with [kinetics_checks()],
#' [kinetics_transitions()] and [kinetics_diagnostics()].
#'
#' @export
#'
#' @examples
#' ## get file path from example data
#' path_example <- system.file("example_cosmed.xlsx", package = "whippr")
#'
#' ## read data
#' df <- read_data(path = path_example)
#'
#' ## VO2 kinetics analysis
#' results_kinetics <- vo2_kinetics(
#'   .data = df,
#'   intensity_domain = "moderate",
#'   protocol_onsets = c(360, 1080, 1800),
#'   protocol_baseline_length = 360,
#'   protocol_transition_length = 360,
#'   cleaning_baseline_fit = c("linear", "exponential", "exponential"),
#'   verbose = FALSE
#' )
#'
#' results_kinetics$model_summary[[1]]
#' results_kinetics$model_derived[[1]]
vo2_kinetics <- function(
  .data,
  intensity_domain = c("moderate", "heavy", "severe"),
  vo2_column = "VO2",
  protocol_onsets,
  protocol_baseline_length,
  protocol_transition_length,
  protocol_transient = c("on", "off"),
  protocol_work_rates = NULL,
  cleaning_method = NULL,
  cleaning_sd = 3,
  cleaning_baseline_fit = "linear",
  cleaning_keep_early = 20,
  fit_level = 0.95,
  fit_data = c("bins", "breaths"),
  fit_bin_average = 5,
  fit_model = c("mono", "bi", "tri"),
  fit_time_delay = TRUE,
  fit_phase_1_length = 20,
  fit_baseline_length = 120,
  fit_transition_length = NULL,
  vo2max = NULL,
  verbose = TRUE
) {
  ## the data of one file, or a list with the data of each file: `detect_outliers()` checks how they were read
  if (missing(.data) || !is.list(.data)) {
    stop("Did you forget to pass the raw data to the `.data` argument?", call. = FALSE)
  }
  intensity_domain <- match.arg(intensity_domain)
  if (is.null(cleaning_method)) {
    cleaning_method <- if (intensity_domain == "moderate") "model" else "local"
  }

  data_outliers <- detect_outliers(
    .data = .data,
    test_type = "kinetics",
    vo2_column = vo2_column,
    cleaning_method = cleaning_method,
    cleaning_sd = cleaning_sd,
    cleaning_baseline_fit = cleaning_baseline_fit,
    cleaning_keep_early = cleaning_keep_early,
    protocol_onsets = protocol_onsets,
    protocol_baseline_length = protocol_baseline_length,
    protocol_transition_length = protocol_transition_length,
    verbose = verbose
  )

  data_processed <- process_data(
    .data = data_outliers,
    fit_bin_average = fit_bin_average,
    fit_data = fit_data
  )

  data_kinetics <- perform_kinetics(
    .data = data_processed,
    intensity_domain = intensity_domain,
    fit_level = fit_level,
    fit_model = fit_model,
    fit_time_delay = fit_time_delay,
    fit_phase_1_length = fit_phase_1_length,
    fit_baseline_length = fit_baseline_length,
    fit_transition_length = fit_transition_length,
    protocol_transient = protocol_transient,
    protocol_work_rates = protocol_work_rates,
    vo2max = vo2max,
    verbose = verbose
  )

  out <- cbind(tibble::tibble(data_outliers = list(data_outliers)), data_kinetics)

  ## how the analysis was done travels with it, so that it can be checked and repeated
  onsets <- onsets_by_file(protocol_onsets, .data)
  settings <- c(
    attr(data_kinetics, "kinetics"),
    list(
      ## one value per transition: its onset, in the time of its file, and which file it is in
      protocol_onsets = unlist(onsets),
      protocol_files = rep(seq_along(onsets), lengths(onsets)),
      protocol_baseline_length = protocol_baseline_length,
      protocol_transition_length = protocol_transition_length,
      fit_data = attr(data_processed, "fit_data"),
      fit_bin_average = fit_bin_average
    )
  )
  tibble::new_tibble(out, nrow = 1L, class = "whippr_kinetics", kinetics = settings)
}

#' Perform VO2 kinetics fitting
#'
#' Performs the fitting process for the VO2 kinetics analysis. At this point, the data should already have been
#' cleaned (outliers removed) and processed
#' (interpolated, time-aligned, ensembled-averaged, and bin-averaged).
#'
#' @param .data The data retrieved from `process_data()`.
#' @inheritParams vo2_kinetics
#'
#' @details
#' See `?vo2_kinetics` for the models and how the end of phase II is found.
#'
#' The values derived from the parameters (`model_derived`) are given with their `unit`: seconds, the unit of VO2,
#' its volume for the O2 deficit (mL when VO2 is in mL/min), per watt for the gain, or %. They are:
#'
#' * `mean_response_time`: the area between the fitted response and the level it is heading to, over the
#' amplitude, counted from the onset of the transition (Bell et al., 2001). For one exponential it is the time delay
#' plus the time constant, when the curve covers 63% of its rise. With three exponentials phase I and phase II are
#' weighted by their amplitudes, and so are the two exponentials in recovery.
#' * `time_to_steady_state`: when the fitted response has covered 98% (1 - exp(-4)) of the rise that phase II is
#' heading to: the time delay plus four time constants for one exponential. Keir et al. (2014) took the steady state
#' from this time on; there is no agreed definition.
#' * `o2_deficit` (moderate domain): the oxygen that was not taken up while VO2 lagged behind its steady state
#' (Whipp et al., 1982): the area between the level that phase II is heading to and the data that were fitted (the
#' bins, or the breaths), from the onset to the end of the fit, by the trapezoidal rule. In the heavy and severe
#' domains there is no steady state to compare with, so it is not given.
#' * `recovery_vo2` (`protocol_transient = "off"`): the level that VO2 is heading to in recovery.
#' * `gain`: the amplitude per watt of the step in work rate (with `protocol_work_rates`).
#' * `end_exercise_vo2`, `slow_component`, `slow_component_percent` (heavy and severe domains): the VO2 of the last
#' 30 seconds, how far it is above the level phase II is heading to, and that as a percentage of the whole
#' response.
#' * `slow_component_reserve_percent`, `end_exercise_percent_max` (with `vo2max`): the slow component as a
#' percentage of the room left between the level phase II is heading to and VO2max (Keir et al., 2016), and the
#' VO2 at the end of exercise as a percentage of VO2max.
#'
#' @references
#' Keir, D. A., Copithorne, D. B., Hodgson, M. D., Pogliaghi, S., Rice, C. L., & Kowalchuk, J. M. (2016). The slow
#' component of pulmonary O2 uptake accompanies peripheral muscle fatigue during high-intensity exercise. Journal of
#' Applied Physiology, 121(2), 493-502. \doi{10.1152/japplphysiol.00249.2016}
#'
#' @return a [`tibble`][`tibble::tibble-package`] of class `whippr_kinetics` containing one row and the nested
#' columns:
#' \item{data_processed}{The processed data, `.data`.}
#' \item{data_fitted}{The time and VO2 that were fitted, with the fitted values and the residuals.}
#' \item{model}{A `nls` object. The model used in the VO2 kinetics fitting.}
#' \item{model_summary}{The parameters of the model, with their confidence intervals.}
#' \item{model_derived}{The values derived from the parameters, with their unit.}
#' \item{fit_window}{The fits over windows of growing length, when the end of phase II was looked for.}
#'
#' Plot it with [autoplot()][autoplot.whippr_kinetics].
#'
#' @export
perform_kinetics <- function(
  .data,
  intensity_domain = c("moderate", "heavy", "severe"),
  fit_level = 0.95,
  fit_model = c("mono", "bi", "tri"),
  fit_time_delay = TRUE,
  fit_phase_1_length = 20,
  fit_baseline_length = 120,
  fit_transition_length = NULL,
  protocol_transient = c("on", "off"),
  protocol_work_rates = NULL,
  vo2max = NULL,
  verbose = TRUE
) {
  if (is.null(attr(.data, "processed_data"))) {
    stop("It looks like you did not process your data with `process_data()`", call. = FALSE)
  }
  intensity_domain <- match.arg(intensity_domain)
  fit_model <- match.arg(fit_model)
  protocol_transient <- match.arg(protocol_transient)
  if (any(c(fit_phase_1_length, fit_baseline_length) < 0)) {
    stop("All the `fit_*` arguments must be positive values.", call. = FALSE)
  }
  if (!is.numeric(fit_level) || length(fit_level) != 1 || !isTRUE(fit_level > 0 && fit_level < 1)) {
    stop("`fit_level` must be a confidence level between 0 and 1, such as 0.95.", call. = FALSE)
  }
  seconds <- is.numeric(fit_transition_length) && length(fit_transition_length) == 1
  is_end <- is.null(fit_transition_length) || identical(fit_transition_length, "auto") ||
    (seconds && isTRUE(fit_transition_length > fit_phase_1_length))
  if (!is_end) {
    stop(
      "`fit_transition_length` must be a number of seconds longer than `fit_phase_1_length`, or \"auto\".",
      call. = FALSE
    )
  }
  if (fit_model != "mono" && !is.null(fit_transition_length)) {
    warning(
      "`fit_transition_length` is not used with `fit_model = \"", fit_model, "\"`: the whole transition is fitted.",
      call. = FALSE
    )
  }
  if (
    !is.null(protocol_work_rates) &&
      (!is.numeric(protocol_work_rates) || length(protocol_work_rates) != 2 || diff(protocol_work_rates) <= 0)
  ) {
    stop(
      "`protocol_work_rates` must hold the work rate of the baseline and the higher work rate of the transition.",
      call. = FALSE
    )
  }
  if (protocol_transient == "off") {
    ## the gain and the slow component describe the onset of exercise
    protocol_work_rates <- vo2max <- NULL
  }

  time_column <- attr(.data, "time_column")
  vo2_column <- attr(.data, "vo2_column")
  check_vo2_unit(vo2max, .data, vo2_column, "vo2max")
  ## a breath without VO2 is left out
  known <- !is.na(.data[[vo2_column]])
  time <- .data[[time_column]][known]
  vo2 <- .data[[vo2_column]][known]

  if (min(time) >= 0) {
    stop(
      "It looks like you forgot to normalize the time column. At this point, the time at baseline should have ",
      "negative values.", call. = FALSE
    )
  }
  if (isTRUE(stats::sd(vo2, na.rm = TRUE) == 0)) {
    stop("The `", vo2_column, "` column has the same value throughout: there is no response to fit.", call. = FALSE)
  }

  # baseline -----------------------------------------------------------------
  in_baseline <- is_baseline(time, fit_baseline_length)
  if (sum(in_baseline) < 2) {
    stop(
      "The last ", fit_baseline_length, " s before the onset hold fewer than two data points: make ",
      "`fit_baseline_length` longer.", call. = FALSE
    )
  }
  baseline <- mean(vo2[in_baseline])
  baseline_error <- stats::sd(vo2[in_baseline]) / sqrt(sum(in_baseline))
  baseline_half_width <- stats::qt((1 + fit_level) / 2, sum(in_baseline) - 1) * baseline_error
  baseline_summary <- data.frame(
    term = "baseline",
    estimate = baseline,
    std_error = baseline_error,
    statistic = baseline / baseline_error,
    p_value = 2 * stats::pt(-abs(baseline / baseline_error), sum(in_baseline) - 1),
    conf_low = baseline - baseline_half_width,
    conf_high = baseline + baseline_half_width
  )

  # where the fit ends ---------------------------------------------------------
  if (is.null(fit_transition_length)) {
    fit_transition_length <- if (protocol_transient == "off") {
      ## the whole recovery
      max(time)
    } else if (intensity_domain == "moderate") {
      240
    } else {
      "auto"
    }
  }
  in_transition <- time > 0
  fit_window <- NULL

  if (fit_model != "mono") {
    ## these models describe the slow component, so the whole transition is fitted
    fit_end <- max(time)
  } else if (identical(fit_transition_length, "auto")) {
    if (protocol_transient == "off" || !fit_time_delay) {
      stop(
        "`fit_transition_length = \"auto\"` looks for the slow component at the onset of exercise, with a time delay ",
        "in the model.", call. = FALSE
      )
    }
    fit_window <- phase2_windows(time[in_transition], vo2[in_transition], baseline, fit_phase_1_length, fit_level)
    fit_end <- phase2_end(fit_window)
    if (is.na(fit_end)) {
      fit_end <- max(time)
      if (verbose) message("No slow component was found: the whole transition was fitted.")
    } else if (verbose) {
      message("Phase II was fitted up to ", round(fit_end), " s. See `autoplot()` with `type = \"window\"`.")
    }
  } else {
    fit_end <- fit_transition_length
  }
  ## the fit ends with the data
  fit_end <- min(fit_end, max(time))

  # fit ------------------------------------------------------------------------
  ## phase I is left out, unless the model describes it or has no time delay
  fit_start <- if (fit_model == "tri" || !fit_time_delay) 0 else fit_phase_1_length
  in_fit <- is_fitted(time, fit_start, fit_end)
  model <- fit_exponential(time[in_fit], vo2[in_fit], baseline, fit_model, protocol_transient, fit_time_delay)
  model_summary <- rbind(baseline_summary, fit_summary(model, fit_level))
  estimate <- stats::setNames(model_summary$estimate, model_summary$term)

  shown <- in_baseline | in_fit
  data_fitted <- data.frame(
    time = time[shown],
    vo2 = vo2[shown],
    fitted = c(rep(baseline, sum(in_baseline)), as.vector(stats::fitted(model))),
    row.names = NULL
  )
  data_fitted$residual <- data_fitted$vo2 - data_fitted$fitted
  names(data_fitted)[1:2] <- c(time_column, vo2_column)

  ## the rise that phase II is heading to; with phase I in the model, phase I is part of it
  amplitude <- estimate[["Amp"]]
  if (fit_model == "tri") {
    amplitude <- amplitude + estimate[["Amp_p1"]] * (1 - exp(-estimate[["TD"]] / estimate[["tau_p1"]]))
  }
  if (fit_model == "bi" && protocol_transient == "off") {
    ## in recovery both exponentials lead to the final level
    amplitude <- amplitude + estimate[["Amp_sc"]]
  }
  ## the O2 deficit: the area between the level that phase II is heading to and the data, from the onset to the end of
  ## the fit (Whipp et al., 1982)
  o2_deficit <- if (intensity_domain == "moderate" && protocol_transient == "on") {
    area_under(time, baseline + amplitude - vo2, 0, fit_end)
  }
  unit <- unit_of(.data, vo2_column)
  model_derived <- derived_values(
    model_summary, amplitude, time[in_transition], vo2[in_transition],
    intensity_domain, protocol_transient, protocol_work_rates, vo2max, o2_deficit, unit
  )
  if (fit_model != "mono" && protocol_transient == "on") {
    ## the slow component of the model, at the end of exercise
    slow_component <- estimate[["Amp_sc"]] * (1 - exp(-(max(time) - estimate[["TD_sc"]]) / estimate[["tau_sc"]]))
    model_derived <- rbind(
      model_derived,
      data.frame(
        term = c("primary_amplitude", "slow_component_model"), estimate = c(amplitude, slow_component), unit = unit
      )
    )
  }

  out <- list(
    data_processed = list(.data),
    data_fitted = list(tibble::as_tibble(data_fitted)),
    model = list(model),
    model_summary = list(tibble::as_tibble(model_summary)),
    model_derived = list(tibble::as_tibble(model_derived)),
    fit_window = list(if (is.null(fit_window)) NULL else tibble::as_tibble(fit_window))
  )
  settings <- list(
    intensity_domain = intensity_domain,
    fit_level = fit_level,
    fit_model = fit_model,
    fit_time_delay = fit_time_delay,
    fit_phase_1_length = fit_phase_1_length,
    fit_baseline_length = fit_baseline_length,
    fit_start = fit_start,
    fit_end = fit_end,
    protocol_transient = protocol_transient,
    protocol_work_rates = protocol_work_rates,
    vo2max = vo2max
  )
  tibble::new_tibble(out, nrow = 1L, class = "whippr_kinetics", kinetics = settings)
}

## The level that phase II is heading to: with phase I in the model, phase I is part of it; in recovery, the level at
## the end of the fall
kinetics_level <- function(estimate, derived) {
  if ("recovery_vo2" %in% names(derived)) return(derived[["recovery_vo2"]])
  if ("primary_amplitude" %in% names(derived)) return(estimate[["baseline"]] + derived[["primary_amplitude"]])
  estimate[["baseline"]] + estimate[["Amp"]]
}

## The fitted model over the data, with its residuals
plot_kinetics <- function(object) {
  settings <- attr(object, "kinetics")
  processed <- object$data_processed[[1]]
  vo2_column <- attr(processed, "vo2_column")
  time <- processed[[attr(processed, "time_column")]]
  vo2 <- processed[[vo2_column]]
  model <- object$model[[1]]
  model_summary <- object$model_summary[[1]]
  fit_baseline_length <- settings$fit_baseline_length
  fit_start <- settings$fit_start
  fit_end <- settings$fit_end
  fit_model <- settings$fit_model
  transient <- settings$protocol_transient
  unit <- unit_of(processed, vo2_column)
  colours <- whippr_colours()
  data <- data.frame(x = time, y = vo2)[time >= -fit_baseline_length, ]
  fitted <- data.frame(x = object$data_fitted[[1]][[1]], residual = object$data_fitted[[1]]$residual)
  ## the model drawn smooth: solid where it was fitted, dashed in phase I when it was left out, and beyond the fit
  ## the baseline holds until the time delay, which three exponentials start from the onset
  has_delay <- "TD" %in% model_summary$term && fit_model != "tri"
  delay <- if (has_delay) model_summary$estimate[model_summary$term == "TD"] else 0
  curve <- data.frame(x = seq(delay, max(time), length.out = 400))
  curve$y <- as.vector(stats::predict(model, newdata = data.frame(t = curve$x)))
  curve$part <- ifelse(curve$x < fit_start, "phase I", ifelse(curve$x > fit_end, "beyond", "fitted"))
  baseline_line <- data.frame(x = c(-fit_baseline_length, delay), y = model_summary$estimate[1])
  estimate <- stats::setNames(model_summary$estimate, model_summary$term)
  tau <- model_summary[model_summary$term == "tau", ]
  derived <- stats::setNames(object$model_derived[[1]]$estimate, object$model_derived[[1]]$term)

  ## the answer: the curve at the mean response time, and how much of the response it has covered there
  response_time <- derived[["mean_response_time"]]
  at <- c(response_time, as.vector(stats::predict(model, newdata = data.frame(t = response_time))))
  width <- diff(range(data$x))
  rise <- diff(range(data$y))
  amplitude <- kinetics_level(estimate, derived) - estimate[["baseline"]]
  label <- label_layers(
    at[1], at[2], label_x = at[1] + 0.16 * width, label_y = estimate[["baseline"]] + 0.35 * amplitude,
    value = sprintf("\u03c4 %.1f s", tau$estimate),
    detail = sprintf(
      "%g%% CI %.1f to %.1f s\n%.0f%% of the response at %.0f s", 100 * settings$fit_level,
      tau$conf_low, tau$conf_high, 100 * (at[2] - estimate[["baseline"]]) / amplitude, response_time
    ),
    colours = colours, bend = if (transient == "on") 0.25 else -0.25
  )

  ## in the heavy and severe domains, the slow component above the level phase II is heading to
  slow <- if ("slow_component" %in% names(derived) && fit_model == "mono") {
    level <- estimate[["baseline"]] + estimate[["Amp"]]
    end <- max(data$x)
    ## the label goes under the projected level and under the data above its text, where there are none
    under <- min(level, data$y[data$x >= end - 0.35 * width], na.rm = TRUE)
    list(
      ggplot2::annotate(
        "segment", x = fit_end, xend = end, y = level, yend = level, colour = colours[["second"]], linewidth = 0.5,
        linetype = "22"
      ),
      ggplot2::annotate(
        "segment", x = end, xend = end, y = level, yend = derived[["end_exercise_vo2"]], colour = colours[["second"]],
        linewidth = 0.8
      ),
      ggplot2::annotate(
        "text", x = end, y = under - 0.03 * rise, hjust = 1, vjust = 1, size = 3,
        label = trimws(sprintf(
          "slow component %.0f %s", derived[["slow_component"]], unit
        )), colour = colours[["second"]]
      )
    )
  }

  response <- ggplot2::ggplot(data, ggplot2::aes(x, y)) +
    ggplot2::geom_vline(xintercept = 0, colour = colours[["faint"]], linewidth = 0.4) +
    ggplot2::geom_point(shape = 21, size = 1.6, stroke = 0.5, colour = colours[["muted"]], fill = colours[["paper"]]) +
    ggplot2::geom_line(
      ggplot2::aes(group = part), data = curve[curve$part != "fitted", ], colour = colours[["curve"]], linewidth = 0.5,
      linetype = "22"
    ) +
    ggplot2::geom_line(data = baseline_line, colour = colours[["curve"]], linewidth = 0.9) +
    ggplot2::geom_line(data = curve[curve$part == "fitted", ], colour = colours[["curve"]], linewidth = 0.9) +
    slow +
    label +
    ggplot2::labs(
      title = gas_label(if (transient == "on") "VO2 kinetics" else "VO2 kinetics in recovery", bold = TRUE),
      subtitle = sprintf(
        "%s fitted from %.0f to %.0f s; dashed, the curve outside the fitted data",
        c(
          mono = "One exponential", bi = "Two exponentials", tri = "Three exponentials"
        )[[fit_model]], fit_start, fit_end
      ),
      x = NULL, y = gas_label(axis_label(vo2_column, unit))
    ) +
    theme_whippr()

  residuals <- ggplot2::ggplot(fitted, ggplot2::aes(x, residual)) +
    ggplot2::geom_hline(yintercept = 0, colour = colours[["faint"]], linewidth = 0.4) +
    ggplot2::geom_line(colour = colours[["muted"]], linewidth = 0.4) +
    ggplot2::coord_cartesian(xlim = range(data$x)) +
    residual_scale(fitted$residual) +
    ggplot2::labs(
      x = axis_label(if (transient == "on") "Time from the onset" else "Time from the end of exercise", "s"),
      y = "Residual"
    ) +
    theme_whippr() +
    ggplot2::theme(plot.margin = ggplot2::margin(0, 12, 12, 12))

  wrap_on_paper(response, residuals, ncol = 1, heights = c(6, 1))
}

plot_fit_window <- function(fit_window, fit_end) {
  colours <- whippr_colours()
  panel <- function(column, title) {
    data <- data.frame(x = fit_window$end, y = fit_window[[column]])
    ggplot2::ggplot(data, ggplot2::aes(x, y)) +
      ggplot2::geom_vline(xintercept = fit_end, colour = colours[["accent"]], linewidth = 0.6, linetype = "22") +
      ggplot2::geom_line(colour = colours[["curve"]], linewidth = 0.6) +
      ggplot2::geom_point(shape = 21, size = 1.6, colour = colours[["curve"]], fill = colours[["paper"]]) +
      ggplot2::labs(x = "End of the fitted window (s)", y = NULL, title = title) +
      theme_whippr(base_size = 10)
  }

  ## how the end was found: the level line and the rising line fitted to the time constants, and where they meet
  hinge <- phase2_hinge(fit_window)
  found <- !is.na(phase2_end(fit_window))
  meeting <- if (found) {
    ## the label sits above the level line, where the time constants are not: before the bend when there is room
    width <- diff(range(fit_window$end))
    before <- hinge$end > min(fit_window$end) + 0.35 * width
    ## with an early bend the label goes to the right, under the rising line, with room made for it below
    span <- diff(range(fit_window$tau))
    c(
      label_layers(
        hinge$end, hinge$level, label_x = hinge$end + (if (before) -0.05 else 0.3) * width,
        label_y = if (before) hinge$level + 0.7 * (max(fit_window$tau) - hinge$level) else hinge$level - 0.1 * span,
        value = sprintf("%.0f s", hinge$end), detail = "end of phase II: the level line\nmeets the rising line",
        colours = colours, hjust = as.numeric(before), bend = if (before) 0.2 else -0.2
      ),
      if (!before) list(ggplot2::expand_limits(y = hinge$level - 0.6 * span))
    )
  }

  wrap_on_paper(
    panel("tau", "Time constant (s)") +
      hinge_line(fit_window, colours) +
      meeting +
      ggplot2::labs(subtitle = if (found) {
        "Green, the level line and the rising line fitted to the time constants: phase II ends where they meet"
      } else if (is.null(hinge)) {
        "Too few windows to look for the end of phase II: the whole transition is fitted"
      } else {
        "Green, the two lines fitted to the time constants: no rise of more than 15%, so the whole transition is fitted"
      }),
    panel("tau_interval", "Half-width of its confidence interval (s)"),
    panel("chi_square", "Mean squared residual"),
    ncol = 1
  )
}

## The level line and the rising line of `phase2_hinge()`, drawn over the time constants
hinge_line <- function(fit_window, colours) {
  hinge <- phase2_hinge(fit_window)
  if (is.null(hinge)) return(NULL)
  lines <- data.frame(x = c(min(fit_window$end), hinge$end, max(fit_window$end)), y = hinge$level)
  lines$y[3] <- hinge$last
  ggplot2::geom_line(ggplot2::aes(x, y), data = lines, inherit.aes = FALSE, colour = colours[["accent"]], linewidth = 1)
}

#' Process data for VO2 kinetics fitting
#'
#' It removes the outliers detected through `detect_outliers()`, and the breaths without VO2, and puts the
#' transitions together. With `fit_data = "bins"` each transition is interpolated, the transitions are
#' ensemble-averaged into one, and a bin-average is performed. With `fit_data = "breaths"` the breaths of all the
#' transitions are kept as they are. Time zero is the onset of the transition: the baseline has negative times.
#'
#' @param .data The data retrieved from `detect_outliers()`.
#' @param fit_bin_average The bin average to be performed for the final fit, in seconds. Default to `5`.
#' @param fit_data `"bins"` (the default) or `"breaths"`. See `?vo2_kinetics`.
#'
#' @return a [tibble][tibble::tibble-package] with the data to be fitted.
#' @export
process_data <- function(.data, fit_bin_average = 5, fit_data = c("bins", "breaths")) {
  fit_data <- match.arg(fit_data)
  if (!"transition" %in% names(.data)) {
    stop("The data have no `transition` column: use `detect_outliers()` first.", call. = FALSE)
  }
  if (!is.numeric(fit_bin_average) || length(fit_bin_average) != 1 || !isTRUE(fit_bin_average > 0)) {
    stop("`fit_bin_average` must be one positive number of seconds.", call. = FALSE)
  }
  ## numeric_columns(), also through interpolate(), leaves out the outliers and the band
  clean <- .data[!is.na(.data[[attr(.data, "vo2_column")]]), setdiff(names(.data), "phase")]

  metadata <- attributes(.data)
  metadata$processed_data <- TRUE
  metadata$fit_data <- fit_data

  if (fit_data == "breaths") {
    breaths <- numeric_columns(clean)
    metadata$data_status <- "processed data - breaths of all transitions"
    return(new_whippr_tibble(tibble::as_tibble(breaths[order(breaths[[1]]), ], .name_repair = "minimal"), metadata))
  }

  ## each transition is interpolated on its own, to the same whole seconds from its onset
  transitions <- lapply(split(clean, clean$transition), interpolate)
  in_all <- Reduce(intersect, lapply(transitions, names))
  stacked <- do.call(rbind, lapply(transitions, function(transition) as.data.frame(transition)[in_all]))

  out <- new_whippr_tibble(stacked, metadata) |>
    perform_average(type = "ensemble") |>
    perform_average(type = "bin", bins = fit_bin_average)

  attr(out, "data_status") <- paste0("processed data - ", fit_bin_average, "-s bin averaged")
  out
}
