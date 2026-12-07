#' Detect outliers
#'
#' It finds the breaths that do not belong to the response, such as those from
#' a swallow, a cough or a sigh. A band is drawn around the response, and the
#' breaths outside the band are flagged as outliers.
#'
#' @param .data Data retrieved from `read_data()` for a **kinetics** test, or
#'   the data retrieved from `incremental_normalize()` for an **incremental** test.
#'   For a kinetics test in several files, a list with the data of each file. See
#'   `Several files` in `?vo2_kinetics`.
#' @param test_type The test to be analyzed. Either 'incremental' or 'kinetics'.
#' @param vo2_column The name (quoted) of the column containing the absolute oxygen uptake (VO2) data. Default to `VO2`.
#' @param cleaning_method How the band is drawn. `"model"` fits the response
#'   (kinetics tests only) and `"local"` uses the breaths around each breath.
#'   Default (`NULL`) is `"model"` for a kinetics test and `"local"` for an
#'   incremental test. See `Details`.
#' @param cleaning_sd Half the width of the band, in standard deviations.
#'   Default to `3`.
#' @param cleaning_baseline_fit For **kinetics** tests with
#'   `cleaning_method = "model"` only. How each baseline is fitted: `"linear"`
#'   (a flat line) or `"exponential"` (for a baseline that is the recovery of
#'   the transition before it). Either one value for all the transitions, or
#'   one value per transition.
#' @param cleaning_keep_early For **kinetics** tests with
#'   `cleaning_method = "model"` only. For how many seconds after each onset no
#'   breath is flagged. Default to `20`. See `Details`.
#' @param protocol_onsets For **kinetics** test only. The time, in seconds, at
#'   which each transition started. For example, `c(360, 1080, 1800)` for
#'   three transitions that started 6, 18 and 30 minutes into the file. With
#'   several files, a list with the onsets of each file, or one onset per file.
#' @param protocol_baseline_length For **kinetics** test only. How many seconds
#'   before each onset are used as baseline.
#' @param protocol_transition_length For **kinetics** test only. How many
#'   seconds after each onset are used as transition.
#' @param verbose A boolean indicating whether messages should be printed in the console. Default to `TRUE`.
#'
#' @details
#' Breath-by-breath data scatter around the underlying response, and that
#' scatter is close to a Gaussian distribution (Lamarra et al., 1987). A breath
#' more than three standard deviations away is therefore not expected by
#' chance: about 3 breaths in 1000 are. Lamarra et al. (1987) deleted the
#' breaths more than three standard deviations from the mean, and Benson et
#' al. (2017) those outside the 99.7% band of the fitted response, which is
#' the same three standard deviations.
#'
#' Two ways of drawing the band are available:
#'
#' * `"model"`: each transition is fitted (a flat or exponential baseline, and
#'   a mono-exponential transition) and the band is the prediction band of the
#'   fit, as in Keir et al. (2014) and Benson et al. (2017). This is the
#'   default for kinetics tests. A mono-exponential does not describe the first
#'   seconds of a transition (phase I), so a breath there can be far from the
#'   fit without being wrong: Keir et al. (2014) took care not to delete data
#'   early in the transition. No breath is therefore flagged in the first
#'   `cleaning_keep_early` seconds after each onset. Keir et al. (2014) give no
#'   duration: the 20 seconds are the usual length of phase I, and a choice of
#'   this package.
#' * `"local"`: for each breath, a line is fitted to the 30 breaths around it,
#'   and the band is that line plus or minus `cleaning_sd` standard deviations
#'   of those breaths around their line. It needs no model of the response, so
#'   it suits incremental tests and transitions that a mono-exponential does
#'   not describe. The published descriptions of this approach ("the local
#'   mean") do not say how many breaths to use: the 30 breaths are a choice of
#'   this package, made because shorter windows flag many good breaths.
#'
#' For a kinetics test, the time column of the result is counted from the
#' onset of each transition (the baseline has negative times), and the breaths
#' outside the transitions are left out.
#'
#' Plot the result with [autoplot()]: the band, the breaths, and the outliers
#' in red.
#'
#' @references
#' Benson, A. P., Bowen, T. S., Ferguson, C., Murgatroyd, S. R., & Rossiter, H. B. (2017). Data collection, handling,
#' and fitting strategies to optimize accuracy and precision of oxygen uptake kinetics estimation from
#' breath-by-breath measurements. Journal of Applied Physiology, 123(1), 227-242.
#' \doi{10.1152/japplphysiol.00988.2016}
#'
#' Keir, D. A., Murias, J. M., Paterson, D. H., & Kowalchuk, J. M. (2014). Breath-by-breath pulmonary O2 uptake
#' kinetics: effect of data processing on confidence in estimating model parameters. Experimental Physiology, 99(11),
#' 1511-1522. \doi{10.1113/expphysiol.2014.080812}
#'
#' Lamarra, N., Whipp, B. J., Ward, S. A., & Wasserman, K. (1987). Effect of interbreath fluctuations on
#' characterizing exercise gas exchange kinetics. Journal of Applied Physiology, 62(5), 2003-2012.
#' \doi{10.1152/jappl.1987.62.5.2003}
#'
#' @return a [tibble][tibble::tibble-package] with the data and, for each
#'   breath, the time (`x`) and VO2 (`y`) used, the value of the response
#'   (`fitted`), the residual (`residual`), the band (`pred_low`, `pred_high`)
#'   and whether the breath is an `outlier`.
#' @export
#'
#' @examples
#' ## get file path from example data
#' path_example <- system.file("example_cosmed.xlsx", package = "whippr")
#'
#' ## read data
#' df <- read_data(path = path_example)
#'
#' ## detect outliers
#' data_outliers <- detect_outliers(
#'   .data = df,
#'   test_type = "kinetics",
#'   vo2_column = "VO2",
#'   cleaning_baseline_fit = c("linear", "exponential", "exponential"),
#'   protocol_onsets = c(360, 1080, 1800),
#'   protocol_baseline_length = 360,
#'   protocol_transition_length = 360,
#'   verbose = FALSE
#'  )
#'
#' ## plot the outliers
#' autoplot(data_outliers)
#'
#' ## get file path from example data
#' path_example_ramp <- system.file("ramp_cosmed.xlsx", package = "whippr")
#'
#' ## read data from ramp test
#' df_ramp <- read_data(path = path_example_ramp)
#'
#' ## normalize incremental test data
#' ramp_normalized <- incremental_normalize(
#'   .data = df_ramp,
#'   incremental_type = "ramp",
#'   has_baseline = TRUE,
#'   baseline_length = 240,
#'   work_rate_magic = TRUE,
#'   baseline_intensity = 20,
#'   ramp_increase = 25
#' )
#'
#' ## detect ramp outliers
#' data_ramp_outliers <- detect_outliers(
#'   .data = ramp_normalized,
#'   test_type = "incremental",
#'   vo2_column = "VO2",
#'   verbose = FALSE
#'  )
detect_outliers <- function(
  .data,
  test_type = c("incremental", "kinetics"),
  vo2_column = "VO2",
  cleaning_method = NULL,
  cleaning_sd = 3,
  cleaning_baseline_fit = "linear",
  cleaning_keep_early = 20,
  protocol_onsets,
  protocol_baseline_length,
  protocol_transition_length,
  verbose = TRUE
) {
  if (missing(.data)) {
    stop("No data, no fun. Please, pass the data retrieved from 'read_data()' to the function.", call. = FALSE)
  }
  ## a kinetics test can be in several files: the checks look at each of them
  files <- if (is.data.frame(.data)) list(.data) else .data
  in_every_file <- function(check) all(vapply(files, check, logical(1)))
  if (!is.list(.data) || length(files) == 0 || !in_every_file(function(file) !is.null(attr(file, "read_data")))) {
    stop(
      "It looks like you did not read your data with the `read_data()` function. Make sure you use it before ",
      "continuing.", call. = FALSE
    )
  }
  if (missing(test_type)) {
    stop(
      "You must specify the type of test these data are related to. See ?detect_outliers for more information.",
      call. = FALSE
    )
  }
  test_type <- match.arg(test_type)
  if (!in_every_file(function(file) vo2_column %in% colnames(file))) {
    stop("It looks like the name of the VO2 column you chose does not exist.", call. = FALSE)
  }
  if (!in_every_file(function(file) !"outlier" %in% colnames(file))) {
    stop(
      "These data already have their outliers. `detect_outliers()` starts from data without outliers.", call. = FALSE
    )
  }
  if (!is.numeric(cleaning_sd) || length(cleaning_sd) != 1 || cleaning_sd <= 0) {
    stop("`cleaning_sd` must be one positive number.", call. = FALSE)
  }
  if (is.null(cleaning_method)) {
    cleaning_method <- if (test_type == "kinetics") "model" else "local"
  }
  cleaning_method <- match.arg(cleaning_method, c("model", "local"))

  time_column <- attr(files[[1]], "time_column")

  if (test_type == "kinetics") {
    if (missing(protocol_onsets) || missing(protocol_baseline_length) || missing(protocol_transition_length)) {
      stop(
        "A kinetics test needs `protocol_onsets`, `protocol_baseline_length` and `protocol_transition_length`. ",
        "See ?detect_outliers for more information.",
        call. = FALSE
      )
    }
    data <- split_transitions(.data, protocol_onsets, protocol_baseline_length, protocol_transition_length)
    series <- unique(data$transition)

    known <- all(cleaning_baseline_fit %in% c("linear", "exponential"))
    if (!length(cleaning_baseline_fit) %in% c(1, length(series)) || !known) {
      stop(
        "`cleaning_baseline_fit` must be \"linear\" or \"exponential\", ",
        "once for all the transitions or once per transition (", length(series), ").",
        call. = FALSE
      )
    }
    baseline_fit <- rep_len(cleaning_baseline_fit, length(series))
    series_of_row <- data$transition
  } else {
    if (is.null(attr(.data, "normalized"))) {
      stop("It looks like the data passed to this function did not come from the `incremental_normalize()` function.
         Please, make sure you use this function before.", call. = FALSE)
    }
    if (cleaning_method == "model") {
      stop("`cleaning_method = \"model\"` is for kinetics tests. Use \"local\" for an incremental test.", call. = FALSE)
    }
    data <- .data
    series <- "the test"
    series_of_row <- rep(series, nrow(data))
  }

  time <- data[[time_column]]
  vo2 <- data[[vo2_column]]

  bands <- lapply(seq_along(series), function(i) {
    rows <- series_of_row == series[i]
    if (cleaning_method == "model") {
      model_bands(time[rows], vo2[rows], cleaning_sd, baseline_fit[i])
    } else {
      local_bands(time[rows], vo2[rows], cleaning_sd)
    }
  })
  ## the rows of each transition follow each other, so the bands line up with the data
  bands <- do.call(rbind, bands)

  results <- data.frame(
    x = time,
    y = vo2,
    fitted = bands$fitted,
    residual = vo2 - bands$fitted,
    pred_low = bands$pred_low,
    pred_high = bands$pred_high
  )
  ## a breath without a band (too few breaths around it) is kept
  results$outlier <- !is.na(results$pred_low) & !is.na(vo2) & (vo2 < results$pred_low | vo2 > results$pred_high)
  ## the model does not describe the first seconds of a transition
  if (test_type == "kinetics" && cleaning_method == "model") {
    results$outlier[time > 0 & time <= cleaning_keep_early] <- FALSE
  }

  ## the results come before the columns that say where each breath belongs
  where <- intersect(c("transition", "phase"), names(data))
  out <- cbind(data[setdiff(names(data), where)], results, data[where])

  if (verbose) {
    n_outliers <- tapply(results$outlier, factor(series_of_row, levels = series), sum)
    message("Outliers found (", cleaning_method, " band of ", cleaning_sd, " standard deviations):")
    message(paste0("  ", n_outliers, " in ", names(n_outliers), collapse = "\n"))
  }

  metadata <- attributes(files[[1]])
  metadata$vo2_column <- vo2_column
  metadata$data_status <- "raw data - outliers detected"
  metadata$test_type <- test_type
  metadata$outliers_detected <- TRUE
  metadata$cleaning <- list(method = cleaning_method, sd = cleaning_sd)

  new_whippr_tibble(out, metadata)
}

#' Plot outliers
#'
#' What `autoplot()` draws for the data retrieved from `detect_outliers()`: the
#' band, the breaths, and the outliers in red. For internal use only.
#'
#' @param .data The data retrieved from `detect_outliers()`.
#'
#' @return a patchwork object for a kinetics test, a ggplot object for an incremental test
#' @keywords internal
plot_outliers <- function(.data) {
  colours <- whippr_colours()
  vo2_column <- if (is.null(attr(.data, "vo2_column"))) "VO2" else attr(.data, "vo2_column")
  vo2_label <- gas_label(axis_label(vo2_column, unit_of(.data, vo2_column)))

  band_plot <- function(data, title) {
    kept <- data[!data$outlier, ]
    out <- data[data$outlier, ]
    ggplot2::ggplot(data, ggplot2::aes(x, y)) +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = pred_low, ymax = pred_high), fill = colours[["faint"]], alpha = 0.35) +
      ggplot2::geom_line(ggplot2::aes(y = fitted), colour = colours[["curve"]], linewidth = 0.6) +
      ggplot2::geom_point(
        data = kept, shape = 21, size = 1.4, stroke = 0.5, colour = colours[["muted"]], fill = colours[["paper"]]
      ) +
      ## the same dot, filled in red
      ggplot2::geom_point(
        data = out, shape = 21, size = 1.4, stroke = 0.5, colour = colours[["outlier"]], fill = colours[["outlier"]]
      ) +
      ggplot2::labs(
        title = title,
        subtitle = sprintf("%d of %d breaths left out (red), outside the grey band", nrow(out), nrow(data)),
        x = axis_label("Time", "s"), y = vo2_label
      ) +
      theme_whippr()
  }

  if (identical(attr(.data, "test_type"), "incremental")) {
    return(band_plot(.data, "Outliers of the incremental test"))
  }

  plots <- lapply(unique(.data$transition), function(transition) {
    data <- .data[.data$transition == transition, ]
    residuals <- ggplot2::ggplot(data, ggplot2::aes(x, residual)) +
      ggplot2::geom_hline(yintercept = 0, colour = colours[["faint"]], linewidth = 0.4) +
      ggplot2::geom_line(colour = colours[["muted"]], linewidth = 0.4) +
      residual_scale(data$residual, zero = FALSE) +
      ggplot2::labs(x = axis_label("Time from the onset", "s"), y = "Residual") +
      theme_whippr(base_size = 9)

    patchwork::wrap_plots(
      band_plot(data, sub("^t", "T", transition)) + ggplot2::labs(x = NULL) + theme_whippr(base_size = 9),
      residuals, ncol = 1, heights = c(3, 1)
    )
  })

  wrap_on_paper(plots, nrow = if (length(plots) <= 2) 1 else 2)
}
