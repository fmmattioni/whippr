#' Normalize incremental test data
#'
#' Detect protocol phases (baseline, ramp, steps), normalize work rate, and
#' time-align baseline phase (baseline time becomes negative).
#'
#' @param .data Data retrieved from \code{read_data()}.
#' @param incremental_type The type of the incremental test performed. Either "ramp" or "step".
#' @param has_baseline A boolean to indicate whether the data contains a baseline phase. This is used for an incremental test only. Default to `TRUE`.
#' @param baseline_length The baseline length (in seconds) performed.
#' @param test_end The time in the file, in seconds, at which the test ended. Breaths after it are the recovery:
#' they are kept, and left out of the analysis. Default to `NULL`: the test ends with the file.
#' @param work_rate_magic A boolean indicating whether to perform the work rate calculations. When set to `TRUE`,
#' it will calculate the work rate throughout a ramp or step test. In the case of a step test, it will also
#' perform a linear transformation of the work rate.
#' If set to `TRUE`, the arguments below should be given. Default to `FALSE`.
#' @param baseline_intensity A numeric atomic vector indicating the work rate of the baseline. If the baseline was performed at rest, indicate `0`.
#' @param ramp_increase A numeric atomic vector indicating the ramp increase in watts per minute (W/min). For example, if the ramp
#' was `30 W/min`, then pass the number `30` to this argument.
#' @param step_start The work rate of the first step. If `NULL` (default), the first step is one `step_increase`
#' above `baseline_intensity`.
#' @param step_increase A numeric atomic vector indicating the step increase, in watts. For example, if the step increase was
#' `25 W` at each step, then pass the number `25` to this argument.
#' @param step_length A numeric atomic vector indicating the length (in seconds) of each step in the step incremental test.
#'
#' @return a [tibble][tibble::tibble-package]
#' @export
#'
#' @examples
#' \dontrun{
#' ## get file path from example data
#' path_example <- system.file("ramp_cosmed.xlsx", package = "whippr")
#'
#' ## read data from ramp test
#' df <- read_data(path = path_example)
#'
#' ## normalize incremental test data
#' ramp_normalized <- incremental_normalize(
#'    df,
#'    incremental_type = "ramp",
#'    has_baseline = TRUE,
#'    baseline_length = 240,
#'    work_rate_magic = TRUE,
#'    baseline_intensity = 20,
#'    ramp_increase = 25
#'  )
#'
#' ## get file path from example data
#' path_example_step <- system.file("step_cortex.xlsx", package = "whippr")
#'
#' ## read data from step test
#' df_step <- read_data(path = path_example_step)
#'
#' ## normalize incremental test data
#' step_normalized <- incremental_normalize(
#'    df_step,
#'    incremental_type = "step",
#'    has_baseline = TRUE,
#'    baseline_length = 120,
#'    work_rate_magic = TRUE,
#'    baseline_intensity = 0,
#'    step_start = 50,
#'    step_increase = 25,
#'    step_length = 180
#'  )
#' }
incremental_normalize <- function(
  .data,
  incremental_type = c("ramp", "step"),
  has_baseline = TRUE,
  baseline_length = NULL,
  test_end = NULL,
  work_rate_magic = FALSE,
  baseline_intensity = NULL,
  ramp_increase = NULL,
  step_start = NULL,
  step_increase = NULL,
  step_length = NULL
) {
  if (missing(.data)) {
    stop("No data, no fun. Please, pass the data retrieved from 'read_data()' to the function.", call. = FALSE)
  }
  if (is.null(attr(.data, "read_data"))) {
    stop("It looks like you did not read your data with the `read_data()` function. Make sure you use it before continuing.", call. = FALSE)
  }
  incremental_type <- match.arg(incremental_type)
  if (incremental_type == "step" && (is.null(step_increase) || is.null(step_length))) {
    stop("You need to specify the `step_increase` and `step_length` arguments for the step test.", call. = FALSE)
  }
  if (has_baseline && is.null(baseline_length)) {
    stop("You indicated that your data contains a baseline phase, but you forgot to specify the length of the baseline. Please, indicate it in the 'baseline_length' argument.", call. = FALSE)
  }
  if (work_rate_magic && (is.null(baseline_intensity) || (incremental_type == "ramp" && is.null(ramp_increase)))) {
    stop(
      "For the work rate magic to work you need to specify the 'baseline_intensity' and ",
      if (incremental_type == "ramp") "'ramp_increase'" else "'step_increase' and 'step_length'", " arguments.",
      call. = FALSE
    )
  }

  time_column <- attr(.data, "time_column")
  metadata <- attributes(.data)
  out <- as.data.frame(.data, check.names = FALSE)

  ## time zero is the start of the ramp or of the first step: the baseline has negative times
  if (is.null(test_end)) test_end <- max(out[[time_column]], na.rm = TRUE)
  if (has_baseline) {
    out[[time_column]] <- out[[time_column]] - baseline_length
    test_end <- test_end - baseline_length
  }
  time <- out[[time_column]]
  if (!is.numeric(test_end) || length(test_end) != 1 || test_end <= max(0, min(time, na.rm = TRUE))) {
    stop("`test_end` must be a time in the file, in seconds, after the start of the test.", call. = FALSE)
  }
  baseline <- has_baseline & time <= 0
  recovery <- time > test_end
  out$protocol_phase <- ifelse(baseline, "baseline", ifelse(recovery, "recovery", incremental_type))

  if (work_rate_magic && incremental_type == "ramp") {
    out$work_rate <- ifelse(baseline, baseline_intensity, baseline_intensity + ramp_increase / 60 * time)
    out$work_rate[recovery] <- NA
  }
  if (work_rate_magic && incremental_type == "step") {
    ## the first step is `step_start`, or one increase above baseline
    first_step <- if (is.null(step_start)) baseline_intensity + step_increase else step_start
    ## step k covers (k - 1, k] step lengths, as baseline covers time <= 0;
    ## without baseline, a breath at time zero belongs to the first step
    step_index <- pmax(ceiling(time / step_length), ifelse(baseline, -Inf, 1))
    step_label <- paste0("step_", step_index)

    ## linearisation: the work rate at the end of each step is the step work rate
    out$work_rate <- ifelse(baseline, baseline_intensity, first_step - step_increase + step_increase / step_length * time)
    out$step_work_rate <- ifelse(baseline, baseline_intensity, first_step + (step_index - 1) * step_increase)
    out$step <- factor(step_label, levels = unique(step_label))
    out$work_rate[recovery] <- out$step_work_rate[recovery] <- out$step[recovery] <- NA
  }

  metadata$data_status <- paste0("raw data - ", incremental_type, " normalized")
  metadata$test_type <- "incremental"
  metadata$incremental <- TRUE
  metadata$normalized <- TRUE
  metadata$incremental_type <- incremental_type
  metadata$has_baseline <- has_baseline
  metadata$baseline_length <- baseline_length
  metadata$test_end <- test_end
  metadata$baseline_intensity <- baseline_intensity
  if (incremental_type == "ramp") {
    metadata$ramp_increase <- ramp_increase
  } else {
    metadata$step_start <- step_start
    metadata$step_increase <- step_increase
    metadata$step_length <- step_length
  }

  new_whippr_tibble(tibble::as_tibble(out, .name_repair = "minimal"), metadata)
}

#' Plot incremental test work rate
#'
#' Visualize what was done during the process of deriving the work rate from the incremental test protocol
#'
#' @param .data data retrieved from `incremental_normalize()`.
#'
#' @return a ggplot object
#' @export
plot_incremental <- function(.data) {
  if (is.null(attr(.data, "normalized"))) {
    stop("It looks like you did not normalized your incremental data yet with the `incremental_normalize()` function. Make sure you use it before continuing.", call. = FALSE)
  }
  if (!"work_rate" %in% names(.data)) {
    stop("There is no work rate to plot: use `work_rate_magic = TRUE` in `incremental_normalize()`.", call. = FALSE)
  }
  rlang::check_installed("ggforce")

  data <- data.frame(time = .data[[attr(.data, "time_column")]], work_rate = .data$work_rate, phase = .data$protocol_phase)
  mark <- function(labels, ...) {
    ggforce::geom_mark_circle(
      data = labels, ggplot2::aes(x, y, label = label, description = desc), expand = ggplot2::unit(2, "mm"), ...
    )
  }

  if (attr(.data, "incremental_type") == "ramp") {
    phases <- unique(data$phase)
    labels <- data.frame(
      x = as.vector(tapply(data$time, data$phase, mean)[phases]),
      y = as.vector(tapply(data$work_rate, data$phase, mean)[phases]),
      label = phases,
      desc = paste(phases, "period work rate")
    )
    return(
      ggplot2::ggplot(data, ggplot2::aes(time, work_rate)) +
        ggplot2::geom_line() +
        mark(labels) +
        theme_whippr()
    )
  }

  data$step_work_rate <- .data$step_work_rate
  data$step <- .data$step
  steps <- data.frame(
    x = as.vector(tapply(data$time, data$step, mean)),
    y = as.vector(tapply(data$step_work_rate, data$step, mean)),
    label = paste("Step", sub("step_", "", levels(data$step)))
  )
  in_steps <- data[data$phase == "step", ]
  continuous <- data.frame(
    x = mean(in_steps$time), y = mean(in_steps$work_rate),
    label = "Continuous WR", desc = "Linearization of the steps"
  )
  ## the start of the step in the middle of the test
  middle <- in_steps[in_steps$step == unique(in_steps$step)[length(unique(in_steps$step)) %/% 2], ]
  performed <- data.frame(
    x = min(middle$time), y = min(middle$step_work_rate),
    label = "Steps performed", desc = "Work rate of the given step"
  )

  ggplot2::ggplot(data, ggplot2::aes(time, step_work_rate)) +
    ggplot2::geom_path(color = "black") +
    ggplot2::geom_path(ggplot2::aes(y = work_rate), color = "darkred", lty = "dashed") +
    ggplot2::geom_text(data = steps, ggplot2::aes(x, y + 10, label = label), fontface = "bold") +
    mark(continuous, label.colour = "darkred", label.buffer = ggplot2::unit(70, "mm")) +
    mark(performed, label.buffer = ggplot2::unit(30, "mm")) +
    ggplot2::labs(
      title = "Step incremental test",
      subtitle = "Description of the linearization performed on the work rate",
      x = "time (s)",
      y = "Step work rate (W)"
    ) +
    theme_whippr()
}
