#' Normalize incremental test data
#'
#' Detect protocol phases (baseline, ramp, steps), normalize work rate, and
#' time-align baseline phase (baseline time becomes negative).
#'
#' @param .data Data retrieved from \code{read_data()}.
#' @param incremental_type The type of the incremental test performed. Either "ramp" or "step".
#' @param has_baseline A boolean to indicate whether the data contains a baseline phase. This is used for an
#' incremental test only. Default to `TRUE`.
#' @param baseline_length The baseline length (in seconds) performed.
#' @param test_end The time in the file, in seconds, at which the test ended. Breaths after it are the recovery:
#' they are kept, and left out of the analysis. Default to `NULL`: the test ends with the file.
#' @param work_rate_magic A boolean indicating whether to perform the work rate calculations. When set to `TRUE`,
#' it will calculate the work rate throughout a ramp or step test. In the case of a step test, it will also
#' perform a linear transformation of the work rate.
#' If set to `TRUE`, the arguments below should be given. Default to `FALSE`.
#' @param baseline_intensity A numeric atomic vector indicating the work rate of the baseline. If the baseline was
#' performed at rest, indicate `0`.
#' @param ramp_increase A numeric atomic vector indicating the ramp increase in watts per minute (W/min). For example,
#' if the ramp
#' was `30 W/min`, then pass the number `30` to this argument.
#' @param step_start The work rate of the first step. If `NULL` (default), the first step is one `step_increase`
#' above `baseline_intensity`.
#' @param step_increase A numeric atomic vector indicating the step increase, in watts. For example, if the step
#' increase was
#' `25 W` at each step, then pass the number `25` to this argument.
#' @param step_length A numeric atomic vector indicating the length (in seconds) of each step in the step incremental
#' test.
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
    stop(
      "It looks like you did not read your data with the `read_data()` function. Make sure you use it before ",
      "continuing.", call. = FALSE
    )
  }
  incremental_type <- match.arg(incremental_type)
  if (incremental_type == "step" && (is.null(step_increase) || is.null(step_length))) {
    stop("You need to specify the `step_increase` and `step_length` arguments for the step test.", call. = FALSE)
  }
  if (has_baseline && is.null(baseline_length)) {
    stop(
      "You indicated that your data contains a baseline phase, but you forgot to specify the length of the baseline. ",
      "Please, indicate it in the 'baseline_length' argument.", call. = FALSE
    )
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
    out$work_rate <- ifelse(
      baseline, baseline_intensity, first_step - step_increase + step_increase / step_length * time
    )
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
    stop(
      "It looks like you did not normalized your incremental data yet with the `incremental_normalize()` function. ",
      "Make sure you use it before continuing.", call. = FALSE
    )
  }
  if (!"work_rate" %in% names(.data)) {
    stop("There is no work rate to plot: use `work_rate_magic = TRUE` in `incremental_normalize()`.", call. = FALSE)
  }
  colours <- whippr_colours()
  data <- data.frame(
    time = .data[[attr(.data, "time_column")]], work_rate = .data$work_rate, phase = .data$protocol_phase
  )
  data <- data[!is.na(data$work_rate), ]
  width <- diff(range(data$time))
  height <- diff(range(data$work_rate))
  name <- function(x, y, label, colour = colours[["ink"]], hjust = 0) {
    ggplot2::annotate("text", x = x, y = y, label = label, hjust = hjust, size = 3.2, colour = colour)
  }

  if (attr(.data, "incremental_type") == "ramp") {
    baseline <- attr(.data, "baseline_intensity")
    baseline_name <- if (isTRUE(attr(.data, "has_baseline"))) {
      name(min(data$time), baseline + 0.05 * height, sprintf("baseline at %g W", baseline))
    }
    return(
      ggplot2::ggplot(data, ggplot2::aes(time, work_rate)) +
        ggplot2::geom_line(colour = colours[["curve"]], linewidth = 0.9) +
        baseline_name +
        name(
          max(data$time), max(data$work_rate) - 0.05 * height, sprintf(
            "ramp of %g W/min", attr(.data, "ramp_increase")
          ),
          hjust = 1.1
        ) +
        ggplot2::labs(
          title = "Ramp test", subtitle = "The work rate from the protocol",
          x = axis_label("Time", "s"), y = axis_label("Work rate", "W")
        ) +
        theme_whippr()
    )
  }

  data$step_work_rate <- .data$step_work_rate[!is.na(.data$work_rate)]
  ## the middle of the step about two thirds into the test
  step_at <- data$step_work_rate[which.min(abs(data$time - 0.6 * max(data$time)))]
  at_x <- mean(range(data$time[data$step_work_rate == step_at]))
  ## left of the riser that ends that step, at the height of the next step: the staircase leaves that corner empty
  riser <- max(data$time[data$step_work_rate == step_at])
  next_step <- min(data$step_work_rate[data$step_work_rate > step_at], max(data$step_work_rate))
  line_at <- data$work_rate[which.min(abs(data$time - (at_x + 0.03 * width)))]
  ggplot2::ggplot(data, ggplot2::aes(time)) +
    ggplot2::geom_step(ggplot2::aes(y = step_work_rate), colour = colours[["curve"]], linewidth = 0.9) +
    ggplot2::geom_line(ggplot2::aes(y = work_rate), colour = colours[["second"]], linewidth = 0.6, linetype = "22") +
    ## each name beside its line, about two thirds into the test: above a step, and under the straight line
    name(riser - 0.01 * width, next_step, "steps performed", hjust = 1) +
    name(at_x + 0.03 * width, line_at - 0.07 * height, "linearised work rate", hjust = 0) +
    ggplot2::labs(
      title = "Step test",
      subtitle = "The work rate of each step, and the straight line through the ends of the steps",
      x = axis_label("Time", "s"), y = axis_label("Work rate", "W")
    ) +
    theme_whippr()
}
