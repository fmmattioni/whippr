#' Work rate for a ramp-incremental test
#'
#' This function produces the work rate throughout a ramp-incremental test given the procotol
#'
#' @param .data The data with recognized protocol phases
#' @param baseline_intensity The baseline intensity
#' @param ramp_increase The ramp increase, in watts per minute
#'
#' @return a [tibble][tibble::tibble-package]
#' @keywords internal
work_rate_ramp <- function(
  .data,
  baseline_intensity,
  ramp_increase
) {
  model <- lm(work_rate ~ time, data = data.frame(work_rate = c(baseline_intensity, baseline_intensity + ramp_increase), time = c(0, 60)))

  slope <- model$coefficients[2]

  ## get time column name
  time_column <- colnames(.data)[1]

  out <- .data %>%
    dplyr::mutate(work_rate = dplyr::case_when(
      protocol_phase == "baseline" ~ baseline_intensity,
      protocol_phase == "ramp" ~ baseline_intensity + slope * !!rlang::sym(time_column)
    ))

  out
}

#' Work rate for a step-incremental test
#'
#' This function produces the work rate throughout a step-incremental test given the protocol
#' This will retrieve both the 'original' work rates, and also will perform a 'linearization' of the steps.
#'
#' @param .data The data with recognized protocol phases
#' @param baseline_intensity The baseline intensity
#' @param step_start The work rate of the first step. If `NULL`, the first step is one `step_increase` above baseline
#' @param step_increase The step in increase, in watts per step
#' @param step_length The length, in seconds, of each step
#'
#' @return a [tibble][tibble::tibble-package]
#' @keywords internal
work_rate_step <- function(
  .data,
  baseline_intensity,
  step_start,
  step_increase,
  step_length
) {
  ## the first step is `step_start`, or one increase above baseline
  first_step <- if(is.null(step_start)) baseline_intensity + step_increase else step_start

  time <- .data[[1]]
  ## step k covers (k - 1, k] step lengths, as baseline covers time <= 0
  step_index <- ceiling(time / step_length)
  ## without baseline, a breath at time zero belongs to the first step
  step_index[.data$protocol_phase == "step" & step_index < 1] <- 1
  step_label <- paste0("step_", step_index)

  .data %>%
    dplyr::mutate(
      ## linearization: the work rate at the end of each step is the step work rate
      work_rate = ifelse(
        protocol_phase == "baseline",
        baseline_intensity,
        first_step - step_increase + step_increase / step_length * time
      ),
      step_work_rate = ifelse(
        protocol_phase == "baseline",
        baseline_intensity,
        first_step + (step_index - 1) * step_increase
      ),
      step = factor(step_label, levels = unique(step_label))
    )
}
