#' Split the data of a kinetics test into its transitions
#'
#' Each transition takes the breaths from `baseline_length` seconds before its
#' onset to `transition_length` seconds after it. Time is then counted from
#' the onset: the baseline has negative times.
#'
#' @param .data The data retrieved from `read_data()`.
#' @param onsets The time (in seconds) at which each transition started.
#' @param baseline_length How many seconds before each onset are used.
#' @param transition_length How many seconds after each onset are used.
#'
#' @return `.data`, without the breaths outside the transitions, with the time
#'   column counted from each onset and the columns `transition` and `phase`
#' @keywords internal
split_transitions <- function(.data, onsets, baseline_length, transition_length) {
  time_column <- attr(.data, "time_column")
  time <- .data[[time_column]]

  if (!is.numeric(onsets) || length(onsets) == 0 || anyNA(onsets)) {
    stop("`protocol_onsets` must hold the time, in seconds, at which each transition started.", call. = FALSE)
  }
  onsets <- sort(onsets)

  rows <- integer()
  transition <- character()
  for (i in seq_along(onsets)) {
    from <- onsets[i] - baseline_length
    to <- onsets[i] + transition_length
    ## a breath exactly between two transitions goes to the first one
    in_window <- which(time >= from & time <= to)
    in_window <- setdiff(in_window, rows)

    has_before <- any(time[in_window] <= onsets[i])
    has_after <- any(time[in_window] > onsets[i])
    if (!has_before || !has_after) {
      stop(
        "There are no breaths ", if (has_after) "before" else if (has_before) "after" else "around",
        " the onset at ", onsets[i], " s. The data go from ", round(min(time)), " to ", round(max(time)), " s.",
        call. = FALSE
      )
    }
    rows <- c(rows, in_window)
    transition <- c(transition, rep(paste("transition", i), length(in_window)))
  }

  out <- .data[rows, ]
  onset_of_row <- onsets[as.integer(sub("transition ", "", transition))]
  out[[time_column]] <- time[rows] - onset_of_row
  out$transition <- transition
  out$phase <- ifelse(out[[time_column]] <= 0, "baseline", "transition")

  out
}
