#' Split the data of a kinetics test into its transitions
#'
#' Each transition takes the breaths from `baseline_length` seconds before its
#' onset to `transition_length` seconds after it. Time is then counted from
#' the onset: the baseline has negative times.
#'
#' With several files, each file is split by its own onsets, in its own time,
#' and the transitions are numbered across the files, in the order of the
#' files. Only the columns that every file has are kept.
#'
#' @param .data The data retrieved from `read_data()`, or a list of them, one
#'   per file.
#' @param onsets The time (in seconds) at which each transition started. With
#'   several files, a list with the onsets of each file, or one onset per file.
#' @param baseline_length How many seconds before each onset are used.
#' @param transition_length How many seconds after each onset are used.
#'
#' @return `.data`, without the breaths outside the transitions, with the time
#'   column counted from each onset and the columns `transition` and `phase`
#' @keywords internal
split_transitions <- function(.data, onsets, baseline_length, transition_length) {
  files <- if (is.data.frame(.data)) list(.data) else .data
  onsets <- onsets_by_file(onsets, .data)
  time_columns <- unique(lapply(files, attr, "time_column"))
  if (length(time_columns) != 1 || is.null(time_columns[[1]])) {
    stop("The files must have the same time column, as read by `read_data()`.", call. = FALSE)
  }

  parts <- lapply(seq_along(files), function(i) {
    split_file(
      files[[i]], onsets[[i]], baseline_length, transition_length,
      transitions_before = sum(lengths(onsets)[seq_len(i - 1)]),
      where = if (length(files) > 1) paste0(" of file ", i) else ""
    )
  })
  if (length(parts) == 1) return(parts[[1]])

  in_all <- Reduce(intersect, lapply(parts, names))
  stacked <- do.call(rbind, lapply(parts, function(part) as.data.frame(part)[in_all]))
  ## shortcut: what the first file says about the participant and the test is kept for all the files
  new_whippr_tibble(stacked, attributes(files[[1]]))
}

split_file <- function(.data, onsets, baseline_length, transition_length, transitions_before = 0, where = "") {
  time_column <- attr(.data, "time_column")
  time <- .data[[time_column]]

  rows <- integer()
  transition <- integer()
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
        " the onset at ", onsets[i], " s", where, ". The data go from ", round(min(time)), " to ", round(max(time)),
        " s.", call. = FALSE
      )
    }
    rows <- c(rows, in_window)
    transition <- c(transition, rep(i, length(in_window)))
  }

  out <- .data[rows, ]
  out[[time_column]] <- time[rows] - onsets[transition]
  out$transition <- paste("transition", transitions_before + transition)
  out$phase <- ifelse(out[[time_column]] <= 0, "baseline", "transition")

  out
}

#' The onsets of each file
#'
#' @param onsets The onsets as they were given: a vector for one file; for
#'   several files, a list with the onsets of each file, or one onset per file.
#' @param .data The data of one file, or a list with the data of each file.
#' @param sorted Whether the onsets of each file are put in the order of time.
#'
#' @return a list with the onsets of each file
#' @keywords internal
onsets_by_file <- function(onsets, .data, sorted = TRUE) {
  n_files <- if (is.data.frame(.data)) 1L else length(.data)
  if (!is.list(onsets)) onsets <- if (n_files == 1) list(onsets) else as.list(onsets)

  are_times <- vapply(onsets, function(onset) is.numeric(onset) && length(onset) > 0 && !anyNA(onset), logical(1))
  if (length(onsets) != n_files || !all(are_times)) {
    stop(
      "`protocol_onsets` must hold the time, in seconds, at which each transition started",
      if (n_files > 1) paste0(": a list with the onsets of each of the ", n_files, " files, or one onset per file"),
      ".", call. = FALSE
    )
  }
  if (sorted) lapply(onsets, sort) else onsets
}
