#' Interpolate data from breath-by-breath into second-by-second
#'
#' This function interpolates the data based on the time column. It takes the breath-by-breath data
#' and transforms it into second-by-second.
#'
#' @param .data Data retrieved from `read_data()`, or from `detect_outliers()`.
#'
#' @details
#' The values at every whole second, from the first to the last breath, are
#' taken on the straight line between the breaths before and after. Only the
#' numeric columns are kept, and a column with fewer than two values is left
#' out. The breaths flagged as outliers are left out, and so is the band that
#' `detect_outliers()` adds.
#'
#' @return a [tibble][tibble::tibble-package]
#' @export
#'
#' @examples
#' ## get file path from example data
#' path_example <- system.file("example_cosmed.xlsx", package = "whippr")
#'
#' ## read data
#' df <- read_data(path = path_example)
#'
#' interpolate(df)
interpolate <- function(.data) {
  numeric <- numeric_columns(.data)
  time <- numeric[[1]]
  if (sum(!is.na(time)) < 2) {
    stop("There must be at least two breaths to interpolate.", call. = FALSE)
  }
  if (ceiling(min(time, na.rm = TRUE)) > floor(max(time, na.rm = TRUE))) {
    stop("The breaths must span a whole second to be interpolated.", call. = FALSE)
  }
  seconds <- seq(ceiling(min(time, na.rm = TRUE)), floor(max(time, na.rm = TRUE)), by = 1)

  enough_values <- vapply(numeric, function(values) sum(!is.na(values) & !is.na(time)) >= 2, logical(1))
  out <- lapply(numeric[enough_values], function(values) {
    ## breaths recorded at the same time are averaged
    stats::approx(x = time, y = values, xout = seconds, ties = mean)$y
  })

  ## the time itself is not interpolated: whole seconds are exact, so that
  ## transitions can be averaged second by second
  out[[1]] <- seconds

  metadata <- attributes(.data)
  metadata$data_status <- "interpolated data"

  new_whippr_tibble(tibble::as_tibble(out, .name_repair = "minimal"), metadata)
}

#' The numeric columns of the kept breaths, with the time column first
#'
#' The breaths flagged as outliers are left out, and so are the band and the
#' flag that `detect_outliers()` adds.
#'
#' @param .data A data frame, usually retrieved from `read_data()`.
#'
#' @return a data frame
#' @keywords internal
numeric_columns <- function(.data) {
  band <- c("x", "y", "fitted", "residual", "pred_low", "pred_high", "outlier")
  data <- as.data.frame(.data)[kept_rows(.data), setdiff(names(.data), band), drop = FALSE]
  numeric <- names(data)[vapply(data, is.numeric, logical(1))]
  ## data that were not read with `read_data()` have their time in the first column
  time_column <- attr(.data, "time_column")
  if (is.null(time_column) || !time_column %in% numeric) time_column <- numeric[1]

  data[c(time_column, setdiff(numeric, time_column))]
}
