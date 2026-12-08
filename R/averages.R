#' Perform average on second-by-second data
#'
#' This function performs either a bin- or a rolling-average on the interpolated data.
#' You must specify the \code{type} of the average before continuing.
#'
#' @param .data The second-by-second data retrieved from \code{interpolate()}. The breaths flagged as outliers are
#'   left out, and so is the band that `detect_outliers()` adds.
#' @param type The type of the average to perform. Either \code{bin}, \code{rolling}, or \code{ensemble}.
#' @param bins If bin-average is chosen, here you can specify the size of the bin-average, in seconds. Default to 30-s
#' bin-average.
#' @param bin_method How the seconds are grouped into bins when `type = "bin"`: `"ceiling"` (the default), `"round"`
#'   or `"floor"`. With 5-s bins, `"ceiling"` puts seconds 1 to 5 in one bin, 6 to 10 in the next, and so on, so
#'   that the bins start at the onset of exercise (0 s) and none holds both baseline and exercise. `"round"` centres
#'   the bins on 0, 5, 10 s: the bin at 0 s holds seconds -2 to 2, before and after the onset. `"floor"` puts
#'   seconds 0 to 4 in one bin. All three keep every data point. See `Details` for where a bin is drawn.
#' @param rolling_window If rolling-average is chosen, here you can specify the rolling-average window, in seconds.
#' Default to 30-s rolling-average.
#'   The window counts rows, so it is in seconds only for second-by-second data.
#'
#' @return a [tibble][tibble::tibble-package]
#' @export
#'
#' @details
#' Ensemble average is used in VO2 kinetics analysis, where a series of transitions from baseline to
#' the moderate/heavy/severe intensity-domain is ensembled averaged into a single 'bout' for further data processing.
#'
#' **Where a bin is drawn.** Every column is averaged within its bin, time included, so a bin is drawn at the mean
#' time of its data. In second-by-second data, the bin of seconds 1 to 5 is drawn at 3 s and the next at 8 s,
#' because their averages are the VO2 around those seconds.
#'
#' @examples
#' \dontrun{
#' ## get file path from example data
#' path_example <- system.file("example_cosmed.xlsx", package = "whippr")
#'
#' ## read data
#' df <- read_data(path = path_example)
#'
#' ## interpolate and perform 30-s bin-average
#' df |>
#'  interpolate() |>
#'  perform_average(type = "bin", bins = 30)
#'
#' ## interpolate and perform 30-s rolling-average
#' df |>
#'  interpolate() |>
#'  perform_average(type = "rolling", rolling_window = 30)
#' }
perform_average <- function(
  .data, type = c("bin", "rolling", "ensemble"), bins = 30, bin_method = c("ceiling", "round", "floor"),
  rolling_window = 30
) {
  if (missing(type)) {
    stop("You must specify the type of average you would like to perform.", call. = FALSE)
  }
  type <- match.arg(type)
  bin_method <- match.arg(bin_method)

  numeric <- numeric_columns(.data)
  time <- numeric[[1]]

  if (type == "bin" && !(is.numeric(bins) && length(bins) == 1 && isTRUE(bins > 0))) {
    stop("`bins` must be one positive number of seconds.", call. = FALSE)
  }
  window_fits <- is.numeric(rolling_window) && length(rolling_window) == 1 &&
    isTRUE(rolling_window >= 1 && rolling_window %% 1 == 0 && rolling_window <= nrow(numeric))
  if (type == "rolling" && !window_fits) {
    stop(
      "`rolling_window` must be a whole number of rows, from 1 to the ", nrow(numeric), " rows of the data.",
      call. = FALSE
    )
  }

  if (type == "rolling") {
    if (any(abs(diff(time) - 1) > 1e-6, na.rm = TRUE)) {
      warning(
        "`rolling_window` counts rows. Your data are not second-by-second, so the window is not in seconds. Use ",
        "`interpolate()` first.", call. = FALSE
      )
    }
    out <- rolling_rows(numeric, rolling_window)
    status <- paste0("averaged data - ", rolling_window, "-s rolling average")
  } else {
    ## every column is averaged within its group, time included:
    ## a bin is placed at the mean time of its data
    group <- if (type == "ensemble") {
      time
    } else {
      switch(
        bin_method,
        ceiling = ceiling(time / bins),
        ## round() rounds half to even, which gives uneven bins
        round = floor(time / bins + 0.5),
        floor = floor(time / bins)
      )
    }
    ## the mean of each group, leaving missing values out: sums and counts of all columns at once
    values <- as.matrix(numeric)
    is_value <- !is.na(values)
    values[!is_value] <- 0
    means <- rowsum(values, group) / rowsum(is_value * 1, group)
    ## a group without values is missing
    means[is.nan(means)] <- NA
    out <- as.data.frame(means, check.names = FALSE)
    status <- if (type == "ensemble") "ensemble-averaged data" else paste0("averaged data - ", bins, "-s bins")
  }

  metadata <- attributes(.data)
  metadata$data_status <- status

  new_whippr_tibble(tibble::as_tibble(out, .name_repair = "minimal"), metadata)
}

## The mean of every run of `window` rows, for each column. A run with a missing value is missing.
rolling_rows <- function(numeric, window) {
  lapply(numeric, function(values) {
    as.vector(stats::filter(values, rep(1 / window, window), sides = 1))[window:length(values)]
  })
}
