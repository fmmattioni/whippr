#' Construct a new tibble with metadata
#'
#' @param .data A data frame
#' @param metadata Metadata to be passed along with the data
#'
#' @return a [tibble][tibble::tibble-package]
#' @keywords internal
new_whippr_tibble <- function(.data, metadata) {
  if(!is.data.frame(.data))
    stop("You can only pass a data frame to this function.", call. = FALSE)

  ## everything that is known about the data travels with it,
  ## except what a data frame already keeps by itself
  metadata <- metadata[setdiff(names(metadata), c("names", "row.names", "class"))]
  whippr_tibble <- do.call(
    tibble::new_tibble,
    c(list(x = .data, nrow = nrow(.data), class = "whippr"), metadata)
  )

  tibble::validate_tibble(whippr_tibble)
  whippr_tibble
}

#' Whippr print method
#'
#' @param x A tibble with class 'whippr'
#' @param ... Extra arguments, not used.
#'
#' @export
print.whippr <- function(x, ...) {
  ## a summary of the data (a count, a selection without the time) is printed as the plain table it is
  if (!is.null(attr(x, "time_column")) && !attr(x, "time_column") %in% names(x)) return(NextMethod())

  header <- ""

  if(!is.null(attr(x, "data_status")))
    header <- paste0(header, "# Data status: ", attr(x, "data_status"), "\n")

  if(!is.null(attr(x, "time_column")))
    header <- paste0(header, "# Time column: ", attr(x, "time_column"), "\n")

  ## what the file says about the participant, the room and the test, in one line
  metadata <- attr(x, "metadata")
  if (is.data.frame(metadata)) metadata <- metadata[!is.na(metadata$value) & metadata$value != "", ]
  if (is.data.frame(metadata) && nrow(metadata) > 0) {
    shown <- utils::head(metadata, 6)
    values <- trimws(paste(gsub("_", " ", shown$field), shown$value, ifelse(is.na(shown$unit), "", shown$unit)))
    more <- if (nrow(metadata) > 6) sprintf(" and %d more", nrow(metadata) - 6) else ""
    header <- paste0(header, "# Metadata: ", paste(values, collapse = ", "), more, "\n")
  }

  if(!is.null(attr(x, "vo2_column")))
    header <- paste0(header, "# VO2 column: ", attr(x, "vo2_column"), "\n")

  if(!is.null(attr(x, "test_type")))
    header <- paste0(header, "# Test type: ", attr(x, "test_type"), "\n")

  # INCREMENTAL -------------------------------------------------------------

  if(!is.null(attr(x, "incremental"))) {
    if(attr(x, "incremental_type") == "ramp") {
      if(isTRUE(attr(x, "has_baseline"))) {
        header <- paste0(header, "# Protocol: ",
                         attr(x, "baseline_length"),
                         "-s baseline at ",
                         attr(x, "baseline_intensity"),
                         " W and a ",
                         attr(x, "ramp_increase"),
                         "-W/min ramp",
                         "\n")
      } else {
        header <- paste0(header, "# Protocol: ",
                         "no baseline",
                         " and a ",
                         attr(x, "ramp_increase"),
                         "-W/min ramp",
                         "\n")
      }
    } else if(attr(x, "incremental_type") == "step") {
      if(isTRUE(attr(x, "has_baseline"))) {
        if(!is.null(attr(x, "step_start"))) {
          header <- paste0(header, "# Protocol: ",
                           attr(x, "baseline_length"),
                           "-s baseline at ",
                           attr(x, "baseline_intensity"),
                           " W and ",
                           attr(x, "step_length"),
                           "-s steps of ",
                           attr(x, "step_increase"),
                           " W starting at ",
                           attr(x, "step_start"),
                           " W",
                           "\n")
        } else {
          header <- paste0(header, "# Protocol: ",
                           attr(x, "baseline_length"),
                           "-s baseline at ",
                           attr(x, "baseline_intensity"),
                           " W and ",
                           attr(x, "step_length"),
                           "-s steps of ",
                           attr(x, "step_increase"),
                           " W",
                           "\n")
        }
      } else {
        if(!is.null(attr(x, "step_start"))) {
          header <- paste0(header, "# Protocol: ",
                           "no baseline",
                           " and ",
                           attr(x, "step_length"),
                           "-s steps of ",
                           attr(x, "step_increase"),
                           " W starting at ",
                           attr(x, "step_start"),
                           " W",
                           "\n")
        } else {
          header <- paste0(header, "# Protocol: ",
                           "no baseline",
                           " and ",
                           attr(x, "step_length"),
                           "-s steps of ",
                           attr(x, "step_increase"),
                           " W",
                           "\n")
        }
      }
    }
  }

  cat(pillar::style_subtle(header))

  NextMethod()
}

#' Plot the data
#'
#' Draws the data at the step of the analysis they are in:
#'
#' * after [detect_outliers()]: the band around the response, the breaths, and the outliers in red, with one panel
#'   per transition for a kinetics test;
#' * after [incremental_normalize()]: the work rate of the incremental test, as it was derived from the protocol.
#'
#' @param object Data retrieved from [detect_outliers()] or from [incremental_normalize()].
#' @param ... Not used.
#'
#' @return a `patchwork` object for the outliers of a kinetics test, otherwise a `ggplot` object.
#' @export
#'
#' @examples
#' df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
#' data_outliers <- detect_outliers(
#'   df,
#'   test_type = "kinetics",
#'   cleaning_baseline_fit = c("linear", "exponential", "exponential"),
#'   protocol_onsets = c(360, 1080, 1800),
#'   protocol_baseline_length = 360,
#'   protocol_transition_length = 360,
#'   verbose = FALSE
#' )
#' autoplot(data_outliers)
autoplot.whippr <- function(object, ...) {
  ## outliers set by hand on data without a band have nothing to draw them against
  if (all(c("outlier", "pred_low", "pred_high") %in% names(object))) return(plot_outliers(object))
  if (!is.null(attr(object, "normalized"))) return(plot_incremental(object))
  stop(
    "There is nothing to plot yet. Find the outliers with `detect_outliers()` first, or derive the work rate of an ",
    "incremental test with `incremental_normalize()`.", call. = FALSE
  )
}
