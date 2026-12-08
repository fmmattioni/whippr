#' Threshold plot
#'
#' Draws the gas exchange and ventilatory responses of an incremental test against VO2, one panel per variable,
#' aligned and on the same VO2 axis, as Keir et al. (2022) recommend for finding the gas exchange threshold (GET) and
#' the respiratory compensation point (RCP). whippr does not find the thresholds for you: give the VO2 at which you
#' see them, and they are drawn across all panels so that you can check them against each other.
#'
#' @param .data The data of an incremental test, retrieved either from `incremental_normalize()` or
#' `detect_outliers()`.
#' @param vo2_column,vco2_column,ve_column,peto2_column,petco2_column The names (quoted) of the columns of the oxygen
#' uptake, carbon dioxide output, ventilation and end-tidal pressures of O2 and CO2. The defaults are the names of
#' COSMED files. Without the end-tidal pressures, their panels are left out.
#' @param lactate_column The name (quoted) of a blood lactate column, drawn in a last panel. Default to `NULL`.
#' @param vo2_get,vo2_rcp The VO2 at the gas exchange threshold and at the respiratory compensation point, in the
#' unit of `vo2_column`, when you have identified them. Default to `NULL`.
#' @param exclude_start How many seconds at the start of the test are left out. Default to `60`.
#'
#' @details
#' The panels are in the order of the [Exercise Thresholds App](https://exercisethresholds.com/) (Keir et al., 2022),
#' with what to look for in each:
#'
#' 1. VE: it rises faster at the GET (the first ventilatory threshold), and faster again at the RCP (the second).
#' 2. VCO2: at the GET, it starts to rise faster than VO2 (the V-slope; Beaver et al., 1986).
#' 3. PETCO2: flat from the GET to the RCP (isocapnic buffering), falling after the RCP.
#' 4. PETO2: falling, then rising from the GET.
#' 5. VE/VCO2: flat, then rising from the RCP.
#' 6. VE/VO2: flat, then rising from the GET.
#' 7. The respiratory exchange ratio (RER): it should not fall and turn up early in the test. Such a turn point
#'    comes from breathing harder than needed before the test, and gives a false threshold.
#' 8. VE against VCO2: it rises faster than VCO2 from the RCP. This panel has VCO2 on the x-axis, drawn in red as in
#'    the App, so the thresholds are drawn at the VCO2 that goes with their VO2, read from a local regression of VCO2
#'    on VO2 (span 0.3), as in the App.
#'
#' The baseline is left out, and so is the first minute of exercise: early in the test the responses depend on how
#' fast each variable adjusts, not on lactate (Keir et al., 2022). Each threshold should be confirmed in several
#' panels. Keir et al. (2022) also advise to look for the GET in the first two thirds of the test, to confirm that
#' VE/VCO2 rises from a flat period, not from a rise, and that PETCO2 falls from a flat period, so that the RCP is not
#' placed too high. Without a clear threshold the test is inconclusive.
#'
#' Breaths are drawn as they are, without the outliers when the data have them. Thresholds found within about 100
#' mL/min of each other are usually taken as the same (Keir et al., 2022).
#'
#' When the breaths are too noisy to see the bends, average them first. Keep the breaths of the test without the
#' outliers, then average them with [perform_average()]: averaged data have no `protocol_phase` column, so all their
#' rows are taken as the test.
#'
#' ```r
#' binned <- ramp |>
#'   dplyr::filter(protocol_phase == "ramp", !outlier) |>
#'   perform_average(type = "bin", bins = 30)
#' plot_thresholds(binned, vo2_get = 2000, vo2_rcp = 2900)
#' ```
#'
#' To use a threshold for training, the VO2 must be turned into a constant work rate: see [incremental_mrt()] and
#' [incremental_work_rate()].
#'
#' @return a `patchwork` object.
#'
#' @references
#' Beaver, W. L., Wasserman, K., & Whipp, B. J. (1986). A new method for detecting anaerobic threshold by gas
#' exchange. Journal of Applied Physiology, 60(6), 2020-2027. \doi{10.1152/jappl.1986.60.6.2020}
#'
#' Keir, D. A., Iannetta, D., Mattioni Maturana, F., Kowalchuk, J. M., & Murias, J. M. (2022). Identification of
#' non-invasive exercise thresholds: methods, strategies, and an online app. Sports Medicine, 52(2), 237-255.
#' \doi{10.1007/s40279-021-01581-z}
#'
#' @export
#'
#' @examples
#' df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
#' ramp <- incremental_normalize(
#'   df,
#'   incremental_type = "ramp",
#'   baseline_length = 240,
#'   work_rate_magic = TRUE,
#'   baseline_intensity = 20,
#'   ramp_increase = 25
#' )
#' ## with thresholds at 2000 and 2900 mL/min, identified by eye
#' plot_thresholds(ramp, vo2_get = 2000, vo2_rcp = 2900)
plot_thresholds <- function(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  ve_column = "VE",
  peto2_column = "PetO2",
  petco2_column = "PetCO2",
  lactate_column = NULL,
  vo2_get = NULL,
  vo2_rcp = NULL,
  exclude_start = 60
) {
  if (is.null(attr(.data, "normalized"))) {
    stop(
      "It looks like you did not normalize your incremental data. Did you forget to use `incremental_normalize()`?",
      call. = FALSE
    )
  }
  needed <- c(vo2_column, vco2_column, ve_column)
  if (!all(needed %in% names(.data))) {
    stop(
      "The threshold plot needs VO2, VCO2 and VE: see `vo2_column`, `vco2_column` and `ve_column`.",
      call. = FALSE
    )
  }

  time <- .data[[attr(.data, "time_column")]]
  ## averaged data have no protocol phase: all their rows are the test
  in_test <- if ("protocol_phase" %in% names(.data)) .data$protocol_phase %in% c("ramp", "step") else TRUE
  kept <- in_test & time >= exclude_start
  if ("outlier" %in% names(.data)) kept <- kept & !.data$outlier
  ## a breath with no VO2 or VCO2 (0) has no ratio
  kept <- kept & (.data[[vo2_column]] > 0 & .data[[vco2_column]] > 0) %in% TRUE
  breaths <- as.data.frame(.data)[kept, , drop = FALSE]
  per_litre <- if (in_litres(.data, vo2_column)) 1 else 1000
  data <- data.frame(
    vo2 = breaths[[vo2_column]],
    vco2 = breaths[[vco2_column]],
    ve = breaths[[ve_column]],
    rer = breaths[[vco2_column]] / breaths[[vo2_column]],
    eq_o2 = breaths[[ve_column]] / (breaths[[vo2_column]] / per_litre),
    eq_co2 = breaths[[ve_column]] / (breaths[[vco2_column]] / per_litre)
  )
  optional <- c(peto2 = peto2_column, petco2 = petco2_column, lactate = lactate_column)
  optional <- optional[optional %in% names(breaths)]
  for (name in names(optional)) data[[name]] <- breaths[[optional[[name]]]]

  colours <- whippr_colours()
  unit <- unit_of(.data, vo2_column)
  thresholds <- c(GET = vo2_get, RCP = vo2_rcp)
  ## the colors of the thresholds in the Exercise Thresholds App
  threshold_colours <- c(GET = "#5681c4", RCP = "#ff7070")

  panel <- function(y, title, look_for, y_label, x = "vo2", x_label = axis_label("VO2", unit), at = thresholds,
                    first = FALSE) {
    out <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[x]], y = .data[[y]])) +
      theme_whippr(base_size = 9) +
      ggplot2::theme(plot.margin = ggplot2::margin_auto(6))
    ## an x-axis other than VO2 is red, as in the App, so that it is not read as VO2
    if (x != "vo2") {
      out <- out + ggplot2::theme(
        axis.line.x = ggplot2::element_line(colour = colours[["outlier"]]),
        axis.ticks.x = ggplot2::element_line(colour = colours[["outlier"]]),
        axis.text.x = ggplot2::element_text(colour = colours[["outlier"]]),
        axis.title.x = ggplot2::element_text(colour = colours[["outlier"]])
      )
    }
    if (length(at) > 0) {
      out <- out +
        ggplot2::geom_vline(xintercept = at, colour = threshold_colours[names(at)], linewidth = 0.8, linetype = "22")
      if (first) {
        out <- out + ggplot2::annotate(
          "text", x = at, y = Inf, label = names(at), vjust = 1.2, hjust = -0.15, size = 2.8,
          colour = threshold_colours[names(at)], fontface = "bold"
        )
      }
    }
    out +
      ggplot2::geom_point(
        shape = 21, size = 1.3, stroke = 0.4, colour = colours[["ink"]], fill = colours[["paper"]], na.rm = TRUE
      ) +
      ggplot2::scale_x_continuous(limits = range(data[[x]], na.rm = TRUE)) +
      ggplot2::labs(
        title = gas_label(title, bold = TRUE), subtitle = gas_label(look_for), x = gas_label(x_label),
        y = gas_label(y_label)
      )
  }

  ## the thresholds on the VCO2 axis: the VCO2 that goes with their VO2, from a local regression (span 0.3)
  at_vco2 <- thresholds
  if (length(thresholds) > 0) {
    local <- stats::loess(vco2 ~ vo2, data = data, span = 0.3)
    at_vco2[] <- stats::predict(local, data.frame(vo2 = thresholds))
    at_vco2 <- at_vco2[!is.na(at_vco2)]
  }

  has <- function(column) column %in% names(data)
  vco2_label <- axis_label("VCO2", unit_of(.data, vco2_column))
  ve_label <- axis_label("VE", unit_of(.data, ve_column))
  panels <- list(
    panel("ve", "VE", "Rises faster at GET, and again at RCP", ve_label, first = TRUE),
    panel("vco2", "VCO2", "GET: rises faster than VO2", vco2_label, first = TRUE),
    if (has("petco2")) {
      panel("petco2", "PETCO2", "Flat from GET to RCP, then falls", axis_label("PETCO2", unit_of(.data, petco2_column)))
    },
    if (has("peto2")) {
      panel("peto2", "PETO2", "Falls, then rises from GET", axis_label("PETO2", unit_of(.data, peto2_column)))
    },
    panel("eq_co2", "VE/VCO2", "Flat, then rises from RCP", "VE/VCO2"),
    panel("eq_o2", "VE/VO2", "Flat, then rises from GET", "VE/VO2"),
    panel("rer", "RER", "Check: an early dip and rise warns of a false threshold", "RER"),
    panel(
      "ve", "VE against VCO2", "RCP: rises faster than VCO2", ve_label, x = "vco2", x_label = vco2_label,
      at = at_vco2
    ),
    if (has("lactate")) {
      panel("lactate", "Blood lactate", "Rises above GET", axis_label("Lactate", unit_of(.data, lactate_column)))
    }
  )
  wrap_on_paper(Filter(Negate(is.null), panels), ncol = 2)
}
