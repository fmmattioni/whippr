#' A report of a ramp test, as a web page
#'
#' Writes the default report of a ramp test in one call, as one HTML file: the header with the details of the
#' participant and the protocol, the main results with their predicted values, the VO2max plot with the plateau, the
#' thresholds with their constant work rates and the threshold panels, the training zones, the indices of the test, the
#' nine-panel plot and how each value was computed. Open it in a browser, or print it to PDF from there, or set
#' `pdf = TRUE`: four pages of ISO B4 (250 x 353 mm). The first holds the numbers: the results, the zones and the
#' indices. The others hold the figures behind them: the thresholds on the second, the indices drawn on the data on the
#' third, and the nine-panel plot with how the values were computed on the last. B4 has the shape of A4: printed on A4
#' it is scaled to 84%, and the body text stays at 8 pt. To choose the sections, their order, or to add your lab's name
#' and logo, build the report step by step with [cpet_start()]. Needs the gt and htmltools packages.
#' `options(whippr.web_font = FALSE)` leaves out the link to the web font, so that the page loads nothing from the
#' internet when it is opened.
#'
#' @param .data The data of a ramp test, retrieved either from `incremental_normalize()` or `detect_outliers()`.
#' @param file Where to write the report, an `.html` file.
#' @param ... The analysis, passed to [cpet_start()]: the thresholds (`vo2_get`, `vo2_rcp`), the mean response time
#'   (`mrt`), `age`, `sex` and `height` for the predicted values, `body_mass`, `mvv`, and the names of the columns.
#' @param participant A named list for the header, passed to [cpet_header()], e.g. `list(name = "Ana Silva", date =
#'   "3 November 2026", sport = "cycling")`.
#' @param notes Free text for the end of the report: one string per paragraph.
#' @param pdf Whether to print a PDF next to the HTML file as well. Needs the pagedown package and Google Chrome or
#'   Chromium.
#' @param open Whether to open the report in the browser.
#'
#' @details
#' **What is in it.** A report of an exercise test names who was tested and how, gives the highest values with their
#' predicted values, the values at the thresholds and the slopes, and shows the whole test in graphs next to the
#' numbers (ATS/ACCP, 2003; Radtke et al., 2019; Glaab and Taube, 2022). The thresholds are yours: whippr does not
#' find them (see [plot_thresholds()]). Without them the report shows the panels in which to look for them, and
#' leaves the zones out; with the gas exchange threshold alone, the zones are left out.
#'
#' **Predicted values.** The predicted VO2max is that of Jones et al. (1985) for cycle ergometry, the equation that
#' the ATS/ACCP (2003) and the European Respiratory Society (Radtke et al., 2019) give for adults:
#' \deqn{VO_{2max} = 0.046 \cdot height - 0.021 \cdot age - 0.62 \cdot sex - 4.31}{VO2max = 0.046 * height - 0.021
#' * age - 0.62 * sex - 4.31}
#' in L/min, with the height in cm, the age in years, and sex 0 for men and 1 for women (standard error of the
#' estimate 0.458 L/min; 100 healthy adults aged 15 to 71). The measured value is given in percent of the predicted,
#' and as a z-score, the number of standard errors from it, which Takken et al. (2019) prefer to a fixed percentage.
#' The predicted peak heart rate is \eqn{202 - 0.72 \cdot age}{202 - 0.72 * age} (Jones et al., 1985). The predicted
#' values of the indices are those of [incremental_indices()].
#'
#' **Values.** VO2max and the peak values come from [perform_max()], the mean response time from
#' [incremental_mrt()], the constant work rates of the thresholds from [incremental_work_rate()], the zones from
#' [incremental_zones()] (five zones, see [cpet_zones()]) and the indices from [incremental_indices()], each otherwise
#' with its defaults. See those pages for how each is computed and what it rests on.
#'
#' @return the path of the report, invisibly.
#'
#' @references
#' American Thoracic Society, & American College of Chest Physicians (2003). ATS/ACCP statement on cardiopulmonary
#' exercise testing. American Journal of Respiratory and Critical Care Medicine, 167(2), 211-277.
#' \doi{10.1164/rccm.167.2.211}
#'
#' Glaab, T., & Taube, C. (2022). Practical guide to cardiopulmonary exercise testing in adults. Respiratory Research,
#' 23(1), 9. \doi{10.1186/s12931-021-01895-6}
#'
#' Jones, N. L., Makrides, L., Hitchcock, C., Chypchar, T., & McCartney, N. (1985). Normal standards for an
#' incremental progressive cycle ergometer test. American Review of Respiratory Disease, 131(5), 700-708.
#'
#' Radtke, T., Crook, S., Kaltsakas, G., Louvaris, Z., Berton, D., Urquhart, D. S., Kampouras, A., Rabinovich, R. A.,
#' Verges, S., Kontopidis, D., Boyd, J., Tonia, T., Langer, D., De Brandt, J., Goërtz, Y. M. J., Burtin, C., Spruit,
#' M. A., Braeken, D. C. W., Dacha, S., ... Hebestreit, H. (2019). ERS statement on standardisation of
#' cardiopulmonary exercise testing in chronic lung diseases. European Respiratory Review, 28(154), 180101.
#' \doi{10.1183/16000617.0101-2018}
#'
#' Takken, T., Mylius, C. F., Paap, D., Broeders, W., Hulzebos, H. J., Van Brussel, M., & Bongers, B. C. (2019).
#' Reference values for cardiopulmonary exercise testing in healthy subjects - an updated systematic review. Expert
#' Review of Cardiovascular Therapy, 17(6), 413-426. \doi{10.1080/14779072.2019.1627874}
#'
#' @seealso [cpet_start()] to build a report step by step.
#' @export
#'
#' @examplesIf requireNamespace("gt", quietly = TRUE) && requireNamespace("htmltools", quietly = TRUE)
#' df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
#' ramp <- incremental_normalize(
#'   df,
#'   incremental_type = "ramp",
#'   baseline_length = 240,
#'   work_rate_magic = TRUE,
#'   baseline_intensity = 20,
#'   ramp_increase = 25
#' )
#' ramp <- detect_outliers(ramp, test_type = "incremental", verbose = FALSE)
#'
#' ## with thresholds at 2000 and 2900 mL/min, identified by eye
#' \donttest{
#' report <- incremental_report(
#'   ramp,
#'   file = tempfile(fileext = ".html"),
#'   vo2_get = 2000,
#'   vo2_rcp = 2900,
#'   age = 30,
#'   sex = "male",
#'   height = 180,
#'   participant = list(name = "Example participant", date = "3 November 2026"),
#'   open = FALSE
#' )
#' }
incremental_report <- function(
  .data,
  file,
  ...,
  participant = list(),
  notes = NULL,
  pdf = FALSE,
  open = interactive()
) {
  report <- do.call(cpet_header, c(list(cpet_start(.data, ...)), participant)) |>
    cpet_summary() |>
    cpet_vo2max()
  if (!is.null(report$zones)) report <- cpet_zones(report)
  ## the numbers on the first page, the figures behind them on the next
  report <- report |>
    cpet_indices(plot = FALSE) |>
    cpet_page_break() |>
    cpet_thresholds() |>
    cpet_page_break() |>
    cpet_indices(table = FALSE) |>
    cpet_page_break() |>
    cpet_wasserman() |>
    cpet_methods()
  if (!is.null(notes)) report <- cpet_text(report, "Notes", notes)
  cpet_save(report, file = file, pdf = pdf, open = open)
}

## The VO2max of a cycle ergometer test predicted by Jones et al. (1985), in L/min
predicted_vo2max <- function(age, sex, height) {
  female <- check_sex(sex) == "female"
  0.046 * height - 0.021 * age - 0.62 * female - 4.31
}

## The protocol of a normalized test in words, as printed above the data and written in the report
protocol_text <- function(.data) {
  baseline <- if (isTRUE(attr(.data, "has_baseline"))) {
    sprintf("%s-s baseline at %s W", attr(.data, "baseline_length"), attr(.data, "baseline_intensity"))
  } else {
    "no baseline"
  }
  exercise <- if (identical(attr(.data, "incremental_type"), "ramp")) {
    sprintf("a %s-W/min ramp", attr(.data, "ramp_increase"))
  } else {
    paste0(
      sprintf("%s-s steps of %s W", attr(.data, "step_length"), attr(.data, "step_increase")),
      if (!is.null(attr(.data, "step_start"))) sprintf(" starting at %s W", attr(.data, "step_start"))
    )
  }
  paste(baseline, "and", exercise)
}
