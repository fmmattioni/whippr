#' Build a report of a ramp test step by step
#'
#' Start a report with `cpet_start()`, which analyses the test, then add the parts you want, in the order you want
#' them, and write it with `cpet_save()`. Printing a report previews it in the viewer. [incremental_report()] builds
#' the default report in one call. Needs the gt and htmltools packages.
#'
#' * `cpet_header()`: who was tested and where. The name of the participant, the date, any other details you name
#'   (`sport`, `ergometer`, `tester`...), your lab or institution, and its logo. The protocol, and the age, sex,
#'   height and body mass given to `cpet_start()`, are listed by themselves.
#' * `cpet_summary()`: the main results. VO2max with its predicted value, the peak work rate, heart rate and RER,
#'   and each threshold with its constant work rate and heart rate.
#' * `cpet_vo2max()`: the plot of the highest VO2 and of the plateau ([perform_max()]).
#' * `cpet_thresholds()`: the thresholds with their constant work rates ([incremental_mrt()],
#'   [incremental_work_rate()]) and the threshold panels ([plot_thresholds()]). Without thresholds, the panels in
#'   which to look for them.
#' * `cpet_zones()`: the zones chart and table, three or five zones ([incremental_zones()]). Needs both thresholds.
#' * `cpet_indices()`: the indices of the test with their predicted values, in a table and drawn on the data
#'   ([incremental_indices()]).
#' * `cpet_wasserman()`: the nine-panel plot ([plot_wasserman()]).
#' * `cpet_methods()`: how each value was computed, with its reference.
#' * `cpet_text()`: a section of your own, such as notes or a training plan.
#' * `cpet_page_break()`: start a new page when printed.
#'
#' @param .data The data of a ramp test, retrieved either from `incremental_normalize()` or `detect_outliers()`.
#'   The thresholds need a baseline and a work rate (`work_rate_magic = TRUE`).
#' @param vo2_get,vo2_rcp The VO2 at the gas exchange threshold (GET) and at the respiratory compensation point
#'   (RCP), in the unit of `vo2_column`, when you have identified them (see [plot_thresholds()]). Default to `NULL`.
#'   The RCP needs the GET.
#' @param mrt The mean response time, to turn the thresholds into constant work rates: the result of
#'   [incremental_mrt()] or a number of seconds. Default (`NULL`) estimates it with [incremental_mrt()] and its
#'   default method, when `vo2_get` is given.
#' @param age,sex,height For the predicted values: age in years, `"male"` or `"female"`, and height in cm. Default
#'   to `NULL`.
#' @param body_mass The body mass, in kg, for VO2max and the peak work rate per kg. Default to `NULL`.
#' @param mvv The maximal voluntary ventilation, in L/min, for the breathing reserve. Default to `NULL`.
#' @param heavy_step_vo2,heavy_step_work_rate For the step-ramp-step protocol: the VO2 at the end of a constant work
#'   rate bout between the two thresholds, and its work rate in watts. The work rate of the RCP is then read from
#'   that bout (see [incremental_work_rate()]). Default to `NULL`.
#' @param heavy_gain Without such a bout, the rise in VO2 per watt of constant work rate exercise above the GET, in
#'   mL/min/W. Default to `14.2` (Caen et al., 2020; see [incremental_work_rate()]).
#' @param vo2_column,vco2_column,ve_column,heart_rate_column,rer_column,rf_column,vt_column,peto2_column,petco2_column
#'   The names (quoted) of the columns of VO2, VCO2, VE, heart rate, RER, breathing frequency, tidal volume and the
#'   end-tidal pressures of O2 and CO2. The defaults are the names of COSMED files. VO2, VCO2 and VE are needed;
#'   what the other columns give is left out when a column is missing.
#' @param report A report from `cpet_start()`.
#' @param name The name of the participant, the heading of the report.
#' @param date The date of the test, as you want it printed.
#' @param ... Other details to list under the name, as `label = value`, e.g. `sport = "cycling"`, `tester = "FM"`.
#'   `protocol` replaces the protocol read from the data.
#' @param lab Your lab, institution or business, printed at the top.
#' @param logo The path to a logo image (PNG or JPEG), printed at the top right.
#' @param model `3` or `5` zones. Default to `5`.
#' @param chart Whether to draw the zones chart above the table.
#' @param table Whether to list the thresholds in a table above the panels (`cpet_thresholds()`), or the indices in
#'   a table (`cpet_indices()`).
#' @param plot Whether to draw the indices on the data, under their table.
#' @param title The heading of a section of your own.
#' @param text Its text: one string per paragraph.
#' @param file Where to write the report, an `.html` file.
#' @param pdf Whether to print a PDF next to the HTML file as well. Needs the pagedown package and Google Chrome or
#'   Chromium.
#' @param open Whether to open the report in the browser.
#'
#' @details
#' The report holds what statements on exercise testing ask of a report: who was tested and how, the highest values
#' with their predicted values, the values at the thresholds, the slopes, and graphs of the whole test next to the
#' numbers (ATS/ACCP, 2003; Radtke et al., 2019; Glaab and Taube, 2022). How each value is computed is on the page
#' of its function, and `cpet_methods()` writes it into the report.
#'
#' The report is a white page, so its figures are drawn in the light style whatever `options(whippr.style)` says.
#' The figures are part of the file, which can be sent as it is. The text is set in IBM Plex Sans, which the page
#' loads from the web when it can.
#'
#' @return a `whippr_report` to add to, and for `cpet_save()` the path of the report, invisibly.
#'
#' @references
#' American Thoracic Society, & American College of Chest Physicians (2003). ATS/ACCP statement on cardiopulmonary
#' exercise testing. American Journal of Respiratory and Critical Care Medicine, 167(2), 211-277.
#' \doi{10.1164/rccm.167.2.211}
#'
#' Caen, K., Boone, J., Bourgois, J. G., Colosio, A. L., & Pogliaghi, S. (2020). Translating ramp VO2 into constant
#' power output: a novel strategy that minds the gap. Medicine & Science in Sports & Exercise, 52(9), 2020-2028.
#' \doi{10.1249/MSS.0000000000002328}
#'
#' Glaab, T., & Taube, C. (2022). Practical guide to cardiopulmonary exercise testing in adults. Respiratory Research,
#' 23(1), 9. \doi{10.1186/s12931-021-01895-6}
#'
#' Radtke, T., Crook, S., Kaltsakas, G., Louvaris, Z., Berton, D., Urquhart, D. S., Kampouras, A., Rabinovich, R. A.,
#' Verges, S., Kontopidis, D., Boyd, J., Tonia, T., Langer, D., De Brandt, J., Goërtz, Y. M. J., Burtin, C., Spruit,
#' M. A., Braeken, D. C. W., Dacha, S., ... Hebestreit, H. (2019). ERS statement on standardisation of
#' cardiopulmonary exercise testing in chronic lung diseases. European Respiratory Review, 28(154), 180101.
#' \doi{10.1183/16000617.0101-2018}
#'
#' @seealso [incremental_report()] for the default report in one call; [gt_whippr()] for the look of its tables.
#' @name cpet_start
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
#' report <- cpet_start(ramp, vo2_get = 2000, vo2_rcp = 2900, age = 30, sex = "male", height = 180) |>
#'   cpet_header(name = "Example participant", date = "3 November 2026", lab = "Physiology lab") |>
#'   cpet_summary() |>
#'   cpet_zones(model = 3) |>
#'   cpet_text("Training", "Two sessions a week in zone 1, one in zone 2.")
#' report
#' cpet_save(report, tempfile(fileext = ".html"), open = FALSE)
cpet_start <- function(
  .data,
  vo2_get = NULL,
  vo2_rcp = NULL,
  mrt = NULL,
  age = NULL,
  sex = NULL,
  height = NULL,
  body_mass = NULL,
  mvv = NULL,
  heavy_step_vo2 = NULL,
  heavy_step_work_rate = NULL,
  heavy_gain = 14.2,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  ve_column = "VE",
  heart_rate_column = "HR",
  rer_column = "R",
  rf_column = "Rf",
  vt_column = "VT",
  peto2_column = "PetO2",
  petco2_column = "PetCO2"
) {
  need_package("gt", "to build the report")
  need_package("htmltools", "to build the report")
  ## shortcut: the thresholds become constant work rates with the corrections of a ramp, so step tests are left out
  if (!identical(attr(.data, "incremental_type"), "ramp")) {
    stop(
      "The report is for a ramp test: use `incremental_normalize(incremental_type = \"ramp\")` first.", call. = FALSE
    )
  }
  if (is.null(vo2_get) && !is.null(vo2_rcp)) {
    stop("`vo2_rcp` needs `vo2_get`: the constant work rate of the RCP is counted from the GET.", call. = FALSE)
  }
  present <- function(column) if (!is.null(column) && column %in% names(.data)) column
  columns <- list(
    vo2 = vo2_column, vco2 = vco2_column, ve = ve_column,
    heart_rate = if (!is.null(heart_rate_values(.data, heart_rate_column))) heart_rate_column,
    rer = present(rer_column), rf = present(rf_column), vt = vt_column, peto2 = peto2_column, petco2 = petco2_column
  )
  ## un-cleaned data are allowed: the methods say whether outliers were left out
  peak <- withCallingHandlers(
    perform_max(.data, vo2_column, heart_rate_column = columns$heart_rate, rer_column = columns$rer, verbose = FALSE),
    warning = function(w) {
      if (grepl("did not identify any outliers", conditionMessage(w))) invokeRestart("muffleWarning")
    }
  )
  indices <- incremental_indices(
    .data, vo2_column, vco2_column, ve_column, heart_rate_column = columns$heart_rate, rf_column = columns$rf,
    vo2_get = vo2_get, vo2_rcp = vo2_rcp, age = age, sex = sex, height = height, mvv = mvv
  )
  work_rates <- NULL
  beats <- NULL
  zones <- NULL
  if (!is.null(vo2_get)) {
    if (is.null(mrt)) mrt <- incremental_mrt(.data, vo2_get = vo2_get, vo2_column = vo2_column)
    work_rates <- incremental_work_rate(
      .data, c(GET = vo2_get, RCP = vo2_rcp), mrt, vo2_get, vo2_rcp = vo2_rcp, heavy_gain = heavy_gain,
      heavy_step_vo2 = heavy_step_vo2, heavy_step_work_rate = heavy_step_work_rate, vo2_column = vo2_column,
      verbose = FALSE
    )
    beats <- heart_rate_at(.data, ramp_breaths(.data, vo2_column)$breaths, work_rates$vo2, columns$heart_rate)
  }
  if (!is.null(vo2_rcp)) {
    zones <- lapply(c("3" = 3, "5" = 5), function(model) {
      incremental_zones(
        .data, vo2_get, vo2_rcp, mrt, model, heart_rate_column = columns$heart_rate, heavy_gain = heavy_gain,
        heavy_step_vo2 = heavy_step_vo2, heavy_step_work_rate = heavy_step_work_rate, vo2_column = vo2_column,
        verbose = FALSE
      )
    })
  }
  structure(
    list(
      data = .data, columns = columns, vo2_get = vo2_get, vo2_rcp = vo2_rcp, mvv = mvv,
      participant = list(age = age, sex = sex, height = height, body_mass = body_mass),
      peak = peak, mrt = mrt, work_rates = work_rates, beats = beats, zones = zones, indices = indices,
      header = list(),
      sections = list()
    ),
    class = "whippr_report"
  )
}

#' @rdname cpet_start
#' @export
cpet_header <- function(report, name = NULL, date = NULL, ..., lab = NULL, logo = NULL) {
  check_report(report)
  if (!is.null(logo) && !file.exists(logo)) stop(sprintf("Cannot find the logo `%s`.", logo), call. = FALSE)
  report$header <- list(name = name, date = date, details = list(...), lab = lab, logo = logo)
  report
}

#' @rdname cpet_start
#' @export
cpet_summary <- function(report) {
  add_section(report, "summary", function(r) {
    htmltools::tagList(htmltools::tags$p(class = "lede", html_lede(r)), html_stats(r))
  })
}

#' @rdname cpet_start
#' @export
cpet_vo2max <- function(report) {
  add_section(report, "vo2max", html_vo2max)
}

#' @rdname cpet_start
#' @export
cpet_thresholds <- function(report, table = TRUE) {
  add_section(report, "thresholds", function(r) html_thresholds(r, with_table = table))
}

#' @rdname cpet_start
#' @export
cpet_zones <- function(report, model = 5, chart = TRUE) {
  check_report(report)
  if (!identical(as.numeric(model), 3) && !identical(as.numeric(model), 5)) {
    stop("`model` must be 3 or 5.", call. = FALSE)
  }
  if (is.null(report$zones)) {
    stop("`cpet_zones()` needs both thresholds: give `vo2_get` and `vo2_rcp` to `cpet_start()`.", call. = FALSE)
  }
  add_section(report, "zones", function(r) html_zones(r, r$zones[[as.character(model)]], chart))
}

#' @rdname cpet_start
#' @export
cpet_indices <- function(report, table = TRUE, plot = TRUE) {
  ## the table is narrow and can sit beside the zones; the figure takes the whole width
  if (table) report <- add_section(report, "indices", function(r) html_indices(r, with_plot = FALSE))
  if (plot) report <- add_section(report, "indices plot", function(r) html_indices(r, with_table = FALSE))
  report
}

#' @rdname cpet_start
#' @export
cpet_wasserman <- function(report) {
  add_section(report, "wasserman", html_wasserman)
}

#' @rdname cpet_start
#' @export
cpet_methods <- function(report) {
  add_section(report, "methods", html_methods)
}

#' @rdname cpet_start
#' @export
cpet_text <- function(report, title, text) {
  add_section(report, "text", function(r) {
    htmltools::tagList(htmltools::tags$h2(title), lapply(text, htmltools::tags$p))
  })
}

#' @rdname cpet_start
#' @export
cpet_page_break <- function(report) {
  add_section(report, "page break", function(r) htmltools::tags$div(class = "page-break"))
}

#' @rdname cpet_start
#' @export
cpet_save <- function(report, file, pdf = FALSE, open = interactive()) {
  check_report(report)
  ## the page carries everything it needs (styles, tables, images), so it is written as it is
  writeLines(c("<!DOCTYPE html>", as.character(htmltools::doRenderTags(html_page(report)))), file, useBytes = TRUE)
  if (pdf) {
    need_package("pagedown", "to print the report to PDF")
    pagedown::chrome_print(file, output = paste0(tools::file_path_sans_ext(file), ".pdf"), verbose = 0)
  }
  if (open) utils::browseURL(file)
  invisible(file)
}

#' @export
print.whippr_report <- function(x, ...) {
  parts <- vapply(x$sections, function(s) attr(s, "part"), "")
  cat(sprintf(
    "A report of a ramp test with %s.\n", if (length(parts)) paste(parts, collapse = ", ") else "no sections yet"
  ))
  if (interactive() && length(x$sections)) htmltools::html_print(html_page(x))
  invisible(x)
}

#' Report internals
#'
#' `check_report()` stops when `report` is not one; `add_section()` adds a section that is drawn when the report is
#' saved, so the header can come in any order; `light_style()` runs code with the light style of the plots;
#' `gas_html()` writes the symbols of gas exchange in HTML, and `[[label|doi]]` as a link; `html_*()` draw the parts.
#' For internal use only.
#'
#' @param report,r A report from [cpet_start()].
#' @param part The name of the section, for printing.
#' @param draw A function of the report that returns the section's HTML.
#' @param code Code that draws plots.
#' @param text Text with the plain names of the symbols (`VO2`, `VO2max`, `VCO2`, `VE`, `PETCO2`...).
#' @param zones The result of [incremental_zones()].
#' @param chart,with_table,with_plot Whether the zones chart, the table of the thresholds or of the indices, or the
#'   plot of the indices, is drawn.
#' @param plot A ggplot or a patchwork, drawn without its title and subtitle.
#' @param caption The text under it, or `NULL` for none.
#' @param height,width Its size, in inches: about the width it takes on the printed page, so that its text keeps its
#'   size.
#' @param table A gt table.
#' @param size The font size, in pixels.
#' @param compact Whether to set the rows closer.
#' @name report_internals
#' @keywords internal
NULL

#' @rdname report_internals
check_report <- function(report) {
  if (!inherits(report, "whippr_report")) stop("`report` must come from `cpet_start()`.", call. = FALSE)
}

#' @rdname report_internals
add_section <- function(report, part, draw) {
  check_report(report)
  attr(draw, "part") <- part
  report$sections <- c(report$sections, list(draw))
  report
}

#' @rdname report_internals
light_style <- function(code) {
  old <- options(whippr.style = "light")
  on.exit(options(old))
  code
}

## the symbols of gas exchange in HTML: the dot above the V is the combining dot above (U+0307). The web font has no
## such dot, and the fonts that step in do not all set it above a bold V, so the dotted V names fonts that do
## (`.vdot` in the styles of the page)
gas_symbols_html <- gsub("V~", "<span class=\"vdot\">V\u0307</span>", fixed = TRUE, c(
  VO2max = "V~O<sub>2max</sub>", VO2peak = "V~O<sub>2peak</sub>", VCO2 = "V~CO<sub>2</sub>", VO2 = "V~O<sub>2</sub>",
  PETCO2 = "P<sub>ET</sub>CO<sub>2</sub>", PETO2 = "P<sub>ET</sub>O<sub>2</sub>", VE = "V~<sub>E</sub>",
  CO2 = "CO<sub>2</sub>", O2 = "O<sub>2</sub>"
))

#' @rdname report_internals
gas_html <- function(text) {
  ## what the text holds is escaped, then the symbols are written, and `[[label|doi]]` becomes a link to the paper:
  ## to its DOI, or to the address when it is one
  text <- htmltools::htmlEscape(text)
  for (name in names(gas_symbols_html)) {
    text <- gsub(paste0("\\b", name, "\\b"), gas_symbols_html[[name]], text)
  }
  text <- gsub("\\[\\[([^|]+)\\|(https://[^]]+)\\]\\]", "<a href=\"\\2\">\\1</a>", text)
  htmltools::HTML(gsub("\\[\\[([^|]+)\\|([^]]+)\\]\\]", "<a href=\"https://doi.org/\\2\">\\1</a>", text))
}

## the name of the highest VO2: a VO2max with a plateau, a VO2peak without
vo2max_name <- function(r) if (isTRUE(r$peak$plateau)) "VO2max" else "VO2peak"

## a VO2 in the unit of the file: whole mL/min, or L/min with two decimals
format_vo2 <- function(r, vo2) {
  formatC(vo2, format = "f", digits = if (in_litres(r$data, r$columns$vo2)) 2 else 0)
}

#' @rdname report_internals
html_page <- function(report) {
  tags <- htmltools::tags
  light_style(tags$html(
    lang = "en",
    tags$head(
      tags$meta(charset = "utf-8"),
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$title(paste(c("Ramp test", report$header$name), collapse = ", ")),
      if (getOption("whippr.web_font", TRUE)) {
        tags$link(
          rel = "stylesheet",
          href = "https://fonts.googleapis.com/css2?family=IBM+Plex+Sans:wght@400;600&display=swap"
        )
      },
      tags$style(htmltools::HTML(report_css))
    ),
    tags$body(
      html_header(report),
      ## each section carries its part as a class, which the layout reads
      tags$main(lapply(report$sections, function(draw) {
        tags$section(class = gsub(" ", "-", attr(draw, "part")), draw(report))
      })),
      tags$footer(sprintf(
        "Made with whippr %s on %s.", utils::packageVersion("whippr"), english_date(Sys.Date())
      ))
    )
  ))
}

## A date in English, whatever the language of the session: 8 December 2026
english_date <- function(date) {
  paste(as.integer(format(date, "%d")), month.name[as.integer(format(date, "%m"))], format(date, "%Y"))
}

#' @rdname report_internals
html_header <- function(report) {
  tags <- htmltools::tags
  header <- report$header
  who <- report$participant
  details <- utils::modifyList(
    list(
      date = header$date, protocol = protocol_text(report$data), age = who$age, sex = who$sex,
      height = if (!is.null(who$height)) paste(who$height, "cm"),
      body_mass = if (!is.null(who$body_mass)) paste(who$body_mass, "kg")
    ),
    as.list(header$details)
  )
  details <- Filter(Negate(is.null), details)
  labels <- sub("^(.)", "\\U\\1", gsub("_", " ", names(details)), perl = TRUE)
  tags$header(
    class = "band",
    if (!is.null(header$lab) || !is.null(header$logo)) {
      tags$div(
        class = "band-top",
        tags$span(class = "lab", header$lab),
        if (!is.null(header$logo)) htmltools::HTML(gt::local_image(header$logo, height = 36))
      )
    },
    tags$h1(if (!is.null(header$name)) header$name else "Ramp test"),
    tags$dl(unname(Map(
      function(label, value) tags$div(tags$dt(label), tags$dd(paste(value, collapse = ", "))), labels, details
    )))
  )
}

#' @rdname report_internals
html_lede <- function(r) {
  peak <- r$peak
  who <- r$participant
  duration <- round(peak$test_duration)
  reached <- c(
    if (!is.na(peak$work_rate_peak)) {
      sprintf(
        "a work rate of %.0f W%s", peak$work_rate_peak,
        if (is.null(who$body_mass)) "" else sprintf(" (%.1f W/kg)", peak$work_rate_peak / who$body_mass)
      )
    },
    if (!is.na(peak$heart_rate_max)) {
      sprintf(
        "a heart rate of %.0f beats/min%s", peak$heart_rate_max,
        ## 202 - 0.72 age: the highest heart rate predicted by Jones et al. (1985)
        if (is.null(who$age)) {
          ""
        } else {
          sprintf(" (%.0f%% of predicted)", 100 * peak$heart_rate_max / (202 - 0.72 * who$age))
        }
      )
    },
    if (!is.na(peak$rer_max)) sprintf("an RER of %.2f", peak$rer_max)
  )
  n <- length(reached)
  if (n > 1) reached <- c(paste(reached[-n], collapse = ", "), reached[n])
  sprintf(
    "A ramp test of %d min %02d s%s.", duration %/% 60, duration %% 60,
    if (n == 0) "" else paste(", up to", paste(reached, collapse = " and "))
  )
}

#' @rdname report_internals
html_stats <- function(r) {
  tags <- htmltools::tags
  peak <- r$peak
  who <- r$participant
  vo2max <- peak$vo2max_absolute
  unit <- unit_of(r$data, r$columns$vo2)
  ## VO2 in L/min, as the equation of Jones et al. (1985) gives it
  litres <- vo2max / if (in_litres(r$data, r$columns$vo2)) 1 else 1000
  stat <- function(label, value, details) {
    tags$div(
      class = "stat",
      tags$p(class = "stat-label", gas_html(label)),
      tags$p(class = "stat-value", value, tags$span(class = "stat-unit", unit)),
      lapply(details, function(d) {
        if (length(d)) tags$p(class = "stat-detail", gas_html(paste(d, collapse = " \u00b7 ")))
      })
    )
  }
  predicted <- if (!is.null(who$age) && !is.null(who$sex) && !is.null(who$height)) {
    expected <- predicted_vo2max(who$age, who$sex, who$height)
    ## 0.458 L/min: the standard error of the estimate of the equation (Jones et al., 1985)
    sub("-", "\u2212", fixed = TRUE, sprintf(
      "%.0f%% of predicted, z = %+.1f", 100 * litres / expected, (litres - expected) / 0.458
    ))
  }
  threshold <- function(k) {
    row <- r$work_rates[k, ]
    beats <- r$beats[k]
    stat(
      c("First threshold (GET)", "Second threshold (RCP)")[k], format_vo2(r, row$vo2),
      list(
        sprintf("%.0f%% of %s", 100 * row$vo2 / vo2max, vo2max_name(r)),
        c(
          sprintf("%.0f W constant", row$work_rate),
          if (length(beats) && !is.na(beats)) sprintf("%.0f beats/min", beats)
        )
      )
    )
  }
  stats <- c(
    list(stat(
      vo2max_name(r), format_vo2(r, vo2max),
      list(
        c(
          if (!is.null(who$body_mass)) sprintf("%.1f mL/kg/min", 1000 * litres / who$body_mass),
          if (isTRUE(peak$plateau)) "plateau" else if (is.na(peak$plateau)) "plateau not assessed" else "no plateau"
        ),
        predicted
      )
    )),
    lapply(seq_len(NROW(r$work_rates)), threshold)
  )
  tags$div(class = "stats", style = sprintf("--stats: %d;", length(stats)), stats)
}

#' @rdname report_internals
html_vo2max <- function(r) {
  peak <- r$peak
  with_work_rate <- !is.na(peak$work_rate_peak)
  htmltools::tagList(
    htmltools::tags$h2(gas_html(paste0(
      vo2max_name(r), ", ",
      if (isTRUE(peak$plateau)) "with a plateau" else if (is.na(peak$plateau)) "plateau not assessed" else "no plateau"
    ))),
    html_plot(
      autoplot(peak),
      paste(
        sprintf("VO2 against %s; the value is the highest mean of 30 consecutive seconds.", if (with_work_rate) {
          "the work rate of the ramp"
        } else {
          "time"
        }),
        if (with_work_rate) {
          paste(
            "A plateau is a rise of VO2 per watt over the final 50 W of less than half of its rise before (Niemeyer",
            "et al., 2020); without one, the value is a VO2peak."
          )
        }
      ),
      height = 3.8, width = 9
    )
  )
}

#' @rdname report_internals
html_thresholds <- function(r, with_table = TRUE) {
  tags <- htmltools::tags
  columns <- r$columns
  panels <- plot_thresholds(
    r$data, columns$vo2, columns$vco2, columns$ve, columns$peto2, columns$petco2, vo2_get = r$vo2_get,
    vo2_rcp = r$vo2_rcp
  )
  ## two columns, each panel with what to look for in it, on a page of their own
  figure <- function(caption) html_plot(panels, caption, height = 10, width = 9)
  look <- "The breaths of the ramp against VO2, without the first minute"
  found <- r$work_rates
  if (is.null(found)) {
    return(htmltools::tagList(
      tags$h2("The threshold panels"),
      tags$p(gas_html(paste(
        "No threshold was given. Look for the gas exchange threshold (GET) and the respiratory compensation point",
        "(RCP) in these panels, and give their VO2 to the report as vo2_get and vo2_rcp."
      ))),
      figure(paste0(look, " (Keir et al., 2022)."))
    ))
  }
  mrt <- r$mrt
  lag <- if (is.data.frame(mrt)) {
    interval <- sprintf(" (95%% confidence interval %.0f to %.0f s)", mrt$conf_low, mrt$conf_high)
    sprintf("%.0f s here%s, or %.0f W", mrt$mrt, if (is.na(mrt$conf_low)) "" else interval, mrt$mrt_work_rate)
  } else {
    sprintf("%.0f s here", mrt)
  }
  both <- nrow(found) == 2
  watts <- function(v) paste(sprintf("%.0f", v), collapse = " and ")
  htmltools::tagList(
    tags$h2("The thresholds, and the constant work rates that go with them"),
    tags$p(gas_html(paste(
      sprintf("On a ramp, VO2 lags behind the work rate: by the mean response time, %s, and by more above the", lag),
      sprintf("gas exchange threshold (GET). The %s reached at %s W on the ramp, and %s to", if (both) {
        "thresholds were"
      } else {
        "threshold was"
      }, watts(found$ramp_work_rate), if (both) "belong" else "belongs"),
      sprintf("%s of %s W.", if (both) "constant work rates" else "a constant work rate", watts(found$work_rate))
    ))),
    if (with_table) html_thresholds_table(r),
    figure(paste0(
      look, "; dashed lines: the GET (blue)", if (both) " and the respiratory compensation point (RCP, red)",
      ", set by the tester (Keir et al., 2022)."
    ))
  )
}

#' @rdname report_internals
html_thresholds_table <- function(r) {
  found <- r$work_rates
  table <- data.frame(
    threshold = c(GET = "First threshold (GET)", RCP = "Second threshold (RCP)")[found$name],
    vo2 = format_vo2(r, found$vo2),
    share = sprintf("%.0f", 100 * found$vo2 / r$peak$vo2max_absolute),
    ramp = sprintf("%.0f", found$ramp_work_rate),
    constant = sprintf("%.0f", found$work_rate)
  )
  if (!all(is.na(r$beats))) table$heart_rate <- ifelse(is.na(r$beats), "", sprintf("%.0f", r$beats))
  out <- gt::gt(table) |>
    gt::cols_align("right", columns = -"threshold") |>
    gt::tab_spanner("Work rate (W)", columns = c("ramp", "constant")) |>
    gt::tab_style(gt::cell_text(weight = 600), gt::cells_body(columns = "constant")) |>
    gt::tab_style(gt::cell_text(whitespace = "nowrap"), gt::cells_body()) |>
    gt::cols_label(.list = c(
      list(
        threshold = "", vo2 = gt::html(gas_html(axis_label("VO2", unit_of(r$data, r$columns$vo2)))),
        share = gt::html(gas_html(paste("% of", vo2max_name(r)))), ramp = "on the ramp", constant = "constant"
      ),
      if (!is.null(table$heart_rate)) list(heart_rate = "Heart rate (beats/min)")
    ))
  html_table(out, compact = TRUE)
}

#' @rdname report_internals
html_zones <- function(r, zones, chart) {
  tags <- htmltools::tags
  span <- function(from, to, format) {
    ## a dash where there is no value (the VO2 inside the severe domain), not an empty cell
    ifelse(is.na(from) & is.na(to), "\u2013", ifelse(
      is.na(from), paste("<", format(to)), ifelse(is.na(to), paste(">", format(from)), paste0(
        format(from), "\u2013", format(to)
      ))
    ))
  }
  whole <- function(v) sprintf("%.0f", v)
  n <- nrow(zones)
  table <- data.frame(
    ## the domain named once, on its first zone
    domain = ifelse(duplicated(zones$domain), "", tools::toTitleCase(zones$domain)),
    zone = paste("Zone", zones$zone),
    work_rate = span(zones$work_rate_from, zones$work_rate_to, whole),
    vo2 = span(zones$vo2_from, zones$vo2_to, function(v) format_vo2(r, v)),
    share = span(zones$vo2max_from, zones$vo2max_to, whole)
  )
  with_beats <- !all(is.na(zones$heart_rate_to))
  if (with_beats) table$heart_rate <- span(zones$heart_rate_from, zones$heart_rate_to, whole)
  rule <- which(!duplicated(zones$domain))[-1]
  out <- gt::gt(table) |>
    gt::cols_align("right", columns = -c("domain", "zone")) |>
    gt::tab_style(gt::cell_text(weight = 600), gt::cells_body(columns = "zone")) |>
    gt::tab_style(gt::cell_text(whitespace = "nowrap"), gt::cells_body()) |>
    gt::tab_style(gt::cell_text(color = "#5b6672"), gt::cells_body(columns = "domain")) |>
    gt::tab_style(gt::cell_borders(sides = "top", color = "#9aa3ad"), gt::cells_body(rows = rule)) |>
    gt::cols_label(.list = c(
      list(
        domain = "Domain", zone = "", work_rate = "Work rate (W)",
        vo2 = gt::html(gas_html(axis_label("VO2", unit_of(r$data, r$columns$vo2)))),
        share = gt::html(gas_html(paste("% of", vo2max_name(r))))
      ),
      if (with_beats) list(heart_rate = "Heart rate (beats/min)")
    ))
  ## the zone cell in the color of its band in the chart
  for (k in seq_len(n)) {
    out <- gt::tab_style(
      out, gt::cell_fill(color = zone_colours[[as.character(n)]][k], alpha = 0.3),
      gt::cells_body(columns = "zone", rows = k)
    )
  }
  htmltools::tagList(
    if (chart) {
      ## the chart names its boundaries in watts, so it needs no axis, and the table under it carries the notes
      html_plot(autoplot(zones) + ggplot2::theme_void(), NULL, height = 1.1, width = 9)
    },
    tags$div(
      class = "zones-table",
      tags$h2(sprintf("%s training zones from the two thresholds", if (n == 5) "Five" else "Three")),
      html_table(out, compact = TRUE),
      tags$p(class = "caption", paste(
        "Constant work rates.",
        if (with_beats) "Heart rate: of the ramp, at the moment of the boundary.",
        if (n == 5) {
          paste(
            "Zone 2 starts at 75% of the work rate of the GET, and zone 5 halfway between the RCP and the peak work",
            "rate. These two boundaries are a convention, not a physiological marker."
          )
        }
      ))
    )
  )
}

#' @rdname report_internals
html_indices <- function(r, with_table = TRUE, with_plot = TRUE) {
  indices <- as.data.frame(r$indices)
  ## the heart rate is in the summary, and the two OUES did not differ in Baba et al. (1996)
  indices <- indices[!indices$index %in% c("peak heart rate", "OUES, first 90% of the test"), ]
  label <- indices$index
  for (edit in list(c("dVO2/dWR", "VO2 per watt"), c(", up to the RCP", " to the RCP"), c("at GET", "at the GET"))) {
    label <- sub(edit[1], edit[2], label, fixed = TRUE)
  }
  label <- vapply(sub("^(.)", "\\U\\1", label, perl = TRUE), gas_html, "")
  ## the unit after the name, in gray; the unit of the OUES is in how the values were computed
  unit <- ifelse(indices$unit == "" | indices$index == "OUES", "", sprintf(
    ", <span style=\"color: #5b6672;\">%s</span>", indices$unit
  ))
  number <- function(v) ifelse(is.na(v), "", ifelse(abs(v) >= 100, sprintf("%.0f", v), sprintf("%.1f", v)))
  table <- data.frame(index = paste0(label, unit), value = number(indices$value), predicted = number(indices$predicted))
  with_predicted <- any(table$predicted != "")
  if (!with_predicted) table$predicted <- NULL
  out <- gt::gt(table) |>
    gt::fmt_markdown(columns = "index") |>
    gt::cols_align("right", columns = -"index") |>
    gt::cols_label(.list = c(list(index = "", value = "Value"), if (with_predicted) list(predicted = "Predicted")))
  figure <- if (with_plot) {
    panels <- autoplot(r$indices)
    rows <- ceiling(length(panels) / 2)
    html_plot(panels, "Each index drawn on the data it comes from.", height = 3 * rows, width = 9)
  }
  htmltools::tagList(
    htmltools::tags$h2(if (with_table) "Indices of the test" else "The indices on the data"),
    if (with_table) html_table(out, compact = TRUE),
    if (with_table && with_predicted) htmltools::tags$p(class = "caption", "Predicted: Sun et al. (2002)."),
    figure
  )
}

#' @rdname report_internals
html_wasserman <- function(r) {
  columns <- r$columns
  panels <- plot_wasserman(
    r$data, columns$vo2, columns$vco2, columns$ve, columns$heart_rate, columns$vt, columns$peto2, columns$petco2,
    mvv = r$mvv, age = r$participant$age
  )
  ## the names at the end of the series in the last column stay on the figure
  panels <- panels + patchwork::plot_annotation(theme = ggplot2::theme(plot.margin = ggplot2::margin(r = 14)))
  htmltools::tagList(
    htmltools::tags$h2("The nine-panel plot of Wasserman"),
    html_plot(
      panels,
      paste(
        "The whole test in 10-s averages (Glaab and Taube, 2022). Panels 1, 2 and 3 show the cardiovascular",
        "response, 4, 6 and 7 the match of ventilation and perfusion, 5, 8 and 9 the limits of ventilation. Gray",
        "lines: the start and the end of the ramp."
      ),
      height = 9, width = 9
    )
  )
}

#' @rdname report_internals
html_methods <- function(r) {
  tags <- htmltools::tags
  who <- r$participant
  cite <- function(label, link) sprintf("[[%s|%s]]", label, link)
  part <- function(head, ...) tags$p(tags$b(gas_html(head)), gas_html(paste(...)))
  mrt <- r$mrt
  mrt_text <- if (!is.data.frame(mrt)) {
    "Mean response time: given by the tester."
  } else {
    sprintf(
      "Mean response time: the %s method (%s).", mrt$method, switch(
        mrt$method,
        extrapolation = cite("Boone and Bourgois, 2012", "10.2165/11599690-000000000-00000"),
        exponential = cite("Whipp et al., 1981", "10.1152/jappl.1981.50.1.217"),
        cite("Iannetta et al., 2019", "10.1249/MSS.0000000000001880")
      )
    )
  }
  above <- if ("step" %in% r$work_rates$method) {
    paste(
      "above it, read from the line between the GET and a constant bout between the thresholds",
      sprintf("(%s).", cite("Iannetta et al., 2020", "10.1249/MSS.0000000000002343"))
    )
  } else {
    paste(
      "above it, lowered further for the slow component of VO2",
      sprintf("(%s).", cite("Caen et al., 2020", "10.1249/MSS.0000000000002328"))
    )
  }
  htmltools::tagList(
    tags$h2("How the values were computed"),
    tags$div(
      class = "methods-text",
      part(
        "Highest values.",
        "VO2 and RER: the highest mean of 30 consecutive seconds. Plateau: a rise of VO2 per watt over the final 50 W",
        "of less than half of its rise before",
        sprintf("(%s).", cite("Niemeyer et al., 2020", "10.1007/s00421-019-04267-7"))
      ),
      if (!is.null(who$age)) {
        part(
          "Predicted values.",
          if (!is.null(who$sex) && !is.null(who$height)) {
            paste(
              "VO2max = 0.046 \u00d7 height \u2212 0.021 \u00d7 age \u2212 0.62 (women) \u2212 4.31 L/min; z counts",
              "the standard errors of the estimate, of 0.458 L/min, from it",
              sprintf("(%s).", cite("Takken et al., 2019", "10.1080/14779072.2019.1627874"))
            )
          },
          "Peak heart rate = 202 \u2212 0.72 \u00d7 age. For cycle ergometry",
          ## the paper has no DOI that resolves: its record in PubMed
          sprintf("(%s).", cite("Jones et al., 1985", "https://pubmed.ncbi.nlm.nih.gov/3923878/"))
        )
      },
      if (!is.null(r$work_rates)) {
        part(
          "Thresholds.",
          "Set by the tester, from the threshold panels",
          sprintf("(%s).", cite("Keir et al., 2022", "10.1007/s40279-021-01581-z")), mrt_text,
          "Constant work rate: up to the GET, the work rate of the ramp less the mean response time;", above
        )
      },
      if (!is.null(r$zones)) {
        part(
          "Zones.",
          sprintf("Bounded by the intensity domains (%s).", cite("Jamnick et al., 2020", "10.1007/s40279-020-01322-8")),
          "Heart rate: of the ramp at the moment of the threshold, not at its constant work rate",
          sprintf("(%s).", cite("Caen et al., 2021", "10.1007/s00421-021-04620-9"))
        )
      },
      part(
        "Indices.",
        "OUES: the slope of VO2 (mL/min) on the logarithm of VE (L/min)",
        sprintf("(%s).", cite("Baba et al., 1996", "10.1016/S0735-1097(96)00412-3")),
        "VE/VCO2 slope: from 10-s averages. Nadir: the lowest mean of three 30-s averages. At the GET: the minute",
        sprintf("after it. Predicted: %s, from ventilation without the dead space of the apparatus.", cite(
          "Sun et al. (2002)", "10.1164/rccm.2202033"
        )),
        if (any(r$indices$index == "O2 pulse")) "O2 pulse: VO2 over heart rate in the 30 s of the highest VO2."
      ),
      part(
        "Report.",
        sprintf(
          "After %s, %s and %s.", cite("ATS/ACCP (2003)", "10.1164/rccm.167.2.211"),
          cite("Radtke et al. (2019)", "10.1183/16000617.0101-2018"),
          cite("Glaab and Taube (2022)", "10.1186/s12931-021-01895-6")
        ),
        if (!is.null(attr(r$data, "outliers_detected"))) "Breaths marked as outliers are left out of every value."
      )
    )
  )
}

#' @rdname report_internals
html_plot <- function(plot, caption, height = 3.5, width = 7) {
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path))
  untitled <- if (inherits(plot, "patchwork")) {
    patchwork::plot_annotation(title = NULL, subtitle = NULL)
  } else {
    ggplot2::labs(title = NULL, subtitle = NULL)
  }
  ggplot2::ggsave(path, plot + untitled, width = width, height = height, dpi = 200)
  htmltools::tags$figure(
    ## gt embeds the image in the page, so the report stays one file
    htmltools::HTML(gt::local_image(path, height = "auto")),
    if (!is.null(caption)) htmltools::tags$figcaption(gas_html(caption))
  )
}

#' @rdname report_internals
html_table <- function(table, size = 13, compact = FALSE) {
  table <- gt_whippr(table, size = size)
  if (compact) table <- gt::tab_options(table, data_row.padding = gt::px(2), row_group.padding = gt::px(2))
  htmltools::HTML(gt::as_raw_html(table, inline_css = FALSE))
}

## The page of the report, in the look of the report of lactater: one continuous page on screen, ISO B4 pages in print
## (250 x 353 mm), the shape of A4 with room for the figures, which print on A4 at 84%: the text in print is sized so
## that the body stays at 8 pt or more on A4
report_css <- "
:root {
  --ink: #11181f;
  --muted: #5b6672;
  --rule: #d9dde3;
  --navy: #183a53;
}
* { box-sizing: border-box; }
body {
  margin: 0 auto;
  max-width: 960px;
  padding: 0 0 40px;
  background: #fff;
  color: var(--ink);
  font-family: \"IBM Plex Sans\", \"Helvetica Neue\", Arial, sans-serif;
  font-size: 14px;
  line-height: 1.5;
}
main, footer { padding: 0 32px; }
/* sections stack; the table of the zones and the indices, two narrow tables, sit side by side, and each takes the
   whole width when alone or on a phone */
main { display: flex; flex-wrap: wrap; align-items: flex-start; column-gap: 32px; }
main > section { flex: 1 1 100%; min-width: 0; }
main > section.zones { display: contents; }
section.zones > figure { flex: 1 1 100%; min-width: 0; margin-top: 30px; }
section.zones > .zones-table { flex: 3 1 400px; min-width: 0; }
main > section.indices { flex: 2 1 260px; }
/* who was tested and where, on one dark field */
.band {
  padding: 22px 32px 20px;
  background: var(--navy);
  color: #fff;
  -webkit-print-color-adjust: exact;
  print-color-adjust: exact;
}
.band-top {
  display: flex;
  justify-content: space-between;
  align-items: center;
  gap: 16px;
  margin-bottom: 12px;
  font-size: 13px;
  opacity: 0.85;
}
.band-top img { display: block; max-height: 36px; width: auto; }
.band h1 { margin: 0 0 10px; font-size: 28px; font-weight: 600; line-height: 1.2; }
.band dl { display: flex; flex-wrap: wrap; gap: 6px 28px; margin: 0; }
.band dl div { display: flex; flex-direction: column; }
.band dt { font-size: 12px; opacity: 0.7; }
.band dd { margin: 0; font-weight: 600; }
h2 { margin: 30px 0 8px; font-size: 18px; font-weight: 600; line-height: 1.3; }
p { margin: 0 0 10px; }
a { color: inherit; }
.lede { font-size: 15px; }
/* the summary opens with its text, under the band */
.lede:first-child { margin-top: 24px; }
.caption, figcaption { font-size: 13px; color: var(--muted); }
.gt_table + .caption, div + .caption { margin-top: 6px; }
/* the numbers that answer the test, under one rule */
.stats {
  display: grid;
  grid-template-columns: repeat(var(--stats, 4), minmax(0, 1fr));
  gap: 24px;
  margin: 18px 0 4px;
  padding-top: 12px;
  border-top: 1px solid var(--ink);
}
.stat p { margin: 0; }
.stat-label { font-size: 13px; color: var(--muted); }
.stat-value { font-size: 30px; font-weight: 600; line-height: 1.2; font-variant-numeric: tabular-nums; }
.stat-unit { margin-left: 0.3em; font-size: 14px; font-weight: 400; color: var(--muted); }
.stat-detail { font-size: 13px; color: var(--muted); font-variant-numeric: tabular-nums; }
/* a subscript (VO2, HRmax) must not make its line taller than its neighbors */
sub, sup { line-height: 0; }
/* the V with a dot above: fonts that set the dot above the letter in every weight */
.vdot { font-family: Arial, \"Liberation Sans\", \"DejaVu Sans\", sans-serif; }
figure { margin: 18px 0 0; }
figure img { display: block; width: 100%; height: auto !important; }
figcaption { margin-top: 2px; }
/* how the values were computed: small print in two columns, for the record */
.methods-text { columns: 2 280px; column-gap: 32px; font-size: 12px; color: var(--muted); }
.methods-text p { margin-bottom: 6px; }
.methods-text b { margin-right: 0.3em; font-weight: 600; color: var(--ink); }
footer { margin-top: 32px; font-size: 12px; color: var(--muted); }
@media (max-width: 640px) {
  main, footer, .band { padding-left: 16px; padding-right: 16px; }
  .stats { grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 16px; }
}
/* in print, the page number at the foot of every page */
@page {
  size: 250mm 353mm;
  margin: 11mm 13mm 13mm;
  @bottom-right {
    content: counter(page) \" of \" counter(pages);
    font-family: \"IBM Plex Sans\", \"Helvetica Neue\", Arial, sans-serif;
    font-size: 9pt;
    color: #5b6672;
  }
}
@media print {
  body { max-width: none; padding: 0; font-size: 13px; line-height: 1.45; }
  main, footer { padding: 0; }
  main { column-gap: 28px; }
  .band { padding: 16px 22px 14px; }
  .band-top { margin-bottom: 8px; font-size: 12px; }
  .band h1 { font-size: 25px; margin-bottom: 6px; }
  .band dl { gap: 4px 24px; }
  .band dt { font-size: 11px; }
  h2 { margin-top: 16px; margin-bottom: 4px; font-size: 16px; }
  .lede { font-size: 13.5px; }
  .lede:first-child { margin-top: 14px; }
  p { margin-bottom: 5px; }
  .caption, figcaption { font-size: 11.5px; }
  .stats { margin-top: 8px; gap: 20px; padding-top: 8px; }
  .stat-label, .stat-detail, .stat-unit { font-size: 12px; }
  .stat-value { font-size: 27px; }
  figure, section.zones > figure { margin-top: 8px; }
  .methods-text { column-gap: 28px; font-size: 11px; }
  .methods-text p { margin-bottom: 3px; }
  footer { margin-top: 10px; font-size: 11px; }
  .page-break { break-before: page; }
  section.page-break + section > h2:first-child { margin-top: 0; }
  /* a section moves to the next page whole, its heading with its table; one with a chart may break between the
     chart and its table, and the table then moves whole */
  section, figure, .stat, tr, .gt_table { break-inside: avoid; }
  section:has(figure) { break-inside: auto; }
  .gt_table .gt_row, .gt_table .gt_group_heading { padding-top: 2px !important; padding-bottom: 2px !important; }
  h2 { break-after: avoid; }
}
"
