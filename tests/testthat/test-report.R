example_ramp <- function() {
  df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
  ramp <- incremental_normalize(
    df, incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25
  )
  detect_outliers(ramp, test_type = "incremental", verbose = FALSE)
}

read_page <- function(file) paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

skip_without_report_packages <- function() {
  skip_if_not_installed("gt")
  skip_if_not_installed("htmltools")
}

test_that("the predicted VO2max is that of Jones et al. (1985)", {
  # 0.046 * 180 - 0.021 * 30 - 4.31 for a man; 0.62 L/min less for a woman
  expect_equal(predicted_vo2max(30, "male", 180), 3.34)
  expect_equal(predicted_vo2max(30, "female", 180), 3.34 - 0.62)
  expect_equal(predicted_vo2max(30, "Male", 180), 3.34)
  expect_error(predicted_vo2max(30, "other", 180))
})

test_that("the symbols of gas exchange are written in HTML, and what the text holds is escaped", {
  skip_without_report_packages()
  dotted <- "<span class=\"vdot\">V\u0307</span>"
  expect_equal(as.character(gas_html("VO2 (mL/min)")), paste0(dotted, "O<sub>2</sub> (mL/min)"))
  expect_equal(as.character(gas_html("VE/VCO2")), paste0(dotted, "<sub>E</sub>/", dotted, "CO<sub>2</sub>"))
  expect_equal(as.character(gas_html("% of VO2max")), paste0("% of ", dotted, "O<sub>2max</sub>"))
  expect_equal(as.character(gas_html("PETCO2 and O2 pulse")), "P<sub>ET</sub>CO<sub>2</sub> and O<sub>2</sub> pulse")
  expect_equal(as.character(gas_html("< 100 <b>W</b>")), "&lt; 100 &lt;b&gt;W&lt;/b&gt;")
  # a reference: to its DOI, or to its address
  expect_equal(as.character(gas_html("([[A, 2020|10.1/x]])")), "(<a href=\"https://doi.org/10.1/x\">A, 2020</a>)")
  expect_equal(as.character(gas_html("[[B|https://b.org/1]]")), "<a href=\"https://b.org/1\">B</a>")
})

test_that("gt_whippr styles a gt table, with text that takes the color of the page", {
  skip_if_not_installed("gt")
  table <- gt_whippr(gt::gt(head(friend_reference)), size = 12)
  expect_s3_class(table, "gt_tbl")
  options <- table[["_options"]]
  value <- function(parameter) options$value[[match(parameter, options$parameter)]]
  expect_equal(value("table_font_size"), "12px")
  expect_equal(value("table_width"), "100%")
  expect_match(value("table_font_names")[1], "IBM Plex Sans")
  html <- as.character(gt::as_raw_html(table, inline_css = FALSE))
  # no fixed ink: the color is handed back to the page, and the rule under the labels follows it
  expect_match(html, ":is(.gt_table, .gt_title", fixed = TRUE)
  expect_match(html, "color: inherit;", fixed = TRUE)
  expect_match(html, "border-bottom-color: currentColor;", fixed = TRUE)
  expect_match(html, "rgba(103, 119, 143, 0.3)", fixed = TRUE)
  # without the web font, the page loads nothing
  old <- options(whippr.web_font = FALSE)
  on.exit(options(old))
  offline <- as.character(gt::as_raw_html(gt_whippr(gt::gt(head(friend_reference))), inline_css = FALSE))
  expect_false(grepl("fonts.googleapis.com", offline, fixed = TRUE))
  expect_true(grepl("fonts.googleapis.com", html, fixed = TRUE))
})

test_that("incremental_report writes one self-contained page with every section and the main values", {
  skip_without_report_packages()
  ramp <- example_ramp()
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file))
  # a report builds without a word to the console
  expect_no_message(out <- incremental_report(
    ramp, file, vo2_get = 2000, vo2_rcp = 2900, age = 30, sex = "male", height = 180, body_mass = 76.7,
    participant = list(name = "Ana <test>", date = "3 November 2026"), notes = "Next test in May.", open = FALSE
  ))
  expect_equal(out, file)
  html <- read_page(file)
  # one document with its own styles and its figures, printed on ISO B4
  expect_equal(lengths(regmatches(html, gregexpr("<html", html))), 1)
  expect_match(html, "<title>Ramp test, Ana &lt;test&gt;</title>", fixed = TRUE)
  expect_match(html, "<h1>Ana &lt;test&gt;</h1>", fixed = TRUE)
  expect_match(html, "size: 250mm 353mm;", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("data:image/png;base64", html))), 5)
  # the sections, in the order of the pages: the numbers first, then the figures behind them
  parts <- c(
    "summary", "vo2max", "zones", "indices", "page-break", "thresholds", "indices-plot", "wasserman", "methods", "text"
  )
  at <- vapply(parts, function(part) regexpr(sprintf("<section class=\"%s\">", part), html, fixed = TRUE)[1], 1)
  expect_true(all(at > 0))
  expect_false(is.unsorted(at))
  # the header: what the data and the call say
  expect_match(html, "240-s baseline at 20 W and a 25-W/min ramp", fixed = TRUE)
  expect_match(html, "<dt>Body mass</dt>", fixed = TRUE)
  # the highest values are those of perform_max()
  peak <- perform_max(ramp, verbose = FALSE)
  expect_false(peak$plateau)
  expect_match(html, sprintf("<p class=\"stat-value\">\n?\\s*%.0f", peak$vo2max_absolute))
  expect_match(html, "O<sub>2peak</sub>, no plateau</h2>", fixed = TRUE)
  expect_match(
    html, sprintf("up to a work rate of %.0f W (%.1f W/kg)", peak$work_rate_peak, peak$work_rate_peak / 76.7),
    fixed = TRUE
  )
  expect_match(html, sprintf("%.1f mL/kg/min", peak$vo2max_absolute / 76.7), fixed = TRUE)
  expect_match(html, sprintf("an RER of %.2f", peak$rer_max), fixed = TRUE)
  # predicted by Jones et al. (1985): 3.34 L/min and 202 - 0.72 * 30 beats/min
  litres <- peak$vo2max_absolute / 1000
  expect_match(
    html, sprintf("%.0f%% of predicted, z = %+.1f", 100 * litres / 3.34, (litres - 3.34) / 0.458), fixed = TRUE
  )
  expect_match(html, sprintf("(%.0f%% of predicted)", 100 * peak$heart_rate_max / (202 - 0.72 * 30)), fixed = TRUE)
  # the thresholds with the constant work rates of incremental_work_rate()
  mrt <- incremental_mrt(ramp, vo2_get = 2000)
  rates <- incremental_work_rate(ramp, c(GET = 2000, RCP = 2900), mrt, 2000, vo2_rcp = 2900, verbose = FALSE)
  expect_match(html, sprintf("%.0f W constant", rates$work_rate[1]), fixed = TRUE)
  expect_match(html, sprintf("%.0f W constant", rates$work_rate[2]), fixed = TRUE)
  expect_match(html, sprintf(
    "reached at %.0f and %.0f W on the ramp, and belong to constant work rates of %.0f and %.0f W",
    rates$ramp_work_rate[1], rates$ramp_work_rate[2], rates$work_rate[1], rates$work_rate[2]
  ), fixed = TRUE)
  expect_match(html, sprintf("mean response time, %.0f s here", mrt$mrt), fixed = TRUE)
  # the zones and the indices
  zones <- incremental_zones(ramp, 2000, 2900, mrt, model = 5, verbose = FALSE)
  expect_match(html, "Five training zones", fixed = TRUE)
  expect_match(html, sprintf("%.0f\u2013%.0f", zones$work_rate_from[3], zones$work_rate_to[3]), fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr(">(Moderate|Heavy|Severe)<", html))), 3)
  indices <- incremental_indices(ramp, vo2_rcp = 2900, age = 30, sex = "male", height = 180)
  slope <- indices[indices$index == "VE/VCO2 slope, up to the RCP", ]
  expect_match(html, sprintf(">%.1f</td>", slope$value))
  expect_match(html, sprintf(">%.1f</td>", slope$predicted))
  # the methods name their sources, and the symbols are written with the dot
  expect_match(html, "https://doi.org/10.1007/s00421-019-04267-7", fixed = TRUE)
  expect_match(html, "Jones et al., 1985", fixed = TRUE)
  expect_match(html, "<span class=\"vdot\">V\u0307</span>O<sub>2</sub>", fixed = TRUE)
  text <- gsub("(?s)<img[^>]*>|<style>.*?</style>", "", html, perl = TRUE)
  expect_false(grepl("\\b(VO2|VCO2|VE)\\b", text))
  expect_match(html, "<p>Next test in May.</p>", fixed = TRUE)
})

test_that("without thresholds the report shows where to look for them, and leaves the zones out", {
  skip_without_report_packages()
  ramp <- example_ramp()
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file))
  incremental_report(ramp, file, open = FALSE)
  html <- read_page(file)
  expect_match(html, "No threshold was given", fixed = TRUE)
  expect_false(grepl("<section class=\"zones\">", html, fixed = TRUE))
  expect_false(grepl("of predicted", html, fixed = TRUE))
  expect_equal(lengths(regmatches(html, gregexpr("class=\"stat\"", html))), 1)

  # with the gas exchange threshold alone: its constant work rate and heart rate, and no zones
  incremental_report(ramp, file, vo2_get = 2000, open = FALSE)
  html <- read_page(file)
  expect_match(html, "The threshold was reached at", fixed = TRUE)
  beats <- incremental_zones(ramp, 2000, 2900, mrt = incremental_mrt(ramp, vo2_get = 2000), verbose = FALSE)
  expect_match(html, sprintf("%.0f beats/min", beats$heart_rate_to[1]), fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("class=\"stat\"", html))), 2)
  expect_false(grepl("<section class=\"zones\">", html, fixed = TRUE))
  expect_error(cpet_start(ramp, vo2_rcp = 2900), "needs `vo2_get`")
})

test_that("a report can be built step by step, with the sections in any order", {
  skip_without_report_packages()
  ramp <- example_ramp()
  logo <- tempfile(fileext = ".png")
  grDevices::png(logo, 120, 120)
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  grDevices::dev.off()
  start <- cpet_start(ramp, vo2_get = 2000, vo2_rcp = 2900, mrt = 40)
  expect_s3_class(start, "whippr_report")
  expect_output(print.whippr_report(start), "no sections yet")
  report <- start |>
    cpet_zones(model = 3, chart = FALSE) |>
    cpet_text("Training plan", c("Two sessions in zone 1.", "One in zone 2.")) |>
    cpet_thresholds() |>
    cpet_header(name = "Ana", sport = "cycling", protocol = "My ramp", lab = "Our lab", logo = logo)
  expect_output(print.whippr_report(report), "zones, text, thresholds")
  file <- cpet_save(report, tempfile(fileext = ".html"), open = FALSE)
  on.exit(unlink(c(file, logo)))
  html <- read_page(file)
  # the header added last still sits on top, with every detail, the lab and the logo
  expect_match(html, "<dt>Sport</dt>", fixed = TRUE)
  expect_match(html, "Our lab", fixed = TRUE)
  expect_match(html, "My ramp", fixed = TRUE)
  expect_false(grepl("25 W/min ramp", html, fixed = TRUE))
  expect_lt(regexpr("<h1>Ana</h1>", html, fixed = TRUE), regexpr("Three training zones", html, fixed = TRUE))
  # the sections in the order they were added
  expect_lt(regexpr("Three training zones", html, fixed = TRUE), regexpr("Training plan", html, fixed = TRUE))
  expect_lt(regexpr("Training plan", html, fixed = TRUE), regexpr("The thresholds, and", html, fixed = TRUE))
  expect_match(html, "One in zone 2.", fixed = TRUE)
  # the logo and the threshold panels: no zones chart, no other figure
  expect_equal(lengths(regmatches(html, gregexpr("data:image/png;base64", html))), 2)
  # the table of the thresholds, and the mean response time that was given
  expect_match(html, "Second threshold (RCP)", fixed = TRUE)
  expect_match(html, "mean response time, 40 s here", fixed = TRUE)
  expect_false(grepl("How the values were computed", html, fixed = TRUE))

  expect_error(cpet_zones(ramp), "cpet_start")
  expect_error(cpet_zones(start, model = 4), "3 or 5")
  expect_error(cpet_zones(cpet_start(ramp)), "needs both thresholds")
  expect_error(cpet_header(start, logo = "nope.png"), "Cannot find the logo")
  step <- ramp
  attr(step, "incremental_type") <- "step"
  expect_error(cpet_start(step), "ramp test")
})

test_that("the report reads the columns it is given, and draws its figures in the light style", {
  skip_without_report_packages()
  ramp <- example_ramp()
  names(ramp)[names(ramp) == "VO2"] <- "VO2abs"
  attr(ramp, "units") <- c(attr(ramp, "units"), VO2abs = "ml/min")
  old <- options(whippr.style = "night")
  on.exit(options(old))
  report <- cpet_start(ramp, vo2_get = 2000, vo2_rcp = 2900, vo2_column = "VO2abs", heart_rate_column = "none")
  expect_equal(getOption("whippr.style"), "night")
  expect_true(is.na(report$peak$heart_rate_max))
  # a heart rate column of zeros (no chest strap) counts as missing
  ramp$HR <- 0
  zero <- cpet_start(ramp, vo2_get = 2000, vo2_rcp = 2900, vo2_column = "VO2abs")
  expect_null(zero$columns$heart_rate)
  expect_true(all(is.na(zero$zones[["5"]]$heart_rate_to)))
  file <- cpet_save(cpet_summary(report), tempfile(fileext = ".html"), open = FALSE)
  on.exit(unlink(file), add = TRUE)
  html <- read_page(file)
  expect_match(html, "mL/min", fixed = TRUE)
  expect_false(grepl("beats/min", html, fixed = TRUE))
})
