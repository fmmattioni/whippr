test_that("the theme has two styles", {
  light <- theme_whippr()
  expect_s3_class(light, "theme")
  expect_equal(light$plot.background$fill, "#ffffff")
  expect_equal(theme_whippr(style = "classic")$plot.background$fill, "#fefeda")
  expect_null(light$panel.grid$colour)

  withr_style <- function(style, code) {
    old <- options(whippr.style = style)
    on.exit(options(old))
    code
  }
  expect_equal(withr_style("classic", theme_whippr()$plot.background$fill), "#fefeda")
  expect_equal(withr_style("classic", whippr_colours()[["paper"]]), "#fefeda")
  expect_equal(theme_whippr(style = "night")$plot.background$fill, "#0f1720")
  expect_error(theme_whippr(style = "neon"), "should be one of")

  # the colors of the data stay apart in both styles
  expect_equal(
    unname(whippr_colours("light")[c("curve", "second", "accent")]),
    unname(whippr_colours("classic")[c("curve", "second", "accent")])
  )
})

test_that("axis labels carry the unit of the file", {
  expect_equal(axis_label("VO2", "ml/min"), "VO2 (ml/min)")
  expect_equal(axis_label("RER", "---"), "RER")
  expect_equal(axis_label("RER", ""), "RER")
  expect_equal(axis_label("RER", NA), "RER")
})

test_that("labels are drawn with an arrow that stops at the dot", {
  plot <- ggplot2::ggplot(data.frame(x = 1:10, y = 1:10), ggplot2::aes(x, y)) +
    ggplot2::geom_point() +
    label_layers(5, 5, 2, 8, value = "5 s", detail = "the answer", colours = whippr_colours()) +
    theme_whippr()
  expect_true(all(c("5 s", "the answer") %in% plot_text(plot)))

  # the arrow is laid out when the plot is drawn
  file <- tempfile(fileext = ".png")
  grDevices::png(file)
  on.exit({
    grDevices::dev.off()
    unlink(file)
  })
  expect_silent(print(plot))
  pointer <- grid::gTree(from = c(0, 1), to = c(1, 0), bend = 0.2, colour = "black", gap = 2, cl = "whippr_pointer")
  grid::pushViewport(grid::viewport(width = grid::unit(2, "in"), height = grid::unit(2, "in")))
  drawn <- grid::makeContent(pointer)
  expect_s3_class(drawn$children[[1]], "lines")
  # an arrow shorter than the gap is not drawn
  close <- grid::gTree(
    from = c(0, 0), to = c(0.001, 0.001), bend = 0.2, colour = "black", gap = 2, cl = "whippr_pointer"
  )
  expect_length(grid::makeContent(close)$children, 0)
})

test_that("the kinetics plot labels the time constant and the slow component", {
  kin <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
  moderate <- vo2_kinetics(
    kin, "moderate", protocol_onsets = c(360, 1080, 1800), protocol_baseline_length = 360,
    protocol_transition_length = 360, cleaning_baseline_fit = c("linear", "exponential", "exponential"), verbose = FALSE
  )
  response <- autoplot(moderate)[[1]]
  # the tau is written in plotmath, which the pdf() device draws too
  tau <- 'vphantom("()")*""*tau*" 20.1 s"'
  expect_true(all(c(tau, "95% CI 17.0 to 23.1 s\n63% of the response at 33 s") %in% plot_text(response)))
  expect_equal(response$labels$y, gas_label("VO2 (mL/min)"))
  file <- tempfile(fileext = ".pdf")
  grDevices::pdf(file)
  on.exit({
    grDevices::dev.off()
    unlink(file)
  })
  expect_no_warning(print(autoplot(moderate)))
  expect_no_warning(print(autoplot(moderate, type = "derived")))

  heavy <- vo2_kinetics(
    simulate_heavy(c(300, 1500)), "heavy", protocol_onsets = c(300, 1500), protocol_baseline_length = 240,
    protocol_transition_length = 480, verbose = FALSE
  )
  expect_true(any(grepl("^slow component [0-9]+$", plot_text(autoplot(heavy)[[1]]))))
})

test_that("labels get the symbols of gas exchange, and plain labels stay as they are", {
  expect_equal(gas_code("VO2 (mL/min)"), "dot(\"V\")*\"O\"[\"2\"]*\" (mL/min)\"")
  expect_equal(gas_code("VE/VCO2"), "dot(\"V\")[\"E\"]*\"/\"*dot(\"V\")*\"CO\"[\"2\"]")
  expect_true(is.expression(gas_label("PETCO2 (mmHg)")))
  expect_equal(gas_label("Time (s)"), "Time (s)")
  # a word that only holds the letters of a symbol is not one
  expect_equal(gas_label("OVER the test"), "OVER the test")
  expect_equal(gas_label("two\nlines of VO2"), "two\nlines of VO2")
  expect_match(gas_code("VO2max", bold = TRUE), "bold\\(\"V\"\\)")
})

test_that("the night style has the same colors by name as the light one", {
  expect_named(whippr_colours("night"), names(whippr_colours("light")))
  expect_equal(whippr_colours("night")[["paper"]], "#0f1720")
})
