test_that("detection of outliers works", {
  path_example <- system.file("example_cosmed.xlsx", package = "whippr")

  df <- read_data(path = path_example)

  ## detect outliers
  data_outliers <- detect_outliers(
    .data = df,
    test_type = "kinetics",
    vo2_column = "VO2",
    cleaning_baseline_fit = c("linear", "exponential", "exponential"),
    protocol_onsets = c(360, 1080, 1800),
    protocol_baseline_length = 360,
    protocol_transition_length = 360,
    verbose = FALSE
  )

  expect_s3_class(
    object = data_outliers,
    class = "whippr"
  )
})

test_that("autoplot draws the data at the step they are in", {
  kin <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
  outliers <- detect_outliers(
    kin, test_type = "kinetics", protocol_onsets = c(360, 1080, 1800), protocol_baseline_length = 360,
    protocol_transition_length = 360, cleaning_baseline_fit = c("linear", "exponential", "exponential"),
    verbose = FALSE
  )
  # one panel per transition, each with its residuals
  plot <- autoplot(outliers)
  expect_s3_class(plot, "patchwork")
  expect_length(plot$patches$plots, 3)
  expect_equal(plot[[1]][[1]]$labels$y, gas_label("VO2 (mL/min)"))
  expect_equal(plot[[1]][[1]]$labels$subtitle, "2 of 238 breaths left out (red), outside the grey band")

  ramp <- incremental_normalize(
    read_data(system.file("ramp_cosmed.xlsx", package = "whippr")), incremental_type = "ramp", has_baseline = TRUE,
    baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20, ramp_increase = 25
  )
  expect_equal(autoplot(ramp)$labels, plot_incremental(ramp)$labels)
  ramp_outliers <- autoplot(detect_outliers(ramp, test_type = "incremental", verbose = FALSE))
  expect_equal(ramp_outliers$labels$title, "Outliers of the incremental test")
  # outliers set by hand have no band: the work rate is drawn
  expect_equal(autoplot(set_outliers(ramp, rows = 1))$labels, plot_incremental(ramp)$labels)

  expect_error(autoplot(kin), "nothing to plot yet")
  expect_error(autoplot(process_data(outliers)), "nothing to plot yet")
})

test_that("a breath without VO2 gets no band and is not an outlier", {
  kin <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
  detect <- function(data) {
    detect_outliers(
      data, test_type = "kinetics", protocol_onsets = c(360, 1080, 1800), protocol_baseline_length = 360,
      protocol_transition_length = 360, cleaning_baseline_fit = c("linear", "exponential", "exponential"),
      verbose = FALSE
    )
  }
  missing <- c(20, which(kin$t > 500)[1], which(kin$t > 900)[1])
  kin$VO2[missing] <- NA
  outliers <- detect(kin)

  expect_false(any(outliers$outlier[missing]))
  expect_true(all(is.na(outliers$pred_low[missing])))
  expect_equal(sum(outliers$outlier), 6)
})

test_that("each transition gets its baseline fit, whatever the order of the onsets", {
  kin <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
  detect <- function(onsets, fits) {
    detect_outliers(
      kin, test_type = "kinetics", protocol_onsets = onsets, protocol_baseline_length = 360,
      protocol_transition_length = 360, cleaning_baseline_fit = fits, verbose = FALSE
    )
  }
  in_order <- detect(c(360, 1080, 1800), c("linear", "exponential", "exponential"))
  reversed <- detect(c(1800, 1080, 360), c("exponential", "exponential", "linear"))
  expect_equal(reversed$fitted, in_order$fitted)
})
