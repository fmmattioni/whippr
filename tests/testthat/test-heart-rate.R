test_that("the line through steady stages is found and used within its range", {
  stages <- data.frame(HR = c(90, 110, 130, 150), VO2 = 500 + 15 * c(90, 110, 130, 150))
  expect_message(res <- vo2_from_heart_rate(stages, c(100, 140)), "VO2 = 500 \\+ 15 x heart rate")
  expect_named(res, c("heart_rate", "vo2_estimated", "extrapolated"))
  expect_equal(res$vo2_estimated, c(2000, 2600))
  expect_false(any(res$extrapolated))
  line <- attr(res, "calibration")
  expect_equal(c(line$intercept, line$slope, line$r), c(500, 15, 1))
  expect_equal(c(line$heart_rate_min, line$heart_rate_max, line$n_stages), c(90, 150, 4))
})

test_that("the end of each completed step of a step test calibrates the line", {
  # VO2 is 0.6 + 0.3 * step L/min and HR 80 + 12 * step beats/min, so VO2 = -1.4 + 0.025 * HR
  step_test <- simulate_fatmax()
  res <- vo2_from_heart_rate(step_test, 140, verbose = FALSE)
  line <- attr(res, "calibration")
  expect_equal(c(line$intercept, line$slope), c(-1.4, 0.025))
  expect_equal(c(line$heart_rate_min, line$heart_rate_max, line$n_stages), c(92, 188, 9))
  expect_equal(res$vo2_estimated, 2.1)
  expect_equal(attr(res, "units"), c(vo2_estimated = "L/min"))

  # the breaths flagged as outliers are left out, and a flag that is missing counts as kept
  step_test$outlier <- FALSE
  step_test$outlier[c(5, 200)] <- NA
  step_test$VO2[201] <- 10
  step_test$outlier[201] <- TRUE
  expect_equal(attr(vo2_from_heart_rate(step_test, 140, verbose = FALSE), "calibration"), line)

  # a heart rate of 0, when the signal was lost, is left out
  step_test$HR[seq(1, nrow(step_test), by = 10)] <- 0
  expect_equal(attr(vo2_from_heart_rate(step_test, 140, verbose = FALSE), "calibration"), line)
})

test_that("heart rates outside the stages are extrapolated with a warning, and a session keeps its columns", {
  stages <- data.frame(HR = c(90, 110, 130, 150), VO2 = c(1, 1.5, 2, 2.5))
  session <- data.frame(t = 1:5, HR = c(80, 100, NA, 120, 160))
  expect_warning(res <- vo2_from_heart_rate(stages, session, verbose = FALSE), "2 of 4 heart rates")
  expect_named(res, c("t", "HR", "vo2_estimated", "extrapolated"))
  expect_equal(res$extrapolated, c(TRUE, FALSE, NA, FALSE, TRUE))
  expect_equal(res$vo2_estimated, c(0.75, 1.25, NA, 1.75, 2.75))
  plot <- autoplot(res)
  expect_s3_class(plot, "ggplot")
  # VO2 is written with its symbol, and the dashed part is explained when there is one
  expect_equal(plot$labels$y, gas_label("VO2"))
  expect_equal(plot$labels$subtitle, gas_label("VO2 = -1.25 + 0.025 x heart rate, r = 1.000, from 4 stages"))
  expect_equal(plot$labels$caption, "Dashed: heart rates outside the stages")
})

test_that("a calibration needs three steady stages and the columns it is told about", {
  expect_error(vo2_from_heart_rate(data.frame(HR = c(90, 120), VO2 = c(1, 2)), 100), "at least three stages")
  expect_error(vo2_from_heart_rate(data.frame(HR = c(90, 90, 120), VO2 = 1:3), 100), "different heart rates")
  expect_error(vo2_from_heart_rate(data.frame(HR = 1:3), 100), "VO2 does not exist")
  # breaths of a ramp test, or of a file that is not a step test, are not steady stages
  ramp <- structure(data.frame(HR = 1:3, VO2 = 1:3), normalized = TRUE, incremental_type = "ramp")
  expect_error(vo2_from_heart_rate(ramp, 100), "steady stages")
  expect_error(vo2_from_heart_rate(structure(data.frame(HR = 1:3, VO2 = 1:3), read_data = TRUE), 100), "steady stages")
  stages <- data.frame(HR = c(90, 110, 130), VO2 = 1:3)
  expect_error(vo2_from_heart_rate(stages, data.frame(pulse = 100)), "HR does not exist in `heart_rate`")
})
