df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
normalize <- function(data = df, ...) {
  incremental_normalize(data, incremental_type = "ramp", baseline_length = 240, ...)
}
ramp <- detect_outliers(
  normalize(work_rate_magic = TRUE, baseline_intensity = 20, ramp_increase = 25),
  test_type = "incremental", verbose = FALSE
)
mrt_of <- function(...) incremental_mrt(ramp, plot = FALSE, ...)

test_that("the two models of the ramp recover a known lag", {
  time <- seq(-180, 400, by = 2)

  # a flat baseline, then a straight rise from 30 s on
  linear <- fit_ramp(time, 900 + 4 * pmax(time - 30, 0), "linear")
  expect_equal(unname(coef(linear)), c(900, 4, 30), tolerance = 1e-6)

  # a first-order response to a ramp, with a time constant of 45 s
  since <- pmax(time, 0)
  exponential <- fit_ramp(time, 900 + 4 * (since - 45 * (1 - exp(-since / 45))), "exponential")
  expect_equal(unname(coef(exponential)), c(900, 4, 45), tolerance = 1e-6)

  expect_error(fit_ramp(1:20, 1:20), "too few breaths before or after")
})

test_that("the mean response time of the example test is the same", {
  linear <- mrt_of(vo2_get = 2000)
  expect_named(linear, c("method", "mrt", "mrt_work_rate", "conf_low", "conf_high", "baseline_vo2", "gain", "fit_end"))
  expect_equal(linear$method, "linear")
  expect_equal(linear$mrt, 57.4584, tolerance = 1e-4)
  # 25 W/min
  expect_equal(linear$mrt_work_rate, linear$mrt * 25 / 60)
  expect_equal(c(linear$conf_low, linear$conf_high), c(42.7144, 72.2024), tolerance = 1e-4)
  expect_equal(linear$baseline_vo2, 886.217, tolerance = 1e-4)
  expect_equal(linear$gain, 9.86332, tolerance = 1e-4)
  # the 30-s average of VO2 reaches 2000 at 318.5 s
  expect_equal(linear$fit_end, 318.5)

  exponential <- mrt_of(method = "exponential")
  expect_equal(exponential$mrt, 81.1549, tolerance = 1e-4)
  expect_equal(exponential$fit_end, 680)

  with_plot <- incremental_mrt(ramp, vo2_get = 2000)
  expect_s3_class(with_plot$plot[[1]], "ggplot")
  expect_equal(with_plot$plot[[1]]$labels$title, "Mean response time of the ramp")
  expect_true(all(c("57 s", "24 W of the ramp\nCI 43 to 72 s") %in% plot_text(with_plot$plot[[1]])))
  expect_equal(with_plot$plot[[1]]$labels$y, gas_label("VO2 (mL/min)"))
})

test_that("the back-extrapolation draws the rise back to the baseline", {
  # a flat baseline, then a straight rise from 30 s on: the line fitted from 120 s on meets the baseline at 30 s
  time <- seq(-180, 400, by = 2)
  # data without noise: R warns that the fit is perfect
  exact <- suppressWarnings(back_extrapolate(time, 900 + 4 * pmax(time - 30, 0), start = 120, level = 0.95))
  expect_equal(c(exact$baseline, exact$slope, exact$mrt), c(900, 4, 30))
  expect_equal(exact$half_width, 0, tolerance = 1e-6)

  back <- mrt_of(method = "extrapolation", vo2_get = 2000)
  expect_equal(back$method, "extrapolation")
  expect_equal(back$mrt, 64.3895, tolerance = 1e-4)
  expect_equal(c(back$conf_low, back$conf_high), c(42.5346, 86.2445), tolerance = 1e-4)

  # by hand: the mean of the last two minutes of baseline, and the line from 120 s to the threshold
  test <- ramp[!ramp$outlier, ]
  baseline <- mean(test$VO2[test$t >= -120 & test$t <= 0])
  line <- coef(lm(VO2 ~ t, test[test$t >= 120 & test$t <= 318.5, ]))
  expect_equal(back$baseline_vo2, baseline)
  expect_equal(back$mrt, (baseline - line[[1]]) / line[[2]])
  expect_equal(back$gain, line[[2]] * 60 / 25)

  # less of the ramp left out
  expect_equal(mrt_of(method = "extrapolation", vo2_get = 2000, fit_start = 60)$mrt, 62.7836, tolerance = 1e-4)
  expect_error(
    mrt_of(method = "extrapolation", vo2_get = 2000, fit_start = 310),
    "too few breaths in the baseline, or between `fit_start` \\(310 s\\)"
  )
  expect_error(back_extrapolate(time, 900 - 4 * pmax(time - 30, 0), 120, 0.95), "does not rise")
  expect_s3_class(incremental_mrt(ramp, method = "extrapolation", vo2_get = 2000)$plot[[1]], "ggplot")
})

test_that("the step method looks the VO2 of the bout up on the ramp", {
  step <- mrt_of(vo2_get = 2000, step_vo2 = 1700, step_work_rate = 90)
  expect_equal(step$method, "step")
  expect_true(is.na(step$conf_low))

  # by hand: the work rate at which the line of the ramp is at 1700, minus the 90 W of the bout
  linear <- mrt_of(vo2_get = 2000)
  time_on_ramp <- linear$mrt + (1700 - linear$baseline_vo2) / (linear$gain * 25 / 60)
  expect_equal(step$mrt_work_rate, 20 + 25 / 60 * time_on_ramp - 90)
  expect_equal(step$mrt, step$mrt_work_rate * 60 / 25)

  # a bout whose VO2 is on the line of the ramp without lag has no lag
  on_the_line <- linear$baseline_vo2 + linear$gain * (100 - 20) - linear$gain * linear$mrt_work_rate
  expect_equal(mrt_of(vo2_get = 2000, step_vo2 = on_the_line, step_work_rate = 100)$mrt, 0, tolerance = 1e-8)

  expect_s3_class(incremental_mrt(ramp, vo2_get = 2000, step_vo2 = 1700, step_work_rate = 90)$plot[[1]], "ggplot")
})

test_that("a simulated lag of 45 s is recovered", {
  simulated <- detect_outliers(
    incremental_normalize(
      simulate_ramp(), "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 50,
      ramp_increase = 30
    ),
    test_type = "incremental", verbose = FALSE
  )
  exponential <- incremental_mrt(simulated, method = "exponential", plot = FALSE)
  expect_equal(exponential$mrt, 45, tolerance = 0.1)
  expect_true(exponential$conf_low < 45 && exponential$conf_high > 45)
  expect_equal(exponential$gain, 10, tolerance = 0.05)

  # steady state at 100 W: 500 + 10 mL/min per watt
  step <- incremental_mrt(simulated, vo2_get = 2200, step_vo2 = 1500, step_work_rate = 100, plot = FALSE)
  expect_equal(step$mrt, 45, tolerance = 0.15)

  back <- incremental_mrt(simulated, method = "extrapolation", vo2_get = 2200, plot = FALSE)
  expect_true(back$conf_low < 45 && back$conf_high > 45)
})

test_that("data without detected outliers are analysed as they are", {
  not_cleaned <- normalize(work_rate_magic = TRUE, baseline_intensity = 20, ramp_increase = 25)
  expect_silent(all_breaths <- incremental_mrt(not_cleaned, vo2_get = 2000, plot = FALSE))
  expect_equal(all_breaths$mrt, 57, tolerance = 0.1)
})

test_that("incremental_mrt says what is missing", {
  expect_error(mrt_of(), "give its VO2 in `vo2_get`")
  expect_error(mrt_of(method = "step", vo2_get = 2000), "`step_vo2`")
  expect_error(
    mrt_of(vo2_get = 2000, step_vo2 = 800, step_work_rate = 90),
    "between the baseline VO2 of the ramp \\(886.2\\) and `vo2_get`"
  )
  expect_error(mrt_of(vo2_get = 5000), "A VO2 of 5000 is not reached during the ramp")
  expect_error(mrt_of(vo2_get = 2000, vo2_column = "VO2max"), "column VO2max does not exist")
  expect_error(incremental_mrt(df, vo2_get = 2000), "for ramp tests")
  expect_error(incremental_mrt(normalize(), vo2_get = 2000), "needs a baseline and a work rate")

  step_test <- incremental_normalize(
    read_data(system.file("step_cortex.xlsx", package = "whippr")), "step", baseline_length = 120,
    work_rate_magic = TRUE, baseline_intensity = 0, step_increase = 25, step_length = 180
  )
  expect_error(incremental_mrt(step_test, vo2_get = 2), "for ramp tests")
})

test_that("VO2 values are translated into constant work rates", {
  linear <- mrt_of(vo2_get = 2000)
  lag <- linear$mrt_work_rate
  res <- incremental_work_rate(ramp, vo2 = c(GET = 2000, RCP = 2900), mrt = linear, vo2_get = 2000)

  expect_named(res, c("name", "vo2", "domain", "ramp_work_rate", "work_rate", "method"))
  expect_equal(res$name, c("GET", "RCP"))
  expect_equal(res$domain, c("moderate", "heavy"))
  expect_equal(res$method, c("shift", "gap"))
  expect_equal(res$ramp_work_rate, c(156.863, 235.371), tolerance = 1e-5)

  # by hand: the two lines of VO2 against the work rate of the ramp
  test <- ramp[ramp$protocol_phase == "ramp" & !ramp$outlier, ]
  below <- coef(lm(VO2 ~ work_rate, test[test$t >= linear$mrt & test$t <= 318.5, ]))
  above <- coef(lm(VO2 ~ work_rate, test[test$t > 318.5, ]))
  at_get <- (2000 - below[[1]]) / below[[2]]
  at_rcp <- (2900 - above[[1]]) / above[[2]]
  expect_equal(res$ramp_work_rate, c(at_get, at_rcp))

  # up to the threshold: the lag is taken off
  expect_equal(res$work_rate[1], at_get - lag)
  # above it: the gap of Caen et al. (2020), with 14.2 mL/min/W
  expect_equal(res$work_rate[2], at_rcp - lag - (at_rcp - at_get) * (14.2 - above[[2]]) / 14.2)
  expect_equal(res$work_rate, c(132.922, 194.385), tolerance = 1e-5)

  # another gain of constant work rate exercise
  lower <- incremental_work_rate(ramp, vo2 = 2900, mrt = linear, vo2_get = 2000, heavy_gain = 12.4)
  expect_equal(lower$work_rate, at_rcp - lag - (at_rcp - at_get) * (12.4 - above[[2]]) / 12.4)
  expect_true(is.na(lower$name))

  # the mean response time only
  expect_message(
    shifted <- incremental_work_rate(ramp, vo2 = c(2000, 2900), mrt = linear, vo2_get = 2000, method = "shift"),
    "too high, by 17 W on average"
  )
  expect_equal(shifted$work_rate, c(at_get, at_rcp) - lag)
  expect_message(incremental_work_rate(ramp, vo2 = 9000, mrt = linear, vo2_get = 2000), "above the highest VO2")
})

test_that("a heavy bout gives the work rates above the threshold", {
  res <- incremental_work_rate(
    ramp, vo2 = c(GET = 2000, bout = 2600, RCP = 2900), mrt = 40, vo2_get = 2000,
    heavy_step_vo2 = 2600, heavy_step_work_rate = 180
  )
  expect_equal(res$method, c("shift", "step", "step"))
  # a number of seconds: 40 s of a 25 W/min ramp
  expect_equal(res$work_rate[1], res$ramp_work_rate[1] - 40 * 25 / 60)
  # the bout itself is on the line
  expect_equal(res$work_rate[2], 180)
  # and the line goes on from the threshold through the bout
  expect_equal(res$work_rate[3], res$work_rate[1] + (2900 - 2000) * (180 - res$work_rate[1]) / (2600 - 2000))

  expect_error(incremental_work_rate(ramp, 2900, mrt = 40, vo2_get = 2000, method = "step"), "`heavy_step_vo2`")
  expect_error(
    incremental_work_rate(ramp, 2900, mrt = 40, vo2_get = 2000, heavy_step_vo2 = 1900, heavy_step_work_rate = 150),
    "above the gas exchange threshold"
  )
  expect_error(incremental_work_rate(ramp, 2900, mrt = "40", vo2_get = 2000), "number of seconds")
  expect_error(incremental_work_rate(ramp, "2900", mrt = 40, vo2_get = 2000), "VO2 values")
})

test_that("VO2 in litres gives the same work rates", {
  litres <- ramp
  litres$VO2 <- litres$VO2 / 1000
  attr(litres, "units")[["VO2"]] <- "l/min"
  expect_true(in_litres(litres, "VO2"))
  expect_false(in_litres(ramp, "VO2"))

  in_ml <- incremental_work_rate(ramp, vo2 = c(2000, 2900), mrt = 40, vo2_get = 2000)
  in_l <- incremental_work_rate(litres, vo2 = c(2, 2.9), mrt = 40, vo2_get = 2)
  expect_equal(in_l$work_rate, in_ml$work_rate)

  # without a unit, the size of the values decides
  attr(litres, "units") <- NULL
  expect_true(in_litres(litres, "VO2"))
})
