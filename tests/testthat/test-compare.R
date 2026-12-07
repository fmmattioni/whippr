## results as vo2_max() gives them, with the columns that are compared
max_result <- function(vo2, relative, peak, averaging = "highest 30 s, rolling") {
  tibble::tibble(vo2max_absolute = vo2, vo2max_relative = relative, work_rate_peak = peak, averaging = averaging)
}
before <- max_result(3000, 40, 300)
after <- max_result(3300, 44, 303)

test_that("each change is set against sqrt(2) typical errors, at the 90% level", {
  res <- incremental_compare(
    before, after, thresholds_before = c(GET = 2000, RCP = 2600), thresholds_after = c(GET = 2100)
  )
  expect_named(res, c(
    "measure", "before", "after", "change", "change_percent", "change_low", "change_high", "cv", "noise", "ratio",
    "verdict"
  ))
  # the noise of VO2max: sqrt(2) * 2.5% of 3000 mL/min; the change is 300 mL/min
  expect_equal(res$noise[1], sqrt(2) * 75)
  expect_equal(res$ratio[1], 300 / (sqrt(2) * 75))
  # the RCP of one test only is left out
  expect_equal(res$measure, c("vo2max_absolute", "vo2max_relative", "work_rate_peak", "GET"))
  expect_equal(res$cv, c(2.5, 2.5, 1.7, 6.8))
  expect_equal(res$change, c(300, 4, 3, 100))
  expect_equal(res$change_percent, c(10, 10, 1, 5))
  # VO2max: 1.645 * sqrt(2) * 2.5% of 3000 mL/min = 174 mL/min each side
  expect_equal(res$change_low[1], 300 - stats::qnorm(0.95) * sqrt(2) * 75)
  expect_equal(res$change_high[1], 300 + stats::qnorm(0.95) * sqrt(2) * 75)
  expect_equal(res$verdict, c("beyond the noise", "beyond the noise", "within the noise", "within the noise"))
})

test_that("cv, swc and level change the interval", {
  # one cv for every measure
  expect_equal(incremental_compare(before, after, cv = 1)$cv, c(1, 1, 1))
  # a named cv replaces the default and adds thresholds without one
  res <- incremental_compare(
    before, after, thresholds_before = c(VT1 = 2000), thresholds_after = c(VT1 = 2100), cv = c(work_rate_peak = 0.3)
  )
  expect_equal(res$cv, c(2.5, 2.5, 0.3, NA))
  expect_equal(res$verdict[3:4], c("beyond the noise", NA))
  # the whole interval must lie beyond the smallest worthwhile change
  expect_equal(incremental_compare(before, after, swc = 5)$verdict[1], "within the noise")
  wide <- incremental_compare(before, after, level = 0.99)
  narrow <- incremental_compare(before, after, level = 0.8)
  expect_gt(wide$change_high[1] - wide$change_low[1], narrow$change_high[1] - narrow$change_low[1])
  # a loss beyond the noise too
  expect_equal(incremental_compare(after, before)$verdict[1], "beyond the noise")
})

test_that("missing values are left out, and different averaging gives a warning", {
  res <- incremental_compare(max_result(3000, NA, 300), after)
  expect_equal(res$measure, c("vo2max_absolute", "work_rate_peak"))
  expect_warning(
    incremental_compare(before, max_result(3300, 44, 303, "highest bin of 30 s")), "averaged differently"
  )
})

test_that("bad inputs give clear errors", {
  expect_error(incremental_compare(before, data.frame(vo2max_absolute = 1)), "result of `vo2_max()`", fixed = TRUE)
  expect_error(incremental_compare(before, after, thresholds_before = c(2000, 2600)), "named numbers")
  expect_error(incremental_compare(before, after, cv = c(2, 3)), "one positive number or a named vector")
  expect_error(incremental_compare(before, after, cv = -1), "one positive number")
  expect_error(incremental_compare(before, after, level = 90), "between 0 and 1")
  expect_error(incremental_compare(before, after, swc = -1), "0 or more")
  expect_warning(incremental_compare(before, after, cv = c(vo2max = 3)), "names no measure found in both tests: vo2max")
})

test_that("it reads the results of vo2_max()", {
  ## a ramp of 25 W/min to exhaustion, which comes at 349 W
  ramp <- function(vo2max, seed) {
    suppressMessages(simulate_vo2(c(240, 1200), c(20, 20), c(20, 520), vo2max = vo2max, seed = seed)) |>
      vo2_max(
        incremental_type = "ramp", has_baseline = TRUE, baseline_length = 240, work_rate_magic = TRUE,
        baseline_intensity = 20, ramp_increase = 25, plot = FALSE, verbose = FALSE
      )
  }
  first <- ramp(3300, 1)
  second <- ramp(3600, 2)
  res <- incremental_compare(first, second)
  expect_equal(res$measure, c("vo2max_absolute", "work_rate_peak"))
  expect_equal(res$before[1], first$vo2max_absolute)
  expect_equal(res$change[1], second$vo2max_absolute - first$vo2max_absolute)
})

test_that("two tests with VO2 in different units are not compared", {
  litres <- tibble::tibble(vo2max_absolute = 3.5, vo2max_relative = 50, work_rate_peak = 300, averaging = "a")
  millilitres <- tibble::tibble(vo2max_absolute = 3520, vo2max_relative = 50, work_rate_peak = 300, averaging = "a")
  expect_error(incremental_compare(litres, millilitres), "different units")
})
