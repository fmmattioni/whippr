## 2.5 min at 350 W after 5 min at 20 W; VO2 at 0 W is 5.89 * 70 + 140 and rises by 10 mL/min per W
unloaded <- 5.89 * 70 + 140
bout <- simulate_vo2(duration = c(300, 150), work_rate = c(20, 350), seed = 1)
exact <- data.frame(work_rate = seq(30, 160, length.out = 10))
exact$VO2 <- unloaded + 10 * exact$work_rate
maod_of <- function(steady = exact, ...) {
  maod(bout, steady, bout_start = 300, bout_end = 450, bout_work_rate = 350, ...)
}
## the true deficit: the demand of 350 W for 150 s minus the area under the response without noise, in litres
true_uptake <- sum(
  stats::approx(bout$t, bout$VO2_noise_free, seq(300.05, 449.95, by = 0.1), rule = 2)$y
) * 0.1 / 60 / 1000
true_maod <- (unloaded + 10 * 350) * 150 / 60 / 1000 - true_uptake

test_that("the line, the demand and the deficit match the simulated response", {
  res <- maod_of(body_mass = 70)
  expect_named(res, c(
    "slope", "intercept", "n_points", "demand", "bout_duration", "accumulated_demand", "accumulated_vo2", "maod",
    "maod_low", "maod_high", "maod_relative"
  ))
  expect_equal(res$slope, 10)
  expect_equal(res$intercept, unloaded)
  expect_equal(res$demand, unloaded + 3500)
  expect_equal(res$accumulated_demand, (unloaded + 3500) * 2.5 / 1000)
  # the breaths scatter around the true response: their area is within 1% of it
  expect_equal(res$accumulated_vo2, true_uptake, tolerance = 0.01)
  expect_equal(res$maod, true_maod, tolerance = 0.03)
  expect_equal(res$maod_relative, 1000 * res$maod / 70)
  # steady states on the line leave no error in it
  expect_equal(res$maod_low, res$maod)
})

test_that("the volumes are in litres and the rates in the unit of the file, and the result says so", {
  expect_message(res <- maod_of(body_mass = 70), "MAOD: [0-9.]+ L of O2 .* a demand of 4,052 mL/min for 150 s")
  units <- attr(res, "units")
  expect_equal(units[["demand"]], "mL/min")
  expect_equal(units[["slope"]], "mL/min/W")
  expect_true(all(units[c("accumulated_demand", "accumulated_vo2", "maod", "maod_low", "maod_high")] == "L"))
  expect_equal(units[["maod_relative"]], "mL/kg")
  expect_true(all(names(units) %in% names(res)))
})

test_that("a resting VO2 fixes the intercept, and the interval holds the true deficit", {
  set.seed(2)
  noisy <- transform(exact, VO2 = VO2 + stats::rnorm(10, 0, 40))
  fixed <- maod_of(noisy, vo2_rest = unloaded)
  expect_equal(fixed$intercept, unloaded)
  expect_equal(fixed$slope, sum(noisy$work_rate * (noisy$VO2 - unloaded)) / sum(noisy$work_rate^2))
  expect_lt(fixed$maod_low, true_maod)
  expect_gt(fixed$maod_high, true_maod)
  # through rest the line is pinned at one end, so its interval at 350 W is narrower (Noordhof et al., 2011)
  free <- maod_of(noisy)
  expect_lt(fixed$maod_high - fixed$maod_low, free$maod_high - free$maod_low)
  expect_true(is.na(free$maod_relative))
})

test_that("few steady states give a warning, and a bout outside 2 to 3 min a message", {
  expect_warning(maod_of(exact[1:5, ]), "fewest for a reliable line")
  expect_message(
    maod(bout, exact, bout_start = 300, bout_end = 400, bout_work_rate = 350), "lasted 100 s"
  )
  expect_no_message(maod_of(), message = "lasted")
  expect_silent(maod_of(verbose = FALSE))
})

test_that("bad inputs give clear errors", {
  expect_error(maod_of(exact["work_rate"]), "columns `work_rate` and `VO2`")
  expect_error(maod_of(exact[1:2, ]), "one steady state more")
  expect_error(maod(bout, exact, 600, 700, 350), "fewer than 3 breaths")
  expect_error(maod(bout, exact, 300, 450, NULL), "one positive number")
  per_kg <- bout
  attr(per_kg, "units")[["VO2"]] <- "mL/min/kg"
  expect_error(maod(per_kg, exact, 300, 450, 350), "is per kg")
  expect_error(maod(data.frame(t = bout$t, VO2 = bout$VO2), exact, 300, 450, 350), "read your data")
  # the VO2 typed by hand must be in the unit of the file
  expect_error(
    maod_of(transform(exact, VO2 = VO2 / 1000)), "`steady_state` must be in the unit of `VO2` \\(mL/min\\)"
  )
  expect_error(maod_of(vo2_rest = unloaded / 1000), "`vo2_rest` must be in the unit of `VO2`")
})

test_that("the plot shows the line and the deficit", {
  res <- maod(bout, exact, bout_start = 300, bout_end = 450, bout_work_rate = 350, body_mass = 70)
  expect_s3_class(res, "whippr_maod")
  expect_s3_class(autoplot(res), "patchwork")
  expect_true(any(grepl("L$", plot_text(autoplot(res)[[2]]))))
})

test_that("breaths flagged as outliers are left out of the bout", {
  spiked <- bout
  wrong <- which(spiked$t > 330 & spiked$t < 420)[c(3, 9, 15)]
  spiked$VO2[wrong] <- spiked$VO2[wrong] + 3000
  spiked$outlier <- seq_len(nrow(spiked)) %in% wrong
  flagged <- maod(spiked, exact, bout_start = 300, bout_end = 450, bout_work_rate = 350)
  expect_equal(flagged$maod, true_maod, tolerance = 0.03)
})
