simulated_ramp <- function() {
  ## a ramp of 25 W/min after 4 minutes at 20 W; the gas exchange threshold is at 150 W, the lag is
  ## 0.25 x 5 + 0.75 x (20 + 25) = 35 s (phase I, then phase II)
  sim <- simulate_vo2(c(240, 840), c(20, 20), c(20, 370), noise = 0, seed = 1)
  incremental_normalize(
    sim, incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25
  )
}

test_that("the zones of a simulated ramp put the gas exchange threshold at its constant work rate", {
  ramp <- simulated_ramp()
  vo2_get <- 5.89 * 70 + 140 + 10 * 150
  zones <- incremental_zones(ramp, vo2_get = vo2_get, vo2_rcp = 2900, mrt = 35, heart_rate_column = NULL,
                             verbose = FALSE)
  expect_s3_class(zones, "whippr_zones")
  expect_equal(zones$domain, c("moderate", "heavy", "severe"))
  expect_equal(zones$work_rate_to[1], 150, tolerance = 0.02)
  expect_equal(zones$work_rate_from[-1], zones$work_rate_to[-3])
  expect_true(all(is.na(c(zones$work_rate_from[1], zones$work_rate_to[3], zones$heart_rate_from))))
  expect_equal(zones$vo2_to[1:2], c(vo2_get, 2900))
})

test_that("five zones split the moderate and severe domains as lactater does", {
  ramp <- simulated_ramp()
  vo2_get <- 5.89 * 70 + 140 + 10 * 150
  three <- incremental_zones(ramp, vo2_get, 2900, mrt = 35, heart_rate_column = NULL, verbose = FALSE)
  five <- incremental_zones(ramp, vo2_get, 2900, mrt = 35, model = 5, heart_rate_column = NULL, verbose = FALSE)
  get <- three$work_rate_to[1]
  rcp <- three$work_rate_to[2]
  expect_equal(five$work_rate_to[1:4], c(0.75 * get, get, rcp, (rcp + max(ramp$work_rate)) / 2))
  ## the VO2 of 75% of the threshold's work rate, in a steady state
  expect_equal(five$vo2_to[1], 5.89 * 70 + 140 + 10 * 0.75 * get, tolerance = 0.01)
  expect_true(is.na(five$vo2_to[4]))
})

test_that("the heart rate of the ramp is read at the moment of each threshold", {
  df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
  ramp <- incremental_normalize(
    df, incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25
  )
  zones <- incremental_zones(ramp, vo2_get = 2000, vo2_rcp = 2900, mrt = 35, verbose = FALSE)
  expect_true(all(zones$heart_rate_to[1:2] > 100 & zones$heart_rate_to[1:2] < max(df$HR)))
  expect_lt(zones$heart_rate_to[1], zones$heart_rate_to[2])
  expect_s3_class(autoplot(zones), "ggplot")

  expect_error(incremental_zones(ramp, 2900, 2000, mrt = 40), "above `vo2_get`")
  expect_error(incremental_zones(ramp, 2000, 2900, mrt = 35, model = 4), "3 or 5")
})

test_that("the names on the zones stay dark in the night style", {
  zones <- incremental_zones(simulated_ramp(), 5.89 * 70 + 140 + 1500, 2900, mrt = 35, heart_rate_column = NULL,
                             verbose = FALSE)
  old <- options(whippr.style = "night")
  on.exit(options(old))
  plot <- autoplot(zones)
  expect_equal(plot$layers[[2]]$aes_params$colour, whippr_colours("light")[["ink"]])
  # the work rates under the zones are written on the paper, in its ink
  expect_equal(plot$layers[[4]]$aes_params$colour, whippr_colours("night")[["ink"]])
})

test_that("a heart rate column of zeros is a missing heart rate", {
  df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
  df$HR <- 0
  ramp <- incremental_normalize(
    df, incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25, verbose = FALSE
  )
  zones <- incremental_zones(ramp, vo2_get = 2000, vo2_rcp = 2900, mrt = 35, verbose = FALSE)
  expect_true(all(is.na(zones$heart_rate_to)))
})
