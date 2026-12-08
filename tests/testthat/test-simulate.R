test_that("the simulated response follows the model", {
  sim <- simulate_vo2(
    duration = c(360, 360), work_rate = c(20, 100), tau = 30, phase1_fraction = 0, noise = 0, seed = 1
  )
  expect_s3_class(sim, "whippr")
  expect_named(sim, c("t", "work_rate", "VO2", "VO2_noise_free"))
  expect_equal(attr(sim, "time_column"), "t")

  # baseline at the VO2 of cycling at 0 W plus the moderate gain
  unloaded <- 5.89 * 70 + 140
  expect_equal(sim$VO2_noise_free[sim$t < 360], rep(unloaded + 10 * 20, sum(sim$t < 360)), tolerance = 1e-3)
  # without phase I: flat until the time delay, then 1 - 1/e of the amplitude one time constant later
  expect_true(all(abs(sim$VO2_noise_free[sim$t > 360 & sim$t < 379] - (unloaded + 200)) < 1e-6))
  near <- which.min(abs(sim$t - (360 + 20 + 30)))
  expected <- unloaded + 200 + 800 * (1 - exp(-(sim$t[near] - 380) / 30))
  expect_equal(sim$VO2_noise_free[near], expected, tolerance = 0.01)
  # the step happens at 360 s, not halfway along a line
  expect_equal(sim$work_rate[sim$t > 361][1], 100)
})

test_that("phase I lifts VO2 in the first 20 s of a step, and phase II follows", {
  sim <- simulate_vo2(duration = c(360, 360), work_rate = c(20, 100), tau = 30, noise = 0, seed = 1)
  base <- 5.89 * 70 + 140 + 10 * 20
  # 25% of the 800 mL/min rise comes at once, with a time constant of 5 s
  early <- sim[sim$t > 365 & sim$t < 380, ]
  expect_equal(early$VO2_noise_free, base + 200 * (1 - exp(-(early$t - 360) / 5)), tolerance = 0.005)
  expect_gt(sim$VO2_noise_free[sim$t > 370][1], base + 150)
  # the other 75% after the time delay of 20 s, with the time constant
  late <- sim[sim$t > 400 & sim$t < 600, ]
  expect_equal(late$VO2_noise_free, base + 200 + 600 * (1 - exp(-(late$t - 380) / 30)), tolerance = 0.005)
  expect_equal(attr(sim, "simulation")$phase1_fraction, 0.25)
})

test_that("a slow component appears above the threshold, and VO2 stops at VO2max above the severe boundary", {
  heavy <- simulate_vo2(1200, 200, noise = 0)
  end <- utils::tail(heavy$VO2_noise_free, 1)
  expect_equal(end, 5.89 * 70 + 140 + 10 * 200 + 4.2 * 50, tolerance = 0.01)

  severe <- suppressMessages(simulate_vo2(1200, 260, noise = 0))
  expect_equal(max(severe$VO2_noise_free), 3500)
})

test_that("above the critical power, exhaustion comes when W' is spent", {
  # at a constant work rate, after W' / (work rate - critical power): 20000 / (300 - 220) = 250 s
  expect_message(
    bout <- simulate_vo2(c(300, 3600, 600), c(20, 300, 20), noise = 0),
    "Exhaustion at 550 s, at 300 W: .* W' \\(20 kJ\\). The simulation goes on"
  )
  truth <- attr(bout, "simulation")
  expect_equal(truth$exhaustion, data.frame(time = 550, work_rate = 300))
  expect_equal(truth$w_prime, 20)
  # the bout ends there, and the 10 min of recovery follow
  expect_equal(truth$protocol$time, c(0, 300, 300, 550, 550, 1150))
  expect_equal(rle(bout$work_rate)$values, c(20, 300, 20))
  expect_gt(max(bout$t), 1145)
  expect_equal(max(bout$VO2_noise_free), 3500)
  # another W' and another critical power: 15000 / (300 - 250) = 300 s, and nothing follows
  expect_message(other <- simulate_vo2(3600, 300, work_rate_cp = 250, w_prime = 15, noise = 0), "ends there")
  expect_equal(attr(other, "simulation")$exhaustion$time, 300)
  expect_lte(max(other$t), 300)

  # a ramp from 0 W ends at CP / slope + sqrt(2 W' / slope), with the slope in W/s (Jones et al., 2010, equation 10)
  slope <- 30 / 60
  ramp <- suppressMessages(simulate_vo2(1800, 0, 900, noise = 0))
  end <- 220 / slope + sqrt(2 * 20000 / slope)
  expect_lt(abs(attr(ramp, "simulation")$exhaustion$time - end), 1)
  expect_lt(abs(attr(ramp, "simulation")$exhaustion$work_rate - slope * end), 0.5)
  expect_equal(max(ramp$VO2_noise_free), 3500)
})

test_that("there is no exhaustion without the drift at or below the critical power, or without a limit to W'", {
  expect_no_message(heavy <- simulate_vo2(10800, 220, drift = 0, noise = 0))
  expect_equal(nrow(attr(heavy, "simulation")$exhaustion), 0)
  expect_gt(max(heavy$t), 10795)
  expect_no_message(endless <- simulate_vo2(3600, 300, w_prime = Inf, noise = 0))
  expect_gt(max(endless$t), 3595)
  # 150 s at 350 W use 19.5 of the 20 kJ
  expect_no_message(simulate_vo2(c(300, 150), c(20, 350), noise = 0))
  expect_error(simulate_vo2(600, 300, w_prime = -1), "one positive number, in kJ")
})

test_that("work below the critical power restores W', and a block above it is skipped after exhaustion", {
  # 200 s at 300 W use 16 of the 20 kJ, 30 s at 120 W give back 3: the 7 kJ left last 87.5 s at 300 W
  restored <- suppressMessages(simulate_vo2(c(200, 30, 600), c(300, 120, 300), noise = 0))
  expect_equal(attr(restored, "simulation")$exhaustion$time, 200 + 30 + 88)
  # W' is never restored beyond its size: after 10 min at 20 W, 300 W last 250 s again
  full <- suppressMessages(simulate_vo2(c(100, 600, 3600), c(300, 20, 300), noise = 0))
  expect_equal(attr(full, "simulation")$exhaustion$time, 100 + 600 + 250)
  # after exhaustion the simulation moves on to the next block at or below the critical power
  expect_message(skipped <- simulate_vo2(c(3600, 300, 300), c(300, 260, 100), noise = 0), "goes on with the next block")
  expect_equal(rle(skipped$work_rate)$values, c(300, 100))
  expect_equal(attr(skipped, "simulation")$protocol$time, c(0, 250, 250, 550))
})

test_that("the lag of a ramp is the mean response time of the two phases", {
  ramp <- simulate_vo2(600, 0, work_rate_end = 100, tau = 30, noise = 0)
  late <- ramp$t > 200
  ## VO2 equals the steady state of the work rate 0.25 * 5 + 0.75 * (20 + 30) = 38.75 s earlier
  lagged <- 5.89 * 70 + 140 + 10 * (ramp$t[late] - 38.75) / 6
  expect_equal(ramp$VO2_noise_free[late], lagged, tolerance = 0.002)
})

test_that("VO2 drifts up in long exercise, and the drift stays in recovery", {
  long <- simulate_vo2(c(300, 7200, 1800), c(20, 100, 20), noise = 0)
  at <- function(s) long$VO2_noise_free[which.min(abs(long$t - s))]
  # nothing before 20 min, then 2% per hour at 100 W
  expect_equal(at(1150), 5.89 * 70 + 140 + 1000, tolerance = 1e-4)
  expect_equal(at(4800) / at(1200) - 1, 0.02, tolerance = 0.01)
  expect_equal(at(7400) / at(1200) - 1, 0.02 * 6200 / 3600, tolerance = 0.01)
  # the recovery settles above the VO2 of 20 W at the start
  expect_gt(at(9300), 1.03 * (5.89 * 70 + 140 + 200))
  # `drift = 0` switches it off
  flat <- simulate_vo2(c(300, 7200), c(20, 100), drift = 0, noise = 0)
  expect_equal(utils::tail(flat$VO2_noise_free, 1), 5.89 * 70 + 140 + 1000, tolerance = 1e-4)
})

test_that("the drift ends the exercise close to the critical power, but not in the moderate domain", {
  # 219 W, just below the critical power, after 5 min at 20 W: exhaustion within the 20 to 67 min of Black et al.
  # (2017), and the recovery that follows is done
  expect_message(
    bout <- simulate_vo2(c(300, 36000, 600), c(20, 219, 20), noise = 0),
    "at 219 W: with the drift of long exercise, VO2 reached VO2max \\(3500 mL/min\\). The simulation goes on"
  )
  end <- attr(bout, "simulation")$exhaustion
  expect_equal(nrow(end), 1)
  expect_gt(end$time - 300, 20 * 60)
  expect_lt(end$time - 300, 67 * 60)
  expect_equal(max(bout$VO2_noise_free), 3500, tolerance = 1e-3)
  expect_equal(rle(bout$work_rate)$values, c(20, 219, 20))
  expect_gt(max(bout$t), end$time + 590)
  # lower in the heavy domain it lasts longer
  expect_message(lower <- simulate_vo2(c(300, 36000), c(20, 200), noise = 0), "The simulation ends there")
  expect_gt(attr(lower, "simulation")$exhaustion$time, 2 * end$time)

  # 4 h at 100 W go on to the end
  expect_no_message(moderate <- simulate_vo2(c(300, 14400), c(20, 100), noise = 0))
  expect_equal(nrow(attr(moderate, "simulation")$exhaustion), 0)
  expect_gt(max(moderate$t), 14695)
})

test_that("intervals and recoveries follow the blocks", {
  intervals <- simulate_vo2(duration = c(300, rep(60, 4)), work_rate = c(50, 300, 50, 300, 50), noise = 0)
  expect_equal(rle(intervals$work_rate)$values, c(50, 300, 50, 300, 50))
  ## VO2 falls in each minute of rest and rises in each minute of work
  in_block <- findInterval(intervals$t, c(0, 300, 360, 420, 480))
  last <- tapply(intervals$VO2_noise_free, in_block, utils::tail, 1)
  expect_true(all(diff(last[2:5]) * c(-1, 1, -1) > 0))
})

test_that("the same seed gives the same breaths, and bad blocks a clear error", {
  expect_equal(simulate_vo2(300, 0, 100, seed = 3)$VO2, simulate_vo2(300, 0, 100, seed = 3)$VO2)
  expect_error(simulate_vo2(c(300, 300), 100), "one `work_rate`")
  expect_error(simulate_vo2(c(300, 0), c(100, 200)), "longer than 0 s")
  expect_error(simulate_vo2(300, 100, phase1_fraction = 1.5), "from 0 to 1")
  expect_error(simulate_vo2(300, 100, drift = -1), "0 or more")
})
