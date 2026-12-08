test_that("each equation gives its value", {
  vo2 <- function(...) acsm_vo2(...)$vo2_relative
  expect_equal(vo2("walking", speed = 80, grade = 0.05), 3.5 + 8 + 7.2)
  expect_equal(vo2("running", speed = 200, grade = 0.1), 3.5 + 40 + 18)
  # 100 W is 612 kg m/min, 10 per kg for 61.2 kg
  expect_equal(vo2("leg_cycling", work_rate = 100, body_mass = 61.2), 7 + 18)
  expect_equal(vo2("arm_cycling", work_rate = 50, body_mass = 61.2), 3.5 + 15)
  expect_equal(vo2("stepping", step_rate = 20, step_height = 0.25), 3.5 + 4 + 1.33 * 1.8 * 5)
})

test_that("the equations match the values printed in the papers", {
  # Latin et al. (2001), table 2: the predictions for benches of 4, 8 and 12 inches, rounded with 2.4 for 1.33 * 1.8
  stepping <- acsm_vo2("stepping", step_rate = rep(c(20, 25), each = 3), step_height = rep(c(4, 8, 12) * 0.0254, 2))
  expect_true(all(abs(stepping$vo2_relative - c(12.4, 17.3, 22.1, 14.6, 20.7, 26.8)) <= 0.1))

  # Hall et al. (2004): 1600 m cost 88 kcal walked at 1.41 m/s and 137 kcal run at 2.82 m/s, with speeds in m/min
  cost <- function(mode, speed) acsm_vo2(mode, speed = speed * 60)$vo2_relative * 1600 / (speed * 60)
  expect_equal(cost("running", 2.82) / cost("walking", 1.41), 137 / 88, tolerance = 0.01)

  # Kokkinos et al. (2018): ACSM - 0.06 * (W * 6.12 / kg) - 3.5 is their equation, 1.74 * (W * 6.12 / kg) + 3.5
  load <- 200 * 6.12 / 80
  acsm <- acsm_vo2("leg_cycling", work_rate = 200, body_mass = 80)$vo2_relative
  expect_equal(acsm - 0.06 * load - 3.5, 1.74 * load + 3.5)
})

test_that("values are vectorised, and body mass gives L/min", {
  res <- acsm_vo2("running", speed = c(150, 200), body_mass = 70)
  expect_named(res, c("speed", "grade", "body_mass", "vo2_relative", "vo2_absolute"))
  expect_equal(res$vo2_relative, c(33.5, 43.5))
  expect_equal(res$vo2_absolute, res$vo2_relative * 70 / 1000)
  expect_named(acsm_vo2("stepping", step_rate = 20, step_height = 0.2), c("step_rate", "step_height", "vo2_relative"))
  # only single values are recycled, not two grades for four speeds
  expect_error(acsm_vo2("walking", speed = c(60, 80, 100, 120), grade = c(0, 0.1)))
})

test_that("missing inputs and a grade in percent give a clear error", {
  expect_error(acsm_vo2("walking"), "needs `speed`")
  expect_error(acsm_vo2("leg_cycling", work_rate = 100), "needs `body_mass`")
  expect_error(acsm_vo2("stepping", step_rate = 20), "needs `step_height`")
  expect_error(acsm_vo2("walking", speed = 80, grade = 5), "fraction")
  # downhill, the grade term would take oxygen off: 80 m/min at -20% would need less than nothing
  expect_error(acsm_vo2("walking", speed = 80, grade = -0.2), "0 or more")
  expect_error(acsm_vo2("running", speed = 160, grade = c(0, -0.05)), "0 or more")
})
