## recovery at 20 W after 10 min of exercise: VO2 heads back to 5.89 * 70 + 140 + 10 * 20
baseline <- 5.89 * 70 + 140 + 10 * 20
recovery_of <- function(work_rate, recovery = 1200, seed = 1, ...) {
  simulate_vo2(duration = c(360, 600, recovery), work_rate = c(20, work_rate, 20), seed = seed, ...)
}
## without phase I and the drift, the recovery is the delayed exponential that the fit assumes, with known parameters
delayed_exponential <- function(work_rate) recovery_of(work_rate, phase1_fraction = 0, time_delay = 15, drift = 0)
## the true EPOC: the area of the response without noise above the baseline, in litres
true_epoc <- function(sim) {
  sum(stats::approx(sim$t, sim$VO2_noise_free - baseline, seq(960.05, max(sim$t), by = 0.1))$y) * 0.1 / 60 / 1000
}

test_that("after moderate exercise, one exponential describes the recovery", {
  moderate <- delayed_exponential(100)
  res <- epoc(moderate, exercise_end = 960, baseline_vo2 = baseline)
  expect_named(res, c(
    "epoc", "recovery_duration", "baseline_vo2", "end_exercise_vo2", "model", "f_p", "recovery_vo2", "time_delay",
    "amplitude_fast", "tau_fast", "volume_fast", "amplitude_slow", "tau_slow", "volume_slow"
  ))
  expect_equal(res$model, "mono")
  expect_gt(res$f_p, 0.05)
  expect_equal(res$epoc, true_epoc(moderate), tolerance = 0.03)
  # the simulation falls by 800 mL/min after 15 s, with a time constant of 25 s
  expect_equal(res$amplitude_fast, 800, tolerance = 0.05)
  expect_equal(res$tau_fast, 25, tolerance = 0.15)
  expect_equal(res$time_delay, 15, tolerance = 0.15)
  expect_equal(res$recovery_vo2, baseline, tolerance = 0.01)
  # the exponential is the whole EPOC: the area under it from the end of exercise
  expect_equal(res$volume_fast, res$amplitude_fast * (res$time_delay + res$tau_fast) / 60 / 1000)
  expect_equal(res$volume_fast, res$epoc, tolerance = 0.1)
  expect_true(is.na(res$volume_slow))
})

test_that("with a negative time delay, the volume is the part of the exponential after the end of exercise", {
  # without a time delay in the simulation, this fit puts VO2 falling 11 s before the end of exercise
  sim <- recovery_of(100, seed = 5, phase1_fraction = 0, time_delay = 0, drift = 0)
  res <- epoc(sim, exercise_end = 960, baseline_vo2 = baseline, verbose = FALSE)
  expect_lt(res$time_delay, 0)
  curve <- function(t) res$amplitude_fast * exp(-(t - res$time_delay) / res$tau_fast)
  expect_equal(res$volume_fast, integrate(curve, 0, Inf)$value / 60 / 1000)
})

test_that("the volumes are in litres and the rates in the unit of the file, and the result says so", {
  moderate <- delayed_exponential(100)
  expect_message(
    res <- epoc(moderate, exercise_end = 960, baseline_vo2 = baseline),
    "EPOC: [0-9.]+ L of O2 in 20.0 min of recovery, above a baseline of 752 mL/min"
  )
  units <- attr(res, "units")
  expect_equal(units[c("epoc", "volume_fast", "volume_slow")], c(epoc = "L", volume_fast = "L", volume_slow = "L"))
  expect_true(all(units[c("baseline_vo2", "end_exercise_vo2", "recovery_vo2", "amplitude_fast")] == "mL/min"))
  expect_true(all(names(units) %in% names(res)))
  # the same file in L/min gives the same EPOC in litres, and the rates in L/min
  litres <- moderate
  litres$VO2 <- litres$VO2 / 1000
  attr(litres, "units")[["VO2"]] <- "L/min"
  in_litres <- epoc(litres, exercise_end = 960, baseline_vo2 = baseline / 1000, verbose = FALSE)
  expect_equal(in_litres$epoc, res$epoc, tolerance = 1e-3)
  expect_equal(in_litres$end_exercise_vo2, res$end_exercise_vo2 / 1000)
  expect_equal(attr(in_litres, "units")[["baseline_vo2"]], "L/min")
  expect_silent(epoc(moderate, exercise_end = 960, baseline_vo2 = baseline, verbose = FALSE))
})

test_that("after heavy exercise, a slow component needs a second exponential", {
  heavy <- delayed_exponential(200)
  res <- epoc(heavy, exercise_end = 960, baseline_vo2 = baseline)
  expect_equal(res$model, "bi")
  expect_lt(res$f_p, 0.05)
  expect_equal(res$epoc, true_epoc(heavy), tolerance = 0.03)
  # the slow component of the simulation falls with a time constant of 170 s, from about 200 mL/min
  expect_gt(res$tau_slow, 100)
  expect_lt(res$tau_slow, 400)
  expect_equal(res$amplitude_fast + res$amplitude_slow, res$end_exercise_vo2 - res$recovery_vo2)
  # the two areas and the gap between the level the fit heads to and the baseline make up the EPOC
  gap <- (res$recovery_vo2 - baseline) * res$recovery_duration / 60 / 1000
  expect_equal(res$volume_fast + res$volume_slow + gap, res$epoc, tolerance = 0.03)
})

test_that("a recording that ends too early says so, and the baseline counts", {
  short <- recovery_of(200, recovery = 120)
  expect_message(epoc(short, exercise_end = 960, baseline_vo2 = baseline), "still above the baseline")
  # a higher baseline takes its area off the EPOC
  sim <- recovery_of(100)
  low <- epoc(sim, 960, baseline)
  high <- epoc(sim, 960, baseline + 60)
  expect_equal(low$epoc - high$epoc, 60 * low$recovery_duration / 60 / 1000)
  # the end of the recovery can be set
  expect_equal(epoc(sim, 960, baseline, recovery_end = 1560)$recovery_duration, 600)
})

test_that("bad inputs give clear errors", {
  sim <- recovery_of(100)
  expect_error(epoc(sim, exercise_end = 0, baseline_vo2 = baseline), "last 30 s of exercise")
  expect_error(epoc(sim, 960, baseline_vo2 = c(1, 2)), "one positive number")
  expect_error(epoc(sim, 960, baseline, vo2_column = "V'O2"), "does not exist")
  expect_error(epoc(sim, 960, baseline, recovery_end = 970), "must come after")
  # the baseline is a rate in the unit of the file
  expect_error(epoc(sim, 960, baseline / 1000), "`baseline_vo2` must be in the unit of `VO2` \\(mL/min\\)")
})

test_that("the plot shows the EPOC", {
  res <- epoc(recovery_of(200), exercise_end = 960, baseline_vo2 = baseline)
  expect_s3_class(res, "whippr_epoc")
  plot <- autoplot(res)
  expect_s3_class(plot, "ggplot")
  expect_true(any(grepl("^EPOC [0-9.]+ L$", plot_text(plot))))
  expect_equal(plot$labels$y, gas_label("VO2 (mL/min)"))
  # the time constants in the label are drawn on the pdf() device too
  file <- tempfile(fileext = ".pdf")
  grDevices::pdf(file)
  on.exit({
    grDevices::dev.off()
    unlink(file)
  })
  expect_no_warning(print(plot))
})

test_that("breaths flagged as outliers are left out of the recovery", {
  heavy <- recovery_of(200)
  clean <- epoc(heavy, exercise_end = 960, baseline_vo2 = baseline)
  wrong <- which(heavy$t > 1000)[seq(5, 50, by = 5)]
  heavy$VO2[wrong] <- heavy$VO2[wrong] + 2000
  heavy$outlier <- seq_len(nrow(heavy)) %in% wrong
  flagged <- epoc(heavy, exercise_end = 960, baseline_vo2 = baseline)
  expect_equal(flagged$epoc, clean$epoc, tolerance = 0.05)
  expect_equal(flagged$model, clean$model)
})

test_that("with phase I in the recovery, the EPOC is still the area above the baseline", {
  for (work_rate in c(100, 200)) {
    sim <- recovery_of(work_rate)
    res <- epoc(sim, exercise_end = 960, baseline_vo2 = baseline, verbose = FALSE)
    expect_equal(res$epoc, true_epoc(sim), tolerance = 0.03)
  }
})
