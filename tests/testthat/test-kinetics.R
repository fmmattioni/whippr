# heavy exercise with a known response: baseline 1000, phase II amplitude 1500, time delay 15 s,
# time constant 30 s, and a slow component of 500 (time constant 200 s) that starts at 120 s
simulate_heavy <- function(onsets, seed = 1, noise = 100) {
  set.seed(seed)
  time <- cumsum(runif(1500, 2, 4))
  time <- time[time <= max(onsets) + 480]
  since <- vapply(time, function(t) { before <- onsets[onsets <= t]; if (length(before)) t - max(before) else Inf }, numeric(1))
  exercising <- since <= 480
  response <- ifelse(exercising & since > 15, 1500 * (1 - exp(-(since - 15) / 30)), 0) +
    ifelse(exercising & since > 120, 500 * (1 - exp(-(since - 120) / 200)), 0)
  data <- tibble::tibble(t = time, VO2 = 1000 + response + rnorm(length(time), 0, noise))
  new_whippr_tibble(data, list(read_data = TRUE, data_status = "raw data", time_column = "t"))
}
heavy <- simulate_heavy(c(300, 1500))
analyse_heavy <- function(...) {
  vo2_kinetics(
    heavy,
    intensity_domain = "heavy",
    protocol_onsets = c(300, 1500),
    protocol_baseline_length = 240,
    protocol_transition_length = 480,
    verbose = FALSE,
    ...
  )
}
estimates <- function(result) stats::setNames(result$model_summary[[1]]$estimate, result$model_summary[[1]]$term)
derived <- function(result) stats::setNames(result$model_derived[[1]]$estimate, result$model_derived[[1]]$value)

test_that("phase II is isolated from the slow component in heavy exercise", {
  result <- analyse_heavy(protocol_work_rates = c(20, 200), vo2_max = 3600)
  fit <- estimates(result)

  # the end of phase II is found, and the fit stops there
  fit_end <- max(result$data_fitted[[1]]$t)
  expect_gt(fit_end, 100)
  expect_lt(fit_end, 250)
  expect_s3_class(result$fit_window[[1]], "tbl_df")
  expect_named(result$fit_window[[1]], c("end", "tau", "tau_interval", "Amp", "TD", "chi_square"))
  expect_s3_class(result$plot_window[[1]], "patchwork")

  # fitting the whole transition would give a time constant of about 69 s
  expect_equal(fit[["tau"]], 30, tolerance = 0.15)
  expect_equal(fit[["Amp"]], 1500, tolerance = 0.06)
  expect_gt(max(result$fit_window[[1]]$tau), 60)

  values <- derived(result)
  expect_named(values, c(
    "mean_response_time", "time_to_steady_state", "gain", "end_exercise_vo2", "slow_component",
    "slow_component_percent", "end_exercise_gain", "slow_component_reserve_percent", "end_exercise_percent_max"
  ))
  expect_equal(values[["mean_response_time"]], fit[["TD"]] + fit[["tau"]])
  expect_equal(values[["time_to_steady_state"]], fit[["TD"]] + 4 * fit[["tau"]])
  expect_equal(values[["gain"]], fit[["Amp"]] / 180)
  expect_equal(values[["slow_component"]], values[["end_exercise_vo2"]] - fit[["baseline"]] - fit[["Amp"]])
  # the slow component is 411 at the end of exercise; it is found, and somewhat underestimated
  expect_gt(values[["slow_component"]], 250)
  expect_lt(values[["slow_component"]], 450)
  expect_equal(values[["slow_component_reserve_percent"]], 100 * values[["slow_component"]] / (3600 - fit[["baseline"]] - fit[["Amp"]]))
  expect_equal(values[["end_exercise_percent_max"]], 100 * values[["end_exercise_vo2"]] / 3600)
})

test_that("the end of the fit can be set by hand, and a message says what was done", {
  by_hand <- analyse_heavy(fit_transition_length = 120)
  expect_lte(max(by_hand$data_fitted[[1]]$t), 120)
  expect_null(by_hand$fit_window[[1]])
  expect_null(by_hand$plot_window[[1]])

  processed <- by_hand$data_processed[[1]]
  expect_message(perform_kinetics(processed, intensity_domain = "heavy"), "Phase II was fitted up to")
  expect_error(perform_kinetics(processed, fit_transition_length = 10), "longer than `fit_phase_1_length`")
  expect_error(perform_kinetics(processed, protocol_work_rates = c(200, 20)), "higher work rate")
})

test_that("a second exponential describes the slow component", {
  result <- analyse_heavy(fit_model = "bi")
  fit <- estimates(result)

  expect_named(fit, c("baseline", "Amp", "TD", "tau", "Amp_sc", "TD_sc", "tau_sc"))
  expect_equal(fit[["tau"]], 30, tolerance = 0.15)
  expect_equal(fit[["TD_sc"]], 120, tolerance = 0.3)
  expect_equal(fit[["Amp_sc"]], 500, tolerance = 0.3)
  # the whole transition is fitted
  expect_gt(max(result$data_fitted[[1]]$t), 470)

  values <- derived(result)
  expect_equal(
    values[["slow_component_model"]],
    fit[["Amp_sc"]] * (1 - exp(-(max(result$data_processed[[1]]$t) - fit[["TD_sc"]]) / fit[["tau_sc"]]))
  )
})

test_that("the breaths of all transitions can be fitted, with a wider interval", {
  bins <- analyse_heavy(fit_transition_length = 150)
  breaths <- analyse_heavy(fit_transition_length = 150, fit_data = "breaths")

  expect_equal(attr(breaths$data_processed[[1]], "fit_data"), "breaths")
  expect_equal(attr(bins$data_processed[[1]], "fit_data"), "bins")
  expect_gt(nrow(breaths$data_fitted[[1]]), nrow(bins$data_fitted[[1]]))
  # the same answer, with less certainty claimed
  expect_equal(estimates(breaths)[["tau"]], estimates(bins)[["tau"]], tolerance = 0.15)
  width <- function(result) diff(unlist(result$model_summary[[1]][4, c("conf.low", "conf.high")]))
  expect_gt(width(breaths), width(bins))
})

test_that("values are derived from a moderate transition", {
  kin <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
  result <- vo2_kinetics(
    kin,
    intensity_domain = "moderate",
    protocol_onsets = c(360, 1080, 1800),
    protocol_baseline_length = 360,
    protocol_transition_length = 360,
    protocol_work_rates = c(20, 150),
    cleaning_baseline_fit = c("linear", "exponential", "exponential"),
    verbose = FALSE
  )
  fit <- estimates(result)
  values <- derived(result)

  expect_named(values, c("mean_response_time", "time_to_steady_state", "o2_deficit", "gain"))
  expect_equal(values[["mean_response_time"]], 33.3406, tolerance = 1e-4)
  expect_equal(values[["time_to_steady_state"]], 93.5224, tolerance = 1e-4)
  # VO2 is in mL/min, so the deficit is in mL
  expect_equal(values[["o2_deficit"]], fit[["Amp"]] * (fit[["TD"]] + fit[["tau"]]) / 60)
  expect_equal(values[["gain"]], fit[["Amp"]] / 130)

  # no slow component in moderate exercise: the search fits the whole transition
  processed <- result$data_processed[[1]]
  expect_message(
    searched <- perform_kinetics(processed, intensity_domain = "moderate", fit_transition_length = "auto"),
    "No slow component was found"
  )
  expect_gt(max(searched$data_fitted[[1]]$t), 350)
})

test_that("the parts of the fitting engine do what they say", {
  time <- seq(20, 480, 5)
  mono <- 1000 + 1500 * (1 - exp(-(time - 15) / 30))
  model <- fit_exponential(time, mono, baseline = 1000)
  expect_equal(unname(stats::coef(model)), c(1500, 15, 30), tolerance = 1e-6)

  bi <- mono + ifelse(time > 120, 500 * (1 - exp(-(time - 120) / 200)), 0)
  model <- fit_exponential(time, bi, baseline = 1000, model = "bi")
  expect_equal(unname(stats::coef(model)), c(1500, 15, 30, 500, 120, 200), tolerance = 0.02)

  # the interval is the estimate plus or minus the t value times the standard error
  noisy <- fit_exponential(time, mono + rep(c(-20, 20), length.out = length(time)), baseline = 1000)
  fit <- fit_summary(noisy, level = 0.95)
  expect_equal(fit$conf.high - fit$estimate, stats::qt(0.975, length(time) - 3) * fit$std.error)

  # a time constant that stays flat means no slow component; one that bends upwards marks the end of phase II
  flat <- data.frame(end = seq(60, 300, 10), tau = 30 + rep(c(-0.5, 0.5), length.out = 25))
  expect_true(is.na(phase2_end(flat)))
  bent <- flat
  bent$tau <- bent$tau + pmax(bent$end - 150, 0) * 0.2
  expect_equal(phase2_end(bent), 150, tolerance = 0.1)
  expect_true(is.na(phase2_end(flat[1:6, ])))
})
