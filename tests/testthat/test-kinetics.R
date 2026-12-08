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
derived <- function(result) stats::setNames(result$model_derived[[1]]$estimate, result$model_derived[[1]]$term)

test_that("phase II is isolated from the slow component in heavy exercise", {
  result <- analyse_heavy(protocol_work_rates = c(20, 200), vo2max = 3600)
  fit <- estimates(result)

  # the end of phase II is found, and the fit stops there
  fit_end <- max(result$data_fitted[[1]]$t)
  expect_gt(fit_end, 100)
  expect_lt(fit_end, 250)
  expect_s3_class(result$fit_window[[1]], "tbl_df")
  expect_named(result$fit_window[[1]], c("end", "tau", "tau_interval", "amplitude", "time_delay", "chi_square"))
  expect_s3_class(autoplot(result, type = "window"), "patchwork")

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
  expect_equal(
    values[["slow_component_reserve_percent"]],
    100 * values[["slow_component"]] / (3600 - fit[["baseline"]] - fit[["Amp"]])
  )
  expect_equal(values[["end_exercise_percent_max"]], 100 * values[["end_exercise_vo2"]] / 3600)
})

test_that("the end of the fit can be set by hand, and a message says what was done", {
  by_hand <- analyse_heavy(fit_transition_length = 120)
  expect_lte(max(by_hand$data_fitted[[1]]$t), 120)
  expect_null(by_hand$fit_window[[1]])
  expect_error(autoplot(by_hand, type = "window"), "not looked for")

  processed <- by_hand$data_processed[[1]]
  expect_message(perform_kinetics(processed, intensity_domain = "heavy"), "Phase II was fitted up to")
  expect_error(perform_kinetics(processed, fit_transition_length = 10), "longer than `fit_phase_1_length`")
  # an end past the data is where the data end
  past <- perform_kinetics(processed, fit_transition_length = 1000, verbose = FALSE)
  expect_equal(attr(past, "kinetics")$fit_end, max(processed$t))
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

  # the whole transition is fitted, so an end given for the fit is not used
  expect_warning(analyse_heavy(fit_model = "bi", fit_transition_length = 120), "whole transition is fitted")
  expect_error(analyse_heavy(fit_model = "bi", fit_transition_length = "nonsense"), "or \"auto\"")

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
  width <- function(result) diff(unlist(result$model_summary[[1]][4, c("conf_low", "conf_high")]))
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
  # the O2 deficit is the area between the level and the data, from the onset to the end of the fit; VO2 is in
  # mL/min, so the deficit is in mL
  processed <- result$data_processed[[1]]
  level <- fit[["baseline"]] + fit[["Amp"]]
  expect_equal(values[["o2_deficit"]], area_under(processed$t, level - processed$VO2, 0, 240))
  expect_equal(result$model_derived[[1]]$unit, c("s", "s", "mL", "mL/min/W"))
  expect_equal(values[["gain"]], fit[["Amp"]] / 130)

  # a simulated rise of 800 mL/min with a mean response time of 35 s: a deficit of 800 x 35 / 60 = 467 mL
  simulated <- vo2_kinetics(
    simulate_vo2(c(360, 360), c(20, 100), noise = 0, drift = 0, seed = 1), "moderate", protocol_onsets = 360,
    protocol_baseline_length = 300, protocol_transition_length = 360, verbose = FALSE
  )
  expect_equal(derived(simulated)[["o2_deficit"]], 800 * 35 / 60, tolerance = 0.02)

  # no slow component in moderate exercise: the search fits the whole transition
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
  expect_equal(fit$conf_high - fit$estimate, stats::qt(0.975, length(time) - 3) * fit$std_error)

  # a time constant that stays flat means no slow component; one that bends upwards marks the end of phase II
  flat <- data.frame(end = seq(60, 300, 10), tau = 30 + rep(c(-0.5, 0.5), length.out = 25))
  expect_true(is.na(phase2_end(flat)))
  bent <- flat
  bent$tau <- bent$tau + pmax(bent$end - 150, 0) * 0.2
  expect_equal(phase2_end(bent), 150, tolerance = 0.1)
  expect_true(is.na(phase2_end(flat[1:6, ])))
})

test_that("phase I can be part of the model", {
  # phase I rises by 400 (time constant 8 s) until phase II starts at 20 s
  time <- seq(2.5, 480, 5)
  response <- 1000 + 400 * (1 - exp(-pmin(time, 20) / 8)) +
    ifelse(time > 20, 1100 * (1 - exp(-(time - 20) / 30)), 0) +
    ifelse(time > 120, 500 * (1 - exp(-(time - 120) / 200)), 0)
  model <- fit_exponential(time, response, baseline = 1000, model = "tri")
  expect_equal(unname(stats::coef(model)), c(400, 8, 1100, 20, 30, 500, 120, 200), tolerance = 0.01)

  result <- analyse_heavy(fit_model = "tri", protocol_work_rates = c(20, 200))
  fit <- estimates(result)
  values <- derived(result)
  expect_named(fit, c("baseline", "Amp_p1", "tau_p1", "Amp", "TD", "tau", "Amp_sc", "TD_sc", "tau_sc"))
  # nothing is left out of the fit
  expect_lt(min(result$data_fitted[[1]]$t[result$data_fitted[[1]]$t > 0]), 5)
  # the rise that phase II is heading to includes the rise of phase I
  expect_equal(
    values[["primary_amplitude"]], fit[["Amp"]] + fit[["Amp_p1"]] * (1 - exp(-fit[["TD"]] / fit[["tau_p1"]]))
  )
  expect_equal(values[["gain"]], values[["primary_amplitude"]] / 180)
  expect_equal(values[["primary_amplitude"]], 1500, tolerance = 0.06)

  # the mean response time weighs phase I and phase II by their amplitudes: 25% x 5 s + 75% x (20 + 25) s = 35 s,
  # and the time to steady state is when 98% of both is covered, 112.8 s
  noise_free <- vo2_kinetics(
    simulate_vo2(c(360, 600), c(20, 200), noise = 0, drift = 0, seed = 1), "heavy", protocol_onsets = 360,
    protocol_baseline_length = 240, protocol_transition_length = 600, fit_model = "tri", verbose = FALSE
  )
  expect_equal(derived(noise_free)[["mean_response_time"]], 35, tolerance = 0.03)
  expect_equal(derived(noise_free)[["time_to_steady_state"]], 112.8, tolerance = 0.03)
})

test_that("the recovery from exercise is analysed", {
  # VO2 falls from 2000 by 1000, with a time delay of 10 s and a time constant of 35 s
  simulate_recovery <- function(slow = 0) {
    set.seed(1)
    time <- cumsum(runif(900, 2, 4))
    time <- time[time <= 1800]
    since <- time - 600
    fall <- ifelse(since > 10, 1000 * (1 - exp(-(since - 10) / 35)) + slow * (1 - exp(-(since - 10) / 400)), 0)
    data <- tibble::tibble(t = time, VO2 = 2000 + slow - fall + rnorm(length(time), 0, 80))
    new_whippr_tibble(data, list(read_data = TRUE, data_status = "raw data", time_column = "t"))
  }
  analyse_recovery <- function(data, ...) {
    vo2_kinetics(
      data, protocol_onsets = 600, protocol_baseline_length = 240, protocol_transient = "off", verbose = FALSE, ...
    )
  }

  result <- analyse_recovery(simulate_recovery(), protocol_transition_length = 600, protocol_work_rates = c(20, 150))
  fit <- estimates(result)
  values <- derived(result)
  expect_equal(fit[["baseline"]], 2000, tolerance = 0.02)
  expect_equal(fit[["Amp"]], -1000, tolerance = 0.03)
  expect_equal(fit[["tau"]], 35, tolerance = 0.15)
  # the whole recovery is fitted, and the values that describe the onset are left out
  expect_gt(max(result$data_fitted[[1]]$t), 590)
  expect_named(values, c("mean_response_time", "time_to_steady_state", "recovery_vo2"))
  expect_equal(values[["recovery_vo2"]], fit[["baseline"]] + fit[["Amp"]])

  # after severe exercise a second exponential that starts with the first: 300, time constant 400 s
  two <- analyse_recovery(
    simulate_recovery(slow = 300), intensity_domain = "severe", protocol_transition_length = 1200, fit_model = "bi"
  )
  fit <- estimates(two)
  expect_named(fit, c("baseline", "Amp", "TD", "tau", "Amp_sc", "tau_sc"))
  expect_equal(fit[["tau"]], 35, tolerance = 0.15)
  expect_equal(fit[["Amp_sc"]], -300, tolerance = 0.15)
  expect_equal(derived(two)[["recovery_vo2"]], 1000, tolerance = 0.03)
  # both exponentials are part of the fall: the mean response time weighs them by their amplitudes, 129 s, and the time
  # to steady state is when the model has covered 98% of the whole fall
  expect_equal(derived(two)[["mean_response_time"]], 10 + (1000 * 35 + 300 * 400) / 1300, tolerance = 0.1)
  covered <- function(t) {
    (predict(two$model[[1]], newdata = data.frame(t = t)) - fit[["baseline"]]) / (fit[["Amp"]] + fit[["Amp_sc"]])
  }
  expect_equal(covered(derived(two)[["time_to_steady_state"]]), 1 - exp(-4), tolerance = 1e-6)

  processed <- result$data_processed[[1]]
  expect_error(perform_kinetics(processed, protocol_transient = "off", fit_model = "tri"), "onset of exercise")
  expect_error(
    perform_kinetics(processed, protocol_transient = "off", fit_transition_length = "auto"), "onset of exercise"
  )
})

test_that("a model without time delay is fitted from the onset", {
  result <- analyse_heavy(fit_transition_length = 150, fit_time_delay = FALSE)
  fit <- estimates(result)

  expect_named(fit, c("baseline", "Amp", "tau"))
  expect_lt(min(result$data_fitted[[1]]$t[result$data_fitted[[1]]$t > 0]), 5)
  expect_equal(derived(result)[["mean_response_time"]], fit[["tau"]])

  # on the example file its time constant is close to the time delay plus the time constant of the model with a delay
  kin <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
  analyse_moderate <- function(...) {
    vo2_kinetics(
      kin,
      protocol_onsets = c(360, 1080, 1800),
      protocol_baseline_length = 360,
      protocol_transition_length = 360,
      cleaning_baseline_fit = c("linear", "exponential", "exponential"),
      verbose = FALSE,
      ...
    )
  }
  with_delay <- estimates(analyse_moderate())
  without_delay <- estimates(analyse_moderate(fit_time_delay = FALSE))
  expect_equal(without_delay[["tau"]], with_delay[["TD"]] + with_delay[["tau"]], tolerance = 0.05)

  processed <- result$data_processed[[1]]
  expect_error(perform_kinetics(processed, fit_model = "bi", fit_time_delay = FALSE), "mono")
  expect_error(
    perform_kinetics(processed, intensity_domain = "heavy", fit_time_delay = FALSE), "time delay in the model"
  )

  constant <- processed
  constant$VO2 <- 1000
  expect_error(perform_kinetics(constant), "same value throughout")
})

test_that("the number of transitions needed follows the noise and the amplitude", {
  plan <- transitions_needed(noise_sd = 100, amplitude = 1000)
  expect_named(plan, c("transitions", "tau_interval", "enough"))
  expect_equal(plan$transitions, 1:10)
  # a simulation of 4 transitions with these values needed 3.8 s
  expect_equal(plan$tau_interval[4], 3.8, tolerance = 0.05)
  expect_equal(plan$enough, plan$tau_interval <= 5)
  expect_equal(min(plan$transitions[plan$enough]), 3)

  # the interval follows the noise relative to the amplitude ...
  expect_equal(transitions_needed(200, 1000)$tau_interval, 2 * plan$tau_interval)
  expect_equal(transitions_needed(100, 500)$tau_interval, 2 * plan$tau_interval)
  # ... and shrinks with the square root of the number of transitions
  expect_equal(plan$tau_interval[4] / plan$tau_interval[1], sqrt(1 / 4), tolerance = 0.02)
  # a slower response gives more data in the transient, but a wider interval in seconds
  expect_gt(transitions_needed(100, 1000, tau = 60)$tau_interval[1], plan$tau_interval[1])

  # an earlier phase II puts more of its rise in phase I, which is left out: with a time delay of 10 s, 4 transitions
  earlier <- transitions_needed(100, 1000, time_delay = 10)
  expect_gt(earlier$tau_interval[1], plan$tau_interval[1])
  expect_equal(min(earlier$transitions[earlier$enough]), 4)

  expect_error(transitions_needed(noise_sd = -1, amplitude = 1000), "positive")
  expect_error(transitions_needed(noise_sd = 100, amplitude = c(1, 2)), "positive")
})

test_that("the two lines that find the end of phase II are drawn in the window plot", {
  flat <- data.frame(end = seq(60, 300, 10), tau = 30 + rep(c(-0.5, 0.5), length.out = 25))
  bent <- flat
  bent$tau <- bent$tau + pmax(bent$end - 150, 0) * 0.2
  hinge <- phase2_hinge(bent)
  expect_equal(hinge$end, phase2_end(bent))
  expect_equal(hinge$level, 30, tolerance = 0.01)
  expect_equal(hinge$slope, 0.2, tolerance = 0.05)
  expect_equal(hinge$last, hinge$level + hinge$slope * (300 - hinge$end))
  expect_null(phase2_hinge(flat[1:6, ]))

  # the level line from the first window to the bend, the rising line from there to the last window
  line <- hinge_line(bent, whippr_colours())$data
  expect_equal(line$x, c(60, hinge$end, 300))
  expect_equal(line$y, c(hinge$level, hinge$level, hinge$last))

  result <- analyse_heavy()
  time_constant <- autoplot(result, type = "window")[[1]]
  fit_end <- attr(result, "kinetics")$fit_end
  labels <- c(sprintf("%.0f s", fit_end), "end of phase II: the level line\nmeets the rising line")
  expect_true(all(labels %in% plot_text(time_constant)))
  is_hinge <- function(layer) identical(names(layer$data), c("x", "y")) && nrow(layer$data) == 3
  expect_equal(Filter(is_hinge, time_constant$layers)[[1]]$data$x[2], fit_end)

  # without a slow component the lines are drawn, and nothing is marked as the end of phase II
  none <- plot_fit_window(cbind(flat, tau_interval = 1, chi_square = 1), max(flat$end))[[1]]
  expect_false(any(grepl("end of phase II", plot_text(none))))
  expect_match(none$labels$subtitle, "no rise of more than 15%")
})

test_that("the plot of the model names VO2 with its symbol, and keeps the slow component label off the data", {
  whole <- autoplot(analyse_heavy(fit_transition_length = 480))[[1]]
  expect_equal(whole$labels$title, gas_label("VO2 kinetics", bold = TRUE))
  expect_equal(whole$labels$y, gas_label("VO2"))

  # fitted to the end, the curve ends among the data: the label goes under the breaths above its text
  label <- Filter(function(layer) any(grepl("^slow component", layer$aes_params$label)), whole$layers)[[1]]
  breaths <- whole$data
  expect_lt(label$data$y, min(breaths$y[breaths$x >= max(breaths$x) - 0.35 * diff(range(breaths$x))]))
})

test_that("transitions in several files give the analysis of one file", {
  kin <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
  analyse <- function(data, onsets, fits = c("linear", "exponential", "exponential")) {
    vo2_kinetics(
      data, "moderate", protocol_onsets = onsets, protocol_baseline_length = 360, protocol_transition_length = 360,
      cleaning_baseline_fit = fits, verbose = FALSE
    )
  }
  # the example file cut after 12 and 24 minutes, each part with its own clock
  cut_file <- function(starts) {
    lapply(seq_along(starts), function(i) {
      part <- kin[kin$t > starts[i] & kin$t <= c(starts, Inf)[i + 1], ]
      part$t <- part$t - starts[i]
      part
    })
  }
  one_file <- analyse(kin, c(360, 1080, 1800))
  three_files <- analyse(cut_file(c(0, 720, 1440)), c(360, 360, 360))
  # the onsets of a file in any order, with the baseline fits in the same order
  two_files <- analyse(cut_file(c(0, 1440)), list(c(1080, 360), 360), c("exponential", "linear", "exponential"))

  for (several in list(three_files, two_files)) {
    expect_equal(several$model_summary[[1]], one_file$model_summary[[1]])
    expect_equal(several$model_derived[[1]], one_file$model_derived[[1]])
    expect_equal(several$data_processed[[1]], one_file$data_processed[[1]], ignore_attr = TRUE)
    expect_equal(several$data_outliers[[1]]$transition, one_file$data_outliers[[1]]$transition)
    expect_equal(several$data_outliers[[1]]$outlier, one_file$data_outliers[[1]]$outlier)
    expect_equal(kinetics_checks(several), kinetics_checks(one_file))
    expect_equal(
      kinetics_transitions(several)[c("transition", "breaths", "tau", "tau_without", "flags")],
      kinetics_transitions(one_file)[c("transition", "breaths", "tau", "tau_without", "flags")]
    )
    expect_s3_class(autoplot(several, type = "outliers"), "patchwork")
    expect_s3_class(autoplot(kinetics_diagnostics(several)), "patchwork")
  }
  # each transition with its file and its onset in the time of that file
  expect_named(kinetics_transitions(one_file)[1:2], c("transition", "onset"))
  expect_equal(kinetics_transitions(three_files)$file, 1:3)
  expect_equal(kinetics_transitions(three_files)$onset, c(360, 360, 360))
  expect_equal(kinetics_transitions(two_files)$file, c(1, 1, 2))
  expect_equal(kinetics_transitions(two_files)$onset, c(360, 1080, 360))

  # the steps one by one take the files too
  outliers <- detect_outliers(
    cut_file(c(0, 720, 1440)), test_type = "kinetics", protocol_onsets = c(360, 360, 360),
    protocol_baseline_length = 360, protocol_transition_length = 360, verbose = FALSE
  )
  expect_equal(unique(outliers$transition), paste("transition", 1:3))
  expect_equal(attr(outliers, "time_column"), "t")

  expect_error(analyse(cut_file(c(0, 720, 1440)), c(360, 1080)), "one onset per file")
  expect_error(analyse(cut_file(c(0, 720, 1440)), list(360, 360, "360")), "one onset per file")
  expect_error(analyse(cut_file(c(0, 720, 1440)), c(360, 3000, 360)), "onset at 3000 s of file 2")
  expect_error(analyse(list(kin, mtcars), c(360, 360)), "read_data")
  expect_error(analyse(list(), 360), "read_data")
})
