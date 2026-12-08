kin <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
analyse <- function(
  data = kin, onsets = c(360, 1080, 1800), baseline_fit = c("linear", "exponential", "exponential"), ...
) {
  vo2_kinetics(
    data,
    intensity_domain = "moderate",
    protocol_onsets = onsets,
    protocol_baseline_length = 360,
    protocol_transition_length = 360,
    cleaning_baseline_fit = baseline_fit,
    verbose = FALSE,
    ...
  )
}
analyse_simulated <- function(data, onsets, intensity_domain = "moderate", ...) {
  vo2_kinetics(
    data,
    intensity_domain = intensity_domain,
    protocol_onsets = onsets,
    protocol_baseline_length = 240,
    protocol_transition_length = 480,
    verbose = FALSE,
    ...
  )
}
moderate <- analyse()
heavy <- simulate_heavy(c(300, 1500))
status <- function(checks) stats::setNames(checks$status, checks$check)
flags <- function(result) kinetics_transitions(result)$flags

test_that("the result carries how it was analysed", {
  expect_s3_class(moderate, c("whippr_kinetics", "tbl_df"))
  info <- attr(moderate, "kinetics")
  expect_equal(info$protocol_onsets, c(360, 1080, 1800))
  expect_equal(
    info[c("fit_start", "fit_end", "fit_data", "fit_bin_average")],
    list(fit_start = 20, fit_end = 240, fit_data = "bins", fit_bin_average = 5)
  )

  # every start ended at the solution that is reported
  starts <- attr(moderate$model[[1]], "starts")
  expect_equal(starts$tau, rep(20.0606, 3), tolerance = 1e-4)

  expect_error(kinetics_checks(mtcars), "result of `vo2_kinetics\\(\\)`")
  expect_error(kinetics_transitions(moderate["model"]), "result of `vo2_kinetics\\(\\)`")
})

test_that("the runs test counts runs and knows how many chance gives", {
  # every order of four residuals above and three below the curve
  orders <- utils::combn(7, 4, function(above) {
    signs <- rep(-1, 7)
    signs[above] <- 1
    signs
  })
  runs <- apply(orders, 2, function(signs) 1 + sum(diff(signs) != 0))
  spread <- sqrt(mean((runs - mean(runs))^2))

  test <- runs_test(c(1, 2, -1, -3, 2, 1, -1))
  expect_equal(test$runs, 4)
  expect_equal(test$expected, mean(runs))
  expect_equal(test$p_value, stats::pnorm((4 - mean(runs)) / spread))

  # residuals on the curve are not counted
  expect_equal(runs_test(c(1, 0, 2, -1, -3, 2, 1, -1))$runs, 4)
  # a curve that misses the shape leaves few runs
  expect_lt(runs_test(rep(c(1, -1), each = 15))$p_value, 0.001)
  expect_gt(runs_test(rep(c(1, -1), 15))$p_value, 0.99)
  # nothing to count when every residual is on one side, or there is none
  expect_true(is.na(runs_test(c(1, 2, 3))$p_value))
  expect_true(is.na(runs_test(numeric())$p_value))
  expect_equal(format_p(NA_real_), "no p-value")
})

test_that("the residuals of the breaths are averaged in bins", {
  breaths <- clean_breaths(moderate)
  expect_equal(nrow(breaths), 748)
  expect_false(is.unsorted(breaths$time))

  residuals <- breath_residuals(breaths, moderate$model[[1]], 20, 240, 5)
  expect_equal(sum(residuals$breaths), sum(breaths$time >= 20 & breaths$time <= 240))
  expect_true(all(diff(residuals$time) > 0))
  # one bin, by hand
  in_bin <- breaths$time > 100 & breaths$time <= 105
  by_hand <- mean(breaths$vo2[in_bin] - predict(moderate$model[[1]], newdata = data.frame(t = breaths$time[in_bin])))
  expect_equal(residuals$residual[residuals$time > 100 & residuals$time <= 105], by_hand)

  # the bins of `process_data()`: a breath at 5 s is in the bin from 1 to 5 s
  flat <- stats::lm(vo2 ~ 1, data.frame(vo2 = 0))
  binned <- breath_residuals(data.frame(time = c(1, 5, 6, 10), vo2 = c(1, 1, 3, 3)), flat, 0, 10, 5)
  expect_equal(binned$breaths, c(2, 2))
  expect_equal(binned$residual, c(1, 3))
})

test_that("an analysis without problems passes every check", {
  checks <- kinetics_checks(moderate)
  expect_s3_class(checks, "whippr_checks")
  expect_named(checks, c("check", "status", "details"))
  expect_equal(
    checks$check,
    c(
      "Transitions", "Time constant", "Bins", "Residuals", "Fit window", "Slow component", "Starts",
      "Single transitions"
    )
  )
  expect_true(all(checks$status == "ok"))
  expect_output(print(checks), "8 checks: 8 passed, 0 notes, 0 warnings")
  expect_output(
    print(checks), "Time constant +20.1 s, known to within 3.1 s either way \\(95% interval 17.0 to 23.1 s\\)."
  )
})

test_that("the checks flag what stands out in the analysis", {
  one <- analyse(onsets = 360, baseline_fit = "linear")
  expect_equal(status(kinetics_checks(one))[["Transitions"]], "note")
  expect_equal(kinetics_checks(one)$details[8], "One transition, so there is nothing to compare.")

  # bins shorter than the 2.9 s between breaths
  expect_equal(status(kinetics_checks(analyse(fit_bin_average = 2)))[["Bins"]], "note")
  expect_false("Bins" %in% kinetics_checks(analyse(fit_data = "breaths"))$check)

  short <- status(kinetics_checks(analyse(fit_transition_length = 60)))
  expect_equal(short[c("Time constant", "Fit window")], c("Time constant" = "note", "Fit window" = "note"))

  # no time delay from the onset: the curve cuts through phase I
  expect_equal(status(kinetics_checks(analyse(fit_time_delay = FALSE)))[["Residuals"]], "warning")
})

test_that("a slow component is flagged where it is not expected, and its absence where it is", {
  as_moderate <- kinetics_checks(analyse_simulated(heavy, c(300, 1500), fit_transition_length = 480))
  expect_equal(
    status(as_moderate)[c("Residuals", "Slow component")], c(Residuals = "warning", "Slow component" = "warning")
  )
  expect_match(as_moderate$details[as_moderate$check == "Slow component"], "p < 0.001")

  as_heavy <- kinetics_checks(analyse_simulated(heavy, c(300, 1500), "heavy"))
  expect_equal(status(as_heavy)[["Slow component"]], "ok")
  expect_false("Fit window" %in% as_heavy$check)

  # the example file is moderate exercise
  no_slow_component <- vo2_kinetics(
    kin, "heavy", protocol_onsets = c(360, 1080, 1800), protocol_baseline_length = 360,
    protocol_transition_length = 360, verbose = FALSE
  )
  expect_equal(status(kinetics_checks(no_slow_component))[["Slow component"]], "note")
})

test_that("heavy bouts that follow each other within 60 minutes are flagged", {
  soon <- kinetics_checks(analyse_simulated(heavy, c(300, 1500), "heavy"))
  expect_equal(status(soon)[["Prior exercise"]], "warning")
  expect_match(soon$details[soon$check == "Prior exercise"], "Transition 2 started 12 min after")

  # 47 minutes from the end of the first bout to the start of the second: the response may still differ
  between <- analyse_simulated(simulate_heavy(c(300, 3600)), c(300, 3600), "heavy")
  expect_equal(status(kinetics_checks(between))[["Prior exercise"]], "warning")

  # 62 minutes
  apart <- analyse_simulated(simulate_heavy(c(300, 4500)), c(300, 4500), "heavy")
  expect_equal(status(kinetics_checks(apart))[["Prior exercise"]], "ok")

  expect_false("Prior exercise" %in% kinetics_checks(moderate)$check)
})

test_that("each transition is described, alone and left out", {
  transitions <- kinetics_transitions(moderate)
  expect_named(transitions, c(
    "transition", "onset", "breaths", "outliers", "baseline", "baseline_slope", "noise_sd", "amplitude_to_noise",
    "tau", "tau_interval", "tau_without", "tau_interval_without", "flags"
  ))
  expect_equal(transitions$onset, c(360, 1080, 1800))
  expect_equal(transitions$breaths, c(238, 267, 249))
  expect_equal(transitions$outliers, c(2, 2, 2))
  expect_equal(transitions$tau, c(21.7846, 18.9076, 19.5140), tolerance = 1e-4)
  expect_equal(transitions$tau_without, c(19.2147, 20.6334, 20.3428), tolerance = 1e-4)
  expect_equal(transitions$flags, c("", "", ""))

  # the analysis of the other two, done by hand
  without_first <- analyse(
    kin[kin$t > 720, ], onsets = c(1080, 1800), baseline_fit = c("exponential", "exponential")
  )$model_summary[[1]]
  expect_equal(transitions$tau_without[1], without_first$estimate[4], tolerance = 1e-3)

  # one transition: it is the analysis
  one <- kinetics_transitions(analyse(onsets = 360, baseline_fit = "linear"))
  expect_equal(one$tau, 21.7846, tolerance = 1e-4)
  expect_true(is.na(one$tau_without))
  expect_equal(one$flags, "")
})

test_that("a transition that stands out is flagged", {
  noisy <- kin
  second <- noisy$t > 720 & noisy$t <= 1440
  set.seed(2)
  noisy$VO2[second] <- noisy$VO2[second] + rnorm(sum(second), 0, 400)
  expect_equal(flags(analyse(noisy)), c("", "adds noise", ""))

  shifted <- kin
  baseline_3 <- shifted$t > 1440 & shifted$t <= 1800
  shifted$VO2[baseline_3] <- shifted$VO2[baseline_3] + 400
  expect_equal(flags(analyse(shifted)), c("", "", "has another baseline"))

  drifting <- kin
  baseline_1 <- drifting$t > 240 & drifting$t <= 360
  drifting$VO2[baseline_1] <- drifting$VO2[baseline_1] + 4 * (drifting$t[baseline_1] - 240)
  expect_equal(flags(analyse(drifting)), c("has another baseline, has a drifting baseline", "", ""))

  # a time constant of 80 s in the third transition, 30 s in the others
  onsets <- c(300, 1100, 1900)
  slow <- analyse_simulated(simulate_kinetics(onsets, tau = c(30, 30, 80)), onsets)
  expect_equal(flags(slow), c("", "", "has another time constant"))
  checks <- kinetics_checks(slow)
  expect_equal(status(checks)[["Single transitions"]], "note")
  expect_match(checks$details[checks$check == "Single transitions"], "Transition 3 has another time constant")
})

test_that("one exponential is compared with two", {
  quality <- kinetics_fit_quality(moderate)
  expect_named(quality, c("model", "n_points", "parameters", "residual_sd", "aic", "runs_p", "f", "f_p"))
  expect_equal(quality$model, c("mono", "bi"))
  expect_equal(quality$parameters, c(3, 6))
  # the breaths of the three transitions from 20 s on
  expect_equal(quality$n_points, rep(sum(clean_breaths(moderate)$time >= 20), 2))
  expect_gt(quality$f_p[2], 0.05)
  expect_lt(quality$aic[1], quality$aic[2])

  # the F test is the one of `anova()`
  with_slow_component <- analyse_simulated(heavy, c(300, 1500), "heavy")
  quality <- kinetics_fit_quality(with_slow_component)
  fits <- whole_transition_fits(with_slow_component, attr(with_slow_component, "kinetics"))
  reference <- stats::anova(fits$mono, fits$bi)
  expect_equal(quality$f[2], reference$`F value`[2])
  expect_equal(quality$f_p[2], reference$`Pr(>F)`[2])
  expect_lt(quality$f_p[2], 0.001)
  expect_lt(quality$aic[2], quality$aic[1])
  expect_lt(quality$runs_p[1], 0.05)
})

test_that("the diagnostics summarise the fit and plot it", {
  diagnostics <- kinetics_diagnostics(moderate)
  expect_s3_class(diagnostics, "whippr_kinetics_diagnostics")
  expect_named(
    diagnostics,
    c("fit", "residuals", "runs", "parameters", "starts", "models", "curves", "transitions", "windows", "info")
  )
  expect_named(diagnostics$fit, c("time", "vo2", "fitted"))
  expect_equal(nrow(diagnostics$fit), 44)
  expect_named(diagnostics$residuals, c("time", "residual", "breaths", "standardized"))
  expect_equal(stats::sd(diagnostics$residuals$standardized), 1)
  expect_equal(diagnostics$models, kinetics_fit_quality(moderate))
  expect_equal(diagnostics$transitions, kinetics_transitions(moderate))

  expect_output(print(diagnostics), "Mono-exponential fitted to 44 points from 23 to 238 s \\(3 transitions\\)")
  expect_output(print(diagnostics), "Time constant: 20.1 s \\(95% interval 17.0 to 23.1 s\\); 3 of 3 first guesses")
  expect_output(
    print(diagnostics), "Each transition alone: 21.8, 18.9, 19.5 s. Without each in turn: 19.2, 20.6, 20.3 s."
  )

  # six panels: the fit, the residuals, their normality, the two models, where the fit ends, each transition
  plot <- autoplot(diagnostics)
  expect_s3_class(plot, "patchwork")
  expect_length(plot$patches$plots, 5)
  # the time constant for each end of the window is computed when the analysis did not look for the end
  expect_false(diagnostics$info$end_searched)
  expect_gt(nrow(diagnostics$windows), 5)
  expect_true(any(vapply(plot$patches$plots, \(p) identical(p$labels$title, "Where the fit ends"), TRUE)))

  # when the end of phase II was looked for, that panel shows the search
  with_window <- kinetics_diagnostics(analyse_simulated(heavy, c(300, 1500), "heavy"))
  expect_true(with_window$info$end_searched)
  expect_length(autoplot(with_window)$patches$plots, 5)
  expect_output(print(with_window), "the AIC is lower for two")

  # five with one transition
  one <- kinetics_diagnostics(analyse(onsets = 360, baseline_fit = "linear"))
  expect_length(autoplot(one)$patches$plots, 4)
  expect_output(print(one), "\\(1 transition\\)")
})

test_that("the derived values are drawn on the data, one panel each", {
  values <- stats::setNames(moderate$model_derived[[1]]$estimate, moderate$model_derived[[1]]$term)

  # moderate: the mean response time, the time to steady state and the O2 deficit
  plot <- autoplot(moderate, type = "derived")
  expect_s3_class(plot, "patchwork")
  expect_length(plot$patches$plots, 2)
  expect_equal(plot$patches$plots[[1]]$labels$title, gas_label("Mean response time", bold = TRUE))
  expect_true(sprintf("%.1f s", values[["mean_response_time"]]) %in% plot_text(plot$patches$plots[[1]]))
  # the shaded area is the deficit: mL/min over seconds, in mL
  ribbon <- Filter(\(layer) inherits(layer$geom, "GeomRibbon"), plot$layers)[[1]]$data
  gap <- ribbon$need - ribbon$y
  area <- sum(diff(ribbon$x) * (utils::head(gap, -1) + utils::tail(gap, -1)) / 2) / 60
  expect_equal(area, values[["o2_deficit"]], tolerance = 0.01)
  expect_true(paste(number(values[["o2_deficit"]]), "mL") %in% plot_text(plot))

  # with the work rates, the gain
  with_gain <- autoplot(analyse(protocol_work_rates = c(20, 150)), type = "derived")
  expect_length(with_gain$patches$plots, 3)
  expect_equal(with_gain$labels$title, "Gain")

  # heavy: no deficit, and the slow component
  heavy_plot <- autoplot(analyse_simulated(heavy, c(300, 1500), "heavy"), type = "derived")
  expect_length(heavy_plot$patches$plots, 2)
  expect_equal(heavy_plot$labels$title, gas_label("Slow component", bold = TRUE))
  # two exponentials are fitted to the end: the level of phase II is drawn from the time to steady state
  bi <- analyse_simulated(heavy, c(300, 1500), "heavy", fit_model = "bi")
  level <- autoplot(bi, type = "derived")$layers[[4]]$data
  expect_equal(level$x, bi$model_derived[[1]]$estimate[bi$model_derived[[1]]$term == "time_to_steady_state"])
  expect_gt(level$xend, level$x)

  # the recovery: the response time and the time to steady state of the fall
  recovery <- vo2_kinetics(
    kin, "moderate", protocol_onsets = c(720, 1440), protocol_baseline_length = 120, protocol_transition_length = 300,
    protocol_transient = "off", verbose = FALSE
  )
  off <- autoplot(recovery, type = "derived")
  expect_s3_class(off, "patchwork")
  expect_match(off$labels$subtitle, "98% of its fall")
})

test_that("the checks work for the other models, the recovery and the breaths", {
  for (model in c("bi", "tri")) {
    checks <- kinetics_checks(analyse_simulated(heavy, c(300, 1500), "heavy", fit_model = model))
    expect_equal(status(checks)[["Slow component"]], "ok")
  }
  two_exponentials <- kinetics_transitions(analyse_simulated(heavy, c(300, 1500), "heavy", fit_model = "bi"))
  expect_equal(two_exponentials$tau, rev(two_exponentials$tau_without))
  # a model that cannot be fitted to one transition alone leaves its time constant empty
  three_exponentials <- kinetics_transitions(analyse_simulated(heavy, c(300, 1500), "heavy", fit_model = "tri"))
  expect_true(is.na(three_exponentials$tau[1]))
  expect_equal(three_exponentials$flags, c("", ""))

  breaths <- analyse(fit_data = "breaths")
  expect_true(all(kinetics_checks(breaths)$status == "ok"))
  expect_equal(kinetics_transitions(breaths)$flags, c("", "", ""))

  recovery <- vo2_kinetics(
    kin, "moderate", protocol_onsets = c(720, 1440), protocol_baseline_length = 120, protocol_transition_length = 300,
    protocol_transient = "off", verbose = FALSE
  )
  checks <- kinetics_checks(recovery)
  expect_false("Slow component" %in% checks$check)
  expect_true("Fit window" %in% checks$check)
  expect_s3_class(autoplot(kinetics_diagnostics(recovery)), "patchwork")
})

test_that("heavy bouts in different files are not compared", {
  # the two bouts 12 minutes apart, in one file and cut into two files
  cut <- list(heavy[heavy$t <= 1000, ], heavy[heavy$t > 1000, ])
  cut[[2]]$t <- cut[[2]]$t - 1000
  separate <- kinetics_checks(analyse_simulated(cut, c(300, 500), "heavy"))
  expect_equal(status(separate)[["Prior exercise"]], "note")
  expect_match(separate$details[separate$check == "Prior exercise"], "not known")

  # two bouts in the first file are still compared
  third <- simulate_heavy(300, seed = 2)
  together <- kinetics_checks(analyse_simulated(list(heavy, third), list(c(300, 1500), 300), "heavy"))
  expect_equal(status(together)[["Prior exercise"]], "warning")
  expect_match(together$details[together$check == "Prior exercise"], "Transition 2 started 12 min after")

  # 62 minutes apart in the first file: fine, as far as the files say
  apart <- simulate_heavy(c(300, 4500))
  rested <- kinetics_checks(analyse_simulated(list(apart, third), list(c(300, 4500), 300), "heavy"))
  expect_equal(status(rested)[["Prior exercise"]], "ok")
  expect_match(rested$details[rested$check == "Prior exercise"], "to the next of its file")
})
