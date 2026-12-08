# a test with a known response: baseline 1000, amplitude 1000, time delay 15 s, time constant 30 s
simulate_test <- function(onsets, noise = 100, seed = 1) {
  set.seed(seed)
  time <- cumsum(runif(900, 2, 4))
  time <- time[time <= max(onsets) + 360]
  since_onset <- vapply(time, function(t) {
    before <- onsets[onsets <= t]
    if (length(before)) t - max(before) else Inf
  }, numeric(1))
  # each transition lasts 360 s and is followed by rest
  response <- ifelse(since_onset > 15 & since_onset <= 360, 1000 * (1 - exp(-(since_onset - 15) / 30)), 0)
  data <- tibble::tibble(t = time, VO2 = 1000 + response + rnorm(length(time), 0, noise))
  new_whippr_tibble(data, list(read_data = TRUE, data_status = "raw data", time_column = "t"))
}

detect <- function(data, onsets, ...) {
  detect_outliers(
    data,
    test_type = "kinetics",
    protocol_onsets = onsets,
    protocol_baseline_length = 300,
    protocol_transition_length = 360,
    verbose = FALSE,
    ...
  )
}

test_that("transitions are taken around their onsets, whatever the time between them", {
  onsets <- c(400, 1500, 2300)
  data <- simulate_test(onsets)
  transitions <- split_transitions(data, onsets, 300, 360)

  expect_equal(unique(transitions$transition), paste("transition", 1:3))
  # time is counted from each onset, and the breaths outside the transitions are left out
  expect_true(all(transitions$t >= -300 & transitions$t <= 360))
  expect_equal(unique(transitions$phase[transitions$t <= 0]), "baseline")
  expect_equal(unique(transitions$phase[transitions$t > 0]), "transition")
  expect_lt(nrow(transitions), nrow(data))
  # no breath is added: every breath of a transition is a breath of the file
  first <- transitions[transitions$transition == "transition 1", ]
  expect_equal(first$VO2, data$VO2[data$t >= 100 & data$t <= 760])

  expect_error(split_transitions(data, c(400, 9000), 300, 360), "no breaths around the onset at 9000 s")
  expect_error(split_transitions(data, "400", 300, 360), "protocol_onsets")
})

test_that("both bands keep the good breaths and find the bad ones", {
  onsets <- c(400, 1500, 2300)
  data <- simulate_test(onsets)

  for (method in c("model", "local")) {
    clean <- detect(data, onsets, cleaning_method = method)
    # three standard deviations leave out about 3 good breaths in 1000
    expect_lt(mean(clean$outlier), 0.005)

    spiked <- data
    spikes <- which(spiked$t > 420 & spiked$t < 700)[c(5, 30, 60)]
    spiked$VO2[spikes] <- spiked$VO2[spikes] + c(800, -800, 800)
    found <- detect(spiked, onsets, cleaning_method = method)
    expect_true(all(found$outlier[match(spiked$t[spikes] - 400, found$x)]))
  }
})

test_that("about 3 good breaths in 1000 fall outside either band", {
  set.seed(1)
  time <- cumsum(stats::runif(20000, 2, 4))
  noise <- stats::rnorm(20000, 0, 100)
  rate <- function(vo2, band) mean(vo2 < band$pred_low | vo2 > band$pred_high, na.rm = TRUE)

  expect_lt(rate(1000 + 0.1 * time + noise, local_bands(time, 1000 + 0.1 * time + noise, 3)), 0.004)
  expect_lt(rate(1000 + noise, phase_bands(time, 1000 + noise, 3, "linear")), 0.004)
})

test_that("a response that starts at the first breath gets the band of its model", {
  # its time delay is fitted at about zero, where a gradient from numericDeriv() is zeros or noise
  time <- seq(0, 240, by = 4)
  vo2 <- 500 + 800 * (1 - exp(-time / 30)) + rep(c(-20, 20), length.out = length(time))
  band <- phase_bands(time, vo2, 3, "exponential", start_level = 500)

  # the band from a gradient by finite differences, with steps that move no breath across the time delay
  model <- function(p) 500 + (time > p[2]) * p[1] * (1 - exp(-(time - p[2]) / p[3]))
  p <- minpack.lm::nls.lm(par = c(max(vo2) - 500, 10, 30), fn = function(p) vo2 - model(p))$par
  steps <- c(1e-4, if (p[2] >= 0) 1e-4 else -1e-4, 1e-4)
  gradient <- sapply(1:3, function(i) (model(p + steps * (1:3 == i)) - model(p)) / steps[i])
  sigma2 <- sum((vo2 - model(p))^2) / (length(vo2) - 3)
  fit_variance <- sigma2 * rowSums((gradient %*% solve(crossprod(gradient))) * gradient)
  half_width <- stats::qt(stats::pnorm(3), length(vo2) - 3) * sqrt(fit_variance + sigma2)

  expect_equal(band$pred_high - band$fitted, half_width, tolerance = 1e-4)
})

test_that("no breath is flagged right after the onset, where the model does not describe the response", {
  onsets <- c(400, 1500)
  data <- simulate_test(onsets)
  early <- which(data$t > 405)[1]
  data$VO2[early] <- data$VO2[early] + 1500
  at <- data$t[early] - 400

  kept <- detect(data, onsets)
  expect_false(kept$outlier[match(at, kept$x)])
  expect_true(detect(data, onsets, cleaning_keep_early = 0)$outlier[match(at, kept$x)])
  # the local band follows the data, so it has no such exception
  expect_true(detect(data, onsets, cleaning_method = "local")$outlier[match(at, kept$x)])
})

test_that("a wider band flags fewer breaths", {
  data <- simulate_test(c(400, 1500))
  narrow <- detect(data, c(400, 1500), cleaning_sd = 2)
  wide <- detect(data, c(400, 1500), cleaning_sd = 4)
  expect_gt(sum(narrow$outlier), sum(wide$outlier))
  expect_equal(attr(wide, "cleaning"), list(method = "model", sd = 4))
})

test_that("the cleaning arguments are checked", {
  data <- simulate_test(c(400, 1500))

  expect_error(detect_outliers(data, test_type = "kinetics", verbose = FALSE), "protocol_onsets")
  expect_error(
    detect(data, c(400, 1500), cleaning_baseline_fit = c("linear", "linear", "linear")), "once per transition \\(2\\)"
  )
  expect_error(detect(data, c(400, 1500), cleaning_baseline_fit = "flat"), "linear")
  expect_error(detect(data, c(400, 1500), cleaning_sd = -1), "positive")
  expect_error(detect(data, c(400, 1500), cleaning_method = "other"))

  attr(data, "normalized") <- TRUE
  expect_error(detect_outliers(data, test_type = "incremental", cleaning_method = "model", verbose = FALSE), "kinetics")
})

test_that("the time column is found by its name, wherever it is", {
  onsets <- c(400, 1500)
  data <- simulate_test(onsets)
  time_last <- new_whippr_tibble(data[c("VO2", "t")], attributes(data))

  expect_equal(detect(time_last, onsets)$outlier, detect(data, onsets)$outlier)
  expect_equal(interpolate(time_last), interpolate(data))
  expect_equal(
    perform_average(interpolate(time_last), type = "bin", bins = 30),
    perform_average(interpolate(data), type = "bin", bins = 30)
  )
})

test_that("interpolation gives whole seconds and leaves out empty columns", {
  data <- tibble::tibble(t = c(0.4, 2.2, 5.9, 8.1), VO2 = c(1, 2, 4, 5), HR = c(100, NA, NA, NA), Load = NA_real_)
  interpolated <- interpolate(data)

  expect_named(interpolated, c("t", "VO2"))
  expect_identical(interpolated$t, c(1, 2, 3, 4, 5, 6, 7, 8))
  expect_equal(interpolated$VO2[2], 1 + (2 - 0.4) / (2.2 - 0.4))
})

test_that("what is known about the data travels with it", {
  data <- new_whippr_tibble(tibble::tibble(t = 1:3), list(read_data = TRUE, time_column = "t", anything = list(a = 1)))
  expect_equal(attr(data, "anything"), list(a = 1))
  expect_equal(attr(data[1:2, ], "anything"), list(a = 1))
})
