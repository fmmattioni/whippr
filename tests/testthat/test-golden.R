# Golden tests: the numbers whippr 0.1.4 gives on the shipped example files.
# They pin current behaviour, so that every later change shows up here as an
# explicit diff. Change a value only together with the
# code change that moves it.

kin <- read_data(system.file("example_cosmed.xlsx", package = "whippr"), metabolic_cart = "cosmed")
ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"), metabolic_cart = "cosmed")
step <- read_data(system.file("step_cortex.xlsx", package = "whippr"), metabolic_cart = "cortex")

test_that("example files are read the same", {
  expect_equal(dim(kin), c(754L, 119L))
  expect_equal(range(kin$t), c(2, 2160))
  expect_equal(sum(kin$VO2), 1652514.476)
  expect_equal(sum(vapply(kin, is.numeric, logical(1))), 114L)
  expect_equal(attr(kin, "metabolic_cart"), "COSMED")

  expect_equal(dim(ramp), c(390L, 119L))
  expect_equal(range(ramp$t), c(0, 920))
  expect_equal(sum(ramp$VO2), 892740.0165)

  expect_equal(dim(step), c(792L, 29L))
  expect_equal(range(step$t), c(4.8, 1756))
  expect_equal(sum(vapply(step, is.numeric, logical(1))), 27L)
  expect_equal(attr(step, "metabolic_cart"), "CORTEX")
})

test_that("interpolation and averages give the same numbers", {
  interpolated <- interpolate(kin)
  expect_equal(dim(interpolated), c(2159L, 114L))
  expect_equal(mean(interpolated$VO2), 2049.280402)

  binned <- perform_average(interpolated, type = "bin", bins = 30)
  expect_equal(dim(binned), c(72L, 114L))
  # bins sit at the mean time of their data
  expect_equal(binned$t[1:3], c(16, 45.5, 75.5))
  expect_equal(binned$VO2[2], 1046.300174)

  rolled <- perform_average(interpolated, type = "rolling", rolling_window = 30)
  expect_equal(dim(rolled), c(2130L, 114L))
  expect_equal(rolled$t[1], 16.5)
  expect_equal(rolled$VO2[1], 1032.526114)

  # the rolling window counts rows, so raw breaths are not averaged over seconds
  expect_warning(perform_average(kin, type = "rolling", rolling_window = 30), "not second-by-second")
})

test_that("bins are even and sit at the mean time of their data", {
  second_by_second <- dplyr::tibble(t = -360:360, VO2 = 1)

  for (method in c("ceiling", "round", "floor")) {
    binned <- perform_average(second_by_second, type = "bin", bins = 10, bin_method = method)
    inner <- binned$t[2:(nrow(binned) - 1)]
    expect_equal(diff(inner), rep(10, length(inner) - 1))
  }

  # a noise-free on-transient is recovered: time delay 15 s, time constant 30 s
  time <- 0:360
  response <- dplyr::tibble(t = time, VO2 = 1000 + ifelse(time > 15, 1000 * (1 - exp(-(time - 15) / 30)), 0))
  binned <- perform_average(response, type = "bin", bins = 5)
  fit <- minpack.lm::nlsLM(
    VO2 ~ 1000 + Amp * (1 - exp(-(t - TD) / tau)),
    data = binned[binned$t >= 20 & binned$t <= 240, ],
    start = list(Amp = 900, TD = 20, tau = 30)
  )
  expect_equal(unname(coef(fit)[c("TD", "tau")]), c(15, 30), tolerance = 0.005)
})

test_that("VO2 kinetics analysis gives the same numbers", {
  res <- vo2_kinetics(
    .data = kin,
    intensity_domain = "moderate",
    vo2_column = "VO2",
    protocol_n_transitions = 3,
    protocol_baseline_length = 360,
    protocol_transition_length = 360,
    cleaning_level = 0.95,
    cleaning_baseline_fit = c("linear", "exponential", "exponential"),
    fit_level = 0.95,
    fit_bin_average = 5,
    fit_phase_1_length = 20,
    fit_baseline_length = 120,
    fit_transition_length = 240,
    verbose = FALSE
  )

  outliers <- res$data_outliers[[1]]
  expect_equal(nrow(outliers), 757L)
  expect_equal(
    as.vector(table(outliers$transition, outliers$outlier)),
    c(225L, 253L, 237L, 14L, 15L, 13L)
  )

  processed <- res$data_processed[[1]]
  expect_equal(dim(processed), c(145L, 114L))
  expect_equal(range(processed$t), c(-360, 358))
  expect_equal(mean(processed$VO2), 2067.534362)

  # looser tolerance: nonlinear fits differ in the last digits across platforms
  fit <- res$model_summary[[1]]
  expect_equal(fit$term, c("baseline", "Amp", "TD", "tau"))
  expect_equal(fit$estimate, c(1027.8801, 2055.9915, 12.6514, 20.6483), tolerance = 1e-4)
  expect_equal(fit$conf.low, c(997.2015, 2034.8197, 10.2043, 18.0242), tolerance = 1e-4)
  expect_equal(fit$conf.high, c(1058.5587, 2077.1634, 15.0986, 23.2724), tolerance = 1e-4)
})

test_that("outliers are detected when the time column is not called t", {
  renamed <- kin
  names(renamed)[1] <- "Zeit"
  attr(renamed, "time_column") <- "Zeit"

  outliers <- detect_outliers(
    renamed,
    test_type = "kinetics",
    vo2_column = "VO2",
    cleaning_level = 0.95,
    cleaning_baseline_fit = c("linear", "exponential", "exponential"),
    protocol_n_transitions = 3,
    protocol_baseline_length = 360,
    protocol_transition_length = 360,
    verbose = FALSE
  )
  expect_equal(
    as.vector(table(outliers$transition, outliers$outlier)),
    c(225L, 253L, 237L, 14L, 15L, 13L)
  )
})

test_that("incremental normalisation gives the same numbers", {
  ramp_normalized <- incremental_normalize(
    ramp,
    incremental_type = "ramp",
    has_baseline = TRUE,
    baseline_length = 240,
    work_rate_magic = TRUE,
    baseline_intensity = 20,
    ramp_increase = 25
  )
  expect_equal(range(ramp_normalized$t), c(-240, 680))
  expect_equal(as.vector(table(ramp_normalized$protocol_phase)), c(55L, 335L))
  expect_equal(max(ramp_normalized$work_rate), 20 + 25 * 680 / 60)
  expect_output(print(ramp_normalized), "Protocol: 240-s baseline at 20 W and a 25-W/min ramp")

  no_baseline <- incremental_normalize(
    ramp,
    incremental_type = "ramp",
    has_baseline = FALSE,
    work_rate_magic = TRUE,
    baseline_intensity = 20,
    ramp_increase = 25
  )
  expect_output(print(no_baseline), "Protocol: no baseline and a 25-W/min ramp")

  step_normalized <- incremental_normalize(
    step,
    incremental_type = "step",
    has_baseline = TRUE,
    baseline_length = 120,
    work_rate_magic = TRUE,
    baseline_intensity = 0,
    step_start = 50,
    step_increase = 25,
    step_length = 180
  )
  expect_equal(dim(step_normalized), c(792L, 33L))
  expect_equal(unique(step_normalized$step_work_rate), c(0, seq(50, 275, 25)))
  expect_equal(max(step_normalized$work_rate), 252.2222222)
  expect_output(
    print(step_normalized),
    "Protocol: 120-s baseline at 0 W and 180-s steps of 25 W starting at 50 W"
  )
})

test_that("step work rates follow the protocol", {
  normalize_step <- function(...) {
    incremental_normalize(
      step,
      incremental_type = "step",
      has_baseline = TRUE,
      work_rate_magic = TRUE,
      step_increase = 25,
      step_length = 180,
      ...
    )
  }

  # no `step_start`: the first step is one increase above baseline
  from_baseline <- normalize_step(baseline_length = 120, baseline_intensity = 100)
  expect_equal(unique(from_baseline$step_work_rate), seq(100, 350, 25))
  expect_equal(unique(from_baseline$work_rate[from_baseline$protocol_phase == "baseline"]), 100)

  # baseline longer than a step: the whole baseline keeps the baseline work rate
  long_baseline <- normalize_step(baseline_length = 240, baseline_intensity = 0, step_start = 50)
  expect_equal(unique(long_baseline$step_work_rate[long_baseline$protocol_phase == "baseline"]), 0)
  expect_equal(min(long_baseline$step_work_rate[long_baseline$protocol_phase == "step"]), 50)

  # the linearised work rate reaches the step work rate at the end of each step
  ends <- long_baseline[long_baseline$protocol_phase == "step", ]
  expect_true(all(ends$work_rate <= ends$step_work_rate + 1e-8))
  expect_true(all(ends$step_work_rate - ends$work_rate < 25))
})

test_that("a step test without baseline starts in the first step", {
  no_baseline <- incremental_normalize(
    dplyr::mutate(step, t = t - min(t)),
    incremental_type = "step",
    has_baseline = FALSE,
    work_rate_magic = TRUE,
    baseline_intensity = 0,
    step_start = 50,
    step_increase = 25,
    step_length = 180
  )
  expect_equal(no_baseline$t[1], 0)
  expect_equal(no_baseline$step_work_rate[1], 50)
  expect_equal(as.character(no_baseline$step[1]), "step_1")
})
