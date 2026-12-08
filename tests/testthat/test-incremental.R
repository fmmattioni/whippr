test_that("incremental_normalize ramp works", {
  ## get file path from example data
  path_example <- system.file("ramp_cosmed.xlsx", package = "whippr")
  ## read data from ramp test
  df <- read_data(path = path_example)
  ## normalize incremental test data
  ramp_normalized <- df |>
    incremental_normalize(
      incremental_type = "ramp",
      has_baseline = TRUE,
      baseline_length = 240,
      work_rate_magic = TRUE,
      baseline_intensity = 20,
      ramp_increase = 25
    )

  expect_s3_class(
    object = ramp_normalized,
    class = "tbl"
  )
})

test_that("incremental_normalize step works", {
  ## get file path from example data
  path_example <- system.file("step_cortex.xlsx", package = "whippr")
  ## read data from ramp test
  df <- read_data(path = path_example)
  ## normalize incremental test data
  ramp_normalized <- df |>
    incremental_normalize(
      incremental_type = "step",
      has_baseline = TRUE,
      baseline_length = 120,
      work_rate_magic = TRUE,
      baseline_intensity = 0,
      step_start = 50,
      step_increase = 25,
      step_length = 180
    )

  expect_s3_class(
    object = ramp_normalized,
    class = "tbl"
  )
})

test_that("plot_incremental ramp works", {
  ## get file path from example data
  path_example <- system.file("ramp_cosmed.xlsx", package = "whippr")
  ## read data from ramp test
  df <- read_data(path = path_example)
  ## normalize incremental test data
  ramp_normalized <- df |>
    incremental_normalize(
      incremental_type = "ramp",
      has_baseline = TRUE,
      baseline_length = 240,
      work_rate_magic = TRUE,
      baseline_intensity = 20,
      ramp_increase = 25
    )

  ## plot
  expect_s3_class(
    plot_incremental(ramp_normalized),
    "ggplot"
  )
})

test_that("plot_incremental step works", {
  ## get file path from example data
  path_example <- system.file("step_cortex.xlsx", package = "whippr")
  ## read data from ramp test
  df <- read_data(path = path_example)
  ## normalize incremental test data
  ramp_normalized <- df |>
    incremental_normalize(
      incremental_type = "step",
      has_baseline = TRUE,
      baseline_length = 120,
      work_rate_magic = TRUE,
      baseline_intensity = 0,
      step_start = 50,
      step_increase = 25,
      step_length = 180
    )

  ## plot
  expect_s3_class(
    plot_incremental(ramp_normalized),
    "ggplot"
  )
})

test_that("incremental_normalize says what is missing", {
  df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))

  expect_error(incremental_normalize(), "No data, no fun")
  expect_error(incremental_normalize(data.frame(t = 1)), "read your data")
  expect_error(incremental_normalize(df, "step", baseline_length = 120), "`step_increase` and `step_length`")
  expect_error(incremental_normalize(df, "ramp"), "forgot to specify the length of the baseline")
  expect_error(
    incremental_normalize(df, "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20),
    "'baseline_intensity' and 'ramp_increase'"
  )
  expect_error(plot_incremental(incremental_normalize(df, "ramp", baseline_length = 240)), "no work rate to plot")
})

test_that("the work-rate plot names the parts of the protocol", {
  df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
  ramp <- incremental_normalize(
    df, "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20, ramp_increase = 25
  )
  expect_equal(unname(plot_text(plot_incremental(ramp))), c("baseline at 20 W", "ramp of 25 W/min"))
  no_baseline <- incremental_normalize(
    df, "ramp", has_baseline = FALSE, work_rate_magic = TRUE, baseline_intensity = 20, ramp_increase = 25
  )
  expect_equal(unname(plot_text(plot_incremental(no_baseline))), "ramp of 25 W/min")
  expect_equal(plot_incremental(no_baseline)$labels$title, "Ramp test")

  step <- incremental_normalize(
    read_data(system.file("step_cortex.xlsx", package = "whippr")), "step", baseline_length = 120,
    work_rate_magic = TRUE, baseline_intensity = 0, step_start = 50, step_increase = 25, step_length = 180
  )
  expect_equal(unname(plot_text(plot_incremental(step))), c("steps performed", "linearised work rate"))
})

# a ramp of 25 W/min from 20 to 300 W after 4 minutes at 20 W: the test ends 912 s into the file, 672 s into the ramp
simulated_test <- function(recovery = 300, ...) {
  blocks <- seq_len(2 + (recovery > 0))
  suppressMessages(simulate_vo2(
    c(240, 672, recovery)[blocks], c(20, 20, 20)[blocks], c(20, 300, 20)[blocks], seed = 1, ...
  ))
}
normalize_simulated <- function(data, ...) {
  incremental_normalize(
    data, "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20, ramp_increase = 25, ...
  )
}

test_that("no recovery is found in a file that holds none", {
  # the example files end with the test: nothing is said, and the test ends with the file
  ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
  expect_silent(normalized <- incremental_normalize(
    ramp, "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20, ramp_increase = 25
  ))
  expect_equal(attr(normalized, "test_end"), max(ramp$t) - 240)
  expect_false("recovery" %in% normalized$protocol_phase)
  step <- read_data(system.file("step_cortex.xlsx", package = "whippr"))
  expect_silent(normalized <- incremental_normalize(
    step, "step", baseline_length = 120, work_rate_magic = TRUE, baseline_intensity = 0, step_start = 50,
    step_increase = 25, step_length = 180
  ))
  expect_equal(attr(normalized, "test_end"), max(step$t) - 120)

  # a simulated test without a recovery, with and without the work rate of the file
  sim <- simulated_test(recovery = 0)
  expect_silent(normalized <- normalize_simulated(sim))
  expect_equal(attr(normalized, "test_end"), max(sim$t) - 240)
  sim$work_rate <- NULL
  expect_silent(normalized <- normalize_simulated(sim))
  expect_equal(attr(normalized, "test_end"), max(sim$t) - 240)
  expect_null(find_test_end(as.data.frame(sim), "t", attributes(sim), 240))
})

test_that("the recovery is found from the work rate of the file", {
  sim <- simulated_test()
  expect_message(normalized <- normalize_simulated(sim), "ends at 91[0-2] s of the file: the work rate of the file")
  # the last breath before the work rate falls, at most 3 s before the true end
  expect_equal(attr(normalized, "test_end"), 672, tolerance = 3 / 672)
  expect_equal(attr(normalized, "test_end"), max(sim$t[sim$work_rate > 290]) - 240)
  expect_setequal(normalized$protocol_phase, c("baseline", "ramp", "recovery"))
  expect_true(all(is.na(normalized$work_rate[normalized$protocol_phase == "recovery"])))
  expect_silent(normalize_simulated(sim, verbose = FALSE))

  # a step test stopped 100 s into its ninth step, with a recovery
  steps <- suppressMessages(simulate_vo2(
    c(120, rep(180, 8), 100, 300), c(20, seq(50, 260, by = 30), 290, 20), seed = 2
  ))
  normalized <- incremental_normalize(
    steps, "step", baseline_length = 120, work_rate_magic = TRUE, baseline_intensity = 20, step_start = 50,
    step_increase = 30, step_length = 180, verbose = FALSE
  )
  expect_equal(attr(normalized, "test_end"), 8 * 180 + 100, tolerance = 3 / 1540)
})

test_that("without a marker or a work rate, the recovery is found from VO2", {
  for (seed in 1:3) {
    sim <- suppressMessages(simulate_vo2(c(240, 672, 300), c(20, 20, 20), c(20, 300, 20), seed = seed))
    sim$work_rate <- NULL
    normalized <- suppressMessages(normalize_simulated(sim))
    # within 5 s of the true end
    expect_lt(abs(attr(normalized, "test_end") - 672), 5)
  }
  expect_message(normalize_simulated(sim), "30-s average of VO2 \\(`VO2`\\) falls more than 20%.*a rule of whippr")

  # a slower recovery, and noisier breaths
  slow <- simulated_test(tau = 45, time_delay = 20, noise = 200)
  slow$work_rate <- NULL
  expect_lt(abs(attr(normalize_simulated(slow, verbose = FALSE), "test_end") - 672), 5)

  # 30 s of recovery are too few to tell: the test ends with the file
  short <- simulated_test(recovery = 30)
  short$work_rate <- NULL
  expect_silent(normalized <- normalize_simulated(short))
  expect_equal(attr(normalized, "test_end"), max(short$t) - 240)
})

test_that("an event or a phase column of the file marks the end of the test", {
  sim <- simulated_test()
  attr(sim, "events") <- data.frame(time = c(240, 915), label = c("Start Exercise", "Recovery"))
  expect_message(normalized <- normalize_simulated(sim), "ends at 915 s of the file: the event \"Recovery\" marks it")
  expect_equal(attr(normalized, "test_end"), 675)
  # an event before the start of the test is not the end of the test
  attr(sim, "events") <- data.frame(time = 100, label = "Stop warm-up")
  expect_message(normalize_simulated(sim), "the work rate of the file")

  sim$Phase <- ifelse(sim$t <= 240, "WARM-UP", ifelse(sim$t <= 905, "EXERCISE", "RECOVERY"))
  expect_message(normalized <- normalize_simulated(sim), "the column `Phase` says \"RECOVERY\" after it")
  expect_equal(attr(normalized, "test_end"), max(sim$t[sim$t <= 905]) - 240)
})

test_that("a `test_end` that is given is used as it is", {
  sim <- simulated_test()
  expect_silent(normalized <- normalize_simulated(sim, test_end = 800))
  expect_equal(attr(normalized, "test_end"), 560)
})

test_that("only the steps are labelled as steps", {
  step <- read_data(system.file("step_cortex.xlsx", package = "whippr"))
  normalize_step <- function(baseline_length) {
    incremental_normalize(
      step, "step", baseline_length = baseline_length, work_rate_magic = TRUE, baseline_intensity = 0,
      step_start = 50, step_increase = 25, step_length = 180, verbose = FALSE
    )
  }
  # a baseline of 120 s, and one longer than a step: no step 0 or below
  for (baseline_length in c(120, 400)) {
    normalized <- normalize_step(baseline_length)
    expect_true(all(is.na(normalized$step[normalized$protocol_phase == "baseline"])))
    expect_equal(levels(normalized$step)[1], "step_1")
  }
})
