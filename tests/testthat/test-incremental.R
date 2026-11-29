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
  expect_error(incremental_normalize(data.frame(t = 1)), "did not read your data")
  expect_error(incremental_normalize(df, "step", baseline_length = 120), "`step_increase` and `step_length`")
  expect_error(incremental_normalize(df, "ramp"), "forgot to specify the length of the baseline")
  expect_error(
    incremental_normalize(df, "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20),
    "'baseline_intensity' and 'ramp_increase'"
  )
  expect_error(plot_incremental(df), "did not normalized")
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
