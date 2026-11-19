ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"), metabolic_cart = "cosmed")

ramp_normalized <- incremental_normalize(
  ramp,
  incremental_type = "ramp",
  has_baseline = TRUE,
  baseline_length = 240,
  work_rate_magic = TRUE,
  baseline_intensity = 20,
  ramp_increase = 25
)

ramp_outliers <- detect_outliers(
  ramp_normalized,
  test_type = "incremental",
  vo2_column = "VO2",
  cleaning_level = 0.95,
  method_incremental = "linear",
  verbose = FALSE
)

test_that("outliers of the ramp are detected the same", {
  expect_equal(
    as.vector(table(ramp_outliers$protocol_phase, ramp_outliers$outlier)),
    c(53L, 320L, 2L, 15L)
  )
})

test_that("perform_max gives the same numbers", {
  res <- perform_max(
    ramp_outliers,
    vo2_column = "VO2",
    vo2_relative_column = "VO2/Kg",
    heart_rate_column = "HR",
    rer_column = "R",
    average_method = "bin",
    average_length = 30,
    plot = FALSE,
    verbose = FALSE
  )

  expect_equal(res$VO2max_absolute, 3513.590319)
  expect_equal(res$VO2max_relative, 45.80952176)
  expect_equal(res$POpeak, 303L)
  expect_equal(res$HRmax, 193)
  expect_equal(res$RERmax, 1.128118598)
})

test_that("vo2_max wraps the same steps", {
  # perform_max() is not passed `verbose`, so it prints its own messages
  suppressMessages(
    res <- vo2_max(
      ramp,
      detect_outliers = TRUE,
      average_method = "bin",
      average_length = 30,
      plot = FALSE,
      verbose = FALSE,
      incremental_type = "ramp",
      has_baseline = TRUE,
      baseline_length = 240,
      work_rate_magic = TRUE,
      baseline_intensity = 20,
      ramp_increase = 25,
      test_type = "incremental",
      cleaning_level = 0.95,
      method_incremental = "linear"
    )
  )

  expect_equal(res$VO2max_absolute, 3513.590319)
  expect_equal(res$POpeak, 303L)
})

test_that("perform_max returns a plot", {
  skip_if_not_installed("ggforce")
  skip_if_not_installed("ggtext")
  res <- perform_max(ramp_outliers, plot = TRUE, verbose = FALSE)
  expect_s3_class(res$plot[[1]], "ggplot")
})

# Known bugs, pinned as they behave today. Flip these when the bugs are fixed.

test_that("known bug: perform_max fails when outliers were not detected", {
  # no message match: base R error text is translated in non-English sessions
  expect_error(suppressWarnings(perform_max(ramp_normalized, plot = FALSE, verbose = FALSE)))
})

test_that("known bug: average_method = 'rolling' is ignored", {
  bin <- perform_max(ramp_outliers, average_method = "bin", plot = FALSE, verbose = FALSE)
  rolling <- perform_max(ramp_outliers, average_method = "rolling", plot = FALSE, verbose = FALSE)
  expect_identical(bin, rolling)
})
