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
  # full bins only
  expect_equal(res$RERmax, 1.12683158)
})

test_that("vo2_max wraps the same steps", {
  expect_silent(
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

test_that("perform_max works without outlier detection", {
  expect_warning(
    res <- perform_max(ramp_normalized, plot = FALSE, verbose = FALSE),
    "did not identify any outliers"
  )
  # all breaths are used
  expect_equal(res$VO2max_absolute, 3467.208341)
})

test_that("perform_max uses the chosen average method", {
  rolling <- perform_max(ramp_outliers, average_method = "rolling", plot = FALSE, verbose = FALSE)
  expect_equal(rolling$VO2max_absolute, 3530.756284)
})

test_that("HRmax ignores missing heart rate", {
  missing_hr <- ramp_outliers
  missing_hr$HR[1:5] <- NA
  res <- perform_max(missing_hr, heart_rate_column = "HR", plot = FALSE, verbose = FALSE)
  expect_equal(res$HRmax, 193)
})
