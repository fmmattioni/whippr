test_that("core vo2 kinetics function works", {
  path_example <- system.file("example_cosmed.xlsx", package = "whippr")

  df <- read_data(path = path_example)

  ## detect outliers
  data_outliers <- detect_outliers(
    .data = df,
    test_type = "kinetics",
    vo2_column = "VO2",
    cleaning_baseline_fit = c("linear", "exponential", "exponential"),
    protocol_onsets = c(360, 1080, 1800),
    protocol_baseline_length = 360,
    protocol_transition_length = 360,
    verbose = FALSE
  )

  ## process data
  data_processed <- process_data(
    .data = data_outliers,
    fit_bin_average = 5
  )

  data_kinetics <- perform_kinetics(
    .data = data_processed,
    intensity_domain = "moderate",
    fit_level = 0.95,
    fit_phase_1_length = 20,
    fit_baseline_length = 120,
    fit_transition_length = 240,
    verbose =  FALSE
  )

  expect_s3_class(
    object = data_kinetics,
    class = "tbl"
  )

  # settings that cannot work are stopped
  expect_error(perform_kinetics(data_processed, fit_level = 95), "`fit_level`")
  expect_error(perform_kinetics(data_processed, fit_baseline_length = 3), "`fit_baseline_length`")
  expect_error(process_data(data_outliers, fit_bin_average = 0), "`fit_bin_average`")
  expect_error(process_data(data_outliers, fit_bin_average = -5), "`fit_bin_average`")
})
