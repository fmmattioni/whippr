test_that("process data works", {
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

  expect_s3_class(
    object = data_processed,
    class = "whippr"
  )
})

test_that("breaths without VO2 are left out", {
  data_outliers <- detect_outliers(
    read_data(system.file("example_cosmed.xlsx", package = "whippr")),
    test_type = "kinetics",
    cleaning_baseline_fit = c("linear", "exponential", "exponential"),
    protocol_onsets = c(360, 1080, 1800),
    protocol_baseline_length = 360,
    protocol_transition_length = 360,
    verbose = FALSE
  )
  # a cell the file left empty: one breath in a baseline, one in a transition
  data_outliers$VO2[c(100, 400)] <- NA

  for (fit_data in c("bins", "breaths")) {
    processed <- process_data(data_outliers, fit_data = fit_data)
    expect_false(anyNA(processed$VO2))
    expect_false(anyNA(perform_kinetics(processed, verbose = FALSE)$model_summary[[1]]$estimate))
  }
})

test_that("the data must have their transitions", {
  data <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
  expect_error(process_data(data), "use `detect_outliers()` first", fixed = TRUE)
})
