test_that("bin-averaging works", {
  path_example <- system.file("example_cosmed.xlsx", package = "whippr")

  df <- read_data(path = path_example)

  df_averaged <- df |>
    interpolate() |>
    perform_average(type = "bin", bins = 30)

  expect_s3_class(
    object = df_averaged,
    class = "whippr"
  )
})

test_that("rolling-averaging works", {
  path_example <- system.file("example_cosmed.xlsx", package = "whippr")

  df <- read_data(path = path_example)

  df_averaged <- df |>
    interpolate() |>
    perform_average(type = "rolling", rolling_window = 30)

  expect_s3_class(
    object = df_averaged,
    class = "whippr"
  )
})

test_that("averages leave out the outliers, give NA for empty bins and check their lengths", {
  seconds <- tibble::tibble(t = 1:10, VO2 = c(1:9, 100), HR = c(NA, NA, NA, NA, NA, 1:5))
  flagged <- set_outliers(seconds, rows = 10)

  binned <- perform_average(flagged, type = "bin", bins = 5)
  expect_equal(binned$VO2, c(3, 7.5))
  expect_identical(binned$HR[1], NA_real_)

  expect_error(perform_average(seconds, type = "bin", bins = 0), "`bins`")
  expect_error(perform_average(seconds, type = "rolling", rolling_window = 30), "`rolling_window`")
  expect_error(perform_average(seconds, type = "rolling", rolling_window = 2.5), "`rolling_window`")
})
