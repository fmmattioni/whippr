test_that("interpolation works", {
  path_example <- system.file("example_cosmed.xlsx", package = "whippr")

  df <- read_data(path = path_example)

  df_interpolated <- df |>
    interpolate()

  expect_s3_class(
    object = df_interpolated,
    class = "whippr"
  )
})

test_that("the breaths flagged as outliers and the band are left out", {
  breaths <- tibble::tibble(t = 1:10, VO2 = c(1000, 1010, 3000, 1030, 1040, 1050, 1060, 1070, 1080, 1090))
  flagged <- set_outliers(new_whippr_tibble(breaths, list(time_column = "t")), rows = 3)
  flagged$pred_low <- 900

  interpolated <- interpolate(flagged)
  expect_named(interpolated, c("t", "VO2"))
  expect_equal(interpolated$VO2[3], 1020)
})

test_that("too few breaths give a clear error", {
  expect_error(interpolate(tibble::tibble(t = 2.5, VO2 = 1000)), "at least two breaths")
  expect_error(interpolate(tibble::tibble(t = c(2.2, 2.8), VO2 = c(1000, 1100))), "whole second")
})
