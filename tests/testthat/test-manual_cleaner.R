breaths <- new_whippr_tibble(
  tibble::tibble(t = seq(5, 50, 5), VO2 = c(1000, 1010, 2500, 990, 1005, 1000, 400, 1010, 995, 1000), HR = 100:109),
  list(read_data = TRUE, data_status = "raw data", time_column = "t")
)

test_that("outliers are set by row", {
  cleaned <- set_outliers(breaths, rows = c(3, 7))
  expect_equal(which(cleaned$outlier), c(3, 7))
  expect_true(attr(cleaned, "outliers_detected"))
  expect_s3_class(cleaned, "whippr")

  # the rows given are all the outliers: setting them again replaces the first ones
  expect_equal(which(set_outliers(cleaned, rows = 2)$outlier), 2)
  expect_false(any(set_outliers(cleaned, rows = integer())$outlier))

  expect_error(set_outliers(breaths, rows = 11), "between 1 and 10")
  expect_error(set_outliers(breaths, rows = 1.5), "row numbers")
  expect_error(set_outliers(1:3, rows = 1), "data frame")
})

test_that("data cleaned by hand go on to the next steps", {
  ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
  ramp_normalized <- incremental_normalize(
    ramp,
    incremental_type = "ramp",
    has_baseline = TRUE,
    baseline_length = 240,
    work_rate_magic = TRUE,
    baseline_intensity = 20,
    ramp_increase = 25
  )
  none <- perform_max(set_outliers(ramp_normalized, rows = integer()), verbose = FALSE)
  expect_equal(none$vo2max_absolute, 3493.312966)

  # outliers are detected on data without outliers
  expect_error(
    detect_outliers(set_outliers(ramp_normalized, rows = 1), test_type = "incremental", verbose = FALSE),
    "already have their outliers"
  )
})

test_that("the breaths inside the dragged area are found", {
  area <- list(xmin = 12, xmax = 36, ymin = 300, ymax = 3000)
  expect_equal(rows_in_brush(breaths, area, "t", "VO2"), 3:7)
  expect_equal(rows_in_brush(breaths, modifyList(area, list(ymin = 2000)), "t", "VO2"), 3L)
  expect_equal(rows_in_brush(breaths, NULL, "t", "VO2"), integer())

  # with one panel per transition, only the breaths of that panel
  in_panels <- breaths
  in_panels$transition <- rep(c("transition 1", "transition 2"), each = 5)
  panel <- modifyList(area, list(panelvar1 = "transition 2", mapping = list(panelvar1 = "transition")))
  expect_equal(rows_in_brush(in_panels, panel, "t", "VO2"), 6:7)
})

test_that("the window excludes, includes, steps back and resets", {
  skip_if_not_installed("shiny")
  spike <- list(xmin = 12, xmax = 18, ymin = 2000, ymax = 3000)
  drop <- list(xmin = 32, xmax = 38, ymin = 300, ymax = 500)
  flagged <- set_outliers(breaths, rows = 10)

  shiny::testServer(manual_cleaner_server, args = list(data = flagged, time_column = "t"), {
    session$setInputs(y = "VO2")
    # the outliers already in the data are where the window starts
    expect_equal(session$returned(), 10)

    session$setInputs(brush = spike, exclude = 1)
    expect_equal(session$returned(), c(3, 10))
    session$setInputs(brush = drop, exclude = 2)
    expect_equal(session$returned(), c(3, 7, 10))
    expect_match(output$count, "3 of 10 breaths excluded")

    # a breath flagged before can be brought back
    session$setInputs(brush = list(xmin = 48, xmax = 52, ymin = 900, ymax = 1100), include = 1)
    expect_equal(session$returned(), c(3, 7))

    session$setInputs(undo = 1)
    expect_equal(session$returned(), c(3, 7, 10))
    session$setInputs(undo = 2)
    expect_equal(session$returned(), c(3, 10))

    session$setInputs(reset = 1)
    expect_equal(session$returned(), 10)
    # an empty area changes nothing, so stepping back undoes the reset
    session$setInputs(brush = list(xmin = 0, xmax = 1, ymin = 0, ymax = 1), exclude = 3, undo = 3)
    expect_equal(session$returned(), c(3, 10))
  })
})

test_that("the window is built for the column asked for", {
  skip_if_not_installed("shiny")
  expect_s3_class(manual_cleaner_app(breaths), "shiny.appobj")
  expect_s3_class(manual_cleaner_app(breaths, y_column = "HR"), "shiny.appobj")
  expect_error(manual_cleaner_app(breaths, y_column = "Power"), "numeric column")
  expect_equal(cleaning_call("df", c(3L, 7L)), "df_cleaned <- set_outliers(df, rows = c(3, 7))")
  expect_equal(cleaning_call("df", integer()), "df_cleaned <- set_outliers(df, rows = integer())")
  # the name of what is assigned is a name, whatever the data were given as
  expect_equal(cleaning_call("head(df)", 1), "head.df._cleaned <- set_outliers(head(df), rows = c(1))")
})
