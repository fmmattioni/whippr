ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
normalize_ramp <- function(...) {
  incremental_normalize(
    ramp,
    incremental_type = "ramp",
    has_baseline = TRUE,
    baseline_length = 240,
    baseline_intensity = 20,
    ramp_increase = 25,
    ...
  )
}
ramp_normalized <- normalize_ramp(work_rate_magic = TRUE)
ramp_outliers <- detect_outliers(ramp_normalized, test_type = "incremental", vo2_column = "VO2", verbose = FALSE)
max_of <- function(.data, ...) perform_max(.data, plot = FALSE, verbose = FALSE, ...)
step <- read_data(system.file("step_cortex.xlsx", package = "whippr"))
max_of_step <- function(...) {
  vo2_max(
    step, vo2_column = "V'O2 (STPD)", heart_rate_column = "HF", rer_column = "R", incremental_type = "step",
    baseline_length = 120, work_rate_magic = TRUE, baseline_intensity = 0, step_start = 50, step_increase = 25,
    step_length = 180, plot = FALSE, ...
  )
}

test_that("outliers of the ramp are detected the same", {
  expect_equal(
    as.vector(table(ramp_outliers$protocol_phase, ramp_outliers$outlier)),
    c(54L, 327L, 1L, 8L)
  )
})

test_that("the highest values of the ramp test are the same", {
  res <- max_of(ramp_outliers, vo2_relative_column = "VO2/Kg", heart_rate_column = "HR", rer_column = "R")

  expect_named(res, c(
    "VO2max_absolute", "VO2max_relative", "POpeak", "HRmax", "RERmax", "plateau", "final_increase",
    "expected_increase", "test_duration", "averaging"
  ))
  # the highest 30 consecutive seconds
  expect_equal(res$VO2max_absolute, 3541.43528)
  expect_equal(res$VO2max_relative, 46.17255905)
  expect_equal(res$RERmax, 1.134733934)
  expect_equal(res$averaging, "highest 30 s, rolling")
  # the work rate at the end of the test: 20 W plus 680 s at 25 W/min
  expect_equal(res$POpeak, 20 + 25 * 680 / 60)
  expect_equal(res$test_duration, 680)
  expect_equal(res$HRmax, 193)
  expect_equal(attr(res, "units"), c(VO2 = "ml/min", "VO2/Kg" = "ml/min/Kg", HR = "bpm", R = "---"))
})

test_that("the average can be in bins or in breaths", {
  bins <- max_of(ramp_outliers, rer_column = "R", average_method = "bin")
  expect_equal(bins$VO2max_absolute, 3513.590319)
  # full bins only
  expect_equal(bins$RERmax, 1.12683158)
  expect_equal(bins$averaging, "highest bin of 30 s")

  breaths <- max_of(ramp_outliers, average_unit = "breaths", average_length = 15)
  expect_equal(breaths$VO2max_absolute, 3561.546315)
  expect_equal(breaths$averaging, "highest 15 breaths, rolling")
  # by hand: the highest mean of 15 consecutive breaths of the test
  vo2 <- ramp_outliers$VO2[ramp_outliers$protocol_phase == "ramp" & !ramp_outliers$outlier]
  expect_equal(breaths$VO2max_absolute, max(vapply(15:length(vo2), function(i) mean(vo2[(i - 14):i]), numeric(1))))

  breath_bins <- max_of(ramp_outliers, average_method = "bin", average_unit = "breaths", average_length = 15)
  expect_equal(breath_bins$VO2max_absolute, 3541.987813)
  expect_equal(
    breath_bins$VO2max_absolute,
    max(vapply(seq(1, length(vo2) - 14, by = 15), function(i) mean(vo2[i:(i + 14)]), numeric(1)))
  )

  # the longer the average, the lower the highest value
  lengths <- vapply(
    c(10, 30, 60), function(length) max_of(ramp_outliers, average_length = length)$VO2max_absolute, numeric(1)
  )
  expect_true(all(diff(lengths) < 0))

  expect_error(max_of(ramp_outliers, average_length = 5000), "fewer than `average_length` seconds")
  expect_error(max_of(ramp_outliers, average_length = -1), "positive whole number")
  expect_error(max_of(ramp_outliers, average_length = 7.5), "positive whole number")
})

test_that("vo2_max wraps the same steps", {
  expect_silent(
    res <- vo2_max(
      ramp,
      plot = FALSE,
      verbose = FALSE,
      incremental_type = "ramp",
      has_baseline = TRUE,
      baseline_length = 240,
      work_rate_magic = TRUE,
      baseline_intensity = 20,
      ramp_increase = 25
    )
  )
  expect_equal(res$VO2max_absolute, 3541.43528)

  expect_error(vo2_max(data.frame(t = 1)), "read your data")
  expect_error(max_of(ramp), "did not normalize")
  expect_error(max_of(ramp_outliers, rer_column = "RER"), "column RER does not exist")
})

test_that("perform_max works without outlier detection", {
  expect_warning(res <- max_of(ramp_normalized), "did not identify any outliers")
  # all breaths are used
  expect_equal(res$VO2max_absolute, 3493.312966)
})

test_that("HRmax ignores missing heart rate", {
  missing_hr <- ramp_outliers
  missing_hr$HR[1:5] <- NA
  expect_equal(max_of(missing_hr, heart_rate_column = "HR")$HRmax, 193)

  # a column without values gives a missing value
  missing_hr$HR <- missing_hr$R <- NA_real_
  empty <- max_of(missing_hr, heart_rate_column = "HR", rer_column = "R")
  expect_true(is.na(empty$HRmax))
  expect_true(is.na(empty$RERmax))
})

test_that("only the test itself is analysed: recovery is left out", {
  with_recovery <- normalize_ramp(work_rate_magic = TRUE, test_end = 800)
  expect_equal(as.vector(table(with_recovery$protocol_phase)), c(55L, 230L, 105L))
  expect_equal(attr(with_recovery, "test_end"), 560)
  expect_true(all(is.na(with_recovery$work_rate[with_recovery$protocol_phase == "recovery"])))

  res <- suppressWarnings(max_of(with_recovery, heart_rate_column = "HR"))
  expect_equal(res$POpeak, 20 + 25 * 560 / 60)
  expect_equal(res$test_duration, 560)
  expect_equal(res$VO2max_absolute, 3049.975555)
  # the highest heart rate of the file comes later
  expect_lt(res$HRmax, 193)

  expect_error(normalize_ramp(test_end = 200), "after the start of the test")
})

test_that("the plateau of a ramp test is the slope over the final 50 W against the slope before", {
  res <- max_of(ramp_outliers)
  expect_false(res$plateau)
  expect_equal(res$final_increase, 5.917019463)
  expect_equal(res$expected_increase, 11.00195897)

  # by hand: least squares over the final 50 W, and from 200 to 60 W below the peak
  test <- ramp_outliers[ramp_outliers$protocol_phase == "ramp" & !ramp_outliers$outlier, ]
  peak <- max(test$work_rate)
  slope <- function(from, to) {
    unname(coef(lm(VO2 ~ work_rate, test[test$work_rate >= from & test$work_rate <= to, ]))[2])
  }
  expect_equal(res$final_increase, slope(peak - 50, peak))
  expect_equal(res$expected_increase, slope(peak - 200, peak - 60))

  # a fixed cut-off, and another interval
  expect_true(max_of(ramp_outliers, plateau_cutoff = 6)$plateau)
  expect_equal(max_of(ramp_outliers, plateau_interval = 30)$final_increase, slope(peak - 30, peak))
})

test_that("a plateau is found when VO2 levels off, and not when it does not", {
  rising <- analyse_ramp(simulate_ramp())
  expect_false(rising$plateau)
  expect_equal(rising$expected_increase, 10, tolerance = 0.1)

  level <- analyse_ramp(simulate_ramp(flat = 50))
  expect_true(level$plateau)
  expect_lt(abs(level$final_increase), 3)
  expect_message(analyse_ramp(simulate_ramp(flat = 50), verbose = TRUE), "^VO2max: ")

  # a test too short for the definition, and a slow ramp
  short <- vo2_plateau(
    seq(1, 400, by = 2), 50 + seq(1, 400, by = 2) / 4, seq(1, 400, by = 2),
    list(incremental_type = "ramp", ramp_increase = 15)
  )
  expect_true(is.na(short$plateau))
  expect_match(short$note, "too short")
  expect_true(is.na(analyse_ramp(simulate_ramp(rate = 15, peak = 150), rate = 15)$plateau))
  expect_message(
    analyse_ramp(simulate_ramp(rate = 10, peak = 250), rate = 10, verbose = TRUE),
    "derived for ramps of 20 to 40 W/min; this one was 10 W/min"
  )
})

test_that("the plateau of a step test compares the last two completed steps", {
  protocol <- list(incremental_type = "step", step_increase = 30, step_length = 120)
  # five steps of 120 s; VO2 rises by 300 a step
  time <- seq(1, 600, by = 2)
  step_number <- ceiling(time / 120)
  rising <- vo2_plateau(time, 30 * step_number, 1000 + 300 * step_number, protocol)
  expect_false(rising$plateau)
  expect_equal(c(rising$final_increase, rising$expected_increase), c(300, 300))

  # the last step adds 100 only
  level <- vo2_plateau(time, 30 * step_number, 1000 + 300 * pmin(step_number, 4) + 100 * (step_number == 5), protocol)
  expect_true(level$plateau)
  expect_equal(c(level$final_increase, level$expected_increase), c(100, 300))
  expect_false(vo2_plateau(
    time, 30 * step_number, 1000 + 300 * pmin(step_number, 4) + 100 * (step_number == 5), protocol, cutoff = 50
  )$plateau)

  # the test stopped 40 s into the sixth step
  stopped <- seq(1, 640, by = 2)
  number <- ceiling(stopped / 120)
  unfinished <- vo2_plateau(stopped, 30 * number, 1000 + 300 * pmin(number, 5), protocol)
  expect_equal(unfinished$final_increase, 300)
  expect_match(unfinished$note, "last step was not completed")

  expect_match(vo2_plateau(
    time, step_number, step_number, list(incremental_type = "step", step_increase = 20, step_length = 120)
  )$note, "at least 25 W")
  expect_match(
    vo2_plateau(time[time <= 360], step_number[time <= 360], step_number[time <= 360], protocol)$note,
    "four completed steps"
  )

  # the example step test: 25 W every 180 s, VO2 in L/min
  res <- max_of_step(verbose = FALSE)
  expect_equal(res$VO2max_absolute, 3.044826032)
  # the ninth step (250 W) was completed and the tenth sustained for 16 of 180 s (Kuipers et al., 1985)
  expect_equal(res$POpeak, 250 + 25 * 16 / 180)
  expect_false(res$plateau)
  expect_equal(res$final_increase, 0.2253689777)
  expect_equal(attr(res, "units")[["V'O2 (STPD)"]], "l/min")
})

test_that("the messages name the value and the length of the test", {
  expect_message(max_of_step(verbose = TRUE), "VO2peak \\(no plateau\\): 3.045 l/min \\(highest 30 s, rolling\\)")
  expect_message(max_of_step(verbose = TRUE), "The test lasted 27.3 min: 8 to 12 min are usually recommended")

  expect_equal(max_label(TRUE), "VO2max")
  expect_equal(max_label(FALSE), "VO2peak (no plateau)")
  expect_equal(max_label(NA), "VO2peak (plateau not assessed)")
})

test_that("without a work rate the plateau is not assessed", {
  expect_warning(res <- max_of(normalize_ramp()), "did not identify any outliers")
  expect_true(is.na(res$POpeak))
  expect_true(is.na(res$plateau))
  expect_equal(res$VO2max_absolute, 3493.312966)
  expect_message(suppressWarnings(perform_max(normalize_ramp(), plot = FALSE)), "no work rate")
})

test_that("perform_max returns a plot", {
  res <- perform_max(ramp_outliers, plot = TRUE, verbose = FALSE)
  expect_s3_class(res$plot[[1]], "ggplot")
  expect_equal(res$plot[[1]]$labels$title, "VO2peak")
  expect_true(all(c("3,541 ml/min", "highest 30 s, rolling\nno plateau") %in% plot_text(res$plot[[1]])))
  expect_equal(res$plot[[1]]$labels$y, "VO2 (ml/min)")

  no_work_rate <- suppressWarnings(perform_max(normalize_ramp(), plot = TRUE, verbose = FALSE))
  expect_equal(no_work_rate$plot[[1]]$labels$x, "Time (s)")
})

test_that("a verification bout is compared with the incremental test", {
  # the last three minutes of the file stand in for a bout
  res <- vo2_verification(ramp, vo2_max = 3500, bout_start = 740, verbose = FALSE)
  expect_named(res, c(
    "VO2max_incremental", "VO2_verification", "difference", "difference_percent", "bout_duration", "verified",
    "averaging"
  ))
  expect_equal(res$VO2_verification, 3541.43528)
  expect_equal(res$difference, 41.43527951)
  expect_equal(res$difference_percent, 100 * 41.43527951 / 3500)
  expect_equal(res$bout_duration, 180)
  expect_true(res$verified)
  expect_false(vo2_verification(ramp, vo2_max = 3500, bout_start = 740, tolerance = 1, verbose = FALSE)$verified)

  # the result of the incremental test can be given
  incremental <- max_of(ramp_outliers)
  expect_equal(vo2_verification(ramp, incremental, bout_start = 740, verbose = FALSE)$difference, 0)
  expect_warning(
    vo2_verification(ramp, incremental, bout_start = 740, average_length = 20, verbose = FALSE),
    "averaged differently"
  )

  expect_message(vo2_verification(ramp, 3000, bout_start = 840), "more than 3% above it, so the test was not maximal")
  expect_message(vo2_verification(ramp, 4000, bout_start = 840), "under two minutes")
  expect_error(vo2_verification(ramp, 3000, bout_start = 2000), "no breaths between")
  expect_error(vo2_verification(data.frame(t = 1), 3000, bout_start = 1), "read your data")
  expect_error(vo2_verification(ramp, "3000", bout_start = 740), "one positive number")
  expect_error(vo2_verification(ramp, 3000, bout_start = 900, verbose = FALSE), "fewer than `average_length` seconds")
})
