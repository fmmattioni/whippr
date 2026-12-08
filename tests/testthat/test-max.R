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
max_of <- function(.data, ...) perform_max(.data, verbose = FALSE, ...)
step <- read_data(system.file("step_cortex.xlsx", package = "whippr"))
max_of_step <- function(...) {
  vo2_max(
    step, vo2_column = "V'O2 (STPD)", heart_rate_column = "HF", rer_column = "R", incremental_type = "step",
    baseline_length = 120, work_rate_magic = TRUE, baseline_intensity = 0, step_start = 50, step_increase = 25,
    step_length = 180, ...
  )
}

test_that("outliers of the ramp are detected the same", {
  expect_equal(
    as.vector(table(ramp_outliers$protocol_phase, ramp_outliers$outlier)),
    c(54L, 328L, 1L, 7L)
  )
})

test_that("the highest values of the ramp test are the same", {
  res <- max_of(ramp_outliers, vo2_relative_column = "VO2/Kg", heart_rate_column = "HR", rer_column = "R")

  expect_named(res, c(
    "vo2max_absolute", "vo2max_relative", "work_rate_peak", "heart_rate_max", "rer_max", "plateau", "final_increase",
    "expected_increase", "test_duration", "averaging"
  ))
  # the highest 30 consecutive seconds
  expect_equal(res$vo2max_absolute, 3541.43528)
  expect_equal(res$vo2max_relative, 46.17255905)
  expect_equal(res$rer_max, 1.134733934)
  expect_equal(res$averaging, "highest 30 s, rolling")
  # the work rate at the end of the test: 20 W plus 680 s at 25 W/min
  expect_equal(res$work_rate_peak, 20 + 25 * 680 / 60)
  expect_equal(res$test_duration, 680)
  expect_equal(res$heart_rate_max, 193)
  expect_equal(attr(res, "units"), c(
    vo2max_absolute = "mL/min", vo2max_relative = "mL/min/kg", work_rate_peak = "W", heart_rate_max = "beats/min",
    final_increase = "mL/min/W", expected_increase = "mL/min/W", test_duration = "s"
  ))
})

test_that("the average can be in bins or in breaths", {
  bins <- max_of(ramp_outliers, rer_column = "R", average_method = "bin")
  expect_equal(bins$vo2max_absolute, 3513.590319)
  # full bins only
  expect_equal(bins$rer_max, 1.12683158)
  expect_equal(bins$averaging, "highest bin of 30 s")

  breaths <- max_of(ramp_outliers, average_unit = "breaths", average_length = 15)
  expect_equal(breaths$vo2max_absolute, 3561.546315)
  expect_equal(breaths$averaging, "highest 15 breaths, rolling")
  # by hand: the highest mean of 15 consecutive breaths of the test
  vo2 <- ramp_outliers$VO2[ramp_outliers$protocol_phase == "ramp" & !ramp_outliers$outlier]
  expect_equal(breaths$vo2max_absolute, max(vapply(15:length(vo2), function(i) mean(vo2[(i - 14):i]), numeric(1))))

  breath_bins <- max_of(ramp_outliers, average_method = "bin", average_unit = "breaths", average_length = 15)
  expect_equal(breath_bins$vo2max_absolute, 3525.84259)
  expect_equal(
    breath_bins$vo2max_absolute,
    max(vapply(seq(1, length(vo2) - 14, by = 15), function(i) mean(vo2[i:(i + 14)]), numeric(1)))
  )

  # the longer the average, the lower the highest value
  lengths <- vapply(
    c(10, 30, 60), function(length) max_of(ramp_outliers, average_length = length)$vo2max_absolute, numeric(1)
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
      verbose = FALSE,
      incremental_type = "ramp",
      has_baseline = TRUE,
      baseline_length = 240,
      work_rate_magic = TRUE,
      baseline_intensity = 20,
      ramp_increase = 25
    )
  )
  expect_equal(res$vo2max_absolute, 3541.43528)

  expect_error(vo2_max(data.frame(t = 1)), "read your data")
  expect_error(max_of(ramp), "did not normalize")
  expect_error(max_of(ramp_outliers, vo2_relative_column = "VO2/kg"), "column VO2/kg does not exist")
  # the heart rate and the RER are left out when their columns are not there
  absent <- max_of(ramp_outliers, heart_rate_column = "FC", rer_column = "RER")
  expect_true(is.na(absent$heart_rate_max) && is.na(absent$rer_max))
  # and read from "HR" and "R" by default
  expect_equal(max_of(ramp_outliers)$heart_rate_max, 193)
})

test_that("perform_max works without outlier detection", {
  expect_warning(res <- max_of(ramp_normalized), "did not identify any outliers prior to using `perform_max\\(\\)`")
  # all breaths are used
  expect_equal(res$vo2max_absolute, 3493.312966)
})

test_that("heart_rate_max ignores missing heart rate", {
  missing_hr <- ramp_outliers
  missing_hr$HR[1:5] <- NA
  expect_equal(max_of(missing_hr, heart_rate_column = "HR")$heart_rate_max, 193)

  # a column without values gives a missing value
  missing_hr$HR <- missing_hr$R <- NA_real_
  empty <- max_of(missing_hr, heart_rate_column = "HR", rer_column = "R")
  expect_true(is.na(empty$heart_rate_max))
  expect_true(is.na(empty$rer_max))
})

test_that("only the test itself is analysed: recovery is left out", {
  with_recovery <- normalize_ramp(work_rate_magic = TRUE, test_end = 800)
  expect_equal(as.vector(table(with_recovery$protocol_phase)), c(55L, 230L, 105L))
  expect_equal(attr(with_recovery, "test_end"), 560)
  expect_true(all(is.na(with_recovery$work_rate[with_recovery$protocol_phase == "recovery"])))

  res <- suppressWarnings(max_of(with_recovery, heart_rate_column = "HR"))
  expect_equal(res$work_rate_peak, 20 + 25 * 560 / 60)
  expect_equal(res$test_duration, 560)
  expect_equal(res$vo2max_absolute, 3049.975555)
  # the highest heart rate of the file comes later
  expect_lt(res$heart_rate_max, 193)

  expect_error(normalize_ramp(test_end = 200), "after the start of the test")
})

test_that("the plateau of a ramp test is the slope over the final 50 W against the slope before", {
  res <- max_of(ramp_outliers)
  expect_false(res$plateau)
  expect_equal(res$final_increase, 5.917019463)
  expect_equal(res$expected_increase, 10.96543905)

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
  # breaths without VO2 are left out of the lines
  gaps <- simulate_ramp(flat = 50)
  gaps$VO2[c(100, 200, 300)] <- NA
  expect_true(analyse_ramp(gaps)$plateau)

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
  expect_equal(res$vo2max_absolute, 3.044826032)
  # the ninth step (250 W) was completed and the tenth sustained for 16 of 180 s (Kuipers et al., 1985)
  expect_equal(res$work_rate_peak, 250 + 25 * 16 / 180)
  expect_false(res$plateau)
  expect_equal(res$final_increase, 0.2253689777)
  expect_equal(attr(res, "units")[["vo2max_absolute"]], "L/min")
  # per step, not per watt
  expect_equal(attr(res, "units")[["final_increase"]], "L/min")
})

test_that("the messages name the value and the length of the test", {
  expect_message(max_of_step(verbose = TRUE), "VO2peak \\(no plateau\\): 3.045 L/min \\(highest 30 s, rolling\\)")
  expect_message(max_of_step(verbose = TRUE), "The test lasted 27.3 min: 8 to 12 min are usually recommended")

  expect_equal(max_label(TRUE), "VO2max")
  expect_equal(max_label(FALSE), "VO2peak (no plateau)")
  expect_equal(max_label(NA), "VO2peak (plateau not assessed)")
})

test_that("without a work rate the plateau is not assessed", {
  expect_warning(res <- max_of(normalize_ramp()), "did not identify any outliers")
  expect_true(is.na(res$work_rate_peak))
  expect_true(is.na(res$plateau))
  expect_equal(res$vo2max_absolute, 3493.312966)
  expect_message(suppressWarnings(perform_max(normalize_ramp())), "no work rate")
})

test_that("autoplot draws the result of perform_max", {
  res <- max_of(ramp_outliers)
  expect_s3_class(res, "whippr_max")
  plot <- autoplot(res)
  expect_s3_class(plot, "ggplot")
  expect_equal(plot$labels$title, gas_label("VO2peak", bold = TRUE))
  expect_true(all(c("3,541 mL/min", "highest 30 s, rolling\nno plateau") %in% plot_text(plot)))
  expect_equal(plot$labels$y, gas_label("VO2 (mL/min)"))
  # the key of the two slopes names VO2 with its symbol
  expect_true(gas_code("Rise of VO2 per watt") %in% plot_text(plot))

  no_work_rate <- suppressWarnings(max_of(normalize_ramp()))
  expect_equal(autoplot(no_work_rate)$labels$x, "Time (s)")
})

test_that("the label of the highest bin of breaths points at its time", {
  # without a work rate the x-axis is time: the label points at the mean time of the breaths of the highest bin
  binned <- suppressWarnings(max_of(normalize_ramp(), average_method = "bin", average_unit = "breaths"))
  peak_x <- attr(binned, "behind")$peak_x
  # by hand: the bins of 30 breaths of the ramp, each at the mean time of its breaths
  test <- normalize_ramp()
  test <- test[test$protocol_phase == "ramp", ]
  bins <- ceiling(seq_len(nrow(test)) / 30)
  full <- bins < max(bins)
  top <- which.max(tapply(test$VO2[full], bins[full], mean))
  expect_equal(peak_x, mean(test$t[bins == top]))
  # near the end of the ramp, not at the number of a breath
  expect_gt(peak_x, 600)
})

test_that("averaged data are refused with a clear message", {
  averaged <- perform_average(interpolate(ramp_outliers), type = "bin", bins = 10)
  expect_error(max_of(averaged), "needs the breaths of the test")
})

test_that("a verification bout is compared with the incremental test", {
  # the last three minutes of the file stand in for a bout
  res <- vo2_verification(ramp, vo2max = 3500, bout_start = 740, verbose = FALSE)
  expect_named(res, c(
    "vo2max_incremental", "vo2_verification", "difference", "difference_percent", "bout_duration", "verified",
    "averaging"
  ))
  expect_equal(res$vo2_verification, 3541.43528)
  expect_equal(res$difference, 41.43527951)
  expect_equal(res$difference_percent, 100 * 41.43527951 / 3500)
  expect_equal(res$bout_duration, 180)
  expect_true(res$verified)
  expect_false(vo2_verification(ramp, vo2max = 3500, bout_start = 740, tolerance = 1, verbose = FALSE)$verified)

  # the result of the incremental test can be given
  incremental <- max_of(ramp_outliers)
  expect_equal(vo2_verification(ramp, incremental, bout_start = 740, verbose = FALSE)$difference, 0)
  expect_warning(
    vo2_verification(ramp, incremental, bout_start = 740, average_length = 20, verbose = FALSE),
    "averaged differently"
  )

  expect_error(vo2_verification(ramp, 3500, bout_start = 740, vo2_column = "V'O2"), "column V'O2 does not exist")
  expect_message(vo2_verification(ramp, 3000, bout_start = 840), "more than 3% above it, so the test was not maximal")
  expect_message(vo2_verification(ramp, 4000, bout_start = 840), "under two minutes")
  expect_error(vo2_verification(ramp, 3000, bout_start = 2000), "no breaths between")
  expect_error(vo2_verification(data.frame(t = 1), 3000, bout_start = 1), "read your data")
  expect_error(vo2_verification(ramp, "3000", bout_start = 740), "one positive number")
  expect_error(vo2_verification(ramp, 3000, bout_start = 900, verbose = FALSE), "fewer than `average_length` seconds")
})

test_that("breaths without a band or without a VO2 do not break the verification", {
  # a missing VO2 in the bout is left out, and the result does not change
  gap <- ramp
  gap$VO2[which(gap$t >= 760)[1]] <- NA
  expect_equal(vo2_verification(gap, 3500, bout_start = 740, verbose = FALSE)$vo2_verification, 3541.43528)
  # four breaths have no band around them: they are kept, and the bout is too short for a 30-s average
  four <- sort(ramp$t[ramp$t >= 740])[1:4]
  expect_error(
    vo2_verification(ramp, 3500, bout_start = four[1], bout_end = four[4], verbose = FALSE),
    "fewer than `average_length` seconds"
  )
})

test_that("a bout shorter than 2 minutes that stays below the test neither confirms nor refutes it", {
  bout <- simulate_vo2(duration = c(300, 180), work_rate = c(100, 300), seed = 3)
  short <- suppressMessages(vo2_verification(bout, vo2max = 3541, bout_start = 300, bout_end = 400))
  expect_true(is.na(short$verified))
  expect_message(vo2_verification(bout, vo2max = 3541, bout_start = 300, bout_end = 400), "under two minutes")
  # long enough, the same bout counts
  expect_false(is.na(vo2_verification(bout, vo2max = 3541, bout_start = 300, verbose = FALSE)$verified))
})

test_that("the peak work rate of a step test credits the part of the last step that was sustained", {
  # 8 steps of 180 s and 30 W from 50 W, then 100 s at 290 W: Wmax = 260 + 100 / 180 * 30 (Kuipers et al., 1985)
  max_of_steps <- function(duration, work_rate, ...) {
    sim <- suppressMessages(simulate_vo2(duration, work_rate, seed = 2))
    res <- vo2_max(
      sim, incremental_type = "step", baseline_length = 120, work_rate_magic = TRUE, baseline_intensity = 20,
      step_start = 50, step_increase = 30, step_length = 180, verbose = FALSE, ...
    )
    list(result = res, last_breath = max(sim$t[sim$work_rate > 100]) - 120)
  }
  unfinished <- max_of_steps(c(120, rep(180, 8), 100), c(20, seq(50, 260, by = 30), 290))
  # the work rate is read at the last breath, at most 3 s before the end of the test
  expect_equal(unfinished$result$work_rate_peak, 260 + 100 / 180 * 30, tolerance = 3 / 180 * 30 / 276)
  expect_equal(unfinished$result$work_rate_peak, 260 + (unfinished$last_breath - 8 * 180) / 180 * 30)

  # a test that ends with a completed step gives the work rate of that step
  completed <- max_of_steps(c(120, rep(180, 8)), c(20, seq(50, 260, by = 30)))
  expect_equal(completed$result$work_rate_peak, 260, tolerance = 3 / 180 * 30 / 260)

  # a recovery in the file, found from its work rate, does not change the peak work rate
  recovery <- max_of_steps(c(120, rep(180, 8), 100, 300), c(20, seq(50, 260, by = 30), 290, 20))
  expect_equal(recovery$result$work_rate_peak, unfinished$result$work_rate_peak)
  expect_equal(recovery$result$test_duration, unfinished$result$test_duration)
})

test_that("the peak work rate of a ramp test is the work rate of the ramp when the test ended", {
  # 25 W/min from 20 W for 672 s
  sim <- suppressMessages(simulate_vo2(c(240, 672, 300), c(20, 20, 20), c(20, 300, 20), seed = 1))
  res <- vo2_max(
    sim, incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25, verbose = FALSE
  )
  expect_equal(res$work_rate_peak, 300, tolerance = 3 * 25 / 60 / 300)
  expect_equal(res$work_rate_peak, 20 + 25 * res$test_duration / 60)
})

test_that("the secondary criteria are reported with an age, and never used", {
  # nothing changes without an age
  plain <- max_of(ramp_outliers, heart_rate_column = "HR", rer_column = "R")
  expect_null(attr(plain, "secondary_criteria"))

  res <- max_of(ramp_outliers, heart_rate_column = "HR", rer_column = "R", age = 30, lactate = 7.5, rpe = 19)
  expect_true(all(mapply(identical, as.list(res), as.list(plain))))
  criteria <- attr(res, "secondary_criteria")
  expect_named(criteria, c("criterion", "value", "cutoff", "met", "rule", "source"))
  expect_equal(criteria$criterion, c("RERmax", "RERmax", "HRmax", "HRmax", "HRmax", "peak lactate", "RPE"))
  expect_equal(criteria$value, c(rep(res$rer_max, 2), rep(193, 3), 7.5, 19))
  # classical: RER 1.10, within 10 beats/min of 220 - age, 8 mmol/L, RPE 18 (Midgley et al., 2007, Table I);
  # Wagner et al. (2020, Table 2) at age 20 to 39: RER 1.13, 96% of 210 - age, 93% of 208 - 0.7 x age
  expect_equal(criteria$cutoff, c(1.10, 1.13, 180, 0.96 * 180, 0.93 * 187, 8, 18))
  expect_equal(criteria$met, c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE))
  wagner <- "Wagner et al. (2020)"
  expect_equal(criteria$source, c("classical", wagner, "classical", wagner, wagner, "classical", "classical"))
  expect_message(
    perform_max(ramp_outliers, heart_rate_column = NULL, age = 30), "Secondary criteria: 2 of 2 cut-offs met"
  )

  # the other age groups of Wagner et al. (2020), and none from age 70 or under 20
  older <- secondary_criteria(1.08, 150, age = 65)
  expect_equal(older$cutoff, c(1.10, 1.06, 145, 0.99 * 145, 0.89 * (208 - 0.7 * 65)))
  expect_equal(older$met, c(FALSE, TRUE, TRUE, TRUE, TRUE))
  expect_equal(older$rule[c(2, 4, 5)], c("1.06 or more", "99% of 210 - age or more", "89% of 208 - 0.7 x age or more"))
  expect_equal(secondary_criteria(1.2, 170, age = 45)$cutoff, c(1.10, 1.10, 165, 0.99 * 165, 0.92 * 176.5))
  expect_equal(secondary_criteria(1.08, 150, age = 75)$source, c("classical", "classical"))
  expect_equal(secondary_criteria(1.08, 190, age = 18)$cutoff, c(1.10, 192))
  # a value that is not there has no row
  expect_equal(secondary_criteria(1.08, NA, age = 30, lactate = 9)$criterion, c("RERmax", "RERmax", "peak lactate"))
  expect_equal(secondary_criteria(NA_real_, NA_real_, lactate = 9)$met, TRUE)

  # through vo2_max
  wrapped <- vo2_max(
    ramp, age = 30, verbose = FALSE,
    incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25
  )
  expect_equal(nrow(attr(wrapped, "secondary_criteria")), 5)
})
