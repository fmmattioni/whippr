# a ramp test with known gas exchange: 240 s at 50 W, then 30 W/min for 600 s to 350 W, a breath every 2 s.
# VO2 = 0.5 + 0.01 * work rate (L/min, no lag), VCO2 = 0.9 * VO2, VE = 25 * VCO2 + 2 (L/min),
# heart rate = 60 + 0.4 * work rate, breathing frequency = 15 + 0.1 * work rate, tidal volume = VE / frequency.
# With `test_end`, two minutes of recovery at 50 W follow.
simulate_gas <- function(test_end = NULL) {
  time <- seq(2, 240 + 600 + if (is.null(test_end)) 0 else 120, by = 2)
  work_rate <- ifelse(time <= 240 | time > 840, 50, 50 + 0.5 * (time - 240))
  vo2 <- 0.5 + 0.01 * work_rate
  ve <- 25 * 0.9 * vo2 + 2
  rf <- 15 + 0.1 * work_rate
  data <- tibble::tibble(
    t = time, VO2 = 1000 * vo2, VCO2 = 900 * vo2, VE = ve, HR = 60 + 0.4 * work_rate, Rf = rf, VT = ve / rf,
    PetO2 = 100, PetCO2 = 40
  )
  data <- new_whippr_tibble(
    data, list(
      read_data = TRUE, data_status = "raw data", time_column = "t",
      units = c(t = "s", VO2 = "ml/min", VCO2 = "ml/min", VE = "l/min")
    )
  )
  incremental_normalize(
    data, incremental_type = "ramp", baseline_length = 240, test_end = test_end, work_rate_magic = TRUE,
    baseline_intensity = 50, ramp_increase = 30
  )
}

test_that("the FRIEND reference values are those of the paper", {
  expect_equal(dim(friend_reference), c(28L, 15L))
  expect_named(friend_reference, c("mode", "sex", "age_group", "n", "mean", "sd", paste0("p", seq(10, 90, 10))))
  # a few values of tables 3 and 4 of Kaminsky et al. (2022)
  first <- friend_reference[1, ]
  expect_equal(
    unlist(first[c("n", "mean", "sd", "p10", "p50", "p90")]),
    c(n = 1278, mean = 45.2, sd = 11.8, p10 = 28.6, p50 = 46.5, p90 = 58.6)
  )
  last <- friend_reference[28, ]
  expect_equal(c(last$mode, last$sex, last$age_group), c("cycle", "female", "80-89"))
  expect_equal(unlist(last[c("n", "p10", "p90")]), c(n = 27, p10 = 7.8, p90 = 18.1))
  expect_equal(sum(friend_reference$n), 22379)
  # percentiles rise within every group
  percentiles <- as.matrix(friend_reference[paste0("p", seq(10, 90, 10))])
  expect_true(all(apply(percentiles, 1, function(row) all(diff(row) > 0))))

  expect_equal(dim(fatmax_reference), c(10L, 10L))
  expect_equal(fatmax_reference$mean[fatmax_reference$measure == "mfo"], c(0.53, 0.46, 0.35, 0.28, 0.16))
  expect_equal(fatmax_reference$p80[fatmax_reference$measure == "fatmax"], c(63, 58, 58, 57, 70))
})

test_that("a VO2max is placed among the FRIEND values", {
  res <- vo2max_percentile(c(20, 39.7, 41.55, 70), age = 34, sex = "male")
  expect_named(res, c("vo2max", "age_group", "n", "percentile", "position"))
  expect_equal(res$age_group, rep("30-39", 4))
  # 39.7 is the median of men aged 30 to 39 on a treadmill; 41.55 is halfway to the 60th percentile, 43.4
  expect_equal(res$percentile, c(NA, 50, 55, NA))
  expect_equal(
    res$position,
    c("lower than 90% of the group", "higher than 50% of the group", "higher than 55% of the group",
      "higher than 90% of the group")
  )

  # women, on a cycle ergometer: the 30th percentile at 50 to 59 years is 15.2
  expect_equal(vo2max_percentile(15.2, age = 59, sex = "female", mode = "cycle")$percentile, 30)
  # the result of vo2_max()
  expect_equal(vo2max_percentile(data.frame(vo2max_relative = 39.7), age = 30, sex = "male")$percentile, 50)
  # the sex in any case, and never assumed
  expect_equal(vo2max_percentile(39.7, age = 30, sex = "Male")$percentile, 50)
  expect_error(vo2max_percentile(39.7, age = 30), "`sex` must be \"male\" or \"female\"")
  expect_error(vo2max_percentile(39.7, age = 30, sex = "m"), "`sex` must be \"male\" or \"female\"")

  expect_error(vo2max_percentile(40, age = 18, sex = "male"), "ages 20 to 89")
  expect_error(vo2max_percentile(3500, age = 30, sex = "male"), "relative to body mass")
  expect_error(vo2max_percentile("40", age = 30, sex = "male"), "must be numbers")
})

test_that("the indices of a test with known gas exchange are recovered", {
  test <- simulate_gas()
  res <- incremental_indices(
    test, heart_rate_column = "HR", rf_column = "Rf", vo2_get = 2000, vo2_rcp = 3000,
    age = 40, sex = "female", height = 170, heart_rate_rest = 60, mvv = 200
  )
  expect_named(res, c("index", "value", "unit", "predicted"))
  value <- stats::setNames(res$value, res$index)
  predicted <- stats::setNames(res$predicted, res$index)

  vo2_at <- function(work_rate) 0.5 + 0.01 * work_rate
  ## the work rate at the middle of a window that ends with the test, 600 s into the ramp
  in_last <- function(seconds) 350 - 0.5 * (seconds - 1) / 2
  # VE = 25 VCO2 + 2
  expect_equal(value[["VE/VCO2 slope"]], 25, tolerance = 1e-8)
  expect_equal(value[["VE/VCO2 slope, up to the RCP"]], 25, tolerance = 1e-8)
  # the lowest VE/VCO2, 25 + 2 / VCO2, is in the last three 30-s averages
  ratios <- 25 + 2 / (0.9 * vo2_at(50 + 0.5 * c(525.5, 555.5, 585.5)))
  expect_equal(value[["VE/VCO2 nadir"]], mean(ratios), tolerance = 1e-4)
  expect_gt(value[["VE/VCO2 at GET"]], value[["VE/VCO2 nadir"]])
  # VO2 = 0.5 + 0.01 work rate, in mL/min per watt
  expect_equal(value[["dVO2/dWR"]], 10, tolerance = 1e-8)
  # O2 pulse in the last 30 s, which hold the highest VO2
  expect_equal(value[["O2 pulse"]], 1000 * vo2_at(in_last(30)) / (60 + 0.4 * in_last(30)), tolerance = 1e-4)
  expect_equal(value[["peak heart rate"]], 200)
  expect_equal(value[["heart rate reserve used"]], 100 * (200 - 60) / (220 - 40 - 60))
  expect_equal(value[["peak breathing frequency"]], 15 + 0.1 * in_last(10), tolerance = 1e-4)
  expect_equal(value[["breathing reserve"]], 100 * (1 - (22.5 * vo2_at(in_last(30)) + 2) / 200), tolerance = 1e-4)

  # OUES: VO2 in mL/min against log10 VE in L/min, by hand from five-breath averages
  in_test <- test[test$protocol_phase == "ramp", ]
  smooth <- function(x) as.vector(stats::filter(x, rep(1 / 5, 5), sides = 1))[-(1:4)]
  by_hand <- coef(lm(smooth(in_test$VO2) ~ log10(smooth(in_test$VE))))[[2]]
  expect_equal(value[["OUES"]], by_hand)

  # the predicted values of Sun et al. (2002), for a woman of 40 and 170 cm
  expect_equal(predicted[["VE/VCO2 slope, up to the RCP"]], 34.38 + 0.082 * 40 - 0.0723 * 170)
  # their slope ends at the ventilatory compensation point, so the whole-test slope has no predicted value
  expect_true(is.na(predicted[["VE/VCO2 slope"]]))
  expect_equal(predicted[["VE/VCO2 nadir"]], 27.94 + 0.108 * 40 + 0.97 - 0.0376 * 170)
  expect_equal(predicted[["VE/VCO2 at GET"]], 28.25 + 0.105 * 40 + 1.00 - 0.0375 * 170)
  expect_true(is.na(predicted[["OUES"]]))
})

test_that("only the indices whose data and inputs are there are given", {
  basic <- incremental_indices(simulate_gas(), heart_rate_column = NULL)
  expect_equal(basic$index, c("OUES", "OUES, first 90% of the test", "VE/VCO2 slope", "VE/VCO2 nadir", "dVO2/dWR"))
  expect_true(all(is.na(basic$predicted)))
  expect_equal(incremental_indices(simulate_gas(), heart_rate_column = NULL, rf_column = "BF")$index, basic$index)

  # heart rate recovery needs the recovery: here 140 beats/min, against the mean of the last 10 s of the test
  with_recovery <- simulate_gas(test_end = 840)
  with_recovery$HR[with_recovery$protocol_phase == "recovery"] <- 140
  recovery <- incremental_indices(with_recovery)
  expect_equal(recovery$value[recovery$index == "heart rate recovery, 1 min"], 60 + 0.4 * (350 - 0.5 * 4.5) - 140)
  expect_false("heart rate recovery, 1 min" %in% incremental_indices(simulate_gas())$index)

  # a heart rate of zero throughout is not recorded, and neither is a column that is not there
  no_heart_rate <- simulate_gas()
  no_heart_rate$HR <- 0
  expect_equal(incremental_indices(no_heart_rate)$index, basic$index)
  expect_equal(incremental_indices(simulate_gas(), heart_rate_column = "FC")$index, basic$index)
  expect_equal(incremental_indices(simulate_gas(), sex = "Female", age = 40, height = 170)$predicted[4],
               27.94 + 0.108 * 40 + 0.97 - 0.0376 * 170)
  expect_error(incremental_indices(simulate_gas(), sex = "f"), "`sex` must be")

  expect_error(incremental_indices(read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))), "did not normalize")
  expect_error(incremental_indices(simulate_gas(), ve_column = "V'E"), "column V'E does not exist")
  expect_error(incremental_indices(simulate_gas(), vo2_rcp = 9000), "is not reached during the ramp")
  # averaged data have no protocol phase
  averaged <- perform_average(interpolate(simulate_gas()), type = "bin", bins = 10)
  expect_error(incremental_indices(averaged), "needs the breaths of the test")
})

test_that("a heart rate of 0 is a missing heart rate", {
  # three breaths in the last 30 s of the test, and the first minute of the baseline, without a heart rate
  zeros <- simulate_gas()
  zeros$HR[c(which(zeros$t > 570)[c(1, 4, 7)], 1:30)] <- 0
  value <- function(data, index) {
    res <- incremental_indices(data)
    res$value[res$index == index]
  }
  # the breaths left are on the line, so the values do not change
  expect_equal(value(zeros, "O2 pulse"), value(simulate_gas(), "O2 pulse"), tolerance = 1e-4)
  expect_equal(value(zeros, "peak heart rate"), 200)

  # heart rate recovery: the end of the test is the mean of the heart rates recorded in its last 10 s, here up to
  # 594 s, the last breath with a heart rate
  with_recovery <- simulate_gas(test_end = 840)
  with_recovery$HR[with_recovery$protocol_phase == "recovery"] <- 140
  with_recovery$HR[with_recovery$t > 595 & with_recovery$t <= 600] <- 0
  expect_equal(value(with_recovery, "heart rate recovery, 1 min"), 60 + 0.4 * (50 + 0.5 * 592.5) - 140)

  # the nine-panel plot: the O2 pulse has no infinite value, so its axis is scaled to it
  pulse <- plot_wasserman(zeros)$patches$plots[[2]]$data$o2_pulse
  expect_true(all(is.finite(range(pulse, na.rm = TRUE))))
})

test_that("each index is drawn on the data it comes from", {
  res <- incremental_indices(
    simulate_gas(), heart_rate_column = "HR", rf_column = "Rf", vo2_get = 2000, vo2_rcp = 3000,
    age = 40, sex = "female", height = 170, heart_rate_rest = 60, mvv = 200
  )
  expect_s3_class(res, "whippr_indices")
  expect_true(all(c("smoothed", "on_ramp", "mvv", "age") %in% names(attr(res, "behind"))))
  # eight panels: patchwork keeps the last one apart from the others
  plot <- autoplot(res)
  expect_s3_class(plot, "patchwork")
  expect_length(plot$patches$plots, 7)
  texts <- panels_text(plot)
  expect_true(all(c("10 mL/min per W", "220 - age: 180", "200 beats/min", "MVV 200 L/min") %in% texts))

  # without heart rate, breathing frequency and MVV: OUES, VE/VCO2, its nadir and dVO2/dWR
  expect_length(autoplot(incremental_indices(simulate_gas(), heart_rate_column = NULL))$patches$plots, 3)
})

test_that("the indices of the example ramp test are the same", {
  ramp <- incremental_normalize(
    read_data(system.file("ramp_cosmed.xlsx", package = "whippr")), "ramp", baseline_length = 240,
    test_end = 900, work_rate_magic = TRUE, baseline_intensity = 20, ramp_increase = 25
  )
  ramp <- detect_outliers(ramp, test_type = "incremental", verbose = FALSE)
  res <- incremental_indices(
    ramp, heart_rate_column = "HR", vo2_get = 2000, vo2_rcp = 2900, age = 30, sex = "male", height = 180
  )
  value <- stats::setNames(res$value, res$index)
  expect_equal(
    unname(value[c(
      "OUES", "VE/VCO2 slope", "VE/VCO2 slope, up to the RCP", "VE/VCO2 nadir", "VE/VCO2 at GET", "dVO2/dWR", "O2 pulse"
    )]),
    c(3300.81802, 37.23319, 31.27365, 26.60341, 27.54307, 10.76577, 18.80796),
    tolerance = 1e-6
  )
})

# a cycling step test with known gas exchange: 120 s of baseline, then six steps of 180 s and 40 W from 80 W;
# VO2 = 0.3 + 0.0115 * work rate (L/min) and an RER of 0.9, then 1.05 in the last step
simulate_steps <- function(work_rates = seq(80, 280, 40), speeds = FALSE) {
  time <- seq(2, 120 + length(work_rates) * 180, by = 2)
  step <- pmax(ceiling((time - 120) / 180), 0)
  load <- ifelse(step == 0, 30, work_rates[pmax(step, 1)])
  vo2 <- if (speeds) 0.2 * load * 70 / 60 * 3.5 / 3.5 else 0.3 + 0.0115 * load
  rer <- ifelse(step == length(work_rates), 1.05, 0.9)
  data <- tibble::tibble(t = time, VO2 = vo2, VCO2 = rer * vo2)
  data <- new_whippr_tibble(
    data, list(
      read_data = TRUE, data_status = "raw data", time_column = "t", units = c(t = "s", VO2 = "l/min", VCO2 = "l/min")
    )
  )
  incremental_normalize(
    data, incremental_type = "step", baseline_length = 120, work_rate_magic = TRUE, baseline_intensity = 30,
    step_start = work_rates[1], step_increase = diff(work_rates)[1], step_length = 180
  )
}

test_that("gross and delta efficiency are recovered", {
  expect_message(res <- cycling_efficiency(simulate_steps()), "Delta efficiency: .*from 5 steps \\(80 to 240 W\\)")
  expect_named(res, c("step", "work_rate", "vo2", "rer", "energy_expenditure", "gross_efficiency", "valid"))
  expect_equal(res$work_rate, seq(80, 280, 40))
  expect_equal(res$valid, c(rep(TRUE, 5), FALSE))

  # by hand: the energy of Jeukendrup and Wallis (2005) at an RER of 0.9, in watts
  energy <- substrate_oxidation(data.frame(
    VO2 = 0.3 + 0.0115 * res$work_rate, VCO2 = 0.9 * (0.3 + 0.0115 * res$work_rate)
  ))$energy_expenditure * 4184 / 60
  expect_equal(res$energy_expenditure[1:5], energy[1:5])
  expect_equal(res$gross_efficiency[1:5], 100 * res$work_rate[1:5] / energy[1:5])
  # at a constant RER the energy rises in proportion to VO2: delta efficiency from its slope
  expect_equal(attr(res, "delta_efficiency"), 100 / ((energy[5] - energy[1]) / 160))
  # in the range of Moseley and Jeukendrup (2001)
  expect_true(all(res$gross_efficiency[1:5] > 15 & res$gross_efficiency[1:5] < 25))

  expect_message(cycling_efficiency(simulate_steps(seq(80, 160, 40))), "at least three steps")
  expect_error(cycling_efficiency(simulate_gas()), "for step tests")
  expect_error(cycling_efficiency(simulate_steps(), vco2_column = "CO2"), "column CO2 does not exist")
})

test_that("running economy is given as oxygen cost and energy cost", {
  # speeds of 10 to 15 km/h; VO2 = 3.5 mL/kg/min per km/h for 70 kg: 210 mL/kg/km at every speed
  test <- simulate_steps(10:15)
  test$VO2 <- ifelse(test$protocol_phase == "step", 3.5 * test$step_work_rate * 70 / 1000, 0.5)
  test$VCO2 <- 0.85 * test$VO2
  res <- running_economy(test, body_mass = 70)
  expect_named(res, c("step", "speed", "vo2", "rer", "oxygen_cost", "energy_cost", "valid"))
  expect_equal(res$speed, 10:15)
  expect_equal(res$oxygen_cost, rep(210, 6))
  energy <- substrate_oxidation(data.frame(VO2 = res$vo2, VCO2 = 0.85 * res$vo2))$energy_expenditure
  expect_equal(res$energy_cost, energy / 70 / (res$speed / 60))

  expect_error(running_economy(test), "`body_mass` must be one number")
})

test_that("the nine-panel plot of Wasserman is drawn", {
  plot <- plot_wasserman(simulate_gas(), mvv = 200)
  expect_s3_class(plot, "patchwork")
  expect_length(plot$patches$plots, 8)
  # the panels are numbered, and the gases are written with their symbols
  first <- plot$patches$plots[[1]]
  expect_equal(first$labels$title, gas_label("1. VO2 and VCO2", bold = TRUE))
  expect_true(all(c(gas_code("VO2"), gas_code("VCO2")) %in% plot_text(first)))
  expect_equal(plot$patches$plots[[3]]$labels$x, gas_label("VO2 (L/min)"))

  # without heart rate, end-tidal pressures and tidal volume: panels 2, 7 and 9 are left out
  fewer <- plot_wasserman(simulate_gas(), heart_rate_column = "FC", peto2_column = "x", vt_column = "y")
  expect_length(fewer$patches$plots, 5)

  # the values to look for are drawn on the panels: the predicted heart rate only with the age
  texts <- panels_text(plot)
  expect_true(all(c("MVV", "85% of MVV", "1.1", "35", "40", "90") %in% texts))
  expect_false(any(grepl("0.72 age", texts)))
  # Jones et al. (1985): 202 - 0.72 * 40 = 173.2
  expect_true("202 - 0.72 age: 173" %in% panels_text(plot_wasserman(simulate_gas(), age = 40)))
  # panel 1: the measured rise of VO2 per watt of a ramp, against the grey line of 10 mL/min per W
  expect_true(all(
    c(gas_code("VO2 per watt 10.0", bold = TRUE), "mL/min per W", "grey line: 10") %in% plot_text(first)
  ))
  steps <- simulate_gas()
  attr(steps, "incremental_type") <- "step"
  expect_false(any(grepl("per watt", plot_text(plot_wasserman(steps)$patches$plots[[1]]))))

  expect_error(plot_wasserman(simulate_gas(), ve_column = "V'E"), "needs at least VO2, VCO2 and VE")

  # end-tidal pressures in kPa are drawn in mmHg, and VE in mL/min in L/min
  kpa <- simulate_gas()
  kpa$PetO2 <- kpa$PetO2 / 7.50062
  kpa$VE <- 1000 * kpa$VE
  attr(kpa, "units")[c("PetO2", "VE")] <- c("kPa", "mL/min")
  converted <- plot_wasserman(kpa)
  pressures <- converted$patches$plots[[7]]
  expect_equal(pressures$labels$y, "Pressure (mmHg)")
  expect_equal(pressures$data$peto2, plot$patches$plots[[7]]$data$peto2)
  expect_equal(converted$patches$plots[[1]]$data$ve, first$data$ve)
  expect_error(plot_wasserman(read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))), "did not normalize")
})

test_that("the efficiency plot draws the line of delta efficiency and names the steps left out", {
  res <- cycling_efficiency(simulate_steps(), verbose = FALSE)
  expect_s3_class(res, "whippr_efficiency")
  plot <- autoplot(res)
  expect_s3_class(plot, "ggplot")
  texts <- plot_text(plot)
  expect_true(sprintf("%.1f%%", attr(res, "delta_efficiency")) %in% texts)
  expect_true("delta efficiency\n1 / slope, 5 steps" %in% texts)
  expect_true("RER above 1:\nleft out of the line" %in% texts)
  # the gross efficiency of each step is written under it
  expect_true(all(sprintf("%.1f%%", res$gross_efficiency[-1]) %in% texts))
  # the line of delta efficiency runs over the valid steps, in the color of the answer
  line <- plot$layers[[1]]
  expect_equal(c(line$data$x, line$data$xend), c(80, 240))
  expect_equal(line$aes_params$colour, whippr_colours()[["accent"]])

  # too few valid steps: the steps without a line
  few <- autoplot(cycling_efficiency(simulate_steps(seq(80, 160, 40)), verbose = FALSE))
  expect_false(any(grepl("delta efficiency", plot_text(few))))
  expect_true(any(grepl("RER above 1", plot_text(few))))
  # when every step is valid, none is said to be left out
  all_valid <- simulate_steps()
  all_valid$VCO2 <- 0.9 * all_valid$VO2
  expect_false(any(grepl("RER above 1", plot_text(autoplot(cycling_efficiency(all_valid, verbose = FALSE))))))
})

test_that("the economy plot draws the energy cost and the oxygen cost of each step", {
  test <- simulate_steps(10:15)
  test$VO2 <- ifelse(test$protocol_phase == "step", 3.5 * test$step_work_rate * 70 / 1000, 0.5)
  test$VCO2 <- ifelse(test$step_work_rate == 15, 1.05, 0.85) * test$VO2
  res <- running_economy(test, body_mass = 70)
  expect_s3_class(res, "whippr_economy")
  plot <- autoplot(res)
  expect_s3_class(plot, "patchwork")
  energy <- plot$patches$plots[[1]]
  expect_equal(energy$labels$title, "Running economy")
  expect_true(all(c(formatC(res$energy_cost, format = "f", digits = 3), "RER above 1") %in% plot_text(energy)))
  # the last step, with an RER above 1, is drawn in the color of what is left out
  expect_equal(
    energy$layers[[2]]$aes_params$colour,
    whippr_colours()[c(rep("accent", 5), "outlier")] |> unname()
  )
  expect_equal(plot$labels$y, gas_label("O2 cost (mL/kg/km)"))
  expect_true("210" %in% plot_text(plot))
})

test_that("the percentile plot draws the value on the distribution of its reference group", {
  res <- vo2max_percentile(c(22, 43, 60), age = 34, sex = "male")
  expect_s3_class(res, "whippr_percentile")
  expect_equal(attr(res, "reference")$age_group, "30-39")
  plot <- autoplot(res)
  expect_s3_class(plot, "ggplot")
  # a bell curve, with the nine tabulated percentiles drawn as lines under it
  reference <- friend_reference[friend_reference$mode == "treadmill" & friend_reference$sex == "male", ][2, ]
  edges <- unname(unlist(reference[paste0("p", seq(10, 90, 10))]))
  expect_equal(plot$layers[[3]]$data$x, edges)
  # several values: no area is shaded
  expect_equal(nrow(plot$layers[[2]]$data), 0)
  expect_equal(plot$labels$title, gas_label("VO2max among the FRIEND reference values", bold = TRUE))
  expect_match(plot$labels$subtitle, "^Men aged 30 to 39, treadmill, n = 1,473")
  texts <- plot_text(plot)
  expect_true(all(c("below the 10th percentile", "above the 90th percentile") %in% texts))
  expect_true(paste0(round(res$percentile[2]), "th percentile") %in% texts)
  expect_true("43.0 mL/kg/min: higher than 59% of the group" %in% texts)

  # one value: the shaded area left of it, with the 10% below the first bar, is its percentile
  placed <- vo2max_percentile(30, age = 52, sex = "female", mode = "cycle")
  one <- autoplot(placed)
  expect_match(one$labels$subtitle, "^Women aged 50 to 59, cycle ergometer")
  expect_true("above the 90th percentile" %in% plot_text(one))
  inside <- vo2max_percentile(41.55, age = 34, sex = "male")
  drawn <- autoplot(inside)
  share <- function(data) sum(diff(data$x) * (utils::head(data$y, -1) + utils::tail(data$y, -1)) / 2)
  expect_equal(max(drawn$layers[[2]]$data$x), 41.55)
  expect_equal(100 * share(drawn$layers[[2]]$data) / share(drawn$layers[[1]]$data), inside$percentile, tolerance = 0.05)
})

test_that("the bell curve of each reference group lies close to its nine percentiles", {
  for (i in seq_len(nrow(friend_reference))) {
    group <- friend_reference[i, ]
    age <- as.numeric(substr(group$age_group, 1, 2))
    curve <- autoplot(vo2max_percentile(30, age = age, sex = group$sex, mode = group$mode))$layers[[1]]$data
    below <- c(0, cumsum(diff(curve$x) * (utils::head(curve$y, -1) + utils::tail(curve$y, -1)) / 2))
    drawn <- stats::approx(below / max(below), curve$x, seq(0.1, 0.9, 0.1))$y
    tabulated <- unname(unlist(group[paste0("p", seq(10, 90, 10))]))
    # the fit is within 0.4 and 1.8 mL/kg/min; the drawn curve leaves out its tails below 1% of its peak
    expect_lt(max(abs(drawn - tabulated)), if (group$mode == "treadmill") 0.6 else 2.1)
    expect_gt(min(curve$x), 0)
  }
})

test_that("the threshold plot draws each variable against VO2, without the start of the test", {
  test <- simulate_gas()
  plot <- plot_thresholds(test, vo2_get = 1500, vo2_rcp = 2000)
  expect_s3_class(plot, "patchwork")
  # eight panels: patchwork keeps the last one apart from the others
  expect_length(plot$patches$plots, 7)
  # the first minute of the ramp and the baseline are left out: the ramp starts at 50 W, 1000 mL/min
  first <- plot$patches$plots[[1]]
  expect_equal(min(first$data$vo2), 1000 + 10 * 0.5 * 60)
  expect_equal(first$data$eq_o2[1], test$VE[test$t == 60] / (test$VO2[test$t == 60] / 1000))

  # without end-tidal pressures, their panels are left out; a lactate column adds one
  test$La <- 1
  expect_length(plot_thresholds(test, peto2_column = "x", petco2_column = "y", lactate_column = "La")$patches$plots, 6)
  # on the VE-VCO2 panel, the thresholds are drawn at their VCO2: here VCO2 is 0.9 times VO2
  lines <- plot$layers[[1]]$data
  expect_equal(unname(lines$xintercept), c(1350, 1800), tolerance = 1e-3)
  # its VCO2 axis is red; the VO2 axes are not
  red <- whippr_colours()[["outlier"]]
  expect_equal(plot$theme$axis.title.x$colour, red)
  expect_null(first$theme$axis.title.x$colour)

  # averaged data have no protocol phase: all their rows are the test, after the first minute
  binned <- perform_average(test[test$protocol_phase == "ramp", ], type = "bin", bins = 30)
  averaged <- plot_thresholds(binned)
  expect_equal(nrow(averaged$patches$plots[[1]]$data), sum(binned$t >= 60))
  expect_error(plot_thresholds(test, ve_column = "V'E"), "needs VO2, VCO2 and VE")
  # VE in mL/min gives the same ventilatory equivalents, in L/min
  in_ml <- test
  in_ml$VE <- 1000 * in_ml$VE
  attr(in_ml, "units")[["VE"]] <- "mL/min"
  expect_equal(plot_thresholds(in_ml)$patches$plots[[1]]$data, plot_thresholds(test)$patches$plots[[1]]$data)
  expect_error(plot_thresholds(read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))), "did not normalize")
})
