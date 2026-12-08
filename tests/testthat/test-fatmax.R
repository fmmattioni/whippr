test_that("substrate oxidation matches the worked example of Jeukendrup and Wallis (2005)", {
  # their table 3: VO2 2.500 and VCO2 2.250 L/min, no protein oxidation
  example <- data.frame(VO2 = 2.5, VCO2 = 2.25)
  rates <- function(...) {
    res <- substrate_oxidation(example, ...)
    round(c(res$carbohydrate_oxidation, res$fat_oxidation), 2)
  }
  expect_equal(rates(), c(2.07, 0.41))
  expect_equal(rates(intensity = "low"), c(2.12, 0.41))
  expect_equal(rates(equation = "frayn"), c(2.21, 0.42))
  expect_equal(rates(equation = "peronnet"), c(2.25, 0.41))

  res <- substrate_oxidation(example)
  expect_named(
    res, c("VO2", "VCO2", "rer", "fat_oxidation", "carbohydrate_oxidation", "energy_expenditure", "fat_energy")
  )
  expect_equal(res$rer, 0.9)
  # their energy equations (table 5): 0.550 VCO2 + 4.471 VO2, and 0.575 VCO2 + 4.435 VO2 at low intensity
  expect_equal(res$energy_expenditure, 0.550 * 2.25 + 4.471 * 2.5, tolerance = 1e-3)
  expect_equal(
    substrate_oxidation(example, intensity = "low")$energy_expenditure, 0.575 * 2.25 + 4.435 * 2.5, tolerance = 1e-3
  )
  expect_equal(res$fat_energy, 100 * 9.75 * res$fat_oxidation / res$energy_expenditure)
  # Frayn (1983) counts the carbohydrate as glucose: 3.74 kcal per gram (Jeukendrup and Wallis, 2005, table 1)
  frayn <- substrate_oxidation(example, equation = "frayn")
  expect_equal(frayn$energy_expenditure, 9.75 * frayn$fat_oxidation + 3.74 * frayn$carbohydrate_oxidation)

  # nitrogen excretion takes protein oxidation into account: 14.4 g/day is 0.01 g/min, and the term of carbohydrate
  # is 2.37 n (their table 3)
  with_protein <- substrate_oxidation(example, urinary_nitrogen = 14.4)
  expect_equal(with_protein$fat_oxidation, res$fat_oxidation - 1.77 * 0.01)
  expect_equal(with_protein$carbohydrate_oxidation, res$carbohydrate_oxidation - 2.37 * 0.01)
  # 2.37 is what their equations 1 to 6 give: the rates use the oxygen and the CO2 that were measured
  # (0.8117 c + 2.0092 f + 5.48 n of O2, 0.8086 c + 1.4136 f + 4.42 n of CO2)
  expect_equal(
    0.8117 * with_protein$carbohydrate_oxidation + 2.0092 * with_protein$fat_oxidation + 5.48 * 0.01, 2.5,
    tolerance = 2e-3
  )
  expect_equal(
    0.8086 * with_protein$carbohydrate_oxidation + 1.4136 * with_protein$fat_oxidation + 4.42 * 0.01, 2.25,
    tolerance = 2e-3
  )
  expect_equal(
    substrate_oxidation(example, equation = "frayn", urinary_nitrogen = 14.4)$carbohydrate_oxidation,
    substrate_oxidation(example, equation = "frayn")$carbohydrate_oxidation - 2.87 * 0.01
  )
  expect_warning(
    peronnet <- substrate_oxidation(example, equation = "peronnet", urinary_nitrogen = 14.4), "no protein term"
  )
  expect_equal(peronnet$fat_oxidation, substrate_oxidation(example, equation = "peronnet")$fat_oxidation)
  # a number of g/min, or of mg/day, is not a number of g/day
  expect_error(substrate_oxidation(example, urinary_nitrogen = 0.01), "g/day")
  expect_error(substrate_oxidation(example, urinary_nitrogen = 12000), "g/day")
  expect_error(substrate_oxidation(example, urinary_nitrogen = -1), "g/day")
})

test_that("substrate oxidation handles units, high ratios and the data of a file", {
  # mL/min gives the same as L/min
  expect_equal(
    substrate_oxidation(data.frame(VO2 = 2500, VCO2 = 2250))$fat_oxidation,
    substrate_oxidation(data.frame(VO2 = 2.5, VCO2 = 2.25))$fat_oxidation
  )

  # VCO2 above VO2: no fat oxidation, and no more carbohydrate than the VO2 can burn (0.8117 L of O2 per g, Jeukendrup
  # and Wallis, 2005, equation 2); the ratio stays as measured
  high <- substrate_oxidation(data.frame(VO2 = 3, VCO2 = 3.3))
  expect_equal(c(high$rer, high$fat_oxidation, high$fat_energy), c(1.1, 0, 0))
  expect_equal(high$carbohydrate_oxidation * 0.8117, 3, tolerance = 2e-3)
  # a ratio below 0.7: no carbohydrate oxidation, and no more fat than the VO2 can burn (2.0092 L of O2 per g)
  low <- substrate_oxidation(data.frame(VO2 = 1, VCO2 = 0.65))
  expect_equal(c(low$rer, low$carbohydrate_oxidation, low$fat_energy), c(0.65, 0, 100))
  expect_equal(low$fat_oxidation * 2.0092, 1, tolerance = 2e-3)
  # beyond the ends of its range, every set gives the energy of fat alone or carbohydrate alone
  for (equation in c("jeukendrup", "frayn", "peronnet")) {
    ends <- substrate_oxidation(data.frame(VO2 = 1, VCO2 = c(0.5, 0.65, 1.1, 1.3)), equation = equation)
    expect_equal(ends$energy_expenditure[1], ends$energy_expenditure[2])
    expect_equal(ends$energy_expenditure[3], ends$energy_expenditure[4])
  }

  df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
  res <- substrate_oxidation(df)
  expect_s3_class(res, "whippr")
  expect_equal(nrow(res), nrow(df))
  expect_equal(res$rer, df$VCO2 / df$VO2)
  expect_equal(res$fat_oxidation, pmax(1.695 * df$VO2 - 1.701 * df$VCO2, 0) / 1000)

  expect_error(substrate_oxidation(1:3), "data frame")
  expect_error(substrate_oxidation(df, vco2_column = "CO2"), "column CO2 does not exist")
  # a VO2 per kg is not a VO2 to burn fuel with
  cortex <- read_data(system.file("step_cortex.xlsx", package = "whippr"))
  expect_error(substrate_oxidation(cortex, "V'O2/kg", "V'CO2"), "per kg")
})

test_that("the totals of a bout are the areas under the rates", {
  # 10 minutes of the worked example of Jeukendrup and Wallis (2005): VO2 2.5 and VCO2 2.25 L/min
  bout <- new_whippr_tibble(
    tibble::tibble(t = seq(0, 600, by = 5), VO2 = 2.5, VCO2 = 2.25),
    list(time_column = "t", units = c(t = "s", VO2 = "l/min", VCO2 = "l/min"))
  )
  rates <- substrate_oxidation(data.frame(VO2 = 2.5, VCO2 = 2.25))
  totals <- substrate_totals(substrate_oxidation(bout))
  expect_s3_class(totals, "tbl_df")
  expect_named(totals, c("duration", "fat", "carbohydrate", "energy", "fat_energy", "rer"))
  expect_equal(totals$duration, 10)
  expect_equal(
    c(totals$fat, totals$carbohydrate, totals$energy),
    10 * c(rates$fat_oxidation, rates$carbohydrate_oxidation, rates$energy_expenditure)
  )
  expect_equal(c(totals$fat_energy, totals$rer), c(rates$fat_energy, 0.9))

  # VO2 rising in a straight line at an RER of 0.85: the rates are straight lines too, so the trapezoids are exact.
  # From 120 to 480 s, VO2 goes from 1.2 to 1.8 L/min, 1.5 on average, for 6 minutes
  ramp <- bout
  ramp$VO2 <- 1 + ramp$t / 600
  ramp$VCO2 <- 0.85 * ramp$VO2
  totals <- substrate_totals(substrate_oxidation(ramp), from = 120, to = 480)
  expect_equal(totals$duration, 6)
  expect_equal(totals$fat, 6 * 1.5 * (1.695 - 1.701 * 0.85))
  expect_equal(totals$carbohydrate, 6 * 1.5 * (4.210 * 0.85 - 2.962))
  expect_equal(totals$rer, 0.85)
  # the breaths left out as outliers are bridged by a straight line: the same areas here
  ramp$outlier <- ramp$t %in% c(200, 205, 300)
  expect_equal(substrate_totals(substrate_oxidation(ramp), from = 120, to = 480), totals)
  # the rows need not be in time order
  shuffled <- substrate_oxidation(ramp)[rev(seq_len(nrow(ramp))), ]
  expect_equal(substrate_totals(shuffled, from = 120, to = 480), totals)

  expect_error(substrate_totals(rates), "must be the result of `substrate_oxidation\\(\\)`")
  expect_error(substrate_totals(substrate_oxidation(bout), from = 700), "fewer than two rows")
})

test_that("the values of the completed steps are averaged", {
  breaths <- data.frame(time = seq(2, 400, by = 2), vo2 = seq(2, 400, by = 2))
  steps <- step_values(breaths, step_length = 120)
  # three completed steps; the last 60 s of each
  expect_equal(steps$step, 1:3)
  expect_equal(steps$vo2, c(mean(seq(62, 120, 2)), mean(seq(182, 240, 2)), mean(seq(302, 360, 2))))
  expect_false(attr(steps, "all_completed"))

  expect_true(attr(step_values(breaths[breaths$time <= 358, ], 120), "all_completed"))
  # a test that stopped in its first step has no completed step
  expect_equal(nrow(step_values(breaths[breaths$time <= 60, ], 120)), 0)
  expect_equal(step_values(breaths, 120, last = 20)$vo2[1], mean(seq(102, 120, 2)))
})

test_that("Fatmax is found from a test with a known fat oxidation", {
  test <- simulate_fatmax()
  expect_message(
    res <- fatmax(test, vo2max = 3.6),
    "Maximal fat oxidation: 0.40 g/min at a VO2 of 1.2[0-9]* \\(90 W\\)"
  )

  expect_s3_class(res, "whippr_fatmax")
  expect_named(res, c("marker", "vo2", "percent_vo2max", "work_rate", "heart_rate", "fat_oxidation"))
  expect_equal(
    attr(res, "units"),
    c(vo2 = "L/min", percent_vo2max = "%", work_rate = "W", heart_rate = "beats/min", fat_oxidation = "g/min")
  )
  expect_equal(
    res$marker, c("Fatmax", "Fatmax zone, lower", "Fatmax zone, upper", "Fatmax (measured)", "Fatmin", "Crossover")
  )
  marker <- function(name) as.data.frame(res)[res$marker == name, ]

  # the polynomial is highest at a VO2 of 1.2 L/min, with 0.4 g/min
  top <- marker("Fatmax")
  expect_equal(top$vo2, 1.2, tolerance = 1e-3)
  expect_equal(top$fat_oxidation, 0.4, tolerance = 1e-4)
  expect_equal(top$percent_vo2max, 100 * top$vo2 / 3.6)
  # the second step (1.2 L/min) was at 90 W, with a heart rate of 104
  expect_equal(c(top$work_rate, top$heart_rate), c(90, 104), tolerance = 1e-3)

  # the zone: where fat oxidation is 90% of the maximum
  zone <- c(marker("Fatmax zone, lower")$vo2, marker("Fatmax zone, upper")$vo2)
  upper <- uniroot(function(v) fat_of(v) - 0.36, c(1.2, 3))$root
  # at the first step (0.9 L/min) fat oxidation is 0.38 g/min, inside the zone: the zone starts with the test
  expect_equal(zone, c(0.9, upper), tolerance = 2e-3)
  expect_equal(marker("Fatmax zone, upper")$fat_oxidation, 0.36, tolerance = 2e-3)

  # the highest measured step is the same here
  expect_equal(
    c(marker("Fatmax (measured)")$vo2, marker("Fatmax (measured)")$fat_oxidation), c(1.2, 0.4), tolerance = 1e-4
  )

  steps <- attr(res, "steps")
  expect_equal(steps$vo2, 0.6 + 0.3 * 1:9)
  expect_equal(steps$fat_oxidation[1:7], fat_of(steps$vo2[1:7]))
  expect_equal(steps$fat_oxidation[8:9], c(0, 0))

  # Fatmin: the ratio reaches 1 between the seventh and the eighth step
  by_hand <- 2.7 + (1 - steps$rer[7]) / (1.05 - steps$rer[7]) * 0.3
  expect_equal(marker("Fatmin")$vo2, by_hand)
  expect_equal(marker("Fatmin")$fat_oxidation, 0)

  # crossover: half of the energy from fat, between two steps
  below <- which(steps$fat_energy <= 50)[1]
  crossover <- steps$vo2[below - 1] +
    (50 - steps$fat_energy[below - 1]) / (steps$fat_energy[below] - steps$fat_energy[below - 1]) * 0.3
  expect_equal(marker("Crossover")$vo2, crossover)
  expect_gt(marker("Crossover")$vo2, top$vo2)

  expect_s3_class(autoplot(res), "ggplot")
})

test_that("Fatmax takes the options and the result of vo2_max()", {
  test <- simulate_fatmax()
  silent <- function(...) fatmax(test, verbose = FALSE, ...)

  expect_true(all(is.na(silent()$percent_vo2max)))
  expect_equal(silent(vo2max = data.frame(vo2max_absolute = 3.6))$percent_vo2max[1], 100 * 1.2 / 3.6, tolerance = 1e-3)
  # a VO2max that is not known gives no percentage
  expect_true(all(is.na(fatmax(test, vo2max = NA)$percent_vo2max)))
  # the heart rate is left out when there is none
  expect_true(all(is.na(silent(heart_rate_column = NULL)$heart_rate)))
  test$HR <- 0
  expect_true(all(is.na(silent()$heart_rate)))

  # a wider zone
  wide <- silent(zone = 0.2)
  expect_equal(wide$fat_oxidation[3], 0.32, tolerance = 2e-3)

  # another set of equations gives a slightly different fat oxidation from the same gases
  expect_false(isTRUE(all.equal(silent(equation = "frayn")$fat_oxidation[1], silent()$fat_oxidation[1])))
  # the window that is averaged does not matter in a test without noise
  expect_equal(silent(average_last = 120)$vo2, silent()$vo2)
})

test_that("the crossover can be set to another share of carbohydrate", {
  test <- simulate_fatmax()
  steps <- attr(fatmax(test, verbose = FALSE), "steps")
  carbohydrate <- 100 - steps$fat_energy
  # 70% of the energy from carbohydrate (Michallet et al., 2008), between the fourth and the fifth step
  res <- fatmax(test, crossover = 70, verbose = FALSE)
  by_hand <- 1.8 + (70 - carbohydrate[4]) / (carbohydrate[5] - carbohydrate[4]) * 0.3
  expect_equal(res$vo2[res$marker == "Crossover"], by_hand)
  expect_gt(by_hand, fatmax(test, verbose = FALSE)$vo2[6])
  expect_equal(attr(res, "crossover"), 70)
  expect_true(any(grepl("70% of the energy", plot_text(autoplot(res)))))

  # never reached, or reached from the first step on
  expect_message(
    fatmax(simulate_fatmax(steps = 7), crossover = 95), "carbohydrate gave less than 95% of the energy at every step"
  )
  expect_true(is.na(fatmax(simulate_fatmax(steps = 7), crossover = 95, verbose = FALSE)$vo2[6]))
  expect_false(any(grepl("Crossover", plot_text(autoplot(
    fatmax(simulate_fatmax(steps = 7), crossover = 95, verbose = FALSE)
  )))))
  # a low share is reached before Fatmax: the label goes to the right of the line
  expect_true(any(grepl("20% of the energy", plot_text(autoplot(fatmax(test, crossover = 20, verbose = FALSE))))))
  expect_error(fatmax(test, crossover = 100), "between 0 and 100")
})

test_that("Fatmax says what it cannot do and what to keep in mind", {
  expect_error(fatmax(data.frame(t = 1)), "found from a step test")
  ramp <- incremental_normalize(
    read_data(system.file("ramp_cosmed.xlsx", package = "whippr")), "ramp", baseline_length = 240
  )
  expect_error(fatmax(ramp), "found from a step test")
  expect_error(fatmax(simulate_fatmax(), vco2_column = "CO2"), "column CO2 does not exist")
  # a zone is a fraction of the maximum, and VO2max is in the unit of VO2
  expect_error(fatmax(simulate_fatmax(), zone = -0.1), "between 0 and 1")
  expect_error(fatmax(simulate_fatmax(), zone = 10), "between 0 and 1")
  expect_error(fatmax(simulate_fatmax(), vo2max = 3600), "unit of `VO2` \\(L/min\\)")
  expect_error(fatmax(simulate_fatmax(), vo2max = c(3.5, 3.6)), "one positive number")
  per_kg <- simulate_fatmax()
  attr(per_kg, "units")[["VO2"]] <- "mL/kg/min"
  expect_error(fatmax(per_kg), "per kg")
  expect_error(
    fatmax(simulate_fatmax(steps = 3), verbose = FALSE),
    "at least four completed steps with a respiratory exchange ratio of 1 or less: there are 3"
  )

  expect_message(fatmax(simulate_fatmax(step_length = 120)), "The steps lasted 120 s")
  expect_message(fatmax(simulate_fatmax(), vo2max = 1.5), "above 75% of VO2max")
  # fat oxidation falls from the first step on
  falling <- simulate_fatmax()
  falling$VO2 <- falling$VO2 + 0.6
  falling$VCO2 <- ifelse(
    falling$VCO2 > 1.04 * (falling$VO2 - 0.6), 1.05 * falling$VO2, (1.695 * falling$VO2 - fat_of(falling$VO2)) / 1.701
  )
  expect_message(fatmax(falling), "highest at the first step that was analysed")
})

test_that("the example step test gives the same numbers", {
  df <- read_data(system.file("step_cortex.xlsx", package = "whippr"))
  step_test <- incremental_normalize(
    df, "step", baseline_length = 120, work_rate_magic = TRUE, baseline_intensity = 0, step_start = 50,
    step_increase = 25, step_length = 180
  )
  step_test <- detect_outliers(step_test, test_type = "incremental", vo2_column = "V'O2 (STPD)", verbose = FALSE)
  # not a Fatmax test: the ratio is close to 1 from the start
  expect_message(
    res <- fatmax(step_test, vo2_column = "V'O2 (STPD)", vco2_column = "V'CO2", heart_rate_column = "HF"),
    "no crossover in this test: carbohydrate gave at least 50% of the energy from the first step on"
  )
  expect_equal(res$vo2[1:5], c(1.486493, 1.394044, 1.574108, 1.396870, 1.934931), tolerance = 1e-5)
  expect_equal(res$fat_oxidation[c(1, 4)], c(0.1890366, 0.2617080), tolerance = 1e-5)
  expect_true(is.na(res$vo2[6]))
  expect_equal(nrow(attr(res, "steps")), 9)
})

test_that("the label of the Fatmax zone says the zone that was asked for", {
  result <- fatmax(simulate_fatmax(), zone = 0.05, verbose = FALSE)
  plot <- autoplot.whippr_fatmax(result)
  labels <- unlist(lapply(plot$layers, function(layer) layer$aes_params$label))
  expect_true("Fatmax zone\nwithin 5%" %in% labels)
  # VO2 is written with its symbol on the axis, and by its value and unit in the labels
  expect_equal(plot$labels$x, gas_label("VO2 (L/min)"))
  expect_true(any(grepl("^Fatmax at 1.20 L/min", labels)))
  expect_true(any(grepl("^Crossover at 1.51 L/min", labels)))
  expect_false(any(grepl("VO2", labels)))
})

test_that("Fatmax leaves out the breaths flagged as outliers, and takes a flag that is missing as kept", {
  test <- simulate_fatmax()
  test$outlier <- FALSE
  test$outlier[c(5, 200)] <- NA
  expect_equal(fatmax(test, verbose = FALSE)$vo2, fatmax(simulate_fatmax(), verbose = FALSE)$vo2)
  # a breath flagged as an outlier is not averaged
  test$VO2[200] <- 10
  test$outlier[200] <- TRUE
  expect_equal(fatmax(test, verbose = FALSE)$vo2, fatmax(simulate_fatmax(), verbose = FALSE)$vo2)
})
