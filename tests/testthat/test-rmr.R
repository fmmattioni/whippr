# a measurement at rest with known minute values: a breath every 5 s, alternating 20 mL/min above and below the
# value of its minute, so that each minute averages to its value. VCO2 is `rq` times VO2.
simulate_rest <- function(minute_vo2, rq = 0.8) {
  time <- seq(5, 60 * length(minute_vo2), by = 5)
  vo2 <- rep(minute_vo2, each = 12) + rep(c(20, -20), length.out = length(time))
  new_whippr_tibble(
    tibble::tibble(t = time, VO2 = vo2, VCO2 = rq * vo2),
    list(read_data = TRUE, time_column = "t", units = c(t = "s", VO2 = "mL/min", VCO2 = "mL/min"))
  )
}
# five minutes of settling, then fifteen around 250 mL/min; minutes 11 to 15 are the steadiest
settling <- c(400, 350, 320, 300, 280)
around <- c(10, -10, 8, -8, 6, 1, -1, 1, -1, 0, -6, 7, -9, 10, -10)
rest <- simulate_rest(c(settling, 250 + around))

test_that("the resting metabolic rate comes from the steadiest minutes", {
  expect_message(
    res <- resting_metabolic_rate(rest),
    "Resting metabolic rate: 1721 kcal/day \\(RQ 0.80\\), from minute 10 to 15"
  )
  expect_s3_class(res, "tbl_df")
  expect_named(res, c(
    "rmr", "vo2", "vco2", "rq", "window_start", "window_end", "cv_vo2", "cv_vco2", "steady", "predicted",
    "percent_predicted"
  ))
  expect_s3_class(res, "whippr_rmr")
  expect_equal(c(res$window_start, res$window_end), c(600, 900))
  expect_equal(c(res$vo2, res$vco2, res$rq), c(250, 200, 0.8))
  # the coefficient of variation of the five minute values
  expect_equal(res$cv_vo2, 100 * sd(250 + c(1, -1, 1, -1, 0)) / 250)
  expect_equal(res$cv_vco2, res$cv_vo2)
  expect_true(res$steady)
  # Weir (1949), equation 12, with VO2 and VCO2 in L/min
  expect_equal(res$rmr, 1440 * (3.9 * 0.25 + 1.1 * 0.2))
  expect_true(is.na(res$predicted) && is.na(res$percent_predicted))

  # the same in L/min
  litres <- rest
  litres$VO2 <- litres$VO2 / 1000
  litres$VCO2 <- litres$VCO2 / 1000
  attr(litres, "units") <- c(t = "s", VO2 = "L/min", VCO2 = "L/min")
  expect_equal(resting_metabolic_rate(litres, verbose = FALSE)$rmr, res$rmr)

  # with the urinary nitrogen: Weir (1949), equation 10
  expect_equal(
    resting_metabolic_rate(rest, urinary_nitrogen = 12, verbose = FALSE)$rmr,
    1440 * (3.941 * 0.25 + 1.106 * 0.2) - 2.17 * 12
  )
  # a number of g/min is not a number of g/day
  expect_error(resting_metabolic_rate(rest, urinary_nitrogen = 0.01), "g/day")

  # a window that spans a gap in the data is not a run of minutes
  gap <- rest[!(rest$t > 720 & rest$t <= 780), ]
  gap_res <- resting_metabolic_rate(gap, verbose = FALSE)
  expect_false(gap_res$window_start < 780 && gap_res$window_end > 720)

  # breaths marked as outliers are left out, as if they were not there
  marked <- rest
  marked$outlier <- marked$t %in% c(605, 755, 905)
  marked$VO2[marked$outlier] <- 900
  without <- rest[!marked$outlier, ]
  values_of <- function(data) {
    res <- resting_metabolic_rate(data, verbose = FALSE)
    attr(res, "behind") <- NULL
    res
  }
  expect_equal(values_of(marked), values_of(without))
  # a minute without values breaks the runs
  missing <- rest
  missing$VCO2[missing$t > 720 & missing$t <= 780] <- NA
  missing_res <- resting_metabolic_rate(missing, verbose = FALSE)
  expect_false(missing_res$window_start < 780 && missing_res$window_end > 720)

  expect_s3_class(autoplot(res), "ggplot")
  expect_true(all(c("1,721 kcal/day", "left out", "steadiest 5 min") %in% plot_text(autoplot(res))))
  expect_true(any(grepl("^RQ 0.80\nsteady state", plot_text(autoplot(res)))))
  # nothing left out: the same minutes, and no shade for the first minutes
  kept_all <- resting_metabolic_rate(rest, discard = 0, verbose = FALSE)
  expect_equal(kept_all$window_start, 600)
  expect_false("left out" %in% plot_text(autoplot(kept_all)))
  expect_true("1,721 kcal/day" %in% plot_text(autoplot(kept_all)))
  # the gases are written with their symbols, and the coefficients of variation are in the subtitle
  expect_equal(autoplot(res)$labels$y, gas_label("VO2 and VCO2 (mL/min)"))
  expect_equal(
    autoplot(res)$labels$subtitle,
    gas_label("Weir (1949), from the steadiest minutes: CV 0.4% (VO2) and 0.4% (VCO2)")
  )
  expect_true(all(c(gas_code("VO2", bold = TRUE), gas_code("VCO2", bold = TRUE)) %in% plot_text(autoplot(res))))
})

test_that("the arrow of the label bows away from its text, whichever side the label is on", {
  ## the arrow starts at the corner of the label; a label right of the dot has its text further right, so the
  ## arrow must bow to the left (a negative bend), and the other way round
  arrow_of <- function(data) {
    plot <- autoplot(resting_metabolic_rate(data, verbose = FALSE))
    grobs <- lapply(plot$layers, function(layer) layer$geom_params$grob)
    arrow <- Filter(function(grob) inherits(grob, "whippr_pointer"), grobs)[[1]]
    value <- Filter(function(layer) identical(layer$aes_params$fontface, "bold"), plot$layers)[[1]]
    list(label_is_right = arrow$from[1] == 1, bend = arrow$bend, hjust = value$aes_params$hjust)
  }
  ## steadiest minutes late in the file: the label goes to the left of the dot
  late <- arrow_of(rest)
  expect_false(late$label_is_right)
  expect_equal(late$hjust, 1)
  expect_gt(late$bend, 0)
  ## steadiest minutes early in the file: the label goes to the right
  early <- arrow_of(simulate_rest(c(settling, 250 + c(0, 1, -1, 1, -1, 10, -10, 8, -8, 6, -6, 7, -9, 10, -10))))
  expect_true(early$label_is_right)
  expect_equal(early$hjust, 0)
  expect_lt(early$bend, 0)
})

test_that("the predicted resting metabolic rate is that of Mifflin et al. (1990)", {
  predicted_for <- function(sex) {
    resting_metabolic_rate(rest, body_mass = 70, height = 175, age = 30, sex = sex, verbose = FALSE)
  }
  man <- predicted_for("male")
  expect_equal(man$predicted, 9.99 * 70 + 6.25 * 175 - 4.92 * 30 + 5)
  expect_equal(man$percent_predicted, 100 * man$rmr / man$predicted)
  drawn <- autoplot(resting_metabolic_rate(rest, body_mass = 70, height = 175, age = 30, sex = "male", verbose = FALSE))
  expect_true(any(grepl("104% of predicted", plot_text(drawn))))
  woman <- predicted_for("female")
  expect_equal(man$predicted - woman$predicted, 166)
  # the sex in any case
  expect_equal(predicted_for("Female")$predicted, woman$predicted)
  expect_error(resting_metabolic_rate(rest, sex = "other"), "`sex` must be \"male\" or \"female\"")
})

test_that("the measurement is checked", {
  # no five minutes with a coefficient of variation of 10% or less
  unsteady <- simulate_rest(c(settling, rep(c(200, 300), length.out = 15)))
  expect_message(
    res <- resting_metabolic_rate(unsteady),
    "No 5 minutes after the first 5 had a coefficient of variation of 10% or less"
  )
  expect_false(res$steady)
  expect_gt(res$cv_vo2, 10)
  # a lower limit makes the same minutes unsteady
  expect_false(resting_metabolic_rate(rest, cv = 0.1, verbose = FALSE)$steady)

  expect_message(resting_metabolic_rate(simulate_rest(250 + around, rq = 0.6)), "outside 0.67 to 1.3")
  expect_message(resting_metabolic_rate(simulate_rest(250 + around, rq = 0.95)), "0.91 to 1.3")

  expect_error(resting_metabolic_rate(data.frame(t = 1)), "read your data with `read_data\\(\\)`")
  expect_error(resting_metabolic_rate(rest, vco2_column = "CO2"), "column CO2 does not exist")
  expect_error(resting_metabolic_rate(rest, window = 16), "no 16 complete minutes in a row after the first 5")
  expect_error(resting_metabolic_rate(rest, discard = 2.5), "whole minutes")
})

test_that("the first minutes are left out from the start of the measurement, whatever the clock says", {
  set.seed(5)
  time <- seq(4, 20 * 60, by = 4)
  ## steady first 5 minutes, noisier after: the first minutes must still be left out
  vo2 <- ifelse(time < 300, 250, 250 + stats::rnorm(length(time), 0, 20))
  clock <- function(offset) {
    path <- tempfile(fileext = ".csv")
    utils::write.csv(data.frame(t = time + offset, VO2 = vo2, VCO2 = 0.8 * vo2), path, row.names = FALSE)
    resting_metabolic_rate(read_data(path), verbose = FALSE)
  }
  from_zero <- clock(0)
  from_nine <- clock(9 * 3600)
  expect_gte(from_zero$window_start, 300)
  expect_equal(from_nine$window_start - 9 * 3600, from_zero$window_start)
  expect_equal(from_nine$rmr, from_zero$rmr)
})
