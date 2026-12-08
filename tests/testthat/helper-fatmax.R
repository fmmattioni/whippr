# a step test with a known fat oxidation: 120 s of baseline, then nine steps of 180 s and 30 W from 60 W.
# VO2 is 0.9 L/min at the first step and rises by 0.3 a step; fat oxidation is 0.4 * VO2 * (3.6 - VO2)^2 / 6.912
# g/min (a third-order polynomial through zero, highest at 1.2 L/min with 0.4 g/min), from which VCO2 follows
# by the equation of Jeukendrup and Wallis (2005). In the last two steps VCO2 is 1.05 times VO2.
fat_of <- function(vo2) 0.4 * vo2 * (3.6 - vo2)^2 / 6.912
simulate_fatmax <- function(step_length = 180, steps = 9) {
  time <- seq(2, 120 + steps * step_length, by = 2)
  step <- pmax(ceiling((time - 120) / step_length), 0)
  vo2 <- ifelse(step == 0, 0.5, 0.6 + 0.3 * step)
  vco2 <- ifelse(step >= 8, 1.05 * vo2, (1.695 * vo2 - fat_of(vo2)) / 1.701)
  data <- tibble::tibble(t = time, VO2 = vo2, VCO2 = vco2, HR = 80 + 12 * step)
  data <- new_whippr_tibble(
    data, list(
      read_data = TRUE, data_status = "raw data", time_column = "t", units = c(t = "s", VO2 = "l/min", VCO2 = "l/min")
    )
  )
  incremental_normalize(
    data, incremental_type = "step", baseline_length = 120, work_rate_magic = TRUE, baseline_intensity = 30,
    step_start = 60, step_increase = 30, step_length = step_length
  )
}
