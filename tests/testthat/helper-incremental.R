# a ramp test with a known response: 240 s at 50 W, then `rate` W/min to `peak` W. VO2 is 500 plus 10 per
# watt, lags the work rate by 45 s, and stops rising over the last `flat` watts.
simulate_ramp <- function(rate = 30, peak = 350, flat = 0, noise = 0.05, seed = 1) {
  set.seed(seed)
  duration <- (peak - 50) / (rate / 60)
  time <- seq(-240, duration, by = 2.5) + runif(length(seq(-240, duration, by = 2.5)), -0.5, 0.5)
  followed <- ifelse(time <= 0, 50, 50 + rate / 60 * (time - 45 * (1 - exp(-time / 45))))
  followed <- pmin(followed, peak - flat - rate / 60 * 45)
  vo2 <- (500 + 10 * followed) * (1 + rnorm(length(time), 0, noise))
  new_whippr_tibble(
    tibble::tibble(t = time + 240, VO2 = vo2),
    list(read_data = TRUE, data_status = "raw data", time_column = "t", units = c(t = "s", VO2 = "ml/min"))
  )
}
analyse_ramp <- function(data, rate = 30, verbose = FALSE, ...) {
  vo2_max(
    data, incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 50,
    ramp_increase = rate, plot = FALSE, verbose = verbose, ...
  )
}
