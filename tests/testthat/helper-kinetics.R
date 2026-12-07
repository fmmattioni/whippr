# a test with a known response: baseline 1000, phase II amplitude 1500, time delay 15 s, time constant `tau`,
# and a slow component of `slow` (time constant 200 s) that starts at 120 s. `tau` and `noise` can be given
# for each transition.
simulate_kinetics <- function(onsets, seed = 1, noise = 100, tau = 30, slow = 0) {
  set.seed(seed)
  ## enough breaths (at most 4 s apart) for the last transition; 1500 keeps the earlier draws for short tests
  time <- cumsum(runif(max(1500, ceiling((max(onsets) + 480) / 2)), 2, 4))
  time <- time[time <= max(onsets) + 480]
  transition <- findInterval(time, onsets)
  since <- ifelse(transition == 0, Inf, time - onsets[pmax(transition, 1)])
  exercising <- since <= 480
  tau <- rep_len(tau, length(onsets))[pmax(transition, 1)]
  noise <- rep_len(noise, length(onsets))[pmax(transition, 1)]
  response <- ifelse(exercising & since > 15, 1500 * (1 - exp(-(since - 15) / tau)), 0) +
    ifelse(exercising & since > 120, slow * (1 - exp(-(since - 120) / 200)), 0)
  data <- tibble::tibble(t = time, VO2 = 1000 + response + rnorm(length(time), 0, noise))
  new_whippr_tibble(data, list(read_data = TRUE, data_status = "raw data", time_column = "t"))
}

# heavy exercise: the slow component is 500
simulate_heavy <- function(onsets, seed = 1, noise = 100) {
  simulate_kinetics(onsets, seed = seed, noise = noise, slow = 500)
}
