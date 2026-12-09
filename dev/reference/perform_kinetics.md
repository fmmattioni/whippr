# Perform VO2 kinetics fitting

Performs the fitting process for the VO2 kinetics analysis. At this
point, the data should already have been cleaned (outliers removed) and
processed (interpolated, time-aligned, ensembled-averaged, and
bin-averaged).

## Usage

``` r
perform_kinetics(
  .data,
  intensity_domain = c("moderate", "heavy", "severe"),
  fit_level = 0.95,
  fit_model = c("mono", "bi", "tri"),
  fit_time_delay = TRUE,
  fit_phase_1_length = 20,
  fit_baseline_length = 120,
  fit_transition_length = NULL,
  protocol_transient = c("on", "off"),
  protocol_work_rates = NULL,
  vo2max = NULL,
  verbose = TRUE
)
```

## Arguments

- .data:

  The data retrieved from
  [`process_data()`](https://fmmattioni.github.io/whippr/dev/reference/process_data.md).

- intensity_domain:

  The exercise-intensity domain that the test was performed. Either
  *moderate*, *heavy*, or *severe*.

- fit_level:

  A numeric scalar between 0 and 1 giving the confidence level for the
  parameter estimates in the final VO2 kinetics fit. Default to `0.95`.

- fit_model:

  The model of the transition: `"mono"` (the default), `"bi"` or
  `"tri"`. See `VO2 kinetics` below.

- fit_time_delay:

  Whether the model has a time delay. Default to `TRUE`. With `FALSE` a
  mono-exponential without delay is fitted from the onset. See
  `Other signals` below.

- fit_phase_1_length:

  The length of the phase I that you wish to exclude from the final
  exponential fit, in seconds. Default to `20`.

- fit_baseline_length:

  The length of the baseline that gives the baseline value, in seconds.
  Default to `120`.

- fit_transition_length:

  The length of the transition to perform the final exponential fit, in
  seconds, or `"auto"` to find where phase II ends. Default (`NULL`) is
  `240` for the moderate domain and `"auto"` for the heavy and severe
  domains. See `VO2 kinetics` below.

- protocol_transient:

  `"on"` (the default) for the onset of exercise, or `"off"` for the
  recovery. With `"off"`, `protocol_onsets` are the times at which
  exercise stopped, the baseline is the end of exercise, and the
  transition is the recovery. See `Recovery` below.

- protocol_work_rates:

  The work rate of the baseline and of the transition, in watts, for
  example `c(20, 150)`. Default (`NULL`) leaves out the gain.

- vo2max:

  The maximal oxygen uptake of the participant, in the unit of the VO2
  column. Default (`NULL`) leaves out the values that are relative to
  it.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

## Value

a [`tibble`](https://tibble.tidyverse.org/reference/tibble-package.html)
of class `whippr_kinetics` containing one row and the nested columns:

- data_processed:

  The processed data, `.data`.

- data_fitted:

  The time and VO2 that were fitted, with the fitted values and the
  residuals.

- model:

  A `nls` object. The model used in the VO2 kinetics fitting.

- model_summary:

  The parameters of the model, with their confidence intervals.

- model_derived:

  The values derived from the parameters, with their unit.

- fit_window:

  The fits over windows of growing length, when the end of phase II was
  looked for.

Plot it with
[autoplot()](https://fmmattioni.github.io/whippr/dev/reference/autoplot.whippr_kinetics.md).

## Details

See
[`?vo2_kinetics`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
for the models and how the end of phase II is found.

The values derived from the parameters (`model_derived`) are given with
their `unit`: seconds, the unit of VO2, its volume for the O2 deficit
(mL when VO2 is in mL/min), per watt for the gain, or %. They are:

- `mean_response_time`: the area between the fitted response and the
  level it is heading to, over the amplitude, counted from the onset of
  the transition (Bell et al., 2001). For one exponential it is the time
  delay plus the time constant, when the curve covers 63% of its rise.
  With three exponentials phase I and phase II are weighted by their
  amplitudes, and so are the two exponentials in recovery.

- `time_to_steady_state`: when the fitted response has covered 98% (1 -
  exp(-4)) of the rise that phase II is heading to: the time delay plus
  four time constants for one exponential. Keir et al. (2014) took the
  steady state from this time on; there is no agreed definition.

- `o2_deficit` (moderate domain): the oxygen that was not taken up while
  VO2 lagged behind its steady state (Whipp et al., 1982): the area
  between the level that phase II is heading to and the data that were
  fitted (the bins, or the breaths), from the onset to the end of the
  fit, by the trapezoidal rule. In the heavy and severe domains there is
  no steady state to compare with, so it is not given.

- `recovery_vo2` (`protocol_transient = "off"`): the level that VO2 is
  heading to in recovery.

- `gain`: the amplitude per watt of the step in work rate (with
  `protocol_work_rates`).

- `end_exercise_vo2`, `slow_component`, `slow_component_percent` (heavy
  and severe domains): the VO2 of the last 30 seconds, how far it is
  above the level phase II is heading to, and that as a percentage of
  the whole response.

- `slow_component_reserve_percent`, `end_exercise_percent_max` (with
  `vo2max`): the slow component as a percentage of the room left between
  the level phase II is heading to and VO2max (Keir et al., 2016), and
  the VO2 at the end of exercise as a percentage of VO2max.

## References

Keir, D. A., Copithorne, D. B., Hodgson, M. D., Pogliaghi, S., Rice, C.
L., & Kowalchuk, J. M. (2016). The slow component of pulmonary O2 uptake
accompanies peripheral muscle fatigue during high-intensity exercise.
Journal of Applied Physiology, 121(2), 493-502.
[doi:10.1152/japplphysiol.00249.2016](https://doi.org/10.1152/japplphysiol.00249.2016)
