# Values derived from the fit

The mean response time is the area between the response and the level it
is heading to, over the amplitude: TD + tau for one exponential, each
exponential weighted by its amplitude when there are more (Bell et al.,
2001). The time to steady state is when the response has covered 1 -
exp(-4), 98%, of the amplitude: TD + 4 tau for one exponential. The
response is phase II, with phase I when it is in the model, and with the
second exponential in recovery, where both lead to the final level.

## Usage

``` r
derived_values(
  fit,
  amplitude,
  time,
  vo2,
  intensity_domain,
  transient = "on",
  work_rates = NULL,
  vo2max = NULL,
  o2_deficit = NULL,
  unit = ""
)
```

## Arguments

- fit:

  The result of
  [`fit_summary()`](https://fmmattioni.github.io/whippr/dev/reference/fit_summary.md),
  with the baseline.

- amplitude:

  The rise above baseline that phase II is heading to.

- time, vo2:

  The transition that was analysed.

- intensity_domain:

  The intensity domain of the transition.

- transient:

  `"on"` for the onset of exercise, `"off"` for the recovery.

- work_rates:

  The work rate of the baseline and of the transition, or `NULL`.

- vo2max:

  The maximal oxygen uptake of the participant, or `NULL`.

- o2_deficit:

  The O2 deficit, or `NULL`.

- unit:

  The unit of VO2, `""` when it is not known.

## Value

a data frame with the columns `term`, `estimate` and `unit`
