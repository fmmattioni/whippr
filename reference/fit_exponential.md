# Fit an exponential model to a transition

The baseline is given, not fitted. The fit is started from several
values of the time constant and the best one is kept, so that it does
not stop at a poor local solution (Bell et al., 2001). The solution of
every start is kept in the `starts` attribute of the result.

## Usage

``` r
fit_exponential(
  time,
  vo2,
  baseline,
  model = c("mono", "bi", "tri"),
  transient = c("on", "off"),
  time_delay = TRUE
)
```

## Arguments

- time:

  Time from the onset of the transition, in seconds.

- vo2:

  The oxygen uptake at each time.

- baseline:

  The baseline oxygen uptake.

- model:

  `"mono"` for one exponential (phase II), `"bi"` for a second, delayed
  exponential (the slow component) on top of it, `"tri"` for these two
  and an exponential for phase I before them.

- transient:

  `"on"` for the onset of exercise, `"off"` for the recovery.

- time_delay:

  Whether the model has a time delay.

## Value

a `nls` object
