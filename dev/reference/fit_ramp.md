# Fit the VO2 of a ramp test against time

`"linear"`: a flat baseline followed by a straight rise, which meet at
`mrt`. `"exponential"`: the response of a first-order system to a ramp
that starts at time zero, with the time constant `mrt`. The fit is
started from several values of `mrt` and the best one is kept.

## Usage

``` r
fit_ramp(time, vo2, model = c("linear", "exponential"))
```

## Arguments

- time:

  Time from the start of the ramp, in seconds; the baseline has negative
  times.

- vo2:

  The oxygen uptake at each time.

- model:

  `"linear"` or `"exponential"`.

## Value

a `nls` object with the parameters `baseline`, `slope` (per second) and
`mrt`
