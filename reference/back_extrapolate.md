# The back-extrapolation of the ramp to its baseline

A straight line is fitted to VO2 against time from `start` on and drawn
back to the baseline VO2, the mean of the last two minutes before the
ramp. The lag is the time at which the line is at the baseline. Its
interval comes from the uncertainty of the baseline and of the line, by
the delta method.

## Usage

``` r
back_extrapolate(time, vo2, start, level)
```

## Arguments

- time:

  Time from the start of the ramp, in seconds; the baseline has negative
  times.

- vo2:

  The oxygen uptake at each time.

- start:

  The time from which the line is fitted.

- level:

  The confidence level.

## Value

a list with `baseline`, `slope` (per second), `mrt`, `half_width` (half
the width of the confidence interval of `mrt`) and the `curve` to draw
