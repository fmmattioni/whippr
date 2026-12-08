# Fit phase II over windows of growing length

The mono-exponential is fitted from the end of phase I to 60 s, then to
each later time in turn, as in Rossiter et al. (2002). While the window
only holds phase II, the time constant stays the same. Once it reaches
the slow component, the time constant, its confidence interval and the
scatter of the data around the fit start to rise (Murgatroyd et al.,
2011).

## Usage

``` r
phase2_windows(time, vo2, baseline, start, level)
```

## Arguments

- time:

  Time from the onset of the transition, in seconds.

- vo2:

  The oxygen uptake at each time.

- baseline:

  The baseline oxygen uptake.

- start:

  The time at which the window starts (the end of phase I).

- level:

  The confidence level.

## Value

a data frame with one row per window: where it ends (`end`), the time
constant (`tau`), half the width of its confidence interval
(`tau_interval`), the `amplitude`, the `time_delay` and the mean squared
residual (`chi_square`)
