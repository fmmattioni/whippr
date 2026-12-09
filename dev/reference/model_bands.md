# Bands around the response of one transition, from a model

The baseline and the transition are fitted on their own, and each breath
gets the value the model gives and the band around it. A breath outside
the band is an outlier. A breath without VO2 is left out of the fit and
gets no band.

## Usage

``` r
model_bands(time, vo2, sd, baseline_fit)
```

## Arguments

- time:

  Time in seconds, with the onset of the transition at zero.

- vo2:

  The oxygen uptake of each breath.

- sd:

  Half the width of the band, in standard deviations.

- baseline_fit:

  How the baseline is fitted: `"linear"` (a flat line) or
  `"exponential"` (for a baseline that is the recovery of the transition
  before it).

## Value

a data frame with the columns `fitted`, `pred_low` and `pred_high`
