# Bands around a response, from the breaths around each breath

For each breath, a line is fitted to the breaths around it (the breath
itself is left out). The band is the prediction band of that line at the
breath, `sd` standard deviations wide on each side, as for
[`model_bands()`](https://fmmattioni.github.io/whippr/dev/reference/model_bands.md).
No model of the response is needed, so it suits any test.

## Usage

``` r
local_bands(time, vo2, sd, window = 31)
```

## Arguments

- time:

  Time in seconds.

- vo2:

  The oxygen uptake of each breath.

- sd:

  Half the width of the band, in standard deviations.

- window:

  How many breaths make the neighbourhood of a breath (the breath itself
  counted).

## Value

a data frame with the columns `fitted`, `pred_low` and `pred_high`
