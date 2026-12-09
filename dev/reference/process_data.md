# Process data for VO2 kinetics fitting

It removes the outliers detected through
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md),
and the breaths without VO2, and puts the transitions together. With
`fit_data = "bins"` each transition is interpolated, the transitions are
ensemble-averaged into one, and a bin-average is performed. With
`fit_data = "breaths"` the breaths of all the transitions are kept as
they are. Time zero is the onset of the transition: the baseline has
negative times.

## Usage

``` r
process_data(.data, fit_bin_average = 5, fit_data = c("bins", "breaths"))
```

## Arguments

- .data:

  The data retrieved from
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).

- fit_bin_average:

  The bin average to be performed for the final fit, in seconds. Default
  to `5`.

- fit_data:

  `"bins"` (the default) or `"breaths"`. See
  [`?vo2_kinetics`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md).

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with the data to be fitted.
