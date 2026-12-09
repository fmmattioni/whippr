# The residuals of the breaths around a fitted curve, averaged in bins

Breath-to-breath fluctuations are independent of each other (Lamarra et
al., 1987) and no breath is in two bins, so these residuals are
independent too. The bins are those of
[`process_data()`](https://fmmattioni.github.io/whippr/dev/reference/process_data.md):
with 5-s bins, the breaths after 0 s and up to 5 s are in one bin. The
residuals of a fit to an interpolated response are not: interpolation
ties each second to the next.

## Usage

``` r
breath_residuals(breaths, model, from, to, width)
```

## Arguments

- breaths:

  The result of `clean_breaths()`.

- model:

  A `nls` object from
  [`fit_exponential()`](https://fmmattioni.github.io/whippr/dev/reference/fit_exponential.md).

- from, to:

  The time window, in seconds from the onset.

- width:

  The length of the bins, in seconds.

## Value

a data frame with the mean `time`, the mean `residual` and the number of
`breaths` of each bin
