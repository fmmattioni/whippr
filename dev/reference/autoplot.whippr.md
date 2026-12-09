# Plot the data

Draws the data at the step of the analysis they are in:

## Usage

``` r
# S3 method for class 'whippr'
autoplot(object, ...)
```

## Arguments

- object:

  Data retrieved from
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  or from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md).

- ...:

  Not used.

## Value

a `patchwork` object for the outliers of a kinetics test, otherwise a
`ggplot` object.

## Details

- after
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md):
  the band around the response, the breaths, and the outliers in red,
  with one panel per transition for a kinetics test;

- after
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md):
  the work rate of the incremental test, as it was derived from the
  protocol.

## Examples

``` r
df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
data_outliers <- detect_outliers(
  df,
  test_type = "kinetics",
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  verbose = FALSE
)
autoplot(data_outliers)
```
