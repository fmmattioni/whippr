# Plot outliers

What
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws for the data retrieved from
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md):
the band, the breaths, and the outliers in red. For internal use only.

## Usage

``` r
plot_outliers(.data)
```

## Arguments

- .data:

  The data retrieved from
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).

## Value

a patchwork object for a kinetics test, a ggplot object for an
incremental test
