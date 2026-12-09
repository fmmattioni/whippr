# Plot incremental test work rate

Visualize what was done during the process of deriving the work rate
from the incremental test protocol. It is what
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws for the data of
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md).

## Usage

``` r
plot_incremental(.data)
```

## Arguments

- .data:

  data retrieved from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md).

## Value

a ggplot object
