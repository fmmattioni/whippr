# The numeric columns of the kept breaths, with the time column first

The breaths flagged as outliers are left out, and so are the band and
the flag that
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
adds.

## Usage

``` r
numeric_columns(.data)
```

## Arguments

- .data:

  A data frame, usually retrieved from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md).

## Value

a data frame
