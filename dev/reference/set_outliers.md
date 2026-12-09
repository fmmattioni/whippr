# Set the outliers of the data by hand

It marks the breaths in the given rows as outliers, and every other
breath as not an outlier. This is what
[`run_manual_cleaner()`](https://fmmattioni.github.io/whippr/dev/reference/run_manual_cleaner.md)
does when its window is closed, so that a cleaning made by hand can be
repeated from code.

## Usage

``` r
set_outliers(.data, rows)
```

## Arguments

- .data:

  Data retrieved from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md),
  or from
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  to change the outliers it found.

- rows:

  The numbers of the rows that hold an outlier.
  [`integer()`](https://rdrr.io/r/base/integer.html) for no outliers.

## Value

`.data` with the column `outlier`. Data from
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
of a kinetics test then go to
[`process_data()`](https://fmmattioni.github.io/whippr/dev/reference/process_data.md),
and the data of an incremental test to
[`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
and the other analyses.

## Examples

``` r
path_example <- system.file("example_cosmed.xlsx", package = "whippr")
df <- read_data(path = path_example)

## the breaths in rows 3 and 250 are outliers
df_cleaned <- set_outliers(df, rows = c(3, 250))
df_cleaned[c(3, 250), c("t", "VO2", "outlier")]
#> # Data status: raw data
#> # Time column: t
#> # Metadata: temperature 21 °C, pressure 666 mmHg
#> # A tibble: 2 × 3
#>       t   VO2 outlier
#>   <dbl> <dbl> <lgl>  
#> 1     8 1317. TRUE   
#> 2   751 2403. TRUE   
```
