# Fat and carbohydrate used in a bout

Adds up the fat and the carbohydrate oxidised, and the energy spent,
over a bout of exercise or a period of rest, from the rates of
[`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md).

## Usage

``` r
substrate_totals(.data, from = NULL, to = NULL)
```

## Arguments

- .data:

  The result of
  [`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md)
  on data read by
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md),
  so that it has a time column.

- from, to:

  The start and the end of the bout, in seconds. Default to `NULL`: from
  the first to the last row.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row: `duration` (min), `fat` and `carbohydrate` (g), `energy`
(kcal), `fat_energy` (the percentage of the energy that came from fat)
and `rer` (the mean respiratory exchange ratio, weighted by time).

## Details

Each rate is integrated over time: the area under it, made of a
trapezoid between every two rows that follow each other. A gap in the
data, such as the breaths left out by
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md),
is bridged by a straight line. The bout runs from the first to the last
row between `from` and `to`.

**When the numbers are valid.** The totals are only as good as the
rates. The rates take all the CO2 that is breathed out to come from
oxidation, which holds in a steady state, when the bicarbonate pool is
stable, and not when acid is buffered during hard exercise: from about
75% of VO2max the calculation may not be accurate (Jeukendrup and
Wallis, 2005). When VCO2 is above VO2 (a respiratory exchange ratio
above 1) fat oxidation is zero and the extra CO2 is not counted (see
[`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md)).
Look at the `rer` of the result.

## References

Jeukendrup, A. E., & Wallis, G. A. (2005). Measurement of substrate
oxidation during exercise by means of gas exchange measurements.
International Journal of Sports Medicine, 26(Suppl 1), S28-S37.
[doi:10.1055/s-2004-830512](https://doi.org/10.1055/s-2004-830512)

## Examples

``` r
df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
## the last three minutes of the first moderate bout, which starts at 360 s
df |>
  substrate_oxidation() |>
  substrate_totals(from = 540, to = 720)
#> # A tibble: 1 × 6
#>   duration   fat carbohydrate energy fat_energy   rer
#>      <dbl> <dbl>        <dbl>  <dbl>      <dbl> <dbl>
#> 1        3  1.06         8.61   45.4       22.8 0.928
```
