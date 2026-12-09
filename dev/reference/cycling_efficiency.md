# Cycling efficiency

Gross efficiency of each step of a cycling step test, and delta
efficiency across the steps.

## Usage

``` r
cycling_efficiency(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  equation = c("jeukendrup", "frayn", "peronnet"),
  average_last = 60,
  verbose = TRUE
)
```

## Arguments

- .data:

  The data of a cycling step test, retrieved either from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  (with `work_rate_magic = TRUE`) or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).

- vo2_column, vco2_column:

  The names (quoted) of the columns containing the oxygen uptake and the
  carbon dioxide output (not per kg). Default to `"VO2"` and `"VCO2"`.

- equation:

  The equations: `"jeukendrup"` (the default), `"frayn"` or
  `"peronnet"`. See `Details`.

- average_last:

  How many seconds at the end of each step are averaged. Default to
  `60`.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

## Value

a `whippr_efficiency`
[tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row per completed step: `step`, `work_rate` (W), `vo2`, `rer`,
`energy_expenditure` (W), `gross_efficiency` (%) and `valid`. Delta
efficiency (%) is in the `delta_efficiency` attribute.
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the energy expenditure against the work rate, with the line of
delta efficiency, the gross efficiency of each step, and the steps left
out in red.

## Details

VO2 and VCO2 are averaged over the last minute of each completed step
(`average_last`), and the energy expenditure is calculated from them
with
[`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md).

- **Gross efficiency**: the work rate divided by the energy expenditure
  (Moseley and Jeukendrup, 2001; Ettema and Loras, 2009). It is the
  expression of efficiency that Ettema and Loras (2009) consider the
  most relevant.

- **Delta efficiency**: the reciprocal of the slope of the energy
  expenditure against the work rate, across the steps (Moseley and
  Jeukendrup, 2001). It is protocol-independent only if that relation is
  linear (Ettema and Loras, 2009).

Steps with a respiratory exchange ratio above 1 are marked as not valid
and left out of delta efficiency: above it, energy that is not measured
by the gas exchange contributes (Moseley and Jeukendrup, 2001).

In 17 men, gross efficiency was 19.8% (standard deviation 0.6) and delta
efficiency 25.8% (1.5), with a coefficient of variation between three
tests of 4.2% and 6.7% (Moseley and Jeukendrup, 2001). They took the
energy expenditure from the equation of Brouwer, which gives values
about 0.4% lower than the default here.

## References

Ettema, G., & Loras, H. W. (2009). Efficiency in cycling: a review.
European Journal of Applied Physiology, 106(1), 1-14.
[doi:10.1007/s00421-009-1008-7](https://doi.org/10.1007/s00421-009-1008-7)

Moseley, L., & Jeukendrup, A. E. (2001). The reliability of cycling
efficiency. Medicine & Science in Sports & Exercise, 33(4), 621-627.
[doi:10.1097/00005768-200104000-00017](https://doi.org/10.1097/00005768-200104000-00017)

## Examples

``` r
df <- read_data(system.file("step_cortex.xlsx", package = "whippr"))
step_test <- incremental_normalize(
  df,
  incremental_type = "step",
  baseline_length = 120,
  work_rate_magic = TRUE,
  baseline_intensity = 0,
  step_start = 50,
  step_increase = 25,
  step_length = 180
)
efficiency <- cycling_efficiency(
  step_test, vo2_column = "V'O2 (STPD)", vco2_column = "V'CO2", verbose = FALSE
)
efficiency
#> # A tibble: 9 × 7
#>    step work_rate   vo2   rer energy_expenditure gross_efficiency valid
#>   <dbl>     <dbl> <dbl> <dbl>              <dbl>            <dbl> <lgl>
#> 1     1        50  1.13 0.997               396.             12.6 TRUE 
#> 2     2        75  1.30 0.997               455.             16.5 TRUE 
#> 3     3       100  1.56 0.869               539.             18.6 TRUE 
#> 4     4       125  1.78 0.989               621.             20.1 TRUE 
#> 5     5       150  2.03 1.00                712.             21.1 FALSE
#> 6     6       175  2.26 1.03                791.             22.1 FALSE
#> 7     7       200  2.50 1.07                873.             22.9 FALSE
#> 8     8       225  2.61 1.11                912.             24.7 FALSE
#> 9     9       250  2.87 1.17               1005.             24.9 FALSE
autoplot(efficiency)
```
