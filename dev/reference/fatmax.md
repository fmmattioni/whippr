# Maximal fat oxidation and Fatmax

From a step test, finds the highest rate of fat oxidation (MFO) and the
intensity at which it occurs (Fatmax), with the Fatmax zone, Fatmin and
the crossover point.

## Usage

``` r
fatmax(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  heart_rate_column = "HR",
  vo2max = NULL,
  equation = c("jeukendrup", "frayn", "peronnet"),
  average_last = 60,
  zone = 0.1,
  crossover = 50,
  verbose = TRUE
)

# S3 method for class 'whippr_fatmax'
autoplot(object, ...)
```

## Arguments

- .data:

  The data of a step test, retrieved either from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).

- vo2_column, vco2_column:

  The names (quoted) of the columns containing the oxygen uptake and the
  carbon dioxide output (not per kg). Default to `"VO2"` and `"VCO2"`.

- heart_rate_column:

  The name (quoted) of the column containing the heart rate. Default to
  `"HR"`; left out when the data have no such column, or no heart rate
  in it.

- vo2max:

  The VO2max of the participant, in the unit of the VO2 column, to
  express the intensities as a percentage of it: a number, or the result
  of
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  or
  [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md).
  Default to `NULL`, and `NA` is taken too: no percentage.

- equation:

  The equations: `"jeukendrup"` (the default), `"frayn"` or
  `"peronnet"`. See `Details`.

- average_last:

  How many seconds at the end of each step are averaged. Default to
  `60`.

- zone:

  The Fatmax zone: the intensities at which fat oxidation is within this
  fraction of the maximum, between 0 and 1. Default to `0.1`.

- crossover:

  The percentage of the energy from carbohydrate that defines the
  crossover point. Default to `50`. See `Details`.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

- object:

  The result of `fatmax()`.

- ...:

  Not used.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row per marker: `marker`, `vo2` (in the unit of the VO2
column), `percent_vo2max` (with `vo2max`), `work_rate` (W), `heart_rate`
(beats/min, with a heart rate column) and `fat_oxidation` (g/min) at
that intensity. The maximal fat oxidation is the `fat_oxidation` of the
`"Fatmax"` row. The attribute `units` gives the unit of each column. The
values of the steps are in the `steps` attribute, and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws them with the fitted curve.

## Details

VO2 and VCO2 are averaged over the last minute of each completed step
(`average_last`), and the fat and carbohydrate oxidation of each step
are calculated from them
([`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md)).
Steps with a respiratory exchange ratio above 1 are left out: there fat
oxidation is zero, and Achten et al. (2002) shortened the steps to 2
minutes once it reached 1.0, to reach exhaustion.

**Maximal fat oxidation and Fatmax.** A third-order polynomial through
zero is fitted to fat oxidation against VO2, and its highest point
within the steps of the test gives both (Cheneviere et al., 2009; Croci
et al., 2014). The highest measured step is given beside it
(`"Fatmax (measured)"`): it is what Achten et al. (2002) defined, and it
can be off by one step. A fitted curve is recommended by
Chrzanowski-Smith et al. (2020) and Hogan et al. (2026).

**Fatmax zone**: the intensities at which the fitted fat oxidation is
within 10% of the maximum (Achten et al., 2002).

**Fatmin**: the intensity at which fat oxidation reaches zero, where the
respiratory exchange ratio reaches 1 (Achten et al., 2002). It is read
between the steps on either side.

**Crossover**: the intensity at which carbohydrate gives `crossover`
percent of the energy. Brooks and Mercier (1994) defined it as the
intensity from which the energy from carbohydrate "predominates" over
the energy from fat: 50%, the default. The Montpellier group places it
where carbohydrate gives 70% of the energy, at a respiratory exchange
ratio of about 0.90 (Michallet et al., 2008; Brun et al., 2022): use
`crossover = 70` to compare with their studies. It is read between the
steps on either side with a straight line, whippr's choice: no source
gives a method, and Michallet et al. (2008) smoothed the steps first.
With the 70% definition, the crossover varied by 9% between two
treadmill tests of 12 young men, four days apart (Marzouki et al.,
2014), and by 14% between two cycling tests of 14 adults measured with
Douglas bags, and by 21% with a breath-by-breath cart (Michallet et al.,
2008).

Each intensity is given as VO2, and as the work rate and the heart rate
that go with that VO2 in the test.

**What to keep in mind.**

- The test protocol matters. The test was developed after an overnight
  fast, with steps of three or five minutes (Achten et al., 2002), and
  an overnight fast is recommended (Hogan et al., 2026).

- One test is not precise. Between two tests of the same 97 adults,
  maximal fat oxidation varied by 21% and Fatmax by 26%
  (Chrzanowski-Smith et al., 2020); in 15 trained men by 23% and 21%
  with this polynomial (Croci et al., 2014).

- Fatmax is not a threshold. Across 42 studies it was lower than the
  first threshold by 6% of VO2max, or 22 W, on average, and the two
  "should not be used interchangeably" (Hogan et al., 2026).

- From about 75% of VO2max the calculation of fat oxidation may not be
  accurate (Jeukendrup and Wallis, 2005).

## References

Achten, J., Gleeson, M., & Jeukendrup, A. E. (2002). Determination of
the exercise intensity that elicits maximal fat oxidation. Medicine &
Science in Sports & Exercise, 34(1), 92-97.
[doi:10.1097/00005768-200201000-00015](https://doi.org/10.1097/00005768-200201000-00015)

Brooks, G. A., & Mercier, J. (1994). Balance of carbohydrate and lipid
utilization during exercise: the "crossover" concept. Journal of Applied
Physiology, 76(6), 2253-2261.
[doi:10.1152/jappl.1994.76.6.2253](https://doi.org/10.1152/jappl.1994.76.6.2253)

Brun, J.-F., Myzia, J., Varlet-Marie, E., Raynaud de Mauverger, E., &
Mercier, J. (2022). Beyond the calorie paradigm: taking into account in
practice the balance of fat and carbohydrate oxidation during exercise?
Nutrients, 14(8), 1605.
[doi:10.3390/nu14081605](https://doi.org/10.3390/nu14081605)

Cheneviere, X., Malatesta, D., Peters, E. M., & Borrani, F. (2009). A
mathematical model to describe fat oxidation kinetics during graded
exercise. Medicine & Science in Sports & Exercise, 41(8), 1615-1625.
[doi:10.1249/MSS.0b013e31819e2f91](https://doi.org/10.1249/MSS.0b013e31819e2f91)

Chrzanowski-Smith, O. J., Edinburgh, R. M., Thomas, M. P., Haralabidis,
N., Williams, S., Betts, J. A., & Gonzalez, J. T. (2020). The day-to-day
reliability of peak fat oxidation and FATMAX. European Journal of
Applied Physiology, 120(8), 1745-1759.
[doi:10.1007/s00421-020-04397-3](https://doi.org/10.1007/s00421-020-04397-3)

Croci, I., Borrani, F., Byrne, N., Wood, R., Hickman, I., Cheneviere,
X., & Malatesta, D. (2014). Reproducibility of Fatmax and fat oxidation
rates during exercise in recreationally trained males. PLoS ONE, 9(6),
e97930.
[doi:10.1371/journal.pone.0097930](https://doi.org/10.1371/journal.pone.0097930)

Hogan, C., Cross, T. J., Tiong, M., Pratheepan, P., Blaxland, A.,
Machan, E., & Rooney, K. (2026). The agreement between Fatmax and the
gas-exchange and blood lactate thresholds: a systematic review and
meta-analysis. Medicine & Science in Sports & Exercise, 58(9),
2145-2162.
[doi:10.1249/mss.0000000000004027](https://doi.org/10.1249/mss.0000000000004027)

Jeukendrup, A. E., & Wallis, G. A. (2005). Measurement of substrate
oxidation during exercise by means of gas exchange measurements.
International Journal of Sports Medicine, 26(Suppl 1), S28-S37.
[doi:10.1055/s-2004-830512](https://doi.org/10.1055/s-2004-830512)

Marzouki, H., Farhani, Z., Gmada, N., Tabka, Z., Shephard, R. J., &
Bouhlel, E. (2014). Relative and absolute reliability of the crossover
and maximum fat oxidation points during treadmill running. Science &
Sports, 29(6), e107-e114.
[doi:10.1016/j.scispo.2014.07.013](https://doi.org/10.1016/j.scispo.2014.07.013)

Michallet, A.-S., Tonini, J., Regnier, J., Guinot, M., Favre-Juvin, A.,
Bricout, V., Halimi, S., Wuyam, B., & Flore, P. (2008). Methodological
aspects of crossover and maximum fat-oxidation rate point determination.
Diabetes & Metabolism, 34(5), 514-523.
[doi:10.1016/j.diabet.2008.04.004](https://doi.org/10.1016/j.diabet.2008.04.004)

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
fatmax(step_test, vo2_column = "V'O2 (STPD)", vco2_column = "V'CO2", verbose = FALSE)
#> # A tibble: 6 × 6
#>   marker               vo2 percent_vo2max work_rate heart_rate fat_oxidation
#> * <chr>              <dbl>          <dbl>     <dbl>      <dbl>         <dbl>
#> 1 Fatmax              1.53             NA      96.6         NA         0.248
#> 2 Fatmax zone, lower  1.43             NA      87.2         NA         0.223
#> 3 Fatmax zone, upper  1.62             NA     107.          NA         0.223
#> 4 Fatmax (measured)   1.56             NA     100           NA         0.339
#> 5 Fatmin              1.96             NA     143.          NA         0    
#> 6 Crossover          NA                NA      NA           NA        NA    
```
