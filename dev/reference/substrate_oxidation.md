# Fat and carbohydrate oxidation

Calculates the rates of fat and carbohydrate oxidation and the energy
expenditure from VO2 and VCO2 (indirect calorimetry).

## Usage

``` r
substrate_oxidation(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  equation = c("jeukendrup", "frayn", "peronnet"),
  intensity = c("moderate", "low"),
  urinary_nitrogen = NULL
)
```

## Arguments

- .data:

  A data frame with the VO2 and the VCO2, for example the data retrieved
  from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md),
  or averages of them.

- vo2_column, vco2_column:

  The names (quoted) of the columns containing the oxygen uptake and the
  carbon dioxide output, both in L/min or both in mL/min (not per kg).
  Default to `"VO2"` and `"VCO2"`.

- equation:

  The equations: `"jeukendrup"` (the default), `"frayn"` or
  `"peronnet"`. See `Details`.

- intensity:

  For `equation = "jeukendrup"`: `"moderate"` (the default) for exercise
  at 50 to 75% of VO2max, or `"low"` for 40 to 50%.

- urinary_nitrogen:

  The urinary nitrogen excretion, in g/day, from which protein oxidation
  is taken into account. Default to `NULL`: protein oxidation is taken
  as negligible, as is usual during exercise (Jeukendrup and Wallis,
  2005). The equations of `"peronnet"` have no protein term.

## Value

`.data` with the columns `rer` (VCO2 over VO2), `fat_oxidation` and
`carbohydrate_oxidation` (g/min), `energy_expenditure` (kcal/min) and
`fat_energy` (the percentage of the energy that comes from fat).

## Details

With VO2 and VCO2 in L/min and `n` the urinary nitrogen excretion in
g/min (`urinary_nitrogen` / 1440), the rates in g/min are:

|  |  |  |
|----|----|----|
| `equation` | Carbohydrate | Fat |
| `"jeukendrup"`, moderate | 4.210 VCO2 - 2.962 VO2 - 2.37 n | 1.695 VO2 - 1.701 VCO2 - 1.77 n |
| `"jeukendrup"`, low | 4.344 VCO2 - 3.061 VO2 - 2.37 n | 1.695 VO2 - 1.701 VCO2 - 1.77 n |
| `"frayn"` | 4.55 VCO2 - 3.21 VO2 - 2.87 n | 1.67 VO2 - 1.67 VCO2 - 1.92 n |
| `"peronnet"` | 4.585 VCO2 - 3.226 VO2 | 1.695 VO2 - 1.701 VCO2 |

The equations differ in the carbohydrate they assume to be oxidised.
Frayn (1983) and Peronnet and Massicotte (1991) count all of it as
glucose, as most equations made for rest do (Jeukendrup and Wallis,
2005). Jeukendrup and Wallis (2005) derived theirs for exercise: 20%
glucose and 80% muscle glycogen at moderate to high intensity, and half
of each at low intensity. The equations of Peronnet and Massicotte are
taken from the table of Jeukendrup and Wallis (2005). The nitrogen term
of carbohydrate of Jeukendrup and Wallis (2005) is 2.37 n in their Table
3; their Table 5 and equation 11 print 0.40 n, the term of their
equation 10 before it is divided by the factor of carbohydrate (0.40 /
0.168 = 2.38), as the other terms are. whippr uses 2.37.

The energy expenditure is the energy of the two: 9.75 kcal per gram of
fat, and per gram of carbohydrate 4.07 kcal (moderate), 3.95 kcal (low)
or 3.74 kcal (glucose, `"frayn"`) (Jeukendrup and Wallis, 2005). With
`"peronnet"` a gram of glucose gives 3.868 kcal (Peronnet and
Massicotte, 1991, Table 1), so that a litre of oxygen gives the energy
of their table: from 4.851 kcal at an RER of 0.704 (fat alone) to 5.189
kcal at 0.996 (glucose alone).

**When the numbers stop being valid.** The calculation takes all the CO2
that is breathed out to come from oxidation. During hard exercise CO2
also comes from the buffering of acid by bicarbonate, which makes fat
oxidation look lower and carbohydrate oxidation higher than they are:
from about 75% of VO2max the calculation may not be accurate (Jeukendrup
and Wallis, 2005). The equations hold from fat alone, at a respiratory
exchange ratio of about 0.705, to carbohydrate alone, at about 1 (0.9965
with `"jeukendrup"` and `"peronnet"`, 1 with `"frayn"`). Outside that
range VCO2 is taken as the nearest end of it. Above it, fat oxidation is
zero, as is commonly done (Robles-Gonzalez et al., 2021), and
carbohydrate oxidation is what the VO2 can burn: the extra CO2 is not
counted as carbohydrate. Below it, carbohydrate oxidation is zero and
fat oxidation is what the VO2 can burn. The `rer` column keeps the
measured ratio: look at it.

## References

Frayn, K. N. (1983). Calculation of substrate oxidation rates in vivo
from gaseous exchange. Journal of Applied Physiology, 55(2), 628-634.
[doi:10.1152/jappl.1983.55.2.628](https://doi.org/10.1152/jappl.1983.55.2.628)

Jeukendrup, A. E., & Wallis, G. A. (2005). Measurement of substrate
oxidation during exercise by means of gas exchange measurements.
International Journal of Sports Medicine, 26(Suppl 1), S28-S37.
[doi:10.1055/s-2004-830512](https://doi.org/10.1055/s-2004-830512)

Peronnet, F., & Massicotte, D. (1991). Table of nonprotein respiratory
quotient: an update. Canadian Journal of Sport Sciences, 16(1), 23-29.

Robles-Gonzalez, L., Gutierrez-Hellin, J., Aguilar-Navarro, M.,
Ruiz-Moreno, C., Munoz, A., Del-Coso, J., Ruiz, J. R., & Amaro-Gahete,
F. J. (2021). Inter-day reliability of resting metabolic rate and
maximal fat oxidation during exercise in healthy men using the Ergostik
gas analyzer. Nutrients, 13(12), 4308.
[doi:10.3390/nu13124308](https://doi.org/10.3390/nu13124308)

## Examples

``` r
df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
oxidation <- substrate_oxidation(df)
oxidation[c("t", "rer", "fat_oxidation", "carbohydrate_oxidation", "energy_expenditure")]
#> # Data status: raw data
#> # Time column: t
#> # Metadata: pressure 677 mmHg, temperature 20 degrees C, humidity 24 %
#> # A tibble: 390 × 5
#>        t   rer fat_oxidation carbohydrate_oxidation energy_expenditure
#>    <dbl> <dbl>         <dbl>                  <dbl>              <dbl>
#>  1     0 0.886        0.123                   0.501               3.24
#>  2     6 0.935        0.117                   1.08                5.54
#>  3    10 0.905        0.166                   0.901               5.29
#>  4    15 0.908        0.171                   0.978               5.65
#>  5    19 0.922        0.136                   0.997               5.39
#>  6    24 0.925        0.133                   1.03                5.50
#>  7    28 0.932        0.111                   0.980               5.07
#>  8    33 0.946        0.0832                  0.992               4.85
#>  9    38 0.965        0.0543                  1.11                5.04
#> 10    43 0.981        0.0242                  1.08                4.62
#> # ℹ 380 more rows

## the worked example of Jeukendrup and Wallis (2005):
## 2.07 g/min of carbohydrate and 0.41 g/min of fat
substrate_oxidation(data.frame(VO2 = 2.5, VCO2 = 2.25))
#>   VO2 VCO2 rer fat_oxidation carbohydrate_oxidation energy_expenditure
#> 1 2.5 2.25 0.9       0.41025                 2.0675           12.41466
#>   fat_energy
#> 1   32.21946
```
