# Convert VO2 to energy

The energy that an oxygen uptake stands for, in kcal/min, kJ/min or
watts, from the respiratory exchange ratio (RER) at which it was
measured.

## Usage

``` r
vo2_to_energy(
  vo2,
  rer,
  from = c("mL/min", "L/min"),
  to = c("kcal/min", "kJ/min", "W"),
  equation = c("weir", "jeukendrup", "frayn", "peronnet"),
  intensity = c("moderate", "low")
)
```

## Arguments

- vo2:

  The VO2, one value or a vector, in the unit given by `from`.

- rer:

  The respiratory exchange ratio (VCO2 over VO2) at that VO2: one value
  for all, or one for each VO2. It has no default: see `Details` for the
  values to use when it was not measured.

- from:

  The unit of `vo2`: `"mL/min"` (the default) or `"L/min"`.

- to:

  The unit of the energy: `"kcal/min"` (the default), `"kJ/min"` or
  `"W"`.

- equation:

  `"weir"` (the default), the equation of
  [`resting_metabolic_rate()`](https://fmmattioni.github.io/whippr/dev/reference/resting_metabolic_rate.md),
  or `"jeukendrup"`, `"frayn"` or `"peronnet"`, the equations of
  [`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md).

- intensity:

  For `equation = "jeukendrup"`: `"moderate"` (the default) or `"low"`.
  See
  [`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md).

## Value

The energy, in the unit given by `to`: one value for each VO2, or for
each RER when one VO2 is given.

## Details

**Energy per litre of oxygen.** A litre of oxygen releases more energy
when it burns carbohydrate than when it burns fat, and the RER says how
much of each is burned. With `"weir"` the energy is `3.9 + 1.1 * rer`
kcal per litre (Weir, 1949, equation 9), as in
[`resting_metabolic_rate()`](https://fmmattioni.github.io/whippr/dev/reference/resting_metabolic_rate.md):
it is within 1% of the classic table of Zuntz and Schumburg (Lusk, 1917)
from an RER of 0.70 to 1.00. With `"jeukendrup"`, `"frayn"` or
`"peronnet"` the energy is the one
[`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md)
gives for the same VO2 and RER: the fat and the carbohydrate oxidised,
with their energy per gram. Per litre of oxygen:

|      |           |                |                      |
|------|-----------|----------------|----------------------|
| RER  | `"weir"`  | `"jeukendrup"` | Lusk (1917)          |
| 0.70 | 4.67 kcal | 4.86 kcal      | 4.69 kcal (at 0.707) |
| 0.82 | 4.80 kcal | 4.92 kcal      | 4.83 kcal            |
| 0.90 | 4.89 kcal | 4.97 kcal      | 4.92 kcal            |
| 1.00 | 5.00 kcal | 5.02 kcal      | 5.05 kcal            |

The Jeukendrup and Wallis (2005) equations give 2 to 4% more than Weir
below an RER of 0.85, because they count 9.75 kcal per gram of fat and
were derived for exercise, and 0.4 to 2% more from 0.85 up.

**The valid range.** An RER from 0.70 (fat alone) to 1.00 (carbohydrate
alone) says which fuel is burned. Above 1.00 the extra CO2 comes from
the buffering of acid by bicarbonate or from breathing harder
(Jeukendrup and Wallis, 2005), or at rest from making fat (Frayn, 1983),
not from a fuel burned. An RER outside the range is taken as 0.70 or
1.00, with a warning; the equations of
[`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md)
hold their RER within their own range, from about 0.705 to 0.996.

**Without a measured RER.** Give one that fits the conditions. At rest,
after a mixed diet, an RER of 0.82 is the classic value: 4.825 kcal per
litre in the table of Zuntz and Schumburg (Lusk, 1917). The round "5
kcal per litre" often used for exercise matches an RER of about 0.96.
Against the table, 4.825 kcal is 3% too high at an RER of 0.70 and 4%
too low at 1.00; 5 kcal is 7% too high at 0.70 and 1% too low at 1.00.

**Units.** 1 kcal = 4.184 kJ (FAO, 2003), the thermochemical calorie,
which is exactly 4.184 J per calorie, and 1 W = 1 J/s (Thompson and
Taylor, 2008).

## References

FAO (2003). Food energy: methods of analysis and conversion factors.
Food and Nutrition Paper 77. Food and Agriculture Organization of the
United Nations, Rome.

Frayn, K. N. (1983). Calculation of substrate oxidation rates in vivo
from gaseous exchange. Journal of Applied Physiology, 55(2), 628-634.
[doi:10.1152/jappl.1983.55.2.628](https://doi.org/10.1152/jappl.1983.55.2.628)

Jeukendrup, A. E., & Wallis, G. A. (2005). Measurement of substrate
oxidation during exercise by means of gas exchange measurements.
International Journal of Sports Medicine, 26(Suppl 1), S28-S37.
[doi:10.1055/s-2004-830512](https://doi.org/10.1055/s-2004-830512)

Lusk, G. (1917). The elements of the science of nutrition (3rd ed.). W.
B. Saunders, Philadelphia.

Thompson, A., & Taylor, B. N. (2008). Guide for the use of the
International System of Units (SI). NIST Special Publication 811.
National Institute of Standards and Technology.
[doi:10.6028/NIST.SP.811e2008](https://doi.org/10.6028/NIST.SP.811e2008)

Weir, J. B. de V. (1949). New methods for calculating metabolic rate
with special reference to protein metabolism. The Journal of Physiology,
109(1-2), 1-9.
[doi:10.1113/jphysiol.1949.sp004363](https://doi.org/10.1113/jphysiol.1949.sp004363)

## See also

[`convert_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/convert_vo2.md)
to change the unit of VO2,
[`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md)
for the fat and the carbohydrate.

## Examples

``` r
## 2.5 L/min at an RER of 0.90
vo2_to_energy(2500, rer = 0.90)
#> [1] 12.225
vo2_to_energy(2500, rer = 0.90, to = "W")
#> [1] 852.49

## the same with the equations of substrate_oxidation(), its worked example
## (Jeukendrup and Wallis, 2005)
vo2_to_energy(2500, rer = 0.90, equation = "jeukendrup")
#> [1] 12.41466

## a resting VO2 of 250 mL/min, over a day
vo2_to_energy(250, rer = 0.82) * 1440
#> [1] 1728.72
```
