# Convert VO2 between units

Changes the unit of a VO2: litres or millilitres per minute, per kg of
body mass, or METs.

## Usage

``` r
convert_vo2(vo2, from, to, body_mass = NULL)
```

## Arguments

- vo2:

  The VO2, one value or a vector.

- from, to:

  The units: `"mL/min"`, `"L/min"`, `"mL/kg/min"` or `"MET"`.

- body_mass:

  The body mass, in kg: one value, or one for each VO2. Needed to go
  from a VO2 per minute to one per kg or to METs, or back.

## Value

The VO2, a vector as long as `vo2`, in the unit given by `to`.

## Details

One MET is 3.5 mL/kg/min. Jette et al. (1990) define it as the VO2 of
sitting quietly at rest, and call 3.5 an approximate average: it is a
convention, not a measurement. In 769 adults (83% women, mean BMI about
30), the VO2 measured lying at rest after a 12-hour fast was 2.6 ± 0.4
mL/kg/min, and 98% of them were below 3.5. The MET was 35% higher than
their measured VO2 on average (Byrne et al., 2005).

## References

Byrne, N. M., Hills, A. P., Hunter, G. R., Weinsier, R. L., & Schutz, Y.
(2005). Metabolic equivalent: one size does not fit all. Journal of
Applied Physiology, 99(3), 1112-1119.
[doi:10.1152/japplphysiol.00023.2004](https://doi.org/10.1152/japplphysiol.00023.2004)

Jette, M., Sidney, K., & Blumchen, G. (1990). Metabolic equivalents
(METS) in exercise testing, exercise prescription, and evaluation of
functional capacity. Clinical Cardiology, 13(8), 555-565.
[doi:10.1002/clc.4960130809](https://doi.org/10.1002/clc.4960130809)

## See also

[`vo2_to_energy()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_to_energy.md)
for the energy of a VO2.

## Examples

``` r
convert_vo2(3.5, from = "L/min", to = "mL/kg/min", body_mass = 70)
#> [1] 50
convert_vo2(50, from = "mL/kg/min", to = "MET")
#> [1] 14.28571
convert_vo2(c(10, 12), from = "MET", to = "L/min", body_mass = 70)
#> [1] 2.45 2.94
```
