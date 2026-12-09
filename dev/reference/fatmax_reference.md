# Reference values for maximal fat oxidation and Fatmax

Mean, standard deviation and percentiles of maximal fat oxidation (MFO)
and Fatmax in five groups, pooled from studies on a cycle ergometer
after an overnight fast (Maunder et al., 2018).

## Usage

``` r
fatmax_reference
```

## Format

A tibble with one row per measure and group:

- measure:

  `"mfo"` (maximal fat oxidation, g/min) or `"fatmax"` (% of VO2max).

- population:

  `"endurance-trained, lean"`, `"recreationally active, lean"` or
  `"overweight or obese"`.

- sex:

  `"male"` or `"female"`.

- n:

  The number of participants.

- mean, sd:

  The mean and standard deviation.

- p20, p40, p60, p80:

  The percentiles, from a normal distribution with that mean and
  standard deviation.

## Source

Tables 1 and 2 of Maunder, E., Plews, D. J., & Kilding, A. E. (2018).
Contextualising maximal fat oxidation during exercise: determinants and
normative values. Frontiers in Physiology, 9, 599.
[doi:10.3389/fphys.2018.00599](https://doi.org/10.3389/fphys.2018.00599)

## Details

Endurance-trained: a mean VO2max above 55 mL/kg/min and training for
endurance events. Recreationally active: active, not training for
endurance events, a VO2max below 55 mL/kg/min. Overweight or obese: a
body fat above 25% (men) or 30% (women), or a body mass index of 25 or
more. See
[`fatmax()`](https://fmmattioni.github.io/whippr/dev/reference/fatmax.md).
