# Running economy

The oxygen cost and the energy cost of running at each step of a
treadmill step test.

## Usage

``` r
running_economy(
  .data,
  body_mass,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  equation = c("jeukendrup", "frayn", "peronnet"),
  average_last = 60
)
```

## Arguments

- .data:

  The data of a treadmill step test, retrieved either from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).
  Give the speeds in km/h in `step_start`, `step_increase` and
  `baseline_intensity` of
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md),
  with `work_rate_magic = TRUE`: the work rate of each step is then its
  speed.

- body_mass:

  The body mass, in kg.

- vo2_column, vco2_column:

  The names (quoted) of the columns containing the oxygen uptake and the
  carbon dioxide output (not per kg). Default to `"VO2"` and `"VCO2"`.

- equation:

  The equations: `"jeukendrup"` (the default), `"frayn"` or
  `"peronnet"`. See `Details`.

- average_last:

  How many seconds at the end of each step are averaged. Default to
  `60`.

## Value

a `whippr_economy`
[tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row per completed step: `step`, `speed` (km/h), `vo2`, `rer`,
`oxygen_cost` (mL/kg/km), `energy_cost` (kcal/kg/km) and `valid`.
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the energy cost and the oxygen cost against the speed, with the
steps that are not valid in red.

## Details

VO2 and VCO2 are averaged over the last minute of each completed step
(`average_last`).

- **Oxygen cost**: the VO2 per kilogram of body mass and per kilometre
  run, in mL/kg/km.

- **Energy cost**: the energy expenditure
  ([`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md))
  per kilogram and per kilometre, in kcal/kg/km (Fletcher et al., 2009).

The energy cost is the measure to use: the oxygen cost does not take
into account the change from fat to carbohydrate as running gets faster,
which changes the energy that each litre of oxygen yields. In 172
trained runners the energy cost rose by 3.7% from the slowest to the
fastest step below the lactate turn point, while the oxygen cost did not
change (Shaw et al., 2014). The typical error of either was about 3%
(Shaw et al., 2014).

Steps with a respiratory exchange ratio above 1 are marked as not valid:
above the maximal lactate steady state, energy that is not measured by
the gas exchange contributes (Fletcher et al., 2009).

## References

Fletcher, J. R., Esau, S. P., & MacIntosh, B. R. (2009). Economy of
running: beyond the measurement of oxygen uptake. Journal of Applied
Physiology, 107(6), 1918-1922.
[doi:10.1152/japplphysiol.00307.2009](https://doi.org/10.1152/japplphysiol.00307.2009)

Shaw, A. J., Ingham, S. A., & Folland, J. P. (2014). The valid
measurement of running economy in runners. Medicine & Science in Sports
& Exercise, 46(10), 1968-1973.
[doi:10.1249/MSS.0000000000000311](https://doi.org/10.1249/MSS.0000000000000311)
