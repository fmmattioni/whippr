# Constant work rates from a ramp test

Gives the constant work rate at which a VO2 of the ramp test is reached,
for example the VO2 at a threshold. Below the gas exchange threshold the
work rate of the ramp is corrected for the mean response time. Above it,
that is not enough, and one of two published corrections is applied.

## Usage

``` r
incremental_work_rate(
  .data,
  vo2,
  mrt,
  vo2_get,
  vo2_rcp = NULL,
  method = NULL,
  heavy_gain = 14.2,
  heavy_step_vo2 = NULL,
  heavy_step_work_rate = NULL,
  vo2_column = "VO2",
  verbose = TRUE
)
```

## Arguments

- .data:

  The data retrieved either from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md),
  for a ramp test with a work rate.

- vo2:

  The VO2 values to translate, for example `c(GET = 2000, RCP = 2900)`.

- mrt:

  The mean response time: the result of
  [`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md),
  or a number of seconds.

- vo2_get:

  The VO2 at the gas exchange threshold (lactate threshold), which you
  have identified.

- vo2_rcp:

  The VO2 at the respiratory compensation point, when you have
  identified it: the line above the gas exchange threshold ends there.
  Default to `NULL`.

- method:

  What is done above the gas exchange threshold: `"step"`, `"gap"` or
  `"shift"`. Default to `"step"` when a heavy bout is given, and to
  `"gap"` otherwise. See `Details`.

- heavy_gain:

  For `method = "gap"`: the rise in VO2 per watt of constant work rate
  exercise above the gas exchange threshold, in mL/min/W. Default to
  `14.2`.

- heavy_step_vo2, heavy_step_work_rate:

  For `method = "step"`: the VO2 at the end of a constant work rate bout
  between the two thresholds (the mean of its last two minutes), and its
  work rate in watts.

- vo2_column:

  The name (quoted) of the column containing the absolute oxygen uptake
  (VO2) data. Default to `"VO2"`.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row per VO2: `name`, `vo2`, `domain` (`"moderate"` up to the
gas exchange threshold, `"heavy"` above it), `ramp_work_rate` (the work
rate of the ramp at that VO2), `work_rate` (the constant work rate) and
`method`.

## Details

Two lines are fitted to VO2 against the work rate of the ramp, below and
above the gas exchange threshold, and the work rate of the ramp at each
VO2 is read from them (Caen et al., 2020). A plateau of VO2 at the end
of the test is left out of the line above the threshold, as in Caen et
al. (2020): the line ends at the respiratory compensation point
(`vo2_rcp`) when it is given, and before the final 50 W of the ramp when
VO2 reached a plateau there (see `Plateau` in
[`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)).

**Up to the gas exchange threshold**, the mean response time, in watts,
is taken off. Caen et al. (2020) found this to be right within 0.4 W on
average, with a standard deviation of 7.3 W.

**Above it**, during constant work rate exercise VO2 keeps rising for
minutes (the slow component), so that a given VO2 is reached at a lower
work rate than the ramp says, beyond the mean response time. Taking only
the mean response time off gave work rates 17 W too high on average
(standard deviation 16 W; Caen et al., 2020), and more with steeper
ramps (Iannetta et al., 2019). Keir et al. (2018) conclude that the ramp
shifted by its mean response time cannot be used above the threshold.

- `"gap"` (Caen et al., 2020). The work rate is lowered further by
  \$\$(PO\_{ramp} - PO\_{GET}) \cdot (G\_{heavy} - s\_{2}) /
  G\_{heavy}\$\$ where `PO_ramp` and `PO_GET` are the work rates of the
  ramp at the VO2 and at the gas exchange threshold, `s2` the slope of
  the ramp above the threshold and `G_heavy` (`heavy_gain`) the rise in
  VO2 per watt of constant work rate exercise above the threshold. Caen
  et al. (2020) measured 14.2 mL/min/W (standard deviation 2.4) in nine
  young men. With each man's own value the work rates were right within
  2.9 W on average (standard deviation 16 W); with 14.2 for everyone,
  within 0.9 W (11 W) in a second group of eight women, and within 2 W
  (12 W) of the maximal lactate steady state in 19 adults (Caen et al.,
  2021). Stuer et al. (2025) measured 12.4 (2.1) in seven men and seven
  women. One mL/min/W changes the result by 3 to 4 W (Caen et al.,
  2021).

- `"step"`, the step-ramp-step protocol (Iannetta et al., 2020). A bout
  at a constant work rate between the two thresholds is performed after
  the ramp, for example 12 minutes at 50 to 65% of the peak work rate. A
  line is drawn from the gas exchange threshold, at its corrected work
  rate, to the VO2 and work rate of that bout, and the work rate of each
  VO2 is read from it. All ten participants held the work rate found for
  the respiratory compensation point for 30 minutes with stable VO2 and
  lactate. It needs no assumed value.

- `"shift"`: the mean response time only. For comparison.

The corrections are for VO2 values up to the respiratory compensation
point: above it there is no constant work rate at which VO2 stays at
that value (Caen et al., 2020).

## References

Caen, K., Boone, J., Bourgois, J. G., Colosio, A. L., & Pogliaghi, S.
(2020). Translating ramp VO2 into constant power output: a novel
strategy that minds the gap. Medicine & Science in Sports & Exercise,
52(9), 2020-2028.
[doi:10.1249/MSS.0000000000002328](https://doi.org/10.1249/MSS.0000000000002328)

Caen, K., Pogliaghi, S., Lievens, M., Vermeire, K., Bourgois, J. G., &
Boone, J. (2021). Ramp vs. step tests: valid alternatives to determine
the maximal lactate steady-state intensity? European Journal of Applied
Physiology, 121(7), 1899-1907.
[doi:10.1007/s00421-021-04620-9](https://doi.org/10.1007/s00421-021-04620-9)

Iannetta, D., de Almeida Azevedo, R., Keir, D. A., & Murias, J. M.
(2019). Establishing the VO2 versus constant-work-rate relationship from
ramp-incremental exercise: simple strategies for an unsolved problem.
Journal of Applied Physiology, 127(6), 1519-1527.
[doi:10.1152/japplphysiol.00508.2019](https://doi.org/10.1152/japplphysiol.00508.2019)

Iannetta, D., Inglis, E. C., Pogliaghi, S., Murias, J. M., & Keir, D. A.
(2020). A "step-ramp-step" protocol to identify the maximal metabolic
steady state. Medicine & Science in Sports & Exercise, 52(9), 2011-2019.
[doi:10.1249/MSS.0000000000002343](https://doi.org/10.1249/MSS.0000000000002343)

Keir, D. A., Paterson, D. H., Kowalchuk, J. M., & Murias, J. M. (2018).
Using ramp-incremental VO2 responses for constant-intensity exercise
selection. Applied Physiology, Nutrition, and Metabolism, 43(9),
882-892.
[doi:10.1139/apnm-2017-0826](https://doi.org/10.1139/apnm-2017-0826)

Stuer, L., Boone, J., Mucci, P., Colosio, A. L., Bourgois, J. G., &
Caen, K. (2025). Linear modelling of the VO2/PO-relationship during
constant work rate exercise. Medicine & Science in Sports & Exercise,
57(6), 1275-1283.
[doi:10.1249/MSS.0000000000003647](https://doi.org/10.1249/MSS.0000000000003647)

## Examples

``` r
df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
ramp <- incremental_normalize(
  df,
  incremental_type = "ramp",
  baseline_length = 240,
  work_rate_magic = TRUE,
  baseline_intensity = 20,
  ramp_increase = 25
)
ramp <- detect_outliers(ramp, test_type = "incremental", verbose = FALSE)

## with thresholds at 2000 and 2900 mL/min, identified elsewhere
mrt <- incremental_mrt(ramp, vo2_get = 2000)
incremental_work_rate(
  ramp, vo2 = c(GET = 2000, RCP = 2900), mrt = mrt, vo2_get = 2000, vo2_rcp = 2900
)
#> # A tibble: 2 × 6
#>   name    vo2 domain   ramp_work_rate work_rate method
#>   <chr> <dbl> <chr>             <dbl>     <dbl> <chr> 
#> 1 GET    2000 moderate           157.      133. shift 
#> 2 RCP    2900 heavy              238.      195. gap   
```
