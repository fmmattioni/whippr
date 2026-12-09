# Training zones from a ramp test

Builds three or five training zones from the gas exchange threshold
(GET) and the respiratory compensation point (RCP) of a ramp test, with
the zone boundaries at the boundaries of the exercise intensity domains:
below the GET is the moderate domain, from the GET to the RCP the heavy
domain, and above the RCP the severe domain (Jamnick et al., 2020). The
work rates of the zones are constant work rates: the VO2 of each
threshold is turned into the work rate that elicits it during constant
exercise with
[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md),
not read from the ramp.

## Usage

``` r
incremental_zones(
  .data,
  vo2_get,
  vo2_rcp,
  mrt,
  model = 3,
  heart_rate_column = "HR",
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

- vo2_get, vo2_rcp:

  The VO2 at the gas exchange threshold and at the respiratory
  compensation point, in the unit of `vo2_column`, which you have
  identified (see
  [`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)).

- mrt:

  The mean response time: the result of
  [`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md),
  or a number of seconds.

- model:

  The number of zones: `3` (default) or `5`.

- heart_rate_column:

  The name (quoted) of the heart rate column. Default to `"HR"`. `NULL`
  leaves the heart rate out.

- method, heavy_gain, heavy_step_vo2, heavy_step_work_rate:

  How the RCP is turned into a constant work rate: see
  [`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md).

- vo2_column:

  The name (quoted) of the column containing the absolute oxygen uptake
  (VO2) data. Default to `"VO2"`.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

## Value

a `whippr_zones`
[tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row per zone: `zone`, `domain`, the constant `work_rate_from`
and `work_rate_to` (W), `vo2_from` and `vo2_to`, `vo2max_from` and
`vo2max_to` (% of the highest VO2 of the ramp) and `heart_rate_from` and
`heart_rate_to`. The first zone has no lower bound and the last no upper
bound. Plot it with
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).

## Details

- **Three zones** (`model = 3`): zone 1 is the moderate domain, zone 2
  the heavy domain and zone 3 the severe domain.

- **Five zones** (`model = 5`): zones 1 and 2 split the moderate domain,
  zone 3 is the heavy domain, and zones 4 and 5 split the severe domain.
  This follows the shape of the five-zone scale of Seiler (2010), whose
  zones are set by percent of VO2max, heart rate and blood lactate, not
  by the thresholds, and which he calls "somewhat arbitrary". No
  accepted marker splits the moderate domain (Bishop et al., 2025), and
  the split of the severe domain is a convention too. whippr splits them
  as lactater does: zone 2 starts at 75% of the work rate of the GET,
  and zone 5 halfway between the work rate of the RCP and the peak work
  rate of the ramp.

**VO2.** The VO2 at a boundary is the VO2 of the threshold, and inside
the moderate domain the VO2 that the work rate elicits in a steady
state, read from the ramp. In the severe domain VO2 does not settle, so
the boundary between zones 4 and 5 has no VO2. `vo2max_from` and
`vo2max_to` give the VO2 in percent of the highest 30-s rolling average
of the ramp.

**Heart rate.** The heart rate at a boundary is the heart rate of the
ramp (30-s rolling average) at the moment its VO2 reached the VO2 of the
boundary: at the moment of the threshold, not at the corrected work
rate. At the RCP this heart rate was within 2 beats/min (standard
deviation 5) of the heart rate at the end of 30 minutes at the maximal
lactate steady state in 19 adults, while the heart rate of the ramp at
the corrected work rate was 13 to 15 beats/min lower (Caen et al.,
2021). No study has checked this at the GET. During constant exercise
heart rate keeps rising, in every domain, more than VO2 does (Zuccarelli
et al., 2018; Teso et al., 2025): at the maximal lactate steady state it
rose from 160 to 167 beats/min between minutes 10 and 30 in 100 adults
(Iannetta et al., 2020). A heart rate zone therefore holds for the first
part of a session, and a fixed heart rate means a falling work rate as
the session goes on. The boundary between zones 4 and 5 has no heart
rate, for the same reason it has no VO2.

## References

Bishop, D. J., Beck, B., Biddle, S. J. H., DeNay, K. L., Ferri, A.,
Gibala, M. J., Headley, S., Jones, A. M., Jung, M., Lee, M. J.-C.,
Moholdt, T., Newton, R. U., Nimphius, S., Pescatello, L. S., Saner, N.
J., & Tzarimas, C. (2025). Physical activity and exercise intensity
terminology: a joint American College of Sports Medicine (ACSM) expert
statement and Exercise and Sport Science Australia (ESSA) consensus
statement. Medicine & Science in Sports & Exercise, 57(11), 2599-2613.
[doi:10.1249/MSS.0000000000003795](https://doi.org/10.1249/MSS.0000000000003795)

Caen, K., Pogliaghi, S., Lievens, M., Vermeire, K., Bourgois, J. G., &
Boone, J. (2021). Ramp vs. step tests: valid alternatives to determine
the maximal lactate steady-state intensity? European Journal of Applied
Physiology, 121(7), 1899-1907.
[doi:10.1007/s00421-021-04620-9](https://doi.org/10.1007/s00421-021-04620-9)

Iannetta, D., Inglis, E. C., Mattu, A. T., Fontana, F. Y., Pogliaghi,
S., Keir, D. A., & Murias, J. M. (2020). A critical evaluation of
current methods for exercise prescription in women and men. Medicine &
Science in Sports & Exercise, 52(2), 466-473.
[doi:10.1249/MSS.0000000000002147](https://doi.org/10.1249/MSS.0000000000002147)

Jamnick, N. A., Pettitt, R. W., Granata, C., Pyne, D. B., & Bishop, D.
J. (2020). An examination and critique of current methods to determine
exercise intensity. Sports Medicine, 50(10), 1729-1756.
[doi:10.1007/s40279-020-01322-8](https://doi.org/10.1007/s40279-020-01322-8)

Seiler, S. (2010). What is best practice for training intensity and
duration distribution in endurance athletes? International Journal of
Sports Physiology and Performance, 5(3), 276-291.
[doi:10.1123/ijspp.5.3.276](https://doi.org/10.1123/ijspp.5.3.276)

Teso, M., Colosio, A. L., Loi, M., Boone, J., & Pogliaghi, S. (2025).
Predicting heart rate slow component dynamics: a model across exercise
intensities, age, and sex. Sports, 13(2), 45.
[doi:10.3390/sports13020045](https://doi.org/10.3390/sports13020045)

Zuccarelli, L., Porcelli, S., Rasica, L., Marzorati, M., & Grassi, B.
(2018). Comparison between slow components of HR and VO2 kinetics:
functional significance. Medicine & Science in Sports & Exercise, 50(8),
1649-1657.
[doi:10.1249/MSS.0000000000001612](https://doi.org/10.1249/MSS.0000000000001612)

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
mrt <- incremental_mrt(ramp, vo2_get = 2000)
## with thresholds at 2000 and 2900 mL/min, identified by eye
zones <- incremental_zones(ramp, vo2_get = 2000, vo2_rcp = 2900, mrt = mrt)
zones
#> # A tibble: 3 × 10
#>    zone domain work_rate_from work_rate_to vo2_from vo2_to vo2max_from vo2max_to
#>   <int> <chr>           <dbl>        <dbl>    <dbl>  <dbl>       <dbl>     <dbl>
#> 1     1 moder…            NA          133.       NA   2000        NA        57.3
#> 2     2 heavy            133.         195.     2000   2900        57.3      83.0
#> 3     3 severe           195.          NA      2900     NA        83.0      NA  
#> # ℹ 2 more variables: heart_rate_from <dbl>, heart_rate_to <dbl>
autoplot(zones)

incremental_zones(ramp, vo2_get = 2000, vo2_rcp = 2900, mrt = mrt, model = 5)
#> # A tibble: 5 × 10
#>    zone domain work_rate_from work_rate_to vo2_from vo2_to vo2max_from vo2max_to
#>   <int> <chr>           <dbl>        <dbl>    <dbl>  <dbl>       <dbl>     <dbl>
#> 1     1 moder…           NA           99.8      NA   1672.        NA        47.9
#> 2     2 moder…           99.8        133.     1672.  2000         47.9      57.3
#> 3     3 heavy           133.         195.     2000   2900         57.3      83.0
#> 4     4 severe          195.         249.     2900     NA         83.0      NA  
#> 5     5 severe          249.          NA        NA     NA         NA        NA  
#> # ℹ 2 more variables: heart_rate_from <dbl>, heart_rate_to <dbl>
```
