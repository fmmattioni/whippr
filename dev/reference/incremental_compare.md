# Compare two incremental tests

Compares two incremental tests of the same athlete (for example before
and after a training block): the change in VO2max, in peak work rate and
in the VO2 at the thresholds, and whether each change is larger than two
tests differ by when nothing changed.

## Usage

``` r
incremental_compare(
  before,
  after,
  thresholds_before = NULL,
  thresholds_after = NULL,
  cv = NULL,
  swc = 0,
  level = 0.9
)
```

## Arguments

- before, after:

  The results of
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  or
  [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  for the two tests.

- thresholds_before, thresholds_after:

  The VO2 at the thresholds of each test, as a named vector in the unit
  of VO2, for example `c(GET = 2000, RCP = 2900)`. Thresholds found in
  both are compared. Default to `NULL`.

- cv:

  The test-retest coefficient of variation (%): one number for every
  measure, or a named vector that adds to or replaces the defaults, for
  example `c(RCP = 4, VT1 = 6)`. See `Details`.

- swc:

  The smallest worthwhile change, in % of the value before. Default to
  `0`.

- level:

  The confidence level of the interval. Default to `0.9`.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row per measure found in both tests: `measure`, `before`,
`after`, `change`, `change_percent`, the interval of the change
(`change_low`, `change_high`), the `cv` (%) it was computed with, the
`noise` (`sqrt(2)` times the typical error: the usual difference between
two tests when nothing changed), the `ratio` of the change to that noise
(at 1, the change is as large as two tests usually differ by anyway) and
the `verdict`. The units are those of the results: VO2 as in the file,
relative VO2 per kg, work rate in W.

## Details

A value moves between two tests even when fitness did not change, by the
day-to-day variation of the athlete and the error of the measurement.
Each change is therefore given with an interval, change ± z ×
\\\sqrt{2}\\ × typical error, where the typical error is the coefficient
of variation (`cv`) times the value before: when nothing changed, the
difference between two tests of the same athlete scatters by
\\\sqrt{2}\\ typical errors (Hopkins, 2000). The `verdict` is
`"beyond the noise"` when the whole interval lies beyond the smallest
worthwhile change (`swc`; beyond zero by default), and
`"within the noise"` otherwise. At the default 90%, an unchanged value
is called beyond the noise in 10% of comparisons. A change within the
noise is not a sign that nothing changed: one pair of tests cannot tell.
Graded words such as "likely" are not used, because they read a
confidence interval as the probability of the true change (Sainani,
2018).

## Default coefficients of variation

The best `cv` is the one of your own lab: your analyzer, protocol,
averaging and participants. Measure it from tests repeated over a short
time, a few days apart, with no true change in between (Hopkins, 2000).
The defaults are typical errors expressed as a percentage of the value,
from the studies below, each from a small group, so read them as a rough
guide.

- **VO2max, absolute: 2.5%.** Knaier et al. (2019), Table 3: 13 young
  athletes (8 men, 5 women), cycling ramps of 25 W/min (20 for the
  women), highest 30 s, on two days at the same time of day.

- **VO2max, relative: 2.5%.** Martin-Rincon et al. (2019), Table 4: 2.0
  and 2.5% in two groups of 9 participants of the same fitness (about 49
  mL/kg/min), with 30-s averages.

- **Peak work rate: 1.7%.** Knaier et al. (2019), Table 3, as above.

- **GET: 6.8%.** Amann et al. (2004), Table 5: the VO2 at the V-slope
  threshold, in 20 trained male cyclists, ramp of 25 W/min, 48 h apart.

- **RCP: 5.7%.** Caen et al. (2022), Table 3: the VO2 at the RCP, in 10
  active women, ramp of 30 W/min, 4 weeks apart.

Other values show how much the noise depends on the participants and the
lab:

- **VO2max.** Martin-Rincon et al. (2019, Table 2) found 2.2% in 11
  endurance-trained participants tested twice on the same day, and 6.8%
  in 62 participants of a wide range of fitness tested at least 48 h
  apart, each group on its own analyzer; with fitness matched, the two
  analyzers gave the same (2.0 and 2.5%), so the difference came from
  the participants. Katch et al. (1982) found 5.6% in 5 trained runners
  over 8 to 20 tests in 2 to 4 weeks, 90% of it biological variation
  rather than error of the equipment. Kuipers et al. (1985) found 7.9%
  in 10 active men tested every week for 9 to 12 months. Amann et
  al. (2004) found 2.7%.

- **Peak work rate.** About 1 to 2% in trained male cyclists (Hopkins et
  al., 2001, Table VIII), 2.6% in Amann et al. (2004), and 5.0% over a
  year in Kuipers et al. (1985). Across studies, VO2peak varied 1.5
  times as much as the peak work rate of the same test (Hopkins et al.,
  2001, Table X).

- **Thresholds.** Amann et al. (2004) found 5.5% for the VO2 at the
  threshold of VE/VO2, and 10.6% at the first rise of VE/VCO2 (closer to
  the RCP). The thresholds have no default under other names: give one
  in `cv`, or their `verdict` is `NA`.

Compare tests averaged the same way: the highest VO2 falls as the
average gets longer (Martin-Rincon et al., 2019). A warning says so when
the `averaging` of the two results differs.

## References

Amann, M., Subudhi, A. W., Walker, J., Eisenman, P., Shultz, B., &
Foster, C. (2004). An evaluation of the predictive validity and
reliability of ventilatory threshold. Medicine & Science in Sports &
Exercise, 36(10), 1716-1722.
[doi:10.1249/01.MSS.0000142305.18543.34](https://doi.org/10.1249/01.MSS.0000142305.18543.34)

Caen, K., Bourgois, J. G., Stassijns, E., & Boone, J. (2022). A
longitudinal study on the interchangeable use of whole-body and local
exercise thresholds in cycling. European Journal of Applied Physiology,
122(7), 1657-1670.
[doi:10.1007/s00421-022-04942-2](https://doi.org/10.1007/s00421-022-04942-2)

Hopkins, W. G. (2000). Measures of reliability in sports medicine and
science. Sports Medicine, 30(1), 1-15.
[doi:10.2165/00007256-200030010-00001](https://doi.org/10.2165/00007256-200030010-00001)

Hopkins, W. G., Schabort, E. J., & Hawley, J. A. (2001). Reliability of
power in physical performance tests. Sports Medicine, 31(3), 211-234.
[doi:10.2165/00007256-200131030-00005](https://doi.org/10.2165/00007256-200131030-00005)

Katch, V. L., Sady, S. S., & Freedson, P. (1982). Biological variability
in maximum aerobic power. Medicine & Science in Sports & Exercise,
14(1), 21-25.
[doi:10.1249/00005768-198201000-00004](https://doi.org/10.1249/00005768-198201000-00004)

Knaier, R., Niemeyer, M., Wagner, J., Infanger, D., Hinrichs, T., Klenk,
C., Frutig, S., Cajochen, C., & Schmidt-Trucksass, A. (2019). Which
cutoffs for secondary VO2max criteria are robust to diurnal variations?
Medicine & Science in Sports & Exercise, 51(5), 1006-1013.
[doi:10.1249/MSS.0000000000001869](https://doi.org/10.1249/MSS.0000000000001869)

Kuipers, H., Verstappen, F. T. J., Keizer, H. A., Geurten, P., & van
Kranenburg, G. (1985). Variability of aerobic performance in the
laboratory and its physiologic correlates. International Journal of
Sports Medicine, 6(4), 197-201.
[doi:10.1055/s-2008-1025839](https://doi.org/10.1055/s-2008-1025839)

Martin-Rincon, M., Gonzalez-Henriquez, J. J., Losa-Reyna, J.,
Perez-Suarez, I., Ponce-Gonzalez, J. G., de La Calle-Herrero, J.,
Perez-Valera, M., Perez-Lopez, A., Curtelin, D., Cherouveim, E. D.,
Morales-Alamo, D., & Calbet, J. A. L. (2019). Impact of data averaging
strategies on VO2max assessment: mathematical modelling and reliability.
Scandinavian Journal of Medicine & Science in Sports, 29(10), 1473-1488.
[doi:10.1111/sms.13495](https://doi.org/10.1111/sms.13495)

Sainani, K. L. (2018). The problem with "magnitude-based inference".
Medicine & Science in Sports & Exercise, 50(10), 2166-2176.
[doi:10.1249/MSS.0000000000001645](https://doi.org/10.1249/MSS.0000000000001645)

## Examples

``` r
## two ramp tests, the second after training: a higher VO2max and a later threshold
ramp <- function(vo2max, seed) {
  simulate_vo2(c(240, 840), c(20, 20), c(20, 370), vo2max = vo2max, seed = seed) |>
    vo2_max(
      incremental_type = "ramp", has_baseline = TRUE, baseline_length = 240, work_rate_magic = TRUE,
      baseline_intensity = 20, ramp_increase = 25, verbose = FALSE
    )
}
incremental_compare(
  ramp(3300, 1), ramp(3600, 2),
  thresholds_before = c(GET = 1900, RCP = 2700), thresholds_after = c(GET = 2050, RCP = 2950)
)
#> Exhaustion at 1030 s, at 349 W: the work done above the critical power (220 W) reached W' (20 kJ). The simulation ends there.
#> Exhaustion at 1030 s, at 349 W: the work done above the critical power (220 W) reached W' (20 kJ). The simulation ends there.
#> # A tibble: 4 × 11
#>   measure       before after  change change_percent change_low change_high    cv
#>   <chr>          <dbl> <dbl>   <dbl>          <dbl>      <dbl>       <dbl> <dbl>
#> 1 vo2max_absol…  3329. 3625. 296.            8.88        102.        489.    2.5
#> 2 work_rate_pe…   349.  349.   0.292         0.0836      -13.5        14.1   1.7
#> 3 GET            1900  2050  150             7.89       -151.        451.    6.8
#> 4 RCP            2700  2950  250             9.26       -108.        608.    5.7
#> # ℹ 3 more variables: noise <dbl>, ratio <dbl>, verdict <chr>
```
