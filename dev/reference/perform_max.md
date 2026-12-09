# Perform VO2max calculation

It calculates the highest VO2, heart rate and respiratory exchange ratio
(RER) of an incremental test and its peak work rate, and tests whether
VO2 reached a plateau.

## Usage

``` r
perform_max(
  .data,
  vo2_column = "VO2",
  vo2_relative_column = NULL,
  heart_rate_column = "HR",
  rer_column = "R",
  average_method = c("rolling", "bin"),
  average_length = 30,
  average_unit = c("seconds", "breaths"),
  plateau_interval = 50,
  plateau_cutoff = NULL,
  age = NULL,
  lactate = NULL,
  rpe = NULL,
  verbose = TRUE
)

# S3 method for class 'whippr_max'
autoplot(object, ...)
```

## Arguments

- .data:

  The data retrieved either from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).

- vo2_column:

  The name (quoted) of the column containing the absolute oxygen uptake
  (VO2) data. Default to `"VO2"`.

- vo2_relative_column:

  The name (quoted) of the column containing the relative to body weight
  oxygen uptake (VO2) data. Default to `NULL`.

- heart_rate_column:

  The name (quoted) of the column containing the heart rate (HR) data.
  Default to `"HR"`. Left out when it is `NULL`, not in the data, or has
  no heart rate (a heart rate of 0 counts as missing).

- rer_column:

  The name (quoted) of the column containing the respiratory exchange
  ratio (RER) data. Default to `"R"`. Left out when it is `NULL` or not
  in the data.

- average_method:

  `"rolling"` (the default) for the highest mean of `average_length`
  consecutive seconds or breaths, or `"bin"` for the highest of the bins
  of that length, counted from the start of the test. Only full bins are
  used.

- average_length:

  The length of the average. Default to `30`.

- average_unit:

  What `average_length` counts: `"seconds"` (the default) or
  `"breaths"`.

- plateau_interval:

  The work rate range at the end of a ramp test, in watts, over which a
  plateau is looked for. Default to `50`. See `Plateau`.

- plateau_cutoff:

  The increase in VO2 below which there is a plateau, in the unit of VO2
  per watt for a ramp test and per step for a step test. Default to
  `NULL`: half of the increase of the test itself before its end.

- age:

  The age, in years, for the secondary criteria. Default to `NULL`: they
  are not reported. See `Secondary criteria`.

- lactate, rpe:

  The peak blood lactate after the test, in mmol/L, and the rating of
  perceived exertion at its end, on the Borg scale from 6 to 20, for the
  secondary criteria. Default to `NULL`.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

- object:

  The result of `perform_max()` or
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md).

- ...:

  Not used.

## Value

a `whippr_max`
[tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
containing one row and the following columns:

- vo2max_absolute:

  The highest VO2. It is a VO2max when `plateau` is `TRUE`, and a
  VO2peak otherwise.

- vo2max_relative:

  The same for the VO2 relative to body mass.

- work_rate_peak:

  The peak work rate (maximal aerobic power), in watts. See
  `Peak work rate`.

- heart_rate_max:

  The highest heart rate.

- rer_max:

  The highest RER.

- plateau:

  Whether VO2 reached a plateau; missing when it could not be assessed.

- final_increase:

  The increase in VO2 at the end of the test: per watt over the final
  `plateau_interval` of a ramp test, from the next-to-last to the last
  completed step of a step test.

- expected_increase:

  The increase in VO2 before the end of the test, in the same unit.

- test_duration:

  The duration of the test, in seconds, without the baseline.

- averaging:

  How VO2 and RER were averaged.

The units of the columns are in the `units` attribute, named by column.
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws VO2 against the work rate (or the time) with the highest value and
the lines of the plateau test. With `age`, `lactate` or `rpe`, the
attribute `secondary_criteria` is a tibble with one row per criterion
and cut-off: `criterion`, `value`, `cutoff`, `met`, `rule` (the cut-off
in words) and `source` (`"classical"` or `"Wagner et al. (2020)"`).

## The highest values

Only the test itself is analysed: the baseline and the recovery (see
`test_end` in
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md))
are left out, and so are the outliers.

The highest VO2 depends on how the breaths are averaged: it fell by 7 to
10% from averages of 6 to averages of 60 breaths in the tests of
Martin-Rincon et al. (2019). An average of 30 seconds or of 15 breaths
is recommended by Robergs et al. (2010), and 15 to 20 seconds or breaths
by Martin-Rincon et al. (2019). The default is the highest mean of 30
consecutive seconds, a common choice (Knaier et al., 2019; Wagner et
al., 2020), which does not depend on where the bins start. The
`averaging` column of the result says what was done: report it with the
value.

The highest RER is taken from the same averages. The highest heart rate
is the highest value recorded.

## Peak work rate

`work_rate_peak` is the peak work rate of the test, also called the
maximal aerobic power (Wmax). It is the work rate of the protocol given
to
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
at the last breath of the test, not a measured power.

**Ramp test.** The work rate of the ramp when the test ended:
`baseline_intensity + ramp_increase * minutes`, with the minutes counted
from the start of the ramp.

**Step test.** A step that was not completed counts for the part of it
that was (Kuipers et al., 1985, p. 198): \$\$W\_{max} = W\_{com} +
\frac{t}{T} \cdot \Delta W\$\$ where `Wcom` is the work rate of the last
completed step, `t` the seconds for which the last, not completed step
was sustained, `T` the length of a step in seconds (150 in their test)
and `dW` the increase of the work rate at each step. A test that ends
with a completed step gives the work rate of that step.

The peak work rate depends on the protocol: it rose with the slope of
the ramp, from 5 to 30 W/min, while VO2max did not change (Iannetta et
al., 2019). Compare it between tests of the same protocol only.

## Plateau

A plateau is a rise in VO2 at the end of the test that is clearly
smaller than the rise before it. Breath-to-breath fluctuations produce
such a levelling off by chance when it is looked for over a short time
or against a fixed cut-off such as 150 mL/min (Niemeyer et al., 2020,
2021).

**Ramp test.** The definition of Niemeyer et al. (2020) is used: a line
is fitted to VO2 against work rate over the final 50 W
(`plateau_interval`), and there is a plateau when its slope is less than
half of the slope before the end of the test. In their 30 W/min ramp
tests this found a plateau in 36% of the tests, and by chance in 1.4% of
the intervals below the maximum. The slope before the end is taken from
the test itself, as in Bruggisser et al. (2024), over the work rates
from 200 to 60 W below the peak, and not earlier than two minutes into
the ramp, when VO2 has not caught up with the work rate yet. Give
`plateau_cutoff = 5` for the fixed 5 mL/min/W that Niemeyer et al.
(2020) propose for VO2 in mL/min. The definition was derived for ramps
of 20 to 40 W/min.

**Step test.** The mean VO2 of the last minute of each completed step is
taken, and there is a plateau when the rise from the next-to-last to the
last completed step is less than half of the mean rise between the steps
before. This is done for steps of at least 25 W and one minute only:
Niemeyer et al. (2020) asked for 25 W and 50 s, and the last minute of
each step must be complete. It is the classic comparison of Taylor et
al. (1955) with a cut-off relative to the test, and it has not been
validated like the ramp definition.

Without a plateau the value is a VO2peak: it may or may not be the
highest that the participant can reach (Day et al., 2003; Poole and
Jones, 2017). A verification bout can be compared with
[`vo2_verification()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_verification.md).

## Secondary criteria

When VO2 shows no plateau, a test is often accepted as maximal from
secondary criteria. The cut-offs used most in 207 studies were a highest
RER of 1.10 or more, a highest heart rate within 10 beats/min of the
age-predicted maximum, a peak blood lactate of 8 mmol/L or more and a
rating of perceived exertion of 18 or more (Midgley et al., 2007, Table
I). These are the `"classical"` cut-offs here, with 220 - age as the
age-predicted maximal heart rate, as in Poole et al. (2008).

whippr does not use them to decide whether the value is a VO2max:
`plateau` and the label of the value do not depend on them. With `age`,
they are reported in the attribute `secondary_criteria` of the result,
one row per criterion and cut-off, with the value, the cut-off and
whether it was met.

**Why they do not confirm VO2max.** They are reached well before VO2max.
In eight men on a 20 W/min ramp, VO2 at an RER of 1.10 was 27% below
VO2max, and at 1.15 it was 16% below; the heart rate criterion rejected
three and the lactate criterion six of the eight tests, although five
had shown a plateau (Poole et al., 2008). In 20 athletes an RER of 1.10
was reached at a median of 95% of VO2max, and 90% of the age-predicted
maximal heart rate at 87% (Midgley et al., 2009). In 526 adults aged 20
to 91 the highest RER and heart rate hardly differed between tests with
and without a plateau, and a lactate of 8 mmol/L was reached in 85% of
the tests at age 20 to 39 and in 9% from age 70 (Wagner et al., 2020).
The maximal heart rate predicted from age has a standard deviation of
about 11 beats/min, so a test can fail the heart rate criterion at a
true maximum (Poole et al., 2008).

**What they are good for.** A criterion that is not met warns that the
test may have stopped early. Low cut-offs do not: Knaier et al. (2019)
and Wagner et al. (2020) therefore derived higher ones from data, as the
values that nearly all maximal tests reach. In 70 trained men every test
reached an RER of 1.10 and a rating of 19, and all but one reached 95%
of 210 - age (Knaier et al., 2019). Wagner et al. (2020, Table 2) give
the values that 90% of the tests with a plateau reached (lower tolerance
limit, 95% confidence), by age:

|          |      |                            |                                  |
|----------|------|----------------------------|----------------------------------|
| Age      | RER  | Heart rate, % of 210 - age | Heart rate, % of 208 - 0.7 x age |
| 20 to 39 | 1.13 | 96                         | 93                               |
| 40 to 59 | 1.10 | 99                         | 92                               |
| 60 to 69 | 1.06 | 99                         | 89                               |

These are reported too, for ages 20 to 69. They come from ramp tests of
6 to 18 minutes on a cycle ergometer, with 30-s averages: on a treadmill
heart rate and RER differ, and no robust cut-off was found from age 70
(Wagner et al., 2020). Blood lactate ranged from 1.7 to 16.2 mmol/L at
the end of their tests and varied between days in Knaier et al. (2019):
neither paper gives a cut-off for it. Meeting these cut-offs lowers the
risk of accepting a test that stopped early; it still does not show that
VO2 was maximal (Knaier et al., 2019; Wagner et al., 2020).

## References

Bruggisser, F., Wagner, J., Niemeyer, M., Schoch, R., Schwendinger, F.,
Schmidt-Trucksass, A., & Knaier, R. (2024). A verification phase adds
little value to the determination of maximum oxygen uptake in
well-trained adults. European Journal of Applied Physiology, 124(6),
1669-1681.
[doi:10.1007/s00421-023-05388-w](https://doi.org/10.1007/s00421-023-05388-w)

Day, J. R., Rossiter, H. B., Coats, E. M., Skasick, A., & Whipp, B. J.
(2003). The maximally attainable VO2 during exercise in humans: the peak
vs. maximum issue. Journal of Applied Physiology, 95(5), 1901-1907.
[doi:10.1152/japplphysiol.00024.2003](https://doi.org/10.1152/japplphysiol.00024.2003)

Iannetta, D., de Almeida Azevedo, R., Keir, D. A., & Murias, J. M.
(2019). Establishing the VO2 versus constant-work-rate relationship from
ramp-incremental exercise: simple strategies for an unsolved problem.
Journal of Applied Physiology, 127(6), 1519-1527.
[doi:10.1152/japplphysiol.00508.2019](https://doi.org/10.1152/japplphysiol.00508.2019)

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

Midgley, A. W., McNaughton, L. R., Polman, R., & Marchant, D. (2007).
Criteria for determination of maximal oxygen uptake: a brief critique
and recommendations for future research. Sports Medicine, 37(12),
1019-1028.
[doi:10.2165/00007256-200737120-00002](https://doi.org/10.2165/00007256-200737120-00002)

Midgley, A. W., Carroll, S., Marchant, D., McNaughton, L. R., & Siegler,
J. (2009). Evaluation of true maximal oxygen uptake based on a novel set
of standardized criteria. Applied Physiology, Nutrition, and Metabolism,
34(2), 115-123. [doi:10.1139/H08-146](https://doi.org/10.1139/H08-146)

Niemeyer, M., Bergmann, T. G. J., & Beneke, R. (2020). Oxygen uptake
plateau: calculation artifact or physiological reality? European Journal
of Applied Physiology, 120(1), 231-242.
[doi:10.1007/s00421-019-04267-7](https://doi.org/10.1007/s00421-019-04267-7)

Niemeyer, M., Knaier, R., & Beneke, R. (2021). The oxygen uptake
plateau - a critical review of the frequently misunderstood phenomenon.
Sports Medicine, 51(9), 1815-1834.
[doi:10.1007/s40279-021-01471-4](https://doi.org/10.1007/s40279-021-01471-4)

Poole, D. C., & Jones, A. M. (2017). Measurement of the maximum oxygen
uptake VO2max: VO2peak is no longer acceptable. Journal of Applied
Physiology, 122(4), 997-1002.
[doi:10.1152/japplphysiol.01063.2016](https://doi.org/10.1152/japplphysiol.01063.2016)

Poole, D. C., Wilkerson, D. P., & Jones, A. M. (2008). Validity of
criteria for establishing maximal O2 uptake during ramp exercise tests.
European Journal of Applied Physiology, 102(4), 403-410.
[doi:10.1007/s00421-007-0596-3](https://doi.org/10.1007/s00421-007-0596-3)

Robergs, R. A., Dwyer, D., & Astorino, T. (2010). Recommendations for
improved data processing from expired gas analysis indirect calorimetry.
Sports Medicine, 40(2), 95-111.
[doi:10.2165/11319670-000000000-00000](https://doi.org/10.2165/11319670-000000000-00000)

Taylor, H. L., Buskirk, E., & Henschel, A. (1955). Maximal oxygen intake
as an objective measure of cardio-respiratory performance. Journal of
Applied Physiology, 8(1), 73-80.
[doi:10.1152/jappl.1955.8.1.73](https://doi.org/10.1152/jappl.1955.8.1.73)

Wagner, J., Niemeyer, M., Infanger, D., Hinrichs, T., Streese, L.,
Hanssen, H., Myers, J., Schmidt-Trucksass, A., & Knaier, R. (2020). New
data-based cutoffs for maximal exercise criteria across the lifespan.
Medicine & Science in Sports & Exercise, 52(9), 1915-1923.
[doi:10.1249/MSS.0000000000002344](https://doi.org/10.1249/MSS.0000000000002344)

## Examples

``` r
## get file path from example data
path_example <- system.file("ramp_cosmed.xlsx", package = "whippr")

## read data from ramp test
df <- read_data(path = path_example)

## normalize incremental test data
ramp_normalized <- incremental_normalize(
  df,
  incremental_type = "ramp",
  has_baseline = TRUE,
  baseline_length = 240,
  work_rate_magic = TRUE,
  baseline_intensity = 20,
  ramp_increase = 25
)

## detect outliers
data_ramp_outliers <- detect_outliers(
  .data = ramp_normalized,
  test_type = "incremental",
  vo2_column = "VO2",
  verbose = FALSE
)

## analyze VO2max
results <- perform_max(
  .data = data_ramp_outliers,
  vo2_column = "VO2",
  vo2_relative_column = "VO2/Kg",
  verbose = FALSE
)
results
#> # A tibble: 1 × 10
#>   vo2max_absolute vo2max_relative work_rate_peak heart_rate_max rer_max plateau
#>             <dbl>           <dbl>          <dbl>          <dbl>   <dbl> <lgl>  
#> 1           3541.            46.2           303.            193    1.13 FALSE  
#> # ℹ 4 more variables: final_increase <dbl>, expected_increase <dbl>,
#> #   test_duration <dbl>, averaging <chr>
autoplot(results)


## with the age, the secondary criteria are reported (and not used)
results <- perform_max(.data = data_ramp_outliers, age = 30, verbose = FALSE)
attr(results, "secondary_criteria")
#> # A tibble: 5 × 6
#>   criterion  value cutoff met   rule                             source         
#>   <chr>      <dbl>  <dbl> <lgl> <chr>                            <chr>          
#> 1 RERmax      1.13   1.1  TRUE  1.10 or more                     classical      
#> 2 RERmax      1.13   1.13 TRUE  1.13 or more                     Wagner et al. …
#> 3 HRmax     193    180    TRUE  within 10 beats/min of 220 - age classical      
#> 4 HRmax     193    173.   TRUE  96% of 210 - age or more         Wagner et al. …
#> 5 HRmax     193    174.   TRUE  93% of 208 - 0.7 x age or more   Wagner et al. …
```
