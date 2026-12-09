# VO2 from heart rate

Estimates VO2 from heart rate with a calibration of the same athlete:
the heart rate and VO2 of a few steady stages give a straight line, and
the line turns new heart rates, such as those of a training session,
into VO2. It is the individual calibration of the FLEX heart rate method
(Spurr et al., 1988; Ceesay et al., 1989), used for exercise. Read
`How wrong it can be` before you use the result for one athlete.

## Usage

``` r
vo2_from_heart_rate(
  calibration,
  heart_rate,
  heart_rate_column = "HR",
  vo2_column = "VO2",
  average_last = 60,
  verbose = TRUE
)

# S3 method for class 'whippr_heart_rate'
autoplot(object, ...)
```

## Arguments

- calibration:

  The stages that calibrate the line: a data frame with one row per
  steady stage, or a step test retrieved from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md),
  from which the end of each completed step is taken.

- heart_rate:

  The heart rates to turn into VO2, in beats/min: a vector, or a data
  frame with the column `heart_rate_column`, such as a training session.

- heart_rate_column, vo2_column:

  The names (quoted) of the columns of heart rate and VO2. Default to
  `"HR"` and `"VO2"`. `heart_rate_column` is also looked for in
  `heart_rate` when it is a data frame.

- average_last:

  For a step test, how many seconds at the end of each step are
  averaged. Default to `60`: the last minute of each 3-minute stage, as
  in Spurr et al. (1988).

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

- object:

  The result of `vo2_from_heart_rate()`.

- ...:

  Not used.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with the `heart_rate`, the `vo2_estimated` (in the unit of `vo2_column`)
and `extrapolated`, a heart rate outside the calibrated range. When
`heart_rate` is a data frame, the last two columns are added to it. The
attribute `units` gives the unit of `vo2_estimated`. The line is in the
`calibration` attribute (`intercept`, `slope`, `r`, `heart_rate_min`,
`heart_rate_max` and `n_stages`) and its points are in the `stages`
attribute.
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws them.

## The calibration

VO2 is fitted on heart rate by least squares: a straight line through
the stages (Spurr et al., 1988; Ceesay et al., 1989). Each stage must be
a steady state. Spurr et al. (1988) raised the load every 3 minutes and
took the last minute of each stage; Ceesay et al. (1989) waited 3
minutes and measured for 3 more. Short steps, and steps above the
thresholds, where neither VO2 nor heart rate settles, do not make a good
calibration. Breaths from a file are only taken from a step test, never
from a ramp test. Make the calibration in the kind of exercise you want
to estimate: Spurr et al. (1988) thought that heart rate followed the
cycling bouts well partly because the calibration was cycling too.

At least three stages with different heart rates are needed, whippr's
choice: a line through two points always fits. The line is only known
between the lowest and the highest heart rate of the stages. Outside
that range the VO2 is extrapolated: the heart rates are marked in the
`extrapolated` column and a warning says how many there are.

## No FLEX point

The FLEX heart rate method was made for the energy expenditure of a
whole day. Below FLEX, the mean of the highest heart rate at rest and
the lowest in exercise, heart rate says little about VO2, so the resting
energy expenditure is used instead of the line (Spurr et al., 1988;
Ceesay et al., 1989; Livingstone et al., 1990). It needs a calibration
at rest, lying, sitting and standing, and in exercise most of its error
came from bouts that did not raise heart rate above FLEX: the energy of
2 hours of exercise was underestimated by 11.6% on average (Ceesay et
al., 1989). whippr estimates VO2 during exercise from a calibration made
during exercise, so it has no FLEX point: it uses the line within its
range and says when heart rates fall outside it.

## How wrong it can be

The estimate holds on average for a group much better than for one
athlete.

- **For one athlete, even with a calibration.** The energy of 2 hours of
  cycling, rowing, stepping and jogging was off by -40% to +19% for
  single participants (18 adults; Ceesay et al., 1989). Heart rate
  missed 7 of 65 cycling bouts of 25 to 75 W, and in the 30 minutes
  after exercise, when heart rate returns to rest more slowly than VO2,
  it gave 30% more energy than was measured (12.5 against 9.6 kJ/min;
  Spurr et al., 1988).

- **From day to day.** In 12 adults calibrated on two mornings, the
  energy of the same day of heart rates varied with a mean coefficient
  of variation of 4.9% (0.9 to 12.7%), and for some of them the slope of
  the line differed between sessions (McCrory et al., 1997).

- **During a long bout.** Heart rate drifts up during constant exercise,
  more than VO2 does. In 20-minute bouts below the gas exchange
  threshold, heart rate kept rising by 25% of its response, while VO2
  had no slow component (17 young men; Zuccarelli et al., 2018). In
  9-minute bouts, heart rate rose by about 0.2 to 0.6 beats/min every
  minute in the moderate domain and by 1.0 to 1.4 in the heavy domain
  (mean values of women and of men, 66 adults; Teso et al., 2025). A
  calibration from short stages gives more and more VO2 as a long
  session goes on.

- **Without a calibration it is worse.** With a group equation from
  heart rate, age, sex and body mass, the 95% limits of agreement for
  one participant were -12.7 to +25.2 kJ/min (17 regularly exercising
  adults, in a 20-minute session of their choice; Keytel et al., 2005),
  about -0.6 to +1.2 L/min of oxygen at 20.5 kJ per litre (Ceesay et
  al., 1989). The rule that a percentage of heart rate reserve equals
  the same percentage of VO2 reserve (Swain, 2000) held poorly for
  single participants: at a predicted 50% of VO2 reserve the two were
  correlated with r = 0.31 (28 students; Solheim et al., 2014).

## References

Ceesay, S. M., Prentice, A. M., Day, K. C., Murgatroyd, P. R., Goldberg,
G. R., Scott, W., & Spurr, G. B. (1989). The use of heart rate
monitoring in the estimation of energy expenditure: a validation study
using indirect whole-body calorimetry. British Journal of Nutrition,
61(2), 175-186.
[doi:10.1079/bjn19890107](https://doi.org/10.1079/bjn19890107)

Keytel, L. R., Goedecke, J. H., Noakes, T. D., Hiiloskorpi, H.,
Laukkanen, R., van der Merwe, L., & Lambert, E. V. (2005). Prediction of
energy expenditure from heart rate monitoring during submaximal
exercise. Journal of Sports Sciences, 23(3), 289-297.
[doi:10.1080/02640410470001730089](https://doi.org/10.1080/02640410470001730089)

Livingstone, M. B. E., Prentice, A. M., Coward, W. A., Ceesay, S. M.,
Strain, J. J., McKenna, P. G., Nevin, G. B., Barker, M. E., & Hickey, R.
J. (1990). Simultaneous measurement of free-living energy expenditure by
the doubly labeled water method and heart-rate monitoring. American
Journal of Clinical Nutrition, 52(1), 59-65.
[doi:10.1093/ajcn/52.1.59](https://doi.org/10.1093/ajcn/52.1.59)

McCrory, M. A., Molé, P. A., Nommsen-Rivers, L. A., & Dewey, K. G.
(1997). Between-day and within-day variability in the relation between
heart rate and oxygen consumption: effect on the estimation of energy
expenditure by heart-rate monitoring. American Journal of Clinical
Nutrition, 66(1), 18-25.
[doi:10.1093/ajcn/66.1.18](https://doi.org/10.1093/ajcn/66.1.18)

Solheim, T. J., Keller, B. G., & Fountaine, C. J. (2014). VO2 reserve
vs. heart rate reserve during moderate intensity treadmill exercise.
International Journal of Exercise Science, 7(4), 311-317.
[doi:10.70252/lmxo6754](https://doi.org/10.70252/lmxo6754)

Spurr, G. B., Prentice, A. M., Murgatroyd, P. R., Goldberg, G. R.,
Reina, J. C., & Christman, N. T. (1988). Energy expenditure from
minute-by-minute heart-rate recording: comparison with indirect
calorimetry. American Journal of Clinical Nutrition, 48(3), 552-559.
[doi:10.1093/ajcn/48.3.552](https://doi.org/10.1093/ajcn/48.3.552)

Swain, D. P. (2000). Energy cost calculations for exercise prescription:
an update. Sports Medicine, 30(1), 17-22.
[doi:10.2165/00007256-200030010-00002](https://doi.org/10.2165/00007256-200030010-00002)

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
## the VO2 (L/min) of heart rates of 110, 130 and 150 beats/min
vo2_from_heart_rate(
  step_test, c(110, 130, 150), heart_rate_column = "HF", vo2_column = "V'O2 (STPD)"
)
#> VO2 = -1.41 + 0.02544 x heart rate (r = 0.996), from 9 stages between 102 and 170 beats/min.
#> # A tibble: 3 × 3
#>   heart_rate vo2_estimated extrapolated
#> *      <dbl>         <dbl> <lgl>       
#> 1        110          1.39 FALSE       
#> 2        130          1.90 FALSE       
#> 3        150          2.41 FALSE       

## or from stages measured one by one, for a session recorded every minute
stages <- data.frame(HR = c(95, 112, 128, 141), VO2 = c(1.05, 1.55, 1.95, 2.38))
session <- data.frame(t = 0:4 * 60, HR = c(98, 118, 131, 135, 138))
estimated <- vo2_from_heart_rate(stages, session)
#> VO2 = -1.653 + 0.02845 x heart rate (r = 0.999), from 4 stages between 95 and 141 beats/min.
autoplot(estimated)
```
