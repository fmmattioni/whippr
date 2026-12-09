# Maximal accumulated oxygen deficit

Estimates the anaerobic capacity as the maximal accumulated O2 deficit
(MAOD) of Medbø et al. (1988): the oxygen that a supramaximal bout to
exhaustion needed, minus the oxygen taken up during it. Above VO2max the
oxygen needed (the O2 demand) cannot be measured, so it is read from a
straight line of VO2 on work rate through steady states at lower work
rates, extended to the work rate of the bout.

## Usage

``` r
maod(
  .data,
  steady_state,
  bout_start,
  bout_end,
  bout_work_rate,
  vo2_rest = NULL,
  body_mass = NULL,
  vo2_column = "VO2",
  verbose = TRUE
)

# S3 method for class 'whippr_maod'
autoplot(object, ...)
```

## Arguments

- .data:

  Data retrieved from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  (or
  [`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md))
  that hold the supramaximal bout.

- steady_state:

  A data frame with one row per submaximal bout: its work rate in W, in
  a column `work_rate`, and its steady-state VO2, in a column named as
  `vo2_column`, in the unit of `.data`.

- bout_start, bout_end:

  The time in the file, in seconds, at which the supramaximal bout
  started and ended.

- bout_work_rate:

  The work rate of the supramaximal bout, in W.

- vo2_rest:

  The resting VO2, in the unit of `.data`. When given, the line goes
  through it at 0 W (Noordhof et al., 2010). Default (`NULL`) fits the
  intercept too, as Medbø et al. (1988) did.

- body_mass:

  Body mass, in kg, for the MAOD in mL/kg. Default to `NULL`.

- vo2_column:

  The name (quoted) of the VO2 column. Default to `"VO2"`.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

- object:

  The result of `maod()`.

- ...:

  Not used.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row. Two kinds of columns hold oxygen: the rates (`slope`,
`intercept`, `demand`) are in the unit of `vo2_column`, mL/min or L/min,
and the volumes (`accumulated_demand`, `accumulated_vo2`, `maod`,
`maod_low`, `maod_high`) are in litres (L) whatever the unit of the
file. The attribute `units` of the result gives the unit of every
column, and a message gives the MAOD with its unit.
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the line and the bout.

- slope:

  The slope of the line, in the unit of VO2 per W.

- intercept:

  The VO2 of the line at 0 W, a rate, in the unit of VO2.

- n_points:

  The number of steady states.

- demand:

  The O2 demand of the bout, a rate, in the unit of VO2.

- bout_duration:

  The length of the bout, in s.

- accumulated_demand:

  The oxygen needed during the bout, a volume, in L: `demand` times the
  duration.

- accumulated_vo2:

  The oxygen taken up during the bout, a volume, in L.

- maod:

  The deficit, a volume, in L.

- maod_low, maod_high:

  The limits of its confidence interval from the line (95 percent), in
  L.

- maod_relative:

  The deficit per kg of body mass, in mL/kg, with `body_mass`.

## Details

VO2 and the O2 demand are rates (mL/min or L/min); the deficit is a
volume, a rate added up over the bout. The volumes are given in litres
(L) whatever the unit of the file, and the rates stay in the unit of the
file.

## The method

A straight line, `VO2 = intercept + slope * work rate`, is fitted by
least squares to the steady states. The O2 demand of the bout is the
line at its work rate, taken as the same from the first second to the
last (Medbø et al., 1988). The accumulated demand is the demand times
the duration of the bout, and the accumulated VO2 is the area under the
breaths from the start to the end of the bout. Every breath counts, as
in the Douglas bags of Medbø et al. The MAOD is the accumulated demand
minus the accumulated VO2.

Medbø et al. (1988) fitted the intercept: in 11 men running on a
treadmill it averaged 5.1 mL/kg/min (4.2 to 5.9). Noordhof et al. (2010)
recommend fixing it at the resting VO2 you measured (`vo2_rest`). In 15
trained male cyclists, of three lines through 10 bouts, the one through
resting VO2 gave the narrowest 95% confidence interval of the demand:
9.6 mL/kg/min on average, against 16.9 and 17.7 with a fitted intercept
(Noordhof et al., 2011).

## The protocol

- **Steady states.** Medbø et al. (1988) used about 20 bouts of 10 min
  between 35 and 100% of VO2max, and found that the MAOD settles with 10
  to 15 of them: 10 is the minimum for a reliable line, and fewer give a
  warning. Noordhof et al. (2010) recommend about 10 bouts spread evenly
  between 30 and 90% of VO2max, and short ones, of 4 min: above the
  lactate threshold VO2 keeps rising after the 3rd minute (the slow
  component), which bends the line. Give the VO2 you take as the steady
  state of each bout, for example the mean of its 4th minute (Noordhof
  et al., 2011) or of the last 2 min of a 10-min bout (Medbø et al.,
  1988).

- **The bout.** A constant work rate to exhaustion that lasts 2 to 3
  min. The deficit rose with the duration of the bout up to 2 min and
  was the same from 2 min on, and the error grows with the duration, so
  the bout should not last more than 3 min (Medbø et al., 1988). A bout
  outside 2 to 3 min gives a message.

## Precision and reliability

Most of the error comes from the line: 93% of the variance of the MAOD
of a 2-min bout, for a total error of 3 mL/kg, about 4% (Medbø et al.,
1988, Table 4). The interval of the result is that part: the 95%
confidence interval of the demand on the line, times the duration, as in
Noordhof et al. (2011). The error of the accumulated VO2 is not in it;
Medbø et al. found it below 1 mL/kg.

Repeated, the MAOD varies more than this. In the review of Noordhof et
al. (2010), the 95% limits of agreement of Doherty et al. (2000) were
ratios of 0.80 to 1.28: a MAOD of 70 mL/kg could come out anywhere from
56 to 90 mL/kg on the retest. Noordhof et al. (2010) conclude that the
MAOD may not be a reliable measure of the anaerobic capacity, and that
its validity is hard to establish, because the muscle mass that works is
not known. Compare MAODs of one athlete only when the protocol was the
same.

For scale: 52 to 90 mL/kg in 11 men running (Medbø et al., 1988), and 43
± 16 mL/kg in 15 trained male cyclists with the line through resting VO2
(Noordhof et al., 2011).

## References

Medbø, J. I., Mohn, A.-C., Tabata, I., Bahr, R., Vaage, O., & Sejersted,
O. M. (1988). Anaerobic capacity determined by maximal accumulated O2
deficit. Journal of Applied Physiology, 64(1), 50-60.
[doi:10.1152/jappl.1988.64.1.50](https://doi.org/10.1152/jappl.1988.64.1.50)

Noordhof, D. A., de Koning, J. J., & Foster, C. (2010). The maximal
accumulated oxygen deficit method: a valid and reliable measure of
anaerobic capacity? Sports Medicine, 40(4), 285-302.
[doi:10.2165/11530390-000000000-00000](https://doi.org/10.2165/11530390-000000000-00000)

Noordhof, D. A., Vink, A. M. T., de Koning, J. J., & Foster, C. (2011).
Anaerobic capacity: effect of computational method. International
Journal of Sports Medicine, 32(6), 422-427.
[doi:10.1055/s-0031-1271676](https://doi.org/10.1055/s-0031-1271676)

## Examples

``` r
## a bout of 2.5 min at 350 W, after 5 min at 20 W
bout <- simulate_vo2(duration = c(300, 150), work_rate = c(20, 350), seed = 1)
## ten steady states between 30 and 160 W, with the noise of real measurements
set.seed(1)
steady <- data.frame(work_rate = seq(30, 160, length.out = 10))
steady$VO2 <- 552 + 10 * steady$work_rate + rnorm(10, 0, 40)

deficit <- maod(
  bout, steady, bout_start = 300, bout_end = 450, bout_work_rate = 350, vo2_rest = 552,
  body_mass = 70
)
#> MAOD: 2.59 L of O2 (95% CI 2.40 to 2.77 L), 37 mL/kg: a demand of 4,077 mL/min for 150 s is 10.19 L, and 7.61 L were taken up.
autoplot(deficit)
```
