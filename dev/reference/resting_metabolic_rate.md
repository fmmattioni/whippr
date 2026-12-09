# Resting metabolic rate

From a measurement at rest, finds the steadiest minutes and calculates
the resting metabolic rate (RMR) from their VO2 and VCO2, with the
equation of Weir (1949). With the body mass, height, age and sex of the
participant, it also gives the RMR predicted by the equation of Mifflin
et al. (1990).

## Usage

``` r
resting_metabolic_rate(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  body_mass = NULL,
  height = NULL,
  age = NULL,
  sex = NULL,
  urinary_nitrogen = NULL,
  discard = 5,
  window = 5,
  cv = 10,
  verbose = TRUE
)

# S3 method for class 'whippr_rmr'
autoplot(object, ...)
```

## Arguments

- .data:

  The data of a measurement at rest, breath by breath or from a mixing
  chamber, retrieved from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md).

- vo2_column, vco2_column:

  The names (quoted) of the columns containing the oxygen uptake and the
  carbon dioxide output, both in L/min or both in mL/min. Default to
  `"VO2"` and `"VCO2"`.

- body_mass, height, age, sex:

  The body mass (kg), height (cm), age (years) and sex (`"female"` or
  `"male"`, in any case) of the participant, for the predicted RMR.
  Default to `NULL`: no prediction.

- urinary_nitrogen:

  The urinary nitrogen excretion, in g/day, to take the oxidation of
  protein into account: one number from 1 to 50. Default to `NULL`. See
  `Details`.

- discard:

  How many minutes at the start are left out. Default to `5`.

- window:

  The length of the steady state, in minutes. Default to `5`.

- cv:

  The highest coefficient of variation of VO2 and of VCO2 in a steady
  state, in %. Default to `10`.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

- object:

  The result of `resting_metabolic_rate()`.

- ...:

  Not used.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with the `rmr` (kcal/day), and the `vo2`, `vco2` (in the unit of the
file) and `rq` of the window that was kept; the `window_start` and
`window_end` of that window (s); its `cv_vo2` and `cv_vco2` (%);
`steady`, whether both are `cv` or less; the `predicted` RMR (kcal/day)
and the RMR as a `percent_predicted`.
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the measurement, with the minutes left out and the minutes kept.

## Details

**The steady state.** VO2 and VCO2 are averaged over each minute,
counted from time zero of the file. The first `discard` minutes are left
out, and every run of `window` minutes after them is tested: it is a
steady state when the coefficient of variation of its minute values (the
standard deviation over the mean) is `cv` or less, for VO2 and for VCO2.
The defaults are those of Compher et al. (2006): leave out the first 5
minutes, then find 5 minutes with a coefficient of variation of 10% or
less in VO2 and VCO2. Fullmer et al. (2015) accept 4 minutes, and define
a steady state by the variation of the gases "from one minute to the
next". When several runs qualify, the steadiest is kept, the one whose
larger coefficient of variation is the lowest: no source says which to
keep, so this is whippr's choice. When none qualifies, the steadiest run
is kept anyway, `steady` is `FALSE`, and a message says so: without a
steady state, Compher et al. (2006) advise two or three measurements.

**Energy.** With VO2 and VCO2 in L/min, the RMR in kcal/day is
`1440 * (3.9 * VO2 + 1.1 * VCO2)` (Weir, 1949, equation 12). This
equation takes protein to give about 1/8 of the energy, which Weir found
usual, and its error is below 1 in 500 when protein gives 10 to 14% of
the energy. With the urinary nitrogen `n` (g/day) the protein is
measured instead: `1440 * (3.941 * VO2 + 1.106 * VCO2) - 2.17 * n`
(Weir, 1949, equation 10). The first part of it alone takes protein to
give no energy, and gives about 1% more than equation 12 (1% for each
12.3% of the energy from protein; Weir, 1949), which is why equation 12
is used without the urinary nitrogen.

**The respiratory quotient (RQ)**, VCO2 over VO2, checks the
measurement. Below 0.67 or above 1.3 it is outside the physiological
range: suspect an error and repeat the measurement. From 0.91 to 1.3 in
an adult who fasted, suspect a problem and consider repeating it
(Fullmer et al., 2015). A message says so.

**The predicted RMR**, in kcal/day, is
`9.99 * body_mass + 6.25 * height - 4.92 * age + 5` for men, and the
same `- 161` for women (Mifflin et al., 1990), from 498 healthy adults
aged 19 to 78 years, of normal weight or obese. In the strongest
validation study reviewed by Frankenfield et al. (2005), it predicted
the measured RMR within 10% in 82% of nonobese adults and in 70% of
obese adults (body mass index above 30), with errors of up to 18% and
20%. Its accuracy in adults over 60 is not known (Frankenfield et al.,
2005).

**Before the measurement**: a fast of at least 7 hours, no caffeine for
4 hours, no moderate or vigorous exercise for 12 to 48 hours, and 30
minutes of quiet rest (20 may be enough), lying in a quiet room at 22 to
25 °C (Fullmer et al., 2015).

## References

Compher, C., Frankenfield, D., Keim, N., & Roth-Yousey, L. (2006). Best
practice methods to apply to measurement of resting metabolic rate in
adults: a systematic review. Journal of the American Dietetic
Association, 106(6), 881-903.
[doi:10.1016/j.jada.2006.02.009](https://doi.org/10.1016/j.jada.2006.02.009)

Frankenfield, D., Roth-Yousey, L., & Compher, C. (2005). Comparison of
predictive equations for resting metabolic rate in healthy nonobese and
obese adults: a systematic review. Journal of the American Dietetic
Association, 105(5), 775-789.
[doi:10.1016/j.jada.2005.02.005](https://doi.org/10.1016/j.jada.2005.02.005)

Fullmer, S., Benson-Davies, S., Earthman, C. P., Frankenfield, D. C.,
Gradwell, E., Lee, P. S. P., Piemonte, T., & Trabulsi, J. (2015).
Evidence analysis library review of best practices for performing
indirect calorimetry in healthy and non-critically ill individuals.
Journal of the Academy of Nutrition and Dietetics, 115(9), 1417-1446.
[doi:10.1016/j.jand.2015.04.003](https://doi.org/10.1016/j.jand.2015.04.003)

Mifflin, M. D., St Jeor, S. T., Hill, L. A., Scott, B. J., Daugherty, S.
A., & Koh, Y. O. (1990). A new predictive equation for resting energy
expenditure in healthy individuals. American Journal of Clinical
Nutrition, 51(2), 241-247.
[doi:10.1093/ajcn/51.2.241](https://doi.org/10.1093/ajcn/51.2.241)

Weir, J. B. de V. (1949). New methods for calculating metabolic rate
with special reference to protein metabolism. Journal of Physiology,
109(1-2), 1-9.
[doi:10.1113/jphysiol.1949.sp004363](https://doi.org/10.1113/jphysiol.1949.sp004363)

## Examples

``` r
## a file of 20 minutes at rest, breath by breath: a VO2 of about 250 mL/min and an RQ of 0.82
set.seed(1)
time <- seq(4, 1200, by = 4)
vo2 <- 250 + 60 * exp(-time / 120) + rnorm(length(time), 0, 25)
path <- tempfile(fileext = ".csv")
resting <- data.frame(t = time, VO2 = vo2, VCO2 = 0.82 * vo2 + rnorm(length(time), 0, 15))
write.csv(resting, path, row.names = FALSE)

rest <- read_data(path)
rmr <- resting_metabolic_rate(rest, body_mass = 70, height = 175, age = 30, sex = "male")
#> Resting metabolic rate: 1733 kcal/day (RQ 0.82), from minute 15 to 20.
autoplot(rmr)
```
