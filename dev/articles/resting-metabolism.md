# Resting metabolic rate

The **resting metabolic rate** (RMR) is the energy the body spends when
it does nothing: awake, lying still, after a fast, in a comfortable
room. It is given in kilocalories per day (kcal/day). Dietitians use it
to plan how much a client should eat ([Frankenfield et
al. 2005](https://doi.org/10.1016/j.jada.2005.02.005)). It can be
measured from the gases breathed in and out (indirect calorimetry,
explained in [fat and carbohydrate
use](https://fmmattioni.github.io/whippr/dev/articles/fatmax.md)), or
predicted from body mass, height, age and sex.

This article covers:

- how to prepare the participant and run the measurement, from two
  systematic reviews;
- how
  [`resting_metabolic_rate()`](https://fmmattioni.github.io/whippr/dev/reference/resting_metabolic_rate.md)
  finds the steadiest minutes of the measurement;
- how the Weir equation turns V̇O₂ and V̇CO₂ into kcal/day;
- how the respiratory quotient checks the measurement;
- how far the Mifflin-St Jeor prediction can sit from a measured value.

The code uses these packages. The colours of the figures come from
[`whippr_colours()`](https://fmmattioni.github.io/whippr/dev/reference/whippr_colours.md),
so that the figures match the plots of whippr:

``` r

library(whippr)
library(dplyr)
library(purrr)
library(readr)
library(ggplot2)

colours <- whippr_colours()
```

## Before the measurement

Eating, coffee, smoking, exercise, moving and a cold room all raise the
metabolic rate for a while. The preparation removes these effects. Two
systematic reviews from the evidence analysis work of the American
dietetics associations give the rules ([Compher et
al. 2006](https://doi.org/10.1016/j.jada.2006.02.009); [Fullmer et
al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)). They grade their
conclusions from I (strong, consistent evidence) to V (no studies).

|  | What to do | Why | Evidence |
|----|----|----|----|
| Food | Fast for at least 7 hours. | Meals of 450 to 1500 kcal raise the metabolic rate for at least 3 to 5 h; after 1300 kcal the effect was gone at 7 h. | Systematic review, grade II ([Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)); at least 5 h, grade II ([Compher et al. 2006](https://doi.org/10.1016/j.jada.2006.02.009)) |
| Caffeine | None for at least 4 hours. | Caffeine and other stimulants raise the metabolic rate for at least 4 h. | Systematic reviews, grades II and III ([Compher et al. 2006](https://doi.org/10.1016/j.jada.2006.02.009); [Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)) |
| Nicotine | None for more than 140 minutes (2 h in the older review). | Smoking raises the metabolic rate for at least 140 min. | Systematic reviews, grades II and III ([Compher et al. 2006](https://doi.org/10.1016/j.jada.2006.02.009); [Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)) |
| Alcohol | None for at least 2 hours. |  | Systematic review, grade III ([Compher et al. 2006](https://doi.org/10.1016/j.jada.2006.02.009)) |
| Exercise | No moderate or vigorous exercise for 12 to 48 hours. | After 90 min of resistance exercise the metabolic rate was still 3% higher 48 h later. | Expert consensus, no studies on the timing ([Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)); single study, grade III, for resistance exercise |
| Rest before | 30 minutes lying quietly, without reading, music or fidgeting; 20 minutes may be enough. | Every study reached a resting state by minute 30; participants who moved did not rest by minute 20. | Systematic review, grade I ([Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)) |
| Room | Quiet, dim, at 22 to 25 °C, or a blanket. | A room below 20 °C raised the metabolic rate. | Systematic review, grade II ([Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)) |
| Time of day | Any time, if the participant is at rest. | Time of day had little effect. | Systematic review, grade III ([Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)) |

## During the measurement

The first minutes of a measurement hold changes in the gases that do not
come from metabolism (artefacts), so they are left out ([Fullmer et
al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)). The reviews say
what to keep:

- **Leave out the first 5 minutes**, then find **5 minutes in a steady
  state** ([Compher et al.
  2006](https://doi.org/10.1016/j.jada.2006.02.009), grade II). Four
  minutes are enough ([Fullmer et al.
  2015](https://doi.org/10.1016/j.jand.2015.04.003), grade III): 4
  minutes agreed with 5 minutes within 2%, and 3 minutes did not.
- A **steady state** is a stretch in which the gases barely change from
  one minute to the next. It is measured with the **coefficient of
  variation** (CV): the standard deviation of the minute values divided
  by their mean, as a percentage. A CV of 10% or less in both V̇O₂ and
  V̇CO₂ counts as steady.
- When no steady state is found, measure two or three times ([Compher et
  al. 2006](https://doi.org/10.1016/j.jada.2006.02.009)).
- Even a good measurement is not exact: repeated measurements of the
  same participant differ by 3 to 5% within a day and by up to 10% over
  weeks to months ([Compher et
  al. 2006](https://doi.org/10.1016/j.jada.2006.02.009), grade II).

## A simulated resting measurement

whippr has no example file of a measurement at rest, so we make one. The
simulator of whippr,
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md),
cannot help here: it models cycling (its lowest state is pedalling at 0
W) and gives no V̇CO₂. So **the data below are made by hand**, not
measured: 25 minutes of breaths of a man lying still, with a V̇O₂ of
about 250 mL/min. V̇O₂ starts higher and settles over the first minutes,
the kind of change the 5 discarded minutes are meant to remove. From 13
to 14.5 minutes the man moves. Every breath is a little larger or
smaller than the average, which moves V̇O₂ and V̇CO₂ together; the sizes
of these effects are our choice.

``` r

set.seed(1)
rest_breaths <- tibble(t = seq(5, 25 * 60, by = 5)) |> # a breath every 5 s for 25 minutes
  mutate(
    ## the VO2 without noise settles from about 330 to 250 mL/min, and is 60 mL/min higher while the man moves
    vo2_true = 250 + 80 * exp(-t / 240) + if_else(t > 13 * 60 & t < 14.5 * 60, 60, 0),
    ## each breath is about 10% larger or smaller than the average
    VO2 = round(vo2_true * rnorm(n(), 1, 0.1)),
    ## VCO2 is 0.83 times VO2, with a little noise of its own
    VCO2 = round(0.83 * VO2 + rnorm(n(), 0, 10))
  )

## read_data() reads files, so the breaths go through a temporary file: the names, a row of units, the breaths
path <- tempfile(fileext = ".csv")
write_lines(c("t,VO2,VCO2", "s,mL/min,mL/min"), path)
rest_breaths |>
  select(t, VO2, VCO2) |>
  write_csv(path, append = TRUE)

rest <- read_data(path)
rest
#> # Data status: raw data
#> # Time column: t
#> # A tibble: 300 × 3
#>        t   VO2  VCO2
#>    <dbl> <dbl> <dbl>
#>  1     5   308   265
#>  2    10   333   266
#>  3    15   298   267
#>  4    20   375   307
#>  5    25   333   293
#>  6    30   294   259
#>  7    35   335   279
#>  8    40   341   289
#>  9    45   335   268
#> 10    50   305   256
#> # ℹ 290 more rows
```

## Finding the steadiest minutes

[`resting_metabolic_rate()`](https://fmmattioni.github.io/whippr/dev/reference/resting_metabolic_rate.md)
follows the reviews, with their defaults:

1.  It averages V̇O₂ and V̇CO₂ over each minute, counted from the start of
    the file.
2.  It leaves out the first 5 minutes (`discard = 5`).
3.  It takes every run of 5 minutes in a row after them (`window = 5`),
    and works out the CV of the 5 minute values of V̇O₂ and of V̇CO₂.
4.  A run is a steady state when both CVs are 10% or less (`cv = 10`).
5.  Of all the runs, it keeps the steadiest: the one whose larger CV is
    the lowest. No source says which run to keep when several are
    steady, so this is whippr’s choice.

``` r

rmr <- resting_metabolic_rate(rest, body_mass = 70, height = 175, age = 30, sex = "male")
rmr |> select(rmr, vo2, vco2, rq, window_start, window_end, cv_vo2, cv_vco2, steady)
#> # A tibble: 1 × 9
#>     rmr   vo2  vco2    rq window_start window_end cv_vo2 cv_vco2 steady
#>   <dbl> <dbl> <dbl> <dbl>        <dbl>      <dbl>  <dbl>   <dbl> <lgl> 
#> 1 1748.  252.  209. 0.829         1200       1500   1.92    1.68 TRUE
autoplot(rmr)
```

![](resting-metabolism_files/figure-html/rmr-1.png)![](resting-metabolism_files/figure-html/night-rmr-1.png)

The figure shows the breaths (circles) and the minute averages (lines).
The first 5 minutes are left out, and the shaded window is the one that
was kept: from 20 to 25 minutes.

The column `rq` is the **respiratory quotient** (RQ): V̇CO₂ divided by
V̇O₂. It is the same ratio that the exercise articles call the
respiratory exchange ratio (RER); the reviews on resting measurements
call it RQ.

To see why that window won, here are the same steps by hand. Each run of
5 minutes is named by the minute it starts at:

``` r

cv <- function(x) 100 * sd(x) / mean(x)

## minute 1 holds the breaths from 0 to 60 s, minute 2 those from 60 to 120 s, and so on
minutes <- rest |>
  mutate(minute = pmax(ceiling(t / 60), 1)) |>
  group_by(minute) |>
  summarise(vo2 = mean(VO2), vco2 = mean(VCO2))

## a run from `from` to `from + 5` minutes holds minutes from + 1 to from + 5
windows <- map(5:20, \(from) {
  minutes |>
    filter(minute > from, minute <= from + 5) |>
    summarise(from = from, cv_vo2 = cv(vo2), cv_vco2 = cv(vco2))
}) |>
  list_rbind() |>
  mutate(larger = pmax(cv_vo2, cv_vco2))
kept <- slice_min(windows, larger)
kept
#> # A tibble: 1 × 4
#>    from cv_vo2 cv_vco2 larger
#>   <int>  <dbl>   <dbl>  <dbl>
#> 1    20   1.92    1.68   1.92
```

``` r

ggplot(windows, aes(from, larger)) +
  ## the runs that overlap the movement, from 13 to 14.5 minutes
  annotate("rect", xmin = 8.5, xmax = 14.5, ymin = -Inf, ymax = Inf, fill = colours[["faint"]], alpha = 0.3) +
  annotate(
    "text", x = 11.5, y = 0, label = "runs that include\nthe movement", vjust = 0, size = 3.2,
    lineheight = 1, colour = colours[["muted"]]
  ) +
  geom_hline(yintercept = 10, colour = colours[["outlier"]], linewidth = 0.5, linetype = "22") +
  annotate(
    "text", x = 20, y = 10, label = "10%: steady below", hjust = 1, vjust = -0.5, size = 3.2,
    colour = colours[["outlier"]]
  ) +
  geom_line(colour = colours[["curve"]], linewidth = 0.8) +
  geom_point(colour = colours[["curve"]], size = 2) +
  geom_point(data = kept, colour = colours[["accent"]], size = 3.2) +
  geom_text(
    data = kept, aes(label = sprintf("kept: %d to %d min\nCV %.1f%%", from, from + 5, larger)),
    hjust = "inward", vjust = -0.6, size = 3.2, lineheight = 1, colour = colours[["accent"]]
  ) +
  scale_x_continuous(breaks = seq(5, 20, by = 3)) +
  expand_limits(y = 0) +
  labs(
    title = "How steady is each run of 5 minutes?",
    subtitle = gas_label("The larger of the two CVs (VO2 and VCO2) of each run"),
    x = "Start of the run (min)", y = "Larger CV (%)"
  ) +
  theme_whippr()
```

![](resting-metabolism_files/figure-html/windows-plot-1.png)![](resting-metabolism_files/figure-html/night-windows-plot-1.png)

Of the 16 runs, 11 are steady (both CVs of 10% or less). The runs that
include the movement are the least steady, and the kept run, from 20 to
25 minutes, has the lowest CV, as the function found. If no run is
steady, the function keeps the steadiest anyway, sets `steady` to
`FALSE`, and says so in a message.

## From the gases to kcal/day: the Weir equation

Weir ([1949](https://doi.org/10.1113/jphysiol.1949.sp004363)) worked out
how much energy each litre of oxygen releases. It depends a little on
the fuel: about 4.74 kcal per litre of oxygen when fat is burnt, and
5.05 kcal when carbohydrate is burnt (his Table 1). The RQ reflects the
mix of fuels, so the energy of a litre of oxygen is a straight line on
the RQ. Weir added protein, which he took to give about one eighth of
the energy, and found his short equation:

\text{kcal} = 3.9 \times \text{litres of } O_2 + 1.1 \times \text{litres
of } CO_2

When protein gives 10 to 14% of the energy, its error is less than 1 in
500. With V̇O₂ and V̇CO₂ in L/min, multiplying by 1440 minutes gives
kcal/day. Here, by hand:

``` r

1440 * (3.9 * rmr$vo2 / 1000 + 1.1 * rmr$vco2 / 1000)
#> [1] 1748.398
```

the same as the `rmr` of the function, 1,748 kcal/day.

The data are simulated, so the values they were built from are known: in
the kept window, the V̇O₂ without the noise of the breaths, and the RMR
that goes with it, are

``` r

## without noise, VCO2 is 0.83 times VO2 in the simulation
built_from <- rest_breaths |>
  filter(t > rmr$window_start, t <= rmr$window_end) |>
  summarise(vo2 = mean(vo2_true)) |>
  mutate(rmr = 1440 * (3.9 * vo2 / 1000 + 1.1 * 0.83 * vo2 / 1000))
built_from
#> # A tibble: 1 × 2
#>     vo2   rmr
#>   <dbl> <dbl>
#> 1  250. 1735.
```

The measurement gave 252 mL/min and 1,748 kcal/day, and the data were
built from 250 mL/min and 1,735 kcal/day: a difference of +0.8%, from
the noise of the breaths in only 5 minutes. A real measurement carries
this kind of error too, and one measurement alone cannot show how large
it was.

![](resting-metabolism_files/figure-html/weir-plot-1.png)![](resting-metabolism_files/figure-html/night-weir-plot-1.png)

The line runs from 4.67 kcal at an RQ of 0.7 to 5.00 kcal at an RQ of
1.0. These ends are a little below the 4.74 and 5.05 kcal of pure fat
and pure carbohydrate, because the short equation counts one eighth of
the energy as protein, whose litre of oxygen gives less (4.46 kcal;
Weir’s Table 1). From one end to the other, a litre of oxygen gives 7%
more energy; the axis of the figure starts at zero to show that change
at its real size. The RMR therefore depends mostly on V̇O₂: a measurement
that gets V̇O₂ wrong by 10% gets the RMR wrong by about 10%, whatever the
RQ.

If you collected the urine and measured its nitrogen (g/day), give it
with `urinary_nitrogen`: the protein is then measured instead of assumed
(Weir’s equation 10).

## The energy and the units of any V̇O₂

[`vo2_to_energy()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_to_energy.md)
applies the same line to any V̇O₂, at rest or during exercise, with the
RER at which it was measured. Over the 1440 minutes of a day it gives
the RMR again:

``` r

vo2_to_energy(rmr$vo2, rer = rmr$rq) * 1440
#> [1] 1748.398
```

It has no default RER, because the RER changes the result by up to 7%:
the round “5 kcal per litre” often used for exercise matches an RER of
about 0.96 and is 7% too high when fat is burnt. Its help page gives the
values to use when the RER was not measured, and the equations of
[`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md)
as an alternative to Weir’s.

[`convert_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/convert_vo2.md)
changes the unit. One MET is 3.5 mL/kg/min: Jetté et al.
([1990](https://doi.org/10.1002/clc.4960130809)) define it as the V̇O₂ of
sitting quietly at rest, and call 3.5 an approximate average. In 769
adults (83% women, mean BMI about 30), the V̇O₂ measured lying at rest
was 2.6 mL/kg/min on average, and only 2% of them reached 3.5 ([Byrne et
al. 2005](https://doi.org/10.1152/japplphysiol.00023.2004)). One MET is
therefore usually more than the V̇O₂ of rest. For this simulated man, at
70 kg:

``` r

convert_vo2(rmr$vo2, from = "mL/min", to = "mL/kg/min", body_mass = 70)
#> [1] 3.604762
convert_vo2(rmr$vo2, from = "mL/min", to = "MET", body_mass = 70)
#> [1] 1.029932
```

## The respiratory quotient checks the measurement

In healthy adults who had fasted overnight, the RQ ranged from 0.68 to
0.90 ([Fullmer et
al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)). The review uses
it as a check:

- **Below 0.67 or above 1.3**: outside what the body can produce.
  Suspect an error and repeat the measurement.
- **0.91 to 1.3** in an adult who fasted: suspect a problem and consider
  repeating it.
- **0.67 to 0.90**: accept it. An RQ in this range cannot tell whether
  the participant really fasted: after a meal the RQ rose by only 0.03
  to 0.05.

[`resting_metabolic_rate()`](https://fmmattioni.github.io/whippr/dev/reference/resting_metabolic_rate.md)
gives a message in the first two cases. Here is the same measurement
with V̇CO₂ 12% higher, as if the man had breathed faster than needed and
blown off CO₂ stored in his body, which can push the RQ towards 1 ([Keir
et al. 2022](https://doi.org/10.1007/s40279-021-01581-z)):

``` r

rest |>
  mutate(VCO2 = 1.12 * VCO2) |>
  resting_metabolic_rate() |>
  select(rmr, rq)
#> Resting metabolic rate: 1788 kcal/day (RQ 0.93), from minute 20 to 25.
#> An RQ of 0.93 (0.91 to 1.3) in an adult who fasted suggests a problem: consider repeating the measurement (Fullmer et al., 2015).
#> # A tibble: 1 × 2
#>     rmr    rq
#>   <dbl> <dbl>
#> 1 1788. 0.928
```

## Measured or predicted?

Without a metabolic cart, the RMR is predicted from body size. The
equation of Mifflin et al.
([1990](https://doi.org/10.1093/ajcn/51.2.241)) comes from 498 healthy
adults aged 19 to 78 years, of normal weight (264) or obese (234):

RMR = 9.99 \times \text{mass (kg)} + 6.25 \times \text{height (cm)} -
4.92 \times \text{age (y)} + 5 \text{ (men) or } - 161 \text{ (women)}

With `body_mass`, `height`, `age` and `sex`,
[`resting_metabolic_rate()`](https://fmmattioni.github.io/whippr/dev/reference/resting_metabolic_rate.md)
gives it as `predicted`, and the measured RMR as a percentage of it:

``` r

rmr |> select(rmr, predicted, percent_predicted)
#> # A tibble: 1 × 3
#>     rmr predicted percent_predicted
#>   <dbl>     <dbl>             <dbl>
#> 1 1748.     1650.              106.
```

How far can the prediction be off? A systematic review compared four
common equations with measured values ([Frankenfield et
al. 2005](https://doi.org/10.1016/j.jada.2005.02.005)). Mifflin-St Jeor
was the most reliable of them. In its strongest validation study it was
within 10% of the measured RMR for 82% of 83 nonobese adults and for 70%
of 47 obese adults. The largest errors were 18% (nonobese) and 20%
(obese) below the measured value, and 15% above it. Older adults and
ethnic minorities were underrepresented: no study of older adults
reported how many were predicted within 10%, and in two studies of
adults aged 50 to 81 the prediction fell up to 18% (men) and 31% (women)
below the measured value.

![](resting-metabolism_files/figure-html/predicted-plot-1.png)![](resting-metabolism_files/figure-html/night-predicted-plot-1.png)

For this simulated man the measured RMR is 106% of the predicted one.
For a single adult, a prediction can be off by a fifth or more; a
careful measurement, repeated on another day, varies by 3 to 10%.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Preparation | Fast 7 h, no caffeine 4 h, no nicotine for more than 140 min, no hard exercise for 12 to 48 h. | Each of these raises the metabolic rate for hours. | Systematic reviews, grades II and III, consensus ([Compher et al. 2006](https://doi.org/10.1016/j.jada.2006.02.009); [Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)) |
| Rest | 30 min lying quietly before the measurement (20 may do). | All studies reached rest by minute 30. | Systematic review, grade I ([Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)) |
| Steady state | Leave out 5 min, then keep 5 min (at least 4) with a CV of 10% or less in V̇O₂ and V̇CO₂ (the defaults). | 4 min agreed with 5 min within 2%; 3 min did not. | Systematic reviews, grades II and III ([Compher et al. 2006](https://doi.org/10.1016/j.jada.2006.02.009); [Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)) |
| No steady state | Measure two or three times. |  | Systematic review, grade II ([Compher et al. 2006](https://doi.org/10.1016/j.jada.2006.02.009)) |
| Energy | Weir’s short equation (the default); give the urinary nitrogen if you have it. | Error below 1 in 500 when protein gives 10 to 14% of the energy. | Derivation ([Weir 1949](https://doi.org/10.1113/jphysiol.1949.sp004363)) |
| RQ | Repeat below 0.67 or above 1.3; consider repeating from 0.91 to 1.3 after a fast. | Fasted adults had an RQ of 0.68 to 0.90. | Systematic review, grade II, with consensus recommendations ([Fullmer et al. 2015](https://doi.org/10.1016/j.jand.2015.04.003)) |
| Prediction | Prefer a measurement; Mifflin-St Jeor is the best of the common equations. | Within 10% for 82% of nonobese and 70% of obese adults; errors up to 20%, more in older women. | Systematic review ([Frankenfield et al. 2005](https://doi.org/10.1016/j.jada.2005.02.005)) |
| Repeats | Treat changes below about 10% over weeks as possible noise. | Repeated measurements differ by 3 to 5% within a day and up to 10% over weeks. | Systematic review, grade II ([Compher et al. 2006](https://doi.org/10.1016/j.jada.2006.02.009)) |

## References

Byrne NM, Hills AP, Hunter GR, Weinsier RL, Schutz Y. Metabolic
equivalent: one size does not fit all. J Appl Physiol.
2005;99(3):1112-1119.
[doi:10.1152/japplphysiol.00023.2004](https://doi.org/10.1152/japplphysiol.00023.2004)

Compher C, Frankenfield D, Keim N, Roth-Yousey L. Best practice methods
to apply to measurement of resting metabolic rate in adults: a
systematic review. J Am Diet Assoc. 2006;106(6):881-903.
[doi:10.1016/j.jada.2006.02.009](https://doi.org/10.1016/j.jada.2006.02.009)

Frankenfield D, Roth-Yousey L, Compher C. Comparison of predictive
equations for resting metabolic rate in healthy nonobese and obese
adults: a systematic review. J Am Diet Assoc. 2005;105(5):775-789.
[doi:10.1016/j.jada.2005.02.005](https://doi.org/10.1016/j.jada.2005.02.005)

Fullmer S, Benson-Davies S, Earthman CP, Frankenfield DC, Gradwell E,
Lee PSP, et al. Evidence analysis library review of best practices for
performing indirect calorimetry in healthy and non-critically ill
individuals. J Acad Nutr Diet. 2015;115(9):1417-1446.
[doi:10.1016/j.jand.2015.04.003](https://doi.org/10.1016/j.jand.2015.04.003)

Jetté M, Sidney K, Blümchen G. Metabolic equivalents (METS) in exercise
testing, exercise prescription, and evaluation of functional capacity.
Clin Cardiol. 1990;13(8):555-565.
[doi:10.1002/clc.4960130809](https://doi.org/10.1002/clc.4960130809)

Keir DA, Iannetta D, Mattioni Maturana F, Kowalchuk JM, Murias JM.
Identification of non-invasive exercise thresholds: methods, strategies,
and an online app. Sports Med. 2022;52(2):237-255.
[doi:10.1007/s40279-021-01581-z](https://doi.org/10.1007/s40279-021-01581-z)

Mifflin MD, St Jeor ST, Hill LA, Scott BJ, Daugherty SA, Koh YO. A new
predictive equation for resting energy expenditure in healthy
individuals. Am J Clin Nutr. 1990;51(2):241-247.
[doi:10.1093/ajcn/51.2.241](https://doi.org/10.1093/ajcn/51.2.241)

Weir JB de V. New methods for calculating metabolic rate with special
reference to protein metabolism. J Physiol. 1949;109(1-2):1-9.
[doi:10.1113/jphysiol.1949.sp004363](https://doi.org/10.1113/jphysiol.1949.sp004363)
