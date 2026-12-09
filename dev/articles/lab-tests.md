# Lab tests: MAOD, VO2 from heart rate and the ACSM equations

Three classic tools of the exercise physiology lab, each a line through
a few points:

- the **maximal accumulated oxygen deficit** (MAOD), an estimate of the
  anaerobic capacity, with
  [`maod()`](https://fmmattioni.github.io/whippr/dev/reference/maod.md);
- **V̇O₂ from heart rate**, after a calibration of the same athlete, with
  [`vo2_from_heart_rate()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_from_heart_rate.md);
- the **ACSM equations**, which predict the V̇O₂ of walking, running,
  cycling and stepping, with
  [`acsm_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/acsm_vo2.md).

Each section says what the tool does, shows it on data, and shows how
wrong it can be.

The code uses these packages. The colours of the figures come from
[`whippr_colours()`](https://fmmattioni.github.io/whippr/dev/reference/whippr_colours.md),
so that the figures match the plots of whippr:

``` r

library(whippr)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(gt)

colours <- whippr_colours()
```

## The maximal accumulated oxygen deficit

### The idea

In a hard bout of 2 or 3 minutes, the muscles need more energy than the
oxygen taken up during the bout can account for. Medbø et
al. ([1988](https://doi.org/10.1152/jappl.1988.64.1.50)) name three
sources for the rest:

- the breakdown of **phosphocreatine**, and of the ATP stored in the
  working muscles;
- the breakdown of glycogen to **lactate** (glycolysis whose pyruvate is
  reduced to lactate instead of being oxidised in the mitochondria);
- the **oxygen stored in the body** when the bout begins: bound to
  haemoglobin in the blood and to myoglobin in the muscle, dissolved in
  the body fluids, and in the lungs.

Medbø et al. call the first two the **anaerobic** sources, and this
article keeps the word as the term of their method. The third is oxygen
that the mitochondria use during the bout, but it was taken up before
the bout and is not seen in the oxygen uptake measured at the mouth
during it.

The stores of phosphocreatine and the lactate that can build up both
seem to be limited. The most energy that the first two sources can give,
the **anaerobic capacity** of Medbø et al., should therefore be a fixed
amount for each athlete. They proposed to measure it in units of oxygen:

1.  Measure the steady-state V̇O₂ at several submaximal work rates, and
    fit a straight line of V̇O₂ on work rate.
2.  Extend the line to the work rate of the hard bout. The value there
    is the **O₂ demand**: the oxygen the bout would need if all its
    energy came from oxygen. It is above V̇O_(2max), so it cannot be
    measured.
3.  The demand times the duration of the bout is the **accumulated
    demand**; the area under the measured V̇O₂ is the **accumulated
    V̇O₂**. The difference is the **accumulated O₂ deficit**.

When the bout is done to exhaustion and lasts 2 to 3 minutes, the
deficit is maximal: the MAOD. In 11 men running on a treadmill, the
deficit rose with the duration of the bout up to 2 minutes and did not
rise further from there ([Medbø et
al. 1988](https://doi.org/10.1152/jappl.1988.64.1.50)).

The deficit holds all three sources, the stored oxygen too. Medbø et
al. estimated that the oxygen stores fall by about 6 mL/kg during such a
bout, 9% of the deficit they calculated from its parts (their Table 3),
and concluded that about 90% of the deficit is ATP formed from the
breakdown of phosphocreatine and from glycolysis to lactate (“anaerobic
ATP formation” in their words).
[`maod()`](https://fmmattioni.github.io/whippr/dev/reference/maod.md)
gives the whole deficit, as they did: it does not take the stored oxygen
off.

### A simulated test

We build the whole test with
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
(see [the
simulator](https://fmmattioni.github.io/whippr/dev/articles/simulator.md)),
so the result can be compared with the values the simulator works with.
The simulated athlete has a V̇O_(2max) of 3500 mL/min. Following the
advice of Noordhof et
al. ([2010](https://doi.org/10.2165/11530390-000000000-00000)), the
submaximal part is ten bouts of 4 minutes spread evenly over the
submaximal range (they advise 30 to 90% of V̇O_(2max)), here 50 to 260 W,
and the steady state of each bout is the mean of its 4th minute
([Noordhof et al. 2011](https://doi.org/10.1055/s-0031-1271676)).

``` r

steady <- tibble(bout = 1:10, work_rate = round(seq(50, 260, length.out = 10))) |>
  mutate(breaths = map2(work_rate, bout, \(w, b) {
    simulate_vo2(duration = c(180, 240), work_rate = c(0, w), seed = b) # 3 min at 0 W, then 4 min at w
  })) |>
  unnest(breaths, names_sep = "_") |>
  filter(breaths_t > 180 + 180) |> # the 4th minute of the bout
  group_by(bout, work_rate) |>
  summarise(VO2 = mean(breaths_VO2), .groups = "drop")
steady
#> # A tibble: 10 × 3
#>     bout work_rate   VO2
#>    <int>     <dbl> <dbl>
#>  1     1        50 1016.
#>  2     2        73 1266.
#>  3     3        97 1529.
#>  4     4       120 1734.
#>  5     5       143 1973.
#>  6     6       167 2241.
#>  7     7       190 2512.
#>  8     8       213 2750.
#>  9     9       237 3061.
#> 10    10       260 3304.
```

The steady states run from 29% to 94% of V̇O_(2max).

The supramaximal bout (its O₂ demand is above V̇O_(2max)) is 350 W to
exhaustion, after 5 minutes at 20 W. In the simulator, exercise above
the critical power (220 W) ends when the work done above it reaches W’
(20 kJ). At 350 W that takes 20000 / (350 - 220) = 154 s, within the 2
to 3 minutes of the method. The block is given 10 minutes, and the
simulation ends it at exhaustion. Both functions say what they found in
a message (`maod(verbose = FALSE)` silences its own):

``` r

bout <- simulate_vo2(duration = c(300, 600), work_rate = c(20, 350), seed = 11)
#> Exhaustion at 454 s, at 350 W: the work done above the critical power (220 W) reached W' (20 kJ). The simulation ends there.

## when the bout ended
bout_end <- attr(bout, "simulation")$exhaustion$time
bout_end
#> [1] 454

medbo <- maod(bout, steady, bout_start = 300, bout_end = bout_end, bout_work_rate = 350, body_mass = 70)
#> MAOD: 3.08 L of O2 (95% CI 2.92 to 3.23 L), 44 mL/kg: a demand of 4,258 mL/min for 154 s is 10.93 L, and 7.85 L were taken up.
medbo |>
  select(demand, bout_duration, accumulated_demand, accumulated_vo2, maod, maod_low, maod_high, maod_relative) |>
  print(width = Inf)
#> # A tibble: 1 × 8
#>   demand bout_duration accumulated_demand accumulated_vo2  maod maod_low
#>    <dbl>         <dbl>              <dbl>           <dbl> <dbl>    <dbl>
#> 1  4258.           154               10.9            7.85  3.08     2.92
#>   maod_high maod_relative
#>       <dbl>         <dbl>
#> 1      3.23          44.0
autoplot(medbo)
```

![](lab-tests_files/figure-html/maod-bout-1.png)![](lab-tests_files/figure-html/night-maod-bout-1.png)

The left panel is step 1 and 2: the ten steady states, the line through
them, and the line extended (dashed) to 350 W. The right panel is step
3: the shaded area between the demand and the breaths is the deficit,
3.08 L, or 44 mL/kg. For scale, Medbø et al. found 52 to 90 mL/kg in 11
men running, and [Noordhof et
al. (2011)](https://doi.org/10.1055/s-0031-1271676) 43 ± 16 mL/kg in 15
trained male cyclists.

The result mixes two kinds of numbers. V̇O₂ and the O₂ demand are
**rates**, in the unit of the file (here mL/min). The accumulated
demand, the accumulated V̇O₂ and the deficit are **volumes**, a rate
added up over the bout, and
[`maod()`](https://fmmattioni.github.io/whippr/dev/reference/maod.md)
always gives them in litres. The attribute `units` of the result says
which is which:

``` r

attr(medbo, "units")
#>              slope          intercept             demand      bout_duration 
#>         "mL/min/W"           "mL/min"           "mL/min"                "s" 
#> accumulated_demand    accumulated_vo2               maod           maod_low 
#>                "L"                "L"                "L"                "L" 
#>          maod_high      maod_relative 
#>                "L"            "mL/kg"
```

### Two ways to draw the line

Medbø et al. fitted both the slope and the intercept of the line.
[Noordhof et al.
(2010)](https://doi.org/10.2165/11530390-000000000-00000) recommend
making the line go through the resting V̇O₂ at 0 W, given with
`vo2_rest`. In 15 trained male cyclists, that line gave the narrowest
95% confidence interval of the demand: 9.6 mL/kg/min on average, against
16.9 and 17.7 with a fitted intercept ([Noordhof et al.
2011](https://doi.org/10.1055/s-0031-1271676)). A **95% confidence
interval** is the range that, over many repeats of the experiment, would
hold the value being estimated 95% of the time.

The simulator has no rest: at 0 W it pedals without a load, with a V̇O₂
of 552 mL/min for 70 kg. That value is where its line crosses 0 W, so we
use it in place of a resting V̇O₂. In a real test, whether the line
passes through the resting value you measured is an assumption.

How close do the two lines come? In the simulator the O₂ demand of a
load is `unloaded + gain * work_rate`, the line of the moderate domain.
The deficit that follows from this line and from the V̇O₂ without noise
is the value to compare with:

``` r

unloaded <- 5.89 * 70 + 140 # the VO2 at 0 W of the simulated athlete (mL/min)
simulator_demand <- unloaded + 10 * 350 # its O2 demand at 350 W (mL/min)
minutes <- (bout_end - 300) / 60

## the VO2 taken up during the bout, in L: the mean of the VO2 without noise, read every 0.1 s, times the minutes
simulator_vo2 <- mean(approx(bout$t, bout$VO2_noise_free, xout = seq(300, bout_end, by = 0.1), rule = 2)$y) * minutes / 1000
simulator_maod <- simulator_demand * minutes / 1000 - simulator_vo2
simulator_maod
#> [1] 2.56364

lines <- bind_rows(
  "fitted intercept, 10 bouts" = medbo,
  "through 0 W, 10 bouts" = maod(
    bout, steady, bout_start = 300, bout_end = bout_end, bout_work_rate = 350, vo2_rest = unloaded, verbose = FALSE
  ),
  "fitted intercept, 5 bouts below the threshold" = suppressWarnings(maod(
    bout, filter(steady, work_rate < 150), bout_start = 300, bout_end = bout_end, bout_work_rate = 350,
    verbose = FALSE
  )),
  .id = "line"
) |>
  mutate(width = maod_high - maod_low)

lines |>
  select(line, slope, demand, maod, maod_low, maod_high, width) |>
  gt() |>
  fmt_number(columns = slope, decimals = 1) |>
  fmt_number(columns = demand, decimals = 0) |>
  fmt_number(columns = c(maod, maod_low, maod_high, width), decimals = 2) |>
  cols_label(
    line = "Line", slope = "Slope (mL/min/W)", demand = "Demand (mL/min)", maod = "MAOD (L)", maod_low = "from",
    maod_high = "to", width = "width"
  ) |>
  tab_spanner("95% confidence interval (L)", columns = c(maod_low, maod_high, width)) |>
  tab_source_note(sprintf("From the simulator's own line: %.2f L.", simulator_maod)) |>
  gt_whippr()
```

[TABLE]

``` r

ggplot(lines, aes(maod, line)) +
  geom_vline(xintercept = simulator_maod, colour = colours[["accent"]], linewidth = 0.8) +
  annotate(
    "text", x = simulator_maod, y = 3.45, label = sprintf("the simulator's line: %.2f L", simulator_maod),
    hjust = -0.05, size = 3.3, colour = colours[["accent"]]
  ) +
  geom_linerange(aes(xmin = maod_low, xmax = maod_high), colour = colours[["curve"]], linewidth = 0.8) +
  geom_point(colour = colours[["curve"]], size = 2.6) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1))) +
  labs(
    title = "The interval covers the noise, not the bias",
    subtitle = "MAOD and its 95% confidence interval with three lines",
    x = "MAOD (L)", y = NULL
  ) +
  theme_whippr()
```

![](lab-tests_files/figure-html/maod-compare-1.png)![](lab-tests_files/figure-html/night-maod-compare-1.png)

Noordhof et al. found the narrowest interval with the line through rest.
In this one simulated test the line through 0 W gives an interval 0.37 L
wide, against 0.31 L with the fitted intercept: not narrower here. One
simulated test cannot settle which line is narrower in general. More
important, with all ten bouts both lines overestimate the deficit, and
their intervals miss the value that follows from the simulator’s own
line. The reason is the **slow component**: in the bouts above the
threshold (150 W for this simulated athlete), V̇O₂ is still rising in the
4th minute, which bends the points up and makes the line too steep. With
only the five bouts below the threshold the estimate is closer to that
value, but the interval is wider and
[`maod()`](https://fmmattioni.github.io/whippr/dev/reference/maod.md)
warns that ten steady states are the fewest for a reliable line. The
interval of
[`maod()`](https://fmmattioni.github.io/whippr/dev/reference/maod.md)
only holds the noise of the line, not a bias like this one.

### How reliable is it?

Repeated, the MAOD varies more than its interval suggests. In the review
of Noordhof et al.
([2010](https://doi.org/10.2165/11530390-000000000-00000)), the 95%
**limits of agreement** of one study (the range in which 95% of the
differences between a test and its retest fall) were ratios of 0.80 to
1.28: a MAOD of 70 mL/kg could come out anywhere from 56 to 90 mL/kg on
the retest. They concluded that the MAOD may not be a reliable measure
of the anaerobic capacity, and that its validity is hard to establish.
Compare MAODs of one athlete only when the protocol was the same. The
help page,
[`maod()`](https://fmmattioni.github.io/whippr/dev/reference/maod.md),
has the details of the protocol.

## V̇O₂ from heart rate

### The calibration

Heart rate is easy to record in training, V̇O₂ is not. Within one
athlete, the two rise together during exercise, close to a straight
line. A **calibration** measures both at a few steady stages, fits the
line, and then turns new heart rates into V̇O₂. This is the individual
calibration of the **FLEX heart rate method** ([Spurr et
al. 1988](https://doi.org/10.1093/ajcn/48.3.552); [Ceesay et
al. 1989](https://doi.org/10.1079/bjn19890107)), a method for the energy
of a whole day: below a heart rate called FLEX, between rest and
exercise, it uses the energy measured at rest instead of the line.
whippr estimates exercise from a calibration made during exercise, so it
has no FLEX point
([`vo2_from_heart_rate()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_from_heart_rate.md)).

The CORTEX example file of whippr is a step test with heart rate (column
`HF`). Spurr et al. took the last minute of 3-minute stages, and so does
[`vo2_from_heart_rate()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_from_heart_rate.md):

``` r

step <- read_data(system.file("step_cortex.xlsx", package = "whippr")) |>
  incremental_normalize(
    incremental_type = "step",
    baseline_length = 120,
    work_rate_magic = TRUE,
    baseline_intensity = 0,
    step_start = 50,
    step_increase = 25,
    step_length = 180
  )

calibrated <- vo2_from_heart_rate(
  step, c(110, 130, 150), heart_rate_column = "HF", vo2_column = "V'O2 (STPD)"
)
calibrated
#> # A tibble: 3 × 3
#>   heart_rate vo2_estimated extrapolated
#> *      <dbl>         <dbl> <lgl>       
#> 1        110          1.39 FALSE       
#> 2        130          1.90 FALSE       
#> 3        150          2.41 FALSE
autoplot(calibrated)
```

![](lab-tests_files/figure-html/hr-calibration-1.png)![](lab-tests_files/figure-html/night-hr-calibration-1.png)

Each extra beat per minute means 25 mL/min more oxygen for this
participant. The steps above the thresholds are not steady states, so a
careful calibration would use only the lower steps; the next exercise
shows what that changes.

### Exercise: outside the calibrated range

The line is only known between the lowest and the highest heart rate of
the stages. Calibrate on the five lower steps (up to 150 W), then
predict the V̇O₂ of the four upper steps from their heart rate and
compare with the V̇O₂ that was measured:

``` r

## the last minute of each completed 3-minute step
stages <- step |>
  filter(protocol_phase == "step", t %% 180 > 120) |>
  group_by(work_rate = step_work_rate) |>
  summarise(HR = mean(HF), VO2 = mean(`V'O2 (STPD)`)) |>
  filter(work_rate < 275) # the last step was not completed

lower <- filter(stages, work_rate <= 150)
upper <- filter(stages, work_rate > 150)

predicted <- suppressWarnings(vo2_from_heart_rate(lower, upper, verbose = FALSE)) |>
  mutate(error = 100 * (vo2_estimated - VO2) / VO2)

predicted |>
  select(work_rate, HR, VO2, vo2_estimated, error, extrapolated) |>
  gt() |>
  fmt_number(columns = HR, decimals = 0) |>
  fmt_number(columns = c(VO2, vo2_estimated), decimals = 2) |>
  fmt_number(columns = error, decimals = 1, force_sign = TRUE) |>
  cols_label(
    work_rate = "Work rate (W)", HR = "Heart rate (beats/min)", VO2 = md("Measured V̇O<sub>2</sub> (L/min)"),
    vo2_estimated = md("Estimated V̇O<sub>2</sub> (L/min)"), error = "Error (%)", extrapolated = "Extrapolated"
  ) |>
  gt_whippr()
```

| Work rate (W) | Heart rate (beats/min) | Measured V̇O₂ (L/min) | Estimated V̇O₂ (L/min) | Error (%) | Extrapolated |
|----|----|----|----|----|----|
| 175 | 142 | 2.26 | 2.26 | −0.1 | TRUE |
| 200 | 152 | 2.50 | 2.54 | +1.7 | TRUE |
| 225 | 161 | 2.61 | 2.79 | +7.1 | TRUE |
| 250 | 170 | 2.88 | 3.04 | +5.4 | TRUE |

``` r

ggplot(stages, aes(HR, VO2)) +
  geom_abline(
    intercept = attr(predicted, "calibration")$intercept, slope = attr(predicted, "calibration")$slope,
    colour = colours[["curve"]], linewidth = 0.6, linetype = "22"
  ) +
  geom_segment(
    data = predicted, aes(xend = HR, y = VO2, yend = vo2_estimated), colour = colours[["outlier"]], linewidth = 0.6
  ) +
  geom_point(data = lower, colour = colours[["curve"]], size = 2.6) +
  geom_point(
    data = upper, shape = 21, colour = colours[["muted"]], fill = colours[["paper"]], size = 2.6, stroke = 0.8
  ) +
  geom_text(
    data = predicted, aes(y = (VO2 + vo2_estimated) / 2, label = sprintf("%+.1f%%", error)), hjust = -0.3,
    size = 3.2, colour = colours[["outlier"]]
  ) +
  annotate(
    "text", x = mean(lower$HR), y = max(lower$VO2), label = "calibration:\n5 lower steps", vjust = -0.6,
    size = 3.2, lineheight = 1, colour = colours[["curve"]]
  ) +
  annotate(
    "text", x = min(upper$HR), y = min(upper$VO2), label = "measured,\n4 upper steps", hjust = 0,
    vjust = 1.8, size = 3.2, lineheight = 1, colour = colours[["muted"]]
  ) +
  expand_limits(y = c(min(stages$VO2) - 0.2, max(stages$VO2) + 0.25)) +
  scale_x_continuous(expand = expansion(mult = c(0.03, 0.1))) +
  labs(
    title = "Outside the calibration, the line is a guess",
    subtitle = "Dashed: the line of the lower steps, extended; red: the error of each prediction",
    x = "Heart rate (beats/min)", y = gas_label("VO2 (L/min)")
  ) +
  theme_whippr()
```

![](lab-tests_files/figure-html/hr-extrapolate-plot-1.png)![](lab-tests_files/figure-html/night-hr-extrapolate-plot-1.png)

Here the errors are -0.1%, +1.7%, +7.1%, +5.4% from 175 to 250 W: small
just above the calibrated range, and larger at the two highest steps,
farthest from it. All four are marked `extrapolated`, and the function
warns about them (the warning is silenced here with
[`suppressWarnings()`](https://rdrr.io/r/base/warning.html)).

### Exercise: heart rate drifts faster than V̇O₂

During a bout at a constant work rate, heart rate keeps rising while V̇O₂
stays almost flat. V̇O₂ drifts too, but slowly: in the moderate domain,
about 2.6% per hour from 20 minutes to 3.5 hours (11 men; [Black et
al. 2017](https://doi.org/10.1152/japplphysiol.00942.2016)). In
20-minute bouts below the gas exchange threshold, heart rate kept rising
by 25% of its response while V̇O₂ had no slow component (17 young men;
[Zuccarelli et al. 2018](https://doi.org/10.1249/MSS.0000000000001612)).
In 9-minute bouts in the moderate domain, heart rate rose by about 0.2
beats/min every minute in women and 0.55 in men, on average (66 adults;
[Teso et al. 2025](https://doi.org/10.3390/sports13020045)). What does
that do to the estimate of a 20-minute bout at a constant V̇O₂?

``` r

## the heart rates of the bout, in a column named as in the calibration
long_bout <- expand_grid(drift = c(0, 0.2, 0.55), minute = 0:20) |>
  mutate(HF = 125 + drift * minute)

long_bout_vo2 <- vo2_from_heart_rate(
  step, long_bout, heart_rate_column = "HF", vo2_column = "V'O2 (STPD)", verbose = FALSE
) |>
  as_tibble()

at_20 <- long_bout_vo2 |>
  filter(minute == 20) |>
  mutate(too_high = vo2_estimated - vo2_estimated[drift == 0])
at_20
#> # A tibble: 3 × 6
#>   drift minute    HF vo2_estimated extrapolated too_high
#>   <dbl>  <int> <dbl>         <dbl> <lgl>           <dbl>
#> 1  0        20   125          1.77 FALSE           0    
#> 2  0.2      20   129          1.87 FALSE           0.102
#> 3  0.55     20   136          2.05 FALSE           0.280
```

``` r

ggplot(long_bout_vo2, aes(minute, vo2_estimated, group = drift)) +
  geom_line(aes(colour = drift == 0), linewidth = 0.9) +
  geom_text(
    data = filter(at_20, drift > 0),
    aes(label = sprintf("drift %.2f beats/min each minute:\n+%.2f L/min", drift, too_high)), hjust = 0,
    nudge_x = 0.3, size = 3.2, lineheight = 1, colour = colours[["outlier"]]
  ) +
  scale_colour_manual(values = c(`TRUE` = colours[["accent"]], `FALSE` = colours[["outlier"]]), guide = "none") +
  annotate(
    "text", x = 20.3, y = at_20$vo2_estimated[at_20$drift == 0], label = gas_code("no drift: the VO2 of the bout"),
    parse = TRUE, hjust = 0, size = 3.2, colour = colours[["accent"]]
  ) +
  scale_x_continuous(breaks = seq(0, 20, by = 5), expand = expansion(mult = c(0.02, 0.6))) +
  labs(
    title = "Heart rate drift inflates the estimate",
    subtitle = gas_label("A 20-minute bout at a constant VO2, starting at 125 beats/min"),
    x = "Time (min)", y = gas_label("Estimated VO2 (L/min)")
  ) +
  theme_whippr()
```

![](lab-tests_files/figure-html/hr-drift-plot-1.png)![](lab-tests_files/figure-html/night-hr-drift-plot-1.png)

After 20 minutes, a drift of 0.55 beats/min each minute makes the
estimate 0.28 L/min too high, about 16% of the V̇O₂ of the bout. A
calibration from short stages gives more and more V̇O₂ as a long session
goes on.

### How wrong it can be

The estimate holds much better for a group than for one individual
([`vo2_from_heart_rate()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_from_heart_rate.md)
has the details):

- **For one individual, even with a calibration**, the energy of 2 hours
  of cycling, rowing, stepping and jogging was off by -40% to +19% (18
  adults; [Ceesay et al. 1989](https://doi.org/10.1079/bjn19890107)).
- **From day to day**, calibrations on two mornings changed the energy
  of the same day of heart rates by 4.9% on average (12 adults; [McCrory
  et al. 1997](https://doi.org/10.1093/ajcn/66.1.18)).
- **Without a calibration**, a group equation from heart rate, age, sex
  and body mass had 95% limits of agreement of -12.7 to +25.2 kJ/min for
  one individual (17 adults; [Keytel et al.
  2005](https://doi.org/10.1080/02640410470001730089)). The rule that a
  percentage of heart rate reserve (the range from the resting to the
  maximal heart rate) equals the same percentage of V̇O₂ reserve (the
  range from resting V̇O₂ to V̇O_(2max)) held poorly for single
  participants, with a correlation of 0.31 at a predicted 50% of V̇O₂
  reserve (28 students; [Solheim et
  al. 2014](https://doi.org/10.70252/lmxo6754)).

## The ACSM equations

### The equations

The American College of Sports Medicine (ACSM) gives equations that
predict the V̇O₂ of steady, submaximal exercise from the speed, the grade
or the load. They are built from parts: about 3.5 mL/kg/min for rest,
plus a cost for moving horizontally, plus a cost for climbing or for the
load.
[`acsm_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/acsm_vo2.md)
takes each equation from a peer-reviewed paper that prints it. V̇O₂ is in
mL/kg/min, the speed in m/min, the grade a fraction (0.05 for 5%), and
the cycling load in kg·m/min (1 W = 6.12 kg·m/min):

| Mode | V̇O₂ (mL/kg/min) | Source |
|----|----|----|
| Walking | 3.5 + 0.1 × speed + 1.8 × speed × grade | Hall et al. ([2004](https://doi.org/10.1249/01.mss.0000147584.87788.0e)); Ludlow and Weyand ([2016](https://doi.org/10.1152/japplphysiol.00864.2015)) |
| Running | 3.5 + 0.2 × speed + 0.9 × speed × grade | Hall et al. ([2004](https://doi.org/10.1249/01.mss.0000147584.87788.0e)) |
| Leg cycling | 7 + 1.8 × work rate / body mass | Swain ([2000](https://doi.org/10.2165/00007256-200030010-00002)) |
| Arm cycling | 3.5 + 3 × work rate / body mass | Mookerjee et al. ([2005](https://doi.org/10.1007/s00421-005-1397-1)) |
| Stepping | 3.5 + 0.2 × step rate + 1.33 × 1.8 × step height × step rate | Swain ([2000](https://doi.org/10.2165/00007256-200030010-00002)) |

In the leg cycling equation, 3.5 is rest, 3.5 more is pedalling without
a load, and 1.8 mL of oxygen is needed for each kg·m of work. It is most
accurate at 50 to 60 pedal revolutions per minute ([Swain
2000](https://doi.org/10.2165/00007256-200030010-00002)).

### A worked example

A cyclist of 72 kg rides at 150 W. By hand: 150 W is 150 × 6.12 = 918
kg·m/min, so

\dot{V}O_2 = 7 + 1.8 \times 918 / 72 = 30.0 \text{ mL/kg/min}

or 2.16 L/min. With
[`acsm_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/acsm_vo2.md),
and for walking at 5 km/h up a 5% grade and running at 10 km/h on the
level:

``` r

acsm_vo2("leg_cycling", work_rate = 150, body_mass = 72)
#> # A tibble: 1 × 4
#>   work_rate body_mass vo2_relative vo2_absolute
#>       <dbl>     <dbl>        <dbl>        <dbl>
#> 1       150        72         30.0         2.16
acsm_vo2("walking", speed = 5 * 1000 / 60, grade = 0.05)
#> # A tibble: 1 × 3
#>   speed grade vo2_relative
#>   <dbl> <dbl>        <dbl>
#> 1  83.3  0.05         19.3
acsm_vo2("running", speed = 10 * 1000 / 60)
#> # A tibble: 1 × 3
#>   speed grade vo2_relative
#>   <dbl> <dbl>        <dbl>
#> 1  167.     0         36.8
```

### How far measured V̇O₂ sits from them

The equations give the V̇O₂ of an average adult
([`acsm_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/acsm_vo2.md)
has the details):

- **Walking and running.** In 24 young adults over 1600 m on a level
  treadmill, the equations were off by only -3.8% (walking) and +4.3%
  (running) on average, but single participants were within about ±20%
  of the measured energy ([Hall et
  al. 2004](https://doi.org/10.1249/01.mss.0000147584.87788.0e)).
- **Leg cycling.** No test of this equation at a steady state was among
  the papers read for whippr. At the peak of graded tests it gave 15.5%
  more than measured (5100 adults; [Kokkinos et
  al. 2018](https://doi.org/10.1177/2047487318772667)): the equation
  assumes a steady state that the peak of a test does not reach.
- **Arm cycling.** In active women it gave 28% less than measured on
  average, mostly at loads below its stated range ([Mookerjee et
  al. 2005](https://doi.org/10.1007/s00421-005-1397-1)).
- **Stepping.** In 55 young adults it gave 0.6 mL/kg/min less than
  measured on average, with a **standard error of estimate** (the
  typical distance of a measured value from the prediction) of 1.7
  mL/kg/min ([Latin et
  al. 2001](https://doi.org/10.1097/00005768-200110000-00026)).

### Exercise: the leg cycling equation against a measured step test

The CORTEX step test gives V̇O₂ both in L/min and per kg, so its ratio
gives the body mass of the participant. Compare the measured V̇O₂ at the
end of each step with the leg cycling equation:

``` r

body_mass <- step |>
  summarise(body_mass = median(`V'O2 (STPD)` * 1000 / `V'O2/kg`, na.rm = TRUE)) |>
  pull(body_mass)
body_mass
#> [1] 72.02632

comparison <- stages |>
  mutate(
    acsm = acsm_vo2("leg_cycling", work_rate = work_rate, body_mass = body_mass)$vo2_absolute,
    difference = 100 * (VO2 - acsm) / acsm
  )

comparison |>
  select(work_rate, VO2, acsm, difference) |>
  gt() |>
  fmt_number(columns = c(VO2, acsm), decimals = 2) |>
  fmt_number(columns = difference, decimals = 0, force_sign = TRUE) |>
  cols_label(
    work_rate = "Work rate (W)", VO2 = md("Measured V̇O<sub>2</sub> (L/min)"),
    acsm = md("ACSM V̇O<sub>2</sub> (L/min)"), difference = "Difference (%)"
  ) |>
  gt_whippr()
```

| Work rate (W) | Measured V̇O₂ (L/min) | ACSM V̇O₂ (L/min) | Difference (%) |
|---------------|----------------------|------------------|----------------|
| 50            | 1.13                 | 1.05             | +7             |
| 75            | 1.30                 | 1.33             | −2             |
| 100           | 1.56                 | 1.61             | −3             |
| 125           | 1.78                 | 1.88             | −6             |
| 150           | 2.03                 | 2.16             | −6             |
| 175           | 2.26                 | 2.43             | −7             |
| 200           | 2.50                 | 2.71             | −8             |
| 225           | 2.61                 | 2.98             | −13            |
| 250           | 2.88                 | 3.26             | −12            |

``` r

ggplot(comparison, aes(work_rate)) +
  geom_line(aes(y = acsm), colour = colours[["second"]], linewidth = 0.8) +
  geom_point(aes(y = VO2), colour = colours[["curve"]], size = 2.6) +
  geom_text(
    aes(y = VO2, label = sprintf("%+.0f%%", difference), vjust = if_else(difference > 0, -1, 2)), size = 3.1,
    colour = colours[["curve"]]
  ) +
  annotate(
    "text", x = 160, y = acsm_vo2("leg_cycling", work_rate = 160, body_mass = body_mass)$vo2_absolute,
    label = "ACSM leg cycling", hjust = 1.05, vjust = -0.6, size = 3.2, colour = colours[["second"]]
  ) +
  annotate(
    "text", x = 50, y = max(comparison$VO2), hjust = 0, vjust = 1, size = 3.2, lineheight = 1,
    colour = colours[["curve"]], label = "measured, last minute of each step\n(% above or below the equation)"
  ) +
  scale_x_continuous(breaks = comparison$work_rate) +
  labs(
    title = gas_label("Measured VO2 and the ACSM equation", bold = TRUE),
    subtitle = sprintf("CORTEX example step test, body mass %.0f kg", body_mass),
    x = "Work rate (W)", y = gas_label("VO2 (L/min)")
  ) +
  theme_whippr()
```

![](lab-tests_files/figure-html/acsm-step-plot-1.png)![](lab-tests_files/figure-html/night-acsm-step-plot-1.png)

Questions for the class:

1.  **Where does the equation fit best, and where worst?** The measured
    values sit between -13% and +7% of it.
2.  **Compare the slopes.** The equation adds 1.8 × 6.12 = 11.0 mL/min
    for each watt. Fit a line through the measured steps up to 150 W:
    this participant adds 9.1 mL/min per watt.
3.  **Which steps should not be compared at all?** The equation is for a
    steady state. Steps of 3 minutes above the thresholds are not steady
    (see [the
    simulator](https://fmmattioni.github.io/whippr/dev/articles/simulator.md)),
    and the cadence of this test is not known.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| MAOD: what it measures | Read it as the energy not covered by the oxygen taken up during the bout, stored oxygen included. | Phosphocreatine and lactate gave about 90% of the deficit; the oxygen stored in the body about 9%. | Estimate from published values, in a single study ([Medbø et al. 1988](https://doi.org/10.1152/jappl.1988.64.1.50), Table 3) |
| MAOD protocol | About 10 bouts of 4 min from 30 to 90% of V̇O_(2max), the 4th minute of each; a bout of 2 to 3 min to exhaustion. | The deficit was the same for bouts of 2 min or more; 10 to 15 steady states made it settle. | Single study, n = 11 ([Medbø et al. 1988](https://doi.org/10.1152/jappl.1988.64.1.50)); review ([Noordhof et al. 2010](https://doi.org/10.2165/11530390-000000000-00000)) |
| MAOD line | Fix the intercept at the resting V̇O₂ for a narrower interval; watch the slow component above the threshold. | The fixed intercept gave the narrowest interval; bouts above the threshold bent the line, and the interval did not show the bias. | Single study, n = 15 ([Noordhof et al. 2011](https://doi.org/10.1055/s-0031-1271676)), for the interval; simulation (this article), for the slow component |
| MAOD reliability | Compare MAODs only with the same protocol. | Limits of agreement of 0.80 to 1.28 between two tests. | Review ([Noordhof et al. 2010](https://doi.org/10.2165/11530390-000000000-00000)) |
| V̇O₂ from heart rate | Calibrate the same athlete on steady stages, in the same kind of exercise, and stay inside the calibrated range. | Errors of -40% to +19% for one individual; heart rate drifts during long bouts. | Single studies, n = 18, 12, 17 and 66 ([Ceesay et al. 1989](https://doi.org/10.1079/bjn19890107); [McCrory et al. 1997](https://doi.org/10.1093/ajcn/66.1.18); [Zuccarelli et al. 2018](https://doi.org/10.1249/MSS.0000000000001612); [Teso et al. 2025](https://doi.org/10.3390/sports13020045)) |
| ACSM equations | Use them for steady, submaximal exercise, and for groups rather than one individual. | Off by 3.8% (walking) and 4.3% (running) on average, but about ±20% for one individual; 15.5% too high at the peak of cycling tests. | Single studies, n = 24 and 5100 ([Hall et al. 2004](https://doi.org/10.1249/01.mss.0000147584.87788.0e); [Kokkinos et al. 2018](https://doi.org/10.1177/2047487318772667)) |

## References

Ceesay SM, Prentice AM, Day KC, Murgatroyd PR, Goldberg GR, Scott W, et
al. The use of heart rate monitoring in the estimation of energy
expenditure: a validation study using indirect whole-body calorimetry.
Br J Nutr. 1989;61(2):175-186.
[doi:10.1079/bjn19890107](https://doi.org/10.1079/bjn19890107)

Hall C, Figueroa A, Fernhall B, Kanaley JA. Energy expenditure of
walking and running: comparison with prediction equations. Med Sci
Sports Exerc. 2004;36(12):2128-2134.
[doi:10.1249/01.mss.0000147584.87788.0e](https://doi.org/10.1249/01.mss.0000147584.87788.0e)

Keytel LR, Goedecke JH, Noakes TD, Hiiloskorpi H, Laukkanen R, van der
Merwe L, et al. Prediction of energy expenditure from heart rate
monitoring during submaximal exercise. J Sports Sci. 2005;23(3):289-297.
[doi:10.1080/02640410470001730089](https://doi.org/10.1080/02640410470001730089)

Kokkinos P, Kaminsky LA, Arena R, Zhang J, Myers J. A new generalized
cycle ergometry equation for predicting maximal oxygen uptake: the
Fitness Registry and the Importance of Exercise National Database
(FRIEND). Eur J Prev Cardiol. 2018;25(10):1077-1082.
[doi:10.1177/2047487318772667](https://doi.org/10.1177/2047487318772667)

Latin RW, Berg K, Kissinger K, Sinnett A, Parks L. The accuracy of the
ACSM stair-stepping equation. Med Sci Sports Exerc.
2001;33(10):1785-1788.
[doi:10.1097/00005768-200110000-00026](https://doi.org/10.1097/00005768-200110000-00026)

Ludlow LW, Weyand PG. Energy expenditure during level human walking:
seeking a simple and accurate predictive solution. J Appl Physiol.
2016;120(5):481-494.
[doi:10.1152/japplphysiol.00864.2015](https://doi.org/10.1152/japplphysiol.00864.2015)

McCrory MA, Molé PA, Nommsen-Rivers LA, Dewey KG. Between-day and
within-day variability in the relation between heart rate and oxygen
consumption: effect on the estimation of energy expenditure by
heart-rate monitoring. Am J Clin Nutr. 1997;66(1):18-25.
[doi:10.1093/ajcn/66.1.18](https://doi.org/10.1093/ajcn/66.1.18)

Medbø JI, Mohn AC, Tabata I, Bahr R, Vaage O, Sejersted OM. Anaerobic
capacity determined by maximal accumulated O2 deficit. J Appl Physiol.
1988;64(1):50-60.
[doi:10.1152/jappl.1988.64.1.50](https://doi.org/10.1152/jappl.1988.64.1.50)

Mookerjee S, Surmacz C, Till M, Weller B. Validation of an equation for
predicting energy cost of arm ergometry in women. Eur J Appl Physiol.
2005;95(2-3):115-120.
[doi:10.1007/s00421-005-1397-1](https://doi.org/10.1007/s00421-005-1397-1)

Noordhof DA, de Koning JJ, Foster C. The maximal accumulated oxygen
deficit method: a valid and reliable measure of anaerobic capacity?
Sports Med. 2010;40(4):285-302.
[doi:10.2165/11530390-000000000-00000](https://doi.org/10.2165/11530390-000000000-00000)

Noordhof DA, Vink AMT, de Koning JJ, Foster C. Anaerobic capacity:
effect of computational method. Int J Sports Med. 2011;32(6):422-427.
[doi:10.1055/s-0031-1271676](https://doi.org/10.1055/s-0031-1271676)

Solheim TJ, Keller BG, Fountaine CJ. VO2 reserve vs. heart rate reserve
during moderate intensity treadmill exercise. Int J Exerc Sci.
2014;7(4):311-317.
[doi:10.70252/lmxo6754](https://doi.org/10.70252/lmxo6754)

Spurr GB, Prentice AM, Murgatroyd PR, Goldberg GR, Reina JC, Christman
NT. Energy expenditure from minute-by-minute heart-rate recording:
comparison with indirect calorimetry. Am J Clin Nutr.
1988;48(3):552-559.
[doi:10.1093/ajcn/48.3.552](https://doi.org/10.1093/ajcn/48.3.552)

Swain DP. Energy cost calculations for exercise prescription: an update.
Sports Med. 2000;30(1):17-22.
[doi:10.2165/00007256-200030010-00002](https://doi.org/10.2165/00007256-200030010-00002)

Teso M, Colosio AL, Loi M, Boone J, Pogliaghi S. Predicting heart rate
slow component dynamics: a model across exercise intensities, age, and
sex. Sports. 2025;13(2):45.
[doi:10.3390/sports13020045](https://doi.org/10.3390/sports13020045)

Zuccarelli L, Porcelli S, Rasica L, Marzorati M, Grassi B. Comparison
between slow components of HR and VO2 kinetics: functional significance.
Med Sci Sports Exerc. 2018;50(8):1649-1657.
[doi:10.1249/MSS.0000000000001612](https://doi.org/10.1249/MSS.0000000000001612)
