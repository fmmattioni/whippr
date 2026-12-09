# Response time, O2 deficit and recovery

The time constant says how fast V̇O₂ rises once phase II has started (see
[moderate
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-moderate.md)).
From the same fit, whippr also derives how long the whole response
takes, when it reaches a steady state, how much oxygen the body did not
take up at the start of exercise, and how much V̇O₂ rose per watt. It
also fits the fall of V̇O₂ in recovery, and measures the extra oxygen
taken up after exercise. This article says how each value is computed,
and when it can be trusted.

## The example

The example file holds three transitions from 20 W to a moderate work
rate, 6 minutes each, starting at 6, 18 and 30 minutes:

``` r

library(whippr)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)

## the colours of the whippr plots, which the figures of this article are drawn with
colours <- whippr_colours()

df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))

kinetics <- vo2_kinetics(
  df,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  ## the baselines of transitions 2 and 3 are the recovery from the bout before
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  verbose = FALSE
)

kinetics$model_summary[[1]]
#> # A tibble: 4 × 7
#>   term     estimate std_error statistic  p_value conf_low conf_high
#>   <chr>       <dbl>     <dbl>     <dbl>    <dbl>    <dbl>     <dbl>
#> 1 baseline   1029.      19.0      54.1  9.37e-26    989.     1068. 
#> 2 Amp        2047.      12.7     162.   3.77e-59   2021.     2072. 
#> 3 TD           13.3      1.40      9.46 7.32e-12     10.4      16.1
#> 4 tau          20.1      1.53     13.1  2.82e-16     17.0      23.1
kinetics$model_derived[[1]]
#> # A tibble: 3 × 3
#>   term                 estimate unit 
#>   <chr>                   <dbl> <chr>
#> 1 mean_response_time       33.3 s    
#> 2 time_to_steady_state     93.5 s    
#> 3 o2_deficit              996.  mL
```

`autoplot(type = "derived")` draws each value on the data, one panel
each; the sections below explain them. The gain needs
`protocol_work_rates` and the slow component a heavy or severe bout, so
this example has three panels (see [gain](#gain) and [heavy and severe
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-heavy.html#the-slow-component)
for the others):

``` r

autoplot(kinetics, type = "derived")
```

![](kinetics-derived_files/figure-html/derived-plot-1.png)![](kinetics-derived_files/figure-html/night-derived-plot-1.png)

## Mean response time

The model of phase II stays at the baseline until the time delay (TD),
then rises with the time constant (tau). `mean_response_time` is their
sum, TD + tau ([Bell et al. 2001](https://doi.org/10.1113/eph8602150)):
the time, from the onset of exercise, at which the model has covered 63%
of its rise. Here it is 33.3 s. It is one number for the speed of the
whole response, from the onset, where the time constant describes phase
II alone.

In general the mean response time is the area between the model and the
level it is heading to, divided by the rise. For one exponential that is
TD + tau. With three exponentials (`fit_model = "tri"`) phase I is part
of the model, and each phase counts by its share of the rise, as in the
simulated deficit [below](#o2-deficit); in recovery with two
exponentials, both count by their share of the fall.

There is a catch. In the model, V̇O₂ stays at the baseline through phase
I, but the measured V̇O₂ already rises then. So TD + tau of a phase II
fit can be longer than the time the measured response takes. [Whipp et
al. (1982)](https://doi.org/10.1152/jappl.1982.52.6.1506) fitted both
kinds of model to transitions from 0 to 100 W: one exponential with no
delay, fitted from the onset, had a time constant of 41.4 s; the phase
II fit gave 28.9 s plus 18.6 s of delay, 47.5 s. They suggested calling
the time constant of the model with no delay the mean response time.

With `fit_time_delay = FALSE`, whippr fits that model:

``` r

no_delay <- vo2_kinetics(
  df,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  fit_time_delay = FALSE,
  verbose = FALSE
)

no_delay$model_summary[[1]]
#> # A tibble: 3 × 7
#>   term     estimate std_error statistic  p_value conf_low conf_high
#>   <chr>       <dbl>     <dbl>     <dbl>    <dbl>    <dbl>     <dbl>
#> 1 baseline   1029.      19.0       54.1 9.37e-26    989.     1068. 
#> 2 Amp        2080.      23.2       89.6 2.88e-53   2033.     2127. 
#> 3 tau          32.6      1.76      18.5 6.69e-23     29.0      36.1
```

Its time constant, 32.6 s, is close to TD + tau of the phase II fit in
this test. But it does not follow the shape of the data: one exponential
from the onset cannot bend at the end of phase I, and the runs test of
[`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md)
finds the residuals on one side of the curve for long stretches (see
[checking a kinetics
analysis](https://fmmattioni.github.io/whippr/dev/articles/kinetics-checking.html#residuals)):

``` r

kinetics_checks(no_delay) |>
  filter(check == "Residuals")
#> 1 check: 0 passed, 0 notes, 1 warning
#> ⚠ Residuals  The residuals stay above or below the curve for long stretches: 16 stretches where random noise would give about 25 (p = 0.004). The curve misses part of the shape of the data. See `kinetics_diagnostics()`.
```

So `mean_response_time` comes from the phase II fit, and the model with
no delay is not a shortcut to it: fitted to simulated responses without
noise, up to 240 s, its time constant was 11% longer than the simulated
mean response time with a phase I of 25% of the rise, and 21% longer
without phase I.

[Whipp et al. (1982)](https://doi.org/10.1152/jappl.1982.52.6.1506) used
this model for moderate exercise, where V̇O₂ reaches a steady state. Fit
it over data that reach that steady state; the “Fit window” line of
[`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md)
says whether they do. The same model is the one [Gravelle et al.
(2012)](https://doi.org/10.1152/japplphysiol.00884.2011) used for heart
rate: give the heart rate column to `vo2_column` with
`fit_time_delay = FALSE`. The example file has no heart rate.

## Time to steady state

`time_to_steady_state` is when the model has covered 98.2% of its rise:
TD + 4 tau for one exponential, since after four time constants the
exponential has covered that much (see [what the time constant
means](https://fmmattioni.github.io/whippr/dev/articles/kinetics-moderate.html#what-the-time-constant-means)),
so [Bell et al. (2001)](https://doi.org/10.1113/eph8602150) fitted at
least that far, and [Keir et al.
(2014)](https://doi.org/10.1113/expphysiol.2014.080812) took the steady
state from that time on. It is a convention, not a measurement. Here it
is 94 s.

Take it from the phase II fit. With no time delay it is simply 4 tau
(130 s here), which counts phase I as if it were part of the
exponential. In heavy and severe exercise it is the time at which phase
II would settle; V̇O₂ itself keeps rising with the slow component.

## O₂ deficit

At the start of exercise the muscles need more energy at once, but V̇O₂
lags behind. The O₂ deficit is the oxygen that was not taken up during
that lag; it is covered by the breakdown of phosphocreatine, by
glycolysis that ends in lactate, and by the oxygen stored in the body
([Rossiter 2011](https://doi.org/10.1002/cphy.c090010)). In a picture,
it is the area between what the work needs, a step up at the onset, and
what V̇O₂ delivers. A simulated step from 20 to 100 W, where the response
without noise is known, shows it (the simulator is explained in [a V̇O₂
simulator for
teaching](https://fmmattioni.github.io/whippr/dev/articles/simulator.md)):

``` r

step <- simulate_vo2(duration = c(120, 300), work_rate = c(20, 100), seed = 1)
```

![](kinetics-derived_files/figure-html/deficit-plot-1.png)![](kinetics-derived_files/figure-html/night-deficit-plot-1.png)

The dashed lines close a rectangle with the amber step: as tall as the
rise and as wide as the mean response time. The green area has the same
size as that rectangle: the O₂ deficit is the rise times the mean
response time ([Poole and Jones
2012](https://doi.org/10.1002/cphy.c100072)). A faster response means a
smaller deficit for the same work. Here it is 800 mL/min × 35 s ÷ 60 =
467 mL. The simulated mean response time weighs each phase by its share
of the rise: 0.25 × 5 s for phase I, plus 0.75 × (20 + 25) s for phase
II, 35 s.

`o2_deficit` measures that area on the data: the level that phase II is
heading to, baseline + Amp, minus the data that were fitted (the bins,
or the breaths), from the onset to the end of the fit, added up by the
trapezoidal rule. The data hold phase I as it was measured, so no model
of phase I is needed. [Whipp et al.
(1982)](https://doi.org/10.1152/jappl.1982.52.6.1506) computed the
deficit as the rise times the time constant of the model with no delay,
fitted from the onset; on simulated responses without noise that product
came out 11 to 21% too large, the time constant being too long (see
[mean response time](#mean-response-time)). V̇O₂ is a rate, a volume of
oxygen per minute, and the deficit is a volume: a rate times a time. The
`unit` column of `model_derived` says which: with V̇O₂ in mL/min, the
deficit is in mL.

In the example it is 996 mL. The rise times TD + tau of the phase II fit
would give 1137 mL, 14% more: that model stays at the baseline through
phase I, while the data already rise.

whippr does not give the deficit for heavy and severe exercise. There
the slow component makes V̇O₂ rise above the level that the steady-state
requirement predicts, and the accumulated O₂ deficit computed from that
requirement became negative within 10 minutes of heavy exercise
([Özyener et al. 2003](https://doi.org/10.1007/s00421-003-0870-y)).
Above the lactate threshold the deficit cannot be computed from the rise
and the response time ([Rossiter
2011](https://doi.org/10.1002/cphy.c090010)).

## Gain

`gain` is the amplitude of phase II per watt of the step in work rate
([Murgatroyd et al.
2011](https://doi.org/10.1152/japplphysiol.01092.2010)): how many mL/min
of V̇O₂ each extra watt costs. It needs the two work rates, given with
`protocol_work_rates`. The example file does not hold the work rate, so
here are three simulated transitions from 20 to 100 W, for a simulated
participant whose gain is 10 mL/min per W:

``` r

simulated <- simulate_vo2(duration = rep(360, 6), work_rate = rep(c(20, 100), 3), seed = 1)

gain_fit <- vo2_kinetics(
  simulated,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  protocol_work_rates = c(20, 100),
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  verbose = FALSE
)

gain_fit$model_derived[[1]]
#> # A tibble: 4 × 3
#>   term                 estimate unit    
#>   <chr>                   <dbl> <chr>   
#> 1 mean_response_time      36.0  s       
#> 2 time_to_steady_state   105.   s       
#> 3 o2_deficit             430.   mL      
#> 4 gain                     9.87 mL/min/W
autoplot(gain_fit, type = "derived")
```

![](kinetics-derived_files/figure-html/gain-1.png)![](kinetics-derived_files/figure-html/night-gain-1.png)

The gain comes out at 9.9 mL/min per W, for a simulated 10. On the same
data `o2_deficit` is 430 mL, against the 467 mL of the simulated
response. Over 60 simulated tests of four transitions it was on average
0.4% below the simulated deficit, and 1.6% below without phase I.

For moderate cycling, [Özyener et
al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)
found 11.5 ± 0.8 mL/min per W in six men, and [Rossiter
(2011)](https://doi.org/10.1002/cphy.c090010) gives about 10 mL/min per
W below the lactate threshold. A gain far from these values is a reason
to check the work rates you gave. Above the threshold whippr also gives
`end_exercise_gain`, which includes the slow component (see [heavy and
severe
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-heavy.md)).

## Recovery

With `protocol_transient = "off"`, whippr fits the fall of V̇O₂ when
exercise stops. `protocol_onsets` are then the times at which exercise
stopped, and the “baseline” is the end of exercise. In the example the
first two bouts stopped at 12 and 24 minutes; the third one stopped at
the end of the file, so it has no recovery.

``` r

recovery <- vo2_kinetics(
  df,
  intensity_domain = "moderate",
  protocol_onsets = c(720, 1440),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  protocol_transient = "off",
  verbose = FALSE
)

recovery$model_summary[[1]]
#> # A tibble: 4 × 7
#>   term     estimate std_error statistic  p_value conf_low conf_high
#>   <chr>       <dbl>     <dbl>     <dbl>    <dbl>    <dbl>     <dbl>
#> 1 baseline  3052.       16.1     190.   3.03e-38  3019.      3085. 
#> 2 Amp      -2015.       17.9    -113.   2.68e-76 -2051.     -1980. 
#> 3 TD           9.28      3.05      3.05 3.33e- 3     3.20      15.4
#> 4 tau         31.9       3.36      9.48 7.27e-14    25.2       38.6
recovery$model_derived[[1]]
#> # A tibble: 3 × 3
#>   term                 estimate unit  
#>   <chr>                   <dbl> <chr> 
#> 1 mean_response_time       41.2 s     
#> 2 time_to_steady_state    137.  s     
#> 3 recovery_vo2           1037.  mL/min
autoplot(recovery)
```

![](kinetics-derived_files/figure-html/recovery-1.png)![](kinetics-derived_files/figure-html/night-recovery-1.png)

As at the onset, the first 20 s are left out of the fit, as [Özyener et
al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) did,
and the whole recovery is fitted. `recovery_vo2` is the level the fall
is heading to: 1037 mL/min, against a baseline of 1029 mL/min before
exercise. The fall, 2015 mL/min, matches the rise, 2047 mL/min.

In moderate exercise [Özyener et
al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)
found similar time constants at the onset and in recovery (33 ± 16 and
29 ± 6 s, in six men). In this participant they differ: 20.1 s (95%
interval 17.0 to 23.1 s) at the onset and 31.9 s (25.2 to 38.6 s) in
recovery, from two transitions only. Compare the two with their
intervals before you call a response asymmetric.

After heavy exercise [Özyener et
al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)
still needed only one exponential; after exercise above critical power
they needed two that start together, `fit_model = "bi"`. See [heavy and
severe
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-heavy.html#recovery).

## Excess oxygen after exercise

When exercise stops, V̇O₂ does not drop straight back to where it was
before. The oxygen taken up above that level during recovery is the
**excess post-exercise oxygen consumption**, or EPOC. It used to be
called the “oxygen debt”, from the idea that the extra oxygen pays back
the lactate made during exercise. [Gaesser and Brooks
(1984)](https://doi.org/10.1249/00005768-198401000-00008) judged that
explanation too simple: hormones, fatty acids, calcium and a raised body
temperature, perhaps the most important, all keep V̇O₂ up after exercise.
They proposed names such as EPOC, which describe what is measured
without implying a cause.

[`epoc()`](https://fmmattioni.github.io/whippr/dev/reference/epoc.md)
measures it as the area between V̇O₂ and a **baseline** that you give,
from the end of exercise to the end of the recording, with the breaths
joined by straight lines. Every breath counts, and stretches below the
baseline count against it, so the noise of the breaths cancels out. It
also fits one or two exponentials to the fall of V̇O₂, as [Özyener et
al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) did,
and gives the volume of oxygen under each.

In the example file, the first bout ended at 12 minutes and was followed
by 6 minutes at 20 W before the next one. The recovery was pedalling at
20 W, so the baseline must be V̇O₂ at 20 W too: here the mean of the 2
minutes before the first bout. It is a rate, in the unit of the file,
mL/min.

``` r

## the baseline: a rate, in mL/min
baseline_20w <- df |>
  filter(t > 240, t <= 360) |>
  summarise(vo2 = mean(VO2)) |>
  pull(vo2)
baseline_20w
#> [1] 1026.035

example_epoc <- epoc(df, exercise_end = 720, baseline_vo2 = baseline_20w, recovery_end = 1080)
#> EPOC: 1.20 L of O2 in 6.0 min of recovery, above a baseline of 1,026 mL/min (VO2 at the end of exercise: 3,057 mL/min).
autoplot(example_epoc)
```

![](kinetics-derived_files/figure-html/epoc-example-1.png)![](kinetics-derived_files/figure-html/night-epoc-example-1.png)

The message gives the answer with its units: an EPOC of 1.20 L, above a
baseline of 1,026 mL/min. One exponential describes the fall.

### Litres from mL/min: the units

The EPOC is in litres, while the baseline and V̇O₂ are in mL/min. That is
not a slip. They are two kinds of number:

- V̇O₂ is a **rate**: how much oxygen is taken up per minute. The
  baseline, the V̇O₂ at the end of exercise and the level the curve heads
  to are rates, in the unit of the file (mL/min here).
- The EPOC is a **volume**: how much oxygen was taken up in all. A rate
  kept up for some time gives a volume, as a speed kept up for some time
  gives a distance. V̇O₂ at 300 mL/min above the baseline for 10 minutes
  is 300 × 10 = 3000 mL of oxygen, or 3 L.

In the plot above, a rate is a height and a volume is an area: the
height (mL/min) times the width (min) leaves mL. You can do the sum
yourself, minute by minute. The code reads V̇O₂ at every second of the
recovery, takes its mean above the baseline in each minute, and
multiplies that rate by the 1 minute it lasted:

``` r

by_minute <- tibble(t = 720:1079) |>
  mutate(
    ## VO2 in the middle of each second, read off the lines between the breaths (mL/min)
    vo2 = approx(df$t, df$VO2, xout = t + 0.5)$y,
    minute = (t - 720) %/% 60 + 1
  ) |>
  group_by(minute) |>
  ## the mean rate above the baseline in each minute (mL/min)
  summarise(above_baseline = mean(vo2) - baseline_20w) |>
  ## a rate (mL/min) kept up for 1 minute is a volume (mL)
  mutate(oxygen = above_baseline * 1)

## the volumes of the six minutes, added up and turned from mL into L
sum(by_minute$oxygen) / 1000
#> [1] 1.199199
```

![](kinetics-derived_files/figure-html/epoc-by-minute-plot-1.png)![](kinetics-derived_files/figure-html/night-epoc-by-minute-plot-1.png)

The dots are the breaths, and each green bar is one minute, as tall as
the mean V̇O₂ above the baseline in that minute. In the first minute V̇O₂
was on average 1109 mL/min above the baseline, so that minute added 1109
mL. The later minutes add little, and the minutes in which V̇O₂ was below
the baseline count against the total. Together the six minutes give 1199
mL, the 1.20 L of
[`epoc()`](https://fmmattioni.github.io/whippr/dev/reference/epoc.md).
The O₂ deficit above is the same kind of sum, a rate times a time, at
the start of exercise.

[`epoc()`](https://fmmattioni.github.io/whippr/dev/reference/epoc.md)
gives every volume in litres, whatever the unit of the file, because
that is how studies report the EPOC. The rates stay in the unit of the
file. The `units` attribute of the result says which is which:

``` r

epoc_units <- attr(example_epoc, "units")
epoc_units
#>              epoc recovery_duration      baseline_vo2  end_exercise_vo2 
#>               "L"               "s"          "mL/min"          "mL/min" 
#>      recovery_vo2        time_delay    amplitude_fast          tau_fast 
#>          "mL/min"               "s"          "mL/min"               "s" 
#>       volume_fast    amplitude_slow          tau_slow       volume_slow 
#>               "L"          "mL/min"               "s"               "L"

## every number of the result beside its unit
example_units <- example_epoc |>
  select(all_of(names(epoc_units))) |>
  pivot_longer(everything(), names_to = "column", values_to = "value") |>
  mutate(unit = unname(epoc_units[column]))
```

| Column | Value | Unit | Kind of number | What it is |
|----|----|----|----|----|
| `epoc` | 1.20 | L | A volume of oxygen | The EPOC: the oxygen taken up above the baseline |
| `recovery_duration` | 360 | s | A time | The length of the recovery that was measured |
| `baseline_vo2` | 1,026 | mL/min | A rate | The baseline you gave |
| `end_exercise_vo2` | 3,057 | mL/min | A rate | V̇O₂ in the last 30 s of exercise |
| `recovery_vo2` | 1,009 | mL/min | A rate | The level the fitted curve heads to |
| `time_delay` | 6.5 | s | A time | The time delay of the fit |
| `amplitude_fast` | 2,048 | mL/min | A rate | The fall that the first exponential describes |
| `tau_fast` | 33.1 | s | A time | The time constant of the first exponential |
| `volume_fast` | 1.35 | L | A volume of oxygen | The oxygen under the first exponential |

The three columns of a second exponential (`amplitude_slow`, `tau_slow`,
`volume_slow`) are left out of the table: they are empty here, because
one exponential was enough.

The volume under the exponential (`volume_fast`) is a rate times a time
as well: its amplitude (mL/min) times the sum of the time delay and the
time constant (s), divided by 60 to turn the seconds into minutes and by
1000 to turn mL into L. Here that is 2048 × (6.5 + 33.1) ÷ 60 ÷ 1000 =
1.35 L. It is not the same number as the EPOC: the EPOC comes from the
breaths and is measured down to your baseline, and this volume comes
from the fitted curve and is measured down to the level the curve heads
to (see
[`?epoc`](https://fmmattioni.github.io/whippr/dev/reference/epoc.md)).

### It grows with intensity

The same 10-minute bout at a moderate and at a heavy work rate, followed
by 20 minutes at 20 W, for the default simulated participant (gas
exchange threshold at 150 W):

``` r

bouts <- tibble(work_rate = c(100, 200)) |>
  mutate(data = map(work_rate, \(w) {
    simulate_vo2(duration = c(360, 600, 1200), work_rate = c(20, w, 20), seed = 1)
  }))

## the simulated VO2 of pedalling at 20 W: the baseline, a rate in mL/min
simulation <- attr(bouts$data[[1]], "simulation")
baseline_sim <- simulation$unloaded + simulation$gain * 20

bouts <- bouts |>
  mutate(result = map(data, \(x) epoc(x, exercise_end = 960, baseline_vo2 = baseline_sim, verbose = FALSE)))

compared <- bouts |>
  select(work_rate, result) |>
  unnest(result) |>
  select(work_rate, epoc, model, tau_fast, volume_fast, tau_slow, volume_slow)

autoplot(bouts$result[[2]])
```

![](kinetics-derived_files/figure-html/epoc-simulated-1.png)![](kinetics-derived_files/figure-html/night-epoc-simulated-1.png)

[TABLE]

The heavy bout leaves an EPOC 3.2 times as large as the moderate one
(1.59 against 0.49 L), and its fall needs two exponentials: the F test
of one against two (see [checking a kinetics
analysis](https://fmmattioni.github.io/whippr/dev/articles/kinetics-checking.html#slow-component))
keeps the second only when it is clearly better. Here the simulator and
the studies part ways. [Özyener et
al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)
found one exponential enough after moderate and heavy cycling, and
needed two only after cycling above critical power, with a first time
constant of 29 to 42 s at every intensity and a second of 460 and 539 s.
The simulator lets the slow component fall with its own time constant of
170 s, so it needs two exponentials after this heavy bout, and its
recovery is shorter than a measured one would be.

Read the two components with care. The second exponential has a time
constant of 253 s, where the simulator used 170 s: a small slow
component in noisy breaths is hard to pin down, as at the onset of heavy
exercise (see [heavy and severe
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-heavy.html#two-or-three-exponentials)).
And the volume of each component is measured down to the level the
fitted curve heads to, `recovery_vo2` (745 mL/min here), not down to the
baseline you gave (752 mL/min). The fit put that level below the
baseline, so the two volumes add up to 1.84 L, more than the 1.59 L of
EPOC, as the label of the plot says. Report the EPOC, which comes from
the breaths, and take the split between the components as rough.

Across studies, the EPOC grows with intensity along a curve, and with
duration more along a straight line ([Børsheim and Bahr
2003](https://doi.org/10.2165/00007256-200333140-00002)). It stays small
all the same: even after exercise that raised V̇O₂ for hours, it was 6 to
15% of the net oxygen cost of the exercise ([LaForgia et
al. 2006](https://doi.org/10.1080/02640410600552064)).

### The baseline you give

The EPOC is a difference, so it is only as good as the baseline. Studies
define it in different ways ([Børsheim and Bahr
2003](https://doi.org/10.2165/00007256-200333140-00002)):

- The most careful is a **control day**: the same hours at rest without
  exercise, so that the time of day cancels out ([Bahr and Sejersted
  1991](https://doi.org/10.1016/0026-0495(91)90012-l); [LaForgia et al.
  2006](https://doi.org/10.1080/02640410600552064)).
- A **single resting value** measured before exercise is the usual
  shortcut. It matters little for an EPOC that is over within 30 minutes
  ([LaForgia et al. 2006](https://doi.org/10.1080/02640410600552064)).
  But the value can be raised when the test is anticipated, which makes
  the EPOC too small ([Børsheim and Bahr
  2003](https://doi.org/10.2165/00007256-200333140-00002)).
- Measure baseline and recovery in the same position: resting V̇O₂ is
  lower lying down than seated ([Børsheim and Bahr
  2003](https://doi.org/10.2165/00007256-200333140-00002)). Similarly, a
  recovery spent pedalling at 20 W, as [Özyener et
  al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)
  did, needs the V̇O₂ of pedalling at 20 W as its baseline, as above.

A small error in the baseline adds up over a long recovery, because the
error is a rate too. The heavy bout again, with a baseline 50 mL/min too
low or too high:

``` r

heavy <- bouts$data[[2]]

baseline_error <- tibble(error = c(-50, 0, 50)) |>
  mutate(epoc = map_dbl(error, \(e) {
    epoc(heavy, exercise_end = 960, baseline_vo2 = baseline_sim + e, verbose = FALSE)$epoc
  }))
```

| Error in the baseline (mL/min) | Baseline given (mL/min) | EPOC (L) |
|--------------------------------|-------------------------|----------|
| −50                            | 702                     | 2.59     |
| 0                              | 752                     | 1.59     |
| +50                            | 802                     | 0.59     |

Over 20 minutes, 50 mL/min adds up to 50 × 20 = 1000 mL: a litre either
way, 63% of the 1.59 L measured with the right baseline.

### How long to record

Until V̇O₂ is back at the baseline. In [Özyener et al.
(2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) that
took a few minutes after moderate cycling and up to about 20 minutes
after heavy and severe cycling. After long, hard exercise a slow part
lasts hours: after 80 minutes at 29, 50 and 75% of V̇O_(2max), V̇O₂ stayed
above a control day for 0.3, 3.3 and 10.5 hours, and the EPOC was 1.3,
5.7 and 30.1 L (six young men; [Bahr and Sejersted
1991](https://doi.org/10.1016/0026-0495(91)). A recording that stops
early misses part of the EPOC, and
[`epoc()`](https://fmmattioni.github.io/whippr/dev/reference/epoc.md)
says so when V̇O₂ was still above the baseline in the last minute of the
data. The heavy bout, cut 2 minutes into the recovery:

``` r

short <- epoc(heavy, exercise_end = 960, baseline_vo2 = baseline_sim, recovery_end = 960 + 120)
#> EPOC: 1.29 L of O2 in 2.0 min of recovery, above a baseline of 752 mL/min (VO2 at the end of exercise: 2,751 mL/min).
#> VO2 was still above the baseline in the last minute of the data: the EPOC is larger than measured (LaForgia et al., 2006).
```

Two minutes catch 81% of the EPOC that 20 minutes measured (1.29 of 1.59
L). [`?epoc`](https://fmmattioni.github.io/whippr/dev/reference/epoc.md)
has the details of the area, the exponentials and the message.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Mean response time | Say how it was computed: TD + tau of the phase II fit, or tau of a fit with no delay, which is longer. | The two differed by 6 s in [Whipp et al. (1982)](https://doi.org/10.1152/jappl.1982.52.6.1506), 47.5 against 41.4 s. | Single study, n = 6 |
| O₂ deficit | Report it for moderate exercise only; whippr measures the area between the level and the data. | The area between what the work needs and V̇O₂ ([Whipp et al. 1982](https://doi.org/10.1152/jappl.1982.52.6.1506)); negative above the threshold ([Özyener et al. 2003](https://doi.org/10.1007/s00421-003-0870-y)). | Single studies, n = 6 and 10 |
| Time to steady state | Report it as a convention: 98% of the rise, TD + 4 tau for one exponential. | Four time constants cover 98% of the rise ([Bell et al. 2001](https://doi.org/10.1113/eph8602150); [Keir et al. 2014](https://doi.org/10.1113/expphysiol.2014.080812)). | None found |
| Gain | Give `protocol_work_rates`, and check values far from about 10 to 11.5 mL/min per W in moderate cycling. | 11.5 ± 0.8 mL/min per W ([Özyener et al. 2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)); about 10 ([Rossiter 2011](https://doi.org/10.1002/cphy.c090010)). | Single study, n = 6; review |
| Recovery | Leave out the first 20 s; one exponential after moderate and heavy exercise, two above critical power. | [Özyener et al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) | Single study, n = 6 |
| On against off | Compare the two time constants with their intervals. | Similar at the onset and in recovery of moderate exercise, on average ([Özyener et al. 2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)). | Single study, n = 6 |
| EPOC units | Report the EPOC as a volume, in litres, with the baseline it was measured from, a rate in mL/min or L/min. | Studies report the EPOC in litres: 1.3 to 30.1 L in [Bahr and Sejersted (1991)](https://doi.org/10.1016/0026-0495(91)90012-l). | Convention |
| EPOC baseline | Use a control day for long recoveries; a resting value measured in the same position and activity for short ones. | A control day accounts for the time of day; a single pre-exercise value suffices for recoveries under 30 min ([LaForgia et al. 2006](https://doi.org/10.1080/02640410600552064)); anticipation raises a pre-exercise value ([Børsheim and Bahr 2003](https://doi.org/10.2165/00007256-200333140-00002)). | Reviews |
| EPOC duration | Record until V̇O₂ is back at the baseline: minutes after moderate exercise, about 20 min after heavy, hours after long hard exercise. | [Özyener et al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x); 0.3 to 10.5 h after 80 min at 29 to 75% of V̇O_(2max) ([Bahr and Sejersted 1991](https://doi.org/10.1016/0026-0495(91)90012-l)). | Single studies, n = 6 and 6 |
| EPOC size | Do not expect much: it is a small part of the oxygen cost of exercise. | 6 to 15% of the net oxygen cost ([LaForgia et al. 2006](https://doi.org/10.1080/02640410600552064)); grows with intensity along a curve and with duration ([Børsheim and Bahr 2003](https://doi.org/10.2165/00007256-200333140-00002)). | Reviews |

## References

Bahr R, Sejersted OM. Effect of intensity of exercise on excess
postexercise O₂ consumption. Metabolism. 1991;40(8):836-841.
[doi:10.1016/0026-0495(91)90012-l](https://doi.org/10.1016/0026-0495(91)90012-l)

Bell C, Paterson DH, Kowalchuk JM, Padilla J, Cunningham DA. A
comparison of modelling techniques used to characterise oxygen uptake
kinetics during the on-transient of exercise. Exp Physiol.
2001;86(5):667-676.
[doi:10.1113/eph8602150](https://doi.org/10.1113/eph8602150)

Børsheim E, Bahr R. Effect of exercise intensity, duration and mode on
post-exercise oxygen consumption. Sports Med. 2003;33(14):1037-1060.
[doi:10.2165/00007256-200333140-00002](https://doi.org/10.2165/00007256-200333140-00002)

Gaesser GA, Brooks GA. Metabolic bases of excess post-exercise oxygen
consumption: a review. Med Sci Sports Exerc. 1984;16(1):29-43.
[doi:10.1249/00005768-198401000-00008](https://doi.org/10.1249/00005768-198401000-00008)

Gravelle BMR, Murias JM, Spencer MD, Paterson DH, Kowalchuk JM.
Adjustments of pulmonary O₂ uptake and muscle deoxygenation during ramp
incremental exercise and constant-load moderate-intensity exercise in
young and older adults. J Appl Physiol. 2012;113(9):1466-1475.
[doi:10.1152/japplphysiol.00884.2011](https://doi.org/10.1152/japplphysiol.00884.2011)

Keir DA, Murias JM, Paterson DH, Kowalchuk JM. Breath-by-breath
pulmonary O₂ uptake kinetics: effect of data processing on confidence in
estimating model parameters. Exp Physiol. 2014;99(11):1511-1522.
[doi:10.1113/expphysiol.2014.080812](https://doi.org/10.1113/expphysiol.2014.080812)

LaForgia J, Withers RT, Gore CJ. Effects of exercise intensity and
duration on the excess post-exercise oxygen consumption. J Sports Sci.
2006;24(12):1247-1264.
[doi:10.1080/02640410600552064](https://doi.org/10.1080/02640410600552064)

Murgatroyd SR, Ferguson C, Ward SA, Whipp BJ, Rossiter HB. Pulmonary O₂
uptake kinetics as a determinant of high-intensity exercise tolerance in
humans. J Appl Physiol. 2011;110(6):1598-1606.
[doi:10.1152/japplphysiol.01092.2010](https://doi.org/10.1152/japplphysiol.01092.2010)

Özyener F, Rossiter HB, Ward SA, Whipp BJ. Influence of exercise
intensity on the on- and off-transient kinetics of pulmonary oxygen
uptake in humans. J Physiol. 2001;533(3):891-902.
[doi:10.1111/j.1469-7793.2001.t01-1-00891.x](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)

Özyener F, Rossiter HB, Ward SA, Whipp BJ. Negative accumulated oxygen
deficit during heavy and very heavy intensity cycle ergometry in humans.
Eur J Appl Physiol. 2003;90(1-2):185-190.
[doi:10.1007/s00421-003-0870-y](https://doi.org/10.1007/s00421-003-0870-y)

Poole DC, Jones AM. Oxygen uptake kinetics. Compr Physiol.
2012;2(2):933-996.
[doi:10.1002/cphy.c100072](https://doi.org/10.1002/cphy.c100072)

Rossiter HB. Exercise: kinetic considerations for gas exchange. Compr
Physiol. 2011;1(1):203-244.
[doi:10.1002/cphy.c090010](https://doi.org/10.1002/cphy.c090010)

Whipp BJ, Ward SA, Lamarra N, Davis JA, Wasserman K. Parameters of
ventilatory and gas exchange dynamics during exercise. J Appl Physiol.
1982;52(6):1506-1513.
[doi:10.1152/jappl.1982.52.6.1506](https://doi.org/10.1152/jappl.1982.52.6.1506)
