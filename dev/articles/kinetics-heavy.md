# Heavy and severe exercise

In the moderate domain, V̇O₂ rises for a minute or two and then stays
level (see [moderate
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-moderate.md)).
Above the lactate threshold it does not settle after its first rise: it
keeps climbing for minutes. This extra rise is the **slow component**.
One exponential fitted to the whole response then gives a time constant
that describes neither part. This article shows how whippr fits heavy
and severe transitions, what it reports about the slow component, and
how to read those numbers.

## The intensity domains

Exercise physiologists group constant work rates into **domains**:
ranges of work rate in which V̇O₂ and blood lactate follow the same
pattern over time ([Burnley and Jones
2007](https://doi.org/10.1080/17461390701456148); [Rossiter
2011](https://doi.org/10.1002/cphy.c090010)). Two boundaries split them.
The **lactate threshold** is the work rate above which lactate starts to
build up in the blood; the gas exchange threshold of a ramp test is its
estimate from breathing. **Critical power** is the highest work rate at
which V̇O₂ and lactate can still level off. Each boundary is a narrow
transition, not a single watt: a threshold is an estimate of where that
transition lies.

| Domain | Boundaries | V̇O₂ response |
|----|----|----|
| Moderate | Below the lactate threshold | Phase I, phase II, then a steady state within about 3 minutes |
| Heavy | Between the lactate threshold and critical power | A slow component after phase II; a steady state, delayed by 10 to 20 minutes, at a higher V̇O₂ |
| Severe | Above critical power | A slow component that does not stop: V̇O₂ rises to V̇O_(2max) if exercise goes on |

The boundaries and responses are those of Table I in [Burnley and Jones
(2007)](https://doi.org/10.1080/17461390701456148). The names differ
between papers. [Rossiter (2011)](https://doi.org/10.1002/cphy.c090010)
calls the work rates above critical power “very heavy”, and keeps
“severe” for work rates so high that V̇O_(2max) is reached before a slow
component can develop; [Özyener et al.
(2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) use the
same four names. whippr uses the names of the table up to severe:
`intensity_domain = "severe"` means above critical power.

The simulator shows the three responses side by side. Its default
participant has a gas exchange threshold at 150 W, a critical power at
220 W and a V̇O_(2max) of 3500 mL/min (see
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)).
After 3 minutes at 20 W come 15 minutes of cycling at 100 W (moderate),
190 W (heavy) or 260 W (severe):

``` r

library(whippr)
library(dplyr)
library(purrr)
library(tidyr)
library(ggplot2)

## the colours of the whippr plots, which the figures of this article are drawn with
colours <- whippr_colours()

domains <- tibble(
  domain = c("Moderate", "Heavy", "Severe"),
  load = c(100, 190, 260)
) |>
  mutate(breaths = map(load, \(load) {
    simulate_vo2(duration = c(180, 900), work_rate = c(20, load), seed = 1)
  })) |>
  unnest(breaths) |>
  mutate(minute = (t - 180) / 60)

## how long each bout lasted, in minutes
domains |>
  group_by(domain) |>
  summarise(minutes = max(minute))
#> # A tibble: 3 × 2
#>   domain   minutes
#>   <chr>      <dbl>
#> 1 Heavy      15.0 
#> 2 Moderate   15.0 
#> 3 Severe      8.33
```

![](kinetics-heavy_files/figure-html/domains-plot-1.png)![](kinetics-heavy_files/figure-html/night-domains-plot-1.png)

Look at where each curve ends. The dashed amber line is what the
**gain** of the moderate domain predicts: the rise of V̇O₂ per watt, 10
mL/min per W in the simulator. In the moderate domain V̇O₂ settles on
that line within about 2 minutes. In the heavy domain it settles too,
but only after about 14 minutes and 166 mL/min above the line: the slow
component. In the severe domain it does not settle: it climbs until it
reaches V̇O_(2max), after 4.7 minutes here, and exhaustion follows soon
after ([Burnley and Jones
2007](https://doi.org/10.1080/17461390701456148)). The severe bout was
given 15 minutes like the others, and the simulation ended it after 8.3
minutes: above critical power only a fixed amount of work can be done,
and the bout ends when it is spent (see
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.html#exhaustion)).

The simulator is a simple model of these patterns. Measured slow
components vary a lot between participants, and they grow with the work
rate: at the end of bouts of up to 15 minutes, [Özyener et al.
(2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) found
224 ± 142 mL/min in heavy exercise and 413 ± 291 mL/min in very heavy
exercise (mean ± standard deviation, six men).

### Which domain is a work rate in?

Not from a percentage of V̇O_(2max). The lactate threshold, critical
power and V̇O_(2max) relate to each other differently from one athlete to
the next, so the same percentage of V̇O_(2max) falls in different
domains. Rossiter ([2011](https://doi.org/10.1002/cphy.c090010), Fig. 3)
shows two participants cycling at 215 W, 85% of V̇O_(2max) for both: one
stopped after about 10 minutes, the other finished 30 minutes in a
steady state. [Burnley and Jones
(2007)](https://doi.org/10.1080/17461390701456148) make the same point
for 70% of V̇O_(2max).

Place the work rate against the athlete’s own boundaries instead: the
lactate threshold (or the gas exchange threshold of a ramp test) for
moderate against heavy, critical power for heavy against severe. If you
take the threshold from a ramp test, remember that V̇O₂ lags behind the
ramp ([Whipp et al. 1981](https://doi.org/10.1152/jappl.1981.50.1.217)),
so the work rate at the threshold during the ramp is higher than the
constant work rate that gives the same V̇O₂: see [ramp response time and
constant work
rates](https://fmmattioni.github.io/whippr/dev/articles/ramp-mrt.md).
whippr does not find the domain for you: you give it with
`intensity_domain`.

## A heavy test

There is no heavy test among the example files, so this article
simulates one: two 6-minute bouts at 200 W from 20 W, for the same
default participant. `drift = 0` leaves out the slow drift of long
exercise, which would otherwise lift the second bout, an hour later, a
little above the first (see [the
simulator](https://fmmattioni.github.io/whippr/dev/articles/simulator.html#how-long-each-domain-lasts)).

``` r

heavy <- simulate_vo2(
  duration = c(300, 360, 3600, 360, 600),
  work_rate = c(20, 200, 20, 200, 20),
  drift = 0,
  seed = 2
)
onsets <- c(300, 4260)
```

![](kinetics-heavy_files/figure-html/heavy-test-1.png)![](kinetics-heavy_files/figure-html/night-heavy-test-1.png)

The blue line is the simulated response without noise, which the breaths
of both bouts scatter around. The dashed amber line is what phases I and
II alone would do: rise and then stay level. The two lines part after
150 s. The shaded gap between them is the slow component, and it is
still growing when the bout ends.

The numbers behind the figure: 25% of the rise comes in phase I, with a
time constant of 5 s, and the rest in phase II, with a time delay of 20
s and a time constant of 25 s. The gain is 10 mL/min per W, so the two
phases head to a rise of 10 × 180 = 1800 mL/min. Above the threshold of
150 W, V̇O₂ rises by 14.2 mL/min per W in the simulator once the slow
component is complete (its `heavy_gain`), instead of 10. The slow
component makes up the difference. It starts 150 s after the onset and
grows, with a time constant of 170 s, towards (14.2 − 10) × (200 − 150)
= 210 mL/min: 4.2 mL/min more for each of the 50 W above the threshold.
That delay and time constant are close to the means that [Özyener et al.
(2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) found
for heavy exercise (154 and 170 s). The breath-to-breath noise is
Gaussian and independent from breath to breath, as [Lamarra et al.
(1987)](https://doi.org/10.1152/jappl.1987.62.5.2003) found it to be,
with a standard deviation of 70 mL/min.

A heavy bout changes the response to the next one. In 9 men, after 10
minutes of rest, the amplitude of phase II rose from 2.42 to 2.53 L/min
and the slow component fell from 0.44 to 0.21 L/min, while the time
constant did not change. The slow component was back to normal after 45
minutes, and the amplitude of phase II after 60 ([Burnley et al.
2006](https://doi.org/10.1152/japplphysiol.00475.2006), Table 1). So in
the lab, leave at least 60 minutes between heavy bouts, as this protocol
does. The simulator itself does not model this priming effect: a second
bout after 10 minutes would look the same as the first (see [what the
model leaves
out](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.html#what-the-model-leaves-out)).

## Phase II on its own

With `intensity_domain = "heavy"`, whippr fits one exponential to phase
II alone, and takes the slow component as what V̇O₂ adds above the level
phase II is heading to ([Rossiter et al.
2002](https://doi.org/10.1113/jphysiol.2001.012910); [Murgatroyd et al.
2011](https://doi.org/10.1152/japplphysiol.01092.2010)).
`protocol_work_rates` adds the gain, and `vo2max` the values relative to
V̇O_(2max):

``` r

fit <- vo2_kinetics(
  heavy,
  intensity_domain = "heavy",
  protocol_onsets = onsets,
  protocol_baseline_length = 300,
  protocol_transition_length = 360,
  protocol_work_rates = c(20, 200),
  vo2max = 3500
)
#> Outliers found (local band of 3 standard deviations):
#>   1 in transition 1
#>   2 in transition 2
#> Phase II was fitted up to 178 s. See `autoplot()` with `type = "window"`.

fit$model_summary[[1]]
#> # A tibble: 4 × 7
#>   term     estimate std_error statistic  p_value conf_low conf_high
#>   <chr>       <dbl>     <dbl>     <dbl>    <dbl>    <dbl>     <dbl>
#> 1 baseline    739.      5.31      139.  3.72e-35    728.      750. 
#> 2 Amp        1820.      8.05      226.  1.25e-48   1804.     1837. 
#> 3 TD           11.7     0.754      15.5 1.32e-15     10.2      13.3
#> 4 tau          25.9     0.939      27.6 2.31e-22     24.0      27.8
autoplot(fit)
```

![](kinetics-heavy_files/figure-html/heavy-fit-1.png)![](kinetics-heavy_files/figure-html/night-heavy-fit-1.png)

The solid curve is the fit, drawn over the data that were fitted, up to
178 s; the dashed line carries on at the level phase II is heading to.
The dots that climb above it at the end are the slow component, which
the plot marks in amber.

The time constant is 25.9 s, known to within 1.9 s either way (95%
interval 24.0 to 27.8 s); the simulated one is 25 s. Fitted to the whole
6 minutes, the same exponential gives 34.0 s: the slow component pulls
the curve along, and the time constant no longer describes phase II.

### Where phase II ends

The slow component appears 1 to 3 minutes after the onset ([Rossiter
2011](https://doi.org/10.1002/cphy.c090010)), at a time that varies
between participants ([Murgatroyd et
al. 2011](https://doi.org/10.1152/japplphysiol.01092.2010)), so the end
of the fit must be found in each analysis. [Rossiter et al.
(2002)](https://doi.org/10.1113/jphysiol.2001.012910) started with a
window that ended 60 s into exercise and lengthened it until the fit
departed from the data. [Murgatroyd et
al. (2011)](https://doi.org/10.1152/japplphysiol.01092.2010) listed four
signs that the window has reached the slow component: the time constant
and amplitude rise and the time delay falls; the falling confidence
interval of the time constant levels off; the scatter around the fit
rises; and the residuals (the data minus the curve) are no longer even
around zero. Both judged these by eye.

whippr turns this into numbers. It fits every window from 60 s on, and
plots three things against where the window ends: the time constant, the
half-width of its confidence interval, and the mean squared residual
(how far the data sit from the curve, on average).

``` r

autoplot(fit, type = "window")
```

![](kinetics-heavy_files/figure-html/heavy-window-1.png)![](kinetics-heavy_files/figure-html/night-heavy-window-1.png)

The end of phase II comes from the top panel. Read it in four steps.

1.  **The points.** Each dot is the time constant of one fit. The first
    fit ends 63 s after the onset, the next one 5 s later, and so on up
    to the whole 6 minutes. For the shortest windows the dots jump
    about: a minute of data says little about τ. Then they stay level,
    while the window holds phase II only. Then they climb, as the window
    reaches further into the slow component.
2.  **The level line.** As long as the window holds only phase II, every
    window should give the same τ. So the first green line is level. It
    sits at the mean of the dots it covers, 25.7 s here.
3.  **The rising line.** Once the slow component is inside the window,
    each longer window gives a longer τ. The second green line is a
    straight line that starts where the level line stops and follows the
    climbing dots.
4.  **Where they meet.** The point where the level line turns into the
    rising line is the end of phase II: the green dot, here at 178 s.
    The dashed line marks it in all three panels, and the fit of phase
    II above used the data up to there.

How does whippr know where the two lines should meet? It tries every
window as the place of the bend. For each try it draws the two lines and
measures how far the dots are from them. Three of these tries:

![](kinetics-heavy_files/figure-html/bend-1.png)![](kinetics-heavy_files/figure-html/night-bend-1.png)

In each small panel, the red bars are the distances from the dots to the
two lines. The **misfit** written in the panel is the sum of their
squares, as in any least-squares fit: the smaller, the closer the lines
are to the dots. With the bend too early, the rising line has to pass
through dots that are still level, and misses them. With the bend too
late, the level line has to pass through dots that already climb. In
between, both lines lie on their dots. The lower panel shows the misfit
of every place that was tried. whippr takes the lowest one: 178 s.

Two things follow from this.

The end is not known to the second. The curve of the misfit is flat near
its lowest point: a bend anywhere from 153 to 203 s fits nearly as well
(a misfit within a quarter of the lowest).

A rise has to be large enough to count. If the rising line ends less
than 15% above the level line, whippr decides that there is no slow
component and fits the whole transition. Here it ends at 34.2 s, 33%
above the level, so a slow component was found. This rule, the two lines
and the 15%, is whippr’s own, since the papers give no numbers. The two
lower panels of the plot rise as well once the window reaches the slow
component, as [Murgatroyd et
al. (2011)](https://doi.org/10.1152/japplphysiol.01092.2010) described.

Do not expect the bend to sit exactly where the slow component starts.
In the simulation it starts at 150 s, but from nothing, and it grows
slowly, so the panels show it only later: the time constant creeps up,
and the mean squared residual rises clearly only once the slow component
stands out from the noise. What matters is not to fit far into it. Here
τ is 25.5 s for the window that ends at 150 s, 25.9 s at the end whippr
chose, and 26.8 s for a window that ends at 200 s, against 34.0 s for
the whole 6 minutes.

Treat the end it finds as a first guess. To see how well the rule does,
repeat the test with other random breaths: the same simulated
participant, 40 times, where we know the slow component starts at 150 s.

``` r

repeats <- tibble(seed = 1:40) |>
  mutate(end = map_dbl(seed, \(seed) {
    simulate_vo2(
      duration = c(300, 360, 3600, 360, 600),
      work_rate = c(20, 200, 20, 200, 20),
      drift = 0,
      seed = seed
    ) |>
      vo2_kinetics(
        intensity_domain = "heavy",
        protocol_onsets = onsets,
        protocol_baseline_length = 300,
        protocol_transition_length = 360,
        verbose = FALSE
      ) |>
      attr("kinetics") |>
      pluck("fit_end")
  }))

summary(repeats$end)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>    83.0   133.0   168.0   158.1   188.0   223.0
```

The end varied from 83 to 223 s, and it came before 120 s in 9 of the 40
tests. The time constants of short windows are noisy, and a chance dip
among them can put the bend too early. So always look at this plot, and
if you read it differently, give the end yourself with
`fit_transition_length` (in seconds).

### The slow component

``` r

fit$model_derived[[1]]
#> # A tibble: 9 × 3
#>   term                           estimate unit    
#>   <chr>                             <dbl> <chr>   
#> 1 mean_response_time                37.6  s       
#> 2 time_to_steady_state             115.   s       
#> 3 gain                              10.1  mL/min/W
#> 4 end_exercise_vo2                2690.   mL/min  
#> 5 slow_component                   131.   mL/min  
#> 6 slow_component_percent             6.70 %       
#> 7 end_exercise_gain                 10.8  mL/min/W
#> 8 slow_component_reserve_percent    13.9  %       
#> 9 end_exercise_percent_max          76.8  %
```

`autoplot(type = "derived")` draws them on the data:

``` r

autoplot(fit, type = "derived")
```

![](kinetics-heavy_files/figure-html/heavy-derived-plot-1.png)![](kinetics-heavy_files/figure-html/night-heavy-derived-plot-1.png)

- `end_exercise_vo2` is the mean of the last 30 s, as in [Rossiter et
  al. (2002)](https://doi.org/10.1113/jphysiol.2001.012910).
- `slow_component` is how far that is above the level phase II is
  heading to (baseline plus amplitude): here 131 mL/min, against 142
  mL/min in the simulated data over the same 30 s. [Murgatroyd et
  al. (2011)](https://doi.org/10.1152/japplphysiol.01092.2010) used the
  same difference with the peak V̇O₂ of bouts to exhaustion.
- `slow_component_percent` is the slow component as a share of the whole
  response, from baseline to the end of exercise. [Özyener et
  al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)
  and [Rossiter et al.
  (2002)](https://doi.org/10.1113/jphysiol.2001.012910) expressed it
  relative to the amplitude of phase II instead: here 7.2%, from
  `slow_component / Amp`. Say which one you report.
- `gain` is the amplitude of phase II per watt, and `end_exercise_gain`
  the whole rise per watt. Below the lactate threshold the gain of
  cycling is about 10 mL/min per W; the slow component raises the total
  to as much as about 14.5 ([Rossiter
  2011](https://doi.org/10.1002/cphy.c090010)). [Özyener et al.
  (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) found
  11.0 for phase II and 12.6 in total for heavy exercise.
- With `vo2max`, `slow_component_reserve_percent` gives the slow
  component as a share of the room left between the level phase II is
  heading to and V̇O_(2max) ([Keir et al.
  2016](https://doi.org/10.1152/japplphysiol.00249.2016)), and
  `end_exercise_percent_max` the V̇O₂ at the end of exercise as a
  percentage of V̇O_(2max).
- `mean_response_time` and `time_to_steady_state` come from the phase II
  fit, so they describe phase II only. At 115 s phase II has settled,
  but V̇O₂ itself goes on rising after that, with the slow component (see
  [response time, O₂ deficit and
  recovery](https://fmmattioni.github.io/whippr/dev/articles/kinetics-derived.md)).

The `unit` column gives the unit of each value: the unit of V̇O₂ in the
file, mL/min here, mL/min/W for the gains, and % for the shares.

The slow component depends on how long the bout lasted, so report the
bout length with it. In this simulation it is still rising at 6 minutes,
on its way to 210 mL/min; [Özyener et al.
(2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) reported
224 mL/min at the end of 15-minute bouts.

## Two or three exponentials

The slow component can also be fitted as a second exponential with its
own time delay ([Barstow and Molé
1991](https://doi.org/10.1152/jappl.1991.71.6.2099); [Özyener et al.
2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)), over the
whole transition. With `fit_model = "tri"` phase I gets an exponential
of its own as well, which starts at the onset and stops where phase II
starts ([Barstow et
al. 1996](https://doi.org/10.1152/jappl.1996.81.4.1642)). The
two-exponential model is:

``` r

bi <- vo2_kinetics(
  heavy,
  intensity_domain = "heavy",
  protocol_onsets = onsets,
  protocol_baseline_length = 300,
  protocol_transition_length = 360,
  protocol_work_rates = c(20, 200),
  fit_model = "bi",
  verbose = FALSE
)

bi$model_summary[[1]]
#> # A tibble: 7 × 7
#>   term     estimate std_error statistic  p_value conf_low conf_high
#>   <chr>       <dbl>     <dbl>     <dbl>    <dbl>    <dbl>     <dbl>
#> 1 baseline    739.      5.31     139.   3.72e-35   728.       750. 
#> 2 Amp        1812.     10.0      181.   3.98e-86  1792.      1832. 
#> 3 TD           12.0     0.781     15.4  7.83e-23    10.4       13.6
#> 4 tau          25.3     1.02      24.7  8.29e-34    23.3       27.4
#> 5 Amp_sc      173.     40.7        4.25 7.35e- 5    91.5      254. 
#> 6 TD_sc       153.     12.9       11.9  1.19e-17   127.       179. 
#> 7 tau_sc      114.     58.6        1.94 5.63e- 2    -3.17     231.
bi$model_derived[[1]]
#> # A tibble: 9 × 3
#>   term                   estimate unit    
#>   <chr>                     <dbl> <chr>   
#> 1 mean_response_time        37.3  s       
#> 2 time_to_steady_state     113.   s       
#> 3 gain                      10.1  mL/min/W
#> 4 end_exercise_vo2        2690.   mL/min  
#> 5 slow_component           139.   mL/min  
#> 6 slow_component_percent     7.11 %       
#> 7 end_exercise_gain         10.8  mL/min/W
#> 8 primary_amplitude       1812.   mL/min  
#> 9 slow_component_model     144.   mL/min
autoplot(bi)
```

![](kinetics-heavy_files/figure-html/models-1.png)![](kinetics-heavy_files/figure-html/night-models-1.png)

The simulator has a phase I, so the three-exponential model has
something to find:

``` r

tri <- vo2_kinetics(
  heavy,
  intensity_domain = "heavy",
  protocol_onsets = onsets,
  protocol_baseline_length = 300,
  protocol_transition_length = 360,
  protocol_work_rates = c(20, 200),
  fit_model = "tri",
  verbose = FALSE
)

tri$model_summary[[1]]
#> # A tibble: 9 × 7
#>   term     estimate std_error statistic  p_value conf_low conf_high
#>   <chr>       <dbl>     <dbl>     <dbl>    <dbl>    <dbl>     <dbl>
#> 1 baseline   739.       5.31     139.   3.72e-35   728.      750.  
#> 2 Amp_p1     438.      21.6       20.2  1.66e-29   395.      481.  
#> 3 tau_p1       3.42     0.680      5.03 4.15e- 6     2.07      4.78
#> 4 Amp       1376.      22.8       60.3  4.19e-58  1331.     1422.  
#> 5 TD          19.0      0.682     27.8  1.89e-37    17.6      20.3 
#> 6 tau         25.3      1.01      25.0  1.05e-34    23.3      27.4 
#> 7 Amp_sc     173.      40.6        4.26 6.74e- 5    92.1     254.  
#> 8 TD_sc      153.      12.8       12.0  5.01e-18   128.      178.  
#> 9 tau_sc     115.      58.5        1.96 5.46e- 2    -2.33    232.
```

In `model_derived`, `primary_amplitude` is the rise that phase II is
heading to: the amplitude of phase II, and with three exponentials the
rise of phase I as well. `slow_component` is measured from the data as
with one exponential, and `slow_component_model` is what the second
exponential adds by the end of exercise.

| Model | Phase II time constant, s (95% interval) | Slow component at the end, mL/min |
|----|----|----|
| One exponential, phase II alone | 25.9 (24.0 to 27.8) | 131 |
| Two exponentials | 25.3 (23.3 to 27.4) | 144 |
| Three exponentials | 25.3 (23.3 to 27.4) | 144 |
| Simulated | 25 | 142 |

All three models give a time constant close to the simulated 25 s, and a
slow component at the end of exercise (131, 144 and 144 mL/min) near the
simulated 142 mL/min. The parameters of the slow component itself are
another matter: the second exponential has an amplitude of 173 mL/min
(95% interval 91 to 254) and a time constant of 114 s (-3 to 231), where
the simulator used 210 mL/min and 170 s. Intervals that wide say that
the data hardly pin these values down: the one of the time constant even
reaches below zero, which no time constant can be. In 6 minutes the slow
component is still rising, so the data cannot tell a large, slow
exponential from a smaller, faster one. Its value at the end of exercise
(`slow_component_model`) is well defined; its amplitude (`Amp_sc`) and
time constant (`tau_sc`) are not. The same holds for phase I in the
three-exponential model: it lasts about one time constant, so [Bell et
al. (2001)](https://doi.org/10.1113/eph8602150) suggest reporting only
its duration and amplitude. Here its amplitude is 438 mL/min (95%
interval 395 to 481), for a simulated 450 mL/min, and its time constant
3.4 s (2.1 to 4.8), for a simulated 5 s.

## Severe exercise

whippr analyses `intensity_domain = "severe"` as it does heavy exercise;
what differs is how the result reads. Above critical power the slow
component does not stop, and V̇O₂ rises towards V̇O_(2max) ([Burnley and
Jones 2007](https://doi.org/10.1080/17461390701456148)). The same
simulated participant, in two 6-minute bouts at 240 W, a little above
the critical power of 220 W:

``` r

severe_test <- simulate_vo2(
  duration = c(300, 360, 3600, 360, 600),
  work_rate = c(20, 240, 20, 240, 20),
  seed = 3
)

severe <- vo2_kinetics(
  severe_test,
  intensity_domain = "severe",
  protocol_onsets = onsets,
  protocol_baseline_length = 300,
  protocol_transition_length = 360,
  protocol_work_rates = c(20, 240),
  vo2max = 3500,
  verbose = FALSE
)

autoplot(severe)
```

![](kinetics-heavy_files/figure-html/severe-1.png)![](kinetics-heavy_files/figure-html/night-severe-1.png)

``` r

severe$model_derived[[1]]
#> # A tibble: 9 × 3
#>   term                           estimate unit    
#>   <chr>                             <dbl> <chr>   
#> 1 mean_response_time                 39.4 s       
#> 2 time_to_steady_state              125.  s       
#> 3 gain                               10.4 mL/min/W
#> 4 end_exercise_vo2                 3409.  mL/min  
#> 5 slow_component                    366.  mL/min  
#> 6 slow_component_percent             13.9 %       
#> 7 end_exercise_gain                  12.0 mL/min/W
#> 8 slow_component_reserve_percent     80.1 %       
#> 9 end_exercise_percent_max           97.4 %
kinetics_checks(severe)
#> 8 checks: 7 passed, 0 notes, 1 warning
#> ✔ Transitions         2 transitions.
#> ✔ Time constant       28.7 s, known to within 2.9 s either way (95% interval 25.8 to 31.6 s).
#> ✔ Bins                The 5-s bins are longer than the 2.6 s between breaths, so bins do not repeat the same breath.
#> ⚠ Residuals           The residuals stay above or below the curve for long stretches: 14 stretches where random noise would give about 21 (p = 0.009). The curve misses part of the shape of the data. See `kinetics_diagnostics()`.
#> ✔ Slow component      A slow component was found.
#> ✔ Starts              The fit was started from 3 different first guesses and all reached the same curve.
#> ✔ Single transitions  The transitions are alike: none has another baseline, a drifting baseline, another time constant, or much more noise than the others.
#> ✔ Prior exercise      At least 60 min from the end of each transition to the next.
```

The dots climb well above the dashed line, the level phase II was
heading to, and keep climbing to the end of the bout: the slow component
of severe exercise does not level off. Each bout stops after 6 minutes,
before exhaustion: at 240 W the simulated participant could go on for
about 17 minutes (see
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.html#exhaustion)).
At the end of the 6 minutes V̇O₂ is at 97% of V̇O_(2max), and the slow
component has used 80% of the room between the phase II level and
V̇O_(2max).

The time constant needs a second look. Here the slow component rises
fast and steadily, so the time constants of the windows bend upwards
gradually, and the rule puts the end of phase II at 223 s, after the
slow component has started (150 s in the simulation). The fit then
reaches into the slow component: the time constant is 28.7 s against the
simulated 25 s, and the residuals check warns. With the end given with
`fit_transition_length` at 150 s, it is 24.1 s. In real data you do not
know where the slow component starts: look at
`autoplot(severe, type = "window")` and the residuals of
[`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md),
and choose the end where the time constant starts to leave its level.

``` r

autoplot(severe, type = "window")
```

![](kinetics-heavy_files/figure-html/severe-window-1.png)![](kinetics-heavy_files/figure-html/night-severe-window-1.png)

## Check the analysis

[`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md)
runs as many checks in these domains as in the moderate domain, but not
the same ones:

``` r

kinetics_checks(fit)
#> 8 checks: 8 passed, 0 notes, 0 warnings
#> ✔ Transitions         2 transitions.
#> ✔ Time constant       25.9 s, known to within 1.9 s either way (95% interval 24.0 to 27.8 s).
#> ✔ Bins                The 5-s bins are longer than the 2.8 s between breaths, so bins do not repeat the same breath.
#> ✔ Residuals           The residuals cross the curve about as often as random noise would: 18 stretches above or below it, about 17 expected (p = 0.640). The curve follows the shape of the data.
#> ✔ Slow component      A slow component was found.
#> ✔ Starts              The fit was started from 3 different first guesses and all reached the same curve.
#> ✔ Single transitions  The transitions are alike: none has another baseline, a drifting baseline, another time constant, or much more noise than the others.
#> ✔ Prior exercise      At least 60 min from the end of each transition to the next.
```

There are 8 checks, and the moderate domain has 8 too. Three lines
differ:

- **Fit window** is not there. In the moderate domain it asks whether
  the fit reaches the steady state. Here the fit ends where phase II
  ends, on purpose.
- **Slow component** asks another question. In the moderate domain it
  tests whether a second exponential describes the transition better
  than one (an F test), which would suggest a work rate above the
  moderate domain. Here it says whether a slow component was found at
  all: none suggests a moderate work rate. One was found in this test.
- **Prior exercise** is new. It says whether each bout started at least
  60 minutes after the end of the one before ([Burnley et
  al. 2006](https://doi.org/10.1152/japplphysiol.00475.2006)). It passes
  here, because the second bout starts 60 minutes after the first ends.

See [checking a kinetics
analysis](https://fmmattioni.github.io/whippr/dev/articles/kinetics-checking.md)
for what each line means.

## Recovery

With `protocol_transient = "off"`, `protocol_onsets` are the times at
which exercise stopped, and whippr fits the fall of V̇O₂, leaving out the
first 20 s as [Özyener et al.
(2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) did.
They found one exponential enough for the recovery from moderate and
heavy exercise, and two exponentials that start together needed after
exercise above critical power (`fit_model = "bi"`):

``` r

recovery <- vo2_kinetics(
  heavy,
  intensity_domain = "heavy",
  protocol_onsets = onsets + 360,
  protocol_baseline_length = 120,
  protocol_transition_length = 600,
  protocol_transient = "off",
  verbose = FALSE
)

recovery$model_summary[[1]]
#> # A tibble: 4 × 7
#>   term     estimate std_error statistic   p_value conf_low conf_high
#>   <chr>       <dbl>     <dbl>     <dbl>     <dbl>    <dbl>     <dbl>
#> 1 baseline   2675.      6.32      423.  5.39e- 48  2662.      2688. 
#> 2 Amp       -1899.      3.90     -487.  1.34e-189 -1907.     -1892. 
#> 3 TD           11.6     0.891      13.0 4.00e- 24     9.79      13.3
#> 4 tau          29.5     0.981      30.1 8.45e- 56    27.6       31.5
```

In recovery the rows read the other way round. `baseline` is V̇O₂ at the
end of exercise, the mean of the last `fit_baseline_length` seconds
before the stop (120 s by default), and `Amp` is negative because V̇O₂
falls: here from 2675 mL/min by 1899 mL/min. The recovery time constant
is 29.5 s. In the simulator every part of the response falls from the
end of exercise: phase I within seconds, phase II with its time constant
of 25 s after the 20-s delay, and the slow component with its own 170 s.
The fit leaves out the first 20 s, when phase I is over, and one
exponential blends the other two, so its time constant is a little
longer than 25 s. [Response time, O₂ deficit and
recovery](https://fmmattioni.github.io/whippr/dev/articles/kinetics-derived.md)
has more on the recovery, the oxygen taken up after exercise, and the
other values whippr derives from a fit.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Domain | Set the work rate from the athlete’s lactate threshold and critical power, not from a percentage of V̇O_(2max). | At the same 85% of V̇O_(2max), one participant stopped at 10 min and another held a steady state for 30 min ([Rossiter 2011](https://doi.org/10.1002/cphy.c090010)). | Review |
| Model | Fit phase II on its own; the slow component is the end-exercise V̇O₂ above the phase II level. | A window lengthened until the fit departs from the data isolates phase II ([Rossiter et al. 2002](https://doi.org/10.1113/jphysiol.2001.012910); [Murgatroyd et al. 2011](https://doi.org/10.1152/japplphysiol.01092.2010)). | Single studies, n = 9 and 14 |
| End of phase II | Look at the window plot and the residuals; give `fit_transition_length` if you read it differently. | The published criteria are judged by eye ([Rossiter et al. 2002](https://doi.org/10.1113/jphysiol.2001.012910); [Murgatroyd et al. 2011](https://doi.org/10.1152/japplphysiol.01092.2010)); the automatic rule is whippr’s, and in simulated tests it put the end too early in some heavy tests and too late in a severe one. | Simulation (this article) |
| Slow component | Report it with the bout length, and say whether it is relative to the whole response or to phase II. | Expressed relative to phase II in [Özyener et al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) and [Rossiter et al. (2002)](https://doi.org/10.1113/jphysiol.2001.012910); it grows with time and with the work rate. | Single studies, n = 6 |
| Repeats | Leave at least 60 min between heavy bouts, or test on different days. | Prior heavy exercise changed the next response after 10 to 45 min of rest, not after 60 min ([Burnley et al. 2006](https://doi.org/10.1152/japplphysiol.00475.2006)). | Single study, n = 9 |
| Second exponential | Report the slow component at the end of exercise, not its amplitude or time constant, unless the bout is long. | In 6 min the slow component is still rising, so its own parameters are poorly defined. | Simulation (this article) |
| Recovery | One exponential after heavy exercise; two that start together above critical power. | [Özyener et al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) | Single study, n = 6 |

## References

Barstow TJ, Jones AM, Nguyen PH, Casaburi R. Influence of muscle fiber
type and pedal frequency on oxygen uptake kinetics of heavy exercise. J
Appl Physiol. 1996;81(4):1642-1650.
[doi:10.1152/jappl.1996.81.4.1642](https://doi.org/10.1152/jappl.1996.81.4.1642)

Barstow TJ, Molé PA. Linear and nonlinear characteristics of oxygen
uptake kinetics during heavy exercise. J Appl Physiol.
1991;71(6):2099-2106.
[doi:10.1152/jappl.1991.71.6.2099](https://doi.org/10.1152/jappl.1991.71.6.2099)

Bell C, Paterson DH, Kowalchuk JM, Padilla J, Cunningham DA. A
comparison of modelling techniques used to characterise oxygen uptake
kinetics during the on-transient of exercise. Exp Physiol.
2001;86(5):667-676.
[doi:10.1113/eph8602150](https://doi.org/10.1113/eph8602150)

Burnley M, Doust JH, Jones AM. Time required for the restoration of
normal heavy exercise V̇O₂ kinetics following prior heavy exercise. J
Appl Physiol. 2006;101(5):1320-1327.
[doi:10.1152/japplphysiol.00475.2006](https://doi.org/10.1152/japplphysiol.00475.2006)

Burnley M, Jones AM. Oxygen uptake kinetics as a determinant of sports
performance. Eur J Sport Sci. 2007;7(2):63-79.
[doi:10.1080/17461390701456148](https://doi.org/10.1080/17461390701456148)

Keir DA, Copithorne DB, Hodgson MD, Pogliaghi S, Rice CL, Kowalchuk JM.
The slow component of pulmonary O₂ uptake accompanies peripheral muscle
fatigue during high-intensity exercise. J Appl Physiol.
2016;121(2):493-502.
[doi:10.1152/japplphysiol.00249.2016](https://doi.org/10.1152/japplphysiol.00249.2016)

Lamarra N, Whipp BJ, Ward SA, Wasserman K. Effect of interbreath
fluctuations on characterizing exercise gas exchange kinetics. J Appl
Physiol. 1987;62(5):2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)

Murgatroyd SR, Ferguson C, Ward SA, Whipp BJ, Rossiter HB. Pulmonary O₂
uptake kinetics as a determinant of high-intensity exercise tolerance in
humans. J Appl Physiol. 2011;110(6):1598-1606.
[doi:10.1152/japplphysiol.01092.2010](https://doi.org/10.1152/japplphysiol.01092.2010)

Özyener F, Rossiter HB, Ward SA, Whipp BJ. Influence of exercise
intensity on the on- and off-transient kinetics of pulmonary oxygen
uptake in humans. J Physiol. 2001;533(3):891-902.
[doi:10.1111/j.1469-7793.2001.t01-1-00891.x](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)

Rossiter HB. Exercise: kinetic considerations for gas exchange. Compr
Physiol. 2011;1(1):203-244.
[doi:10.1002/cphy.c090010](https://doi.org/10.1002/cphy.c090010)

Rossiter HB, Ward SA, Kowalchuk JM, Howe FA, Griffiths JR, Whipp BJ.
Dynamic asymmetry of phosphocreatine concentration and O₂ uptake between
the on- and off-transients of moderate- and high-intensity exercise in
humans. J Physiol. 2002;541(3):991-1002.
[doi:10.1113/jphysiol.2001.012910](https://doi.org/10.1113/jphysiol.2001.012910)

Whipp BJ, Davis JA, Torres F, Wasserman K. A test to determine
parameters of aerobic function during exercise. J Appl Physiol.
1981;50(1):217-221.
[doi:10.1152/jappl.1981.50.1.217](https://doi.org/10.1152/jappl.1981.50.1.217)
