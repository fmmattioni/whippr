# Moderate exercise, and how sure we are

When exercise steps from an easy work rate to a harder one, the muscles
need more energy at once. Oxygen uptake (V̇O₂) does not jump to the new
level: it rises over a minute or two. Until it gets there, the oxygen
that is missing, the O₂ deficit, is covered by the breakdown of
phosphocreatine, by glycolysis that ends in lactate, and by the oxygen
stored in the body ([Rossiter
2011](https://doi.org/10.1002/cphy.c090010)). The faster V̇O₂ rises, the
smaller the deficit and the smaller the disturbance inside the muscle.
Elite cyclists and marathon runners reach the new level within 30 to 40
s; older adults and patients with heart or lung disease may need several
minutes ([Poole and Jones 2012](https://doi.org/10.1002/cphy.c100072)).
How fast V̇O₂ responds is called its **kinetics**.

This article is about the **moderate domain**: work rates below the gas
exchange threshold, the breathing-based estimate of the lactate
threshold, where V̇O₂ settles at a steady level. Above it, V̇O₂ behaves
differently (see [heavy and severe
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-heavy.md)).
The article explains the shape of the response, shows how
[`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
measures its speed, which choices change the result, and how sure you
can be of the number you report.

## What happens when the work rate steps up

The clearest way to see the response is a simulation, because there the
response without noise is known.
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
makes breath-by-breath data for any protocol (see [a V̇O₂ simulator for
teaching](https://fmmattioni.github.io/whippr/dev/articles/simulator.md)).
Here it simulates 2 minutes at 20 W and then 5 minutes at 100 W on a
cycle ergometer, for its default participant, a fit young adult of 70
kg:

``` r

library(whippr)
library(dplyr)
library(ggplot2)

## the colours of the whippr plots, which the figures of this article are drawn with
colours <- whippr_colours()

step <- simulate_vo2(duration = c(120, 300), work_rate = c(20, 100), seed = 1)
step
#> # Data status: raw data
#> # Time column: t
#> # A tibble: 125 × 4
#>        t work_rate   VO2 VO2_noise_free
#>    <dbl>     <dbl> <dbl>          <dbl>
#>  1   3.9        20   754           752.
#>  2   7.9        20   700           752.
#>  3  12.3        20   766           752.
#>  4  17.3        20   626           752.
#>  5  21.1        20   855           752.
#>  6  26.1        20   763           752.
#>  7  31.1        20   904           752.
#>  8  35.7        20   786           752.
#>  9  40.2        20   703           752.
#> 10  43.7        20   795           752.
#> # ℹ 115 more rows
```

Each row is a breath. `VO2` is what a metabolic cart would measure;
`VO2_noise_free` is the response the breaths scatter around, which a
real test never shows you.

![](kinetics-moderate_files/figure-html/anatomy-1.png)![](kinetics-moderate_files/figure-html/night-anatomy-1.png)

[Whipp et al. (1982)](https://doi.org/10.1152/jappl.1982.52.6.1506)
described the response in three phases. They studied six participants,
each of whom repeated a step to 100 W eight times.

- The **baseline** is V̇O₂ before the step: here 752 mL/min, pedalling at
  20 W.
- **Phase I** covers the first seconds (about 20 in their data). The
  heart pumps more blood through the lungs at once, so more oxygen is
  taken up at the mouth, before the blood coming back from the working
  muscles has reached the lungs ([Whipp et
  al. 1982](https://doi.org/10.1152/jappl.1982.52.6.1506); [Poole and
  Jones 2012](https://doi.org/10.1002/cphy.c100072)). In the simulator
  phase I lasts 20 s and brings 25% of the rise, most of it in the first
  10 s. In steps from unloaded pedalling, phase I gave 19% of the rise
  in the data of Whipp et al., and 25 and 28% in the work of [Benson et
  al. (2013](https://doi.org/10.1152/japplphysiol.00184.2013),
  [2017)](https://doi.org/10.1152/japplphysiol.00988.2016). One
  exponential does not describe phase I, so the fit below leaves the
  first 20 s of the data out.
- **Phase II** is an exponential rise that reflects the oxygen uptake of
  the muscles, seen at the mouth with a delay. In the simulator it
  starts at the end of phase I, 20 s after the onset, and brings the
  other 75% of the rise.
- The **steady state**, or phase III, is where V̇O₂ levels off at the new
  requirement. The **amplitude** is the size of the rise, from the
  baseline to the steady state: 800 mL/min here.

## What the time constant means

The speed of phase II is described by its **time constant**, τ (the
Greek letter tau). It is the time phase II takes to cover 63% of its
rise. After a second τ, V̇O₂ has covered 63% of what was left, 86% of the
whole rise; after three, 95%; after four, 98% ([Poole and Jones
2012](https://doi.org/10.1002/cphy.c100072)):

![](kinetics-moderate_files/figure-html/tau-1.png)![](kinetics-moderate_files/figure-html/night-tau-1.png)

The rise is fast at first and slows down as V̇O₂ nears the steady state,
because its speed is in proportion to the distance still to go. So a
single number, τ, describes the whole curve: a smaller τ means a faster
response. After four time constants the rise is practically over, which
is why whippr reports TD + 4τ, the time delay of the fit (see [the
model](#the-model)) plus four time constants, as the time to steady
state. In healthy young adults cycling, τ is usually 20 to 30 s; across
groups and conditions it ranges from about 10 s to more than 100 s
([Poole and Jones 2012](https://doi.org/10.1002/cphy.c100072)).

## The model

Phase II is described by one exponential with a time delay:

\dot{V}O_2(t) = baseline + Amp \cdot \left(1 - e^{-(t - TD)/\tau}\right)

where `t` is the time from the onset, and V̇O₂ stays at the baseline
until `t` reaches `TD`. `TD` is where the fitted curve leaves the
baseline. It is not the end of phase I, and it can be short, or even
negative (see [why the time delay can be short, or
negative](#why-the-time-delay-can-be-short-or-negative)). In the output
of whippr:

- `baseline` is V̇O₂ before the step. whippr does not fit it: it is the
  mean of the last `fit_baseline_length` seconds before the onset (120 s
  by default). Its row in the output gives that mean with its standard
  error and interval, like the fitted rows.
- `Amp` is the amplitude, the rise that phase II is heading to.
- `TD` is the time delay.
- `tau` is the time constant.

One exponential does not describe phase I, so phase I is left out of the
fit. Each row of the output also has a `statistic` and a `p_value`. They
test whether the value differs from zero, which is never in doubt here,
so they can be ignored; the estimate and its interval (`conf_low` to
`conf_high`) are what matter.

## Fit the example

The example file holds real data: three transitions from 20 W to a
moderate work rate, starting 6, 18 and 30 minutes into the file. Each
lasts 6 minutes, and the baseline of the next one starts right after it,
so the second and third baselines begin with the recovery from the bout
before. An exponential describes that recovery better than a flat line
when the outliers are looked for (see
[cleaning](https://fmmattioni.github.io/whippr/dev/articles/cleaning.md)).

``` r

df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))

kinetics <- vo2_kinetics(
  df,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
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
autoplot(kinetics)
```

![](kinetics-moderate_files/figure-html/kinetics-1.png)![](kinetics-moderate_files/figure-html/night-kinetics-1.png)

Each dot is the average of the three transitions over 5 seconds; the
solid curve is the fit, and the dashed parts are the curve outside the
data that were fitted. Look at the dots of the first 15 s: V̇O₂ is
already 515 mL/min above the baseline, 25% of the whole rise, while the
curve is still flat. That is phase I, and it is why the fit starts at 20
s.

The time constant is 20.1 s, known to within 3.1 s either way: its 95%
confidence interval goes from 17.0 to 23.1 s. The next sections say what
this interval means. The values derived from the parameters, such as the
mean response time and the O₂ deficit, are in `model_derived`; they are
described in [response time, O₂ deficit and
recovery](https://fmmattioni.github.io/whippr/dev/articles/kinetics-derived.md).
Each comes with its unit: the O₂ deficit is a volume, in mL when V̇O₂ is
in mL/min.

``` r

kinetics$model_derived[[1]]
#> # A tibble: 3 × 3
#>   term                 estimate unit 
#>   <chr>                   <dbl> <chr>
#> 1 mean_response_time       33.3 s    
#> 2 time_to_steady_state     93.5 s    
#> 3 o2_deficit              996.  mL
```

## The steps inside

[`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
runs three functions, which you can also call one by one:

1.  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
    splits the data into transitions, counts the time from each onset
    and flags the outliers.
2.  [`process_data()`](https://fmmattioni.github.io/whippr/dev/reference/process_data.md)
    removes the outliers and puts the transitions together: each one is
    interpolated to every second (a value is filled in for each second
    between the breaths), the transitions are averaged second by second
    (an **ensemble average**), and the average is cut into bins of
    `fit_bin_average` seconds.
3.  [`perform_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md)
    fits the model, which
    [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
    draws.

``` r

by_steps <- df |>
  detect_outliers(
    test_type = "kinetics",
    protocol_onsets = c(360, 1080, 1800),
    protocol_baseline_length = 360,
    protocol_transition_length = 360,
    cleaning_baseline_fit = c("linear", "exponential", "exponential"),
    verbose = FALSE
  ) |>
  process_data(fit_bin_average = 5) |>
  perform_kinetics(intensity_domain = "moderate", verbose = FALSE)

all.equal(by_steps$model_summary[[1]], kinetics$model_summary[[1]])
#> [1] TRUE
```

Calling the steps yourself is useful to look at the data between them,
or to refit the same processed data with other settings, as below.

## Transitions in several files

Repeated transitions are often recorded in several files: one file per
transition, or one per visit. Read each file with
[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
and give them to
[`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
together, as a list. Each file keeps its own clock, so `protocol_onsets`
are given per file.

The example file can show this. The code below cuts it into three
pieces, one transition each, and restarts the clock of each piece at
zero, as three separate recordings would have it:

``` r

files <- list(
  df |> filter(t < 720),
  df |> filter(t >= 720, t < 1440) |> mutate(t = t - 720),
  df |> filter(t >= 1440) |> mutate(t = t - 1440)
)

from_files <- vo2_kinetics(
  files,
  intensity_domain = "moderate",
  ## one onset per file: each transition starts 360 s into its own file
  protocol_onsets = c(360, 360, 360),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  verbose = FALSE
)

all.equal(from_files$model_summary[[1]], kinetics$model_summary[[1]])
#> [1] TRUE
```

The transitions are numbered across the files, in the order of the list,
and from there the analysis is the same as for one file: the result is
identical here.
[`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)
says which file each transition came from:

``` r

kinetics_transitions(from_files) |>
  select(transition, file, onset, breaths, outliers, tau)
#> # A tibble: 3 × 6
#>   transition  file onset breaths outliers   tau
#>        <int> <int> <dbl>   <int>    <int> <dbl>
#> 1          1     1   360     237        2  21.8
#> 2          2     2   360     268        2  18.9
#> 3          3     3   360     249        2  19.5
```

With your own recordings, read the files first. A file that holds more
than one transition gets a vector of onsets, inside a list:

``` r

library(purrr)

visits <- map(c("visit_1.xlsx", "visit_2.xlsx", "visit_3.xlsx"), read_data)

## one transition in each file
vo2_kinetics(visits, protocol_onsets = c(360, 360, 400), ...)

## two transitions in the first file, one in each of the others
vo2_kinetics(visits, protocol_onsets = list(c(360, 1080), 360, 400), ...)
```

Three things to know. Only the columns that every file has are kept.
What the first file says about the participant is used for all of them.
And whippr does not know how much time passed between two files, so the
checks that need it, such as the rest between two heavy bouts, look
within each file only (see
[`?vo2_kinetics`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)).
Transitions from different visits are averaged like those of one visit,
so check that they are alike before you trust the average: [checking a
kinetics
analysis](https://fmmattioni.github.io/whippr/dev/articles/kinetics-checking.html#one-transition-against-the-others)
shows how.

## Does the fit find the simulated values?

A fit always returns numbers, even wrong ones. To see whether they are
right, fit data where the answer is known: three simulated transitions
from 20 to 100 W, with the timing of the example file.

``` r

simulated <- simulate_vo2(duration = rep(360, 6), work_rate = rep(c(20, 100), 3), seed = 1)

simulated_fit <- vo2_kinetics(
  simulated,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  verbose = FALSE
)

## what the simulator used, beside what the fit found
simulation <- attr(simulated, "simulation")
found <- simulated_fit$model_summary[[1]] |>
  select(term, estimate, conf_low, conf_high) |>
  mutate(
    simulated = c(
      simulation$unloaded + simulation$gain * 20,
      simulation$gain * (100 - 20),
      simulation$time_delay,
      simulation$tau
    ),
    .after = term
  )
```

|                                           | Simulated | Fitted | 95% interval   |
|-------------------------------------------|-----------|--------|----------------|
| Baseline (mL/min)                         | 752.3     | 751.6  | 737.3 to 766.0 |
| Amplitude (mL/min)                        | 800       | 789.9  | 777.8 to 802.0 |
| Time delay (s); simulated: end of phase I | 20        | 13.2   | 9.8 to 16.5    |
| Time constant (s)                         | 25        | 22.9   | 19.1 to 26.7   |

The simulated time constant is 25 s, and the fit gives 22.9 s (19.1 to
26.7 s): close to the simulated value, but not exactly, because the
breaths scatter.

The time delay is another matter. The fit gives 13.2 s (9.8 to 16.5 s),
well short of the end of phase I, 20 s after the onset, where phase II
starts in the simulation. The fitted curve starts from the baseline, but
when phase II starts, phase I has already lifted V̇O₂ by 25% of the rise.
To pass through those data the curve has to start earlier, by −τ × ln(1
− 0.25) = 7.2 s, at about 12.8 s ([Rossiter
2011](https://doi.org/10.1002/cphy.c090010); [Francescato and Cettolo
2021](https://doi.org/10.1152/japplphysiol.00154.2021)). So the TD of a
fit is where its curve leaves the baseline, not the end of phase I.

### Why the time delay can be short, or negative

A fitted time delay of a few seconds, or even below zero, often
surprises students. It is not an error. The time delay of the fit is not
a time that the body measures: it is where the fitted curve, followed
back in time, meets the baseline. It is not the length of phase I
([Benson et al. 2013](https://doi.org/10.1152/japplphysiol.00184.2013)),
and it is not the time the blood takes from the muscles to the lungs:
[Rossiter (2011)](https://doi.org/10.1002/cphy.c090010) says that a time
delay found this way has no physiological equivalent. It comes before
the real end of phase I, by an amount that depends on both phases.

That amount grows with τ. [Francescato and Cettolo
(2021)](https://doi.org/10.1152/japplphysiol.00154.2021) write it as the
end of phase I minus τ × ln(1 + rise of phase I ÷ rise of phase II), the
same formula as above in another form. A slow curve rises gently. To
climb from the baseline to the level that phase I has already reached,
it needs more time, so it has to leave the baseline earlier. When τ is
long enough, it leaves the baseline before the onset of exercise, and
the time delay is negative. The code below fits four simulated steps
without noise. They have the same phase I and four time constants. A
slow response needs a longer fit, so the fit ends at 420 s instead of
240 s:

``` r

slow_taus <- c(25, 40, 60, 80)
slow_fits <- lapply(slow_taus, \(x) {
  simulate_vo2(duration = c(360, 420), work_rate = c(20, 100), tau = x, noise = 0, seed = 1) |>
    vo2_kinetics(
      intensity_domain = "moderate",
      protocol_onsets = 360,
      protocol_baseline_length = 360,
      protocol_transition_length = 420,
      fit_transition_length = 420,
      verbose = FALSE
    )
})
```

![](kinetics-moderate_files/figure-html/slow-steps-plot-1.png)![](kinetics-moderate_files/figure-html/night-slow-steps-plot-1.png)

The four steps differ only in τ. Their time delays fall from 12.5 s with
a τ of 25 s to −3.5 s with a τ of 80 s, each within 1 s of the formula.
With the phase I of the simulator, which ends at 20 s and brings 25% of
the rise, the time delay falls below zero once τ is longer than about 70
s.

Real data agree. [Murias et
al. (2011)](https://doi.org/10.1007/s00421-011-1937-9) left out the
first 20 s and put 37 young men into four groups by their τ. The groups
with a τ of 16, 25, 35 and 55 s had time delays of 16, 11, 7 and 1 s, on
average. The formula, with the phase I of the simulator, gives 15, 13,
10, 4 s for the same time constants: close, although the phase I of each
man was not known. In the slowest group the time delays had a mean of 1
s and a standard deviation of 12 s, which is only possible if some of
them were below zero. In the real data of 25 adults, [Francescato and
Cettolo (2021)](https://doi.org/10.1152/japplphysiol.00154.2021) found a
negative time delay in 209 of 1,525 fits, made with 0 to 60 s left out
at the start. Over the range of phase I and phase II that they
simulated, the formula gives time delays from −50 to 34 s.

The time delay and τ also pull against each other. When the fit starts
earlier and takes in part of phase I, τ gets longer and the time delay
shorter, but their sum barely moves ([Francescato and Cettolo
2021](https://doi.org/10.1152/japplphysiol.00154.2021),
[2024](https://doi.org/10.1113/EP091146)). That sum, TD + τ, is the mean
response time in `model_derived`. The example file shows it. Fitted from
the onset, it gives a time delay of −0.4 s and a τ of 33.0 s; fitted
from 20 s, a time delay of 13.3 s and a τ of 20.1 s. The sums are 32.6
and 33.3 s. So a short or negative time delay can also mean that part of
phase I is still in the fit (see [where the fit
starts](#where-should-the-fit-start)).

A negative time delay does not mean that V̇O₂ rose before the exercise
started. The curve is fitted to the data from 20 s on. Before that, it
is the fitted curve followed back in time, not a description of the
data. whippr does not hold the time delay above zero in the moderate
domain, so a negative value is reported as it is. Read it as a number
that places the curve in time, not as a time in the body: it points to
slow kinetics, or to phase I left in the fit. The time constant is the
number to report.

### What the confidence interval means

A 95% **confidence interval** is a range computed from the data by a
method that, over many repeats of the same test, gives ranges that hold
the value being estimated 95 times in 100. Any one interval either holds
that value or misses it; it is not a 95% chance for the value. In real
life you cannot repeat a test a hundred times, but in a simulation you
can. Here are 100 simulated tests of the same participant, each fitted
as above with 5-s bins (the default) and with the breaths themselves
(`fit_data = "breaths"`):

``` r

library(purrr)
library(tidyr)

## the time constant of one simulated test
tau_of_test <- function(seed, fit_data) {
  fit <- simulate_vo2(duration = rep(360, 6), work_rate = rep(c(20, 100), 3), seed = seed) |>
    vo2_kinetics(
      intensity_domain = "moderate",
      protocol_onsets = c(360, 1080, 1800),
      protocol_baseline_length = 360,
      protocol_transition_length = 360,
      cleaning_baseline_fit = c("linear", "exponential", "exponential"),
      fit_data = fit_data,
      verbose = FALSE
    )
  fit$model_summary[[1]] |>
    filter(term == "tau")
}

tests <- expand_grid(seed = 1:100, fit_data = c("bins", "breaths")) |>
  mutate(tau = map2(seed, fit_data, tau_of_test)) |>
  unnest(tau) |>
  mutate(holds = conf_low <= 25 & conf_high >= 25)

coverage <- tests |>
  group_by(fit_data) |>
  summarise(
    held = mean(holds),
    half_width = mean((conf_high - conf_low) / 2),
    spread = sd(estimate)
  )
```

| Data fitted | Intervals that held 25 s | Mean half-width of the interval (s) | Spread of τ between tests, SD (s) | Half-width a 95% interval needs, 1.96 SD (s) |
|----|----|----|----|----|
| 5-s bins (default) | 80% | 3.6 | 2.5 | 4.8 |
| Breaths | 86% | 4.2 | 2.5 | 4.8 |

![](kinetics-moderate_files/figure-html/coverage-plot-1.png)![](kinetics-moderate_files/figure-html/night-coverage-plot-1.png)

In the figure, 34 of the first 40 intervals hold the simulated 25 s:
85%. With 40 tests, chance alone moves that share by about 3.4
percentage points either way (one standard error), so 40 tests cannot
tell 90% from 95%. Over all 100 tests, 80% of the intervals from 5-s
bins held the simulated value, and 86% of those from the breaths. Chance
still moves these shares by about 2.2 points, so the count alone does
not settle it either.

The width of the intervals says more. The time constants themselves
scattered from test to test with a standard deviation of 2.5 s, so a 95%
interval needs to reach about 1.96 × 2.5 = 4.8 s either side. The
intervals from 5-s bins reached 3.6 s on average: about 26% too narrow.
Those from the breaths reached 4.2 s, for 4.8 s needed: about 14% too
narrow. (A spread measured over 100 tests is itself only known to within
about 7%, so a difference below 10% counts as a match here.) So both
intervals promise 95% and hold the simulated τ less often, and fitting
the breaths gives a wider interval that comes closer to the promise.
[Bins or breaths](#bins-or-breaths) explains where the difference comes
from.

The estimates also spread from 20 to 31 s although nothing about the
simulated participant changed. Two tests of the same athlete can differ
by a few seconds through the scatter of the breaths alone: keep that in
mind before you call a change in τ real.

## Where the fit starts and ends

**Which part of the response should the curve be fitted to?** The choice
matters, because it changes τ. The short answer: start after phase I,
and end once V̇O₂ has reached its steady state. The example shows why.

The code below fits the same processed data again and again. First only
the start of the fit changes, then only its end.

``` r

processed <- kinetics$data_processed[[1]]

## the time constant and its interval, for a fit over another window
tau_over <- function(fit_phase_1_length = 20, fit_transition_length = 240) {
  fit <- perform_kinetics(
    processed,
    intensity_domain = "moderate",
    fit_phase_1_length = fit_phase_1_length,
    fit_transition_length = fit_transition_length,
    verbose = FALSE
  )
  fit$model_summary[[1]] |>
    filter(term == "tau") |>
    select(estimate, conf_low, conf_high)
}

## the fit starts 0 to 40 s after the onset, and ends at 240 s
starts <- tibble(window = seq(0, 40, by = 5)) |>
  mutate(tau = map(window, \(x) tau_over(fit_phase_1_length = x))) |>
  unnest(tau)

## the fit starts at 20 s, and ends 60 to 360 s after the onset
ends <- tibble(window = seq(60, 360, by = 30)) |>
  mutate(tau = map(window, \(x) tau_over(fit_transition_length = x))) |>
  unnest(tau)
```

![](kinetics-moderate_files/figure-html/window-1.png)![](kinetics-moderate_files/figure-html/night-window-1.png)

Each dot is the time constant of one fit, and the line through it is its
95% confidence interval. The green dot is the default of whippr. In the
left panel only the start of the fit changes. In the right panel only
its end changes.

### Where should the fit start?

After phase I. The fit starts `fit_phase_1_length` seconds after the
onset, 20 by default.

Look at the left panel, from left to right. A fit that starts at the
onset, with all of phase I in it, gives a τ of 33.0 s. Every 5 s left
out brings τ down, until it reaches 20.1 s with 20 s left out. After
that it stays between 19.0 and 20.8 s.

Why is τ longer when the fit starts early? The early rise of phase I
belongs to the circulation, not to the exponential. A curve that has to
pass through it starts earlier and rises more gently, and a gentler rise
reads as a slower response.

Starting later than needed has a cost too. The intervals grow: from ±3.1
s with 20 s left out to ±9.6 s with 40 s left out. The steep part of the
rise is then missing from the fit, and fewer data are left to pin τ
down.

The studies agree with the figure. [Benson et
al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016) simulated 200
000 moderate transitions. The estimates were best when the first 20 s
were left out after unloaded pedalling. From a raised work rate, phase I
is shorter and leaving out 15 s did a little better, but 15 and 20 s
were statistically alike. Leaving out more than 20 s made the estimates
worse. So leave out 20 s, and no more.

### Where should the fit end?

Once V̇O₂ has reached its steady state. In the moderate domain the fit
ends at 240 s by default (`fit_transition_length`), as in [Keir et
al. 2014](https://doi.org/10.1113/expphysiol.2014.080812).

Look at the right panel. A fit that ends at 60 s gives a τ of 27.0 s
with an interval of ±12.9 s: one minute of data does not show where the
curve is heading. The fits that end at 90 and 120 s come closer (20.8
and 18.3 s). From 150 s on, τ stays between 19.8 and 20.4 s wherever the
fit ends.

So the end matters little, as long as it is late enough. How late is
late enough? A common rule is four time constants after the time delay,
when 98% of the rise is done ([Bell et
al. 2001](https://doi.org/10.1113/eph8602150)). In the example that is
94 s after the onset (`time_to_steady_state` in `model_derived`), and
the panel agrees: the fit that stops well short of it, at 60 s, is the
one that goes wrong.

A slower response needs a longer fit. With a delay of 13 s, the default
240 s cover four time constants as long as τ is below (240 − 13) ÷ 4,
about 57 s. [Bell et al. (2001)](https://doi.org/10.1113/eph8602150), in
12 men, found τ shorter when the fit ended at 3 minutes than at 6
minutes (17 to 18 s against 21 to 24 s, depending on the model). They
advise a longer window when the steady state comes late, as it does in
older or less fit adults.

### Let whippr look for the end

`fit_transition_length = "auto"` looks for the end of phase II instead
of taking a fixed one. It fits windows of growing length and watches τ.
It is meant for the heavy and severe domains, where a slow component
follows phase II (see [heavy and severe
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-heavy.html#where-phase-ii-ends)).
In the moderate domain it works as a check: τ should stay level as the
window grows.

``` r

auto <- vo2_kinetics(
  df,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  fit_transition_length = "auto"
)
#> Outliers found (model band of 3 standard deviations):
#>   2 in transition 1
#>   2 in transition 2
#>   2 in transition 3
#> No slow component was found: the whole transition was fitted.
autoplot(auto, type = "window")
```

![](kinetics-moderate_files/figure-html/auto-1.png)![](kinetics-moderate_files/figure-html/night-auto-1.png)

``` r

auto$model_summary[[1]] |>
  filter(term == "tau")
#> # A tibble: 1 × 7
#>   term  estimate std_error statistic  p_value conf_low conf_high
#>   <chr>    <dbl>     <dbl>     <dbl>    <dbl>    <dbl>     <dbl>
#> 1 tau       20.1      1.29      15.6 1.13e-23     17.5      22.7
```

Each panel plots one number against where the fitted window ends. Every
dot is one fit.

Start with the top panel, the time constant. The first windows are short
and their time constants jump about. Once the window passes 90 s, τ
stays between 18.3 and 21.2 s however long the window. The green line is
what whippr fits to these dots: a level line, then a line that is free
to rise. In heavy exercise the second line climbs, and phase II ends
where the two meet. Here it does not climb. So whippr finds no slow
component and fits the whole transition, up to the dashed line at 358 s:
τ is 20.1 s.

The bottom panel needs a second look. It shows the mean squared
residual: how far the data sit from the curve, on average. It jumps when
the window reaches 123 s. The bins just before that swing far below and
then above the curve, because in all three transitions a few breaths
there were unusually low and then high (you can see them in the plot of
the fit above). The time constant does not move, and the mean squared
residual falls slowly again as more points come in. A slow component
would look different: the time constant would climb together with the
scatter.

## Bins or breaths

**Should the curve be fitted to averaged bins, or to the breaths
themselves?** The choice hardly changes τ. It changes how sure the fit
claims to be, which is the width of the confidence interval.

First, what the choices are. A breath comes every 3 s or so, at other
times in each transition, so the transitions cannot be averaged breath
by breath. whippr therefore **interpolates** each transition to every
second: it joins the breaths with straight lines and reads a value off
the line at each second. It then averages the transitions second by
second, and averages the result in **bins** of `fit_bin_average`
seconds. The other way skips all of this and fits the breaths of all the
transitions together (`fit_data = "breaths"`).

![](kinetics-moderate_files/figure-html/interpolation-1.png)![](kinetics-moderate_files/figure-html/night-interpolation-1.png)

The circles are the breaths of 30 s of the first transition: 9 of them.
The small dots are the values that interpolation reads off the lines
between them, one per second: 30 values. There are about 3 times as many
values as breaths, but each value was computed from the two breaths
beside it. Neighbouring values lean on the same breaths, so they are not
new measurements. The amber bars are 5-s bins: each one rests mostly on
breaths of its own.

Why does this matter? A fit takes every point as a new, independent
measurement. The more points it gets, and the less they scatter, the
surer it is of τ. After interpolation to every second the fit is surer
than the breaths allow, and its interval comes out too narrow
([Francescato et al. 2015](https://doi.org/10.1113/EP085043)). A
narrower interval is not a better one here.

The studies found the same. [Keir et
al. 2014](https://doi.org/10.1113/expphysiol.2014.080812) fitted the
four transitions of each of 18 men after seven kinds of processing. τ
did not differ between them. The interval did: after interpolating each
transition to every second and averaging them, it was 60% narrower than
with the breaths of all transitions fitted together (4 against 10 s, on
average).

How far off is the narrow interval? In the simulations of [Francescato
et al. 2014](https://doi.org/10.1113/expphysiol.2013.076208), with a
breath every 3.5 s on average, the 95% interval after interpolation to
every second held the simulated τ in only about 70% of the cases, where
95% was promised. The interval was close to right when the transitions
were resampled at intervals slightly longer than the time between
breaths. [Benson et
al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016) also warn
that the interval after interpolation is artificial, and that the one
from bins or from the breaths themselves comes closer to its promised
95%.

So whippr fits 5-s bins by default (`fit_data = "bins"`,
`fit_bin_average = 5`), a little longer than the time between breaths
(2.9 s on average in the example file). The code below fits the example
three ways: the default, 1-s bins, and the breaths.

``` r

fit_example <- function(...) {
  vo2_kinetics(
    df,
    intensity_domain = "moderate",
    protocol_onsets = c(360, 1080, 1800),
    protocol_baseline_length = 360,
    protocol_transition_length = 360,
    cleaning_baseline_fit = c("linear", "exponential", "exponential"),
    verbose = FALSE,
    ...
  )
}

fits <- list(
  `5-s bins (default)` = kinetics,
  `1-s bins` = fit_example(fit_bin_average = 1),
  Breaths = fit_example(fit_data = "breaths")
)

compare <- tibble(data = names(fits), fit = fits) |>
  mutate(
    points = map_int(fit, \(x) sum(x$data_fitted[[1]]$t > 0)),
    tau = map(fit, \(x) filter(x$model_summary[[1]], term == "tau"))
  ) |>
  unnest(tau) |>
  select(data, points, estimate, conf_low, conf_high) |>
  mutate(half_width = (conf_high - conf_low) / 2)
```

![](kinetics-moderate_files/figure-html/bins-plot-1.png)![](kinetics-moderate_files/figure-html/night-bins-plot-1.png)

| Data fitted        | Points fitted | τ (s) | 95% interval (s) | Half-width (s) |
|--------------------|---------------|-------|------------------|----------------|
| 5-s bins (default) | 44            | 20.1  | 17.0 to 23.1     | 3.1            |
| 1-s bins           | 221           | 20.3  | 18.9 to 21.8     | 1.5            |
| Breaths            | 245           | 20.1  | 17.0 to 23.2     | 3.1            |

The dots sit almost above each other: τ is about the same three ways.
The lines differ. The interval from 1-s bins (±1.5 s) is about 49% as
wide as the one from the breaths (±3.1 s). The data are the same, so
this is not better knowledge of τ: it is the false sureness that
interpolation brings. The interval from 5-s bins (±3.1 s) is about as
wide as the one from the breaths.

## How many transitions

The confidence interval of τ depends on how much the breaths scatter
compared with the rise of V̇O₂. [Lamarra et
al. 1987](https://doi.org/10.1152/jappl.1987.62.5.2003) showed that the
interval narrows with the square root of the number of transitions that
are averaged, and that a step of 0 to 50 W needs four times as many
transitions as a step of 0 to 100 W for the same interval. They
suggested measuring the scatter during a steady state first, and
planning the number of transitions from it.

In healthy adults, studies agree on a few transitions:

- [Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)
  found four transitions to be enough for scatter like that of their
  simulations (a standard deviation of 68 ± 26 mL/min), with a 95%
  interval of about 4 s. From it they propose about 5 s as the smallest
  change in τ that can be told apart from error.
- [Spencer et al. 2011](https://doi.org/10.1007/s00421-010-1653-x)
  repeated tests on several days in nine young adults. The 95%
  reproducibility interval of τ was 8.3 s for single transitions, and
  4.7 s once three were averaged; more did not narrow it further.

[`transitions_needed()`](https://fmmattioni.github.io/whippr/dev/reference/transitions_needed.md)
gives the interval that a number of transitions can be expected to give,
before they are performed. It needs the scatter (the standard deviation
of the breaths around the response in a steady state) and the expected
rise. In the example, the scatter can be taken from the breaths of the
steady state, from 120 s after each onset on:

``` r

noise <- kinetics$data_outliers[[1]] |>
  filter(x > 120, !outlier) |>
  summarise(sd = sd(residual)) |>
  pull(sd)

fitted <- kinetics$model_summary[[1]]

plan <- transitions_needed(
  noise_sd = noise,
  amplitude = fitted |> filter(term == "Amp") |> pull(estimate),
  tau = fitted |> filter(term == "tau") |> pull(estimate),
  time_delay = fitted |> filter(term == "TD") |> pull(estimate),
  breath_interval = mean(diff(df$t))
)
plan
#> # A tibble: 10 × 3
#>    transitions tau_interval enough
#>          <int>        <dbl> <lgl> 
#>  1           1         4.19 TRUE  
#>  2           2         2.94 TRUE  
#>  3           3         2.39 TRUE  
#>  4           4         2.07 TRUE  
#>  5           5         1.85 TRUE  
#>  6           6         1.69 TRUE  
#>  7           7         1.56 TRUE  
#>  8           8         1.46 TRUE  
#>  9           9         1.38 TRUE  
#> 10          10         1.31 TRUE
```

`tau_interval` is the half-width of the 95% interval to expect, and
`enough` says whether it reaches the `target` of
[`transitions_needed()`](https://fmmattioni.github.io/whippr/dev/reference/transitions_needed.md):
5 s by default, the smallest change in τ that Benson et al. propose to
take seriously (the dashed line below).

![](kinetics-moderate_files/figure-html/needed-1.png)![](kinetics-moderate_files/figure-html/night-needed-1.png)

Here the rise is large compared with the scatter, so a single transition
would be expected to give an interval of ±4.2 s. A smaller step, a
slower response or noisier breathing would need more. The interval
assumes that the breaths scatter independently, with a Gaussian
(bell-shaped) distribution, as Lamarra et al. found. The fit of the 3
transitions of this file gave ±3.1 s, against ±2.4 s planned for that
number: the plan is a guide, not a promise. It is also the interval of
one fit, not the day-to-day reproducibility that Spencer et
al. measured.

## Check before you report

The interval of τ is only as good as the fit. Before you report τ, check
that the model follows the data, that no transition is out of line with
the others, and that the fit reaches the same answer from different
first guesses:

``` r

kinetics_checks(kinetics)
#> 8 checks: 8 passed, 0 notes, 0 warnings
#> ✔ Transitions         3 transitions.
#> ✔ Time constant       20.1 s, known to within 3.1 s either way (95% interval 17.0 to 23.1 s).
#> ✔ Bins                The 5-s bins are longer than the 2.9 s between breaths, so bins do not repeat the same breath.
#> ✔ Residuals           The residuals cross the curve about as often as random noise would: 24 stretches above or below it, about 22 expected (p = 0.707). The curve follows the shape of the data.
#> ✔ Fit window          The fit ends at 240 s, after the steady state (94 s).
#> ✔ Slow component      No slow component: one exponential describes the whole transition as well as two.
#> ✔ Starts              The fit was started from 3 different first guesses and all reached the same curve.
#> ✔ Single transitions  The transitions are alike: none has another baseline, a drifting baseline, another time constant, or much more noise than the others.
```

[Checking a kinetics
analysis](https://fmmattioni.github.io/whippr/dev/articles/kinetics-checking.md)
explains each check.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Phase I | Leave out the first 20 s after the onset (`fit_phase_1_length = 20`); no more. | Leaving out 20 s gave the best estimates from unloaded pedalling, 15 s from a raised work rate; more than 20 s made them worse ([Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)). Phase I lasted about 20 s ([Whipp et al. 1982](https://doi.org/10.1152/jappl.1982.52.6.1506)). | Simulation; single study, n = 6 |
| End of the fit | Fit to 240 s, or at least to four time constants after the delay; check with `"auto"`. | Fits to 3 minutes gave a shorter τ than fits to 6 minutes; at least four time constants advised ([Bell et al. 2001](https://doi.org/10.1113/eph8602150)). [Keir et al. 2014](https://doi.org/10.1113/expphysiol.2014.080812) ended the fit at 240 s. | Single study, n = 12; single study, n = 18 |
| Data fitted | Bins a little longer than the time between breaths (`fit_bin_average = 5`), or the breaths themselves. | Processing did not change τ, only its interval ([Keir et al. 2014](https://doi.org/10.1113/expphysiol.2014.080812)). Interpolation to every second makes the interval too narrow; bins slightly longer than the breaths give about the right one ([Francescato et al. 2014](https://doi.org/10.1113/expphysiol.2013.076208)). | Single study, n = 18; simulation study |
| Confidence interval | Report τ with its 95% interval, and read it as the range the data allow, not as a probability for the value; with 5-s bins it is a little narrow. | In 100 simulated tests of one participant, the intervals held the simulated τ in 80% with 5-s bins and 86% with the breaths, and the estimates spread over 11 s. | Simulation (this article) |
| Number of transitions | Measure the scatter first and plan with [`transitions_needed()`](https://fmmattioni.github.io/whippr/dev/reference/transitions_needed.md); three or four were enough in studies of healthy adults. | The interval narrows with the square root of the number of transitions ([Lamarra et al. 1987](https://doi.org/10.1152/jappl.1987.62.5.2003)). Four transitions were enough for typical scatter ([Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)); reproducibility stopped improving after three ([Spencer et al. 2011](https://doi.org/10.1007/s00421-010-1653-x)). | Single study, n = 5; simulation study; single study, n = 9 |
| Smallest change that matters | Treat differences in τ below about 5 s as within the error of the method. | The 95% interval with four transitions was about 4 s ([Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)). | Simulation |

## References

Bell C, Paterson DH, Kowalchuk JM, Padilla J, Cunningham DA. A
comparison of modelling techniques used to characterise oxygen uptake
kinetics during the on-transient of exercise. Exp Physiol.
2001;86(5):667-676.
[doi:10.1113/eph8602150](https://doi.org/10.1113/eph8602150)

Benson AP, Grassi B, Rossiter HB. A validated model of oxygen uptake and
circulatory dynamic interactions at exercise onset in humans. J Appl
Physiol. 2013;115(5):743-755.
[doi:10.1152/japplphysiol.00184.2013](https://doi.org/10.1152/japplphysiol.00184.2013)

Benson AP, Bowen TS, Ferguson C, Murgatroyd SR, Rossiter HB. Data
collection, handling, and fitting strategies to optimize accuracy and
precision of oxygen uptake kinetics estimation from breath-by-breath
measurements. J Appl Physiol. 2017;123(1):227-242.
[doi:10.1152/japplphysiol.00988.2016](https://doi.org/10.1152/japplphysiol.00988.2016)

Francescato MP, Cettolo V, Bellio R. Confidence intervals for the
parameters estimated from simulated O₂ uptake kinetics: effects of
different data treatments. Exp Physiol. 2014;99(1):187-195.
[doi:10.1113/expphysiol.2013.076208](https://doi.org/10.1113/expphysiol.2013.076208)

Francescato MP, Cettolo V, Bellio R. Interpreting the confidence
intervals of model parameters of breath-by-breath pulmonary O₂ uptake.
Exp Physiol. 2015;100(4):475.
[doi:10.1113/EP085043](https://doi.org/10.1113/EP085043)

Francescato MP, Cettolo V. Influence of the fitting window on the O₂
uptake kinetics at the onset of moderate intensity exercise. J Appl
Physiol. 2021;131(3):1009-1019.
[doi:10.1152/japplphysiol.00154.2021](https://doi.org/10.1152/japplphysiol.00154.2021)

Francescato MP, Cettolo V. The algorithm used for the calculation of gas
exchange affects the estimation of O₂ uptake kinetics at the onset of
moderate-intensity exercise. Exp Physiol. 2024;109(3):393-404.
[doi:10.1113/EP091146](https://doi.org/10.1113/EP091146)

Keir DA, Murias JM, Paterson DH, Kowalchuk JM. Breath-by-breath
pulmonary O₂ uptake kinetics: effect of data processing on confidence in
estimating model parameters. Exp Physiol. 2014;99(11):1511-1522.
[doi:10.1113/expphysiol.2014.080812](https://doi.org/10.1113/expphysiol.2014.080812)

Lamarra N, Whipp BJ, Ward SA, Wasserman K. Effect of interbreath
fluctuations on characterizing exercise gas exchange kinetics. J Appl
Physiol. 1987;62(5):2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)

Murias JM, Spencer MD, Kowalchuk JM, Paterson DH. Muscle deoxygenation
to V̇O₂ relationship differs in young subjects with varying τV̇O₂. Eur J
Appl Physiol. 2011;111(12):3107-3118.
[doi:10.1007/s00421-011-1937-9](https://doi.org/10.1007/s00421-011-1937-9)

Poole DC, Jones AM. Oxygen uptake kinetics. Compr Physiol.
2012;2(2):933-996.
[doi:10.1002/cphy.c100072](https://doi.org/10.1002/cphy.c100072)

Rossiter HB. Exercise: kinetic considerations for gas exchange. Compr
Physiol. 2011;1(1):203-244.
[doi:10.1002/cphy.c090010](https://doi.org/10.1002/cphy.c090010)

Spencer MD, Murias JM, Lamb HP, Kowalchuk JM, Paterson DH. Are the
parameters of V̇O₂, heart rate and muscle deoxygenation kinetics affected
by serial moderate-intensity exercise transitions in a single day? Eur J
Appl Physiol. 2011;111(4):591-600.
[doi:10.1007/s00421-010-1653-x](https://doi.org/10.1007/s00421-010-1653-x)

Whipp BJ, Ward SA, Lamarra N, Davis JA, Wasserman K. Parameters of
ventilatory and gas exchange dynamics during exercise. J Appl Physiol.
1982;52(6):1506-1513.
[doi:10.1152/jappl.1982.52.6.1506](https://doi.org/10.1152/jappl.1982.52.6.1506)
