# Checking a kinetics analysis

A fit always returns a time constant, even when the model misses the
shape of the data, the bins are too short, or one transition is unlike
the others. whippr’s checks look for these problems, so that you do not
have to spot them in a table of numbers. This article explains each
check in plain words: what it looks at, why, and what to do when it
warns.

## A clean analysis

The example file holds three moderate transitions from 20 W, at 6, 18
and 30 minutes, 6 minutes each:

``` r

library(whippr)
library(dplyr)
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

Each line is one check and what it found. A tick means it passed; an “i”
is a note, a limit to keep in mind; a warning sign means the result may
be wrong. None of them changes the analysis: they tell you where to
look.

## What each check means

### Transitions

*“3 transitions.”* In the moderate domain, the number of transitions
that were averaged. Averaging repeated transitions cancels part of the
breath-to-breath noise. Between days, the time constant of the same
participant differed by about 8 s with one or two transitions, and by
about 5 s with three or more ([Spencer et al.
2011](https://doi.org/10.1007/s00421-010-1653-x)). Fewer than three
gives a note.

### Time constant

*“20.1 s, known to within 3.1 s either way (95% interval 17.0 to 23.1
s).”* The time constant with half the width of its 95% confidence
interval: the interval goes from 3.1 s below to 3.1 s above the
estimate. A wider margin than 5 s gives a note, because about 5 s is the
smallest difference in the time constant that can be told apart from the
error of the method ([Benson et al.
2017](https://doi.org/10.1152/japplphysiol.00988.2016)). [Moderate
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-moderate.html#what-the-confidence-interval-means)
shows what the interval means, and
[`transitions_needed()`](https://fmmattioni.github.io/whippr/dev/reference/transitions_needed.md)
how many transitions would narrow it.

### Bins

*“The 5-s bins are longer than the 2.9 s between breaths, so bins do not
repeat the same breath.”* whippr interpolates each transition to every
second and averages them in bins. A breath comes every 3 s or so, so
with 1-s bins the same breath would fill several bins in a row. The fit
would then count the same information several times, and its interval
would be too narrow ([Francescato et
al. 2015](https://doi.org/10.1113/EP085043); [Benson et al.
2017](https://doi.org/10.1152/japplphysiol.00988.2016)). Bins longer
than the time between breaths avoid this.

### Residuals

*“The residuals cross the curve about as often as random noise would: 24
stretches above or below it, about 22 expected (p = 0.707). The curve
follows the shape of the data.”* A **residual** is a data point minus
the curve: positive when the point is above the curve, negative when it
is below. A **run** is a stretch of residuals in a row on the same side
of the curve ([Motulsky and Ransnas
1987](https://doi.org/10.1096/fasebj.1.5.3315805)). When the curve
follows the data, the points scatter at random around it and cross it
often: many short runs. When the curve misses the shape of the data, the
points stay on one side for a while: few, long runs. The **runs test**
counts the runs and compares them with what random noise would give.
Fewer runs than chance explains (p \< 0.05) gives a warning. The next
section shows what that looks like.

### Fit window

*“The fit ends at 240 s, after the steady state (94 s).”* In the
moderate domain and in recovery, the data that were fitted should reach
the steady state, here taken as `time_to_steady_state`, when 98% of the
rise is done: four time constants after the time delay for one
exponential ([Bell et al. 2001](https://doi.org/10.1113/eph8602150)). If
the fit stops earlier, the amplitude rests on where the curve is heading
rather than on data, and the check gives a note.

### Slow component

*“No slow component: one exponential describes the whole transition as
well as two.”* In the moderate domain whippr fits one and two
exponentials to the whole transition and compares them with an **F
test**. A model with more parameters always follows the data a little
more closely; the F test asks whether it does so by more than its extra
parameters alone would explain ([Motulsky and Ransnas
1987](https://doi.org/10.1096/fasebj.1.5.3315805); [Bell et
al. 2001](https://doi.org/10.1113/eph8602150)). If two exponentials are
clearly better, there may be a slow component, and the work rate may be
above the moderate domain: a warning. In the heavy and severe domains,
the check says whether a slow component was found at all.

### Starts

*“The fit was started from 3 different first guesses and all reached the
same curve.”* An exponential cannot be fitted in one step, as a straight
line can. The computer starts from a **first guess** of each parameter,
changes them a little at a time to bring the curve closer to the data,
and stops when no small change helps any more ([Motulsky and Ransnas
1987](https://doi.org/10.1096/fasebj.1.5.3315805)). It is like walking
downhill in fog: you stop at the bottom of the valley you are in, which
may not be the deepest one. Motulsky and Ransnas call this a local
minimum, and advise repeating the fit from different starting values.
whippr starts the fit of one exponential three times, with first guesses
of the time constant of 30, 15 and 70 s, as [Bell et al.
(2001)](https://doi.org/10.1113/eph8602150) did; models with two or
three exponentials get more starts.

``` r

kinetics_diagnostics(kinetics)$starts
#> # A tibble: 3 × 4
#>     Amp    TD   tau deviance
#>   <dbl> <dbl> <dbl>    <dbl>
#> 1 2047.  13.3  20.1  182972.
#> 2 2047.  13.3  20.1  182972.
#> 3 2047.  13.3  20.1  182972.
```

Here the three starts ended at the same time constant and the same
residual sum of squares (`deviance`, the sum of the squared residuals,
which the fit makes as small as it can). When they do not, whippr
reports the best curve it found and says how many starts reached it, as
a note.

### Single transitions

*“The transitions are alike: none has another baseline, a drifting
baseline, another time constant, or much more noise than the others.”*
Averaging transitions assumes they are repeats of the same response.
[`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)
looks at each transition alone and flags one that starts from another
V̇O₂, whose V̇O₂ is still rising or falling before the onset, whose own
time constant is out of line, or whose breaths are so much noisier that
the average would be better without it. [One transition against the
others](#one-transition-against-the-others) gives the details. A flag
gives a note.

### Prior exercise

In the heavy and severe domains, the rest from the end of one transition
to the start of the next. Heavy exercise changed the response to the
next bout after 10 to 45 minutes of rest, and no longer after 60
([Burnley et al.
2006](https://doi.org/10.1152/japplphysiol.00475.2006)), so bouts less
than 60 minutes apart are not repeats: a warning. When the bouts come
from [several
files](https://fmmattioni.github.io/whippr/dev/articles/kinetics-moderate.html#transitions-in-several-files),
whippr does not know the time between two files, so only the bouts of
the same file are compared.

### In one table

| Check | What it looks at | Flagged when | Why |
|----|----|----|----|
| Transitions | How many transitions were averaged (moderate domain) | Fewer than three | Between days, the time constant agreed to within about 8 s with one or two transitions, and about 5 s with three or more ([Spencer et al. 2011](https://doi.org/10.1007/s00421-010-1653-x)) |
| Time constant | Half the width of its confidence interval | More than 5 s | 5 s is the smallest difference that matters ([Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)) |
| Bins | The length of the bins against the time between breaths | Bins shorter than that | Short bins repeat information, which makes the interval too narrow ([Francescato et al. 2015](https://doi.org/10.1113/EP085043); [Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)) |
| Residuals | Whether the residuals cross the curve as often as random noise would: a runs test | Fewer runs than random noise gives (p \< 0.05): a warning | Residuals that stay on one side of the curve mean the model misses the shape of the data ([Motulsky and Ransnas 1987](https://doi.org/10.1096/fasebj.1.5.3315805)) |
| Fit window | Where the fit ends, against the time to steady state, four time constants after the time delay for one exponential (moderate domain and recovery) | The fit ends before | The data fitted should reach the steady state ([Bell et al. 2001](https://doi.org/10.1113/eph8602150)) |
| Slow component | Moderate: whether two exponentials describe the transition better than one. Heavy and severe: whether a slow component was found | Moderate: F test p \< 0.05, a warning. Heavy and severe: none found | The F test of [Bell et al. (2001)](https://doi.org/10.1113/eph8602150) |
| Starts | The fit is started from three first guesses of the time constant: whether they all reach the same curve | They do not | A fit can stop at a poor local solution; [Bell et al. (2001)](https://doi.org/10.1113/eph8602150) restarted theirs from 15 and 70 s |
| Single transitions | The flags of [`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md) | Any flag | See [one transition against the others](#one-transition-against-the-others) |
| Prior exercise | The rest from the end of one transition to the start of the next (heavy and severe domains) | Less than 60 min: a warning | Prior heavy exercise changed the next response after 10 to 45 min of rest, and no longer after 60 min ([Burnley et al. 2006](https://doi.org/10.1152/japplphysiol.00475.2006)) |

## What it looks like when the model misses the shape

The clearest way to see a bad fit is to make one on purpose, on
simulated data, where the response is known.
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
simulates two 6-minute bouts at 200 W for a participant whose gas
exchange threshold is at 150 W, so the response has a slow component
(see [heavy and severe
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-heavy.md)).
Fitted the right way, one exponential describes phase II alone; fitted
the wrong way, one exponential is stretched over the whole 6 minutes,
slow component included:

``` r

heavy <- simulate_vo2(
  duration = c(300, 360, 3600, 360, 600),
  work_rate = c(20, 200, 20, 200, 20),
  seed = 2
)

fit_heavy <- function(...) {
  vo2_kinetics(
    heavy,
    intensity_domain = "heavy",
    protocol_onsets = c(300, 4260),
    protocol_baseline_length = 300,
    protocol_transition_length = 360,
    verbose = FALSE,
    ...
  )
}

phase_2 <- fit_heavy()
whole <- fit_heavy(fit_transition_length = 360)
```

![](kinetics-checking_files/figure-html/misfit-plot-1.png)![](kinetics-checking_files/figure-html/night-misfit-plot-1.png)

At a glance the curve looks fine. The residuals tell another story.
[`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md)
gives the residuals that the runs test uses: the breaths minus the
curve, averaged in bins. Each change of sign starts a new run:

``` r

residuals <- bind_rows(
  `Phase II alone` = kinetics_diagnostics(phase_2)$residuals,
  `The whole 6 minutes` = kinetics_diagnostics(whole)$residuals,
  .id = "fit"
) |>
  group_by(fit) |>
  mutate(
    side = if_else(residual > 0, "above", "below"),
    run = cumsum(side != lag(side, default = first(side))) + 1
  )

residuals |>
  summarise(bins = n(), runs = max(run))
#> # A tibble: 2 × 3
#>   fit                  bins  runs
#>   <chr>               <int> <dbl>
#> 1 Phase II alone         31    18
#> 2 The whole 6 minutes    68    18
```

![](kinetics-checking_files/figure-html/runs-plot-1.png)![](kinetics-checking_files/figure-html/night-runs-plot-1.png)

Fitted to phase II alone, the residuals flip from blue to amber and back
at random, as noise does. Stretched over the whole 6 minutes, they come
in long blocks: above the curve early in phase II, below it in the
middle, and above it again at the end, because one exponential cannot
bend twice. This is the pattern [Özyener et al.
(2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x) saw when
they fitted one exponential to heavy exercise: “systematic positive and
negative regions” of the residuals, which went away with two
exponentials. The cost shows in the time constant: 24.6 s for phase II
alone, 33.6 s over the whole 6 minutes, for a simulated 25 s.

## Why the tests use the breaths

The runs test and the F test take the points they test as independent of
each other. The breath-to-breath fluctuations are independent ([Lamarra
et al. 1987](https://doi.org/10.1152/jappl.1987.62.5.2003)). The points
of an interpolated response are not: interpolation ties each second to
the next, and adds points without adding information. This is also why
an interval from interpolated data is too narrow ([Francescato et
al. 2015](https://doi.org/10.1113/EP085043); [Benson et
al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)).

So, whatever data were fitted, whippr runs both tests on the breaths:
the residuals of the clean breaths around the curve, averaged in bins
without interpolation, and two models fitted to the breaths themselves.
In the simulations used to choose this (described in
[`?kinetics_diagnostics`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md)),
the runs test rejected 13 to 16% of fits that were right when it was run
on the residuals of the interpolated fit, and 1 to 5% when it was run on
the breaths.

## The diagnostics

[`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md)
gathers what the checks are based on, and prints a summary:

``` r

diagnostics <- kinetics_diagnostics(kinetics)
diagnostics
#> Mono-exponential fitted to 44 points from 23 to 238 s (3 transitions); the data scatter 65.2 around the curve.
#> Residuals: 24 stretches above or below the curve, about 22 expected from random noise (p = 0.707): no sign that the curve misses the shape of the data.
#> Time constant: 20.1 s (95% interval 17.0 to 23.1 s); 3 of 3 first guesses reached this curve.
#> Two exponentials against one over the whole transition: F = 0.2, p = 0.866; the AIC is lower for one.
#> Each transition alone: 21.8, 18.9, 19.5 s. Without each in turn: 19.2, 20.6, 20.3 s.
```

Its plot has one panel per question, each with a subtitle that says what
to look for:

``` r

autoplot(diagnostics)
```

![](kinetics-checking_files/figure-html/diagnostics-plot-1.png)![](kinetics-checking_files/figure-html/night-diagnostics-plot-1.png)

- **The fit**: the dots should scatter evenly around the curve.
- **Residuals over time**: no stretches on one side of zero. A window
  that reaches into the slow component shows up here ([Rossiter et
  al. 2002](https://doi.org/10.1113/jphysiol.2001.012910)), and so does
  a model that does not bend at the end of phase I (see [response time,
  O₂ deficit and
  recovery](https://fmmattioni.github.io/whippr/dev/articles/kinetics-derived.html#mean-response-time)).
- **Normality of the residuals**: the confidence intervals take the
  fluctuations to be Gaussian (bell-shaped), which [Lamarra et
  al. (1987)](https://doi.org/10.1152/jappl.1987.62.5.2003) found them
  to be. Dots on the line agree.
- **One exponential against two**: both fitted to the whole transition.
  Curves that part mean one exponential is not enough.
  [`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md)
  gives the numbers:

``` r

kinetics_fit_quality(kinetics)
#> # A tibble: 2 × 8
#>   model n_points parameters residual_sd   aic runs_p      f    f_p
#>   <chr>    <int>      <int>       <dbl> <dbl>  <dbl>  <dbl>  <dbl>
#> 1 mono       400          3        148. 5140.  0.838 NA     NA    
#> 2 bi         400          6        149. 5145.  0.599  0.243  0.866
```

- **Each transition alone**: the time constant of each transition with
  its interval, against the band of the whole analysis.
- **Where the fit ends**: the time constant fitted over windows that end
  later and later, with the end used dashed. It should stay level: a
  time constant that keeps rising as the window grows means that the
  data hold more than one exponential, such as a slow component
  ([Murgatroyd et
  al. 2011](https://doi.org/10.1152/japplphysiol.01092.2010)). In heavy
  and severe exercise the panel also shows the two lines that placed the
  end of phase II, as in [heavy and severe
  exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-heavy.html#where-phase-ii-ends).

The AIC in
[`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md)
(Akaike’s information criterion) weighs how closely a model follows the
data against how many parameters it needs: the lower, the better.

The numbers of
[`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md)
differ from those of the summary and the checks above, and they should.
[`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md)
fits its two models to the single breaths of the whole transition, from
20 s to the end: its `residual_sd` is the scatter of single breaths, and
its runs test (`runs_p`) covers the whole transition. The summary and
the checks look at the fit itself, over the 5-s bins of the fitted
window (20 to 240 s), where averaging has already removed part of the
scatter.

## One transition against the others

[`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)
describes each transition: its breaths and outliers, its baseline and
how much the baseline drifts, its breath-to-breath noise, its own time
constant, and the time constant of the analysis without it.

``` r

kinetics_transitions(kinetics)
#> # A tibble: 3 × 13
#>   transition onset breaths outliers baseline baseline_slope noise_sd
#>        <int> <dbl>   <int>    <int>    <dbl>          <dbl>    <dbl>
#> 1          1   360     238        2    1026.          -36.7     135.
#> 2          2  1080     267        2     993.         -101.      207.
#> 3          3  1800     249        2    1054.           11.3     166.
#> # ℹ 6 more variables: amplitude_to_noise <dbl>, tau <dbl>, tau_interval <dbl>,
#> #   tau_without <dbl>, tau_interval_without <dbl>, flags <chr>
```

The `flags` column names what stands out:

- **has another baseline**: its baseline is away from the median
  baseline of the transitions by more than its noise explains and by
  more than 10% of the amplitude. Exercise that starts from a raised
  metabolic rate has a longer time constant ([Brittain et
  al. 2001](https://doi.org/10.1007/s004210100514); [Bowen et al.
  2011](https://doi.org/10.1113/expphysiol.2011.058321)), so such
  transitions are not repeats of the others.
- **has a drifting baseline**: V̇O₂ rises or falls over the baseline (p
  \< 0.01), by more than 10% of the amplitude. V̇O₂ may not have
  recovered from the bout before.
- **has another time constant**: its own time constant is away from the
  median by more than `sqrt(2)` times half its interval. The difference
  between two estimates is `sqrt(2)` times as uncertain as one of them.
- **adds noise**: its breaths fluctuate so much more than those of the
  others that the average is noisier with it than without it. Averaging
  `n` transitions divides the variance of the noise by `n` when they are
  alike ([Lamarra et al.
  1987](https://doi.org/10.1152/jappl.1987.62.5.2003)), but the noise
  can differ a lot from one trial to the next in the same participant:
  [Keir et al. (2014)](https://doi.org/10.1113/expphysiol.2014.080812)
  measured 10 to 144 mL/min.

The 10% is whippr’s choice: we found no published cut-off. The flags
also come up by chance: in simulated tests where all transitions were
alike, “has another time constant” came up in 7 to 12% of tests
([`?kinetics_transitions`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)).
And we found no published rule for leaving a transition out, so whippr
never does it for you. To leave one out, take its onset out of
`protocol_onsets`, and say so when you report the result.

## When a check warns

Two simulated tests show what a warning looks like. Both use the default
participant of
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md):
phase II with a time delay of 20 s and a time constant of 25 s, and a
gas exchange threshold at 150 W.

### A work rate above the threshold

A test planned as moderate, at a work rate that turned out to be above
the threshold: three transitions from 20 to 200 W.

``` r

onsets <- c(360, 1080, 1800)
too_high <- simulate_vo2(duration = rep(360, 6), work_rate = rep(c(20, 200), 3), seed = 1)

too_high_fit <- vo2_kinetics(
  too_high,
  intensity_domain = "moderate",
  protocol_onsets = onsets,
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  verbose = FALSE
)

kinetics_checks(too_high_fit)
#> 8 checks: 6 passed, 0 notes, 2 warnings
#> ✔ Transitions         3 transitions.
#> ✔ Time constant       28.7 s, known to within 2.0 s either way (95% interval 26.7 to 30.6 s).
#> ✔ Bins                The 5-s bins are longer than the 2.8 s between breaths, so bins do not repeat the same breath.
#> ⚠ Residuals           The residuals stay above or below the curve for long stretches: 17 stretches where random noise would give about 23 (p = 0.026). The curve misses part of the shape of the data. See `kinetics_diagnostics()`.
#> ✔ Fit window          The fit ends at 240 s, after the steady state (125 s).
#> ⚠ Slow component      A second exponential describes the whole transition better than one (F = 45.3, p < 0.001): there may be a slow component, so the work rate may be above the moderate domain. See `kinetics_fit_quality()`.
#> ✔ Starts              The fit was started from 3 different first guesses and all reached the same curve.
#> ✔ Single transitions  The transitions are alike: none has another baseline, a drifting baseline, another time constant, or much more noise than the others.
kinetics_fit_quality(too_high_fit)
#> # A tibble: 2 × 8
#>   model n_points parameters residual_sd   aic       runs_p     f       f_p
#>   <chr>    <int>      <int>       <dbl> <dbl>        <dbl> <dbl>     <dbl>
#> 1 mono       478          3        85.5 5615. 0.0000000922  NA   NA       
#> 2 bi         478          6        75.6 5500. 0.729         45.3  9.82e-26
autoplot(too_high_fit)
```

![](kinetics-checking_files/figure-html/too-high-1.png)![](kinetics-checking_files/figure-html/night-too-high-1.png)

The fit to the first 240 s may look fine on its own. Look past it,
though: after 240 s the dots keep climbing above the dashed line, where
a moderate response would stay level. Over the whole transition two
exponentials describe the data better than one: the F test says so, and
the AIC agrees. The residuals of one exponential also run in long
stretches on one side of the curve (`runs_p`). The time constant, 28.7
s, is longer than the simulated 25 s, because the window reaches into
the slow component. Analysed as heavy exercise, with phase II fitted on
its own, it is 25.8 s. When this check warns, find out where the work
rate stands against the athlete’s lactate threshold before you report
the time constant.

The diagnostics show the same from three sides: the residuals drift
above zero towards the end, the two curves part, and the time constant
grows the later the fitted window ends.

``` r

autoplot(kinetics_diagnostics(too_high_fit))
```

![](kinetics-checking_files/figure-html/too-high-diagnostics-1.png)![](kinetics-checking_files/figure-html/night-too-high-diagnostics-1.png)

### A transition that started too soon

A moderate test whose second bout started 150 s after the first one
ended, so V̇O₂ was still falling during its baseline:

``` r

soon_onsets <- c(360, 870, 1590)
too_soon <- simulate_vo2(
  duration = c(360, 360, 150, 360, 360, 360, 360),
  work_rate = c(20, 100, 20, 100, 20, 100, 20),
  seed = 2
)

too_soon_fit <- vo2_kinetics(
  too_soon,
  intensity_domain = "moderate",
  protocol_onsets = soon_onsets,
  protocol_baseline_length = 150,
  protocol_transition_length = 360,
  verbose = FALSE
)

kinetics_checks(too_soon_fit)
#> 8 checks: 7 passed, 1 note, 0 warnings
#> ✔ Transitions         3 transitions.
#> ✔ Time constant       24.2 s, known to within 3.7 s either way (95% interval 20.5 to 27.9 s).
#> ✔ Bins                The 5-s bins are longer than the 3.3 s between breaths, so bins do not repeat the same breath.
#> ✔ Residuals           The residuals cross the curve about as often as random noise would: 19 stretches above or below it, about 23 expected (p = 0.120). The curve follows the shape of the data.
#> ✔ Fit window          The fit ends at 240 s, after the steady state (109 s).
#> ✔ Slow component      No slow component: one exponential describes the whole transition as well as two.
#> ✔ Starts              The fit was started from 3 different first guesses and all reached the same curve.
#> ℹ Single transitions  Transition 2 has another baseline, has a drifting baseline. See `kinetics_transitions()`.
kinetics_transitions(too_soon_fit) |>
  select(transition, baseline, baseline_slope, tau, tau_interval, flags)
#> # A tibble: 3 × 6
#>   transition baseline baseline_slope   tau tau_interval flags                   
#>        <int>    <dbl>          <dbl> <dbl>        <dbl> <chr>                   
#> 1          1     750.         -35.3   23.0         5.91 ""                      
#> 2          2     873.        -123.    25.6         5.97 "has another baseline, …
#> 3          3     743            3.91  24.1         7.34 ""
autoplot(too_soon_fit, type = "outliers")
```

![](kinetics-checking_files/figure-html/too-soon-1.png)![](kinetics-checking_files/figure-html/night-too-soon-1.png)

Transition 2 is flagged: its baseline is higher than the others and
falls, which the plot of the outliers shows. The plot and the table give
it different baselines, and both are right. The blue line in the plot
belongs to the band that looks for outliers: a flat line through all 150
s of the baseline, 994 mL/min, which takes in the early, high part of
the recovery.
[`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)
gives the mean of the last 120 s before the onset
(`fit_baseline_length`), 873 mL/min, the part that the fit uses. The
grey band is very wide because a flat line does not fit a falling
baseline. For a baseline that is the recovery of the bout before,
`cleaning_baseline_fit = c("linear", "exponential", "linear")` makes the
band follow the fall, so that outliers there can still be found.

Whether to leave the transition out is a judgement: the flag says where
to look, not what to do. In the simulator the response does not depend
on where it starts, so the time constant is 24.2 s (95% interval 20.5 to
27.9 s) with transition 2, and 23.6 s (95% interval 19.0 to 28.2 s)
without it, for a simulated 25 s: leaving it out costs precision and
gains little. In real data a raised baseline can also slow the response
([Brittain et al. 2001](https://doi.org/10.1007/s004210100514); [Bowen
et al. 2011](https://doi.org/10.1113/expphysiol.2011.058321)), and that
would show as “has another time constant” too.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Transitions | Average at least three moderate transitions. | The day-to-day interval of the time constant was 8.3 s with one transition and 4.7 s with three ([Spencer et al. 2011](https://doi.org/10.1007/s00421-010-1653-x)). | Single study, n = 9 |
| Interval | Report the time constant with its interval and the data it came from. | 5 s is the smallest difference that matters ([Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)). | Simulation |
| Bins | Use bins no shorter than the time between breaths, or `fit_data = "breaths"`. | Interpolation narrows the interval without adding information ([Francescato et al. 2015](https://doi.org/10.1113/EP085043); [Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)). | Letter; single study with simulations |
| Residuals | Look at the residuals over time, not only at the interval. | A runs test finds a curve that misses the shape of the data ([Motulsky and Ransnas 1987](https://doi.org/10.1096/fasebj.1.5.3315805)); one exponential over a heavy transition left systematic positive and negative regions ([Özyener et al. 2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)). | Review; single study, n = 6 |
| Model | In a moderate test, read an F-test warning as a sign that the work rate may be above the threshold. | The F test compares nested models ([Motulsky and Ransnas 1987](https://doi.org/10.1096/fasebj.1.5.3315805); [Bell et al. 2001](https://doi.org/10.1113/eph8602150)). | Review; single study, n = 12 |
| Starts | Trust the fit when all first guesses reach the same curve. | Restarting from a short and a long time constant guards against a local minimum ([Motulsky and Ransnas 1987](https://doi.org/10.1096/fasebj.1.5.3315805); [Bell et al. 2001](https://doi.org/10.1113/eph8602150)). | Review; single study, n = 12 |
| Single transitions | Look at flagged transitions; leave one out only for a reason you can state, and report it. | Raised baselines slow the response ([Brittain et al. 2001](https://doi.org/10.1007/s004210100514); [Bowen et al. 2011](https://doi.org/10.1113/expphysiol.2011.058321)); no published rule for exclusion. | Single studies, n = 7 and 15; none found for exclusion |
| Heavy repeats | Leave at least 60 min between heavy bouts. | [Burnley et al. (2006)](https://doi.org/10.1152/japplphysiol.00475.2006) | Single study, n = 9 |

## References

Bell C, Paterson DH, Kowalchuk JM, Padilla J, Cunningham DA. A
comparison of modelling techniques used to characterise oxygen uptake
kinetics during the on-transient of exercise. Exp Physiol.
2001;86(5):667-676.
[doi:10.1113/eph8602150](https://doi.org/10.1113/eph8602150)

Benson AP, Bowen TS, Ferguson C, Murgatroyd SR, Rossiter HB. Data
collection, handling, and fitting strategies to optimize accuracy and
precision of oxygen uptake kinetics estimation from breath-by-breath
measurements. J Appl Physiol. 2017;123(1):227-242.
[doi:10.1152/japplphysiol.00988.2016](https://doi.org/10.1152/japplphysiol.00988.2016)

Bowen TS, Murgatroyd SR, Cannon DT, Cuff TJ, Lainey AF, Marjerrison AD,
et al. A raised metabolic rate slows pulmonary O₂ uptake kinetics on
transition to moderate-intensity exercise in humans independently of
work rate. Exp Physiol. 2011;96(10):1049-1061.
[doi:10.1113/expphysiol.2011.058321](https://doi.org/10.1113/expphysiol.2011.058321)

Brittain CJ, Rossiter HB, Kowalchuk JM, Whipp BJ. Effect of prior
metabolic rate on the kinetics of oxygen uptake during
moderate-intensity exercise. Eur J Appl Physiol. 2001;86(2):125-134.
[doi:10.1007/s004210100514](https://doi.org/10.1007/s004210100514)

Burnley M, Doust JH, Jones AM. Time required for the restoration of
normal heavy exercise V̇O₂ kinetics following prior heavy exercise. J
Appl Physiol. 2006;101(5):1320-1327.
[doi:10.1152/japplphysiol.00475.2006](https://doi.org/10.1152/japplphysiol.00475.2006)

Francescato MP, Cettolo V, Bellio R. Interpreting the confidence
intervals of model parameters of breath-by-breath pulmonary O₂ uptake.
Exp Physiol. 2015;100(4):475.
[doi:10.1113/EP085043](https://doi.org/10.1113/EP085043)

Keir DA, Murias JM, Paterson DH, Kowalchuk JM. Breath-by-breath
pulmonary O₂ uptake kinetics: effect of data processing on confidence in
estimating model parameters. Exp Physiol. 2014;99(11):1511-1522.
[doi:10.1113/expphysiol.2014.080812](https://doi.org/10.1113/expphysiol.2014.080812)

Lamarra N, Whipp BJ, Ward SA, Wasserman K. Effect of interbreath
fluctuations on characterizing exercise gas exchange kinetics. J Appl
Physiol. 1987;62(5):2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)

Motulsky HJ, Ransnas LA. Fitting curves to data using nonlinear
regression: a practical and nonmathematical review. FASEB J.
1987;1(5):365-374.
[doi:10.1096/fasebj.1.5.3315805](https://doi.org/10.1096/fasebj.1.5.3315805)

Özyener F, Rossiter HB, Ward SA, Whipp BJ. Influence of exercise
intensity on the on- and off-transient kinetics of pulmonary oxygen
uptake in humans. J Physiol. 2001;533(3):891-902.
[doi:10.1111/j.1469-7793.2001.t01-1-00891.x](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)

Rossiter HB, Ward SA, Kowalchuk JM, Howe FA, Griffiths JR, Whipp BJ.
Dynamic asymmetry of phosphocreatine concentration and O₂ uptake between
the on- and off-transients of moderate- and high-intensity exercise in
humans. J Physiol. 2002;541(3):991-1002.
[doi:10.1113/jphysiol.2001.012910](https://doi.org/10.1113/jphysiol.2001.012910)

Spencer MD, Murias JM, Lamb HP, Kowalchuk JM, Paterson DH. Are the
parameters of V̇O₂, heart rate and muscle deoxygenation kinetics affected
by serial moderate-intensity exercise transitions in a single day? Eur J
Appl Physiol. 2011;111(4):591-600.
[doi:10.1007/s00421-010-1653-x](https://doi.org/10.1007/s00421-010-1653-x)
