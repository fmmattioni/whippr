# Ramp response time and constant work rates

A ramp test gives the V̇O₂ at each threshold, but training is prescribed
as a work rate. Reading the work rate off the ramp at that V̇O₂ gives the
wrong answer: V̇O₂ lags behind the ramp, and above the gas exchange
threshold (GET) it lags more and more. This article shows how whippr
measures the lag, and how it turns a V̇O₂ of the ramp into the constant
work rate that brings a participant to that V̇O₂. Its last part explains
the step-ramp-step protocol, which measures both corrections in one
session. For the whole path from a ramp test to training zones, see
[from thresholds to training
zones](https://fmmattioni.github.io/whippr/dev/articles/thresholds-zones.md).

``` r

library(whippr)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(gt)

## the colours of the whippr plots, for the figures of this article
colours <- whippr_colours()

## a result as a table: numbers with four significant digits, in the look of whippr
as_table <- function(result) {
  result |>
    mutate(across(where(is.numeric), \(x) as.character(signif(x, 4)))) |>
    gt() |>
    sub_missing(missing_text = "") |>
    gt_whippr()
}
```

## Why the ramp misleads

At the start of a ramp, V̇O₂ does not rise at once. After a while it
follows the work rate in a straight line, but late: a V̇O₂ measured
during the ramp belongs to a work rate that was reached some seconds
before. This lag is the **mean response time** (MRT). It is made of the
time blood takes to travel from the muscles to the lungs, and the time
the muscles take to adjust to each new work rate ([Iannetta et
al. 2019a](https://doi.org/10.1249/MSS.0000000000001880)).

[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
shows the lag in a ramp of 25 W/min. After a jump in work rate, the V̇O₂
of its default cyclist covers a quarter of the way to its new level
within seconds (phase I). The rest starts after a **time delay** of 20
s, and covers 63% of what is left in a **time constant** of 25 s. In a
ramp, these add up to a lag of 35 s: 0.25 × 5 s for phase I, and 0.75 ×
(20 + 25) s for the rest. The dashed line is the V̇O₂ this cyclist would
have if V̇O₂ followed the work rate at once: 10 mL/min for each watt, on
top of the V̇O₂ of pedalling at 0 W (see
[`?simulate_vo2`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)).

``` r

ramp_sim <- simulate_vo2(
  ## 4 minutes at 20 W, then 7 minutes of ramp: it stops below the critical power, the highest work rate at which
  ## VO2 can still level off
  duration = c(240, 420),
  work_rate = c(20, 20),
  work_rate_end = c(20, 195),
  seed = 1
)

## the lag of the simulated cyclist: each phase lags by its time delay and time constant, weighted by its share
## of the rise
true_lag <- with(
  attr(ramp_sim, "simulation"), phase1_fraction * phase1_tau + (1 - phase1_fraction) * (time_delay + tau)
)

## the VO2 at a steady state: the VO2 of pedalling at 0 W of a 70-kg cyclist, plus 10 mL/min per watt
unloaded <- 5.89 * 70 + 140
ramp_sim <- ramp_sim |>
  mutate(minute = (t - 240) / 60)
## the dashed line of the figure, from the protocol: 20 W for 4 minutes, then up to 195 W in 7 minutes
at_once <- tibble(minute = c(-4, 0, 7), vo2 = unloaded + 10 * c(20, 20, 195))
```

![](ramp-mrt_files/figure-html/lag-concept-1.png)![](ramp-mrt_files/figure-html/night-lag-concept-1.png)

The arrow is horizontal: the same V̇O₂ is reached 35 s later than if V̇O₂
followed the work rate at once. In those 35 s, a ramp of 25 W/min climbs
about 15 W. So the work rate of the ramp at a given V̇O₂ is about 15 W
too high for this cyclist, below the GET.

Above the GET, taking off the MRT is not enough. At a constant work rate
above the GET, V̇O₂ keeps rising for minutes (the **slow component**), so
a given V̇O₂ is reached at a lower constant work rate than the ramp says,
even after the shift. In nine young men, shifting the ramp by its MRT
gave work rates right within 0.4 W on average below the GET (SD 7.3 W),
but 17.1 W too high above it (SD 15.9 W) ([Caen et
al. 2020](https://doi.org/10.1249/MSS.0000000000002328)). Keir et al.
([2018](https://doi.org/10.1139/apnm-2017-0826)) conclude that the
shifted ramp cannot be used to find the work rate of a V̇O₂ above the
threshold.

## Four ways to estimate the lag

whippr has four methods. All but one need the V̇O₂ at the GET, which you
find yourself: whippr does not detect thresholds (see [from thresholds
to training
zones](https://fmmattioni.github.io/whippr/dev/articles/thresholds-zones.md)).
In the example ramp below (25 W/min after 4 minutes at 20 W) the GET is
at 2000 mL/min.

``` r

ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr")) |>
  incremental_normalize(
    incremental_type = "ramp",
    baseline_length = 240,
    work_rate_magic = TRUE,
    baseline_intensity = 20,
    ramp_increase = 25
  ) |>
  detect_outliers(test_type = "incremental", verbose = FALSE)

linear <- incremental_mrt(ramp, method = "linear", vo2_get = 2000)
linear |>
  select(method, mrt, mrt_work_rate, conf_low, conf_high) |>
  as_table()
```

| method | mrt  | mrt_work_rate | conf_low | conf_high |
|--------|------|---------------|----------|-----------|
| linear | 57.3 | 23.88         | 42.41    | 72.2      |

``` r

autoplot(linear)
```

![](ramp-mrt_files/figure-html/unnamed-chunk-3-1.png)![](ramp-mrt_files/figure-html/night-unnamed-chunk-3-1.png)

**Linear.** A flat baseline and a straight rise are fitted to V̇O₂
against time, from 3 minutes before the ramp to the GET. The MRT is
where they meet ([Iannetta et
al. 2019a](https://doi.org/10.1249/MSS.0000000000001880)). It is the
default when no constant work rate bout is given. The fit stops at the
GET, because above it the slope of V̇O₂ changes. `conf_low` and
`conf_high` are the limits of the 95% confidence interval: the range of
lags that the data allow.

**Extrapolation.** The classical back-extrapolation: a line is fitted
from 2 minutes into the ramp (`fit_start`) to the GET and drawn back to
the baseline V̇O₂, the mean of the last 2 minutes before the ramp
([Hughson and Inman 1986](https://doi.org/10.1152/jappl.1986.61.1.373);
[Boone and Bourgois
2012](https://doi.org/10.2165/11599690-000000000-00000)). The bend at
the start of the ramp is left out of the fit.

**Exponential.** A **first-order system** is one that moves towards each
new level along a single exponential curve, as V̇O₂ does after a jump to
a moderate work rate. This method fits the response of such a system to
a ramp ([Whipp et
al. 1981](https://doi.org/10.1152/jappl.1981.50.1.217)), from 3 minutes
before the ramp to the end of the test:

\dot{V}O_2(t) = \text{baseline} + S \cdot \left(t - \tau' \left(1 -
e^{-t/\tau'}\right)\right)

where *S* is the rise of V̇O₂ per second and τ’ the lag. It needs no GET.

``` r

extrapolation <- incremental_mrt(ramp, method = "extrapolation", vo2_get = 2000)
exponential <- incremental_mrt(ramp, method = "exponential")

bind_rows(linear, extrapolation, exponential) |>
  select(method, mrt, mrt_work_rate, conf_low, conf_high) |>
  as_table()
```

| method        | mrt   | mrt_work_rate | conf_low | conf_high |
|---------------|-------|---------------|----------|-----------|
| linear        | 57.3  | 23.88         | 42.41    | 72.2      |
| extrapolation | 64.11 | 26.71         | 41.85    | 86.37     |
| exponential   | 79.64 | 33.18         | 60.1     | 99.18     |

The three estimates for the example test differ, and their intervals are
wide and overlap. That is common: in five men who repeated the same ramp
six times, the MRT of a participant varied by 18.5 to 29.3% from test to
test ([Hughson and Inman
1986](https://doi.org/10.1152/jappl.1986.61.1.373)).

**Step.** A bout at a constant work rate below the GET, done before the
ramp, for example 6 minutes at 100 W. Its steady-state V̇O₂ (the level at
which V̇O₂ settles) is looked up on the line of the ramp. The work rate
found there is above the work rate of the bout by the lag ([Iannetta et
al. 2019a](https://doi.org/10.1249/MSS.0000000000001880)). Give the mean
V̇O₂ of the last 2 minutes of the bout, and its work rate. The example
file has no such bout, so here is the simulated cyclist: a bout of 6
minutes at 100 W, and a ramp of 25 W/min to exhaustion.

``` r

bout <- simulate_vo2(duration = c(360, 360), work_rate = c(20, 100), seed = 2)
bout_vo2 <- bout |>
  filter(t > 600) |> # the last 2 minutes of the bout
  summarise(vo2 = mean(VO2)) |>
  pull(vo2)

## the ramp is given 20 minutes and ends by itself, at exhaustion
ramp_sim_test <- simulate_vo2(duration = c(240, 1200), work_rate = c(20, 20), work_rate_end = c(20, 520), seed = 1) |>
  incremental_normalize(
    incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25
  )

## the GET of this cyclist is at 150 W: its VO2 is the VO2 of 150 W at a steady state
vo2_get_sim <- unloaded + 10 * 150

step <- incremental_mrt(
  ramp_sim_test, vo2_get = vo2_get_sim, step_vo2 = bout_vo2, step_work_rate = 100
)
step |>
  select(method, mrt, mrt_work_rate) |>
  as_table()
```

| method | mrt   | mrt_work_rate |
|--------|-------|---------------|
| step   | 35.02 | 14.59         |

![](ramp-mrt_files/figure-html/step-concept-1.png)![](ramp-mrt_files/figure-html/night-step-concept-1.png)

The ramp reached the V̇O₂ of the 100-W bout at 115 W. The difference, 15
W, is the lag in watts; at 25 W/min it is 35 s, against a simulated lag
of 35 s. The bout can be done in the same session as the ramp, just
before it: that is the first half of the [step-ramp-step
protocol](#the-step-ramp-step-protocol) below.

## Which method to trust

In 12 men tested twice on a 30 W/min ramp, the three methods gave the
same MRT on average (28, 27 and 26 s). But the MRT of a participant
varied between the two tests by 15% with the step method, against 56%
with the linear and 58% with the exponential fit ([Iannetta et
al. 2019a](https://doi.org/10.1249/MSS.0000000000001880)). The step
method uses a steady state, which is far less noisy than the bend at the
start of the ramp.

A simulation adds what a single test cannot show: whether each method is
right on average. Here are 200 simulated tests of a cyclist with a known
lag of 35 s, each with a 6-minute bout at 100 W and a ramp of 25 W/min
to exhaustion. With the defaults of the simulator the ramp ends at 349
W, and V̇O₂ is flat at its maximum over the final 55 W:

``` r

## one simulated test: the four estimates of its lag. `...` goes to simulate_vo2(), to change the cyclist
estimate <- function(seed, ...) {
  ramp_test <- simulate_vo2(
    duration = c(240, 1200), work_rate = c(20, 20), work_rate_end = c(20, 520), seed = seed, ...
  ) |>
    incremental_normalize(
      incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
      ramp_increase = 25, verbose = FALSE
    ) |>
    detect_outliers(test_type = "incremental", verbose = FALSE)
  bout_vo2 <- simulate_vo2(duration = c(360, 360), work_rate = c(20, 100), seed = seed + 1000) |>
    filter(t > 600) |>
    summarise(vo2 = mean(VO2)) |>
    pull(vo2)

  bind_rows(
    incremental_mrt(
      ramp_test, method = "step", vo2_get = vo2_get_sim, step_vo2 = bout_vo2, step_work_rate = 100
    ),
    incremental_mrt(ramp_test, method = "linear", vo2_get = vo2_get_sim),
    incremental_mrt(ramp_test, method = "extrapolation", vo2_get = vo2_get_sim),
    incremental_mrt(ramp_test, method = "exponential")
  ) |>
    select(method, mrt, conf_low, conf_high)
}

estimates <- map(1:200, estimate) |> list_rbind()

summary_of <- estimates |>
  group_by(method) |>
  summarise(
    mean_mrt = mean(mrt),
    sd = sd(mrt),
    interval_half_width = mean((conf_high - conf_low) / 2),
    interval_holds_true_lag = mean(conf_low <= true_lag & conf_high >= true_lag)
  )

as_table(summary_of)
```

[TABLE]

![](ramp-mrt_files/figure-html/mrt-estimates-1.png)![](ramp-mrt_files/figure-html/night-mrt-estimates-1.png)

- The **step** method is right on average (34.5 s) and the most precise
  (SD 3.4 s). It has no interval: its error comes from the steady state
  of the bout, not from a fit.
- The **linear** fit reads a little low (32.2 s): its straight line is
  fitted while V̇O₂ still bends towards its final slope. Its interval
  holds the true value in 89% of the tests.
- The **extrapolation** leaves the bend out (33.7 s), and pays for it
  with a wider interval (± 14.1 s, against ± 8.6 s), which holds the
  true value in 94% of the tests.
- The **exponential** fit is far off (19.5 s), and its interval holds
  the true value in only 14% of the tests.

### The exponential fit depends on how the test ends

The other three methods use the ramp up to the GET only. The exponential
method fits one curve to the whole test, so the curve also has to follow
the end of the test, and the lag it gives changes with the shape of that
end. To see it, change the simulated cyclist. With a small W′
(`w_prime`, the work that can be done above the critical power) the
cyclist is exhausted just as V̇O₂ reaches its maximum, so the test has no
flat end. With no slow component (`work_rate_get` above the range of the
ramp) and a V̇O_(2max) the ramp does not reach, the response is
first-order, as the method assumes:

``` r

exponential_of <- function(...) {
  map(1:200, \(i) estimate(i, ...)) |>
    list_rbind() |>
    filter(method == "exponential") |>
    summarise(mean_mrt = mean(mrt), interval_holds_true_lag = mean(conf_low <= true_lag & conf_high >= true_lag))
}

by_end <- bind_rows(
  `flat end` = filter(summary_of, method == "exponential"),
  `no flat end` = exponential_of(w_prime = 7),
  `first-order` = exponential_of(work_rate_get = 1000, vo2max = 5000),
  .id = "test"
) |>
  select(test, mean_mrt, interval_holds_true_lag)
```

| How the simulated test ends | Exponential fit, mean lag | Tests whose interval holds 35 s |
|----|----|----|
| The default cyclist: V̇O₂ is flat at its maximum over the final 55 W | 19.5 s | 14% |
| W′ of 7 kJ: the test ends as V̇O₂ reaches its maximum, after the slow component has bent it upward | 50.7 s | 4% |
| No slow component and no maximum reached: a first-order response | 34.8 s | 96% |

The same method reads low (19.5 s) when the test ends flat, high (50.7
s) when the slow component bends V̇O₂ upward to the end, and right (34.8
s) only for a first-order response. Real responses are not first-order:
the time constant and the gain of V̇O₂ (its rise per watt) grow with the
work rate ([Keir et
al. 2016](https://doi.org/10.1152/japplphysiol.00804.2015)), and a ramp
test may or may not end in a plateau (see
[V̇O_(2max)](https://fmmattioni.github.io/whippr/dev/articles/vo2max.md)).
So the lag from the exponential fit says as much about the end of the
test as about the lag.

Both the simulation and the study of Iannetta et al. favour the step
method. If you can add a moderate bout before the ramp, use it.
Otherwise, report the method and the interval with the MRT.

## There is no default lag

A fixed lag is often assumed: Wilcox et
al. ([2016](https://doi.org/10.1152/japplphysiol.00507.2015)) took 20 W
off a 30 W/min ramp “to account for a 40-s MRT”, and a review gives
about 40 to 60 seconds ([Boone and Bourgois
2012](https://doi.org/10.2165/11599690-000000000-00000)). But the lag
depends on the ramp. In 11 participants who did five ramps of 5, 10, 15,
25 and 30 W/min, the MRT was 7, 14, 21, 24 and 29 s ([Iannetta et
al. 2019b](https://doi.org/10.1152/japplphysiol.00508.2019)). In watts
the difference is larger still, because a steeper ramp also climbs more
watts in each second of lag: 1, 2, 5, 10 and 15 W. whippr therefore does
not offer a default. If you want to use a fixed value, give it as a
number of seconds to
[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md).

## From a ramp V̇O₂ to a constant work rate

[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)
fits two lines to V̇O₂ against the work rate of the ramp, below and above
the GET, and reads the work rate of the ramp at each V̇O₂ from them
([Caen et al. 2020](https://doi.org/10.1249/MSS.0000000000002328)).
Then:

- **up to the GET**, it takes the MRT off;
- **above it**, it applies one of two published corrections.

A plateau of V̇O₂ at the end of the test is left out of the line above
the GET, as in Caen et al.: the line ends at the respiratory
compensation point (RCP, the second threshold) when you give it in
`vo2_rcp`, and before the final 50 W of the ramp when V̇O₂ reached a
plateau there. Here the RCP is at 2900 mL/min:

``` r

work_rates <- incremental_work_rate(
  ramp, vo2 = c(GET = 2000, RCP = 2900), mrt = linear, vo2_get = 2000, vo2_rcp = 2900
)
as_table(work_rates)
```

| name | vo2  | domain   | ramp_work_rate | work_rate | method |
|------|------|----------|----------------|-----------|--------|
| GET  | 2000 | moderate | 157            | 133.1     | shift  |
| RCP  | 2900 | heavy    | 237.6          | 194.9     | gap    |

`ramp_work_rate` is the work rate of the ramp at each V̇O₂, and
`work_rate` the constant work rate. The same function, run over a range
of V̇O₂ values, shows what each correction does:

![](ramp-mrt_files/figure-html/translate-lines-1.png)![](ramp-mrt_files/figure-html/night-translate-lines-1.png)

Below the GET the two corrected lines are the same: the ramp moved left
by the MRT. Above it they part: the gap correction makes the line
steeper, because at constant work rates V̇O₂ rises more per watt than in
the ramp. The small jog in the lines at the GET comes from the two
straight lines that
[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)
fits to the ramp, one below and one above the GET: they do not meet
exactly at the GET.

**Gap** is the default when no heavy bout is given. During a ramp, V̇O₂
rises less per watt above the GET than it does at constant work rates in
the heavy domain. Caen et al.
([2020](https://doi.org/10.1249/MSS.0000000000002328)) correct the work
rate for that gap:

PO = PO\_{ramp} - MRT\_{W} - (PO\_{ramp} - PO\_{GET}) \cdot
\frac{G\_{heavy} - s_2}{G\_{heavy}}

where *PO_(ramp)* and *PO_(GET)* are the work rates of the ramp at the
V̇O₂ and at the GET, *MRT_(W)* the mean response time in watts, *s₂* the
slope of the ramp above the GET, and *G_(heavy)* the rise of V̇O₂ per
watt of constant work rate above the GET. They measured 14.2 mL/min per
W (SD 2.4) in nine young men, the default of `heavy_gain`. With each
man’s own value, the work rates above the GET were right within 2.9 W on
average (SD 16.1 W). Used for everyone, 14.2 placed the corrected RCP
within 2 W (SD 12 W) of the maximal lactate steady state (the highest
work rate at which blood lactate stays steady over 30 minutes) in 19
adults ([Caen et al. 2021](https://doi.org/10.1007/s00421-021-04620-9)).
Another group measured 12.4 mL/min per W (SD 2.1) in seven men and seven
women ([Stuer et
al. 2025](https://doi.org/10.1249/MSS.0000000000003647)): with that
value, the RCP of the example moves from 195 to 204 W. The value
matters.

**Shift** takes off the MRT only, for comparison. It puts the RCP at 214
W, 19 W above the gap method, and whippr warns that it is too high above
the GET.

**Step** needs no assumed gain: it measures the rise of V̇O₂ per watt
above the GET with a bout at a constant work rate between the two
thresholds, done after the ramp. This is the step-ramp-step protocol of
the next section.

Do not use these corrections above the RCP. whippr does not know where
your RCP is, so it cannot stop you, but above it no constant work rate
holds V̇O₂ at a given value: V̇O₂ rises towards its maximum ([Caen et
al. 2020](https://doi.org/10.1249/MSS.0000000000002328)).

## The step-ramp-step protocol

The two corrections above each need something the ramp alone does not
give: a good estimate of the lag, and the rise of V̇O₂ per watt at
constant work rates above the GET. The step-ramp-step protocol measures
both in the same session as the ramp, with a bout at a constant work
rate (a **step**) before the ramp and another after it. The step before
the ramp came first ([Iannetta et
al. 2019a](https://doi.org/10.1249/MSS.0000000000001880)); the step
after it was added a year later ([Iannetta et
al. 2020](https://doi.org/10.1249/MSS.0000000000002343)).

### The protocol

The session of [Iannetta et
al. (2020)](https://doi.org/10.1249/MSS.0000000000002343), on a cycle
ergometer, had four parts:

1.  **A moderate step**: 2 minutes at 20 W, then 6 minutes at 100 W. The
    work rate must lie below the GET, and its V̇O₂ above the V̇O₂ of the
    baseline of the ramp. For less fit participants the authors suggest
    a lower step (for example 55 W) and a lower baseline of the ramp (20
    W).
2.  **The ramp**, right after the step: 4 minutes of baseline at 50 W,
    then 30 W/min to exhaustion.
3.  **A recovery** of 30 minutes.
4.  **A heavy step**: from 20 W to a constant work rate held for 12
    minutes, at 50 to 65% of the peak work rate of the ramp. It is
    chosen during the recovery, after a look at the ramp, so that its
    V̇O₂ lies between the two thresholds.

The steady-state V̇O₂ of each step is the mean of the breaths of its last
2 minutes. The whole session took no more than 75 minutes, with 30 to 40
minutes of exercise.

[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
can simulate the whole session, one block for each part. The simulated
cyclist has the GET at 150 W and the critical power at 220 W, so 100 W
is a moderate step. The work rate of the heavy step depends on the peak
work rate of the ramp, which in the lab you see when the ramp ends. Here
the ramp is first simulated alone to find it:

``` r

## the ramp alone, without noise: where does it end?
ramp_alone <- simulate_vo2(duration = c(240, 1200), work_rate = c(50, 50), work_rate_end = c(50, 650), noise = 0)
peak <- attr(ramp_alone, "simulation")$exhaustion$work_rate
heavy <- round(0.5 * peak, -1) # 50% of the peak work rate, to the nearest 10 W

session <- simulate_vo2(
  ## the blocks: 20 W, the moderate step, the baseline of the ramp, the ramp, the recovery, the heavy step
  duration = c(120, 360, 240, 1200, 1800, 720),
  work_rate = c(20, 100, 50, 50, 20, heavy),
  work_rate_end = c(20, 100, 50, 650, 20, heavy),
  seed = 1
)

## when each part happened, in seconds of the session
ramp_start <- 120 + 360 # the baseline of the ramp starts when the moderate step ends
ramp_end <- attr(session, "simulation")$exhaustion$time
heavy_start <- ramp_end + 1800
heavy_end <- heavy_start + 720
```

The ramp is given 20 minutes and ends by itself, at exhaustion, at 362
W. Half of that is 181 W, so the heavy step is done at 180 W.

![](ramp-mrt_files/figure-html/srs-figure-1.png)![](ramp-mrt_files/figure-html/night-srs-figure-1.png)

The lower panel is the load: the work rate over the session. The upper
panel is the V̇O₂ it gives. Look at the two green bars. V̇O₂ is flat under
the first one, as it is in the moderate domain. Before the second one it
took minutes to settle, because of the slow component of the heavy
domain: that is why the heavy step lasts 12 minutes.

Two things in the simulated session are choices of this article, not of
the paper: the recovery is done at 20 W (the paper says 30 minutes of
recovery, and starts the heavy step from 20 W), and the heavy step is at
the lower end of the 50 to 65% of the peak work rate.

### The analysis, step by step

**Before you start: the pieces.** The analysis needs the steady-state
V̇O₂ of the two steps, the ramp as a test of its own, and the V̇O₂ at the
two thresholds.

``` r

## the steady state of a step: the mean VO2 of its last 2 minutes
steady_vo2 <- function(end) {
  session |>
    filter(t > end - 120, t <= end) |>
    summarise(vo2 = mean(VO2)) |>
    pull(vo2)
}
moderate_vo2 <- steady_vo2(ramp_start)
heavy_vo2 <- steady_vo2(heavy_end)

## the ramp, cut out of the session, with its time counted from the start of its own baseline
ramp_srs <- session |>
  filter(t >= ramp_start, t < heavy_start) |>
  mutate(t = t - ramp_start) |>
  incremental_normalize(
    incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 50,
    ramp_increase = 30, verbose = FALSE
  ) |>
  detect_outliers(test_type = "incremental", verbose = FALSE)

## the thresholds of the simulated cyclist: the GET at the steady VO2 of 150 W, and the RCP placed at the steady
## VO2 of 215 W, just below the critical power (10 mL/min per watt, and 14.2 above the GET)
vo2_get_sim <- unloaded + 10 * 150
vo2_rcp_sim <- unloaded + 10 * 215 + (14.2 - 10) * (215 - 150)
```

The piece of the session that holds the ramp also holds the recovery
after it:
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
finds where the ramp ended (see
[V̇O_(2max)](https://fmmattioni.github.io/whippr/dev/articles/vo2max.html#when-the-file-holds-the-recovery)).
In a measured session you find the two thresholds by eye in the ramp,
with
[`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md).
The simulator has no V̇CO₂ and no ventilation to look at, but it has the
answer: the thresholds are known.

**Step 1: the lag, from the moderate step.** The moderate step settled
at 1553 mL/min at 100 W. The ramp reaches that V̇O₂ later, at a higher
work rate. The difference is the lag in watts, and
[`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
gives it with `method = "step"`:

``` r

mrt_srs <- incremental_mrt(
  ramp_srs, method = "step", vo2_get = vo2_get_sim, step_vo2 = moderate_vo2, step_work_rate = 100
)
mrt_srs |>
  select(method, mrt, mrt_work_rate) |>
  as_table()
```

| method | mrt   | mrt_work_rate |
|--------|-------|---------------|
| step   | 33.27 | 16.63         |

**Step 2: the GET at a constant work rate.** Below the GET the ramp only
has to be moved by the lag: the work rate of the ramp at the V̇O₂ of the
GET, minus the lag.

**Step 3: the line from the GET to the heavy step.** The heavy step
settled at 2533 mL/min at 180 W. A straight line is drawn from the GET,
at the constant work rate of step 2, through that point. It describes
how V̇O₂ rises with constant work rates in the heavy domain of this
cyclist. The work rate of the RCP is read where the line reaches the V̇O₂
of the RCP.
[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)
does steps 2 and 3 with `method = "step"`:

``` r

srs <- incremental_work_rate(
  ramp_srs,
  vo2 = c(GET = vo2_get_sim, RCP = vo2_rcp_sim),
  mrt = mrt_srs,
  vo2_get = vo2_get_sim,
  vo2_rcp = vo2_rcp_sim,
  method = "step",
  heavy_step_vo2 = heavy_vo2,
  heavy_step_work_rate = heavy
)
as_table(srs)
```

| name | vo2  | domain   | ramp_work_rate | work_rate | method |
|------|------|----------|----------------|-----------|--------|
| GET  | 2052 | moderate | 165.9          | 149.3     | shift  |
| RCP  | 2975 | heavy    | 259.9          | 208.3     | step   |

![](ramp-mrt_files/figure-html/srs-line-1.png)![](ramp-mrt_files/figure-html/night-srs-line-1.png)

Follow the numbers in the figure. The faint dots are the breaths of the
ramp, and the dots with a ring are the steady states of the two steps.
The blue dashed lines mark the work rate at which the ramp reaches each
V̇O₂. **1)** The ramp reaches the V̇O₂ of the moderate step at 117 W, 17 W
above 100 W: the lag, which is 33 s at 30 W/min (the lag of the
simulated cyclist is 35 s). **2)** The GET of the ramp, at 166 W, moved
left by that lag, lies at 149 W (simulated: 150 W). **3)** The green
line from the GET through the heavy step reaches the V̇O₂ of the RCP at
208 W (simulated: 215 W). In the ramp itself that V̇O₂ appeared at 260 W,
the last blue dashed line, 52 W higher (the grey arrow). With the gap
correction and its assumed 14.2 mL/min per watt, the same ramp gives 215
W.

The RCP of step 3 comes out low because the heavy step comes about an
hour into the session. By then the drift of long exercise has lifted its
V̇O₂ by 2.2% (see [the
simulator](https://fmmattioni.github.io/whippr/dev/articles/simulator.html#how-long-each-domain-lasts)),
and the line through it is steeper.

### Your own session, from the file to the zones

With a measured session, the analysis runs in the same order, from one
file. Write down when each part started as you test: the code needs the
end of the moderate step and the start of the heavy step. In this
made-up file the moderate step ends at 8 minutes (480 s), the ramp ends
at 22 minutes, the heavy step starts 30 minutes later, and the work
rates are those of the protocol above. Each piece of the code was run on
the simulated session above:

``` r

library(whippr)
library(dplyr)

session <- read_data("step-ramp-step.xlsx")

## when each part ended, in seconds of the file
moderate_end <- 480
heavy_start <- 3120
heavy_end <- heavy_start + 720

## 1) the steady state of each step: the mean VO2 of its last 2 minutes
steady_vo2 <- function(end) {
  session |>
    filter(t > end - 120, t <= end) |>
    summarise(vo2 = mean(VO2)) |>
    pull(vo2)
}
moderate_vo2 <- steady_vo2(moderate_end)
heavy_vo2 <- steady_vo2(heavy_end)

## 2) the ramp as a test of its own: from the start of its baseline to the start of the heavy step
ramp <- session |>
  filter(t >= moderate_end, t < heavy_start) |>
  mutate(t = t - moderate_end) |>
  incremental_normalize(
    incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 50,
    ramp_increase = 30
  ) |>
  detect_outliers(test_type = "incremental")

## 3) the thresholds, by eye: look at the panels, then draw the VO2 you chose to check them
plot_thresholds(ramp)
plot_thresholds(ramp, vo2_get = 2000, vo2_rcp = 2900)

## 4) the lag, from the moderate step
mrt <- incremental_mrt(ramp, method = "step", vo2_get = 2000, step_vo2 = moderate_vo2, step_work_rate = 100)

## 5) the rest in one go: VO2max, the work rates of the thresholds from the heavy step, the zones and the indices,
##    in one report
incremental_report(
  ramp,
  file = "ramp-test-report.html",
  vo2_get = 2000,
  vo2_rcp = 2900,
  mrt = mrt,
  heavy_step_vo2 = heavy_vo2,
  heavy_step_work_rate = 180,
  age = 30, sex = "male", height = 180, body_mass = 70
)
```

The report gives V̇O_(2max), the work rates of the GET and the RCP, and
the training zones (see [the test as a
report](https://fmmattioni.github.io/whippr/dev/articles/test-indices.html#the-test-as-a-report)).
For the values as tables instead of a report, `perform_max(ramp)` gives
V̇O_(2max), and
[`incremental_zones()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_zones.md)
takes the same `mrt`, `heavy_step_vo2` and `heavy_step_work_rate` and
gives the work rates and the zones (see [from thresholds to training
zones](https://fmmattioni.github.io/whippr/dev/articles/thresholds-zones.md)).

### What the study found, and what can go wrong

Iannetta et al. ([2020](https://doi.org/10.1249/MSS.0000000000002343))
tested the protocol in 10 healthy participants (5 women). On other days
each exercised for 30 minutes at the work rate found for the RCP. All
ten completed the 30 minutes with a steady V̇O₂ (3176 mL/min, SD 595)
that did not differ from the V̇O₂ at the RCP of the ramp (3095 mL/min, SD
570), and with a steady blood lactate. At a work rate 5% higher, eight
of the ten no longer reached a steady state.

The authors name what the result depends on:

- **The moderate step must be moderate.** Its work rate must lie below
  the GET.
- **The heavy step must be heavy.** Its V̇O₂ must lie between the two
  thresholds. With ramps of 25 to 30 W/min in healthy young adults, 50%
  of the peak work rate gave that in more than 90% of cases.
- **The thresholds must be right.** A GET placed too high gives work
  rates that are too low, and the other way round. In two of the ten
  participants the work rate found for the RCP gave a V̇O₂ 120 and 240
  mL/min lower than intended.
- **The session is long**: 22 minutes more exercise than a ramp test
  alone.

One detail differs in whippr: the line of the ramp that gives the lag is
fitted up to the GET, as in [Iannetta et al.
(2019a)](https://doi.org/10.1249/MSS.0000000000001880), and against time
(it is the line of the linear method above).

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| MRT method | Add a moderate bout before the ramp and use the step method. | The MRT of a participant varied by 15% between tests with it, 56 to 58% with the fits. | Single study, n = 12 ([Iannetta et al. 2019a](https://doi.org/10.1249/MSS.0000000000001880)); simulation |
| One test | Report the method and the interval with the MRT; do not trust a fit from one test alone. | The MRT varied by 18.5 to 29.3% across six repeats of the same ramp. | Single study, n = 5 ([Hughson and Inman 1986](https://doi.org/10.1152/jappl.1986.61.1.373)) |
| Exponential fit | Know that its result depends on how the test ends. | It read low when the simulated test ended flat, high when the slow component bent the end upward, and right only for a first-order response. | Simulation |
| Fixed lag | Do not assume one lag for every ramp. | The MRT grew from 1 to 15 W as the ramp went from 5 to 30 W/min. | Single study, n = 11 ([Iannetta et al. 2019b](https://doi.org/10.1152/japplphysiol.00508.2019)) |
| Below the GET | Take the MRT off the ramp work rate. | Right within 0.4 W on average (SD 7.3 W). | Single study, n = 9 ([Caen et al. 2020](https://doi.org/10.1249/MSS.0000000000002328)) |
| Above the GET | Use the step-ramp-step protocol, or the gap correction; not the shift alone. | The shift alone was 17.1 W too high; the gap correction was right within 2.9 W; the work rate from step-ramp-step was held for 30 min. | Single studies, n = 9 and 19 ([Caen et al. 2020](https://doi.org/10.1249/MSS.0000000000002328), [2021](https://doi.org/10.1007/s00421-021-04620-9)); n = 10 ([Iannetta et al. 2020](https://doi.org/10.1249/MSS.0000000000002343)) |
| Step-ramp-step | Keep the first step below the GET and the second between the thresholds, and take the last 2 minutes of each. | 50% of the peak work rate was between the thresholds in more than 90% of cases. | Single study, n = 10 ([Iannetta et al. 2020](https://doi.org/10.1249/MSS.0000000000002343)); simulation |
| Heavy gain | Know that the gap result depends on it. | 14.2 and 12.4 mL/min per W in two groups. | Single studies, n = 9 and 14 ([Caen et al. 2020](https://doi.org/10.1249/MSS.0000000000002328); [Stuer et al. 2025](https://doi.org/10.1249/MSS.0000000000003647)) |
| Above the RCP | Do not translate. | No steady V̇O₂ there. | Single study ([Caen et al. 2020](https://doi.org/10.1249/MSS.0000000000002328)) |

## References

Boone J, Bourgois J. The oxygen uptake response to incremental ramp
exercise: methodogical and physiological issues. Sports Med.
2012;42(6):511-526.
[doi:10.2165/11599690-000000000-00000](https://doi.org/10.2165/11599690-000000000-00000)

Caen K, Boone J, Bourgois JG, Colosio AL, Pogliaghi S. Translating ramp
VO2 into constant power output: a novel strategy that minds the gap. Med
Sci Sports Exerc. 2020;52(9):2020-2028.
[doi:10.1249/MSS.0000000000002328](https://doi.org/10.1249/MSS.0000000000002328)

Caen K, Pogliaghi S, Lievens M, Vermeire K, Bourgois JG, Boone J. Ramp
vs. step tests: valid alternatives to determine the maximal lactate
steady-state intensity? Eur J Appl Physiol. 2021;121(7):1899-1907.
[doi:10.1007/s00421-021-04620-9](https://doi.org/10.1007/s00421-021-04620-9)

Hughson RL, Inman MD. Oxygen uptake kinetics from ramp work tests:
variability of single test values. J Appl Physiol. 1986;61(1):373-376.
[doi:10.1152/jappl.1986.61.1.373](https://doi.org/10.1152/jappl.1986.61.1.373)

Iannetta D, Murias JM, Keir DA. A simple method to quantify the VO2 mean
response time of ramp-incremental exercise. Med Sci Sports Exerc.
2019a;51(5):1080-1086.
[doi:10.1249/MSS.0000000000001880](https://doi.org/10.1249/MSS.0000000000001880)

Iannetta D, de Almeida Azevedo R, Keir DA, Murias JM. Establishing the
VO2 versus constant-work-rate relationship from ramp-incremental
exercise: simple strategies for an unsolved problem. J Appl Physiol.
2019b;127(6):1519-1527.
[doi:10.1152/japplphysiol.00508.2019](https://doi.org/10.1152/japplphysiol.00508.2019)

Iannetta D, Inglis EC, Pogliaghi S, Murias JM, Keir DA. A
“step-ramp-step” protocol to identify the maximal metabolic steady
state. Med Sci Sports Exerc. 2020;52(9):2011-2019.
[doi:10.1249/MSS.0000000000002343](https://doi.org/10.1249/MSS.0000000000002343)

Keir DA, Benson AP, Love LK, Robertson TC, Rossiter HB, Kowalchuk JM.
Influence of muscle metabolic heterogeneity in determining the VO2p
kinetic response to ramp-incremental exercise. J Appl Physiol.
2016;120(5):503-513.
[doi:10.1152/japplphysiol.00804.2015](https://doi.org/10.1152/japplphysiol.00804.2015)

Keir DA, Paterson DH, Kowalchuk JM, Murias JM. Using ramp-incremental
VO2 responses for constant-intensity exercise selection. Appl Physiol
Nutr Metab. 2018;43(9):882-892.
[doi:10.1139/apnm-2017-0826](https://doi.org/10.1139/apnm-2017-0826)

Stuer L, Boone J, Mucci P, Colosio AL, Bourgois JG, Caen K. Linear
modeling of the VO2/PO relationship during constant work rate exercise.
Med Sci Sports Exerc. 2025;57(6):1275-1283.
[doi:10.1249/MSS.0000000000003647](https://doi.org/10.1249/MSS.0000000000003647)

Whipp BJ, Davis JA, Torres F, Wasserman K. A test to determine
parameters of aerobic function during exercise. J Appl Physiol.
1981;50(1):217-221.
[doi:10.1152/jappl.1981.50.1.217](https://doi.org/10.1152/jappl.1981.50.1.217)

Wilcox SL, Broxterman RM, Barstow TJ. Constructing quasi-linear VO2
responses from nonlinear parameters. J Appl Physiol.
2016;120(2):121-129.
[doi:10.1152/japplphysiol.00507.2015](https://doi.org/10.1152/japplphysiol.00507.2015)
