# VO2max, averaging, plateau and verification

V̇O_(2max) is the highest rate at which the body can take up and use
oxygen. It is measured with an incremental test: the work rate keeps
rising until the participant cannot go on, and the highest V̇O₂ of the
test is taken. That sounds simple, but four choices change the number,
or what it may be called:

1.  **How the breaths are averaged** before the highest value is taken.
2.  **Whether V̇O₂ reached a plateau**, which tells you whether the
    highest value is really the maximum.
3.  **What the secondary criteria say**: the respiratory exchange ratio,
    the heart rate, the blood lactate and the perceived exertion at the
    end of the test.
4.  **Whether a second, short bout confirms the value** (a verification
    bout).

This article shows what
[`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
does at each step, and why.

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
    gt_whippr()
}
```

## Describe the protocol

whippr needs to know the protocol to find where the test starts and
ends, and to test for a plateau.
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
takes it from you: the type of test, the length of the baseline (the
easy exercise before the test), and the work rates. The example ramp
test has 4 minutes at 20 W, then a ramp that adds 25 W every minute
until exhaustion.

``` r

ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))

ramp_test <- ramp |>
  incremental_normalize(
    incremental_type = "ramp",
    baseline_length = 240, # 4 minutes before the ramp, in s
    work_rate_magic = TRUE, # work out the work rate of each breath from the protocol
    baseline_intensity = 20, # W
    ramp_increase = 25 # W/min
  )

ramp_test |>
  select(t, VO2, work_rate, protocol_phase)
#> # Data status: raw data - ramp normalized
#> # Time column: t
#> # Metadata: pressure 677 mmHg, temperature 20 degrees C, humidity 24 %
#> # Test type: incremental
#> # Protocol: 240-s baseline at 20 W and a 25-W/min ramp
#> # A tibble: 390 × 4
#>        t   VO2 work_rate protocol_phase
#>    <dbl> <dbl>     <dbl> <chr>         
#>  1  -240  654.        20 baseline      
#>  2  -234 1111.        20 baseline      
#>  3  -230 1064.        20 baseline      
#>  4  -225 1136.        20 baseline      
#>  5  -221 1083.        20 baseline      
#>  6  -216 1104.        20 baseline      
#>  7  -212 1017.        20 baseline      
#>  8  -207  971.        20 baseline      
#>  9  -202 1008.        20 baseline      
#> 10  -197  921.        20 baseline      
#> # ℹ 380 more rows
```

The time of the baseline is now negative, so that time zero is the start
of the ramp. `work_rate` is the work rate of each breath, and
`protocol_phase` says where the breath belongs. Check the work rate
against what was done:

``` r

autoplot(ramp_test)
```

![](vo2max_files/figure-html/incremental-plot-1.png)![](vo2max_files/figure-html/night-incremental-plot-1.png)

## The highest V̇O₂

[`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
does the whole analysis in one call: it describes the protocol with
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
(its arguments go through `...`), leaves out the breaths that lie far
outside the response with
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md),
and finds the highest values with
[`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md).

``` r

max_test <- vo2_max(
  ramp,
  vo2_relative_column = "VO2/Kg", # VO2 per kg of body mass; the heart rate ("HR") and RER ("R") are found by default
  incremental_type = "ramp",
  baseline_length = 240,
  work_rate_magic = TRUE,
  baseline_intensity = 20,
  ramp_increase = 25
)

max_test |>
  select(vo2max_absolute, vo2max_relative, work_rate_peak, heart_rate_max, rer_max, plateau, averaging) |>
  as_table()
```

| vo2max_absolute | vo2max_relative | work_rate_peak | heart_rate_max | rer_max | plateau | averaging |
|----|----|----|----|----|----|----|
| 3541 | 46.17 | 303.3 | 193 | 1.135 | FALSE | highest 30 s, rolling |

``` r


autoplot(max_test)
```

![](vo2max_files/figure-html/vo2max-ramp-1.png)![](vo2max_files/figure-html/night-vo2max-ramp-1.png)

Only the test itself is analysed: the baseline, the recovery and the
outliers are left out. `vo2max_absolute` is the highest 30-s average of
V̇O₂, `vo2max_relative` the same per kg of body mass, `work_rate_peak`
the peak work rate (power output) of the test, and `heart_rate_max` and
`rer_max` the highest heart rate and respiratory exchange ratio.

In the plot, each grey dot is a breath, against the work rate of the
moment. The green dot is the highest 30-s average: 3541 mL/min. The two
coloured lines are the plateau test, explained below. The plot is titled
V̇O_(2peak) because this test showed no plateau; the next sections
explain what that means.

The `averaging` column says how V̇O₂ was averaged. Report it with the
value, because the value depends on it.

### The peak work rate, or maximal aerobic power

`work_rate_peak` is the work rate at which the test ended. It is also
called the peak power output or the **maximal aerobic power** (W_(max)).
whippr takes it from the protocol you described, at the last breath of
the test: it is not a power measured by the ergometer.

- **In a ramp test** it is the work rate of the ramp at the moment the
  test ended: the baseline work rate plus the increase per minute times
  the minutes of ramp. Here the ramp lasted 11.3 minutes, so 20 + 25 ×
  11.3 = 303 W.

- **In a step test** the last step is often not finished. It then counts
  for the part of it that was held ([Kuipers et
  al. 1985](https://doi.org/10.1055/s-2008-1025839)):

  W\_{max} = W\_{com} + \frac{t}{T} \cdot \Delta W

  where *W_(com)* is the work rate of the last completed step, *t* the
  seconds for which the last, unfinished step was held, *T* the length
  of a step in seconds, and *ΔW* the increase of the work rate at each
  step. A test that ends with a completed step gives the work rate of
  that step. The [step test below](#step-tests) shows the calculation.

**The peak work rate depends on the protocol**, V̇O_(2max) much less. The
faster the work rate rises, the higher the work rate at which the test
ends. In 11 participants who did ramps of 5, 10, 15, 25 and 30 W/min,
the peak work rate was 262, 291, 310, 340 and 353 W, while V̇O_(2max) did
not differ (3.35 to 3.44 L/min) ([Iannetta et
al. 2019](https://doi.org/10.1152/japplphysiol.00508.2019)).
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
shows the same: its default cyclist ends a ramp of 15 W/min at 320 W and
a ramp of 30 W/min at 362 W, with the same V̇O_(2max) of 3500 mL/min:

![](vo2max_files/figure-html/ramp-rates-1.png)![](vo2max_files/figure-html/night-ramp-rates-1.png)

Why does the faster ramp lie below the slower one? Over time, V̇O₂ does
rise faster in the faster ramp, because the work rate does. But V̇O₂ lags
behind the work rate, and the faster the ramp, the more watts it falls
behind: about 1 W at 5 W/min and 15 W at 30 W/min, a lag of 7 to 29 s.
It also rises less per watt: by about 12 mL/min per watt in the slowest
ramp and 8 in the fastest ([Iannetta et
al. 2019](https://doi.org/10.1152/japplphysiol.00508.2019)). Drawn
against the work rate, the faster ramp is shifted to the right and
flatter, and it reaches the same V̇O_(2max) at a higher work rate.

So compare peak work rates between tests of the same protocol only, and
report the protocol with the value.

## Averaging changes the answer

Breath-by-breath V̇O₂ is noisy: it scatters up and down from one breath
to the next. The highest single breath is mostly noise, so the breaths
are averaged first, and the highest average is taken. The shorter the
average, the higher the result. In 84 participants tested twice,
V̇O_(2max) fell by 10% in the low-fit and by 6.7% in the trained
participants from averages of 6 to averages of 60 breaths
([Martin-Rincon et al. 2019](https://doi.org/10.1111/sms.13495)). A
later review puts the effect of the averaging at 4 to 10%
([Martin-Rincon and Calbet
2020](https://doi.org/10.3389/fphys.2020.01070)).

Here is the same test with rolling averages of 5 to 60 seconds, and of 5
to 60 breaths. A **rolling** average moves along the test one breath at
a time, so the highest one can start at any breath.

``` r

ramp_clean <- detect_outliers(ramp_test, test_type = "incremental", verbose = FALSE)

highest <- function(length, unit) {
  perform_max(ramp_clean, average_length = length, average_unit = unit, verbose = FALSE)$vo2max_absolute
}

averages <- expand_grid(unit = c("seconds", "breaths"), length = c(5, 10, 15, 20, 30, 45, 60)) |>
  mutate(vo2 = map2_dbl(length, unit, highest))
```

![](vo2max_files/figure-html/averaging-1.png)![](vo2max_files/figure-html/night-averaging-1.png)

In this test the highest V̇O₂ is 3700 mL/min with 5-s averages and 3508
mL/min with 60-s averages, 5.2% less. Averages of the same number of
seconds and of breaths give close values, as they did in the study
above.

There is no agreed length. In a survey of exercise physiologists, 30-s
averages were the most used (38%), then 60-s (18%) and 20-s (11%)
averages ([Robergs et
al. 2010](https://doi.org/10.2165/11319670-000000000-00000)). The same
authors found that a 30-s average or a 15-breath rolling average removes
most of the breath-to-breath noise, and recommend taking the highest of
these averages as V̇O_(2max). Martin-Rincon and Calbet
([2020](https://doi.org/10.3389/fphys.2020.01070)) suggest 15 to 20
breaths or seconds, as a compromise between capturing the true V̇O_(2max)
and finding a plateau. Shorter averages also find a plateau more often:
in 108 participants, a fixed plateau criterion was met in 89% of the
tests with 30-s averages and in 59% with 60-s averages ([Astorino
2009](https://doi.org/10.1111/j.1475-097X.2008.00835.x)).

The default of whippr is the highest mean of 30 consecutive seconds, as
used by [Knaier et
al. 2019](https://doi.org/10.1249/MSS.0000000000001869) and [Wagner et
al. 2020](https://doi.org/10.1249/MSS.0000000000002344). Because it is
rolling, it does not depend on where the averages start. With fixed 30-s
blocks (bins) counted from the start of the ramp, the same test gives
3514 mL/min, 27 mL/min less: the blocks do not line up with the highest
30 seconds. Change the average with `average_method`, `average_length`
and `average_unit`:

``` r

perform_max(ramp_clean, average_length = 15, average_unit = "breaths", verbose = FALSE) |>
  select(vo2max_absolute, plateau, averaging) |>
  as_table()
```

| vo2max_absolute | plateau | averaging                   |
|-----------------|---------|-----------------------------|
| 3562            | FALSE   | highest 15 breaths, rolling |

## Did V̇O₂ reach a plateau?

A **plateau** is a rise in V̇O₂ at the end of the test that is clearly
smaller than the rise before it, although the work rate keeps going up.
It is the classic sign that V̇O_(2max) was reached: the body could not
take up more oxygen. Without a plateau, the value is called
**V̇O_(2peak)**: the highest V̇O₂ of this test, which may or may not be
the maximum.

The first definition came from tests on several days: V̇O₂ had reached
its maximum when a run at a steeper grade raised it by less than 150
mL/min ([Taylor et
al. 1955](https://doi.org/10.1152/jappl.1955.8.1.73)). Applied to the
breaths at the end of a modern ramp test, such fixed cut-offs mostly
find noise. The breaths scatter so much that short stretches of any ramp
look flat, so a short window or a fixed cut-off finds “plateaus” by
chance ([Niemeyer et
al. 2020](https://doi.org/10.1007/s00421-019-04267-7)).

### The ramp test: the rise of V̇O₂ per watt

whippr follows the definition of Niemeyer et
al. ([2020](https://doi.org/10.1007/s00421-019-04267-7)). It compares
how much V̇O₂ rises for each watt added, at the end of the test and
before it:

1.  a line is fitted to V̇O₂ against work rate over the final 50 W of the
    test (`plateau_interval`). Its slope is the **final rise per watt**
    (the amber line of the plot);
2.  a second line is fitted from 200 to 60 W below the peak, and not
    before two minutes into the ramp, when V̇O₂ still lags behind the
    work rate. Its slope is the **rise per watt expected** in this test
    (the blue line);
3.  there is a plateau when the final rise is less than half of the
    expected one.

This is what the key in the lower right corner of the plot says. Under
“Rise of V̇O₂ per watt” it gives the two slopes, each with a short line
of its colour, and then the verdict:

- **before the end** (blue): each watt added raised V̇O₂ by 11.0 mL/min;
- **over the final 50 W** (amber): each watt raised it by 5.9 mL/min;
- **“More than half, so no plateau”**: half of 11.0 is 5.5, and the
  final rise is a little more than that. No plateau, by a small margin.

In 42 participants on a 30 W/min ramp, Niemeyer et al. tested this rule
over windows of 30 to 50 W. With 50-W windows and a cut-off at half of
the slope below the maximum, a “plateau” appeared by chance in 1.4% of
the windows below the maximum (10.5% with 30-W windows), and a plateau
at the end of the test in 35.7% of the participants.

Taking the expected rise from the participant’s own test, as Bruggisser
et al. ([2024](https://doi.org/10.1007/s00421-023-05388-w)) did, makes
the rule fit a steep and a shallow V̇O₂ response alike. Niemeyer et
al. ([2020](https://doi.org/10.1007/s00421-019-04267-7)) also propose a
fixed cut-off of 5 mL/min per watt, which you can give with
`plateau_cutoff = 5`. Their definition was derived for ramps of 20 to 40
W/min; whippr says so when a ramp is outside that range.

### How well does the rule work?

[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
simulates ramp tests in which the answer is known. Its cyclist has a
V̇O_(2max) of 3500 mL/min: once V̇O₂ gets there, it stays flat however
much the work rate rises. The simulated ramp ends by itself, at
exhaustion. Exhaustion comes when the work done above the critical power
(220 W) reaches a fixed amount, W′ (`w_prime`, 20 kJ by default; see
[the
simulator](https://fmmattioni.github.io/whippr/dev/articles/simulator.md)).
With a smaller W′ the cyclist stops earlier, so V̇O₂ has less time to
stay flat at its maximum. Five values of W′ give five kinds of test:

``` r

## a ramp of 25 W/min to exhaustion: it is given 20 minutes and ends by itself
simulate_ramp <- function(w_prime, seed = NULL, noise = 70) {
  simulate_vo2(
    duration = c(240, 1200), work_rate = c(20, 20), work_rate_end = c(20, 520), w_prime = w_prime, noise = noise,
    seed = seed
  )
}
analyse <- function(test) {
  vo2_max(
    test, incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25, verbose = FALSE
  )
}

## without noise: where the test ends, and for how many watts VO2 was flat at its maximum
kinds <- tibble(w_prime = c(7, 12, 13, 16, 20)) |>
  mutate(
    test = map(w_prime, \(w) simulate_ramp(w, seed = 1, noise = 0)),
    peak = map_dbl(test, \(x) attr(x, "simulation")$exhaustion$work_rate),
    reached = map_dbl(test, \(x) x |> filter(VO2_noise_free >= 3499.9) |> slice(1) |> pull(work_rate)),
    flat = peak - reached
  ) |>
  select(-test)
```

This is one simulated test with the default W′ of 20 kJ. It ends at 349
W, after V̇O₂ was flat for 55 W (the plot gives the work rate of the last
breath, taken just before exhaustion, so its peak work rate can read a
watt lower). The key now reads “Less than half, so plateau”:

``` r

plateau_test <- analyse(simulate_ramp(w_prime = 20, seed = 1))
autoplot(plateau_test)
```

![](vo2max_files/figure-html/plateau-example-1.png)![](vo2max_files/figure-html/night-plateau-example-1.png)

Now 200 tests of each kind:

``` r

found <- kinds |>
  mutate(share = map_dbl(w_prime, \(w) mean(map_lgl(1:200, \(i) analyse(simulate_ramp(w, seed = i))$plateau))))
```

| W′ of the cyclist | The test ends at | V̇O₂ is flat at its maximum over | Tests with a plateau |
|----|----|----|----|
| 7 kJ | 297 W | the final 3 W | 0% |
| 12 kJ | 320 W | the final 26 W | 5% |
| 13 kJ | 324 W | the final 30 W | 73% |
| 16 kJ | 336 W | the final 42 W | 100% |
| 20 kJ | 349 W | the final 55 W | 100% |

The rule does not find a plateau that is not there (0% of the tests in
which V̇O₂ rises to the end), and finds one that fills its window of 50 W
(100%). It turns when the flat end fills a little more than half of the
window: a flat end of 26 W is found in 5% of the tests, one of 30 W in
73%, and one of 42 W in 100%. That is where it should turn: a line
fitted over 50 W of which the last 25 W are flat has half of the slope
before. These tests are simple by design (a response with a fixed lag
and a hard ceiling), so they show how the rule behaves, not how often
measured tests end in a plateau.

In measured tests a plateau is not the rule. With suitable definitions
it is seen in about 20 to 60% of tests ([Niemeyer et
al. 2021](https://doi.org/10.1007/s40279-021-01471-4)). In 71
participants on a ramp, V̇O₂ levelled off in 12; yet on average the peak
of the ramp matched the highest V̇O₂ of a constant work rate bout to
exhaustion, in the 38 who did one ([Day et
al. 2003](https://doi.org/10.1152/japplphysiol.00024.2003)). No plateau
does not mean that the test was not maximal; it means that the test
alone cannot tell.

## Secondary criteria: RER, heart rate, lactate and RPE

Many tests show no plateau. Laboratories have therefore long used
**secondary criteria**: signs of a maximal effort at the end of the
test, used to accept the highest V̇O₂ as V̇O_(2max). You will meet them in
most papers and lab manuals, so it is worth knowing what they are, and
what they can and cannot show.

### What they are

| Criterion | What it is | Classical cut-off | Studies that used it |
|----|----|----|----|
| Highest RER (RER_(max)) | The respiratory exchange ratio, V̇CO₂ divided by V̇O₂. It is 0.7 to 1.0 at rest and rises above 1.0 late in a test, when the buffering of hydrogen ions and the heavy breathing release extra CO₂ (see [from thresholds to training zones](https://fmmattioni.github.io/whippr/dev/articles/thresholds-zones.md)). | 1.10 or more | 55 |
| Highest heart rate (HR_(max)) | The highest heart rate of the test, compared with the maximum predicted from the age, often 220 − age. | Within 10 beats/min of the predicted maximum | 16 |
| Peak blood lactate | The lactate concentration of a blood sample taken after the test. | 8 mmol/L or more | 6 |
| RPE | The rating of perceived exertion at the end of the test: how hard the effort felt, on the Borg scale from 6 to 20. | 18 or more | 5 |

The cut-offs of the table are the ones used most in 207 studies
published in four journals in 2005 and 2006 ([Midgley et
al. 2007](https://doi.org/10.2165/00007256-200737120-00002), Table I);
the last column counts the studies that used that value. Other values
were used too, for example an RER of 1.00, 1.05 or 1.15, or 85 to 100%
of the predicted maximal heart rate, and 128 of the 207 studies stated
no criterion at all.

### What `vo2_max()` reports

Give the age of the participant, and if you have them the peak lactate
and the RPE, and whippr compares the test with the cut-offs. The example
file holds neither the age, nor a lactate value, nor an RPE: the three
values below are made up to show the result.

``` r

max_criteria <- vo2_max(
  ramp,
  age = 30, # years (made up for this example)
  lactate = 9.5, # peak blood lactate after the test, mmol/L (made up)
  rpe = 19, # Borg scale, 6 to 20 (made up)
  incremental_type = "ramp",
  baseline_length = 240,
  work_rate_magic = TRUE,
  baseline_intensity = 20,
  ramp_increase = 25,
  verbose = FALSE
)

criteria <- attr(max_criteria, "secondary_criteria")

criteria |>
  mutate(met = if_else(met, "yes", "no")) |>
  as_table()
```

| criterion | value | cutoff | met | rule | source |
|----|----|----|----|----|----|
| RERmax | 1.135 | 1.1 | yes | 1.10 or more | classical |
| RERmax | 1.135 | 1.13 | yes | 1.13 or more | Wagner et al. (2020) |
| HRmax | 193 | 180 | yes | within 10 beats/min of 220 - age | classical |
| HRmax | 193 | 172.8 | yes | 96% of 210 - age or more | Wagner et al. (2020) |
| HRmax | 193 | 173.9 | yes | 93% of 208 - 0.7 x age or more | Wagner et al. (2020) |
| peak lactate | 9.5 | 8 | yes | 8 mmol/L or more | classical |
| RPE | 19 | 18 | yes | 18 or more | classical |

Each row is one criterion with one cut-off: the `value` of the test, the
`cutoff`, whether it was `met`, the cut-off in words (`rule`) and where
it comes from (`source`). The rows marked “classical” are the four
cut-offs of the table above, with 220 − age as the predicted maximal
heart rate. The rows marked “Wagner et al. (2020)” are newer cut-offs
for the RER and the heart rate that depend on the age; they are
explained below. Here 7 of the 7 cut-offs were met.

Look at what did not change: `plateau` is still FALSE, and the value is
still a V̇O_(2peak). whippr reports the secondary criteria; it does not
use them to decide what the value is called. The next section says why.

### What the evidence says

**Against: they do not show that V̇O₂ was maximal.**

- *They are reached well before V̇O_(2max).* In 8 men on a 20 W/min ramp,
  an RER of 1.10 was reached at a V̇O₂ 27% below V̇O_(2max), and 1.15 at
  16% below ([Poole et
  al. 2008](https://doi.org/10.1007/s00421-007-0596-3)). In 20 athletes,
  an RER of 1.10 was reached at a median of 95% of V̇O_(2max) and 90% of
  the predicted maximal heart rate at 87%; the lowest cut-offs they
  looked at (an RER of 1.05 and 85% of the predicted maximal heart rate)
  were met as early as 61% and 68% of V̇O_(2max) ([Midgley et
  al. 2009](https://doi.org/10.1139/H08-146)). A participant who stops
  early can therefore pass.
- *They reject tests that were maximal.* In the 8 men of Poole et al.,
  the heart rate criterion rejected 3 tests and the lactate criterion 6,
  although 5 of the 8 had shown a plateau. One reason: the maximal heart
  rate predicted from the age is a rough estimate, with a standard
  deviation of about 11 beats/min, so a test can end more than 10
  beats/min below 220 − age at a true maximum.
- *They do not tell apart tests with and without a plateau.* In 108
  participants the secondary criteria did not tell apart those who did
  and did not show a plateau ([Astorino
  2009](https://doi.org/10.1111/j.1475-097X.2008.00835.x)), and in 526
  adults aged 20 to 91 the highest RER and heart rate hardly differed
  between the two ([Wagner et
  al. 2020](https://doi.org/10.1249/MSS.0000000000002344)).
- *They depend on the age.* In the same 526 adults, a lactate of 8
  mmol/L was reached in 85% of the tests at age 20 to 39, in 57% at age
  40 to 59, in 41% at age 60 to 69, and in 9% from age 70. Blood lactate
  at the end of the test ranged from 1.7 to 16.2 mmol/L, so the authors
  give no cut-off for it.

**For: a criterion that is not met is a warning.** A low highest RER, a
heart rate far below the predicted maximum or a low RPE suggest that the
test may have stopped before the limit. For that use the cut-off must be
high enough, and the classical ones are not. Knaier et
al. ([2019](https://doi.org/10.1249/MSS.0000000000001869)) and Wagner et
al. ([2020](https://doi.org/10.1249/MSS.0000000000002344)) therefore
derived higher cut-offs from data, as the values that nearly all maximal
tests reach. In 70 trained young men, every test reached an RER of 1.10
and an RPE of 19, and 99% reached 95% of the maximal heart rate
predicted from the age ([Knaier et al.
2019](https://doi.org/10.1249/MSS.0000000000001869)). Wagner et al.
([2020](https://doi.org/10.1249/MSS.0000000000002344), Table 2) give the
values that 90% of the tests with a plateau reached, by age:

| Age (years) | Highest RER, at least | Highest heart rate, of 210 − age | Highest heart rate, of 208 − 0.7 × age |
|----|----|----|----|
| 20 to 39 | 1.13 | 96% | 93% |
| 40 to 59 | 1.10 | 99% | 92% |
| 60 to 69 | 1.06 | 99% | 89% |

These are the rows marked “Wagner et al. (2020)” in the result of
[`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md),
reported for ages 20 to 69. They come from ramp tests of 6 to 18 minutes
on a cycle ergometer with 30-s averages. On a treadmill the heart rate
and the RER differ, and from age 70 the values spread so much that no
cut-off could be recommended.

**What to do.** Report the secondary criteria with the test, as a
description of the effort. Read a criterion that is not met as a reason
to look at the test again, or to repeat it. Do not read criteria that
are met as proof: meeting them lowers the risk of accepting a test that
stopped early, but it does not show that V̇O₂ was maximal ([Knaier et
al. 2019](https://doi.org/10.1249/MSS.0000000000001869); [Wagner et al.
2020](https://doi.org/10.1249/MSS.0000000000002344)). For that, the test
needs a plateau or a [verification bout](#a-verification-bout).

## Step tests

In a step test the work rate rises in steps instead of a smooth ramp.
The example step test starts with 2 minutes at 0 W, then 3-minute steps
from 50 W, 25 W higher each time. This file names its columns in German
(`HF` is the heart rate).

``` r

step <- read_data(system.file("step_cortex.xlsx", package = "whippr"))

step_max <- vo2_max(
  step,
  vo2_column = "V'O2 (STPD)",
  vo2_relative_column = "V'O2/kg",
  heart_rate_column = "HF",
  rer_column = "R",
  incremental_type = "step",
  baseline_length = 120,
  work_rate_magic = TRUE,
  baseline_intensity = 0,
  step_start = 50,
  step_increase = 25,
  step_length = 180
)
#> Outliers found (local band of 3 standard deviations):
#>   16 in the test
#> VO2peak (no plateau): 3.045 L/min (highest 30 s, rolling).
#> The last step was not completed: the plateau was looked for in the steps before it.
#> The test lasted 27.3 min: 8 to 12 min are usually recommended, and tests of 5 to 26 min have given the same VO2max (Poole and Jones, 2017).

step_max |>
  select(vo2max_absolute, work_rate_peak, heart_rate_max, rer_max, plateau, final_increase, expected_increase, test_duration) |>
  as_table()
```

| vo2max_absolute | work_rate_peak | heart_rate_max | rer_max | plateau | final_increase | expected_increase | test_duration |
|----|----|----|----|----|----|----|----|
| 3.045 | 252.2 | 171 | 1.184 | FALSE | 0.2254 | 0.2164 | 1636 |

``` r


autoplot(step_max)
```

![](vo2max_files/figure-html/vo2max-step-1.png)![](vo2max_files/figure-html/night-vo2max-step-1.png)

On the x-axis the work rate is **linearised**: a straight line through
the work rates at the end of each step, so that a step test can be drawn
like a ramp. That is why the first breaths sit at 25 W, one increase
below the first step of 50 W.

A few breaths near 100 W read close to zero, a short gap in the
recording. The band of
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
widened around them and kept them. They are far from the end of the
test, so the highest value does not change, but look at the breaths
before you trust a test (see [cleaning breath-by-breath
data](https://fmmattioni.github.io/whippr/dev/articles/cleaning.md)).

Two things differ from a ramp test.

**The peak work rate.** The last step was held for 16 of its 180
seconds, so it counts for that part only, with the formula of Kuipers et
al. ([1985](https://doi.org/10.1055/s-2008-1025839)) given
[above](#the-peak-work-rate-or-maximal-aerobic-power): the last
completed step was 250 W, so the peak work rate is 250 + 16/180 × 25 =
252.2 W.

**The plateau.** whippr takes the mean V̇O₂ of the last minute of each
completed step. There is a plateau when the rise from the next-to-last
to the last completed step is less than half of the mean rise between
the steps before. This is the classic comparison of Taylor et
al. ([1955](https://doi.org/10.1152/jappl.1955.8.1.73)) with a cut-off
taken from the test itself. It is done only for steps of at least 25 W
and one minute, close to the condition that Niemeyer et
al. ([2020](https://doi.org/10.1007/s00421-019-04267-7)) set for step
tests (25 W and 50 s). Unlike the ramp rule, it has not been tested in a
study. Here the last rise was 0.225 L/min, against 0.216 on average
before: no plateau.

This test lasted 27.3 minutes, and
[`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
said so. Tests of 8 to 12 minutes are usually recommended, but that
advice was made for finding the gas exchange threshold (the V̇O₂ above
which lactate builds up in the blood, as estimated from the breathing):
tests of 5 to 26 minutes have given the same V̇O_(2max) ([Poole and Jones
2017](https://doi.org/10.1152/japplphysiol.01063.2016)).

## When the file holds the recovery

Many files go on after the test, into the recovery. The breaths of the
recovery must not count as the test: they would lengthen it and raise
the peak work rate, and they may hold the highest heart rate. whippr
therefore looks for the end of the test in the file. It looks in this
order, and stops at the first thing it finds:

1.  **A marker.** An event that the cart wrote into the file, or a text
    column such as a phase column, that says recovery, cool-down, or the
    end or stop of the test. The test ends there.
2.  **A measured work rate.** A column in watts that changes during the
    test. The test ends at the last breath before the work rate falls,
    after its highest value, below the middle of its range.
3.  **V̇O₂.** The 30-s rolling average of V̇O₂ falls more than 20% below
    its highest value and stays there to the end of the file. The test
    then ends at the start of the last 30 s whose average was still
    within 5% of the highest.

A message says what was found. Here is a simulated ramp test of 25 W/min
that ends in exhaustion and is followed by 5 minutes of recovery at 20
W. The simulated file has a work rate column, so the end is found from
it:

``` r

with_recovery <- simulate_vo2(
  duration = c(240, 1200, 300), # baseline, a ramp given 20 minutes, recovery
  work_rate = c(20, 20, 20),
  work_rate_end = c(20, 520, 20),
  seed = 1
)
#> Exhaustion at 1030 s, at 349 W: the work done above the critical power (220 W) reached W' (20 kJ). The simulation goes on with the next block at or below the critical power.

by_work_rate <- with_recovery |>
  incremental_normalize(
    incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25
  )
#> The test ends at 1029 s of the file: the work rate of the file (`work_rate`) falls after it. The breaths after it are the recovery. Give `test_end` to set it yourself.
```

The first message comes from the simulator: it knows when exhaustion
came. The second comes from
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md),
which had to find it. Many files have no marker and no work rate column.
Take the column away, and the end is found from V̇O₂ alone:

``` r

by_vo2 <- with_recovery |>
  select(-work_rate) |>
  incremental_normalize(
    incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25
  )
#> The test ends at 1032 s of the file: the 30-s average of VO2 (`VO2`) falls more than 20% below its highest value after it and stays there, a rule of whippr (see `?incremental_normalize`). The breaths after it are the recovery. Give `test_end` to set it yourself.
```

![](vo2max_files/figure-html/recovery-figure-1.png)![](vo2max_files/figure-html/night-recovery-figure-1.png)

Exhaustion came at 1030 s of the file. The work rate column gave 1029 s
and V̇O₂ gave 1032 s. The rule on V̇O₂ is the weakest of the three: V̇O₂
does not drop at the very second exercise stops, and the breaths are
noisy, so the end it finds is an estimate. In 90 simulated tests (three
protocols, 30 seeds each) it came within 5 s of the simulated end, about
2 W of peak work rate in a ramp of 25 W/min, and it needs about 40 s of
recovery in the file (see
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)).
The words looked for in a marker and the cut-offs of rules 2 and 3 are
choices of whippr, not of a paper.

**`test_end` overrides the search.** When you know when the test ended,
give it, in the time of the file.
[`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
passes it on to
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md):

``` r

max_given <- vo2_max(
  with_recovery,
  incremental_type = "ramp",
  baseline_length = 240,
  test_end = 1030, # the ramp stopped 1030 s into the file
  work_rate_magic = TRUE,
  baseline_intensity = 20,
  ramp_increase = 25,
  verbose = FALSE
)
```

The table compares the result for the three ends of this file. Its last
row shows what happens when the recovery is counted as the test (the end
of the file is given as `test_end`):

| The end of the test | The test lasted | Peak work rate | Highest V̇O₂ | Plateau |
|----|----|----|----|----|
| given with test_end | 13.1 min | 349 W | 3523 mL/min | yes |
| found from the work rate | 13.1 min | 349 W | 3523 mL/min | yes |
| found from V̇O₂ | 13.2 min | 349 W | 3523 mL/min | yes |
| the recovery counted as the test | 18.1 min | 473 W | 3523 mL/min | no |

With the recovery counted as the test, the peak work rate reads 473 W
instead of 349 W, because the ramp is extended to the end of the file,
and the plateau is no longer found. With the end found or given, the
breaths of the recovery are kept in the data, marked as `recovery` in
`protocol_phase`, and left out of the highest values and of the plateau
test.

## A verification bout

A **verification bout** is a bout at a constant, high work rate, done to
exhaustion after the incremental test (or on another day). If V̇O₂ in the
bout does not go higher than in the test, the test is taken as maximal.

There is no agreed rule for when a test is verified. The rule used most
is that the V̇O₂ of the bout is not more than 3% above the V̇O₂ of the
test; 2%, 5% and absolute differences are also used. Across 54 studies
the two values did not differ on average (0.03 L/min, 95% CI -0.01 to
0.06) ([Costa et
al. 2021](https://doi.org/10.1371/journal.pone.0247057)). Whether the
bout is needed is debated: Poole and Jones
([2017](https://doi.org/10.1152/japplphysiol.01063.2016)) recommend it,
while in 61 healthy men it added nothing to the ramp test ([Murias et
al. 2018](https://doi.org/10.3389/fphys.2018.00143)), and in trained
adults it added little ([Wagner et
al. 2021](https://doi.org/10.1371/journal.pone.0245306); [Bruggisser et
al. 2024](https://doi.org/10.1007/s00421-023-05388-w)).

[`vo2_verification()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_verification.md)
finds the highest V̇O₂ of the bout, averaged as in the test, and compares
the two. Here is a simulated bout for the example test: 5 minutes of
warm-up at 100 W, then 300 W to exhaustion. The simulated cyclist is
given the V̇O_(2max) of the example test, so the bout can reach the same
maximum by construction: the example shows how the comparison works, not
that the test was maximal.

``` r

bout <- simulate_vo2(
  duration = c(300, 600), # the bout is given 10 minutes and ends by itself, at exhaustion
  work_rate = c(100, 300),
  vo2max = max_test$vo2max_absolute,
  seed = 3
)

verification <- vo2_verification(bout, vo2max = max_test, bout_start = 300)
verification |>
  select(vo2max_incremental, vo2_verification, difference_percent, bout_duration, verified) |>
  as_table()
```

| vo2max_incremental | vo2_verification | difference_percent | bout_duration | verified |
|----|----|----|----|----|
| 3541 | 3580 | 1.099 | 249.5 | TRUE |

![](vo2max_files/figure-html/verification-plot-1.png)![](vo2max_files/figure-html/night-verification-plot-1.png)

The simulated cyclist held 300 W for 250 s. The bout reached 3580
mL/min, +1.1% against the test: not more than 3% above it, so the test
is verified. The `tolerance` argument sets another cut-off, and the
`difference` column lets you apply any rule.

A short bout proves little. V̇O₂ needs time to reach its maximum, and
bouts that last 2 to 3 minutes should be adequate ([Schaun
2017](https://doi.org/10.1186/s40798-017-0112-1)). Cut the same bout at
100 s, and whippr warns that a lower value does not confirm the test:

``` r

short_bout <- vo2_verification(bout, vo2max = max_test, bout_start = 300, bout_end = 400)
short_bout |>
  select(vo2_verification, difference_percent, bout_duration, verified) |>
  as_table()
```

| vo2_verification | difference_percent | bout_duration | verified |
|------------------|--------------------|---------------|----------|
| 3438             | -2.926             | 100           | NA       |

Here `verified` is NA: a bout shorter than 2 minutes that stays below
the test can neither confirm nor reject it.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Averaging | Take the highest 30-s rolling mean (the default), and report the averaging with the value. | V̇O_(2max) falls by 6.7 to 10% from 6- to 60-breath averages; 30-s or 15-breath averages remove most noise. | Single study, n = 84 ([Martin-Rincon et al. 2019](https://doi.org/10.1111/sms.13495)); review ([Robergs et al. 2010](https://doi.org/10.2165/11319670-000000000-00000)) |
| Comparing tests | Use the same averaging in every test you compare. | Averages of the same length in seconds or breaths agree closely. | Single study, n = 84 ([Martin-Rincon et al. 2019](https://doi.org/10.1111/sms.13495)) |
| Peak work rate | Compare it between tests of the same protocol only. Count an unfinished step for the part that was held. | 262 to 353 W in ramps of 5 to 30 W/min, with the same V̇O_(2max). | Single study, n = 11 ([Iannetta et al. 2019](https://doi.org/10.1152/japplphysiol.00508.2019)); the formula for steps is from [Kuipers et al. 1985](https://doi.org/10.1055/s-2008-1025839) |
| Plateau, ramp | Compare the rise of V̇O₂ per watt over the final 50 W with half of the rise before it in the same test. | 1.4% false plateaus below the maximum; a plateau in 35.7% of tests. | Single study, n = 42 ([Niemeyer et al. 2020](https://doi.org/10.1007/s00421-019-04267-7)); simulation |
| Plateau, steps | Treat the step rule as a guide. | No study has tested it. | None found |
| No plateau | Report V̇O_(2peak); do not call the test submaximal for that reason alone. | A plateau is seen in about 20 to 60% of tests; on average the peak matched a constant work rate bout. | Review ([Niemeyer et al. 2021](https://doi.org/10.1007/s40279-021-01471-4)); single study, n = 71 ([Day et al. 2003](https://doi.org/10.1152/japplphysiol.00024.2003)) |
| Secondary criteria | Report RER, heart rate, lactate and RPE. Read a criterion that is not met as a warning; do not read criteria that are met as proof of V̇O_(2max). | RER 1.10 was reached 27% below V̇O_(2max); the heart rate and lactate criteria rejected tests with a plateau; cut-offs derived from data depend on the age. | Single studies, n = 8 ([Poole et al. 2008](https://doi.org/10.1007/s00421-007-0596-3)), n = 20 ([Midgley et al. 2009](https://doi.org/10.1139/H08-146)), n = 70 ([Knaier et al. 2019](https://doi.org/10.1249/MSS.0000000000001869)) and n = 526 ([Wagner et al. 2020](https://doi.org/10.1249/MSS.0000000000002344)) |
| The recovery | Check the message that says where the test ended; give `test_end` when you know it. | The end found from V̇O₂ came within 5 s of the simulated end. | Simulation; the rules are choices of whippr |
| Verification | If you do a bout, let it last at least 2 to 3 minutes; 3% is the usual cut-off. | No difference on average between bout and test across 54 studies. | Meta-analysis ([Costa et al. 2021](https://doi.org/10.1371/journal.pone.0247057)); review ([Schaun 2017](https://doi.org/10.1186/s40798-017-0112-1)) |

## References

Astorino TA. Alterations in VO2max and the VO2 plateau with manipulation
of sampling interval. Clin Physiol Funct Imaging. 2009;29(1):60-67.
[doi:10.1111/j.1475-097X.2008.00835.x](https://doi.org/10.1111/j.1475-097X.2008.00835.x)

Bruggisser F, Wagner J, Niemeyer M, Schoch R, Schwendinger F,
Schmidt-Trucksäss A, et al. A verification phase adds little value to
the determination of maximum oxygen uptake in well-trained adults. Eur J
Appl Physiol. 2024;124(6):1669-1681.
[doi:10.1007/s00421-023-05388-w](https://doi.org/10.1007/s00421-023-05388-w)

Costa VAB, Midgley AW, Carroll S, Astorino TA, de Paula T, Farinatti P,
et al. Is a verification phase useful for confirming maximal oxygen
uptake in apparently healthy adults? A systematic review and
meta-analysis. PLoS One. 2021;16(2):e0247057.
[doi:10.1371/journal.pone.0247057](https://doi.org/10.1371/journal.pone.0247057)

Day JR, Rossiter HB, Coats EM, Skasick A, Whipp BJ. The maximally
attainable VO2 during exercise in humans: the peak vs. maximum issue. J
Appl Physiol. 2003;95(5):1901-1907.
[doi:10.1152/japplphysiol.00024.2003](https://doi.org/10.1152/japplphysiol.00024.2003)

Iannetta D, de Almeida Azevedo R, Keir DA, Murias JM. Establishing the
VO2 versus constant-work-rate relationship from ramp-incremental
exercise: simple strategies for an unsolved problem. J Appl Physiol.
2019;127(6):1519-1527.
[doi:10.1152/japplphysiol.00508.2019](https://doi.org/10.1152/japplphysiol.00508.2019)

Knaier R, Niemeyer M, Wagner J, Infanger D, Hinrichs T, Klenk C, et
al. Which cutoffs for secondary VO2max criteria are robust to diurnal
variations? Med Sci Sports Exerc. 2019;51(5):1006-1013.
[doi:10.1249/MSS.0000000000001869](https://doi.org/10.1249/MSS.0000000000001869)

Kuipers H, Verstappen FTJ, Keizer HA, Geurten P, van Kranenburg G.
Variability of aerobic performance in the laboratory and its physiologic
correlates. Int J Sports Med. 1985;6(4):197-201.
[doi:10.1055/s-2008-1025839](https://doi.org/10.1055/s-2008-1025839)

Martin-Rincon M, Calbet JAL. Progress update and challenges on VO2max
testing and interpretation. Front Physiol. 2020;11:1070.
[doi:10.3389/fphys.2020.01070](https://doi.org/10.3389/fphys.2020.01070)

Martin-Rincon M, González-Henríquez JJ, Losa-Reyna J, Perez-Suarez I,
Ponce-González JG, de La Calle-Herrero J, et al. Impact of data
averaging strategies on VO2max assessment: mathematical modeling and
reliability. Scand J Med Sci Sports. 2019;29(10):1473-1488.
[doi:10.1111/sms.13495](https://doi.org/10.1111/sms.13495)

Midgley AW, Carroll S, Marchant D, McNaughton LR, Siegler J. Evaluation
of true maximal oxygen uptake based on a novel set of standardized
criteria. Appl Physiol Nutr Metab. 2009;34(2):115-123.
[doi:10.1139/H08-146](https://doi.org/10.1139/H08-146)

Midgley AW, McNaughton LR, Polman R, Marchant D. Criteria for
determination of maximal oxygen uptake: a brief critique and
recommendations for future research. Sports Med. 2007;37(12):1019-1028.
[doi:10.2165/00007256-200737120-00002](https://doi.org/10.2165/00007256-200737120-00002)

Murias JM, Pogliaghi S, Paterson DH. Measurement of a true VO2max during
a ramp incremental test is not confirmed by a verification phase. Front
Physiol. 2018;9:143.
[doi:10.3389/fphys.2018.00143](https://doi.org/10.3389/fphys.2018.00143)

Niemeyer M, Bergmann TGJ, Beneke R. Oxygen uptake plateau: calculation
artifact or physiological reality? Eur J Appl Physiol.
2020;120(1):231-242.
[doi:10.1007/s00421-019-04267-7](https://doi.org/10.1007/s00421-019-04267-7)

Niemeyer M, Knaier R, Beneke R. The oxygen uptake plateau—a critical
review of the frequently misunderstood phenomenon. Sports Med.
2021;51(9):1815-1834.
[doi:10.1007/s40279-021-01471-4](https://doi.org/10.1007/s40279-021-01471-4)

Poole DC, Jones AM. Measurement of the maximum oxygen uptake VO2max:
VO2peak is no longer acceptable. J Appl Physiol. 2017;122(4):997-1002.
[doi:10.1152/japplphysiol.01063.2016](https://doi.org/10.1152/japplphysiol.01063.2016)

Poole DC, Wilkerson DP, Jones AM. Validity of criteria for establishing
maximal O2 uptake during ramp exercise tests. Eur J Appl Physiol.
2008;102(4):403-410.
[doi:10.1007/s00421-007-0596-3](https://doi.org/10.1007/s00421-007-0596-3)

Robergs RA, Dwyer D, Astorino T. Recommendations for improved data
processing from expired gas analysis indirect calorimetry. Sports Med.
2010;40(2):95-111.
[doi:10.2165/11319670-000000000-00000](https://doi.org/10.2165/11319670-000000000-00000)

Schaun GZ. The maximal oxygen uptake verification phase: a light at the
end of the tunnel? Sports Med Open. 2017;3(1):44.
[doi:10.1186/s40798-017-0112-1](https://doi.org/10.1186/s40798-017-0112-1)

Taylor HL, Buskirk E, Henschel A. Maximal oxygen intake as an objective
measure of cardio-respiratory performance. J Appl Physiol.
1955;8(1):73-80.
[doi:10.1152/jappl.1955.8.1.73](https://doi.org/10.1152/jappl.1955.8.1.73)

Wagner J, Niemeyer M, Infanger D, Hinrichs T, Guerra C, Klenk C, et
al. Verification-phase tests show low reliability and add little value
in determining VO2max in young trained adults. PLoS One.
2021;16(1):e0245306.
[doi:10.1371/journal.pone.0245306](https://doi.org/10.1371/journal.pone.0245306)

Wagner J, Niemeyer M, Infanger D, Hinrichs T, Streese L, Hanssen H, et
al. New data-based cutoffs for maximal exercise criteria across the
lifespan. Med Sci Sports Exerc. 2020;52(9):1915-1923.
[doi:10.1249/MSS.0000000000002344](https://doi.org/10.1249/MSS.0000000000002344)
