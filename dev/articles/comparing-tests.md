# Comparing two tests

An athlete trains for eight weeks, and the V̇O_(2max) of the second test
is 5% higher than that of the first. Did fitness improve? Not
necessarily: two tests of the same athlete differ a little even when
nothing changed. This article explains that **noise** of a test, where
its size comes from, how a lab can measure its own, and how
[`incremental_compare()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_compare.md)
uses it to tell a real change from a chance difference.

``` r

library(whippr)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(gt)

## the colours of the whippr plots, for the figures of this article
colours <- whippr_colours()
```

## Two tests never agree exactly

Test the same athlete twice in one week, with the same protocol, and the
two V̇O_(2max) values will not be the same. Three things move them:

- **the athlete**: sleep, food, the training of the days before,
  motivation on the day;
- **the equipment**: the calibration of the analyser and the ergometer;
- **the analysis**: which breaths fall into the highest 30 seconds.

The size of this noise has a name: the **typical error**. It is the
standard deviation of the values that one athlete would give if the same
test were repeated many times while fitness did not change ([Hopkins
2000](https://doi.org/10.2165/00007256-200030010-00001)). As a
percentage of the value, it is the **coefficient of variation** (CV).
The figure shows what a typical error of 2.5% means for an athlete whose
V̇O_(2max), without noise, is 3300 mL/min: 30 tests, drawn at random,
with nothing changed between them.

![](comparing-tests_files/figure-html/same-athlete-1.png)![](comparing-tests_files/figure-html/night-same-athlete-1.png)

Each dot is one test. 77% of them lie within one typical error of 3300
mL/min (about two thirds are expected to), and they range from 3173 to
3409 mL/min. Pick any two dots: that is what a “before” and an “after”
look like when training did nothing.

A difference between two tests holds the error of both. Errors add up as
variances, so the difference of two tests scatters by √2 × the typical
error, about 1.4 times the scatter of one test ([Hopkins
2000](https://doi.org/10.2165/00007256-200030010-00001)). This is the
noise that a change has to beat.

## Where the default noise comes from

[`incremental_compare()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_compare.md)
needs the CV of each measure. Its defaults come from studies that
repeated the test a few days or weeks apart, in participants whose
fitness did not change:

| Measure | Default CV | Measured in | Evidence |
|----|----|----|----|
| V̇O_(2max) (mL/min) | 2.5% | 13 young athletes, cycling ramps of 20 to 25 W/min, highest 30 s, on two days at the same time of day | Single study, n = 13 ([Knaier et al. 2019](https://doi.org/10.1249/MSS.0000000000001869), Table 3) |
| V̇O_(2max) (mL/kg/min) | 2.5% | 2.0 and 2.5% in two groups of 9 participants of the same fitness, with 30-s averages | Single study, n = 18 ([Martin-Rincon et al. 2019](https://doi.org/10.1111/sms.13495), Table 4) |
| Peak work rate | 1.7% | the 13 athletes above | Single study, n = 13 ([Knaier et al. 2019](https://doi.org/10.1249/MSS.0000000000001869), Table 3) |
| Gas exchange threshold (GET) | 6.8% | V̇O₂ at the V-slope threshold, 20 trained male cyclists, ramp of 25 W/min, 48 h apart | Single study, n = 20 ([Amann et al. 2004](https://doi.org/10.1249/01.MSS.0000142305.18543.34), Table 5) |
| Respiratory compensation point (RCP) | 5.7% | V̇O₂ at the RCP, 10 active women, ramp of 30 W/min, 4 weeks apart | Single study, n = 10 ([Caen et al. 2022](https://doi.org/10.1007/s00421-022-04942-2), Table 3) |

Three things to know about these numbers:

- **The thresholds are noisier than V̇O_(2max).** They are found by eye
  on noisy breaths, so the same athlete gives a threshold that moves
  more from test to test.
- **They are rough guides.** Each comes from one small group. Other
  studies found other values for V̇O_(2max): 2.7% in the cyclists of
  Amann et al.
  ([2004](https://doi.org/10.1249/01.MSS.0000142305.18543.34)); 2.2% in
  11 endurance-trained participants tested twice on the same day, and
  6.8% in 62 participants of a wide range of fitness tested at least 48
  h apart ([Martin-Rincon et
  al. 2019](https://doi.org/10.1111/sms.13495)); 5.6% in 5 trained
  runners over 8 to 20 tests in 2 to 4 weeks ([Katch et
  al. 1982](https://doi.org/10.1249/00005768-198201000-00004)); and 7.9%
  on average (4.2 to 11.4%) in 10 active men tested every week for 9 to
  12 months ([Kuipers et
  al. 1985](https://doi.org/10.1055/s-2008-1025839)). The longer the
  time between the tests and the more varied the group, the larger the
  noise.
- **Most of it is the athlete, not the equipment.** In the runners of
  Katch et al., biological variation accounted for 90% or more of the
  variation between tests, and the error of the equipment for less than
  10%.

The help page of
[`incremental_compare()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_compare.md)
lists more values.

## Measuring the noise of your own lab

The best CV is the one of your own lab: your cart, your protocol, your
averaging and your participants. To measure it:

1.  Test a group of participants twice, a few days apart, while their
    fitness does not change: the same protocol, the same equipment, the
    same time of day.
2.  For each participant, take the difference between the two tests.
3.  The typical error is the standard deviation of these differences
    divided by √2 ([Hopkins
    2000](https://doi.org/10.2165/00007256-200030010-00001)). The
    division undoes what the last section described: each difference
    holds the error of two tests.
4.  The CV is the typical error as a percentage of the mean of all the
    tests.

Here are ten made-up participants, each tested twice. Their V̇O_(2max) is
drawn with a typical error of 3%, so we know what the calculation should
find:

``` r

set.seed(3)
retest <- tibble(participant = 1:10, true_vo2max = round(runif(10, 2600, 4400))) |>
  mutate(
    test_1 = true_vo2max * (1 + rnorm(10, 0, 0.03)),
    test_2 = true_vo2max * (1 + rnorm(10, 0, 0.03))
  )

reliability <- retest |>
  mutate(difference = test_2 - test_1) |>
  summarise(
    participants = n(),
    mean_change = mean(difference),
    typical_error = sd(difference) / sqrt(2),
    cv = 100 * typical_error / mean(c(test_1, test_2))
  )
reliability
#> # A tibble: 1 × 4
#>   participants mean_change typical_error    cv
#>          <int>       <dbl>         <dbl> <dbl>
#> 1           10       -41.3          91.5  2.70
```

The typical error is 91 mL/min, a CV of 2.7%, where 3% was put in. Two
more things to read:

- **The mean change** (-41 mL/min here) should be close to zero. A
  second test that is higher in most participants is a sign of learning
  the test, or of a drift of the equipment, and not of noise. The
  standard deviation of the differences leaves that shift out ([Hopkins
  2000](https://doi.org/10.2165/00007256-200030010-00001)).
- **A CV from ten participants is itself uncertain.** With 9 degrees of
  freedom (the number of participants minus one), its 90% confidence
  interval runs from 0.73 to 1.65 times the value: here from 2.0 to
  4.4%. This is not special to made-up data: the CV of the RCP in the
  table above, from 10 participants, is 5.7% with a 95% confidence
  interval of 3.9 to 10.6% ([Caen et
  al. 2022](https://doi.org/10.1007/s00421-022-04942-2)). Hopkins
  ([2000](https://doi.org/10.2165/00007256-200030010-00001)) asks for
  about 50 participants and three tests each for a precise value. Few
  labs can do that. A CV from a handful of your own participants is
  still a fair check of whether the published values fit your lab.

Give your CV to
[`incremental_compare()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_compare.md)
with `cv`, for example `cv = c(vo2max_absolute = 3)`. One number, such
as `cv = 3`, is used for every measure.

## A worked example: before and after training

Here are two simulated ramp tests of the same cyclist, before and after
a training block. Training raised V̇O_(2max) from 3300 to 3550 mL/min,
the gas exchange threshold from 140 to 155 W and the critical power from
205 to 225 W. Each test is a ramp of 25 W/min that ends by itself, at
exhaustion (see [a V̇O₂ simulator for
teaching](https://fmmattioni.github.io/whippr/dev/articles/simulator.md)).

``` r

## a ramp test of the simulated cyclist: 4 min at 20 W, then 25 W/min.
## It is given 20 min and ends by itself, at exhaustion
ramp_test <- function(vo2max, get, cp, seed) {
  simulate_vo2(
    duration = c(240, 1200), work_rate = c(20, 20), work_rate_end = c(20, 520),
    vo2max = vo2max, work_rate_get = get, work_rate_cp = cp, seed = seed
  ) |>
    vo2_max(
      incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE,
      baseline_intensity = 20, ramp_increase = 25, verbose = FALSE
    )
}

before <- ramp_test(vo2max = 3300, get = 140, cp = 205, seed = 1)
after <- ramp_test(vo2max = 3550, get = 155, cp = 225, seed = 2)

## The simulator has no VCO2 or ventilation, so the thresholds cannot be found from its breaths.
## Here they are the VO2 that the model gives at each threshold: 10 mL/min per watt up to the GET
## and 14.2 above it (see ?simulate_vo2)
unloaded <- 5.89 * 70 + 140 # the VO2 of cycling at 0 W
thresholds <- function(get, cp) {
  c(GET = unloaded + 10 * get, RCP = unloaded + 10 * get + 14.2 * (cp - get))
}

comparison <- incremental_compare(
  before, after,
  thresholds_before = thresholds(140, 205),
  thresholds_after = thresholds(155, 225)
)
```

[`incremental_compare()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_compare.md)
takes the two results of
[`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
(or
[`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)),
and the V̇O₂ at the thresholds that you found in each test. It returns
one row per measure:

``` r

comparison |>
  gt() |>
  fmt_number(columns = c(before, after, change, change_low, change_high), decimals = 0) |>
  fmt_number(columns = c(change_percent, cv), decimals = 1) |>
  cols_merge(columns = c(change_low, change_high), pattern = "{1} to {2}") |>
  cols_hide(columns = c(noise, ratio)) |> # the subject of the next section
  cols_label(
    measure = "Measure", before = "Before", after = "After", change = "Change",
    change_percent = "Change (%)", change_low = "90% interval of the change", cv = "CV (%)",
    verdict = "Verdict"
  ) |>
  gt_whippr()
```

| Measure | Before | After | Change | Change (%) | 90% interval of the change | CV (%) | Verdict |
|----|----|----|----|----|----|----|----|
| vo2max_absolute | 3,334 | 3,578 | 244 | 7.3 | 50 to 438 | 2.5 | beyond the noise |
| work_rate_peak | 334 | 354 | 20 | 6.0 | 7 to 33 | 1.7 | beyond the noise |
| GET | 1,952 | 2,102 | 150 | 7.7 | −159 to 459 | 6.8 | within the noise |
| RCP | 2,875 | 3,096 | 221 | 7.7 | −160 to 602 | 5.7 | within the noise |

V̇O_(2max) and the thresholds are in mL/min, and the peak work rate
(`work_rate_peak`) in W. The relative V̇O_(2max) is missing because the
simulated tests hold no body mass. How to read each row:

**The change.** The value `before`, the value `after`, their difference,
and the difference as a percentage of the value before.

**The interval.** The change, give or take what two tests differ by when
nothing changed. For 90% (`level = 0.9`) it is the change ± 1.645 × √2 ×
CV × the value before. For V̇O_(2max) that is 244 ± 194 mL/min: from 50
to 438 mL/min. In plain words: if the athlete had not changed at all, a
difference as large as the one seen would be rare when zero lies outside
the interval, and unremarkable when zero lies inside it.

**The verdict.** A change is **beyond the noise** when the whole
interval lies on one side of zero, and **within the noise** when the
interval includes zero. Here V̇O_(2max) rose by 7.3%, and its whole
interval is above zero: beyond the noise. The GET rose by a similar
7.7%, but with its larger CV the interval runs from -159 to 459 mL/min
and includes zero: within the noise.

## The change against its noise

How strong is each change? A natural way to say it is as a
**signal-to-noise ratio**: the change divided by the noise. The noise is
what two tests differ by when nothing changed, √2 × the typical error.
[`incremental_compare()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_compare.md)
gives both: `noise` (√2 × CV × the value before) and `ratio` (the change
divided by that noise). One more column is added here, the smallest
change that lies beyond the noise:

``` r

signal <- comparison |>
  ## the smallest change (%) that lies beyond the noise at 90%
  mutate(clear_from = qnorm(0.95) * sqrt(2) * cv)

signal |>
  select(measure, change, noise, ratio, clear_from, verdict) |>
  gt() |>
  fmt_number(columns = c(change, noise), decimals = 0) |>
  fmt_number(columns = c(ratio, clear_from), decimals = 1) |>
  cols_label(
    measure = "Measure", change = "Change", noise = "Noise", ratio = "Change / noise",
    clear_from = "Beyond the noise from (%)", verdict = "Verdict"
  ) |>
  gt_whippr()
```

| Measure | Change | Noise | Change / noise | Beyond the noise from (%) | Verdict |
|----|----|----|----|----|----|
| vo2max_absolute | 244 | 118 | 2.1 | 5.8 | beyond the noise |
| work_rate_peak | 20 | 8 | 2.5 | 4.0 | beyond the noise |
| GET | 150 | 188 | 0.8 | 15.8 | within the noise |
| RCP | 221 | 232 | 1.0 | 13.3 | within the noise |

The change in V̇O_(2max) is 2.1 times its noise; the change in the GET,
0.8 times. How to read the ratio:

- **When nothing changed**, the ratio is a random number around zero. It
  lies beyond ±1 in 32% of comparisons, beyond ±1.645 in 10%, and beyond
  ±2 in 4.6%. A ratio of 1 is therefore nothing to act on, and a ratio
  of 2 or more is rare without a real change.
- **The verdict is a cut on this ratio.** At the default 90%, “beyond
  the noise” means a ratio beyond ±1.645; at 95% (`level = 0.95`),
  beyond ±1.96.
- **The last column turns it around**: the smallest change that can be
  told from the noise with one test before and one after. For V̇O_(2max)
  it is 5.8%, for the peak work rate 4.0%, and for the thresholds 13.3
  and 15.8%. Statisticians call it the minimal detectable change
  ([Sainani 2017](https://doi.org/10.1016/j.pmrj.2017.05.001), who
  writes it at 95% as 1.96 × √2 × the standard error of measurement, her
  name for the typical error). Hopkins
  ([2000](https://doi.org/10.2165/00007256-200030010-00001)) found the
  95% limit too strict for decisions about one athlete and suggested 1.5
  to 2.0 typical errors. The default of 90% sits between the two, at 2.3
  typical errors. A threshold has to move a long way before one pair of
  tests can show it.

The sister package lactater reports the same two numbers for lactate
thresholds, as the columns `noise` and `ratio` of its `compare_tests()`.
[`incremental_compare()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_compare.md)
returns them under the same names. Only `clear_from` is computed here,
from the CV.

The figure puts each change on its noise. The grey band is where 90% of
changes fall when nothing changed; a dot outside the band is beyond the
noise.

``` r

names_to_show <- c(
  vo2max_absolute = "VO2max", work_rate_peak = "Peak work rate", GET = "Gas exchange threshold",
  RCP = "Respiratory compensation point"
)

signal |>
  mutate(
    name = factor(names_to_show[measure], levels = rev(names_to_show)),
    label = sprintf("%+.1f%%, %.1f × the noise", change_percent, ratio)
  ) |>
  ggplot(aes(y = name)) +
  ## the band: where 90% of changes fall when nothing changed
  geom_linerange(
    aes(xmin = -clear_from, xmax = clear_from), colour = colours[["faint"]], linewidth = 9, alpha = 0.5
  ) +
  geom_vline(xintercept = 0, colour = colours[["muted"]], linewidth = 0.4) +
  geom_point(aes(change_percent, colour = verdict), size = 3.2) +
  geom_text(
    aes(pmax(change_percent, clear_from), label = label, colour = verdict),
    hjust = 0, nudge_x = 1, size = 3.3
  ) +
  scale_colour_manual(
    values = c("beyond the noise" = colours[["accent"]], "within the noise" = colours[["curve"]]), guide = "none"
  ) +
  scale_x_continuous(limits = c(-17, 33), breaks = seq(-15, 15, by = 5)) +
  scale_y_discrete(labels = \(x) parse(text = map_chr(x, gas_code))) +
  labs(
    title = "Each change against its noise",
    subtitle = "Grey band: 90% of changes when nothing changed; green: beyond the noise",
    x = "Change (% of the value before)", y = NULL
  ) +
  theme_whippr()
```

![](comparing-tests_files/figure-html/change-against-noise-1.png)![](comparing-tests_files/figure-html/night-change-against-noise-1.png)

The four changes are about the same size, 6 to 8%. What differs is the
band: narrow for the peak work rate and V̇O_(2max), wide for the
thresholds. The same change is clear for one measure and not for
another.

## The noise of the breaths is not the noise between tests

The breaths of a test scatter around the response, and it is tempting to
think that this scatter is the noise of the test. It is only a small
part of it. With the simulator this can be seen directly: here is the
first test again, 30 times, with the same cyclist and new
breath-by-breath noise each time. Nothing else differs between these
tests: no day-to-day variation, no calibration.

``` r

same_test <- map(1:30, \(seed) ramp_test(vo2max = 3300, get = 140, cp = 205, seed = 100 + seed)) |>
  list_rbind() |>
  mutate(test = row_number())

breath_noise <- same_test |>
  summarise(mean = mean(vo2max_absolute), sd = sd(vo2max_absolute), cv = 100 * sd / mean)
breath_noise
#> # A tibble: 1 × 3
#>    mean    sd    cv
#>   <dbl> <dbl> <dbl>
#> 1 3325.  13.1 0.394
```

![](comparing-tests_files/figure-html/breaths-plot-1.png)![](comparing-tests_files/figure-html/night-breaths-plot-1.png)

From breath noise alone, V̇O_(2max) varies by 0.4% (13 mL/min), against
the 2.5% that real tests vary by. In terms of variance, the breaths
explain 2% of that noise. The reason is the averaging: the highest 30 s
hold many breaths, and their random scatter cancels out ([Lamarra et
al. 1987](https://doi.org/10.1152/jappl.1987.62.5.2003) describe this
scatter). What is left is a small upward push: the highest 30 s of a
noisy signal are, by definition, 30 s in which the noise was high, so
the mean of these tests, 3325 mL/min, lies a little above the simulated
3300.

Three consequences:

- **A smooth test is not a repeatable test.** Cleaning and averaging
  remove the noise of the breaths (see [cleaning breath-by-breath
  data](https://fmmattioni.github.io/whippr/dev/articles/cleaning.md)).
  They cannot remove the day-to-day variation of the athlete, which is
  most of the noise between tests ([Katch et
  al. 1982](https://doi.org/10.1249/00005768-198201000-00004), above).
- **A confidence interval from one test is not the noise between
  tests.** The interval of a time constant or of a mean response time
  says how well the breaths of that test pin the value down. It does not
  say what a second test would give.
- **Simulated tests are too repeatable.** The two tests of the worked
  example differ by their breaths and by the training effect that was
  put in, and by nothing else. That is why the verdict rests on the CV
  of real studies, and not on the scatter of the breaths.

## Reading the verdict with care

- **“Within the noise” does not mean that nothing changed.** In the
  example the thresholds did change, by design. It means that one pair
  of tests cannot tell a change of this size from noise.
- **“Beyond the noise” can be wrong too.** At 90%, a measure that did
  not change is still called beyond the noise in about 1 comparison
  in 10. With four measures in one comparison, the chance that at least
  one of them is called so is higher still.
- **A change that matters.** A change can be beyond the noise and still
  too small to matter. Give the smallest change that matters to you with
  `swc`, in percent: the verdict is then “beyond the noise” only when
  the whole interval lies beyond it.
- **The same test twice.** Compare tests with the same protocol and the
  same averaging: the highest V̇O₂ falls as the average gets longer
  ([Martin-Rincon et al. 2019](https://doi.org/10.1111/sms.13495)).
  whippr warns when the `averaging` of the two results differs.
- **More tests, less noise.** The noise of a mean of two tests on
  separate days is 1/√2 of the noise of one; tests on the same day leave
  the day-to-day part of the noise in place ([Hopkins
  2000](https://doi.org/10.2165/00007256-200030010-00001)). Two tests
  before and two after narrow the band by that factor; a series of tests
  over a season says more than any pair.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| The noise | Judge a change against the typical error of the test, not against zero. | When nothing changed, the difference between two tests scatters by √2 × the typical error. | Review ([Hopkins 2000](https://doi.org/10.2165/00007256-200030010-00001)) |
| Its size | Use the CV of your own lab when you can; the defaults are rough guides. | V̇O_(2max) 2.5% (2 to 8% across studies), peak work rate 1.7%, thresholds 5.7 to 6.8%. | Single studies, n = 10 to 20 ([Knaier et al. 2019](https://doi.org/10.1249/MSS.0000000000001869); [Amann et al. 2004](https://doi.org/10.1249/01.MSS.0000142305.18543.34); [Caen et al. 2022](https://doi.org/10.1007/s00421-022-04942-2)) |
| Your own CV | Two tests a few days apart in as many participants as you can; SD of the differences / √2. | The 90% interval of a CV from 10 participants runs from 0.73 to 1.65 times its value; about 50 participants and three tests give a precise one. | Review ([Hopkins 2000](https://doi.org/10.2165/00007256-200030010-00001)); single study, n = 10 ([Caen et al. 2022](https://doi.org/10.1007/s00421-022-04942-2)) |
| Signal to noise | Read the change in units of its noise. With one test before and one after, a change is beyond the noise from 5.8% for V̇O_(2max) and from 13.3 to 15.8% for a threshold. | The minimal detectable change is 1.96 × √2 × the typical error at 95%. | Review ([Sainani 2017](https://doi.org/10.1016/j.pmrj.2017.05.001)); arithmetic on the CVs above |
| Where the noise comes from | Do not take the scatter of the breaths for the noise between tests. | Biological variation was 90% or more of the variation of V̇O_(2max) between tests. | Single study, n = 5 ([Katch et al. 1982](https://doi.org/10.1249/00005768-198201000-00004)); simulation |
| The same test | Same protocol, same averaging, same time of day. | The highest V̇O₂ falls as the average gets longer. | Single study ([Martin-Rincon et al. 2019](https://doi.org/10.1111/sms.13495)) |

## References

Amann M, Subudhi AW, Walker J, Eisenman P, Shultz B, Foster C. An
evaluation of the predictive validity and reliability of ventilatory
threshold. Med Sci Sports Exerc. 2004;36(10):1716-1722.
[doi:10.1249/01.MSS.0000142305.18543.34](https://doi.org/10.1249/01.MSS.0000142305.18543.34)

Caen K, Bourgois JG, Stassijns E, Boone J. A longitudinal study on the
interchangeable use of whole-body and local exercise thresholds in
cycling. Eur J Appl Physiol. 2022;122(7):1657-1670.
[doi:10.1007/s00421-022-04942-2](https://doi.org/10.1007/s00421-022-04942-2)

Hopkins WG. Measures of reliability in sports medicine and science.
Sports Med. 2000;30(1):1-15.
[doi:10.2165/00007256-200030010-00001](https://doi.org/10.2165/00007256-200030010-00001)

Katch VL, Sady SS, Freedson P. Biological variability in maximum aerobic
power. Med Sci Sports Exerc. 1982;14(1):21-25.
[doi:10.1249/00005768-198201000-00004](https://doi.org/10.1249/00005768-198201000-00004)

Knaier R, Niemeyer M, Wagner J, Infanger D, Hinrichs T, Klenk C, et
al. Which cutoffs for secondary VO2max criteria are robust to diurnal
variations? Med Sci Sports Exerc. 2019;51(5):1006-1013.
[doi:10.1249/MSS.0000000000001869](https://doi.org/10.1249/MSS.0000000000001869)

Kuipers H, Verstappen FTJ, Keizer HA, Geurten P, van Kranenburg G.
Variability of aerobic performance in the laboratory and its physiologic
correlates. Int J Sports Med. 1985;6(4):197-201.
[doi:10.1055/s-2008-1025839](https://doi.org/10.1055/s-2008-1025839)

Lamarra N, Whipp BJ, Ward SA, Wasserman K. Effect of interbreath
fluctuations on characterizing exercise gas exchange kinetics. J Appl
Physiol. 1987;62(5):2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)

Martin-Rincon M, González-Henríquez JJ, Losa-Reyna J, Perez-Suarez I,
Ponce-González JG, de La Calle-Herrero J, et al. Impact of data
averaging strategies on VO2max assessment: mathematical modeling and
reliability. Scand J Med Sci Sports. 2019;29(10):1473-1488.
[doi:10.1111/sms.13495](https://doi.org/10.1111/sms.13495)

Sainani KL. Reliability statistics. PM R. 2017;9(6):622-628.
[doi:10.1016/j.pmrj.2017.05.001](https://doi.org/10.1016/j.pmrj.2017.05.001)
