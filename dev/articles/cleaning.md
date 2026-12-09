# Cleaning breath-by-breath data

A metabolic cart measures every breath. Most breaths tell you how much
oxygen the body takes up. But a swallow, a cough or a sigh gives a
breath that says nothing about it. Such a breath is an **outlier**: a
value far from the others for a reason that has nothing to do with the
body’s use of oxygen. Outliers add noise, and they can pull a fitted
curve away from the response under the noise.

This article answers two questions: which breaths should be left out,
and how to leave them out the same way every time.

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

## How much do breaths scatter?

Even at a steady work rate, V̇O₂ changes from one breath to the next.
Lamarra et al. ([1987](https://doi.org/10.1152/jappl.1987.62.5.2003))
measured this scatter in five participants at 0 and 100 W. They found
three things:

- the scatter followed a **Gaussian** (normal) distribution: the bell
  curve, where most breaths lie close to the response and few lie far
  from it;
- one breath did not depend on the one before;
- its size was about the same at both work rates.

The size of the scatter is measured by its **standard deviation** (SD):
roughly, how far a typical breath lies from the response. In a Gaussian
distribution, a breath more than three standard deviations away is rare:
about 0.27% of breaths, or 3 in 1000, lie that far by chance.

[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
makes breaths with exactly this kind of scatter: Gaussian, and
independent from breath to breath. Its standard deviation is 70 mL/min
by default, close to the 68 mL/min of the simulations of Benson et al.
([2017](https://doi.org/10.1152/japplphysiol.00988.2016)). The
simulation also gives the response without noise (`VO2_noise_free`), so
we can see the scatter of each breath:

``` r

steady <- simulate_vo2(duration = 1800, work_rate = 100, seed = 1) |>
  mutate(scatter = VO2 - VO2_noise_free)

steady |>
  summarise(breaths = n(), sd = sd(scatter), beyond_3_sd = sum(abs(scatter) > 3 * sd(scatter)))
#> # A tibble: 1 × 3
#>   breaths    sd beyond_3_sd
#>     <int> <dbl>       <int>
#> 1     611  74.1           1
```

The 611 breaths give a standard deviation of 74 mL/min, close to the 70
that was set: a sample of breaths never matches its setting exactly.

![](cleaning_files/figure-html/scatter-1.png)![](cleaning_files/figure-html/night-scatter-1.png)

So a breath far beyond three standard deviations is most likely not part
of the response. Lamarra et al. deleted the breaths more than three
standard deviations from the mean. They also noted that small samples of
real data hold such values more often than a Gaussian distribution
predicts. Later studies drew the same three standard deviations as a
band around the fitted response: the 99.7% prediction band of the fit in
[Benson et al. (2017)](https://doi.org/10.1152/japplphysiol.00988.2016),
and “three SD from the local mean” in Keir et al.
([2014](https://doi.org/10.1113/expphysiol.2014.080812)). Benson et
al. describe the usual practice as removing the breaths more than three
or four standard deviations from the local mean.

## The band

[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
draws a **band** around the response and flags the breaths outside it.
The band reaches `cleaning_sd` standard deviations above and below the
response: 3 by default.

To see it work, we take a simulated transition (6 minutes at 20 W, then
6 minutes at 120 W) and make five breaths wrong on purpose: each is
moved 6 standard deviations (6 × 70 mL/min) up or down. We leave the
first 20 s after the onset alone, for a reason we come to below.

``` r

## move n_wrong breaths by `size` mL/min, up or down, within 240 s before and 360 s after each onset,
## but not in the first 20 s after an onset; `seed` makes the same breaths wrong every time the code runs
add_wrong_breaths <- function(data, onsets, seed, n_wrong = 5, size = 6 * 70) {
  set.seed(seed)
  allowed <- map_lgl(data$t, \(time) {
    from_onset <- time - onsets
    any(from_onset >= -240 & from_onset <= 360 & !(from_onset > 0 & from_onset <= 20))
  })
  data |>
    mutate(
      wrong = row_number() %in% sample(which(allowed), n_wrong),
      VO2 = if_else(wrong, VO2 + sample(c(-1, 1), n(), replace = TRUE) * size, VO2)
    )
}

transition <- simulate_vo2(duration = c(360, 360), work_rate = c(20, 120), seed = 2) |>
  add_wrong_breaths(onsets = 360, seed = 5)

transition_outliers <- detect_outliers(
  transition,
  test_type = "kinetics",
  protocol_onsets = 360, # the work rate goes up at 360 s
  protocol_baseline_length = 240, # look at 240 s before the onset
  protocol_transition_length = 360 # and at 360 s after it
)
```

![](cleaning_files/figure-html/band-1.png)![](cleaning_files/figure-html/night-band-1.png)

The band follows the response. All five breaths we made wrong lie
outside it and are left out, and no good breath is left out with them.

The green arrow shows the **half-width** of the band: the distance from
the response to its edge. It is wider than three times the scatter of 70
mL/min, for reasons we come to in the simulation below.

The time is now counted from the onset, so the baseline has negative
times. The result of
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
is the data with four more columns for each breath: the value of the
response (`fitted`), the lower and upper edges of the band (`pred_low`,
`pred_high`), and whether the breath is an `outlier`. Here are the
breaths left out, as they print in the console:

``` r

transition_outliers |>
  filter(outlier) |>
  select(x, VO2, fitted, pred_low, pred_high, outlier, wrong)
#> # A tibble: 5 × 7
#>       x   VO2 fitted pred_low pred_high outlier wrong
#>   <dbl> <dbl>  <dbl>    <dbl>     <dbl> <lgl>   <lgl>
#> 1 -61.6   323   728.     420.     1037. TRUE    TRUE 
#> 2  50.8  1179  1519.    1190.     1848. TRUE    TRUE 
#> 3  65.8  2113  1607.    1280.     1934. TRUE    TRUE 
#> 4 166.   1349  1741.    1418.     2063. TRUE    TRUE 
#> 5 203.   1416  1744.    1422.     2067. TRUE    TRUE
```

## A band from a model, or from the breaths around

The band can be drawn in two ways (`cleaning_method`):

- **`"model"`** fits a curve to the response, and the band is the
  **prediction band** of that fit: the range where a new breath should
  fall, given the scatter of the breaths around the curve and how sure
  we are of the curve itself. Each transition is fitted on its own: the
  baseline as a flat line (or an exponential, see below) and the
  transition as one exponential. This is what [Keir et
  al. (2014)](https://doi.org/10.1113/expphysiol.2014.080812) and
  [Benson et al.
  (2017)](https://doi.org/10.1152/japplphysiol.00988.2016) did. It is
  the default of
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  for a kinetics test, and of
  [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
  in the moderate domain.
- **`"local"`** needs no model of the response. For each breath, a
  straight line is fitted to the 30 breaths around it, and the band is
  the prediction band of that line at the breath. It is the default for
  an incremental test, and of
  [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
  in the heavy and severe domains. The published “local mean” does not
  say how many breaths to use: the 30 breaths are a choice of whippr.
  With fewer breaths the band is wider, because the line and the scatter
  are less certain; with more, a straight line no longer follows a
  curved response. Both find fewer wrong breaths.

Why the local band above the moderate domain? The **domains** of
exercise are ranges of work rate in which V̇O₂ behaves alike.

- In the **moderate** domain, V̇O₂ rises along one exponential and levels
  off. This domain ends at the **gas exchange threshold**: the work rate
  above which lactate builds up in the blood and V̇CO₂ starts to rise
  faster than V̇O₂. The passage from one domain to the next is a narrow
  transition, not a single watt, and a threshold is an estimate of where
  it lies.
- In the **heavy** domain, a **slow component** adds a further, slower
  rise before V̇O₂ levels off.
- In the **severe** domain, above the **critical power**, V̇O₂ keeps
  rising until it reaches its maximum, and the exercise ends at
  exhaustion.

One exponential does not describe the transitions above the moderate
domain. The model band then misses the response and has to widen to hold
the breaths. Here is a simulated transition to a severe work rate (250
W), with five wrong breaths:

``` r

severe <- simulate_vo2(duration = c(360, 360), work_rate = c(20, 250), seed = 1) |>
  add_wrong_breaths(onsets = 360, seed = 1)

severe_bands <- bind_rows(
  "Model band" = detect_outliers(
    severe, "kinetics", cleaning_method = "model",
    protocol_onsets = 360, protocol_baseline_length = 240, protocol_transition_length = 360, verbose = FALSE
  ),
  "Local band" = detect_outliers(
    severe, "kinetics", cleaning_method = "local",
    protocol_onsets = 360, protocol_baseline_length = 240, protocol_transition_length = 360, verbose = FALSE
  ),
  .id = "band"
)
```

![](cleaning_files/figure-html/severe-1.png)![](cleaning_files/figure-html/night-severe-1.png)

The one exponential of the model band levels off too early. The
noise-free response keeps rising, and reaches its maximum (the V̇O_(2max)
of the simulation) 332 s after the onset. To hold the breaths, the model
band becomes wide, and a wrong breath can hide inside it. The local band
follows the breaths. It has a weak spot too: right at the onset, where
V̇O₂ rises steeply, a straight line through 30 breaths cannot follow the
rise, and the band widens there. The simulation below measures how often
each band gets it right.

In the simulation, exercise above the critical power (220 W by default)
ends at exhaustion, when a fixed amount of work above it is spent (W’,
`w_prime`, 20 kJ by default). At 250 W that takes 667 s, so a bout of 6
minutes ends before exhaustion.

## A baseline that holds a recovery

The example file of the package has three transitions from 20 W to a
moderate work rate, at 6, 18 and 30 minutes. Each transition lasts 6
minutes, and the next baseline starts right after it. So the baselines
of the second and third transitions start with the fall of V̇O₂ after the
bout before: the **recovery**. A flat line does not describe that fall.
The breaths of the recovery lie far from the flat line, so they widen
the band, and the first ones can fall outside it.
`cleaning_baseline_fit = "exponential"` fits the baseline with an
exponential instead, which follows the recovery. Give one value for all
the transitions, or one per transition, in the order of
`protocol_onsets`:

``` r

df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))

flat <- detect_outliers(
  df, "kinetics",
  protocol_onsets = c(360, 1080, 1800), protocol_baseline_length = 360, protocol_transition_length = 360,
  cleaning_baseline_fit = "linear",
  verbose = FALSE
)

df_outliers <- detect_outliers(
  df, "kinetics",
  protocol_onsets = c(360, 1080, 1800), protocol_baseline_length = 360, protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  verbose = FALSE
)
```

![](cleaning_files/figure-html/recovery-1.png)![](cleaning_files/figure-html/night-recovery-1.png)

The half-width of the band in each baseline is:

``` r

half_widths <- bind_rows(flat = flat, exponential = df_outliers, .id = "baseline_fit") |>
  filter(x <= 0) |>
  group_by(baseline_fit, transition) |>
  summarise(half_width = round(median(pred_high - fitted)), .groups = "drop") |>
  pivot_wider(names_from = transition, values_from = half_width)

half_widths |>
  gt() |>
  cols_label(baseline_fit = "Baseline fit") |>
  tab_spanner("Half-width of the band in the baseline (mL/min)", columns = starts_with("transition")) |>
  gt_whippr()
```

[TABLE]

With a flat baseline, the band of the second and third baselines is 2.4
times as wide, so a wrong breath in them would go unseen. And the first
breaths of the recovery lie above the flat band: in the first 30 s of
the second and third baselines, 5 breaths are left out with a flat
baseline, although they are real, and 0 with an exponential one. A
shorter `protocol_baseline_length`, which leaves out the recovery, is
the other way out.

## Keep the first seconds of a transition

The first seconds after an onset, about 20 in Whipp et
al. ([1982](https://doi.org/10.1152/jappl.1982.52.6.1506)), are **phase
I**. In phase I, V̇O₂ rises because more blood flows through the lungs,
before the blood from the working muscles, with less oxygen in it,
reaches them. One exponential does not describe phase I, so a breath
there can be far from the fit and still be right. [Keir et
al. (2014)](https://doi.org/10.1113/expphysiol.2014.080812) took care
not to delete data in the early part of the transition. With the model
band,
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
therefore flags no breath in the first `cleaning_keep_early` seconds
after each onset. Keir et al. give no duration: the default of 20 s is
the usual length of phase I, and a choice of whippr.

To see what this rule protects, turn it off with
`cleaning_keep_early = 0`:

``` r

no_keep <- detect_outliers(
  df, "kinetics",
  protocol_onsets = c(360, 1080, 1800), protocol_baseline_length = 360, protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential"), cleaning_keep_early = 0, verbose = FALSE
)

no_keep |>
  filter(outlier, x > 0, x <= 20) |>
  select(transition, x, VO2, fitted)
#> # A tibble: 3 × 4
#>   transition       x   VO2 fitted
#>   <chr>        <dbl> <dbl>  <dbl>
#> 1 transition 2     2 2307.  1015.
#> 2 transition 2     5 1828.  1015.
#> 3 transition 3     3 1695.  1064.
```

![](cleaning_files/figure-html/phase-one-1.png)![](cleaning_files/figure-html/night-phase-one-1.png)

These breaths lie outside the band because the curve does not describe
phase I, not because they are wrong.

## The example file

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the result of
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md):
the band of each transition, the breaths left out in red, and the
**residuals** below, which are the distance of each breath from the
response.

``` r

autoplot(df_outliers)
```

![](cleaning_files/figure-html/outliers-1.png)![](cleaning_files/figure-html/night-outliers-1.png)

## How well does the rule work?

A simulation shows what each band does when the response without noise
is known. Each simulated test has three transitions of 6 minutes from 20
W, with 6 minutes at 20 W between them, made by
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
with its default scatter (a standard deviation of 70 mL/min). Five
breaths of each test are made wrong, 6 standard deviations away from the
response, as above. The transitions go to 120 W (moderate), 200 W
(heavy) or 250 W (severe): with the defaults of
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md),
the gas exchange threshold is at 150 W and the critical power, where the
severe domain starts, at 220 W. The severe bouts end before exhaustion,
and the 6 minutes at 20 W restore W’ in full before the next one. For
each band we count the share of good breaths it removes, and the share
of wrong breaths it finds, over 200 tests.

``` r

onsets <- c(360, 1080, 1800)
n_tests <- 200 # tests for each work rate

simulate_test <- function(work_rate, seed) {
  simulate_vo2(duration = rep(360, 6), work_rate = rep(c(20, work_rate), 3), seed = seed) |>
    add_wrong_breaths(onsets, seed = seed)
}

score_band <- function(test, cleaning_method, cleaning_sd) {
  detect_outliers(
    test, "kinetics",
    cleaning_method = cleaning_method, cleaning_sd = cleaning_sd,
    protocol_onsets = onsets, protocol_baseline_length = 240, protocol_transition_length = 360,
    verbose = FALSE
  ) |>
    summarise(
      good_removed = mean(outlier[!wrong]),
      wrong_found = mean(outlier[wrong]),
      half_width = median(pred_high - fitted, na.rm = TRUE)
    )
}

settings <- bind_rows(
  expand_grid(domain = "moderate", work_rate = 120, cleaning_method = c("model", "local"), cleaning_sd = c(2, 3)),
  expand_grid(domain = c("heavy", "severe"), cleaning_method = c("model", "local"), cleaning_sd = 3) |>
    mutate(work_rate = if_else(domain == "heavy", 200, 250))
)
```

``` r

## each test is scored by every band of its domain
tests <- expand_grid(work_rate = c(120, 200, 250), seed = seq_len(n_tests)) |>
  mutate(test = map2(work_rate, seed, simulate_test))

results <- settings |>
  left_join(tests, by = "work_rate", relationship = "many-to-many") |>
  mutate(score = pmap(list(test, cleaning_method, cleaning_sd), score_band)) |>
  unnest(score) |>
  group_by(domain, cleaning_method, cleaning_sd) |>
  summarise(across(c(good_removed, wrong_found, half_width), mean), .groups = "drop") |>
  arrange(factor(domain, c("moderate", "heavy", "severe")), desc(cleaning_method), cleaning_sd)
```

| Domain | Band | Standard deviations | Good breaths removed | Wrong breaths found | Half-width (mL/min) |
|----|----|----|----|----|----|
| moderate | model | 2 | 1.90% | 100% | 168 |
| moderate | model | 3 | 0.05% | 96% | 255 |
| moderate | local | 2 | 3.43% | 97% | 168 |
| moderate | local | 3 | 0.19% | 86% | 266 |
| heavy | model | 3 | 0.06% | 92% | 281 |
| heavy | local | 3 | 0.17% | 86% | 259 |
| severe | model | 3 | 0.02% | 57% | 412 |
| severe | local | 3 | 0.19% | 86% | 257 |

In the moderate domain, with three standard deviations, the model band
removed 0.05% of the good breaths and found 96% of the wrong ones. That
is fewer good breaths than the 0.27% that three standard deviations
imply: the band is a little wider than 3 × 70 = 210 mL/min (255 mL/min
on average), because the wrong breaths are part of the fit and widen the
scatter it measures, and because the uncertainty of the fitted curve is
added to that scatter. Two standard deviations found a few more wrong
breaths, at the cost of many more good ones. The local band removed more
good breaths and found fewer wrong ones than the model band: it knows
nothing of the shape of the response.

In the heavy domain, the model band still did better: it found 92% of
the wrong breaths, against 86% for the local band. The simulated slow
component starts late and grows slowly (after 150 s, with a **time
constant** of 170 s, the time it takes to cover 63% of its rise; these
are close to the means, 154 and 170 s, in heavy exercise of Özyener et
al. [2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)). So
V̇O₂ rose by only 116 mL/min from the third to the sixth minute of
exercise, and over 6 minutes one exponential stayed close to the
response. In the severe domain, the half-width of the model band was 412
mL/min, and it found only 57% of the wrong breaths, against 86% for the
local band.

The measured slow component varies a lot from one participant to the
next, and it grows with the work rate: in six men, [Özyener et
al. (2001)](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)
found 224 ± 142 mL/min in heavy exercise and 413 ± 291 mL/min at a
higher work rate. One exponential does not describe a transition with a
slow component, so
[`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
uses the local band in both domains above the moderate one. If you know
that your heavy transitions have a small slow component,
`cleaning_method = "model"` is a reasonable choice there.

## Incremental tests

In an incremental test, the work rate keeps rising and the response is
not an exponential, so the local band is used. The data must first go
through
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md),
which describes the protocol (see
[V̇O_(2max)](https://fmmattioni.github.io/whippr/dev/articles/vo2max.md)):

``` r

ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr")) |>
  incremental_normalize(
    incremental_type = "ramp",
    baseline_length = 240,
    work_rate_magic = TRUE,
    baseline_intensity = 20,
    ramp_increase = 25
  )

ramp_outliers <- detect_outliers(ramp, test_type = "incremental")
autoplot(ramp_outliers)
```

![](cleaning_files/figure-html/ramp-1.png)![](cleaning_files/figure-html/night-ramp-1.png)

[`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
runs this step for you (`detect_outliers = TRUE`).

## Cleaning by hand

Sometimes a breath that you know is wrong stays inside the band: you saw
the participant swallow, or the mouthpiece leaked for a few breaths.
[`run_manual_cleaner()`](https://fmmattioni.github.io/whippr/dev/reference/run_manual_cleaner.md)
opens a window with the data, one panel per transition, where you can:

- choose the column on the vertical axis (V̇O₂ by default, or any other
  numeric column);
- drag over breaths and press **Exclude** to leave them out, or
  **Include** to bring them back;
- go back with **Undo**, or start again with **Reset**;
- close with **Done**, or with **Cancel** to keep the data as they were.

The window starts from the outliers of
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md),
when the data have them, so run the rule first and the window after.
When it closes with **Done**, it prints the call to
[`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md)
that gives the same result without the window, for example:

``` r

df_cleaned <- run_manual_cleaner(df_outliers)
#> To repeat this cleaning without the window:
#> df_outliers_cleaned <- set_outliers(df_outliers, rows = c(...))
```

Keep that line in your script.
[`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md)
marks the breaths in the given rows as outliers and every other breath
as kept, so the cleaning can be repeated, checked and reported. Here we
keep the outliers of the rule and add row 100:

``` r

rows_left_out <- c(which(df_outliers$outlier), 100)
df_cleaned <- set_outliers(df_outliers, rows = rows_left_out)

df_cleaned |>
  summarise(left_out = sum(outlier))
#> # A tibble: 1 × 1
#>   left_out
#>      <int>
#> 1        7
```

## Why a rule beats the eye

A rule treats every breath the same way, in every test and for every
analyst. It can be written in the methods of a paper in one sentence,
and anyone can repeat it. A breath removed by eye cannot be justified
later. [Benson et al.
(2017)](https://doi.org/10.1152/japplphysiol.00988.2016) set out to find
a way of handling the data that is “free from human error”. Clean by
hand only when you know why a breath is wrong, and keep the
[`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md)
call.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| Width of the band | Three standard deviations (`cleaning_sd = 3`). | Breath-to-breath scatter is Gaussian and independent from breath to breath; breaths beyond 3 SD were deleted ([Lamarra et al. 1987](https://doi.org/10.1152/jappl.1987.62.5.2003)). The 99.7% prediction band of the fit was used by [Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016), 3 SD from the local mean by [Keir et al. 2014](https://doi.org/10.1113/expphysiol.2014.080812). In the simulation above, 3 SD removed almost no good breath and found nearly all wrong ones. | Single study, n = 5; simulation study; single study, n = 18; simulation |
| Kind of band | The model band for moderate kinetics; the local band for ramps, heavy and severe exercise and other signals. | Prediction bands of a flat baseline and a mono-exponential transition ([Keir et al. 2014](https://doi.org/10.1113/expphysiol.2014.080812); [Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016)). One exponential does not describe severe exercise, and the model band then misses many wrong breaths; in the simulated 6-minute heavy transitions, where the slow component was still growing, it did better (simulation above). The slow component grows with the work rate and varies between participants ([Özyener et al. 2001](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)). The size of the local window is not published: 30 breaths is whippr’s choice. | Single study, n = 18; simulation study; simulation; single study, n = 6 |
| First seconds of a transition | Do not flag breaths in phase I (`cleaning_keep_early = 20`). | [Keir et al. 2014](https://doi.org/10.1113/expphysiol.2014.080812) took care not to delete early data, without giving a duration. Phase I lasts about 20 s ([Whipp et al. 1982](https://doi.org/10.1152/jappl.1982.52.6.1506)). | Single study, n = 18; single study, n = 6 |
| Baseline after exercise | Fit it with an exponential (`cleaning_baseline_fit`) or shorten the baseline. | Not studied: it follows from the model band, which needs a model that describes the data. | None found |
| Cleaning by hand | Only for breaths you know are wrong; keep the [`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md) call. | No study compared cleaning by hand with a rule. [Benson et al. 2017](https://doi.org/10.1152/japplphysiol.00988.2016) sought an analysis “free from human error”. | None found |

## References

Benson AP, Bowen TS, Ferguson C, Murgatroyd SR, Rossiter HB. Data
collection, handling, and fitting strategies to optimize accuracy and
precision of oxygen uptake kinetics estimation from breath-by-breath
measurements. J Appl Physiol. 2017;123(1):227-242.
[doi:10.1152/japplphysiol.00988.2016](https://doi.org/10.1152/japplphysiol.00988.2016)

Keir DA, Murias JM, Paterson DH, Kowalchuk JM. Breath-by-breath
pulmonary O₂ uptake kinetics: effect of data processing on confidence in
estimating model parameters. Exp Physiol. 2014;99(11):1511-1522.
[doi:10.1113/expphysiol.2014.080812](https://doi.org/10.1113/expphysiol.2014.080812)

Lamarra N, Whipp BJ, Ward SA, Wasserman K. Effect of interbreath
fluctuations on characterizing exercise gas exchange kinetics. J Appl
Physiol. 1987;62(5):2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)

Özyener F, Rossiter HB, Ward SA, Whipp BJ. Influence of exercise
intensity on the on- and off-transient kinetics of pulmonary oxygen
uptake in humans. J Physiol. 2001;533(3):891-902.
[doi:10.1111/j.1469-7793.2001.t01-1-00891.x](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)

Whipp BJ, Ward SA, Lamarra N, Davis JA, Wasserman K. Parameters of
ventilatory and gas exchange dynamics during exercise. J Appl Physiol.
1982;52(6):1506-1513.
[doi:10.1152/jappl.1982.52.6.1506](https://doi.org/10.1152/jappl.1982.52.6.1506)
