# Get started with whippr

During an exercise test, a metabolic cart measures the air you breathe
in and out, breath by breath. From it, the cart computes the oxygen
uptake (V̇O₂): how much oxygen the body takes up each minute. whippr
takes the file that the cart exports and analyses it in three steps:

1.  **Read** the file.
2.  **Clean** the breaths: leave out the few breaths that are wrong.
3.  **Analyse** the test: how fast V̇O₂ rises when the work rate goes up
    (its kinetics), or the highest V̇O₂ the participant can reach
    (V̇O_(2max)).

This page goes through each step once, with the example files of the
package, in five sections. Sections 1 and 2 read and clean a file. The
analysis fills the other three: the kinetics (3), the checks of that
analysis (4) and V̇O_(2max) (5). Each step has its own article, listed at
the end, that explains it in more depth and gives the evidence behind
each default.

``` r

library(whippr)
library(dplyr)
library(ggplot2)

## the colours of the whippr plots, for the plot we draw ourselves below
colours <- whippr_colours()
```

## 1. Read the file

[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
reads the export of any metabolic cart, in Excel or in text. It finds
the table of data from the contents of the file, so you do not have to
say which device wrote it.

``` r

path_example <- system.file("example_cosmed.xlsx", package = "whippr")
df <- read_data(path_example)
df
#> # Data status: raw data
#> # Time column: t
#> # Metadata: temperature 21 °C, pressure 666 mmHg
#> # A tibble: 754 × 118
#>        t    Rf    VT    VE   VO2  VCO2 O2exp CO2exp `VE/VO2` `VE/VCO2` `VO2/Kg`
#>    <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>  <dbl>    <dbl>     <dbl>    <dbl>
#>  1     2  8.08 1.19   9.60  380.  301.  185.   52.9     25.3      31.9     4.58
#>  2     4 23.2  0.915 21.2   864.  665.  141.   40.8     24.5      31.9    10.4 
#>  3     8 15.6  2.11  32.9  1317. 1075.  325.   97.2     25.0      30.6    15.9 
#>  4    11 20.6  1.18  24.4   894.  714.  188.   49.2     27.3      34.1    10.8 
#>  5    14 23.3  0.947 22.1   822.  647.  150.   39.4     26.9      34.1     9.90
#>  6    18 14.7  2.28  33.6  1347. 1126.  351.  108.      24.9      29.8    16.2 
#>  7    23 11.2  2.32  26.1   980.  848.  364.  107.      26.6      30.7    11.8 
#>  8    28 13.2  2.18  28.8  1147.  981.  336.  105.      25.2      29.4    13.8 
#>  9    31 17.7  1.51  26.7  1048.  860.  234.   68.8     25.5      31.0    12.6 
#> 10    35 14.2  1.68  23.8   973.  794.  257.   79.3     24.5      30.0    11.7 
#> # ℹ 744 more rows
#> # ℹ 107 more variables: R <dbl>, FeO2 <dbl>, FeCO2 <dbl>, HR <dbl>,
#> #   `VO2/HR` <dbl>, Load1 <dbl>, Load2 <dbl>, Load3 <dbl>, Phase <dbl>,
#> #   FetO2 <dbl>, FetCO2 <dbl>, FiO2 <dbl>, FiCO2 <dbl>, Ti <dbl>, Te <dbl>,
#> #   Ttot <dbl>, `Ti/Ttot` <dbl>, IV <dbl>, PetO2 <dbl>, PetCO2 <dbl>,
#> #   `P(a-et)CO2` <dbl>, SpO2 <dbl>, `VD(phys)` <dbl>, `VD/VT` <dbl>,
#> #   `Env. Temp.` <dbl>, `Analyz. Temp.` <dbl>, `Analyz. Press.` <dbl>, …
```

The result is a table with one row per breath. The lines at the top
describe it:

- `Data status`: the data are raw, as they came out of the file.
- `Time column`: the time is in the column `t`, in seconds. The time
  always comes first.
- `Metadata`: what the file says about the participant, the room and the
  test. This file gives the room temperature and the barometric
  pressure. Other files also give the age, the height or the body mass.

The other columns keep the names they have in the file. The units are
kept too:

``` r

df |>
  select(t, VO2, VCO2, HR)
#> # Data status: raw data
#> # Time column: t
#> # Metadata: temperature 21 °C, pressure 666 mmHg
#> # A tibble: 754 × 4
#>        t   VO2  VCO2    HR
#>    <dbl> <dbl> <dbl> <dbl>
#>  1     2  380.  301.     0
#>  2     4  864.  665.     0
#>  3     8 1317. 1075.     0
#>  4    11  894.  714.     0
#>  5    14  822.  647.     0
#>  6    18 1347. 1126.     0
#>  7    23  980.  848.     0
#>  8    28 1147.  981.     0
#>  9    31 1048.  860.     0
#> 10    35  973.  794.     0
#> # ℹ 744 more rows

attr(df, "units")[c("VO2", "VCO2", "HR")]
#>      VO2     VCO2       HR 
#> "ml/min" "ml/min"    "bpm"
```

This test has three **transitions**: sudden changes of work rate, here
from 20 W to a moderate work rate, at 6, 18 and 30 minutes. Each lasts 6
minutes. A plot of the breaths shows them:

``` r

bouts <- tibble(start = c(360, 1080, 1800), end = start + 360, label = paste("Transition", 1:3))

ggplot(df, aes(t, VO2)) +
  geom_rect(
    data = bouts, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE, fill = colours[["faint"]], alpha = 0.35
  ) +
  geom_point(colour = colours[["curve"]], size = 0.9) +
  geom_text(
    data = bouts, aes(x = (start + end) / 2, y = Inf, label = label),
    inherit.aes = FALSE, vjust = 1.5, size = 3.4, colour = colours[["muted"]]
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.04, 0.14))) + # room for the labels
  labs(
    title = "The example file, breath by breath",
    subtitle = "Three bouts at a moderate work rate (shaded), with 20 W between them",
    x = "Time (s)", y = gas_label("VO2 (mL/min)") # gas_label() writes VO2 with its symbol
  ) +
  theme_whippr()
```

![](whippr_files/figure-html/raw-breaths-1.png)![](whippr_files/figure-html/night-raw-breaths-1.png)

Each dot is one breath. Even at a steady work rate, the dots scatter up
and down from one breath to the next: that is normal. A few dots lie far
from the others: those are the breaths to clean.

## 2. Clean the breaths

A swallow, a cough or a sigh gives a breath that says nothing about how
the body uses oxygen. Such a breath is an **outlier**.
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
draws a band around the response and flags the breaths outside it. By
default the band reaches three standard deviations above and below the
response: a normal breath lies that far away only about 3 times in 1000.

``` r

df_outliers <- detect_outliers(
  df,
  test_type = "kinetics",
  protocol_onsets = c(360, 1080, 1800), # when each transition starts, in s
  protocol_baseline_length = 360, # how much time before each onset to look at, in s
  protocol_transition_length = 360, # how much time after each onset to look at, in s
  ## each bout ends right before the next baseline, so the 2nd and 3rd baselines start with a recovery:
  ## an exponential follows that fall better than a flat line
  cleaning_baseline_fit = c("linear", "exponential", "exponential")
)
```

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the result:

``` r

autoplot(df_outliers)
```

![](whippr_files/figure-html/outliers-1.png)![](whippr_files/figure-html/night-outliers-1.png)

The time now counts from the start of each transition, so the baseline
has negative times. The red breaths lie outside the grey band and are
left out of the analysis. Breaths in the first 20 s after an onset are
never left out (`cleaning_keep_early`), because V̇O₂ changes there in a
way the band does not describe (phase I): that is why a breath right
after the onset of transition 2 lies outside the band and stays (see
[cleaning breath-by-breath
data](https://fmmattioni.github.io/whippr/articles/cleaning.html#keep-the-first-seconds-of-a-transition)).

## 3. Analyse the kinetics

When the work rate jumps up, V̇O₂ does not jump with it. After a short
delay, it rises along a curve and then levels off. The **time constant**
(τ, “tau”) describes how fast: once the curve starts to rise, at the end
of the delay, τ is the time it takes to cover 63% of the rise. A small τ
means a fast response.

[`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
does the whole analysis. It cleans the breaths as above, puts the three
transitions on the same time line, averages them into one, takes the
mean of every 5 s of that average (the 5-s bins), and fits a curve (one
exponential) to the bins. The curve is fitted from 20 to 240 s after the
jump. The first 20 s are left out because there V̇O₂ rises for another
reason (more blood flows through the lungs, before the blood from the
working muscles reaches them), which one exponential does not describe.
By 240 s, V̇O₂ has levelled off.

``` r

kinetics <- vo2_kinetics(
  df,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  verbose = FALSE
)

kinetics$model_summary[[1]] |>
  select(term, estimate, conf_low, conf_high)
#> # A tibble: 4 × 4
#>   term     estimate conf_low conf_high
#>   <chr>       <dbl>    <dbl>     <dbl>
#> 1 baseline   1029.     989.     1068. 
#> 2 Amp        2047.    2021.     2072. 
#> 3 TD           13.3     10.4      16.1
#> 4 tau          20.1     17.0      23.1

autoplot(kinetics)
```

![](whippr_files/figure-html/kinetics-1.png)![](whippr_files/figure-html/night-kinetics-1.png)

Each line of the table is one number of the curve:

- `baseline`: V̇O₂ before the jump, at 20 W.
- `Amp`: the amplitude, how much V̇O₂ rises, here 2047 mL/min.
- `TD`: the time delay, where the curve starts, here 13.3 s after the
  jump.
- `tau`: the time constant, here 20.1 s.

`conf_low` and `conf_high` are the limits of the 95% **confidence
interval**: a range drawn so that, in 95 of 100 tests like this one, it
holds the value being estimated. The narrower it is, the more sure you
can be. Here τ lies between 17.0 and 23.1 s.

## 4. Check the analysis

A curve can always be fitted, even to data that do not suit it. Before
you report τ, check the analysis:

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

Each line is a reason to trust τ, or not.
[`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md)
shows the same checks as plots, and
[`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)
says which transition, if any, makes the result worse.

## 5. Find V̇O_(2max)

V̇O_(2max) is the highest V̇O₂ the body can reach. It is measured with an
incremental test, in which the work rate keeps rising until the
participant cannot go on. The second example file is a ramp test: 4
minutes at 20 W, then a ramp that adds 25 W every minute.

[`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
cleans the breaths and takes the highest 30-s average of V̇O₂. It also
tests whether V̇O₂ reached a plateau: a rise at the end of the test that
is less than half the rise before it, the classic sign that the maximum
was reached. Both rises are measured per watt: over the final 50 W, and
before them. When a file also holds the recovery after the test,
[`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
finds where the test ended and leaves the recovery out.

``` r

ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))

max_test <- vo2_max(
  ramp,
  vo2_relative_column = "VO2/Kg", # VO2 per kg of body mass
  incremental_type = "ramp",
  baseline_length = 240, # 4 minutes before the ramp, in s
  baseline_intensity = 20, # the work rate of those 4 minutes, in W
  ramp_increase = 25, # how fast the ramp rises, in W/min
  work_rate_magic = TRUE, # work out the work rate of each breath from the protocol
  verbose = FALSE
)

max_test |>
  select(vo2max_absolute, vo2max_relative, work_rate_peak, heart_rate_max, rer_max, plateau)
#> # A tibble: 1 × 6
#>   vo2max_absolute vo2max_relative work_rate_peak heart_rate_max rer_max plateau
#>             <dbl>           <dbl>          <dbl>          <dbl>   <dbl> <lgl>  
#> 1           3541.            46.2           303.            193    1.13 FALSE

autoplot(max_test)
```

![](whippr_files/figure-html/vo2max-1.png)![](whippr_files/figure-html/night-vo2max-1.png)

The highest 30-s average was 3541 mL/min, or 46.2 mL/kg/min, and the
peak power output (`work_rate_peak`) was 303 W. Over the final 50 W, V̇O₂
rose by 5.9 mL/min per watt, against 11.0 before: more than half. V̇O₂
did not reach a plateau, so whippr calls this value a V̇O_(2peak): the
highest V̇O₂ of this test, which may or may not be the maximum. Without a
plateau, a verification bout can settle it: see
[`vo2_verification()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_verification.md).

From the same test,
[`vo2max_percentile()`](https://fmmattioni.github.io/whippr/dev/reference/vo2max_percentile.md)
compares the result with reference values,
[`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md)
gives the ventilatory efficiency and other indices, and
[`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
estimates how far V̇O₂ lags behind the ramp.

## Your own plots

Every plot of whippr is a ggplot2 object, so you can change it as any
other. Three helpers give your own plots the same look, as in the plot
of the breaths above:
[`theme_whippr()`](https://fmmattioni.github.io/whippr/dev/reference/theme_whippr.md)
is the theme,
[`whippr_colours()`](https://fmmattioni.github.io/whippr/dev/reference/whippr_colours.md)
gives the colours, and
[`gas_label()`](https://fmmattioni.github.io/whippr/dev/reference/gas_code.md)
writes V̇O₂ and the other symbols in a label. Two options change every
plot:

``` r

options(whippr.style = "night") # a dark background; "classic" is the cream of the first versions of whippr
options(whippr.font = "IBM Plex Sans") # any installed font
```

The colours of
[`whippr_colours()`](https://fmmattioni.github.io/whippr/dev/reference/whippr_colours.md)
follow the style, so a plot that takes its colours from it changes with
the option.

## Learn more

- [Reading any metabolic cart
  file](https://fmmattioni.github.io/whippr/articles/reading-files.html)
- [Cleaning breath-by-breath
  data](https://fmmattioni.github.io/whippr/articles/cleaning.html)
- [V̇O₂ kinetics in moderate
  exercise](https://fmmattioni.github.io/whippr/articles/kinetics-moderate.html),
  [in heavy and severe
  exercise](https://fmmattioni.github.io/whippr/articles/kinetics-heavy.html),
  and [how to check the
  analysis](https://fmmattioni.github.io/whippr/articles/kinetics-checking.html)
- [Response time, O₂ deficit and
  recovery](https://fmmattioni.github.io/whippr/articles/kinetics-derived.html)
- [V̇O_(2max), averaging, plateau and
  verification](https://fmmattioni.github.io/whippr/articles/vo2max.html)
- [From thresholds to training
  zones](https://fmmattioni.github.io/whippr/articles/thresholds-zones.html)
- [Ramp response time and constant work
  rates](https://fmmattioni.github.io/whippr/articles/ramp-mrt.html)
- [Other indices, reports and reference
  values](https://fmmattioni.github.io/whippr/articles/test-indices.html)
- [Fat and carbohydrate use, and
  Fatmax](https://fmmattioni.github.io/whippr/articles/fatmax.html)
- [Resting metabolic
  rate](https://fmmattioni.github.io/whippr/articles/resting-metabolism.html)
- [A V̇O₂ simulator for
  teaching](https://fmmattioni.github.io/whippr/articles/simulator.html)
- [Lab tests: MAOD, V̇O₂ from heart rate and the ACSM
  equations](https://fmmattioni.github.io/whippr/articles/lab-tests.html)
- [Best practices, with the
  evidence](https://fmmattioni.github.io/whippr/articles/best-practices.html)
- [What’s new in whippr
  1.0](https://fmmattioni.github.io/whippr/articles/whats-new.html)
