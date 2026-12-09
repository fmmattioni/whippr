# What's new in whippr 1.0

whippr 1.0 reads the file of any metabolic cart, analyses V̇O₂ kinetics
in every intensity domain, tells you how sure you can be of the result,
and does much more with an incremental test. Its methods and defaults
follow the papers that describe them, cited in the help page of each
function. Old scripts need some changes, listed at the end. Some numbers
change a little, for the reasons given below.

## What is new

- **Any metabolic cart.**
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  finds the table from the contents of the file, in Excel or text, so
  the `metabolic_cart` argument is gone. The units, the participant and
  room details, the events of the test and a report of how the file was
  read are kept beside the data. See [reading any metabolic cart
  file](https://fmmattioni.github.io/whippr/dev/articles/reading-files.md).
- **Cleaning you can repeat.**
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  flags breaths more than three standard deviations from the response,
  from a model of the response or from a local band that needs no model,
  and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws the band and the breaths left out.
  [`run_manual_cleaner()`](https://fmmattioni.github.io/whippr/dev/reference/run_manual_cleaner.md)
  starts from those outliers and prints the
  [`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md)
  call that repeats a cleaning made by hand. See [cleaning
  breath-by-breath
  data](https://fmmattioni.github.io/whippr/dev/articles/cleaning.md).
- **Kinetics in every domain.**
  [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
  fits heavy and severe transitions with phase II on its own, finds
  where phase II ends, and describes the slow component. It also fits
  two or three exponentials, the recovery
  (`protocol_transient = "off"`), and breaths instead of bins. The
  transitions can come from one file or from several, one per transition
  or per visit. `model_derived` gives the mean response time, the time
  to steady state, the O₂ deficit and the gain.
  [`transitions_needed()`](https://fmmattioni.github.io/whippr/dev/reference/transitions_needed.md)
  tells you how many transitions to perform before the test. See
  [moderate
  exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-moderate.md),
  [heavy and severe
  exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-heavy.md)
  and [response time, O₂ deficit and
  recovery](https://fmmattioni.github.io/whippr/dev/articles/kinetics-derived.md).
- **How sure, and what to double-check.**
  [`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md),
  [`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)
  (the transition that makes the result worse),
  [`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md)
  (one exponential or two) and
  [`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md)
  with its plot. See [checking a kinetics
  analysis](https://fmmattioni.github.io/whippr/dev/articles/kinetics-checking.md).
- **V̇O_(2max).** The highest 30 s by default, and a plateau test for
  ramp and step tests. When the file holds the recovery, the end of the
  test is found and the recovery is left out. The secondary criteria
  (the highest RER and heart rate, blood lactate, perceived exertion)
  are reported, and not used to confirm the value.
  [`vo2_verification()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_verification.md)
  compares a verification bout with the test. See [V̇O_(2max), averaging,
  plateau and
  verification](https://fmmattioni.github.io/whippr/dev/articles/vo2max.md).
- **From thresholds to training.**
  [`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)
  draws the responses against V̇O₂ to find the thresholds by eye.
  [`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
  estimates how far V̇O₂ lags behind the ramp, in four ways.
  [`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)
  turns a V̇O₂ of the ramp into the constant work rate that elicits it
  (step-ramp-step included), and
  [`incremental_zones()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_zones.md)
  builds three or five training zones. See [from thresholds to training
  zones](https://fmmattioni.github.io/whippr/dev/articles/thresholds-zones.md)
  and [ramp response time and constant work
  rates](https://fmmattioni.github.io/whippr/dev/articles/ramp-mrt.md).
- **Metabolism.**
  [`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md),
  [`substrate_totals()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_totals.md)
  and
  [`fatmax()`](https://fmmattioni.github.io/whippr/dev/reference/fatmax.md),
  with the Fatmax zone, Fatmin and the crossover point, and
  [`resting_metabolic_rate()`](https://fmmattioni.github.io/whippr/dev/reference/resting_metabolic_rate.md).
  [`vo2_to_energy()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_to_energy.md)
  turns a V̇O₂ into kcal/min, kJ/min or watts, and
  [`convert_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/convert_vo2.md)
  changes its unit, METs included. See [fat and carbohydrate use, and
  Fatmax](https://fmmattioni.github.io/whippr/dev/articles/fatmax.md)
  and [resting metabolic
  rate](https://fmmattioni.github.io/whippr/dev/articles/resting-metabolism.md).
- **The rest of the test.**
  [`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md)
  (OUES, V̇_(E)/V̇CO₂ slope, O₂ pulse, heart rate and breathing reserve
  and more),
  [`cycling_efficiency()`](https://fmmattioni.github.io/whippr/dev/reference/cycling_efficiency.md),
  [`running_economy()`](https://fmmattioni.github.io/whippr/dev/reference/running_economy.md),
  [`vo2max_percentile()`](https://fmmattioni.github.io/whippr/dev/reference/vo2max_percentile.md)
  with the FRIEND reference values, and
  [`plot_wasserman()`](https://fmmattioni.github.io/whippr/dev/reference/plot_wasserman.md),
  the nine-panel plot of a whole test. See [other indices, reports and
  reference
  values](https://fmmattioni.github.io/whippr/dev/articles/test-indices.md).
- **Reports.**
  [`incremental_report()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_report.md)
  writes a report of a ramp test in one call.
  [`cpet_start()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  and the other `cpet_*()` functions build a report section by section,
  with your lab’s name and logo.
  [`incremental_compare()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_compare.md)
  compares two tests of the same athlete with the difference expected
  between two tests when nothing changed.
- **Teaching and lab tests.**
  [`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
  simulates the V̇O₂ response to any load, with the true response beside
  the breaths, and ends exercise at exhaustion: above the critical
  power, and in long bouts below it.
  [`maod()`](https://fmmattioni.github.io/whippr/dev/reference/maod.md),
  [`epoc()`](https://fmmattioni.github.io/whippr/dev/reference/epoc.md),
  [`vo2_from_heart_rate()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_from_heart_rate.md)
  and
  [`acsm_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/acsm_vo2.md)
  cover the classic lab tests. See [a V̇O₂ simulator for
  teaching](https://fmmattioni.github.io/whippr/dev/articles/simulator.md)
  and [lab
  tests](https://fmmattioni.github.io/whippr/dev/articles/lab-tests.md).
- **A new look.** Every plot is redrawn on white, with the answer
  written on the plot and the symbols written as in the papers.
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws the data after each step (the outliers, the incremental test)
  and results such as the training zones, Fatmax and the kinetics
  diagnostics. `options(whippr.style = "night")` draws every plot on a
  dark background, and `"classic"` brings back the cream one.
  [`theme_whippr()`](https://fmmattioni.github.io/whippr/dev/reference/theme_whippr.md),
  [`whippr_colours()`](https://fmmattioni.github.io/whippr/dev/reference/whippr_colours.md)
  and
  [`gas_label()`](https://fmmattioni.github.io/whippr/dev/reference/gas_code.md)
  give your own plots the same look, and
  [`gt_whippr()`](https://fmmattioni.github.io/whippr/dev/reference/gt_whippr.md)
  does it for your tables.

## Faster and lighter

whippr now needs 6 packages instead of 18: dplyr, tidyr, stringr, glue,
cli, magrittr, purrr, zoo, broom, nlstools, lubridate and rlang are
gone. On the example files, reading the ramp test takes about 0.15 s
instead of 0.5 s, the kinetics analysis of the three transitions 0.26 s
instead of 0.6 s, and
[`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
0.02 s instead of 0.15 s without its plot (medians of five runs of each
version on the same laptop; your numbers will differ, the ratio less
so).

## Why some numbers change, and an example

Two changes move the results of a test that 0.1.4 already analysed.

- **The breaths removed.** 0.1.4 removed the breaths outside the 95%
  prediction band of the response. 1.0 removes those more than three
  standard deviations away. Fewer breaths are removed, so the confidence
  interval can widen.
- **V̇O_(2max).** The default is now the highest 30 consecutive seconds
  (a rolling average), not the highest 30-s bin.

### One kinetics test, with the breaths of each version removed

Here are the three moderate transitions of `example_cosmed.xlsx`, fitted
from 20 to 240 s in 5-s bins, by the 1.0 code with the breaths that
0.1.4 removed and with those that 1.0 removes. This is one test, not a
rule.

``` r

library(whippr)
library(dplyr)
library(gt)

example <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
kinetics <- vo2_kinetics(
  example,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  ## the baselines of transitions 2 and 3 are the recovery from the bout before
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  verbose = FALSE
)
new <- kinetics$model_summary[[1]]
## not called `tau`: inside `tibble()` a name refers to the column just made
fitted_tau <- new |> filter(term == "tau")

## the first row is typed by hand: 1.0 run with the breaths that 0.1.4 removed (cleaning_level = 0.95; 41 of its
## 42 rows: 0.1.4 read the file into 757 rows, 1.0 into 754)
tibble(
  version = c("1.0, breaths removed by 0.1.4", "1.0"),
  breaths_removed = c(41, sum(kinetics$data_outliers[[1]]$outlier)),
  TD = c(12.7, new |> filter(term == "TD") |> pull(estimate)),
  tau = c(20.6, fitted_tau$estimate),
  tau_95_ci = c("18.0 to 23.3", sprintf("%.1f to %.1f", fitted_tau$conf_low, fitted_tau$conf_high))
) |>
  gt() |>
  fmt_number(c(TD, tau), decimals = 1) |>
  cols_label(
    version = "Version", breaths_removed = "Breaths removed", TD = "Time delay (s)", tau = "Time constant (s)",
    tau_95_ci = "95% interval of the time constant (s)"
  ) |>
  gt_whippr()
```

| Version | Breaths removed | Time delay (s) | Time constant (s) | 95% interval of the time constant (s) |
|----|----|----|----|----|
| 1.0, breaths removed by 0.1.4 | 41 | 12.7 | 20.6 | 18.0 to 23.3 |
| 1.0 | 6 | 13.3 | 20.1 | 17.0 to 23.1 |

The two rows share the code, so they differ only by the breaths removed.

### One ramp test, in bins and over the highest 30 s

And the ramp test of `ramp_cosmed.xlsx`, with the two averages of 1.0:

``` r

ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
max_test <- function(average_method) {
  vo2_max(
    ramp, vo2_relative_column = "VO2/Kg",
    average_method = average_method, incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE,
    baseline_intensity = 20, ramp_increase = 25, verbose = FALSE
  )
}
bin <- max_test("bin")
rolling <- max_test("rolling")

tibble(
  average = c("30-s bins", "highest 30 s (default)"),
  VO2max = c(bin$vo2max_absolute, rolling$vo2max_absolute),
  work_rate_peak = c(bin$work_rate_peak, rolling$work_rate_peak),
  rer_max = c(bin$rer_max, rolling$rer_max)
) |>
  gt() |>
  fmt_number(c(VO2max, work_rate_peak), decimals = 1, use_seps = FALSE) |>
  fmt_number(rer_max, decimals = 3) |>
  cols_label(
    average = "Average", VO2max = md("Highest V̇O<sub>2</sub> (mL/min)"), work_rate_peak = "Peak work rate (W)",
    rer_max = "Highest RER"
  ) |>
  gt_whippr()
```

| Average                | Highest V̇O₂ (mL/min) | Peak work rate (W) | Highest RER |
|------------------------|----------------------|--------------------|-------------|
| 30-s bins              | 3513.6               | 303.3              | 1.127       |
| highest 30 s (default) | 3541.4               | 303.3              | 1.135       |

## Upgrading your code

1.0 is a clean break: old names are gone, not deprecated. Most scripts
need the changes below.

| In 0.1.4 | In 1.0 |
|----|----|
| `read_data(path, metabolic_cart = "cosmed")` | `read_data(path)` |
| `%>%`, exported by whippr | the native pipe `|>`, or load magrittr yourself |
| `protocol_n_transitions = 3` | `protocol_onsets = c(360, 1080, 1800)`, the time of each onset |
| `cleaning_level = 0.95` | `cleaning_sd = 3` |
| `detect_outliers(method_incremental = ...)` | `cleaning_method = "model"` or `"local"` |
| `outlier` column with `"yes"` and `"no"` | `TRUE` and `FALSE` |
| `plot_outliers(data)`, `plot_incremental(data)` | `autoplot(data)` |
| The columns `plot_model` and `plot_outliers` of [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md) | `autoplot(result)` and `autoplot(result, type = "outliers")` |
| `vo2_max(plot = TRUE)` and its column `plot` | [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html) of the result |
| `vo2_max(heart_rate_column = NULL, rer_column = NULL)` | `"HR"` and `"R"` by default, left out when the file has no such column |
| In the result of [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md): `.fitted`, `.resid`, `lwr_pred`, `upr_pred` | `fitted`, `residual`, `pred_low`, `pred_high`. The confidence band (`lwr_conf`, `upr_conf`) is gone |
| In `model_summary`: `std.error`, `p.value`, `conf.low`, `conf.high` | `std_error`, `p_value`, `conf_low`, `conf_high` |
| `fit_bin_average`, `fit_phase_1_length`, `fit_baseline_length`, `fit_transition_length` required | they have defaults; set them only to change them |
| `get_residuals()`, `model_diagnostics()`, and the columns `model_residuals` and `plot_residuals` | [`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md), and [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html) of its result |
| `normalize_first_breath()`, `normalize_time()`, `normalize_transitions()`, `predict_bands()` and the other `predict_bands_*()` | gone; [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md) and [`process_data()`](https://fmmattioni.github.io/whippr/dev/reference/process_data.md) do this inside |
| `vo2_max(mrt = ...)` | gone; see [`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md) |
| `vo2_max(average_method = "bin")` was the default | `"rolling"` is the default; ask for `"bin"` to keep the old way |

For example, the kinetics analysis of the example file:

``` r

## 0.1.4
df <- read_data(path, metabolic_cart = "cosmed")
vo2_kinetics(
  .data = df, intensity_domain = "moderate", vo2_column = "VO2",
  protocol_n_transitions = 3, protocol_baseline_length = 360, protocol_transition_length = 360,
  cleaning_level = 0.95, cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  fit_level = 0.95, fit_bin_average = 5, fit_phase_1_length = 20, fit_baseline_length = 120,
  fit_transition_length = 240, verbose = TRUE
)

## 1.0
df <- read_data(path)
vo2_kinetics(
  df, intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800), protocol_baseline_length = 360, protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential")
)
```

The full list of changes is in the
[changelog](https://fmmattioni.github.io/whippr/dev/news/index.md).
