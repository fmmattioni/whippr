
<!-- README.md is generated from README.Rmd. Please edit that file -->

<div align="center">

<a href="https://fmmattioni.github.io/whippr/"><img src="man/figures/logo.png" width="200px" alt="whippr logo"/></a>

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/whippr)](https://CRAN.R-project.org/package=whippr)
[![R-CMD-check](https://github.com/fmmattioni/whippr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/fmmattioni/whippr/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/fmmattioni/whippr/branch/master/graph/badge.svg)](https://app.codecov.io/gh/fmmattioni/whippr?branch=master)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![Monthly
downloads](https://cranlogs.r-pkg.org/badges/last-month/whippr?color=blue)](https://CRAN.R-project.org/package=whippr)
[![Total
downloads](https://cranlogs.r-pkg.org/badges/grand-total/whippr?color=blue)](https://CRAN.R-project.org/package=whippr)
<!-- badges: end -->

</div>

**whippr** analyses gas exchange data from cardiopulmonary exercise
tests, from the file of the metabolic cart to the result and its plot:
V̇O<sub>2</sub> kinetics in every intensity domain, V̇O<sub>2max</sub>,
thresholds and training zones, fat and carbohydrate oxidation, the
indices of an incremental test and a report of it. Its methods and
defaults follow the papers that describe them, cited in the help page of
each function and in the articles.

## What it does

| To | Use | You get |
|----|----|----|
| [Read a file](https://fmmattioni.github.io/whippr/articles/reading-files.html) | `read_data()` | the data of any metabolic cart, Excel or text, with the units, the participant, the room and the events |
| [Clean the data](https://fmmattioni.github.io/whippr/articles/cleaning.html) | `detect_outliers()`, `run_manual_cleaner()`, `interpolate()`, `perform_average()` | the breaths that lie outside the response, found or removed by hand in a window; then interpolated and averaged |
| Fit V̇O<sub>2</sub> kinetics ([moderate](https://fmmattioni.github.io/whippr/articles/kinetics-moderate.html), [heavy and severe](https://fmmattioni.github.io/whippr/articles/kinetics-heavy.html)) | `vo2_kinetics()` | square-wave transitions at the onset and in recovery, from one file or from several, with the time constant and its interval, and the [mean response time, O<sub>2</sub> deficit, gain](https://fmmattioni.github.io/whippr/articles/kinetics-derived.html) and slow component |
| [Check the kinetics](https://fmmattioni.github.io/whippr/articles/kinetics-checking.html) | `kinetics_checks()`, `kinetics_diagnostics()`, `kinetics_transitions()`, `transitions_needed()` | whether the fit can be trusted, which transition stands out, and how many transitions you need |
| [Find V̇O<sub>2max</sub>](https://fmmattioni.github.io/whippr/articles/vo2max.html) | `vo2_max()`, `vo2_verification()` | the highest 30 s of a ramp or step test, with the recovery left out, a plateau test, the secondary criteria (reported, not used to confirm the value) and a verification bout |
| [Compare with the population](https://fmmattioni.github.io/whippr/articles/test-indices.html#reference-values-for-vo2max) | `vo2max_percentile()` | the percentile of a V̇O<sub>2max</sub> among adults of the same sex and age group in the FRIEND registry |
| [Find the thresholds and make zones](https://fmmattioni.github.io/whippr/articles/thresholds-zones.html) | `plot_thresholds()`, `incremental_zones()` | the responses against V̇O<sub>2</sub> to set the thresholds by eye, then three or five training zones |
| [Prescribe a constant work rate](https://fmmattioni.github.io/whippr/articles/ramp-mrt.html) | `incremental_mrt()`, `incremental_work_rate()` | how far V̇O<sub>2</sub> lags behind a ramp, and the constant work rate for a V̇O<sub>2</sub> such as a threshold (step-ramp-step included) |
| [Measure fat and carbohydrate use](https://fmmattioni.github.io/whippr/articles/fatmax.html) | `substrate_oxidation()`, `substrate_totals()`, `fatmax()` | oxidation and energy expenditure, their totals over a bout, and Fatmax and the crossover point from a step test |
| [Measure resting metabolism](https://fmmattioni.github.io/whippr/articles/resting-metabolism.html) | `resting_metabolic_rate()` | the resting metabolic rate from the steadiest minutes at rest, and the rate predicted from body size, age and sex |
| [Compute the indices of a test](https://fmmattioni.github.io/whippr/articles/test-indices.html) | `incremental_indices()`, `cycling_efficiency()`, `running_economy()` | V̇<sub>E</sub>/V̇CO<sub>2</sub> slope, OUES, O<sub>2</sub> pulse, cycling efficiency and running economy |
| [Report a test](https://fmmattioni.github.io/whippr/articles/test-indices.html#the-test-as-a-report) | `incremental_report()`, `cpet_start()` and the other `cpet_*()` | a four-page report of a ramp test in one call, or built section by section with your lab’s name and logo |
| [Compare two tests](https://fmmattioni.github.io/whippr/articles/comparing-tests.html) | `incremental_compare()` | the change in V̇O<sub>2max</sub>, peak work rate and the V̇O<sub>2</sub> at the thresholds, and whether each is larger than two tests differ by when nothing changed |
| [Teach](https://fmmattioni.github.io/whippr/articles/simulator.html) | `simulate_vo2()` | the V̇O<sub>2</sub> response to any load, with exhaustion above the critical power |
| [Run lab tests](https://fmmattioni.github.io/whippr/articles/lab-tests.html) | `maod()`, `epoc()`, `vo2_from_heart_rate()`, `acsm_vo2()` | the maximal accumulated oxygen deficit, the oxygen uptake after exercise, V̇O<sub>2</sub> from heart rate, and the ACSM equations |
| Plot | `autoplot()`, `plot_wasserman()`, `theme_whippr()`, `gt_whippr()` | a plot for every result, in a light and a night style, with the symbols written as in the papers; the nine-panel plot of a whole test; your tables in the same look |

## The charts

Every result has a plot, made to explain itself. Click a chart for the
article behind it.

<table>

<tr>

<td width="50%" valign="top">

<a href="https://fmmattioni.github.io/whippr/articles/kinetics-moderate.html"><img src="man/figures/readme/gallery-kinetics.png" alt="V̇O2 rising from 20 W to a moderate work rate, three transitions averaged, the fitted exponential with the time constant of 20.1 s and its 95% interval, and the residuals below"></a><br><b>Moderate
kinetics</b>: three transitions averaged and fitted, with the time
constant, its 95% interval and the residuals.
<code>autoplot(kinetics)</code>
</td>

<td width="50%" valign="top">

<a href="https://fmmattioni.github.io/whippr/articles/kinetics-heavy.html"><img src="man/figures/readme/gallery-heavy.png" alt="A simulated heavy transition: the fitted primary component, and the slow component of 131 mL/min that rises after it"></a><br><b>Heavy
exercise</b>: the primary component, and the slow component that rises
after it (simulated). <code>autoplot(vo2_kinetics(…))</code>
</td>

</tr>

<tr>

<td width="50%" valign="top">

<a href="https://fmmattioni.github.io/whippr/articles/kinetics-checking.html"><img src="man/figures/readme/gallery-diagnostics.png" alt="Six panels checking a kinetics fit: the fit, residuals over time, their normality, one exponential against two, the time constant by end of the fitted window, and each transition alone"></a><br><b>Checking
the fit</b>: residuals, one exponential against two, where the fit ends,
and each transition alone.
<code>autoplot(kinetics_diagnostics(kinetics))</code>
</td>

<td width="50%" valign="top">

<a href="https://fmmattioni.github.io/whippr/articles/test-indices.html#the-nine-panel-plot-of-wasserman"><img src="man/figures/readme/gallery-wasserman.png" alt="The nine-panel plot of a ramp test: gas exchange, heart rate, ventilation, ventilatory equivalents, end-tidal pressures, RER and tidal volume"></a><br><b>The
nine-panel plot</b> of Wasserman: how the heart, the lungs and the gas
exchange respond, on one page. <code>plot_wasserman(ramp)</code>
</td>

</tr>

<tr>

<td width="50%" valign="top">

<a href="https://fmmattioni.github.io/whippr/articles/vo2max.html"><img src="man/figures/readme/gallery-vo2max.png" alt="V̇O2 against work rate in a ramp test, the highest 30-s average of 3,541 mL/min, and the rise of V̇O2 per watt before the end and over the final 50 W"></a><br><b>V̇O<sub>2max</sub>
or peak</b>: the highest 30-s average, and whether V̇O<sub>2</sub>
levelled off at the end. <code>autoplot(vo2_max(…))</code>
</td>

<td width="50%" valign="top">

<a href="https://fmmattioni.github.io/whippr/articles/test-indices.html#reference-values-for-vo2max"><img src="man/figures/readme/gallery-percentile.png" alt="The distribution of V̇O2max of men aged 30 to 39 on a cycle ergometer in the FRIEND registry, with a test at the 86th percentile"></a><br><b>Against
the population</b>: where a V̇O<sub>2max</sub> lies among adults of the
same sex and age group (FRIEND).
<code>autoplot(vo2max_percentile(…))</code>
</td>

</tr>

<tr>

<td width="50%" valign="top">

<a href="https://fmmattioni.github.io/whippr/articles/thresholds-zones.html"><img src="man/figures/readme/gallery-zones.png" alt="Five training zones as bands of constant work rate, colored by intensity domain, with the heart rate at each boundary"></a><br><b>Training
zones</b>: three or five, as constant work rates, with the heart rate at
each boundary. <code>autoplot(incremental_zones(…))</code>
</td>

<td width="50%" valign="top">

<a href="https://fmmattioni.github.io/whippr/articles/fatmax.html"><img src="man/figures/readme/gallery-fatmax.png" alt="Fat oxidation against V̇O2 in a step test, the curve fitted to the steps, the maximal fat oxidation of 0.52 g/min, the Fatmax zone and the crossover point"></a><br><b>Fatmax</b>:
the highest fat oxidation of a step test, the Fatmax zone and the
crossover point (simulated). <code>autoplot(fatmax(…))</code>
</td>

</tr>

<tr>

<td width="50%" valign="top">

<a href="https://fmmattioni.github.io/whippr/articles/thresholds-zones.html"><img src="man/figures/readme/gallery-thresholds.png" alt="Eight panels of a ramp test, each saying what to look for, with the gas exchange threshold and the respiratory compensation point drawn across them"></a><br><b>Finding
the thresholds</b>: one panel per response, each with what to look for,
and the thresholds you set drawn across all of them.
<code>plot_thresholds(ramp, vo2_get, vo2_rcp)</code>
</td>

<td width="50%" valign="top">

<a href="https://fmmattioni.github.io/whippr/articles/test-indices.html#the-test-as-a-report"><img src="man/figures/readme/gallery-report.png" alt="The first page of a ramp test report: the participant, the peak values and thresholds, the V̇O2 against work rate, the training zones and the indices of the test"></a><br><b>A
report of the test</b>: four pages in one HTML file; this is the first.
<code>incremental_report(ramp, …)</code>
</td>

</tr>

</table>

## Installation

``` r
install.packages("whippr")

# development version
# install.packages("pak")
pak::pak("fmmattioni/whippr")
```

## Get started

`read_data()` finds the table in the file from its contents, so it does
not need to know which metabolic cart wrote it. Here, three transitions
from 20 W to a moderate work rate, 6 minutes each: `vo2_kinetics()`
removes the breaths that lie outside the response, aligns and averages
the transitions, and fits the model; `kinetics_checks()` says whether
the result can be trusted.

``` r
library(whippr)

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

`autoplot(kinetics)` draws the first chart above. For a ramp test,
`vo2_max()`, `plot_thresholds()`, `incremental_zones()` and
`incremental_report()` go from the file to a
[report](https://fmmattioni.github.io/whippr/articles/test-indices.html#the-test-as-a-report).
The [cheatsheet](https://fmmattioni.github.io/whippr/cheatsheet.html)
puts the whole package on two pages (also as a
[PDF](https://fmmattioni.github.io/whippr/whippr-cheatsheet.pdf)), and
[Get started](https://fmmattioni.github.io/whippr/articles/whippr.html)
walks through all of it.

## Learn more

- [Get
  started](https://fmmattioni.github.io/whippr/articles/whippr.html):
  the whole workflow, task by task.
- [Best practices, with the
  evidence](https://fmmattioni.github.io/whippr/articles/best-practices.html):
  how to run a test and analyse it, as a checklist with sources.
- An article for each row of the table above, with the evidence behind
  each default.
- [What’s new in whippr
  1.0](https://fmmattioni.github.io/whippr/articles/whats-new.html).

## Metabolic carts

`read_data()` has no reader per device. It was checked against exports
from COSMED (Omnia and K5), CORTEX MetaSoft, Parvo Medics, Vyntus,
Geratherm, nSpire, CardioCoach, PNOE, Medisoft and Minato, in Excel and
text files. If a file of yours is not read well, please [open an
issue](https://github.com/fmmattioni/whippr/issues) with an example file
(without the participant’s details).

## Why whippr?

The name of the package is in honor of [Prof. Brian J
Whipp](https://erj.ersjournals.com/content/39/1/1) and his invaluable
contribution to the field of exercise physiology.

## Code of conduct

Please note that this project is released with a [Contributor Code of
Conduct](https://www.contributor-covenant.org/version/1/0/0/code-of-conduct.html).
By participating in this project you agree to abide by its terms.

<div>

Icons made by
<a href="https://www.flaticon.com/authors/monkik" title="monkik">monkik</a>
from
<a href="https://www.flaticon.com/" title="Flaticon">www.flaticon.com</a>

</div>
