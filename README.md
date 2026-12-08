
<!-- README.md is generated from README.Rmd. Please edit that file -->

# whippr <img src='man/figures/logo.png' align="right" height="240" />

<!-- badges: start -->

[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![CRAN
status](https://www.r-pkg.org/badges/version/whippr)](https://CRAN.R-project.org/package=whippr)
[![Codecov test
coverage](https://codecov.io/gh/fmmattioni/whippr/branch/master/graph/badge.svg)](https://app.codecov.io/gh/fmmattioni/whippr?branch=master)
[![R-CMD-check](https://github.com/fmmattioni/whippr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/fmmattioni/whippr/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

whippr analyses gas exchange data from cardiopulmonary exercise tests,
from the file of the metabolic cart to the result and its plot. Its
methods and defaults follow the papers that describe them, cited in the
help page of each function and in the articles.

- **Read** the file of any metabolic cart, Excel or text, with the
  units, participant, room and events: `read_data()`. [Reading
  files](https://fmmattioni.github.io/whippr/articles/reading-files.html)
- **Clean** the breaths that lie outside the response, or remove them by
  hand in a window; interpolate and average: `detect_outliers()`,
  `run_manual_cleaner()`, `interpolate()`, `perform_average()`.
  [Cleaning](https://fmmattioni.github.io/whippr/articles/cleaning.html)
- **V̇O<sub>2</sub> kinetics** of square-wave transitions in the
  moderate, heavy and severe domains, at the onset and in recovery, from
  one file or from several (one per transition or per visit), with the
  mean response time, O<sub>2</sub> deficit, gain and slow component:
  `vo2_kinetics()`.
  [Moderate](https://fmmattioni.github.io/whippr/articles/kinetics-moderate.html),
  [heavy and
  severe](https://fmmattioni.github.io/whippr/articles/kinetics-heavy.html),
  [derived
  values](https://fmmattioni.github.io/whippr/articles/kinetics-derived.html)
- **Check the kinetics**: whether the fit can be trusted, which
  transition stands out, how many transitions you need:
  `kinetics_checks()`, `kinetics_diagnostics()`,
  `kinetics_transitions()`, `transitions_needed()`.
  [Checking](https://fmmattioni.github.io/whippr/articles/kinetics-checking.html)
- **V̇O<sub>2max</sub>** from the highest 30 s of a ramp or step test,
  with the recovery found in the file and left out, a plateau test, the
  secondary criteria (reported, not used to confirm the value), a
  verification bout and the FRIEND percentile: `vo2_max()`,
  `vo2_verification()`, `vo2max_percentile()`.
  [V̇O<sub>2max</sub>](https://fmmattioni.github.io/whippr/articles/vo2max.html)
- **Thresholds and training zones**: the threshold plot against
  V̇O<sub>2</sub>, how far V̇O<sub>2</sub> lags behind a ramp, the
  constant work rate for a V̇O<sub>2</sub> such as a threshold
  (step-ramp-step included), and three or five training zones:
  `plot_thresholds()`, `incremental_mrt()`, `incremental_work_rate()`,
  `incremental_zones()`. [From thresholds to training
  zones](https://fmmattioni.github.io/whippr/articles/thresholds-zones.html),
  [ramp response
  time](https://fmmattioni.github.io/whippr/articles/ramp-mrt.html)
- **Fat and carbohydrate** oxidation and energy expenditure, their
  totals over a bout, Fatmax and the crossover point from a step test,
  and the resting metabolic rate: `substrate_oxidation()`,
  `substrate_totals()`, `fatmax()`, `resting_metabolic_rate()`.
  [Fatmax](https://fmmattioni.github.io/whippr/articles/fatmax.html),
  [resting metabolic
  rate](https://fmmattioni.github.io/whippr/articles/resting-metabolism.html)
- **Indices**: V̇<sub>E</sub>/V̇CO<sub>2</sub> slope, OUES, O<sub>2</sub>
  pulse, cycling efficiency and running economy:
  `incremental_indices()`, `cycling_efficiency()`, `running_economy()`.
  [Other
  indices](https://fmmattioni.github.io/whippr/articles/test-indices.html)
- **Reports**: a four-page report of a ramp test in one call, or built
  section by section with your lab’s name and logo, and the comparison
  of two tests of the same athlete: `incremental_report()`,
  `cpet_start()` and the other `cpet_*()` functions,
  `incremental_compare()`. [Reports and reference
  values](https://fmmattioni.github.io/whippr/articles/test-indices.html)
- **Teaching and lab tests**: a simulator of the V̇O<sub>2</sub> response
  to any load, with exhaustion above the critical power, the maximal
  accumulated oxygen deficit, the oxygen uptake after exercise,
  V̇O<sub>2</sub> from heart rate, and the ACSM equations:
  `simulate_vo2()`, `maod()`, `epoc()`, `vo2_from_heart_rate()`,
  `acsm_vo2()`.
  [Simulator](https://fmmattioni.github.io/whippr/articles/simulator.html),
  [lab
  tests](https://fmmattioni.github.io/whippr/articles/lab-tests.html)
- **Plots** for every result, in the result itself or with `autoplot()`,
  in a light and a night style, with the symbols written as in the
  papers, and the nine-panel plot of a whole test: `autoplot()`,
  `plot_wasserman()`, `theme_whippr()`, `whippr_colours()`,
  `gas_label()`. `gt_whippr()` gives your tables the same look.

## Why whippr?

The name of the package is in honor of [Prof. Brian J
Whipp](https://erj.ersjournals.com/content/39/1/1) and his invaluable
contribution to the field of exercise physiology.

## Installation

Install whippr from CRAN:

``` r
install.packages("whippr")
```

Or the development version from
[GitHub](https://github.com/fmmattioni/whippr):

``` r
# install.packages("pak")
pak::pak("fmmattioni/whippr")
```

## Read a file

`read_data()` finds the table in the file from its contents, so it does
not need to know which metabolic cart wrote it. The time comes first, in
seconds; the units, the participant and the events of the test are kept
beside the data.

``` r
library(whippr)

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

## V̇O<sub>2</sub> kinetics

Three transitions from 20 W to a moderate work rate, 6 minutes each:
whippr removes the breaths that lie outside the response, aligns and
averages the transitions, and fits the model.

``` r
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
autoplot(kinetics)
```

<img src="man/figures/README-kinetics-1.png" alt="" width="100%" />

`kinetics_checks()` then says whether the analysis can be trusted:
whether the fit follows the data, how wide the confidence interval of
the time constant is, and whether one transition changes the result.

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

## V̇O<sub>2max</sub>

A ramp test of 25 W/min after 4 minutes at 20 W. `vo2_max()` takes the
highest 30-s rolling average and tests for a plateau.

``` r
ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))

max_test <- vo2_max(
  ramp,
  vo2_relative_column = "VO2/Kg",
  incremental_type = "ramp",
  baseline_length = 240,
  work_rate_magic = TRUE,
  baseline_intensity = 20,
  ramp_increase = 25,
  verbose = FALSE
)

autoplot(max_test)
```

<img src="man/figures/README-vo2max-1.png" alt="" width="100%" />

## Learn more

The [site](https://fmmattioni.github.io/whippr/) has an article for each
item of the list above, with the evidence behind each default, and a
checklist of best practices. The
[cheatsheet](https://fmmattioni.github.io/whippr/cheatsheet.html) puts
the whole package on two pages (also as a
[PDF](https://fmmattioni.github.io/whippr/whippr-cheatsheet.pdf)).

## Metabolic carts

`read_data()` has no reader per device. It was checked against exports
from COSMED (Omnia and K5), CORTEX MetaSoft, Parvo Medics, Vyntus,
Geratherm, nSpire, CardioCoach, PNOE, Medisoft and Minato, in Excel and
text files. If a file of yours is not read well, please [open an
issue](https://github.com/fmmattioni/whippr/issues) with an example file
(without the participant’s details).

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
