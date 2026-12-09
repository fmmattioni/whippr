# Check a VO2 kinetics analysis

Runs a set of checks on the result of
[`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md),
so that problems that are easy to miss in a table of numbers are
flagged. None of them changes the analysis: each one says what was found
and what can be done.

## Usage

``` r
kinetics_checks(x)
```

## Arguments

- x:

  The result of
  [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md).

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row per check: `check`, `status` (`"ok"`, `"note"` or
`"warning"`) and `details`. It prints as a checklist.

## Details

- **Transitions** (moderate domain): the time constant of one or two
  transitions differed by about 8 seconds from one day to the next, and
  by about 5 seconds with three or more (Spencer et al., 2011).

- **Time constant**: its confidence interval, against the 5 seconds that
  Benson et al. (2017) propose as the smallest difference that matters.

- **Bins**: bins shorter than the time between breaths repeat
  information, which makes the interval too narrow (Francescato et al.,
  2015; Benson et al., 2017).

- **Residuals**: a runs test. A run is a stretch of residuals on the
  same side of the curve. When the curve misses the shape of the data,
  the residuals stay on one side for long stretches, so there are fewer
  runs than random noise gives (Motulsky and Ransnas, 1987). It is run
  on the breaths, see `Details` of
  [`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md).

- **Fit window** (moderate domain and recovery): the data that were
  fitted should reach the steady state, `time_to_steady_state` in
  `model_derived`: four time constants after the time delay for one
  exponential (Bell et al., 2001).

- **Slow component**: in the moderate domain, whether a second
  exponential describes the transition better than one (the F test of
  Bell et al., 2001, see
  [`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md)).
  In the heavy and severe domains, whether a slow component was found at
  all.

- **Starts**: the fit is started from several first guesses of the
  parameters. When they do not all reach the same curve, the one
  reported is the best that was found (Bell et al., 2001).

- **Single transitions**: whether one transition differs from the
  others, from the flags of
  [`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md).

- **Prior exercise** (heavy and severe domains): heavy exercise changed
  the response to the next bout after 10 to 45 minutes of rest, and no
  longer after 60 (Burnley et al., 2006), so bouts less than 60 minutes
  apart are not repeats. The time is counted from the end of
  `protocol_transition_length`: when the bout went on after it, the rest
  was shorter. With several files, only the bouts of the same file are
  compared: the time between two files is not known, and a note says so
  when every bout is in its own file.

## References

Bell, C., Paterson, D. H., Kowalchuk, J. M., Padilla, J., & Cunningham,
D. A. (2001). A comparison of modelling techniques used to characterise
oxygen uptake kinetics during the on-transient of exercise. Experimental
Physiology, 86(5), 667-676.
[doi:10.1113/eph8602150](https://doi.org/10.1113/eph8602150)

Benson, A. P., Bowen, T. S., Ferguson, C., Murgatroyd, S. R., &
Rossiter, H. B. (2017). Data collection, handling, and fitting
strategies to optimize accuracy and precision of oxygen uptake kinetics
estimation from breath-by-breath measurements. Journal of Applied
Physiology, 123(1), 227-242.
[doi:10.1152/japplphysiol.00988.2016](https://doi.org/10.1152/japplphysiol.00988.2016)

Burnley, M., Doust, J. H., & Jones, A. M. (2006). Time required for the
restoration of normal heavy exercise VO2 kinetics following prior heavy
exercise. Journal of Applied Physiology, 101(5), 1320-1327.
[doi:10.1152/japplphysiol.00475.2006](https://doi.org/10.1152/japplphysiol.00475.2006)

Francescato, M. P., Cettolo, V., & Bellio, R. (2015). Interpreting the
confidence intervals of model parameters of breath-by-breath pulmonary
O2 uptake. Experimental Physiology, 100(4), 475.
[doi:10.1113/EP085043](https://doi.org/10.1113/EP085043)

Motulsky, H. J., & Ransnas, L. A. (1987). Fitting curves to data using
nonlinear regression: a practical and nonmathematical review. The FASEB
Journal, 1(5), 365-374.
[doi:10.1096/fasebj.1.5.3315805](https://doi.org/10.1096/fasebj.1.5.3315805)

Spencer, M. D., Murias, J. M., Lamb, H. P., Kowalchuk, J. M., &
Paterson, D. H. (2011). Are the parameters of VO2, heart rate and muscle
deoxygenation kinetics affected by serial moderate-intensity exercise
transitions in a single day? European Journal of Applied Physiology,
111(4), 591-600.
[doi:10.1007/s00421-010-1653-x](https://doi.org/10.1007/s00421-010-1653-x)

## Examples

``` r
df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
results <- vo2_kinetics(
  .data = df,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  verbose = FALSE
)
kinetics_checks(results)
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
