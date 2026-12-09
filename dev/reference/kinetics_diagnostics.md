# Check the fit of a VO2 kinetics analysis

Puts together what is needed to judge the fit of
[`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md):
the residuals and their runs test, the parameters, the solutions of the
different starts, one exponential against two
([`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md))
and the analysis without each transition
([`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)).
Print it for a short summary, and plot it with
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
for panels that each say what to look for; they need a tall plot, about
9 x 10 inches.

## Usage

``` r
kinetics_diagnostics(x)

# S3 method for class 'whippr_kinetics_diagnostics'
autoplot(object, ...)
```

## Arguments

- x:

  The result of
  [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md).

- object:

  The result of `kinetics_diagnostics()`.

- ...:

  Not used.

## Value

a `whippr_kinetics_diagnostics` object: a list with `fit` (the data
points that were fitted and the curve: `time`, `vo2`, `fitted`),
`residuals` (one row per bin: `time`, `residual`, `breaths`,
`standardized`), `runs` (the runs test), `parameters`, `starts` (the
parameters and the residual sum of squares, `deviance`, that each start
ended at), `models`
([`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md)),
`curves` (the two models over the whole transition), `transitions`
([`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md))
and `windows` (the time constant for each end of the fitted window, when
it applies).

## Details

- **The fit**: the data that were fitted, and the curve.

- **Residuals over time**: the data minus the curve. Stretches on one
  side of zero mean that the curve misses the shape of the data: a
  window that reaches into the slow component, or a phase I that was not
  left out (Rossiter et al., 2002; Murgatroyd et al., 2011). The runs
  test puts a number on it (Motulsky and Ransnas, 1987).

- **Normality of the residuals**: the confidence intervals take the
  fluctuations to be Gaussian, which Lamarra et al. (1987) found
  breath-to-breath fluctuations to be.

- **One exponential against two**: both fitted to the whole transition.
  See
  [`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md).

- **Where the fit ends**: the time constant against the end of the
  fitted window, for a mono-exponential with a time delay at the onset
  of exercise. When the end of phase II was looked for, the level line
  and the rising line that were fitted to it are drawn, and the time
  constant should be level up to the end that was chosen. Otherwise it
  should stay level whatever the end: one that keeps rising suggests a
  slow component, from a work rate above the moderate domain (Murgatroyd
  et al., 2011).

- **Each transition alone** (with more than one): the time constant and
  its interval of each transition, over the interval of the whole
  analysis. See
  [`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md).

The residuals are those of the breaths around the curve, averaged in
bins of `fit_bin_average` seconds. The runs test takes the residuals as
independent of each other. Breath-to-breath fluctuations are (Lamarra et
al., 1987), and so are means of different breaths. The residuals of the
fit itself are not when the fitted data were interpolated, because
interpolation ties each second to the next: in simulated tests that one
exponential described, the runs test rejected 13 to 16% of them on the
residuals of the fit, and 1 to 5% on the breaths.

## References

Lamarra, N., Whipp, B. J., Ward, S. A., & Wasserman, K. (1987). Effect
of interbreath fluctuations on characterizing exercise gas exchange
kinetics. Journal of Applied Physiology, 62(5), 2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)

Motulsky, H. J., & Ransnas, L. A. (1987). Fitting curves to data using
nonlinear regression: a practical and nonmathematical review. The FASEB
Journal, 1(5), 365-374.
[doi:10.1096/fasebj.1.5.3315805](https://doi.org/10.1096/fasebj.1.5.3315805)

Murgatroyd, S. R., Ferguson, C., Ward, S. A., Whipp, B. J., & Rossiter,
H. B. (2011). Pulmonary O2 uptake kinetics as a determinant of
high-intensity exercise tolerance in humans. Journal of Applied
Physiology, 110(6), 1598-1606.
[doi:10.1152/japplphysiol.01092.2010](https://doi.org/10.1152/japplphysiol.01092.2010)

Rossiter, H. B., Ward, S. A., Kowalchuk, J. M., Howe, F. A., Griffiths,
J. R., & Whipp, B. J. (2002). Dynamic asymmetry of phosphocreatine
concentration and O2 uptake between the on- and off-transients of
moderate- and high-intensity exercise in humans. The Journal of
Physiology, 541(3), 991-1002.
[doi:10.1113/jphysiol.2001.012910](https://doi.org/10.1113/jphysiol.2001.012910)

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
diagnostics <- kinetics_diagnostics(results)
diagnostics
#> Mono-exponential fitted to 44 points from 23 to 238 s (3 transitions); the data scatter 65.2 around the curve.
#> Residuals: 24 stretches above or below the curve, about 22 expected from random noise (p = 0.707): no sign that the curve misses the shape of the data.
#> Time constant: 20.1 s (95% interval 17.0 to 23.1 s); 3 of 3 first guesses reached this curve.
#> Two exponentials against one over the whole transition: F = 0.2, p = 0.866; the AIC is lower for one.
#> Each transition alone: 21.8, 18.9, 19.5 s. Without each in turn: 19.2, 20.6, 20.3 s.
## draw the panels in a tall window, about 9 x 10 inches
if (interactive()) autoplot(diagnostics)
```
