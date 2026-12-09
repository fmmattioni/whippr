# Plot a VO2 kinetics analysis

The plot is drawn when it is asked for, in the style set at that time
(see
[`theme_whippr()`](https://fmmattioni.github.io/whippr/dev/reference/theme_whippr.md)).

## Usage

``` r
# S3 method for class 'whippr_kinetics'
autoplot(object, type = c("fit", "derived", "outliers", "window"), ...)
```

## Arguments

- object:

  The result of
  [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
  or
  [`perform_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md).

- type:

  `"fit"`, `"derived"`, `"outliers"` or `"window"`.

- ...:

  Not used.

## Value

a `patchwork` object.

## Details

- `type = "fit"` (the default): the fitted model over the data, with the
  residuals under it.

- `type = "outliers"`: each transition with the breaths flagged as
  outliers (the result of
  [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)).

- `type = "window"`: the fits over windows of growing length, when the
  end of phase II was looked for (`fit_transition_length = "auto"`). See
  [`?vo2_kinetics`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md).

- `type = "derived"`: each value of `model_derived` on the data, one
  panel each:

  - **Mean response time**: the model at the mean response time, TD +
    \\\tau\\ for one exponential, where it has covered 63% of its rise.

  - **Time to steady state**: the model where it has covered 98% of its
    rise, TD + 4\\\tau\\ for one exponential, and the level it is
    heading to.

  - **O2 deficit** (moderate domain): the area between the step in what
    the work needs and the data, from the onset to the end of the fit.

  - **Gain** (with `protocol_work_rates`): the rise to the level of
    phase II per watt of the step, against the 10 mL/min per W that
    moderate cycling costs (Rossiter, 2011) when VO2 is in mL/min. In
    the heavy and severe domains, also the gain at the end of exercise,
    with the slow component.

  - **Slow component** (heavy and severe domains): VO2 at the end of
    exercise above the level of phase II.

## References

Rossiter, H. B. (2011). Exercise: kinetic considerations for gas
exchange. Comprehensive Physiology, 1(1), 203-244.
[doi:10.1002/cphy.c090010](https://doi.org/10.1002/cphy.c090010)

## Examples

``` r
df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
kinetics <- vo2_kinetics(
  df,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  verbose = FALSE
)
if (interactive()) autoplot(kinetics, type = "derived")
```
