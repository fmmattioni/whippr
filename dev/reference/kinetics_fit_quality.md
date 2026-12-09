# One exponential against two

Fits one exponential and two exponentials to the same data, the breaths
of the whole transition after phase I, and compares them. A second
exponential always follows the data more closely, so the question is
whether it does so by more than its extra parameters explain.

## Usage

``` r
kinetics_fit_quality(x)
```

## Arguments

- x:

  The result of
  [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md).

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row per model: `model`, `n_points` (breaths), `parameters`,
`residual_sd` (the scatter of the breaths around the curve), `aic`,
`runs_p` (the runs test of the residuals, see
[`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md)),
and for the two exponentials the F test against one (`f`, `f_p`).

## Details

The F test is the one of Motulsky and Ransnas (1987), used for VO2
kinetics by Bell et al. (2001): \$\$F = \frac{(SS_1 - SS_2) / (df_1 -
df_2)}{SS_2 / df_2}\$\$ where `SS` is the residual sum of squares and
`df` the degrees of freedom of the model with one (1) and two (2)
exponentials. The AIC, lower for the better model, was used by Keir et
al. (2016).

Both take the data points as independent of each other. Breaths are
(Lamarra et al., 1987); the bins of an interpolated response are not.
The two models are therefore fitted to the breaths of all the
transitions, whatever `fit_data` was, from the end of phase I to the end
of the transition. Where phase II was fitted on its own, its fit is not
one of the two rows.

## References

Bell, C., Paterson, D. H., Kowalchuk, J. M., Padilla, J., & Cunningham,
D. A. (2001). A comparison of modelling techniques used to characterise
oxygen uptake kinetics during the on-transient of exercise. Experimental
Physiology, 86(5), 667-676.
[doi:10.1113/eph8602150](https://doi.org/10.1113/eph8602150)

Keir, D. A., Benson, A. P., Love, L. K., Robertson, T. C., Rossiter, H.
B., & Kowalchuk, J. M. (2016). Influence of muscle metabolic
heterogeneity in determining the VO2p kinetic response to
ramp-incremental exercise. Journal of Applied Physiology, 120(5),
503-513.
[doi:10.1152/japplphysiol.00804.2015](https://doi.org/10.1152/japplphysiol.00804.2015)

Lamarra, N., Whipp, B. J., Ward, S. A., & Wasserman, K. (1987). Effect
of interbreath fluctuations on characterizing exercise gas exchange
kinetics. Journal of Applied Physiology, 62(5), 2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)

Motulsky, H. J., & Ransnas, L. A. (1987). Fitting curves to data using
nonlinear regression: a practical and nonmathematical review. The FASEB
Journal, 1(5), 365-374.
[doi:10.1096/fasebj.1.5.3315805](https://doi.org/10.1096/fasebj.1.5.3315805)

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
kinetics_fit_quality(results)
#> # A tibble: 2 × 8
#>   model n_points parameters residual_sd   aic runs_p      f    f_p
#>   <chr>    <int>      <int>       <dbl> <dbl>  <dbl>  <dbl>  <dbl>
#> 1 mono       400          3        148. 5140.  0.838 NA     NA    
#> 2 bi         400          6        149. 5145.  0.599  0.243  0.866
```
