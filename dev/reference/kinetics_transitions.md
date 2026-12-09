# The quality of each transition

Describes each transition of a
[`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
analysis: its baseline, its fluctuations, its time constant when it is
analysed alone, and what the analysis gives without it.

## Usage

``` r
kinetics_transitions(x)
```

## Arguments

- x:

  The result of
  [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md).

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row per transition: `transition`, `file` (which file it is in,
when the data came from several files), `onset` (in seconds, in the time
of its file), `breaths`, `outliers` (the breaths left out), `baseline`
and `baseline_slope` (per minute) over the baseline that is used in the
fit, `noise_sd` (the standard deviation of the breaths around the
response, after the onset), `amplitude_to_noise` (the amplitude of the
analysis over `noise_sd`), `tau` and `tau_interval` (the time constant
of this transition alone, and half the width of its confidence
interval), `tau_without` and `tau_interval_without` (the same when the
analysis is repeated without this transition) and `flags`. The
transitions are fitted over the window of the whole analysis.

## Details

No rule has been published for leaving a transition out, so none is left
out for you. The `flags` column says what stands out, and the choice is
yours: to analyse without a transition, leave its onset out of
`protocol_onsets`, and say so when you report the result.

The flags:

- `"has another baseline"`: its baseline is away from the median
  baseline of the transitions, by more than the breath-to-breath
  fluctuations explain and by more than 10% of the amplitude. The time
  constant is longer when exercise starts from a higher metabolic rate
  (Brittain et al., 2001; Bowen et al., 2011), so transitions from
  different baselines are not repeats of each other.

- `"has a drifting baseline"`: VO2 rises or falls over the baseline, by
  more than the fluctuations explain (p \< 0.01) and by more than 10% of
  the amplitude over the baseline that is used. VO2 may not have
  recovered from the bout before.

- `"has another time constant"`: its own time constant is away from the
  median of the transitions by more than its confidence interval
  explains. The difference between two transitions is `sqrt(2)` times as
  uncertain as one of them, so the flag comes up beyond `sqrt(2)` times
  half the width of the interval.

- `"adds noise"`: its breaths fluctuate so much more than those of the
  other transitions that the average is noisier with it than without it.
  Averaging `n` transitions divides the variance of the fluctuations by
  `n` when they fluctuate alike (Lamarra et al., 1987); a transition
  adds more than it takes away when its variance is above
  `(2n - 1) / (n - 1)` times the mean variance of the others. The
  fluctuations do differ from one trial to the next in the same
  participant (Keir et al., 2014).

The 10% in the first two flags is a choice of this package: no cut-off
has been published. The flags are prompts to look at a transition, and
they also come up by chance: in simulated tests of three to six
transitions that were all alike, `"has another time constant"` came up
in 7 to 12% of the tests, a baseline flag in 2 to 5%, and `"adds noise"`
in none.

## References

Bowen, T. S., Murgatroyd, S. R., Cannon, D. T., Cuff, T. J., Lainey, A.
F., Marjerrison, A. D., Spencer, M. D., Benson, A. P., Paterson, D. H.,
Kowalchuk, J. M., & Rossiter, H. B. (2011). A raised metabolic rate
slows pulmonary O2 uptake kinetics on transition to moderate-intensity
exercise in humans independently of work rate. Experimental Physiology,
96(10), 1049-1061.
[doi:10.1113/expphysiol.2011.058321](https://doi.org/10.1113/expphysiol.2011.058321)

Brittain, C. J., Rossiter, H. B., Kowalchuk, J. M., & Whipp, B. J.
(2001). Effect of prior metabolic rate on the kinetics of oxygen uptake
during moderate-intensity exercise. European Journal of Applied
Physiology, 86(2), 125-134.
[doi:10.1007/s004210100514](https://doi.org/10.1007/s004210100514)

Keir, D. A., Murias, J. M., Paterson, D. H., & Kowalchuk, J. M. (2014).
Breath-by-breath pulmonary O2 uptake kinetics: effect of data processing
on confidence in estimating model parameters. Experimental Physiology,
99(11), 1511-1522.
[doi:10.1113/expphysiol.2014.080812](https://doi.org/10.1113/expphysiol.2014.080812)

Lamarra, N., Whipp, B. J., Ward, S. A., & Wasserman, K. (1987). Effect
of interbreath fluctuations on characterizing exercise gas exchange
kinetics. Journal of Applied Physiology, 62(5), 2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)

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
kinetics_transitions(results)
#> # A tibble: 3 × 13
#>   transition onset breaths outliers baseline baseline_slope noise_sd
#>        <int> <dbl>   <int>    <int>    <dbl>          <dbl>    <dbl>
#> 1          1   360     238        2    1026.          -36.7     135.
#> 2          2  1080     267        2     993.         -101.      207.
#> 3          3  1800     249        2    1054.           11.3     166.
#> # ℹ 6 more variables: amplitude_to_noise <dbl>, tau <dbl>, tau_interval <dbl>,
#> #   tau_without <dbl>, tau_interval_without <dbl>, flags <chr>
```
