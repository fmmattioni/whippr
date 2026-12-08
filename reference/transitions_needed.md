# How many transitions are needed

It gives the confidence interval of the time constant that can be
expected from a number of repeated transitions, before any of them is
performed.

## Usage

``` r
transitions_needed(
  noise_sd,
  amplitude,
  target = 5,
  tau = 30,
  time_delay = 15,
  breath_interval = 3,
  fit_level = 0.95,
  fit_phase_1_length = 20,
  fit_transition_length = 240,
  max_transitions = 10
)
```

## Arguments

- noise_sd:

  The standard deviation of the breath-to-breath fluctuations, in the
  unit of VO2. It can be measured from a few minutes of steady-state
  breathing.

- amplitude:

  The expected rise in VO2 from baseline to the steady state, in the
  same unit.

- target:

  Half the width of the confidence interval of the time constant that is
  wanted, in seconds. Default to `5`. See `Details`.

- tau:

  The expected time constant, in seconds. Default to `30`.

- time_delay:

  The expected time delay of phase II, in seconds. Default to `15`. The
  earlier phase II starts, the more of its rise falls before
  `fit_phase_1_length` and is left out of the fit, and the wider the
  interval.

- breath_interval:

  The expected time between breaths, in seconds. Default to `3`.

- fit_level:

  The confidence level. Default to `0.95`.

- fit_phase_1_length, fit_transition_length:

  The start and the end of the data that will be fitted, in seconds from
  the onset. Default to `20` and `240`.

- max_transitions:

  The largest number of transitions to look at. Default to `10`.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with the number of transitions (`transitions`), half the width of the
confidence interval of the time constant that can be expected
(`tau_interval`), and whether it reaches the `target` (`enough`).

## Details

Breath-to-breath fluctuations make the time constant uncertain. The
uncertainty grows with the fluctuations relative to the rise in VO2, and
shrinks with the square root of the number of transitions that are
averaged (Lamarra et al., 1987). A small rise or a noisy breathing
pattern therefore needs more transitions.

The interval is the one of a mono-exponential fitted to the breaths of
all the transitions, computed from the model for breaths at regular
times. It assumes that the fluctuations are independent from breath to
breath and follow a Gaussian distribution, which Lamarra et al. (1987)
found to hold.

Benson et al. (2017) propose 5 seconds as the smallest difference in the
time constant that matters, and found four transitions to be enough for
typical data.

## References

Benson, A. P., Bowen, T. S., Ferguson, C., Murgatroyd, S. R., &
Rossiter, H. B. (2017). Data collection, handling, and fitting
strategies to optimize accuracy and precision of oxygen uptake kinetics
estimation from breath-by-breath measurements. Journal of Applied
Physiology, 123(1), 227-242.
[doi:10.1152/japplphysiol.00988.2016](https://doi.org/10.1152/japplphysiol.00988.2016)

Lamarra, N., Whipp, B. J., Ward, S. A., & Wasserman, K. (1987). Effect
of interbreath fluctuations on characterizing exercise gas exchange
kinetics. Journal of Applied Physiology, 62(5), 2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)

## Examples

``` r
## a rise of 1000 mL/min with fluctuations of 100 mL/min
transitions_needed(noise_sd = 100, amplitude = 1000)
#> # A tibble: 10 × 3
#>    transitions tau_interval enough
#>          <int>        <dbl> <lgl> 
#>  1           1         7.56 FALSE 
#>  2           2         5.30 FALSE 
#>  3           3         4.31 TRUE  
#>  4           4         3.73 TRUE  
#>  5           5         3.33 TRUE  
#>  6           6         3.04 TRUE  
#>  7           7         2.81 TRUE  
#>  8           8         2.63 TRUE  
#>  9           9         2.48 TRUE  
#> 10          10         2.35 TRUE  

## a smaller rise needs more transitions
transitions_needed(noise_sd = 100, amplitude = 500)
#> # A tibble: 10 × 3
#>    transitions tau_interval enough
#>          <int>        <dbl> <lgl> 
#>  1           1        15.1  FALSE 
#>  2           2        10.6  FALSE 
#>  3           3         8.62 FALSE 
#>  4           4         7.46 FALSE 
#>  5           5         6.66 FALSE 
#>  6           6         6.08 FALSE 
#>  7           7         5.63 FALSE 
#>  8           8         5.26 FALSE 
#>  9           9         4.96 TRUE  
#> 10          10         4.70 TRUE  
```
