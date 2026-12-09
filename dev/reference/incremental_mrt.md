# Mean response time of a ramp test

At the start of a ramp, VO2 does not rise at once, and it then follows
the work rate with a constant lag: the mean response time (MRT). A VO2
measured during the ramp therefore belongs to a work rate that was
reached earlier. This function estimates the lag, and
[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)
uses it.

## Usage

``` r
incremental_mrt(
  .data,
  method = NULL,
  vo2_get = NULL,
  step_vo2 = NULL,
  step_work_rate = NULL,
  fit_start = 120,
  fit_level = 0.95,
  vo2_column = "VO2"
)

# S3 method for class 'whippr_mrt'
autoplot(object, ...)
```

## Arguments

- .data:

  The data retrieved either from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md),
  for a ramp test with a baseline and a work rate.

- method:

  `"step"`, `"linear"`, `"extrapolation"` or `"exponential"`. Default to
  `"step"` when `step_vo2` is given, and to `"linear"` otherwise. See
  `Details`.

- vo2_get:

  The VO2 at the gas exchange threshold (lactate threshold), which you
  have identified. All methods but `"exponential"` fit the ramp up to
  it.

- step_vo2, step_work_rate:

  For `method = "step"`: the steady-state VO2 of a moderate constant
  work rate bout (the mean of its last two minutes), and its work rate
  in watts.

- fit_start:

  For `method = "extrapolation"`: how many seconds of the ramp are left
  out before the straight rise is fitted. Default to `120`.

- fit_level:

  The confidence level of the interval. Default to `0.95`.

- vo2_column:

  The name (quoted) of the column containing the absolute oxygen uptake
  (VO2) data. Default to `"VO2"`.

- object:

  The result of `incremental_mrt()`.

- ...:

  Not used.

## Value

a `whippr_mrt`
[tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row: `method`, `mrt` (the lag in seconds), `mrt_work_rate` (the
lag in watts), `conf_low` and `conf_high` (the confidence interval of
`mrt`, not for `"step"`), `baseline_vo2`, `gain` (the rise in VO2 per
watt of the fitted ramp) and `fit_end` (the end of the fitted data, in
seconds from the start of the ramp).
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the breaths that were fitted, the fit and the mean response time.

## Details

**`"step"`** (Iannetta et al., 2019a). A bout at a constant work rate
below the gas exchange threshold is performed before the ramp, for
example six minutes at 100 W. Its steady-state VO2 is looked up on the
line of the ramp, and the work rate found there is above the work rate
of the bout by the lag. It was the most reproducible of the three in
their test and retest of 12 men: the lag of a participant varied by 15%
between two tests, against 56% (`"linear"`) and 58% (`"exponential"`).
The line of the ramp is the one of the `"linear"` method.

**`"linear"`**. A flat baseline followed by a straight rise is fitted to
VO2 against time, from 180 seconds before the ramp to the gas exchange
threshold, and the lag is where the two meet (Iannetta et al., 2019a).
It is a form of the back-extrapolation, in which the straight rise below
the threshold is drawn back to the baseline (Boone and Bourgois, 2012).
Above the threshold the slope of VO2 changes, which is why the fit stops
there.

**`"extrapolation"`**, the classical back-extrapolation (Hughson and
Inman, 1986; Boone and Bourgois, 2012). A straight line is fitted to VO2
against time from two minutes into the ramp (`fit_start`) to the gas
exchange threshold, and drawn back to the baseline VO2, the mean of the
last two minutes before the ramp. The lag is where it gets there. The
start of the ramp, when VO2 bends, is not in the fit. One to three
minutes have been left out (Wilcox et al., 2016; Markovitz et al.,
2004).

**`"exponential"`** (Whipp et al., 1981). The response of a first-order
system to a ramp, \$\$VO\_{2}(t) = baseline + S \cdot (t - \tau' \cdot
(1 - e^{-t / \tau'}))\$\$ is fitted from 180 seconds before the ramp to
the end of the test, with `t` counted from the start of the ramp. `S` is
the rise in VO2 per second and \\\tau'\\ the effective time constant,
which is the lag (Keir et al., 2016; Iannetta et al., 2019a). Iannetta
et al. (2019a) fitted it from the start of the ramp (`t = 0`) on; whippr
also fits the last 3 minutes of the baseline, as a flat line, so that
the baseline is measured rather than estimated from the ramp.

The lag is not a constant of the participant. It grows with the slope of
the ramp when it is counted in watts: 1, 2, 5, 10 and 15 W in ramps of
5, 10, 15, 25 and 30 W/min, or 7, 14, 21, 24 and 29 seconds (Iannetta et
al., 2019b). A fixed value, such as the 40 seconds that have been
assumed for a 30 W/min ramp (Wilcox et al., 2016), is therefore not
offered as a default: give it to
[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)
as a number if you want to use one. From a single test, the `"linear"`
and `"exponential"` estimates are uncertain (Hughson and Inman, 1986;
Markovitz et al., 2004): look at the interval.

The methods do not measure quite the same thing. On ramps simulated with
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
with a lag of 35 seconds and a slow component above the gas exchange
threshold, `"step"`, `"linear"` and `"extrapolation"` came within a few
seconds of the lag on average, while `"exponential"` was off by 10
seconds or more, high or low: its curve is fitted to the whole ramp, so
it follows how the end of the test bends (up with a slow component, flat
at a plateau). See the article on the ramp response time. `"linear"`
fits its straight line while VO2 may still be bending towards its final
slope; `"extrapolation"` leaves that part out and pays for it with a
wider interval. A real response is not first order (Keir et al., 2016),
which the `"step"` method does not assume.

## References

Boone, J., & Bourgois, J. (2012). The oxygen uptake response to
incremental ramp exercise: methodogical and physiological issues. Sports
Medicine, 42(6), 511-526.
[doi:10.2165/11599690-000000000-00000](https://doi.org/10.2165/11599690-000000000-00000)

Hughson, R. L., & Inman, M. D. (1986). Oxygen uptake kinetics from ramp
work tests: variability of single test values. Journal of Applied
Physiology, 61(1), 373-376.
[doi:10.1152/jappl.1986.61.1.373](https://doi.org/10.1152/jappl.1986.61.1.373)

Iannetta, D., Murias, J. M., & Keir, D. A. (2019a). A simple method to
quantify the VO2 mean response time of ramp-incremental exercise.
Medicine & Science in Sports & Exercise, 51(5), 1080-1086.
[doi:10.1249/MSS.0000000000001880](https://doi.org/10.1249/MSS.0000000000001880)

Iannetta, D., de Almeida Azevedo, R., Keir, D. A., & Murias, J. M.
(2019b). Establishing the VO2 versus constant-work-rate relationship
from ramp-incremental exercise: simple strategies for an unsolved
problem. Journal of Applied Physiology, 127(6), 1519-1527.
[doi:10.1152/japplphysiol.00508.2019](https://doi.org/10.1152/japplphysiol.00508.2019)

Keir, D. A., Benson, A. P., Love, L. K., Robertson, T. C., Rossiter, H.
B., & Kowalchuk, J. M. (2016). Influence of muscle metabolic
heterogeneity in determining the VO2p kinetic response to
ramp-incremental exercise. Journal of Applied Physiology, 120(5),
503-513.
[doi:10.1152/japplphysiol.00804.2015](https://doi.org/10.1152/japplphysiol.00804.2015)

Markovitz, G. H., Sayre, J. W., Storer, T. W., & Cooper, C. B. (2004).
On issues of confidence in determining the time constant for oxygen
uptake kinetics. British Journal of Sports Medicine, 38(5), 553-560.
[doi:10.1136/bjsm.2003.004721](https://doi.org/10.1136/bjsm.2003.004721)

Whipp, B. J., Davis, J. A., Torres, F., & Wasserman, K. (1981). A test
to determine parameters of aerobic function during exercise. Journal of
Applied Physiology, 50(1), 217-221.
[doi:10.1152/jappl.1981.50.1.217](https://doi.org/10.1152/jappl.1981.50.1.217)

Wilcox, S. L., Broxterman, R. M., & Barstow, T. J. (2016). Constructing
quasi-linear VO2 responses from nonlinear parameters. Journal of Applied
Physiology, 120(2), 121-129.
[doi:10.1152/japplphysiol.00507.2015](https://doi.org/10.1152/japplphysiol.00507.2015)

## Examples

``` r
df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
ramp <- incremental_normalize(
  df,
  incremental_type = "ramp",
  baseline_length = 240,
  work_rate_magic = TRUE,
  baseline_intensity = 20,
  ramp_increase = 25
)
ramp <- detect_outliers(ramp, test_type = "incremental", verbose = FALSE)

## with a gas exchange threshold of 2000 mL/min, identified elsewhere
mrt <- incremental_mrt(ramp, vo2_get = 2000)
mrt
#> # A tibble: 1 × 8
#>   method   mrt mrt_work_rate conf_low conf_high baseline_vo2  gain fit_end
#>   <chr>  <dbl>         <dbl>    <dbl>     <dbl>        <dbl> <dbl>   <dbl>
#> 1 linear  57.3          23.9     42.4      72.2         886.  9.85    318.
autoplot(mrt)

incremental_mrt(ramp, method = "exponential")
#> # A tibble: 1 × 8
#>   method        mrt mrt_work_rate conf_low conf_high baseline_vo2  gain fit_end
#>   <chr>       <dbl>         <dbl>    <dbl>     <dbl>        <dbl> <dbl>   <dbl>
#> 1 exponential  79.6          33.2     60.1      99.2         875.  11.1     680
```
