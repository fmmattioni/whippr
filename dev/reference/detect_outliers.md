# Detect outliers

It finds the breaths that do not belong to the response, such as those
from a swallow, a cough or a sigh. A band is drawn around the response,
and the breaths outside the band are flagged as outliers.

## Usage

``` r
detect_outliers(
  .data,
  test_type = c("incremental", "kinetics"),
  vo2_column = "VO2",
  cleaning_method = NULL,
  cleaning_sd = 3,
  cleaning_baseline_fit = "linear",
  cleaning_keep_early = 20,
  protocol_onsets,
  protocol_baseline_length,
  protocol_transition_length,
  verbose = TRUE
)
```

## Arguments

- .data:

  Data retrieved from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  for a **kinetics** test, or the data retrieved from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  for an **incremental** test. For a kinetics test in several files, a
  list with the data of each file. See `Several files` in
  [`?vo2_kinetics`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md).

- test_type:

  The test to be analyzed. Either 'incremental' or 'kinetics'.

- vo2_column:

  The name (quoted) of the column containing the absolute oxygen uptake
  (VO2) data. Default to `VO2`.

- cleaning_method:

  How the band is drawn. `"model"` fits the response (kinetics tests
  only) and `"local"` uses the breaths around each breath. Default
  (`NULL`) is `"model"` for a kinetics test and `"local"` for an
  incremental test. See `Details`.

- cleaning_sd:

  Half the width of the band, in standard deviations. Default to `3`.

- cleaning_baseline_fit:

  For **kinetics** tests with `cleaning_method = "model"` only. How each
  baseline is fitted: `"linear"` (a flat line) or `"exponential"` (for a
  baseline that is the recovery of the transition before it). Either one
  value for all the transitions, or one value per transition, in the
  order of `protocol_onsets`.

- cleaning_keep_early:

  For **kinetics** tests with `cleaning_method = "model"` only. For how
  many seconds after each onset no breath is flagged. Default to `20`.
  See `Details`.

- protocol_onsets:

  For **kinetics** test only. The time, in seconds, at which each
  transition started. For example, `c(360, 1080, 1800)` for three
  transitions that started 6, 18 and 30 minutes into the file. With
  several files, a list with the onsets of each file, or one onset per
  file.

- protocol_baseline_length:

  For **kinetics** test only. How many seconds before each onset are
  used as baseline.

- protocol_transition_length:

  For **kinetics** test only. How many seconds after each onset are used
  as transition.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with the data and, for each breath, the time (`x`) and VO2 (`y`) used,
the value of the response (`fitted`), the residual (`residual`), the
band (`pred_low`, `pred_high`) and whether the breath is an `outlier`.

## Details

Breath-by-breath data scatter around the underlying response, and that
scatter is close to a Gaussian distribution (Lamarra et al., 1987). A
breath more than three standard deviations away is therefore not
expected by chance: about 3 breaths in 1000 are. Lamarra et al. (1987)
deleted the breaths more than three standard deviations from the mean,
and Benson et al. (2017) those outside the 99.7% band of the fitted
response, which is the same three standard deviations.

Two ways of drawing the band are available:

- `"model"`: each transition is fitted (a flat or exponential baseline,
  and a mono-exponential transition) and the band is the prediction band
  of the fit, as in Keir et al. (2014) and Benson et al. (2017). This is
  the default for kinetics tests. A mono-exponential does not describe
  the first seconds of a transition (phase I), so a breath there can be
  far from the fit without being wrong: Keir et al. (2014) took care not
  to delete data early in the transition. No breath is therefore flagged
  in the first `cleaning_keep_early` seconds after each onset. Keir et
  al. (2014) give no duration: the 20 seconds are the usual length of
  phase I, and a choice of this package.

- `"local"`: for each breath, a line is fitted to the 30 breaths around
  it, and the band is the prediction band of that line at the breath, as
  for `"model"`. It needs no model of the response, so it suits
  incremental tests and transitions that a mono-exponential does not
  describe. The published descriptions of this approach ("the local
  mean") do not say how many breaths to use: the 30 breaths are a choice
  of this package. With fewer breaths the band is wider, and with more a
  line no longer follows a curved response: both find fewer wrong
  breaths.

For a kinetics test, the time column of the result is counted from the
onset of each transition (the baseline has negative times), and the
breaths outside the transitions are left out.

A breath without VO2 gets no band and is not an outlier.

Plot the result with
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html):
the band, the breaths, and the outliers in red.

## References

Benson, A. P., Bowen, T. S., Ferguson, C., Murgatroyd, S. R., &
Rossiter, H. B. (2017). Data collection, handling, and fitting
strategies to optimize accuracy and precision of oxygen uptake kinetics
estimation from breath-by-breath measurements. Journal of Applied
Physiology, 123(1), 227-242.
[doi:10.1152/japplphysiol.00988.2016](https://doi.org/10.1152/japplphysiol.00988.2016)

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
## get file path from example data
path_example <- system.file("example_cosmed.xlsx", package = "whippr")

## read data
df <- read_data(path = path_example)

## detect outliers
data_outliers <- detect_outliers(
  .data = df,
  test_type = "kinetics",
  vo2_column = "VO2",
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  verbose = FALSE
 )

## plot the outliers
autoplot(data_outliers)


## get file path from example data
path_example_ramp <- system.file("ramp_cosmed.xlsx", package = "whippr")

## read data from ramp test
df_ramp <- read_data(path = path_example_ramp)

## normalize incremental test data
ramp_normalized <- incremental_normalize(
  .data = df_ramp,
  incremental_type = "ramp",
  has_baseline = TRUE,
  baseline_length = 240,
  work_rate_magic = TRUE,
  baseline_intensity = 20,
  ramp_increase = 25
)

## detect ramp outliers
data_ramp_outliers <- detect_outliers(
  .data = ramp_normalized,
  test_type = "incremental",
  vo2_column = "VO2",
  verbose = FALSE
 )
```
