# VO2 kinetics

It performs the whole process of the VO2 kinetics data analysis, which
includes: data cleaning
([`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md));
outliers removal, interpolation, ensemble-averaging transitions and
bin-averaging the final dataset
([`process_data()`](https://fmmattioni.github.io/whippr/dev/reference/process_data.md)),
and modelling VO2 kinetics
([`perform_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md)).
This function is a general function that will call these separate
functions. You can also call each one of them separately if you want.

## Usage

``` r
vo2_kinetics(
  .data,
  intensity_domain = c("moderate", "heavy", "severe"),
  vo2_column = "VO2",
  protocol_onsets,
  protocol_baseline_length,
  protocol_transition_length,
  protocol_transient = c("on", "off"),
  protocol_work_rates = NULL,
  cleaning_method = NULL,
  cleaning_sd = 3,
  cleaning_baseline_fit = "linear",
  cleaning_keep_early = 20,
  fit_level = 0.95,
  fit_data = c("bins", "breaths"),
  fit_bin_average = 5,
  fit_model = c("mono", "bi", "tri"),
  fit_time_delay = TRUE,
  fit_phase_1_length = 20,
  fit_baseline_length = 120,
  fit_transition_length = NULL,
  vo2max = NULL,
  verbose = TRUE
)
```

## Arguments

- .data:

  Data retrieved from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md).
  When the transitions are in several files, a list with the data of
  each file. See `Several files` below.

- intensity_domain:

  The exercise-intensity domain that the test was performed. Either
  *moderate*, *heavy*, or *severe*.

- vo2_column:

  The name (quoted) of the column containing the absolute oxygen uptake
  (VO2) data. Default to `"VO2"`.

- protocol_onsets:

  The time, in seconds, at which each transition started. For example,
  `c(360, 1080, 1800)` for three transitions that started 6, 18 and 30
  minutes into the file. With several files, a list with the onsets of
  each file, or one onset per file.

- protocol_baseline_length:

  How many seconds before each onset are used as baseline.

- protocol_transition_length:

  How many seconds after each onset are used as transition.

- protocol_transient:

  `"on"` (the default) for the onset of exercise, or `"off"` for the
  recovery. With `"off"`, `protocol_onsets` are the times at which
  exercise stopped, the baseline is the end of exercise, and the
  transition is the recovery. See `Recovery` below.

- protocol_work_rates:

  The work rate of the baseline and of the transition, in watts, for
  example `c(20, 150)`. Default (`NULL`) leaves out the gain.

- cleaning_method:

  How the band that finds the outliers is drawn: `"model"` or `"local"`.
  Default (`NULL`) is `"model"` for the moderate domain and `"local"`
  for the heavy and severe domains, where one exponential does not
  describe the transition. See
  [`?detect_outliers`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).

- cleaning_sd:

  Half the width of that band, in standard deviations. Breaths outside
  the band are excluded. Default to `3`.

- cleaning_baseline_fit:

  How each baseline is fitted during the data cleaning: `"linear"` or
  `"exponential"`. Either one value for all the transitions, or one
  value per transition, in the order of `protocol_onsets`.

- cleaning_keep_early:

  For how many seconds after each onset no breath is flagged as an
  outlier. Default to `20`. See
  [`?detect_outliers`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).

- fit_level:

  A numeric scalar between 0 and 1 giving the confidence level for the
  parameter estimates in the final VO2 kinetics fit. Default to `0.95`.

- fit_data:

  The data that are fitted: `"bins"` (the default) for the ensemble
  average of the transitions in bins, or `"breaths"` for the breaths of
  all the transitions together. See `Confidence intervals` below.

- fit_bin_average:

  The length of the bins, in seconds, for `fit_data = "bins"`. Default
  to `5`.

- fit_model:

  The model of the transition: `"mono"` (the default), `"bi"` or
  `"tri"`. See `VO2 kinetics` below.

- fit_time_delay:

  Whether the model has a time delay. Default to `TRUE`. With `FALSE` a
  mono-exponential without delay is fitted from the onset. See
  `Other signals` below.

- fit_phase_1_length:

  The length of the phase I that you wish to exclude from the final
  exponential fit, in seconds. Default to `20`.

- fit_baseline_length:

  The length of the baseline that gives the baseline value, in seconds.
  Default to `120`.

- fit_transition_length:

  The length of the transition to perform the final exponential fit, in
  seconds, or `"auto"` to find where phase II ends. Default (`NULL`) is
  `240` for the moderate domain and `"auto"` for the heavy and severe
  domains. See `VO2 kinetics` below.

- vo2max:

  The maximal oxygen uptake of the participant, in the unit of the VO2
  column. Default (`NULL`) leaves out the values that are relative to
  it.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
of class `whippr_kinetics` containing one row and the nested columns:

- data_outliers:

  The raw data containing additional columns that identify breaths as
  outliers.

- data_processed:

  The processed data that were fitted.

- data_fitted:

  The time and VO2 that were fitted, with the fitted values and the
  residuals.

- model:

  A `nls` object. The model used in the VO2 kinetics fitting.

- model_summary:

  The parameters of the model, with their confidence intervals.

- model_derived:

  The values derived from the parameters (`term`, `estimate` and
  `unit`). See
  [`?perform_kinetics`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md).

- fit_window:

  The fits over windows of growing length, when the end of phase II was
  looked for.

Plot it with
[autoplot()](https://fmmattioni.github.io/whippr/dev/reference/autoplot.whippr_kinetics.md),
and check the analysis with
[`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md),
[`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)
and
[`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md).

## Details

The function is a wrapper of smaller functions and has important
arguments:

- **protocol\_** = sets arguments related to the protocol used.

- **cleaning\_** = sets arguments related to data cleaning.

- **fit\_** = sets arguments related to VO2 kinetics fitting.

The function works like the following sequence:

**`vo2_kinetics( )`**:

- [`detect_outliers( )`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  = separates the data into the transitions, draws a band around the
  response of each one, and flags the breaths outside the band as
  outliers.

- [`process_data( )`](https://fmmattioni.github.io/whippr/dev/reference/process_data.md)
  = removes the outliers, interpolates each transition,
  ensemble-averages all the transitions into one, and performs a
  bin-average. Time zero is the onset of the transition.

- [`perform_kinetics( )`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md)
  = performs the VO2 kinetics fitting based on the **fit\_** parameters
  given.

[autoplot()](https://fmmattioni.github.io/whippr/dev/reference/autoplot.whippr_kinetics.md)
draws the fit, the derived values, the outliers of each transition and
the search for the end of phase II.

## VO2 kinetics

Three phases are seen in the VO2 response to a step increase in work
rate (Whipp et al., 1982):

**Phase I**: the first 15 to 20 seconds, when VO2 rises because more
blood flows through the lungs, before the blood from the working muscles
arrives. It is left out of the fit (**`fit_phase_1_length`**). Benson et
al. (2017) found that removing more than 20 seconds made the estimates
worse.

**Phase II**: the exponential rise that follows, which reflects the
oxygen uptake of the muscles. It is described by its time constant
(\\\tau\\), the time needed to cover 63% of the rise.

**Phase III**: a steady state in the moderate domain, or the slow
component in the heavy and severe domains.

Phase II is fitted with a mono-exponential model: \$\$VO\_{2}(t) =
baseline + Amp \cdot (1 - e^{-(t - TD) / \tau})\$\$

where `baseline` is the VO2 before the transition, `Amp` the rise above
it that phase II is heading to, `TD` the time delay and \\\tau\\ the
time constant. The baseline is not fitted: it is the mean of the last
**`fit_baseline_length`** seconds before the onset.

### Moderate-intensity domain

VO2 reaches a steady state: 98% of the rise is covered after four time
constants. The fit does not need the whole transition, and steady-state
data add nothing to it (Bell et al., 2001), so by default the first 240
seconds are fitted (**`fit_transition_length`**).

### Heavy- and severe-intensity domains

VO2 keeps rising after phase II: the slow component. If the
mono-exponential were fitted to the whole transition, the slow component
would lengthen the time constant. Phase II is therefore fitted on its
own, up to where the slow component starts, and the slow component is
the VO2 at the end of exercise (the mean of the last 30 seconds) above
the level that phase II is heading to (Rossiter et al., 2002; Murgatroyd
et al., 2011).

Where phase II ends is found by fitting windows of growing length, from
60 seconds on (Rossiter et al., 2002). While the window only holds phase
II the time constant stays the same; once it reaches the slow component
the time constant, its confidence interval and the scatter around the
fit rise (Murgatroyd et al., 2011). In those studies the end of phase II
is judged by eye from these curves. With
`fit_transition_length = "auto"` it is found from the time constant: a
flat level followed by a straight rise is fitted to it, and phase II
ends at the bend when the time constant rises by more than 15%. This
rule is a choice of this package, so always look at
`autoplot(x, type = "window")`, which draws the level line and the
rising line over the time constants, and give `fit_transition_length` in
seconds if you read the curves differently.

With `fit_model = "bi"` a second exponential with its own time delay is
fitted for the slow component, over the whole transition (Barstow and
Mole, 1991; Bell et al., 2001), so `fit_transition_length` is not used.
The amplitude of the slow component is then its value at the end of
exercise. With `fit_model = "tri"` phase I is not left out: it is fitted
with an exponential of its own, which starts at the onset and stops
where phase II starts (Barstow et al., 1996). The rise that phase II is
heading to is then the rise of phase I plus the amplitude of phase II.

## Several files

The transitions of one analysis are often recorded in several files, one
per transition or one per visit. Read each file with
[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
and give them together as a list. Each file keeps its own time, so
`protocol_onsets` are given per file: one onset per file, or a list with
the onsets of each file.

    files <- lapply(c("visit_1.xlsx", "visit_2.xlsx", "visit_3.xlsx"), read_data)

    ## one transition in each file
    vo2_kinetics(files, protocol_onsets = c(360, 360, 400), ...)

    ## two transitions in the first file
    vo2_kinetics(files, protocol_onsets = list(c(360, 1080), 360, 400), ...)

The transitions are numbered across the files, in the order of the
files, and the analysis is the same as for one file. Only the columns
that every file has are kept, and what the first file says about the
participant is kept for all of them.
[`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)
says which file each transition is in. The time between two files is not
known, so
[`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md)
looks at the rest between heavy bouts within each file only.

## Recovery

With `protocol_transient = "off"` the recovery from exercise is analysed
in the same way: VO2 falls from the level at the end of exercise (the
baseline) with a time delay and a time constant. The first 20 seconds
are left out, as at the onset (Ozyener et al., 2001). The whole recovery
is fitted unless `fit_transition_length` is given. Ozyener et al. (2001)
found one exponential to describe the recovery from moderate and heavy
exercise, and two exponentials that start together (`fit_model = "bi"`)
to be needed after very heavy and severe exercise.

## Other signals

The same analysis applies to any signal that is measured over the
transitions: give its column in `vo2_column`. For heart rate, Gravelle
et al. (2012) fitted a mono-exponential without time delay from the
onset (`fit_time_delay = FALSE`). Fitted to VO2, the time constant of
that model is not the mean response time: a curve without delay fitted
to a response with one comes out slower, by 11 to 21% in simulated
responses without noise fitted to 240 s. The mean response time is in
`model_derived`.

## Confidence intervals

The time constant is the same whether the breaths of all transitions are
fitted together, or their ensemble average, in bins or not (Keir et al.,
2014). The confidence interval is not: interpolation to every second
adds data points without adding information, which makes the interval
too narrow (Francescato et al., 2015; Benson et al., 2017). With
`fit_data = "breaths"` the interval held the simulated value as often as
it says; with bins of 5 seconds, close to the time between breaths, it
is slightly narrow. Differences in the time constant below about 5
seconds are within the error of the method (Benson et al., 2017).

## References

Barstow, T. J., Jones, A. M., Nguyen, P. H., & Casaburi, R. (1996).
Influence of muscle fiber type and pedal frequency on oxygen uptake
kinetics of heavy exercise. Journal of Applied Physiology, 81(4),
1642-1650.
[doi:10.1152/jappl.1996.81.4.1642](https://doi.org/10.1152/jappl.1996.81.4.1642)

Barstow, T. J., & Mole, P. A. (1991). Linear and nonlinear
characteristics of oxygen uptake kinetics during heavy exercise. Journal
of Applied Physiology, 71(6), 2099-2106.
[doi:10.1152/jappl.1991.71.6.2099](https://doi.org/10.1152/jappl.1991.71.6.2099)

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

Francescato, M. P., Cettolo, V., & Bellio, R. (2015). Interpreting the
confidence intervals of model parameters of breath-by-breath pulmonary
O2 uptake. Experimental Physiology, 100(4), 475.
[doi:10.1113/EP085043](https://doi.org/10.1113/EP085043)

Gravelle, B. M. R., Murias, J. M., Spencer, M. D., Paterson, D. H., &
Kowalchuk, J. M. (2012). Adjustments of pulmonary O2 uptake and muscle
deoxygenation during ramp incremental exercise and constant-load
moderate-intensity exercise in young and older adults. Journal of
Applied Physiology, 113(9), 1466-1475.
[doi:10.1152/japplphysiol.00884.2011](https://doi.org/10.1152/japplphysiol.00884.2011)

Keir, D. A., Murias, J. M., Paterson, D. H., & Kowalchuk, J. M. (2014).
Breath-by-breath pulmonary O2 uptake kinetics: effect of data processing
on confidence in estimating model parameters. Experimental Physiology,
99(11), 1511-1522.
[doi:10.1113/expphysiol.2014.080812](https://doi.org/10.1113/expphysiol.2014.080812)

Murgatroyd, S. R., Ferguson, C., Ward, S. A., Whipp, B. J., & Rossiter,
H. B. (2011). Pulmonary O2 uptake kinetics as a determinant of
high-intensity exercise tolerance in humans. Journal of Applied
Physiology, 110(6), 1598-1606.
[doi:10.1152/japplphysiol.01092.2010](https://doi.org/10.1152/japplphysiol.01092.2010)

Ozyener, F., Rossiter, H. B., Ward, S. A., & Whipp, B. J. (2001).
Influence of exercise intensity on the on- and off-transient kinetics of
pulmonary oxygen uptake in humans. The Journal of Physiology, 533(3),
891-902.
[doi:10.1111/j.1469-7793.2001.t01-1-00891.x](https://doi.org/10.1111/j.1469-7793.2001.t01-1-00891.x)

Rossiter, H. B., Ward, S. A., Kowalchuk, J. M., Howe, F. A., Griffiths,
J. R., & Whipp, B. J. (2002). Dynamic asymmetry of phosphocreatine
concentration and O2 uptake between the on- and off-transients of
moderate- and high-intensity exercise in humans. The Journal of
Physiology, 541(3), 991-1002.
[doi:10.1113/jphysiol.2001.012910](https://doi.org/10.1113/jphysiol.2001.012910)

Whipp, B. J., Ward, S. A., Lamarra, N., Davis, J. A., & Wasserman, K.
(1982). Parameters of ventilatory and gas exchange dynamics during
exercise. Journal of Applied Physiology, 52(6), 1506-1513.
[doi:10.1152/jappl.1982.52.6.1506](https://doi.org/10.1152/jappl.1982.52.6.1506)

## Examples

``` r
## get file path from example data
path_example <- system.file("example_cosmed.xlsx", package = "whippr")

## read data
df <- read_data(path = path_example)

## VO2 kinetics analysis
results_kinetics <- vo2_kinetics(
  .data = df,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  cleaning_baseline_fit = c("linear", "exponential", "exponential"),
  verbose = FALSE
)

results_kinetics$model_summary[[1]]
#> # A tibble: 4 × 7
#>   term     estimate std_error statistic  p_value conf_low conf_high
#>   <chr>       <dbl>     <dbl>     <dbl>    <dbl>    <dbl>     <dbl>
#> 1 baseline   1029.      19.0      54.1  9.37e-26    989.     1068. 
#> 2 Amp        2047.      12.7     162.   3.77e-59   2021.     2072. 
#> 3 TD           13.3      1.40      9.46 7.32e-12     10.4      16.1
#> 4 tau          20.1      1.53     13.1  2.82e-16     17.0      23.1
results_kinetics$model_derived[[1]]
#> # A tibble: 3 × 3
#>   term                 estimate unit 
#>   <chr>                   <dbl> <chr>
#> 1 mean_response_time       33.3 s    
#> 2 time_to_steady_state     93.5 s    
#> 3 o2_deficit              996.  mL   
```
