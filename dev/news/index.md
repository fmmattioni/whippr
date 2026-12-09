# Changelog

## whippr (development version)

## whippr 1.0.0

CRAN release: 2026-12-09

- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws the data: the outliers after
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md),
  the test after
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md).
  [`plot_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/plot_outliers.md)
  and
  [`plot_incremental()`](https://fmmattioni.github.io/whippr/dev/reference/plot_incremental.md)
  are gone.
- New `options(whippr.style = "night")` draws every plot on a dark
  background. New
  [`whippr_colours()`](https://fmmattioni.github.io/whippr/dev/reference/whippr_colours.md)
  gives the colors of a style.
- Plots write VO2, VCO2, VE, PETO2 and PETCO2 with their symbols. New
  [`gas_label()`](https://fmmattioni.github.io/whippr/dev/reference/gas_code.md)
  and
  [`gas_code()`](https://fmmattioni.github.io/whippr/dev/reference/gas_code.md)
  do the same in your own plots.
- Result columns are in snake_case: `conf_low`, `conf_high`,
  `std_error`, `p_value`, `fitted`, `residual`, `pred_low`, `pred_high`,
  and in
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  and
  [`vo2_verification()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_verification.md)
  `vo2max_absolute`, `vo2max_relative`, `work_rate_peak`,
  `heart_rate_max`, `rer_max`, `vo2max_incremental` and
  `vo2_verification`.
- [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
  and
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  take the transitions from several files.
- [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  finds the end of the test when the file holds the recovery.
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  and
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  report the secondary criteria of V̇O2max when given `age`, `lactate` or
  `rpe`.
- New
  [`vo2_to_energy()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_to_energy.md)
  converts V̇O2 to kcal/min, kJ/min or watts from the RER, and
  [`convert_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/convert_vo2.md)
  converts V̇O2 between L/min, mL/min, mL/kg/min and METs.
- New
  [`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)
  draws the responses of an incremental test against V̇O2, in the order
  of the [Exercise Thresholds App](https://exercisethresholds.com/),
  with the thresholds you give. It also takes averaged data.
- New
  [`incremental_zones()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_zones.md)
  builds three or five training zones from the thresholds, as constant
  work rates with V̇O2 and heart rate, and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws them.
- New
  [`incremental_report()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_report.md)
  writes a report of a ramp test to `file`, on four ISO B4 pages (they
  print on A4 at 84%), and the `cpet_*()` functions build one section by
  section. `options(whippr.web_font = FALSE)` keeps the report from
  loading its font from the web. New
  [`gt_whippr()`](https://fmmattioni.github.io/whippr/dev/reference/gt_whippr.md)
  styles a gt table.
- New
  [`incremental_compare()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_compare.md)
  compares two incremental tests of the same athlete against the
  test-retest noise.
- New
  [`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
  simulates the breath-by-breath V̇O2 of any sequence of loads, for
  teaching, with phase I (`phase1_fraction`, `phase1_tau`), the slow
  drift of long exercise (`drift`, `drift_start`) and exhaustion above
  the critical power (`w_prime`).
- New
  [`substrate_totals()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_totals.md)
  gives the grams of fat and carbohydrate and the energy of a bout.
- New
  [`resting_metabolic_rate()`](https://fmmattioni.github.io/whippr/dev/reference/resting_metabolic_rate.md)
  gives the resting metabolic rate from the steadiest minutes, with the
  predicted value, and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws it.
- New
  [`maod()`](https://fmmattioni.github.io/whippr/dev/reference/maod.md)
  gives the maximal accumulated oxygen deficit, and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws it.
- New
  [`epoc()`](https://fmmattioni.github.io/whippr/dev/reference/epoc.md)
  gives the excess oxygen uptake after exercise, and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws it.
- New
  [`vo2_from_heart_rate()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_from_heart_rate.md)
  estimates V̇O2 from heart rate with an individual calibration.
- New
  [`acsm_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/acsm_vo2.md)
  gives the V̇O2 of the ACSM metabolic equations.
- [`print()`](https://rdrr.io/r/base/print.html) shows the metadata of
  the file above the data.
- [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  also finds the time column from its values.
- A short “Get started” vignette replaces the two old vignettes, and the
  site has an article for each analysis, with the evidence behind its
  defaults, and a two-page cheatsheet.
- Every plot has a new look, on white: the data and their fit in blue,
  the answer in green with its value written beside it.
  `options(whippr.style = "classic")` brings back the cream background.
  [`theme_whippr()`](https://fmmattioni.github.io/whippr/dev/reference/theme_whippr.md)
  has a `style` argument and a smaller default size.
- whippr needs ggplot2 4.0.0 or later, and no longer the ggforce
  package.
- New
  [`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md)
  gives the indices of an incremental test: OUES, V̇E/V̇CO2 slope, nadir
  and value at the gas exchange threshold, dVO2/dWR, O2 pulse, heart
  rate reserve and recovery, breathing frequency and breathing reserve.
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws each index on its data.
- New
  [`cycling_efficiency()`](https://fmmattioni.github.io/whippr/dev/reference/cycling_efficiency.md)
  and
  [`running_economy()`](https://fmmattioni.github.io/whippr/dev/reference/running_economy.md)
  for step tests, and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws them.
- New
  [`vo2max_percentile()`](https://fmmattioni.github.io/whippr/dev/reference/vo2max_percentile.md)
  places a V̇O2max among the FRIEND reference values
  (`friend_reference`), and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws it. New `fatmax_reference` data.
- New
  [`plot_wasserman()`](https://fmmattioni.github.io/whippr/dev/reference/plot_wasserman.md)
  draws the nine-panel plot of an incremental test, with the values to
  look for in each panel.
- New
  [`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md)
  calculates fat and carbohydrate oxidation and energy expenditure from
  V̇O2 and V̇CO2.
- New
  [`fatmax()`](https://fmmattioni.github.io/whippr/dev/reference/fatmax.md)
  finds the maximal fat oxidation, Fatmax, the Fatmax zone, Fatmin and
  the crossover point of a step test, and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws them.
- New
  [`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
  estimates the mean response time of a ramp test, from a moderate bout
  before the ramp, a flat baseline followed by a straight rise, the
  back-extrapolation, or an exponential, and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws it.
- New
  [`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)
  gives the constant work rate at which a V̇O2 of the ramp test is
  reached, with a correction above the gas exchange threshold (Caen’s
  gap, or step-ramp-step) up to `vo2_rcp`.
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  and
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  take the highest 30 consecutive seconds by default
  (`average_method = "rolling"`), and can average in breaths
  (`average_unit`).
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  and
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  test whether V̇O2 reached a plateau (`plateau`, `final_increase`,
  `expected_increase`), for ramp and step tests.
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  and
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  analyse the test itself: the baseline and the recovery are left out.
  New `test_end` in
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  marks the recovery.
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  and
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  return the duration of the test and how the values were averaged, with
  the unit of each result column in the `units` attribute. The peak work
  rate is no longer cut to a whole watt.
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  and
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  no longer have a `plot` argument or column:
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws the result, with the plateau test and the unit of the file. It
  no longer needs the ggforce and ggtext packages.
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  and
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  read heart rate from `HR` and the RER from `R` by default, and leave
  them out when the file has no such column.
- New
  [`vo2_verification()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_verification.md)
  compares a verification bout with the incremental test.
- The `mrt` argument of
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  and the `...` of
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  are gone.
- whippr no longer exports the `%>%` pipe, and no longer depends on
  dplyr, tidyr, stringr, glue, cli, magrittr, purrr, zoo, broom,
  nlstools, lubridate and rlang.
- New
  [`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md)
  runs a list of checks on a V̇O2 kinetics analysis.
- New
  [`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)
  describes each transition, alone and left out, and flags the ones that
  stand out.
- New
  [`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md)
  compares one exponential with two.
- New
  [`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md)
  summarises the fit in a `whippr_kinetics_diagnostics`, and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws it.
- [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
  and
  [`perform_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md)
  return a `whippr_kinetics` tibble that carries the settings of the
  analysis. The `plot_model` and `plot_outliers` columns are gone:
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws the fit, and `type = "outliers"`, `"window"` or `"derived"` the
  outliers, the fitted windows or each derived value on the data.
- `get_residuals()` and `model_diagnostics()` are gone, with the
  `model_residuals` and `plot_residuals` columns: use
  [`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md).
- New `fit_model = "tri"` also fits phase I, as a third exponential.
- New `protocol_transient = "off"` analyses the recovery from exercise.
- New `fit_time_delay = FALSE` fits a mono-exponential without time
  delay from the onset, as used for heart rate and for the mean response
  time.
- New
  [`transitions_needed()`](https://fmmattioni.github.io/whippr/dev/reference/transitions_needed.md)
  gives the confidence interval of the time constant to expect from a
  number of transitions, before they are performed, for a given time
  delay (`time_delay`).
- [`perform_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md)
  stops with a clear message when the signal does not change.
- [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
  and
  [`perform_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md)
  analyse transitions in the heavy and severe domains: phase II is
  fitted on its own and the slow component is the V̇O2 at the end of
  exercise above the level phase II is heading to.
- `fit_transition_length = "auto"` (the default in the heavy and severe
  domains) finds where phase II ends. `fit_window` holds the fits it is
  based on, and `autoplot(type = "window")` draws them with the two
  lines that give the end of phase II.
- New `fit_model = "bi"` fits a second exponential for the slow
  component.
- New `fit_data = "breaths"` fits the breaths of all the transitions
  together.
- New `model_derived` in the results (`term`, `estimate`, `unit`): the
  mean response time and the time to steady state of the whole model,
  the O2 deficit, the gain and the slow component.
- New `protocol_work_rates` and `vo2max` arguments for the gain and the
  values relative to V̇O2max.
- `fit_bin_average`, `fit_phase_1_length`, `fit_baseline_length` and
  `fit_transition_length` have default values.
- [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
  and
  [`perform_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md)
  no longer print with the cli package; `...` is gone.
- [`run_manual_cleaner()`](https://fmmattioni.github.io/whippr/dev/reference/run_manual_cleaner.md)
  returns the data with the breaths excluded by hand in the `outlier`
  column, starts from the outliers found by
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md),
  and prints the
  [`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md)
  call that repeats the cleaning. It needs the shiny package only.
- New
  [`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md)
  sets the outliers of the data by row.
- [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  and
  [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
  describe a kinetics protocol by the onset time of each transition
  (`protocol_onsets`). `protocol_n_transitions` is gone.
- [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  flags the breaths more than three standard deviations from the
  response (`cleaning_sd = 3`). `cleaning_level` is gone.
- [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  has two ways of drawing the band, chosen with `cleaning_method`:
  `"model"` for kinetics tests and `"local"`, which needs no model, for
  any test. `method_incremental` is gone.
- [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  does not flag breaths in the first 20 seconds after an onset when it
  uses the model band (`cleaning_keep_early`).
- [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  returns the `outlier` column as `TRUE` or `FALSE`.
- [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md),
  [`interpolate()`](https://fmmattioni.github.io/whippr/dev/reference/interpolate.md)
  and
  [`perform_average()`](https://fmmattioni.github.io/whippr/dev/reference/perform_average.md)
  find the time column by its name, wherever it is in the data.
- [`interpolate()`](https://fmmattioni.github.io/whippr/dev/reference/interpolate.md)
  gives the data at whole seconds and leaves out empty columns.
  [`interpolate()`](https://fmmattioni.github.io/whippr/dev/reference/interpolate.md)
  and
  [`perform_average()`](https://fmmattioni.github.io/whippr/dev/reference/perform_average.md)
  leave out the breaths flagged as outliers.
- [`process_data()`](https://fmmattioni.github.io/whippr/dev/reference/process_data.md)
  and
  [`perform_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md)
  take the data as `.data`, and leave out breaths without V̇O2.
  [`process_data()`](https://fmmattioni.github.io/whippr/dev/reference/process_data.md)
  no longer needs `protocol_baseline_length`.
- `normalize_first_breath()`, `normalize_time()`,
  `normalize_transitions()`, `predict_bands()`,
  `predict_bands_baseline()` and `predict_bands_transition()` are gone.
- [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  reads the file of any metabolic cart: the data table is found from the
  contents of the file. The `metabolic_cart` argument is gone
  ([\#16](https://github.com/fmmattioni/whippr/issues/16)).
- [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  reads text files (comma, semicolon, tab, with quoted fields, decimal
  commas and thousands separators) as well as Excel files, whatever the
  file extension.
- [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  keeps the participant, environment and test information of the file in
  the `metadata` attribute, the units of the columns in `units`, the
  events of the test in `events`, and a summary of how the file was read
  in `read_report`.
- [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  gives every time column in seconds, with the time column first, reads
  units in brackets such as `(l/min)` and times in milliseconds, and
  stops when the file has no time column.
- [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  reads values such as `>.39` as numbers, and `-` or `n/a` as missing
  ([\#17](https://github.com/fmmattioni/whippr/issues/17)).
- [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  has a `sheet` argument for Excel files with more than one sheet.
- The print header no longer shows the metabolic cart.
- `perform_average(bin_method = "round")` makes bins of equal length.
- `perform_average(type = "rolling")` warns when the data are not
  second-by-second.
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  and
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  work without outlier detection.
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  and
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  respect `average_method = "rolling"`.
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  and
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  use full bins only.
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  ignores missing heart rate values.
- `vo2_max(verbose = FALSE)` prints nothing.
- [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  works when the time column is not called `t`.
- [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  gives the right step work rates for any step protocol. Without
  `step_start`, the first step is one `step_increase` above baseline.
- The print header shows “no baseline” for tests without a baseline.

## whippr 0.1.4

CRAN release: 2025-07-13

- Fixed an issue with the
  [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  function that the `aaverage_length` argument was not being correctly
  considered ([\#15](https://github.com/fmmattioni/whippr/issues/15)).
- Fixed issue with reading data from Parvo metabolic cart
  ([\#14](https://github.com/fmmattioni/whippr/issues/14)).
- Modified default bin average method from `round` to `ceiling`.

## whippr 0.1.3

CRAN release: 2024-02-19

- Removed `usethis` dependency.
- Fixed typos.
- Fixed `ggplot2`, `tidyselect`, and `tibble` warnings.
- Adjusted documentation as requested by CRAN.

## whippr 0.1.2

CRAN release: 2022-09-09

- Fixed a bug in `read_data.cosmed()` that made the time column to
  return `NA` values when the test was longer than one hour.
- Added a `custom` option to
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md).

## whippr 0.1.1

- Updated docs with `roxygen 7.2.1`.

## whippr 0.1.0

CRAN release: 2022-03-09

- General cleanup has been performed to reduce dependencies.

## whippr 0.0.0.9000

### Breaking changes

- The following function calls were simplified:

  - [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
    and
    [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
    = `time_column` argument not needed anymore (this is automatically
    taken from
    [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
    now).
  - [`plot_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/plot_outliers.md)
    = `test_type` argument not needed anymore (this is automatically
    taken from
    [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
    now).
  - [`perform_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md)
    = `time_column` and `vo2_column` arguments not needed anymore (this
    is automatically taken from
    [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
    and
    [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)).

### New functions/methods

- Added function
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  to read data from metabolic cart (COSMED and CORTEX).

  - Now you can specify the name of the time column, in case your system
    is not in English. Default is set to “t”.
  - Added option to read data from NSpire system (thanks to
    [@peter\_\_leo](https://twitter.com/peter__leo)).
  - Added option to read data from Parvo Medics system (thanks to
    [@EatsleepfitJeff](https://twitter.com/EatsleepfitJeff)).
  - Added option to read data from Geratherm Respiratory system (thanks
    to [@marcorsini61](https://twitter.com/marcorsini61))

- Added function
  [`interpolate()`](https://fmmattioni.github.io/whippr/dev/reference/interpolate.md)
  to interpolate breath-by-breath data into second-by-second.

- Added function
  [`perform_average()`](https://fmmattioni.github.io/whippr/dev/reference/perform_average.md)
  to perform bin- and rolling-averages.

- Added
  [`run_manual_cleaner()`](https://fmmattioni.github.io/whippr/dev/reference/run_manual_cleaner.md).

- Added testing of functions (internal modification only, not visible to
  the user).

- Added new print method.

- Added new functionality for analyzing data from incremental exercise.

- Added
  [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  and
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md).

- Added support for the `CardioCoach` metabolic cart.

### Bug fixes

- Fixed issue with
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  when using the COSMED metabolic cart: previously, character columns
  were being coerced into `NA`(thanks
  [@Scott-S-Hannah](https://github.com/Scott-S-Hannah)
  [\#4](https://github.com/fmmattioni/whippr/issues/4)).

- Added extra argument to
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  to automatically fix the issue when the work rate column is coerced as
  a character column (thanks to
  [@ThibauxV](https://twitter.com/ThibauxV)).

- Improved error messages in case
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  cannot find the name of the time column provided.

- Removed the `time_column` argument from the
  [`interpolate()`](https://fmmattioni.github.io/whippr/dev/reference/interpolate.md)
  and
  [`perform_average()`](https://fmmattioni.github.io/whippr/dev/reference/perform_average.md)
  functions. This is only necessary in
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  now.

- Make sure that data does not contain rows and cols with only `NA` in
  [`interpolate()`](https://fmmattioni.github.io/whippr/dev/reference/interpolate.md)
  (thanks [@Scott-S-Hannah](https://github.com/Scott-S-Hannah)).

- Fixed issue renaming work rate column in
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  (thanks [@Scott-S-Hannah](https://github.com/Scott-S-Hannah)
  [\#6](https://github.com/fmmattioni/whippr/issues/6)).

### VO2 kinetics analyses

- Added a set of tools for VO2 kinetics analyses.

### Incremental test analyses

- Added a set of tools for incremental test analyses: data
  standardization and normalization, detection of ‘bad breaths’, mean
  response time, maximal values (i.e., VO2max, HRmax, maximal RER, etc),
  and ventilatory thresholds.
