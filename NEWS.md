# whippr 1.0.0

* `autoplot()` draws the data: the outliers after `detect_outliers()`, the test after `incremental_normalize()`. `plot_outliers()` and `plot_incremental()` are gone.
* New `options(whippr.style = "night")` draws every plot on a dark background. New `whippr_colours()` gives the colors of a style.
* Plots write VO2, VCO2, VE, PETO2 and PETCO2 with their symbols. New `gas_label()` and `gas_code()` do the same in your own plots.
* Result columns are in snake_case: `conf_low`, `conf_high`, `std_error`, `p_value`, `fitted`, `residual`, `pred_low`, `pred_high`, and in `vo2_max()` and `vo2_verification()` `vo2max_absolute`, `vo2max_relative`, `work_rate_peak`, `heart_rate_max`, `rer_max`, `vo2max_incremental` and `vo2_verification`.
* `vo2_kinetics()` and `detect_outliers()` take the transitions from several files.
* The plot of the fitted windows draws the two lines that give the end of phase II.
* `incremental_normalize()` finds the end of the test when the file holds the recovery.
* `perform_max()` and `vo2_max()` report the secondary criteria of VO2max when given `age`, `lactate` or `rpe`.
* `autoplot()` draws the results of `cycling_efficiency()`, `running_economy()` and `vo2max_percentile()`.
* `simulate_vo2()` ends exercise above the critical power at exhaustion (`w_prime`).
* `simulate_vo2()` has phase I (`phase1_fraction`, `phase1_tau`) and the slow drift of long exercise (`drift`, `drift_start`), which can end a bout below the critical power.
* New `vo2_to_energy()` converts VO2 to kcal/min, kJ/min or watts from the RER, and `convert_vo2()` converts VO2 between L/min, mL/min, mL/kg/min and METs.
* `epoc()` and `maod()` give the units of their results.
* New `plot_thresholds()` draws the responses of an incremental test against VO2, in the order of the [Exercise Thresholds App](https://exercisethresholds.com/), with the thresholds you give. It also takes averaged data.
* New `incremental_zones()` builds three or five training zones from the thresholds, as constant work rates with VO2 and heart rate, and `autoplot()` draws them.
* New `incremental_report()` writes a report of a ramp test on four ISO B4 pages (they print on A4 at 84%), and the `cpet_*()` functions build one section by section. New `gt_whippr()` styles a gt table.
* New `incremental_compare()` compares two incremental tests of the same athlete against the test-retest noise.
* New `simulate_vo2()` simulates the breath-by-breath VO2 of any sequence of loads, for teaching.
* New `substrate_totals()` gives the grams of fat and carbohydrate and the energy of a bout.
* `fatmax()` has a `crossover` argument, and its plot shows the crossover point.
* New `resting_metabolic_rate()` gives the resting metabolic rate from the steadiest minutes, with the predicted value.
* New `maod()` gives the maximal accumulated oxygen deficit.
* New `epoc()` gives the excess oxygen uptake after exercise.
* New `vo2_from_heart_rate()` estimates VO2 from heart rate with an individual calibration.
* New `acsm_vo2()` gives the VO2 of the ACSM metabolic equations.
* `print()` shows the metadata of the file above the data.
* `read_data()` also finds the time column from its values.
* A short "Get started" vignette replaces the two old vignettes, and the site has an article for each analysis, with the evidence behind its defaults.
* Every plot has a new look, on white: the data and their fit in blue, the answer in green with its value written beside it. `options(whippr.style = "classic")` brings back the cream background. `theme_whippr()` has a `style` argument and a smaller default size.
* whippr needs ggplot2 4.0.0 or later, and no longer the ggforce package.
* New `incremental_indices()` gives the indices of an incremental test: OUES, VE/VCO2 slope, nadir and value at the gas exchange threshold, dVO2/dWR, O2 pulse, heart rate reserve and recovery, breathing frequency and breathing reserve. `autoplot()` draws each index on its data.
* New `cycling_efficiency()` and `running_economy()` for step tests.
* New `vo2max_percentile()` places a VO2max among the FRIEND reference values (`friend_reference`). New `fatmax_reference` data.
* New `plot_wasserman()` draws the nine-panel plot of an incremental test, with the values to look for in each panel.
* New `substrate_oxidation()` calculates fat and carbohydrate oxidation and energy expenditure from VO2 and VCO2.
* New `fatmax()` finds the maximal fat oxidation, Fatmax, the Fatmax zone, Fatmin and the crossover point of a step test, and `autoplot()` draws them.
* New `incremental_mrt()` estimates the mean response time of a ramp test, from a moderate bout before the ramp, a flat baseline followed by a straight rise, the back-extrapolation, or an exponential.
* New `incremental_work_rate()` gives the constant work rate at which a VO2 of the ramp test is reached, with a correction above the gas exchange threshold (Caen's gap, or step-ramp-step).
* `perform_max()` and `vo2_max()` take the highest 30 consecutive seconds by default (`average_method = "rolling"`), and can average in breaths (`average_unit`).
* `perform_max()` and `vo2_max()` test whether VO2 reached a plateau (`plateau`, `final_increase`, `expected_increase`), for ramp and step tests.
* `perform_max()` and `vo2_max()` analyse the test itself: the baseline and the recovery are left out. New `test_end` in `incremental_normalize()` marks the recovery.
* `perform_max()` and `vo2_max()` return the duration of the test and how the values were averaged, with the units of the file in the `units` attribute. The peak work rate is no longer cut to a whole watt.
* The VO2max plot shows the plateau test and the unit of the file. It no longer needs the ggforce and ggtext packages.
* New `vo2_verification()` compares a verification bout with the incremental test.
* The `mrt` argument of `vo2_max()` and the `...` of `incremental_normalize()` are gone.
* whippr no longer exports the `%>%` pipe, and no longer depends on dplyr, tidyr, stringr, glue, cli and magrittr.
* New `kinetics_checks()` runs a list of checks on a VO2 kinetics analysis.
* New `kinetics_transitions()` describes each transition, alone and left out, and flags the ones that stand out.
* New `kinetics_fit_quality()` compares one exponential with two.
* New `kinetics_diagnostics()` summarises the fit, and `autoplot()` draws it.
* `vo2_kinetics()` returns a `whippr_kinetics` tibble that carries the settings of the analysis. `autoplot(type = "derived")` draws each derived value on the data.
* `get_residuals()` and `model_diagnostics()` are gone, with the `model_residuals` and `plot_residuals` columns: use `kinetics_diagnostics()`.
* New `fit_model = "tri"` also fits phase I, as a third exponential.
* New `protocol_transient = "off"` analyses the recovery from exercise.
* New `fit_time_delay = FALSE` fits a mono-exponential without time delay from the onset, as used for heart rate and for the mean response time.
* New `transitions_needed()` gives the confidence interval of the time constant to expect from a number of transitions, before they are performed.
* `perform_kinetics()` stops with a clear message when the signal does not change.
* `vo2_kinetics()` and `perform_kinetics()` analyse transitions in the heavy and severe domains: phase II is fitted on its own and the slow component is the VO2 at the end of exercise above the level phase II is heading to.
* `fit_transition_length = "auto"` (the default in the heavy and severe domains) finds where phase II ends. `fit_window` and `plot_window` show the fits it is based on.
* New `fit_model = "bi"` fits a second exponential for the slow component.
* New `fit_data = "breaths"` fits the breaths of all the transitions together.
* New `model_derived` in the results: mean response time, time to steady state, O2 deficit, gain, slow component.
* New `protocol_work_rates` and `vo2_max` arguments for the gain and the values relative to VO2max.
* `fit_bin_average`, `fit_phase_1_length`, `fit_baseline_length` and `fit_transition_length` have default values.
* `vo2_kinetics()` and `perform_kinetics()` no longer print with the cli package; `...` is gone.
* `run_manual_cleaner()` returns the data with the breaths excluded by hand in the `outlier` column, starts from the outliers found by `detect_outliers()`, and prints the `set_outliers()` call that repeats the cleaning. It needs the shiny package only.
* New `set_outliers()` sets the outliers of the data by row.
* `detect_outliers()` and `vo2_kinetics()` describe a kinetics protocol by the onset time of each transition (`protocol_onsets`). `protocol_n_transitions` is gone.
* `detect_outliers()` flags the breaths more than three standard deviations from the response (`cleaning_sd = 3`). `cleaning_level` is gone.
* `detect_outliers()` has two ways of drawing the band, chosen with `cleaning_method`: `"model"` for kinetics tests and `"local"`, which needs no model, for any test. `method_incremental` is gone.
* `detect_outliers()` does not flag breaths in the first 20 seconds after an onset when it uses the model band (`cleaning_keep_early`).
* `detect_outliers()` returns the `outlier` column as `TRUE` or `FALSE`.
* `detect_outliers()`, `interpolate()` and `perform_average()` find the time column by its name, wherever it is in the data.
* `interpolate()` gives the data at whole seconds and leaves out empty columns.
* `process_data()` no longer needs `protocol_baseline_length`.
* `normalize_first_breath()`, `normalize_time()`, `normalize_transitions()`, `predict_bands()`, `predict_bands_baseline()` and `predict_bands_transition()` are gone.
* `read_data()` reads the file of any metabolic cart: the data table is found from the contents of the file. The `metabolic_cart` argument is gone (#16).
* `read_data()` reads text files (comma, semicolon, tab) as well as Excel files, whatever the file extension.
* `read_data()` keeps the participant, environment and test information of the file in the `metadata` attribute, the units of the columns in `units`, the events of the test in `events`, and a summary of how the file was read in `read_report`.
* `read_data()` gives every time column in seconds, with the time column first.
* `read_data()` reads values such as `>.39` as numbers, and `-` or `n/a` as missing (#17).
* `read_data()` has a `sheet` argument for Excel files with more than one sheet.
* The print header no longer shows the metabolic cart.
* `perform_average(bin_method = "round")` makes bins of equal length.
* `perform_average(type = "rolling")` warns when the data are not second-by-second.
* `perform_max()` and `vo2_max()` work without outlier detection.
* `perform_max()` and `vo2_max()` respect `average_method = "rolling"`.
* `perform_max()` and `vo2_max()` use full bins only.
* `perform_max()` ignores missing heart rate values.
* `vo2_max(verbose = FALSE)` prints nothing.
* `detect_outliers()` works when the time column is not called `t`.
* `incremental_normalize()` gives the right step work rates for any step protocol. Without `step_start`, the first step is one `step_increase` above baseline.
* The print header shows "no baseline" for tests without a baseline.

# whippr 0.1.4

* Fixed an issue with the `perform_max()` function that the `aaverage_length` argument was not being correctly considered (#15).
* Fixed issue with reading data from Parvo metabolic cart (#14).
* Modified default bin average method from `round` to `ceiling`.

# whippr 0.1.3

* Removed `usethis` dependency.
* Fixed typos.
* Fixed `ggplot2`, `tidyselect`, and `tibble` warnings.
* Adjusted documentation as requested by CRAN.

# whippr 0.1.2

* Fixed a bug in `read_data.cosmed()` that made the time column to return `NA` values when the test was longer than one hour.
* Added a `custom` option to `read_data()`.

# whippr 0.1.1

* Updated docs with `roxygen 7.2.1`.

# whippr 0.1.0

* General cleanup has been performed to reduce dependencies.

# whippr 0.0.0.9000

## Breaking changes

* The following function calls were simplified:

    * `vo2_kinetics()` and `detect_outliers()` = `time_column` argument not needed anymore (this is automatically taken from `read_data()` now).
    * `plot_outliers()` = `test_type` argument not needed anymore (this is automatically taken from `detect_outliers()` now).
    * `perform_kinetics()` = `time_column` and `vo2_column` arguments not needed anymore (this is automatically taken from `read_data()` and `detect_outliers()`).

## New functions/methods

* Added function `read_data()` to read data from metabolic cart (COSMED and CORTEX).
    * Now you can specify the name of the time column, in case your system is not in English. Default is set to "t".
    * Added option to read data from NSpire system (thanks to [@peter__leo](https://twitter.com/peter__leo)).
    * Added option to read data from Parvo Medics system (thanks to [@EatsleepfitJeff](https://twitter.com/EatsleepfitJeff)).
    * Added option to read data from Geratherm Respiratory system (thanks to [@marcorsini61](https://twitter.com/marcorsini61))
    
* Added function `interpolate()` to interpolate breath-by-breath data into second-by-second.

* Added function `perform_average()` to perform bin- and rolling-averages.

* Added `run_manual_cleaner()`.

* Added testing of functions (internal modification only, not visible to the user).

* Added new print method.

* Added new functionality for analyzing data from incremental exercise.

* Added `perform_max()` and `vo2_max()`.

* Added support for the `CardioCoach` metabolic cart.

## Bug fixes

* Fixed issue with `read_data()` when using the COSMED metabolic cart: previously, character columns were being coerced into `NA`(thanks @Scott-S-Hannah #4).

* Added extra argument to `read_data()` to automatically fix the issue when the work rate column is coerced as a character column (thanks to [@ThibauxV](https://twitter.com/ThibauxV)).

* Improved error messages in case `read_data()` cannot find the name of the time column provided.

* Removed the `time_column` argument from the `interpolate()` and `perform_average()` functions. This is only necessary in `read_data()` now.

* Make sure that data does not contain rows and cols with only `NA` in `interpolate()` (thanks @Scott-S-Hannah).

* Fixed issue renaming work rate column in `read_data()` (thanks @Scott-S-Hannah #6).

## VO2 kinetics analyses

* Added a set of tools for VO2 kinetics analyses.

## Incremental test analyses

* Added a set of tools for incremental test analyses: data standardization and normalization, detection of 'bad breaths', mean response time, maximal values (i.e., VO2max, HRmax, maximal RER, etc), and ventilatory thresholds.
