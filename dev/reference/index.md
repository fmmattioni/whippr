# Package index

## Read and prepare the data

[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
reads the file of any metabolic cart, with its units, the participant
and the events of the test.
[`interpolate()`](https://fmmattioni.github.io/whippr/dev/reference/interpolate.md)
and
[`perform_average()`](https://fmmattioni.github.io/whippr/dev/reference/perform_average.md)
turn breaths into seconds and averages.

- [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  : Read data from a metabolic cart
- [`interpolate()`](https://fmmattioni.github.io/whippr/dev/reference/interpolate.md)
  : Interpolate data from breath-by-breath into second-by-second
- [`perform_average()`](https://fmmattioni.github.io/whippr/dev/reference/perform_average.md)
  : Perform average on second-by-second data
- [`print(`*`<whippr>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/print.whippr.md)
  : Whippr print method

## Clean the data

[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
flags the breaths that lie outside the response;
[`run_manual_cleaner()`](https://fmmattioni.github.io/whippr/dev/reference/run_manual_cleaner.md)
lets you exclude breaths by hand, and
[`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md)
repeats that cleaning in a script.

- [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  : Detect outliers
- [`autoplot(`*`<whippr>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/autoplot.whippr.md)
  : Plot the data
- [`run_manual_cleaner()`](https://fmmattioni.github.io/whippr/dev/reference/run_manual_cleaner.md)
  : Manual data cleaner
- [`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md)
  : Set the outliers of the data by hand

## VO2 kinetics

[`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
analyses square-wave transitions in the moderate, heavy and severe
domains, at the onset of exercise or in recovery, and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the fit or each derived value on the data.
[`process_data()`](https://fmmattioni.github.io/whippr/dev/reference/process_data.md)
and
[`perform_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md)
are its steps;
[`transitions_needed()`](https://fmmattioni.github.io/whippr/dev/reference/transitions_needed.md)
plans how many transitions a test needs.

- [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
  : VO2 kinetics
- [`autoplot(`*`<whippr_kinetics>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/autoplot.whippr_kinetics.md)
  : Plot a VO2 kinetics analysis
- [`process_data()`](https://fmmattioni.github.io/whippr/dev/reference/process_data.md)
  : Process data for VO2 kinetics fitting
- [`perform_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/perform_kinetics.md)
  : Perform VO2 kinetics fitting
- [`transitions_needed()`](https://fmmattioni.github.io/whippr/dev/reference/transitions_needed.md)
  : How many transitions are needed

## Check a kinetics analysis

[`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md)
lists what to look at,
[`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)
describes each transition,
[`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md)
compares one exponential with two, and
[`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md)
puts it together.

- [`kinetics_checks()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_checks.md)
  : Check a VO2 kinetics analysis
- [`kinetics_transitions()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_transitions.md)
  : The quality of each transition
- [`kinetics_fit_quality()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_fit_quality.md)
  : One exponential against two
- [`kinetics_diagnostics()`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md)
  [`autoplot(`*`<whippr_kinetics_diagnostics>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/kinetics_diagnostics.md)
  : Check the fit of a VO2 kinetics analysis

## Incremental tests

[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
describes the protocol;
[`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
finds the highest VO2 and tests for a plateau;
[`vo2_verification()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_verification.md)
compares a verification bout with it.

- [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  : Normalize incremental test data
- [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  : VO2max
- [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  [`autoplot(`*`<whippr_max>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  : Perform VO2max calculation
- [`vo2_verification()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_verification.md)
  : Compare a verification bout with the incremental test

## Thresholds, constant work rates and training zones

[`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)
draws the responses against VO2 to find the thresholds by eye.
[`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
estimates how far VO2 lags behind the ramp,
[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)
turns a VO2 of the ramp, such as a threshold, into the constant work
rate that elicits it, and
[`incremental_zones()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_zones.md)
builds training zones from the thresholds.

- [`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)
  : Threshold plot
- [`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
  [`autoplot(`*`<whippr_mrt>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
  : Mean response time of a ramp test
- [`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)
  : Constant work rates from a ramp test
- [`incremental_zones()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_zones.md)
  : Training zones from a ramp test

## Metabolism

Fat and carbohydrate oxidation from the gas exchange, their totals over
a bout, the intensity of maximal fat oxidation and the crossover point,
the resting metabolic rate, and the energy and units of a VO2.

- [`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md)
  : Fat and carbohydrate oxidation
- [`substrate_totals()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_totals.md)
  : Fat and carbohydrate used in a bout
- [`fatmax()`](https://fmmattioni.github.io/whippr/dev/reference/fatmax.md)
  [`autoplot(`*`<whippr_fatmax>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/fatmax.md)
  : Maximal fat oxidation and Fatmax
- [`fatmax_reference`](https://fmmattioni.github.io/whippr/dev/reference/fatmax_reference.md)
  : Reference values for maximal fat oxidation and Fatmax
- [`resting_metabolic_rate()`](https://fmmattioni.github.io/whippr/dev/reference/resting_metabolic_rate.md)
  [`autoplot(`*`<whippr_rmr>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/resting_metabolic_rate.md)
  : Resting metabolic rate
- [`vo2_to_energy()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_to_energy.md)
  : Convert VO2 to energy
- [`convert_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/convert_vo2.md)
  : Convert VO2 between units

## Indices, reference values and reports

Ventilatory efficiency, cardiovascular and breathing indices, cycling
efficiency and running economy, the FRIEND reference values for VO2max,
the nine-panel plot, the report of a ramp test, and the comparison of
two tests of the same participant.

- [`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md)
  [`autoplot(`*`<whippr_indices>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md)
  : Indices of an incremental test
- [`cycling_efficiency()`](https://fmmattioni.github.io/whippr/dev/reference/cycling_efficiency.md)
  : Cycling efficiency
- [`running_economy()`](https://fmmattioni.github.io/whippr/dev/reference/running_economy.md)
  : Running economy
- [`vo2max_percentile()`](https://fmmattioni.github.io/whippr/dev/reference/vo2max_percentile.md)
  : Where a VO2max lies among the FRIEND reference values
- [`friend_reference`](https://fmmattioni.github.io/whippr/dev/reference/friend_reference.md)
  : FRIEND reference values for VO2max
- [`plot_wasserman()`](https://fmmattioni.github.io/whippr/dev/reference/plot_wasserman.md)
  : Wasserman nine-panel plot
- [`incremental_report()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_report.md)
  : A report of a ramp test, as a web page
- [`cpet_start()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  [`cpet_header()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  [`cpet_summary()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  [`cpet_vo2max()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  [`cpet_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  [`cpet_zones()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  [`cpet_indices()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  [`cpet_wasserman()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  [`cpet_methods()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  [`cpet_text()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  [`cpet_page_break()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  [`cpet_save()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
  : Build a report of a ramp test step by step
- [`gt_whippr()`](https://fmmattioni.github.io/whippr/dev/reference/gt_whippr.md)
  : The look of whippr's tables
- [`incremental_compare()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_compare.md)
  : Compare two incremental tests

## Laboratory tests and teaching

A simulator of the VO2 response to any load, the maximal accumulated
oxygen deficit, the oxygen uptake after exercise, VO2 from heart rate
with an individual calibration, and the ACSM metabolic equations.

- [`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
  : Simulate a VO2 response
- [`maod()`](https://fmmattioni.github.io/whippr/dev/reference/maod.md)
  [`autoplot(`*`<whippr_maod>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/maod.md)
  : Maximal accumulated oxygen deficit
- [`epoc()`](https://fmmattioni.github.io/whippr/dev/reference/epoc.md)
  [`autoplot(`*`<whippr_epoc>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/epoc.md)
  : Excess post-exercise oxygen consumption
- [`vo2_from_heart_rate()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_from_heart_rate.md)
  [`autoplot(`*`<whippr_heart_rate>`*`)`](https://fmmattioni.github.io/whippr/dev/reference/vo2_from_heart_rate.md)
  : VO2 from heart rate
- [`acsm_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/acsm_vo2.md)
  : ACSM metabolic equations

## Plot style

- [`theme_whippr()`](https://fmmattioni.github.io/whippr/dev/reference/theme_whippr.md)
  : Whippr ggplot2 theme
- [`whippr_colours()`](https://fmmattioni.github.io/whippr/dev/reference/whippr_colours.md)
  : Colors of the whippr plots
- [`gas_code()`](https://fmmattioni.github.io/whippr/dev/reference/gas_code.md)
  [`gas_label()`](https://fmmattioni.github.io/whippr/dev/reference/gas_code.md)
  : Plot labels with the symbols of gas exchange
- [`reexports`](https://fmmattioni.github.io/whippr/dev/reference/reexports.md)
  [`autoplot`](https://fmmattioni.github.io/whippr/dev/reference/reexports.md)
  : Objects exported from other packages
