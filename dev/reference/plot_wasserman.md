# Wasserman nine-panel plot

Draws the nine-panel plot of Wasserman of an incremental test, in the
arrangement of 2012, as described by Glaab and Taube (2022). It shows on
one page how the heart, the lungs and the gas exchange respond to the
test.

## Usage

``` r
plot_wasserman(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  ve_column = "VE",
  heart_rate_column = "HR",
  vt_column = "VT",
  peto2_column = "PetO2",
  petco2_column = "PetCO2",
  mvv = NULL,
  age = NULL,
  bins = 10
)
```

## Arguments

- .data:

  The data of an incremental test, retrieved either from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).
  A work rate (`work_rate_magic = TRUE`) is drawn in panels 1 and 5.

- vo2_column, vco2_column, ve_column, heart_rate_column, vt_column,
  peto2_column, petco2_column:

  The names (quoted) of the columns of the oxygen uptake, carbon dioxide
  output, ventilation, heart rate, tidal volume, and end-tidal pressures
  of O2 and CO2. The defaults are the names of COSMED files. A panel
  whose columns are missing is left out.

- mvv:

  The maximal voluntary ventilation, in L/min, drawn in panel 5 with 85%
  of it. Default to `NULL`.

- age:

  The age, in years, for the predicted maximal heart rate (202 - 0.72
  age) in panel 2. Default to `NULL`.

- bins:

  The length of the averages that are drawn, in seconds. Default to
  `10`.

## Value

a `patchwork` object.

## Details

The whole file is drawn, baseline and recovery included, without the
outliers; the grey lines mark the start and the end of the test.

Dashed lines and grey bands mark the target values of Glaab and Taube
(2022, Table 1), so that each panel can be read against them:

- Panel 1: the work rate axis is scaled at 10 mL/min of VO2 per W, from
  the VO2 and the work rate of the last minute before the test. A VO2
  that rises parallel to the grey work rate line rises by 10 mL/min
  per W. In a ramp test, the rise that was measured, the VO2 per watt
  (dVO2/dWR, the slope of VO2 against the work rate over the ramp, as in
  [`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md)),
  is written in the panel.

- Panel 2: the predicted maximal heart rate, 202 - 0.72 age, when `age`
  is given: the equation of Jones et al. (1985) for cycle ergometry,
  which the ATS/ACCP (2003, Table 14) lists. Glaab and Taube (2022) give
  no equation.

- Panel 3: the band of 50 to 65% of the peak VO2, where the gas exchange
  threshold usually lies.

- Panel 4: the band of 20 to 30, the ventilatory equivalents at the
  threshold, and 35, too high at the threshold.

- Panel 5: the work rate axis is scaled by the rule of thumb of 9 L/min
  at rest plus 9 L/min for each 25 W, so that the work rate line is the
  expected VE; and the MVV and 85% of it (a breathing reserve of 15%),
  when `mvv` is given.

- Panel 6: lines of slopes 25 to 30 (normal) and 35 (steep), from the
  last minute before the test.

- Panel 7: 40 mmHg, the PETCO2 during exercise, and 90 mmHg, the PETO2
  at rest. Pressures in kPa are drawn in mmHg.

- Panel 8: an RER of 1.0 and 1.1.

- Panel 9: breathing frequencies of 20 and 50 per minute.

## How to read it

The panels are read in three groups of three, each from rest through
exercise to recovery (Glaab and Taube, 2022). The number of a panel in
the original arrangement is in brackets. What follows is the clinical
reading of Glaab and Taube (2022, Figures 2 to 4 and Table 1), with the
response of a healthy adult on a cycle ergometer first and what to look
for after it. Their target values are for orientation only: no generally
accepted ones exist. This is for learning to read the plot, not for a
diagnosis.

**Panels 1, 2 and 3: the cardiovascular response and the transport of
oxygen.**

1.  \(3\) *VO2 and VCO2 against time, with the work rate.* Normal: VO2
    rises with the work rate, by 9 to 10 mL/min per watt or more, to its
    peak at the end of the test, and falls back quickly in the recovery.
    Look for a low peak VO2 (below 85% of the predicted value), a rise
    of 8 mL/min per watt or less or one that flattens early (oxygen
    delivery is impaired), and a slow return of VO2 to baseline after
    the test.

2.  \(2\) *Heart rate and O2 pulse against time.* The O2 pulse is VO2
    divided by heart rate: the oxygen taken up per heartbeat, which
    follows the stroke volume. Normal: heart rate rises steadily to
    within 15 beats/min of its predicted maximum, and the O2 pulse rises
    through the test. Look for an O2 pulse that is low or levels off
    early, a heart rate that rises steeply for the VO2 or stays low
    (chronotropic incompetence), and a heart rate that jumps
    (arrhythmia).

3.  \(5\) *VCO2 and heart rate against VO2.* The V-slope: the gas
    exchange threshold (the anaerobic threshold of the paper) is where
    VCO2 starts to rise more steeply than VO2. Normal: one bend, usually
    at 50 to 65% of the peak VO2, and a heart rate that rises in a
    straight line with VO2. Look for a low threshold (below 40% of the
    predicted VO2max), and check it against panels 4 and 7.

**Panels 4, 6 and 7: gas exchange, and the match of ventilation to
perfusion.**

1.  \(6\) *The ventilatory equivalents VE/VO2 and VE/VCO2 against time.*
    How many litres are breathed to take up one litre of O2 or to give
    off one litre of CO2: the lower, the more efficient the gas
    exchange. Normal: both fall from rest to the threshold, where VE/VO2
    is 20 to 30 and VE/VCO2 25 to 30; the threshold is the lowest point
    of VE/VO2 before it rises for good while VE/VCO2 does not rise yet.
    Look for high values at rest or during exercise (35 or more at the
    threshold): too much ventilation for the gas exchanged, from
    hyperventilation or from a mismatch of ventilation and perfusion.

2.  \(4\) *VE against VCO2.* The same information as a line: its slope
    is the VE/VCO2 slope (see
    [`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md)).
    Normal: a slope of 25 to 30. Look for a steep line (35 or more): a
    mismatch of ventilation and perfusion or hyperventilation; a steep
    start that levels off suggests hyperventilation from anxiety; a
    slope below 20 suggests too little ventilation.

3.  \(9\) *The end-tidal pressures of O2 and CO2 against time.* The more
    is breathed, the lower PETCO2 and the higher PETO2. Normal: PETCO2
    above 35 mmHg at rest and above 40 mmHg during exercise; PETO2 of 90
    mmHg or more at rest, rising by 20 to 30 mmHg during exercise. The
    threshold is the lowest point of PETO2 before it rises for good
    while PETCO2 stays constant. Look for a PETCO2 that is low at rest
    (below 33 mmHg), rises by less than 3 mmHg or falls during exercise
    (mismatch or hyperventilation), a PETCO2 above 50 mmHg at the peak
    (too little ventilation), and a PETO2 that does not rise.

**Panels 5, 8 and 9: the limits of ventilation.**

1.  \(1\) *VE against time, with the work rate and the MVV.* Normal: VE
    follows the work rate (as a rule of thumb, 9 L/min at rest plus 9
    L/min for each 25 W) and ends 15 to 20% or more below the maximal
    voluntary ventilation (the breathing reserve): exercise is usually
    not limited by breathing. Look for a VE that reaches the MVV, a VE
    that is high for the work rate from the start, and a VE that does
    not follow the work rate (a leaking mask, or poor effort).

2.  \(8\) *The respiratory exchange ratio against time.* Normal: between
    0.7 and 1.0 at rest, above 1.0 late in the test, 1.1 or more at the
    end with a good effort, and higher still (1.1 to 1.5) early in the
    recovery. Look for a value above 1 at rest or early in the test
    (hyperventilation before the test), and a value below 1 at the end
    (poor effort, or a limitation that ends the test early). The paper
    also draws the breathing reserve here; whippr gives it in
    [`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md).

3.  \(7\) *Tidal volume against VE, with the lines of breathing
    frequencies of 20 and 50 per minute.* Normal: VE rises first by
    deeper breaths, until the tidal volume is about 60% of the vital
    capacity, and then by faster breaths, up to 50 per minute. Look for
    a tidal volume that stays low and flat, toward the 50 per minute
    line (fast, shallow breathing: a restrictive pattern), and a tidal
    volume that is used up early and falls off while the frequency
    cannot rise (slow, deep breathing: an obstructive pattern).

The threshold is found with panels 3, 4 and 7 together (Glaab and Taube,
2022): see
[`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md).

## References

American Thoracic Society, & American College of Chest Physicians
(2003). ATS/ACCP statement on cardiopulmonary exercise testing. American
Journal of Respiratory and Critical Care Medicine, 167(2), 211-277.
[doi:10.1164/rccm.167.2.211](https://doi.org/10.1164/rccm.167.2.211)

Glaab, T., & Taube, C. (2022). Practical guide to cardiopulmonary
exercise testing in adults. Respiratory Research, 23(1), 9.
[doi:10.1186/s12931-021-01895-6](https://doi.org/10.1186/s12931-021-01895-6)

Jones, N. L., Makrides, L., Hitchcock, C., Chypchar, T., & McCartney, N.
(1985). Normal standards for an incremental progressive cycle ergometer
test. American Review of Respiratory Disease, 131(5), 700-708.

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
## draw it in a large window, about 12 x 10 inches
if (interactive()) plot_wasserman(ramp)
```
