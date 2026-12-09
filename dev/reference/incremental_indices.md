# Indices of an incremental test

Calculates the indices of ventilatory efficiency, of the cardiovascular
response and of the breathing pattern of an incremental test, with their
predicted values where an equation is published.

## Usage

``` r
incremental_indices(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  ve_column = "VE",
  heart_rate_column = "HR",
  rf_column = NULL,
  vo2_get = NULL,
  vo2_rcp = NULL,
  age = NULL,
  sex = NULL,
  height = NULL,
  heart_rate_rest = NULL,
  mvv = NULL
)

# S3 method for class 'whippr_indices'
autoplot(object, ...)
```

## Arguments

- .data:

  The data of an incremental test, retrieved either from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).

- vo2_column, vco2_column, ve_column:

  The names (quoted) of the columns of the oxygen uptake, the carbon
  dioxide output and the ventilation. Default to `"VO2"`, `"VCO2"` and
  `"VE"`.

- heart_rate_column, rf_column:

  The names (quoted) of the columns of the heart rate and the breathing
  frequency. Default to `"HR"` and `NULL`. The indices that need them
  are left out when the column is `NULL`, not in the data, or has no
  values (a heart rate of 0 counts as missing).

- vo2_get, vo2_rcp:

  The VO2 at the gas exchange threshold and at the respiratory
  compensation point, which you have identified, in the unit of the
  file. Default to `NULL`.

- age, sex, height:

  The age (years), sex (`"male"` or `"female"`, in any case) and height
  (cm), for the predicted values.

- heart_rate_rest:

  The heart rate at rest, for the heart rate reserve.

- mvv:

  The maximal voluntary ventilation, in L/min, for the breathing
  reserve.

- object:

  The result of `incremental_indices()`.

- ...:

  Not used.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row per index: `index`, `value`, `unit` and `predicted`.
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the data behind each index, with its predicted value, upper limit
or usual value.

## Details

Only the test itself is analysed (not the baseline or the recovery),
without the outliers. An index is given when the data and the inputs it
needs are there.

**Ventilatory efficiency**

- `OUES`, the oxygen uptake efficiency slope (Baba et al., 1996): the
  slope of VO2 (mL/min) against the logarithm of VE (L/min), from
  five-breath moving averages, over the whole test and over its first
  90%. The two did not differ in Baba et al. (1996). No reference
  equation is printed in the papers read for this package.

- `VE/VCO2 slope`: the slope of VE against VCO2 (both in L/min), from
  10-s averages, over the whole test as recommended in patients (Guazzi
  et al., 2012, 2016), and up to the respiratory compensation point as
  in healthy adults (Sun et al., 2002), after which VE rises faster.
  Averages of 10 to 60 s gave the same slope; the breaths themselves
  gave a lower one (Arena et al., 2003).

- `VE/VCO2 nadir`: the lowest mean of three consecutive 30-s averages of
  VE/VCO2, and `VE/VCO2 at GET`: the mean over the minute from the gas
  exchange threshold on (Sun et al., 2002). Sun et al. (2002) found the
  nadir no different from the value at the threshold and less variable
  than the slope, and it needs no threshold.

The predicted values are those of Sun et al. (2002), from 474 healthy
adults aged 17 to 78, with the ventilation of the apparatus dead space
taken off; the upper limit of normal is the predicted value plus 1.66
standard deviations (3.03 for the slope, 2.43 for the nadir, 2.39 at the
threshold). Their slope runs from the start of exercise to the
ventilatory compensation point, so it is predicted for the slope up to
the RCP only:

- slope = 34.38 + 0.082 age - 0.0723 height

- nadir = 27.94 + 0.108 age + 0.97 (if female) - 0.0376 height

- at the threshold = 28.25 + 0.105 age + 1.00 (if female) - 0.0375
  height

**Cardiovascular**

- `dVO2/dWR`: the slope of VO2 against the work rate over the whole of a
  ramp test (Guazzi et al., 2012). It is about 10 mL/min/W whatever the
  age, sex or height (Balady et al., 2010). Not given for step tests.

- `O2 pulse`: VO2 over heart rate, in the 30 s of the highest VO2.

- `peak heart rate`, and `heart rate reserve used`: the rise of heart
  rate from rest to peak as a percentage of the rise to 220 - age
  (Brubaker and Kitzman, 2011).

- `heart rate recovery, 1 min`: the fall of heart rate in the first
  minute after the end of the test, which needs the recovery in the data
  (`test_end` in
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)).

**Breathing**

- `peak breathing frequency`: the highest 10-s average (Nicolo et al.,
  2017).

- `breathing reserve`: 1 - peak VE / MVV, with the peak VE from the
  highest 30-s average (Balady et al., 2010).

**Clinical cut-offs.** These come from patients, and are given here only
to be recognised: a VE/VCO2 slope above 34 marks a worse prognosis in
heart failure (Balady et al., 2010); a heart rate reserve used below 80%
marks chronotropic incompetence, and a heart rate recovery of 12 beats
or less at one minute is abnormal (Brubaker and Kitzman, 2011; Guazzi et
al., 2016); a breathing reserve below 15% marks a ventilatory limitation
(Balady et al., 2010). They do not transfer to athletes: athletes may
have a breathing reserve below 15% without disease (Balady et al.,
2010), and their heart rate can fall by 30 to 50 beats in the first
minute (Brubaker and Kitzman, 2011).

## References

Arena, R., Myers, J., Aslam, S. S., Varughese, E. B., & Peberdy, M. A.
(2003). Technical considerations related to the minute
ventilation/carbon dioxide output slope in patients with heart failure.
Chest, 124(2), 720-727.
[doi:10.1378/chest.124.2.720](https://doi.org/10.1378/chest.124.2.720)

Baba, R., Nagashima, M., Goto, M., Nagano, Y., Yokota, M., Tauchi, N., &
Nishibata, K. (1996). Oxygen uptake efficiency slope: a new index of
cardiorespiratory functional reserve derived from the relation between
oxygen uptake and minute ventilation during incremental exercise.
Journal of the American College of Cardiology, 28(6), 1567-1572.
[doi:10.1016/S0735-1097(96)00412-3](https://doi.org/10.1016/S0735-1097%2896%2900412-3)

Balady, G. J., Arena, R., Sietsema, K., et al. (2010). Clinician's guide
to cardiopulmonary exercise testing in adults: a scientific statement
from the American Heart Association. Circulation, 122(2), 191-225.
[doi:10.1161/CIR.0b013e3181e52e69](https://doi.org/10.1161/CIR.0b013e3181e52e69)

Brubaker, P. H., & Kitzman, D. W. (2011). Chronotropic incompetence:
causes, consequences, and management. Circulation, 123(9), 1010-1020.
[doi:10.1161/CIRCULATIONAHA.110.940577](https://doi.org/10.1161/CIRCULATIONAHA.110.940577)

Guazzi, M., Adams, V., Conraads, V., et al. (2012). Clinical
recommendations for cardiopulmonary exercise testing data assessment in
specific patient populations. Circulation, 126(18), 2261-2274.
[doi:10.1161/CIR.0b013e31826fb946](https://doi.org/10.1161/CIR.0b013e31826fb946)

Guazzi, M., Arena, R., Halle, M., Piepoli, M. F., Myers, J., & Lavie, C.
J. (2016). 2016 focused update: clinical recommendations for
cardiopulmonary exercise testing data assessment in specific patient
populations. Circulation, 133(24), e694-e711.
[doi:10.1161/CIR.0000000000000406](https://doi.org/10.1161/CIR.0000000000000406)

Nicolo, A., Massaroni, C., & Passfield, L. (2017). Respiratory frequency
during exercise: the neglected physiological measure. Frontiers in
Physiology, 8, 922.
[doi:10.3389/fphys.2017.00922](https://doi.org/10.3389/fphys.2017.00922)

Sun, X. G., Hansen, J. E., Garatachea, N., Storer, T. W., & Wasserman,
K. (2002). Ventilatory efficiency during exercise in healthy subjects.
American Journal of Respiratory and Critical Care Medicine, 166(11),
1443-1448.
[doi:10.1164/rccm.2202033](https://doi.org/10.1164/rccm.2202033)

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
incremental_indices(ramp, age = 30, sex = "male", height = 180)
#> # A tibble: 7 × 4
#>   index                        value unit                      predicted
#>   <chr>                        <dbl> <chr>                         <dbl>
#> 1 OUES                        3296.  "mL/min per log10(L/min)"      NA  
#> 2 OUES, first 90% of the test 3266.  "mL/min per log10(L/min)"      NA  
#> 3 VE/VCO2 slope                 38.0 ""                             NA  
#> 4 VE/VCO2 nadir                 26.6 ""                             24.4
#> 5 dVO2/dWR                      10.6 "mL/min/W"                     NA  
#> 6 O2 pulse                      18.6 "mL/beat"                      NA  
#> 7 peak heart rate              193   "beats/min"                    NA  
```
