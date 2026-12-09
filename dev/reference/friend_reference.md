# FRIEND reference values for VO2max

Percentiles, mean and standard deviation of the VO2peak of adults
without known cardiovascular or chronic obstructive lung disease, by sex
and age group, measured on a treadmill or a cycle ergometer in 34
laboratories of the United States (FRIEND registry; Kaminsky et al.,
2022).

## Usage

``` r
friend_reference
```

## Format

A tibble with one row per mode, sex and age group:

- mode:

  `"treadmill"` or `"cycle"`.

- sex:

  `"male"` or `"female"`.

- age_group:

  Age in years, by decade from `"20-29"` to `"80-89"`.

- n:

  The number of tests.

- mean, sd:

  The mean and standard deviation of VO2peak, in mL/kg/min.

- p10, p20, p30, p40, p50, p60, p70, p80, p90:

  The percentiles of VO2peak, in mL/kg/min.

## Source

Tables 3 and 4 of Kaminsky, L. A., Arena, R., Myers, J., Peterman, J.
E., Bonikowske, A. R., Harber, M. P., Medina Inojosa, J. R., Lavie, C.
J., & Squires, R. W. (2022). Updated reference standards for
cardiorespiratory fitness measured with cardiopulmonary exercise
testing: data from the Fitness Registry and the Importance of Exercise
National Database (FRIEND). Mayo Clinic Proceedings, 97(2), 285-293.
[doi:10.1016/j.mayocp.2021.08.020](https://doi.org/10.1016/j.mayocp.2021.08.020)

## Details

The tests reached a respiratory exchange ratio of at least 1.0. The
laboratories used their own protocols, and averaged VO2 over 15 to 60
seconds. On a cycle ergometer the values are lower than on a treadmill.
See
[`vo2max_percentile()`](https://fmmattioni.github.io/whippr/dev/reference/vo2max_percentile.md).
