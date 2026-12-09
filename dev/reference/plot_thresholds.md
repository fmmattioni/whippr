# Threshold plot

Draws the gas exchange and ventilatory responses of an incremental test
against VO2, one panel per variable, aligned and on the same VO2 axis,
as Keir et al. (2022) recommend for finding the gas exchange threshold
(GET) and the respiratory compensation point (RCP). whippr does not find
the thresholds for you: give the VO2 at which you see them, and they are
drawn across all panels so that you can check them against each other.

## Usage

``` r
plot_thresholds(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  ve_column = "VE",
  peto2_column = "PetO2",
  petco2_column = "PetCO2",
  lactate_column = NULL,
  vo2_get = NULL,
  vo2_rcp = NULL,
  exclude_start = 60
)
```

## Arguments

- .data:

  The data of an incremental test, retrieved either from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).

- vo2_column, vco2_column, ve_column, peto2_column, petco2_column:

  The names (quoted) of the columns of the oxygen uptake, carbon dioxide
  output, ventilation and end-tidal pressures of O2 and CO2. The
  defaults are the names of COSMED files. Without the end-tidal
  pressures, their panels are left out.

- lactate_column:

  The name (quoted) of a blood lactate column, drawn in a last panel.
  Default to `NULL`.

- vo2_get, vo2_rcp:

  The VO2 at the gas exchange threshold and at the respiratory
  compensation point, in the unit of `vo2_column`, when you have
  identified them. Default to `NULL`.

- exclude_start:

  How many seconds at the start of the test are left out. Default to
  `60`.

## Value

a `patchwork` object.

## Details

The panels are in the order of the [Exercise Thresholds
App](https://exercisethresholds.com/) (Keir et al., 2022), with what to
look for in each:

1.  VE: it rises faster at the GET (the first ventilatory threshold),
    and faster again at the RCP (the second).

2.  VCO2: at the GET, it starts to rise faster than VO2 (the V-slope;
    Beaver et al., 1986).

3.  PETCO2: flat from the GET to the RCP (isocapnic buffering), falling
    after the RCP.

4.  PETO2: falling, then rising from the GET.

5.  VE/VCO2: flat, then rising from the RCP.

6.  VE/VO2: flat, then rising from the GET.

7.  The respiratory exchange ratio (RER): it should not fall and turn up
    early in the test. Such a turn point comes from breathing harder
    than needed before the test, and gives a false threshold.

8.  VE against VCO2: it rises faster than VCO2 from the RCP. This panel
    has VCO2 on the x-axis, drawn in red as in the App, so the
    thresholds are drawn at the VCO2 that goes with their VO2, read from
    a local regression of VCO2 on VO2 (span 0.3), as in the App.

The baseline is left out, and so is the first minute of exercise: early
in the test the responses depend on how fast each variable adjusts, not
on lactate (Keir et al., 2022). Each threshold should be confirmed in
several panels. Keir et al. (2022) also advise to look for the GET in
the first two thirds of the test, to confirm that VE/VCO2 rises from a
flat period, not from a rise, and that PETCO2 falls from a flat period,
so that the RCP is not placed too high. Without a clear threshold the
test is inconclusive.

Breaths are drawn as they are, without the outliers when the data have
them. Thresholds found within about 100 mL/min of each other are usually
taken as the same (Keir et al., 2022).

When the breaths are too noisy to see the bends, average them first.
Keep the breaths of the test without the outliers, then average them
with
[`perform_average()`](https://fmmattioni.github.io/whippr/dev/reference/perform_average.md):
averaged data have no `protocol_phase` column, so all their rows are
taken as the test.

    binned <- ramp |>
      dplyr::filter(protocol_phase == "ramp", !outlier) |>
      perform_average(type = "bin", bins = 30)
    plot_thresholds(binned, vo2_get = 2000, vo2_rcp = 2900)

To use a threshold for training, the VO2 must be turned into a constant
work rate: see
[`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
and
[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md).

## References

Beaver, W. L., Wasserman, K., & Whipp, B. J. (1986). A new method for
detecting anaerobic threshold by gas exchange. Journal of Applied
Physiology, 60(6), 2020-2027.
[doi:10.1152/jappl.1986.60.6.2020](https://doi.org/10.1152/jappl.1986.60.6.2020)

Keir, D. A., Iannetta, D., Mattioni Maturana, F., Kowalchuk, J. M., &
Murias, J. M. (2022). Identification of non-invasive exercise
thresholds: methods, strategies, and an online app. Sports Medicine,
52(2), 237-255.
[doi:10.1007/s40279-021-01581-z](https://doi.org/10.1007/s40279-021-01581-z)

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
## with thresholds at 2000 and 2900 mL/min, identified by eye
plot_thresholds(ramp, vo2_get = 2000, vo2_rcp = 2900)
```
