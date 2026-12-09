# Perform average on second-by-second data

This function performs either a bin- or a rolling-average on the
interpolated data. You must specify the `type` of the average before
continuing.

## Usage

``` r
perform_average(
  .data,
  type = c("bin", "rolling", "ensemble"),
  bins = 30,
  bin_method = c("ceiling", "round", "floor"),
  rolling_window = 30
)
```

## Arguments

- .data:

  The second-by-second data retrieved from
  [`interpolate()`](https://fmmattioni.github.io/whippr/dev/reference/interpolate.md).
  The breaths flagged as outliers are left out, and so is the band that
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  adds.

- type:

  The type of the average to perform. Either `bin`, `rolling`, or
  `ensemble`.

- bins:

  If bin-average is chosen, here you can specify the size of the
  bin-average, in seconds. Default to 30-s bin-average.

- bin_method:

  How the seconds are grouped into bins when `type = "bin"`: `"ceiling"`
  (the default), `"round"` or `"floor"`. With 5-s bins, `"ceiling"` puts
  seconds 1 to 5 in one bin, 6 to 10 in the next, and so on, so that the
  bins start at the onset of exercise (0 s) and none holds both baseline
  and exercise. `"round"` centres the bins on 0, 5, 10 s: the bin at 0 s
  holds seconds -2 to 2, before and after the onset. `"floor"` puts
  seconds 0 to 4 in one bin. All three keep every data point. See
  `Details` for where a bin is drawn.

- rolling_window:

  If rolling-average is chosen, here you can specify the rolling-average
  window, in seconds. Default to 30-s rolling-average. The window counts
  rows, so it is in seconds only for second-by-second data.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)

## Details

Ensemble average is used in VO2 kinetics analysis, where a series of
transitions from baseline to the moderate/heavy/severe intensity-domain
is ensembled averaged into a single 'bout' for further data processing.

**Where a bin is drawn.** Every column is averaged within its bin, time
included, so a bin is drawn at the mean time of its data. In
second-by-second data, the bin of seconds 1 to 5 is drawn at 3 s and the
next at 8 s, because their averages are the VO2 around those seconds.

## Examples

``` r
if (FALSE) { # \dontrun{
## get file path from example data
path_example <- system.file("example_cosmed.xlsx", package = "whippr")

## read data
df <- read_data(path = path_example)

## interpolate and perform 30-s bin-average
df |>
 interpolate() |>
 perform_average(type = "bin", bins = 30)

## interpolate and perform 30-s rolling-average
df |>
 interpolate() |>
 perform_average(type = "rolling", rolling_window = 30)
} # }
```
