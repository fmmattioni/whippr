# Normalize incremental test data

Detect protocol phases (baseline, ramp, steps), normalize work rate, and
time-align baseline phase (baseline time becomes negative).

## Usage

``` r
incremental_normalize(
  .data,
  incremental_type = c("ramp", "step"),
  has_baseline = TRUE,
  baseline_length = NULL,
  test_end = NULL,
  work_rate_magic = FALSE,
  baseline_intensity = NULL,
  ramp_increase = NULL,
  step_start = NULL,
  step_increase = NULL,
  step_length = NULL,
  verbose = TRUE
)
```

## Arguments

- .data:

  Data retrieved from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md).

- incremental_type:

  The type of the incremental test performed. Either "ramp" or "step".

- has_baseline:

  A boolean to indicate whether the data contains a baseline phase. This
  is used for an incremental test only. Default to `TRUE`.

- baseline_length:

  The baseline length (in seconds) performed.

- test_end:

  The time in the file, in seconds, at which the test ended. Breaths
  after it are the recovery: they are kept, and left out of the
  analysis. Default to `NULL`: the end of the test is looked for in the
  file (see `The end of the test`), and when no recovery is found the
  test ends with the file.

- work_rate_magic:

  A boolean indicating whether to perform the work rate calculations.
  When set to `TRUE`, it will calculate the work rate throughout a ramp
  or step test. In the case of a step test, it will also perform a
  linear transformation of the work rate. If set to `TRUE`, the
  arguments below should be given. Default to `FALSE`.

- baseline_intensity:

  A numeric atomic vector indicating the work rate of the baseline. If
  the baseline was performed at rest, indicate `0`.

- ramp_increase:

  A numeric atomic vector indicating the ramp increase in watts per
  minute (W/min). For example, if the ramp was `30 W/min`, then pass the
  number `30` to this argument.

- step_start:

  The work rate of the first step. If `NULL` (default), the first step
  is one `step_increase` above `baseline_intensity`.

- step_increase:

  A numeric atomic vector indicating the step increase, in watts. For
  example, if the step increase was `25 W` at each step, then pass the
  number `25` to this argument.

- step_length:

  A numeric atomic vector indicating the length (in seconds) of each
  step in the step incremental test.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html).
Plot the work rate that was derived with
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).

## The end of the test

A file often holds the recovery after the test. Its breaths must not
count as the test: they would lengthen the test, raise the peak work
rate and may hold the highest heart rate. When `test_end` is not given,
the end of the test is looked for in the file, in this order, and a
message says what was found:

1.  **A marker.** An event of the file (see `events` in
    [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md))
    or a text column, such as a phase column, that says recovery,
    cool-down, or the end or stop of the test or of the exercise, after
    the start of the test. The test ends at the event, or at the last
    breath before the column says so.

2.  **The work rate of the file.** A column in watts, or named
    `work_rate`, that changes during the test. The test ends at the last
    breath before the work rate, after its highest value, falls below
    the middle of its range.

3.  **VO2.** The 30-s rolling average of VO2 falls more than 20% below
    its highest value and stays there to the end of the file. The test
    then ends at the middle of the last 30 s whose average is still
    within 5% of the highest.

The labels looked for in 1, the middle of the range in 2 and the whole
of 3 are rules of whippr, not of a paper. Rule 3 is the weakest: VO2
stays high for some seconds after the end of exercise, so the end it
finds is an estimate. In 90 tests simulated with
[`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
(three protocols, 30 seeds each), with phase I in the recovery, it was
within 5 s of the simulated end; in a ramp of 25 W/min, 5 s are 2 W of
peak work rate. It needs about 40 s of recovery in the file. Give
`test_end` when you know it. When none of the three is found, the test
ends with the file.

## Examples

``` r
if (FALSE) { # \dontrun{
## get file path from example data
path_example <- system.file("ramp_cosmed.xlsx", package = "whippr")

## read data from ramp test
df <- read_data(path = path_example)

## normalize incremental test data
ramp_normalized <- incremental_normalize(
   df,
   incremental_type = "ramp",
   has_baseline = TRUE,
   baseline_length = 240,
   work_rate_magic = TRUE,
   baseline_intensity = 20,
   ramp_increase = 25
 )

## the work rate that was derived from the protocol
autoplot(ramp_normalized)

## get file path from example data
path_example_step <- system.file("step_cortex.xlsx", package = "whippr")

## read data from step test
df_step <- read_data(path = path_example_step)

## normalize incremental test data
step_normalized <- incremental_normalize(
   df_step,
   incremental_type = "step",
   has_baseline = TRUE,
   baseline_length = 120,
   work_rate_magic = TRUE,
   baseline_intensity = 0,
   step_start = 50,
   step_increase = 25,
   step_length = 180
 )
} # }
```
