# The values of each completed step of a step test

The values of each completed step of a step test

## Usage

``` r
step_values(breaths, step_length, last = 60)
```

## Arguments

- breaths:

  A data frame with the `time` from the start of the first step, in
  seconds, and the columns to average.

- step_length:

  The length of the steps, in seconds.

- last:

  How many seconds at the end of each step are averaged.

## Value

a data frame with one row per completed step: `step` and the mean of
each column, the time included. Its attribute `all_completed` says
whether the test ended with a completed step.
