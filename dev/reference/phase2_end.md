# Where phase II ends

Looks for the window length from which the time constant rises: a flat
level followed by a straight rise is fitted to the time constants of
[`phase2_windows()`](https://fmmattioni.github.io/whippr/dev/reference/phase2_windows.md),
for every possible place of the bend, and the best one is kept
(`phase2_hinge()`). A slow component is taken to be there when the
rising line ends more than `rise` above the flat level.

## Usage

``` r
phase2_end(windows, rise = 0.15)

phase2_hinge(windows)
```

## Arguments

- windows:

  The result of
  [`phase2_windows()`](https://fmmattioni.github.io/whippr/dev/reference/phase2_windows.md).

- rise:

  How much the time constant must rise, as a fraction of its flat level,
  for a slow component to be taken as present.

## Value

`phase2_end()` the time at which phase II ends, or `NA` when no slow
component is found. `phase2_hinge()` the two lines: where they meet
(`end`), the flat `level`, the `slope` of the rise and where the rising
line ends (`last`); `NULL` with too few windows.

## Details

The published criteria are judged by eye and give no numbers: this rule,
and the 15% of its default, are choices of this package.
