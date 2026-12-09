# Split the data of a kinetics test into its transitions

Each transition takes the breaths from `baseline_length` seconds before
its onset to `transition_length` seconds after it. Time is then counted
from the onset: the baseline has negative times.

## Usage

``` r
split_transitions(.data, onsets, baseline_length, transition_length)
```

## Arguments

- .data:

  The data retrieved from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md),
  or a list of them, one per file.

- onsets:

  The time (in seconds) at which each transition started. With several
  files, a list with the onsets of each file, or one onset per file.

- baseline_length:

  How many seconds before each onset are used.

- transition_length:

  How many seconds after each onset are used.

## Value

`.data`, without the breaths outside the transitions, with the time
column counted from each onset and the columns `transition` and `phase`

## Details

With several files, each file is split by its own onsets, in its own
time, and the transitions are numbered across the files, in the order of
the files. Only the columns that every file has are kept.
