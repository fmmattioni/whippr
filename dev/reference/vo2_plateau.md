# Whether VO2 reached a plateau at the end of an incremental test

See `Plateau` in
[`?perform_max`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md).

## Usage

``` r
vo2_plateau(time, work_rate, vo2, protocol, interval = 50, cutoff = NULL)
```

## Arguments

- time, work_rate, vo2:

  The breaths of the test, without baseline, recovery and outliers.

- protocol:

  The attributes of the data from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md).

- interval:

  The work rate range at the end of a ramp test, in watts.

- cutoff:

  The increase below which there is a plateau, or `NULL` for half of the
  increase before the end.

## Value

a list with `plateau`, `final_increase`, `expected_increase`, a `note`
when there is something to say, and for a ramp test the two fitted
`lines`
