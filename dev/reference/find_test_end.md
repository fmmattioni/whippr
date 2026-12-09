# Find the end of an incremental test in a file that holds the recovery

See `The end of the test` in
[`?incremental_normalize`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md).

## Usage

``` r
find_test_end(data, time_column, metadata, start)
```

## Arguments

- data:

  The data of the file, as a data frame.

- time_column:

  The name of its time column.

- metadata:

  The attributes of the data from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md):
  its `events` and `units` are used.

- start:

  The time in the file at which the test starts; nothing before it is
  looked at.

## Value

a list with the `time` in the file at which the test ends and `how` it
was found, or `NULL` when no recovery is found
