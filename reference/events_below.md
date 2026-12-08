# Events listed below the data table

Some devices list the events of the test (a change of work rate, a
rating of perceived exertion) under the heading "Events" below the
table, as a time followed by a label.

## Usage

``` r
events_below(grid, last_row)
```

## Arguments

- grid:

  The grid of the sheet that holds the table.

- last_row:

  The last row of the table.

## Value

a data frame with the columns `time` (as written in the file) and
`label`
