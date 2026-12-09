# Average the rows of a test for its highest values

Average the rows of a test for its highest values

## Usage

``` r
average_rows(breaths, method, length, unit)
```

## Arguments

- breaths:

  A data frame with the time in its first column.

- method:

  `"rolling"` or `"bin"`.

- length:

  The length of the average.

- unit:

  `"seconds"`, for which the breaths are interpolated to every second
  first, or `"breaths"`.

## Value

a data frame with the averaged columns; with `"bin"`, full bins only
