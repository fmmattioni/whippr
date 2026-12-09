# Environment data given for every row

Some devices write the temperature, pressure and humidity of the room in
a column of the table, not beside it. When the file has no such
information elsewhere, the median of the column is added to the
metadata.

## Usage

``` r
environment_from_columns(metadata, data, units)
```

## Arguments

- metadata:

  The metadata found by
  [`harvest_metadata()`](https://fmmattioni.github.io/whippr/dev/reference/harvest_metadata.md).

- data:

  The data read from the file.

- units:

  The units of the columns of `data`.

## Value

`metadata`, with one more row per field found
