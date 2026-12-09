# Collect participant, environment and test information

Looks at the cells outside the data tables for a known label followed by
its value, either in the next cells of the row or after a colon in the
same cell. Values are returned as they are written in the file.

## Usage

``` r
harvest_metadata(grids, tables)
```

## Arguments

- grids:

  The grids returned by
  [`read_grids()`](https://fmmattioni.github.io/whippr/dev/reference/read_grids.md).

- tables:

  The tables returned by
  [`find_blocks()`](https://fmmattioni.github.io/whippr/dev/reference/find_blocks.md),
  with their sheet.

## Value

a data frame with the columns `field`, `value`, `unit` and `label`
