# Find the data tables of a grid

A table is a run of rows that hold mostly numbers. The rows of text
right above it are its header: column names, and units when there are
any.

## Usage

``` r
find_blocks(grid, min_numbers = 3)
```

## Arguments

- grid:

  A character matrix, as returned by
  [`read_grids()`](https://fmmattioni.github.io/whippr/dev/reference/read_grids.md).

- min_numbers:

  How many numbers a row needs to be a row of data.

## Value

a list with one element per table found
