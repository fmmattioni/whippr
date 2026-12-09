# Read a file into one character matrix per sheet

The format is taken from the first bytes of the file, not from its
extension.

## Usage

``` r
read_grids(path, sheet = NULL)
```

## Arguments

- path:

  Path to the file.

- sheet:

  Sheet name or number, or `NULL` for all sheets.

## Value

a named list of character matrices
