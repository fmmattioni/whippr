# Convert a time column to seconds

Times written as a clock (`mm:ss`, `hh:mm:ss`) are read as such,
whatever the unit says. Numbers are read from their unit and their size:
fractions of a day (how Excel stores time), minutes, milliseconds or
seconds.

## Usage

``` r
time_to_seconds(x, unit, name)
```

## Arguments

- x:

  The time column, as character.

- unit:

  The unit written in the file for this column, or `NA`.

- name:

  The name of the column.

## Value

a list with `seconds` and `kind`, the format that was recognised
