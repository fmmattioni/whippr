# The logic of the manual cleaner

Keeps which breaths are excluded, changes it with the buttons of the
window, and draws the plot.

## Usage

``` r
manual_cleaner_server(id, data, time_column)
```

## Arguments

- id:

  The id of the module.

- data:

  The data to clean.

- time_column:

  The name of the time column.

## Value

a reactive with the rows of the excluded breaths
