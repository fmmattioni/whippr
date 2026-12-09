# The runs test

A run is a series of consecutive residuals of the same sign. A curve
that misses the shape of the data leaves fewer runs than chance gives
(Motulsky and Ransnas, 1987). The probability comes from the normal
approximation to the number of runs (Wald and Wolfowitz, 1940).

## Usage

``` r
runs_test(residuals)
```

## Arguments

- residuals:

  The residuals, in the order of the data.

## Value

a list with the number of `runs`, the number `expected` by chance, and
the probability of so few runs or fewer (`p_value`, missing when all the
residuals are on one side)
