# The secondary criteria of a maximal test

See `Secondary criteria` in
[`?perform_max`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md).

## Usage

``` r
secondary_criteria(rer, heart_rate, age = NULL, lactate = NULL, rpe = NULL)
```

## Arguments

- rer, heart_rate:

  The highest RER and heart rate of the test.

- age, lactate, rpe:

  The age in years, the peak blood lactate in mmol/L and the rating of
  perceived exertion (Borg 6 to 20), or `NULL`.

## Value

a tibble with one row per criterion and cut-off for which there is a
value: `criterion`, `value`, `cutoff`, `met`, `rule` and `source`
