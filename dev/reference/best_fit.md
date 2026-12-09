# Fit a model from several first values, and keep the best

Fit a model from several first values, and keep the best

## Usage

``` r
best_fit(formula, data, starts, lower = NULL, upper = NULL, name = "The model")
```

## Arguments

- formula, data:

  The model and the data, as for
  [`minpack.lm::nlsLM()`](https://rdrr.io/pkg/minpack.lm/man/nlsLM.html).

- starts:

  A list of first values of the parameters, one set per start.

- lower, upper:

  The bounds of the parameters, or `NULL`.

- name:

  What is fitted, for the error when no start can be fitted.

## Value

the `nls` object with the smallest residual sum of squares. Its `starts`
attribute holds, for each start, the parameters and the residual sum of
squares (`deviance`) it ended at, missing where the fit failed.
