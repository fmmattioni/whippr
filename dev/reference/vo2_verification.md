# Compare a verification bout with the incremental test

A verification bout is a constant work rate bout to exhaustion performed
after the incremental test, to check that VO2 does not go higher than it
did in the test. This function finds the highest VO2 of the bout,
averaged as for the incremental test, and compares the two.

## Usage

``` r
vo2_verification(
  .data,
  vo2max,
  bout_start,
  bout_end = NULL,
  vo2_column = "VO2",
  tolerance = 3,
  cleaning_sd = 3,
  average_method = c("rolling", "bin"),
  average_length = 30,
  average_unit = c("seconds", "breaths"),
  verbose = TRUE
)
```

## Arguments

- .data:

  Data retrieved from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
  that hold the bout: the file of the test, or another file.

- vo2max:

  The result of
  [`vo2_max()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_max.md)
  or
  [`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)
  for the incremental test, or its highest VO2 as a number.

- bout_start, bout_end:

  The time in the file, in seconds, at which the bout started and ended.
  Default of `bout_end` to the end of the file.

- vo2_column:

  The name (quoted) of the column containing the absolute oxygen uptake
  (VO2) data. Default to `"VO2"`.

- tolerance:

  By how much the VO2 of the bout may be above the VO2 of the test, in
  percent, for the test to count as verified. Default to `3`. See
  `Details`.

- cleaning_sd:

  Half the width of the band that finds the outliers, in standard
  deviations. Default to `3`. See
  [`?detect_outliers`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).

- average_method:

  `"rolling"` (the default) for the highest mean of `average_length`
  consecutive seconds or breaths, or `"bin"` for the highest of the bins
  of that length, counted from the start of the test. Only full bins are
  used.

- average_length:

  The length of the average. Default to `30`.

- average_unit:

  What `average_length` counts: `"seconds"` (the default) or
  `"breaths"`.

- verbose:

  A boolean indicating whether messages should be printed in the
  console. Default to `TRUE`.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
with one row: `vo2max_incremental`, `vo2_verification`, `difference`
(the bout minus the test), `difference_percent`, `bout_duration` (in
seconds), `verified` (whether the difference is within `tolerance`; `NA`
for a bout shorter than 2 minutes that stays below the test) and
`averaging`.

## Details

No rule is agreed on for when one test is verified. The cut-off used
most is that the VO2 of the bout is not more than 3% above the VO2 of
the test, and 2%, 5% and absolute differences are used as well (Costa et
al., 2021). 3% is the default here, and the result gives the difference
so that another rule can be applied.

Across 54 studies the two values did not differ on average (0.03 L/min,
95% confidence interval -0.01 to 0.06; Costa et al., 2021). Whether the
bout is needed is debated: Murias et al. (2018), Wagner et al. (2021)
and Bruggisser et al. (2024) found it to add little in healthy adults,
and Poole and Jones (2017) recommend it. A bout that is too short does
not reach VO2max whatever the effort: two to three minutes should be
adequate (Schaun, 2017). A lower VO2 in a shorter bout therefore does
not confirm the test.

## References

Bruggisser, F., Wagner, J., Niemeyer, M., Schoch, R., Schwendinger, F.,
Schmidt-Trucksass, A., & Knaier, R. (2024). A verification phase adds
little value to the determination of maximum oxygen uptake in
well-trained adults. European Journal of Applied Physiology, 124(6),
1669-1681.
[doi:10.1007/s00421-023-05388-w](https://doi.org/10.1007/s00421-023-05388-w)

Costa, V. A. B., Midgley, A. W., Carroll, S., Astorino, T. A., de Paula,
T., Farinatti, P., & Cunha, F. A. (2021). Is a verification phase useful
for confirming maximal oxygen uptake in apparently healthy adults? A
systematic review and meta-analysis. PLOS ONE, 16(2), e0247057.
[doi:10.1371/journal.pone.0247057](https://doi.org/10.1371/journal.pone.0247057)

Murias, J. M., Pogliaghi, S., & Paterson, D. H. (2018). Measurement of a
true VO2max during a ramp incremental test is not confirmed by a
verification phase. Frontiers in Physiology, 9, 143.
[doi:10.3389/fphys.2018.00143](https://doi.org/10.3389/fphys.2018.00143)

Poole, D. C., & Jones, A. M. (2017). Measurement of the maximum oxygen
uptake VO2max: VO2peak is no longer acceptable. Journal of Applied
Physiology, 122(4), 997-1002.
[doi:10.1152/japplphysiol.01063.2016](https://doi.org/10.1152/japplphysiol.01063.2016)

Schaun, G. Z. (2017). The maximal oxygen uptake verification phase: a
light at the end of the tunnel? Sports Medicine - Open, 3(1), 44.
[doi:10.1186/s40798-017-0112-1](https://doi.org/10.1186/s40798-017-0112-1)

Wagner, J., Niemeyer, M., Infanger, D., Hinrichs, T., Guerra, C., Klenk,
C., Konigstein, K., Cajochen, C., Schmidt-Trucksass, A., & Knaier, R.
(2021). Verification-phase tests show low reliability and add little
value in determining VO2max in young trained adults. PLOS ONE, 16(1),
e0245306.
[doi:10.1371/journal.pone.0245306](https://doi.org/10.1371/journal.pone.0245306)

## Examples

``` r
## the last three minutes of the example file stand in for a verification bout
df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
vo2_verification(df, vo2max = 3500, bout_start = 740, verbose = FALSE)
#> # A tibble: 1 × 7
#>   vo2max_incremental vo2_verification difference difference_percent
#>                <dbl>            <dbl>      <dbl>              <dbl>
#> 1               3500            3541.       41.4               1.18
#> # ℹ 3 more variables: bout_duration <dbl>, verified <lgl>, averaging <chr>
```
