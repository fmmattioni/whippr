# A report of a ramp test, as a web page

Writes the default report of a ramp test in one call, as one HTML file:
the header with the details of the participant and the protocol, the
main results with their predicted values, the VO2max plot with the
plateau, the thresholds with their constant work rates and the threshold
panels, the training zones, the indices of the test, the nine-panel plot
and how each value was computed. Open it in a browser, or print it to
PDF from there, or set `pdf = TRUE`: four pages of ISO B4 (250 x 353
mm). The first holds the numbers: the results, the zones and the
indices. The others hold the figures behind them: the thresholds on the
second, the indices drawn on the data on the third, and the nine-panel
plot with how the values were computed on the last. B4 has the shape of
A4: printed on A4 it is scaled to 84%, and the body text stays at 8 pt.
To choose the sections, their order, or to add your lab's name and logo,
build the report step by step with
[`cpet_start()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md).
Needs the gt and htmltools packages. `options(whippr.web_font = FALSE)`
leaves out the link to the web font, so that the page loads nothing from
the internet when it is opened.

## Usage

``` r
incremental_report(
  .data,
  file,
  ...,
  participant = list(),
  notes = NULL,
  pdf = FALSE,
  open = interactive()
)
```

## Arguments

- .data:

  The data of a ramp test, retrieved either from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).

- file:

  Where to write the report, an `.html` file.

- ...:

  The analysis, passed to
  [`cpet_start()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md):
  the thresholds (`vo2_get`, `vo2_rcp`), the mean response time (`mrt`),
  `age`, `sex` and `height` for the predicted values, `body_mass`,
  `mvv`, and the names of the columns.

- participant:

  A named list for the header, passed to
  [`cpet_header()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md),
  e.g.
  `list(name = "Ana Silva", date = "3 November 2026", sport = "cycling")`.

- notes:

  Free text for the end of the report: one string per paragraph.

- pdf:

  Whether to print a PDF next to the HTML file as well. Needs the
  pagedown package and Google Chrome or Chromium.

- open:

  Whether to open the report in the browser.

## Value

the path of the report, invisibly.

## Details

**What is in it.** A report of an exercise test names who was tested and
how, gives the highest values with their predicted values, the values at
the thresholds and the slopes, and shows the whole test in graphs next
to the numbers (ATS/ACCP, 2003; Radtke et al., 2019; Glaab and Taube,
2022). The thresholds are yours: whippr does not find them (see
[`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)).
Without them the report shows the panels in which to look for them, and
leaves the zones out; with the gas exchange threshold alone, the zones
are left out.

**Predicted values.** The predicted VO2max is that of Jones et al.
(1985) for cycle ergometry, the equation that the ATS/ACCP (2003) and
the European Respiratory Society (Radtke et al., 2019) give for adults:
\$\$VO\_{2max} = 0.046 \cdot height - 0.021 \cdot age - 0.62 \cdot sex -
4.31\$\$ in L/min, with the height in cm, the age in years, and sex 0
for men and 1 for women (standard error of the estimate 0.458 L/min; 100
healthy adults aged 15 to 71). The measured value is given in percent of
the predicted, and as a z-score, the number of standard errors from it,
which Takken et al. (2019) prefer to a fixed percentage. The predicted
peak heart rate is \\202 - 0.72 \cdot age\\ (Jones et al., 1985). The
predicted values of the indices are those of
[`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md).

**Values.** VO2max and the peak values come from
[`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md),
the mean response time from
[`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md),
the constant work rates of the thresholds from
[`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md),
the zones from
[`incremental_zones()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_zones.md)
(five zones, see
[`cpet_zones()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md))
and the indices from
[`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md),
each otherwise with its defaults. See those pages for how each is
computed and what it rests on.

## References

American Thoracic Society, & American College of Chest Physicians
(2003). ATS/ACCP statement on cardiopulmonary exercise testing. American
Journal of Respiratory and Critical Care Medicine, 167(2), 211-277.
[doi:10.1164/rccm.167.2.211](https://doi.org/10.1164/rccm.167.2.211)

Glaab, T., & Taube, C. (2022). Practical guide to cardiopulmonary
exercise testing in adults. Respiratory Research, 23(1), 9.
[doi:10.1186/s12931-021-01895-6](https://doi.org/10.1186/s12931-021-01895-6)

Jones, N. L., Makrides, L., Hitchcock, C., Chypchar, T., & McCartney, N.
(1985). Normal standards for an incremental progressive cycle ergometer
test. American Review of Respiratory Disease, 131(5), 700-708.

Radtke, T., Crook, S., Kaltsakas, G., Louvaris, Z., Berton, D.,
Urquhart, D. S., Kampouras, A., Rabinovich, R. A., Verges, S.,
Kontopidis, D., Boyd, J., Tonia, T., Langer, D., De Brandt, J., Goërtz,
Y. M. J., Burtin, C., Spruit, M. A., Braeken, D. C. W., Dacha, S., ...
Hebestreit, H. (2019). ERS statement on standardisation of
cardiopulmonary exercise testing in chronic lung diseases. European
Respiratory Review, 28(154), 180101.
[doi:10.1183/16000617.0101-2018](https://doi.org/10.1183/16000617.0101-2018)

Takken, T., Mylius, C. F., Paap, D., Broeders, W., Hulzebos, H. J., Van
Brussel, M., & Bongers, B. C. (2019). Reference values for
cardiopulmonary exercise testing in healthy subjects - an updated
systematic review. Expert Review of Cardiovascular Therapy, 17(6),
413-426.
[doi:10.1080/14779072.2019.1627874](https://doi.org/10.1080/14779072.2019.1627874)

## See also

[`cpet_start()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
to build a report step by step.

## Examples

``` r
df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
ramp <- incremental_normalize(
  df,
  incremental_type = "ramp",
  baseline_length = 240,
  work_rate_magic = TRUE,
  baseline_intensity = 20,
  ramp_increase = 25
)
ramp <- detect_outliers(ramp, test_type = "incremental", verbose = FALSE)

## with thresholds at 2000 and 2900 mL/min, identified by eye
# \donttest{
report <- incremental_report(
  ramp,
  file = tempfile(fileext = ".html"),
  vo2_get = 2000,
  vo2_rcp = 2900,
  age = 30,
  sex = "male",
  height = 180,
  participant = list(name = "Example participant", date = "3 November 2026"),
  open = FALSE
)
# }
```
