# Build a report of a ramp test step by step

Start a report with `cpet_start()`, which analyses the test, then add
the parts you want, in the order you want them, and write it with
`cpet_save()`. Printing a report previews it in the viewer.
[`incremental_report()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_report.md)
builds the default report in one call. Needs the gt and htmltools
packages.

## Usage

``` r
cpet_start(
  .data,
  vo2_get = NULL,
  vo2_rcp = NULL,
  mrt = NULL,
  age = NULL,
  sex = NULL,
  height = NULL,
  body_mass = NULL,
  mvv = NULL,
  heavy_step_vo2 = NULL,
  heavy_step_work_rate = NULL,
  heavy_gain = 14.2,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  ve_column = "VE",
  heart_rate_column = "HR",
  rer_column = "R",
  rf_column = "Rf",
  vt_column = "VT",
  peto2_column = "PetO2",
  petco2_column = "PetCO2"
)

cpet_header(report, name = NULL, date = NULL, ..., lab = NULL, logo = NULL)

cpet_summary(report)

cpet_vo2max(report)

cpet_thresholds(report, table = TRUE)

cpet_zones(report, model = 5, chart = TRUE)

cpet_indices(report, table = TRUE, plot = TRUE)

cpet_wasserman(report)

cpet_methods(report)

cpet_text(report, title, text)

cpet_page_break(report)

cpet_save(report, file, pdf = FALSE, open = interactive())
```

## Arguments

- .data:

  The data of a ramp test, retrieved either from
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md)
  or
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md).
  The thresholds need a baseline and a work rate
  (`work_rate_magic = TRUE`).

- vo2_get, vo2_rcp:

  The VO2 at the gas exchange threshold (GET) and at the respiratory
  compensation point (RCP), in the unit of `vo2_column`, when you have
  identified them (see
  [`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)).
  Default to `NULL`. The RCP needs the GET.

- mrt:

  The mean response time, to turn the thresholds into constant work
  rates: the result of
  [`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
  or a number of seconds. Default (`NULL`) estimates it with
  [`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md)
  and its default method, when `vo2_get` is given.

- age, sex, height:

  For the predicted values: age in years, `"male"` or `"female"`, and
  height in cm. Default to `NULL`.

- body_mass:

  The body mass, in kg, for VO2max and the peak work rate per kg.
  Default to `NULL`.

- mvv:

  The maximal voluntary ventilation, in L/min, for the breathing
  reserve. Default to `NULL`.

- heavy_step_vo2, heavy_step_work_rate:

  For the step-ramp-step protocol: the VO2 at the end of a constant work
  rate bout between the two thresholds, and its work rate in watts. The
  work rate of the RCP is then read from that bout (see
  [`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)).
  Default to `NULL`.

- heavy_gain:

  Without such a bout, the rise in VO2 per watt of constant work rate
  exercise above the GET, in mL/min/W. Default to `14.2` (Caen et al.,
  2020; see
  [`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md)).

- vo2_column, vco2_column, ve_column, heart_rate_column, rer_column,
  rf_column, vt_column, peto2_column, petco2_column:

  The names (quoted) of the columns of VO2, VCO2, VE, heart rate, RER,
  breathing frequency, tidal volume and the end-tidal pressures of O2
  and CO2. The defaults are the names of COSMED files. VO2, VCO2 and VE
  are needed; what the other columns give is left out when a column is
  missing.

- report:

  A report from `cpet_start()`.

- name:

  The name of the participant, the heading of the report.

- date:

  The date of the test, as you want it printed.

- ...:

  Other details to list under the name, as `label = value`, e.g.
  `sport = "cycling"`, `tester = "FM"`. `protocol` replaces the protocol
  read from the data.

- lab:

  Your lab, institution or business, printed at the top.

- logo:

  The path to a logo image (PNG or JPEG), printed at the top right.

- table:

  Whether to list the thresholds in a table above the panels
  (`cpet_thresholds()`), or the indices in a table (`cpet_indices()`).

- model:

  `3` or `5` zones. Default to `5`.

- chart:

  Whether to draw the zones chart above the table.

- plot:

  Whether to draw the indices on the data, under their table.

- title:

  The heading of a section of your own.

- text:

  Its text: one string per paragraph.

- file:

  Where to write the report, an `.html` file.

- pdf:

  Whether to print a PDF next to the HTML file as well. Needs the
  pagedown package and Google Chrome or Chromium.

- open:

  Whether to open the report in the browser.

## Value

a `whippr_report` to add to, and for `cpet_save()` the path of the
report, invisibly.

## Details

- `cpet_header()`: who was tested and where. The name of the
  participant, the date, any other details you name (`sport`,
  `ergometer`, `tester`...), your lab or institution, and its logo. The
  protocol, and the age, sex, height and body mass given to
  `cpet_start()`, are listed by themselves.

- `cpet_summary()`: the main results. VO2max with its predicted value,
  the peak work rate, heart rate and RER, and each threshold with its
  constant work rate and heart rate.

- `cpet_vo2max()`: the plot of the highest VO2 and of the plateau
  ([`perform_max()`](https://fmmattioni.github.io/whippr/dev/reference/perform_max.md)).

- `cpet_thresholds()`: the thresholds with their constant work rates
  ([`incremental_mrt()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_mrt.md),
  [`incremental_work_rate()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_work_rate.md))
  and the threshold panels
  ([`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)).
  Without thresholds, the panels in which to look for them.

- `cpet_zones()`: the zones chart and table, three or five zones
  ([`incremental_zones()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_zones.md)).
  Needs both thresholds.

- `cpet_indices()`: the indices of the test with their predicted values,
  in a table and drawn on the data
  ([`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md)).

- `cpet_wasserman()`: the nine-panel plot
  ([`plot_wasserman()`](https://fmmattioni.github.io/whippr/dev/reference/plot_wasserman.md)).

- `cpet_methods()`: how each value was computed, with its reference.

- `cpet_text()`: a section of your own, such as notes or a training
  plan.

- `cpet_page_break()`: start a new page when printed.

The report holds what statements on exercise testing ask of a report:
who was tested and how, the highest values with their predicted values,
the values at the thresholds, the slopes, and graphs of the whole test
next to the numbers (ATS/ACCP, 2003; Radtke et al., 2019; Glaab and
Taube, 2022). How each value is computed is on the page of its function,
and `cpet_methods()` writes it into the report.

The report is a white page, so its figures are drawn in the light style
whatever `options(whippr.style)` says. The figures are part of the file,
which can be sent as it is. The text is set in IBM Plex Sans, which the
page loads from the web when it can.

## References

American Thoracic Society, & American College of Chest Physicians
(2003). ATS/ACCP statement on cardiopulmonary exercise testing. American
Journal of Respiratory and Critical Care Medicine, 167(2), 211-277.
[doi:10.1164/rccm.167.2.211](https://doi.org/10.1164/rccm.167.2.211)

Caen, K., Boone, J., Bourgois, J. G., Colosio, A. L., & Pogliaghi, S.
(2020). Translating ramp VO2 into constant power output: a novel
strategy that minds the gap. Medicine & Science in Sports & Exercise,
52(9), 2020-2028.
[doi:10.1249/MSS.0000000000002328](https://doi.org/10.1249/MSS.0000000000002328)

Glaab, T., & Taube, C. (2022). Practical guide to cardiopulmonary
exercise testing in adults. Respiratory Research, 23(1), 9.
[doi:10.1186/s12931-021-01895-6](https://doi.org/10.1186/s12931-021-01895-6)

Radtke, T., Crook, S., Kaltsakas, G., Louvaris, Z., Berton, D.,
Urquhart, D. S., Kampouras, A., Rabinovich, R. A., Verges, S.,
Kontopidis, D., Boyd, J., Tonia, T., Langer, D., De Brandt, J., Goërtz,
Y. M. J., Burtin, C., Spruit, M. A., Braeken, D. C. W., Dacha, S., ...
Hebestreit, H. (2019). ERS statement on standardisation of
cardiopulmonary exercise testing in chronic lung diseases. European
Respiratory Review, 28(154), 180101.
[doi:10.1183/16000617.0101-2018](https://doi.org/10.1183/16000617.0101-2018)

## See also

[`incremental_report()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_report.md)
for the default report in one call;
[`gt_whippr()`](https://fmmattioni.github.io/whippr/dev/reference/gt_whippr.md)
for the look of its tables.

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
report <- cpet_start(ramp, vo2_get = 2000, vo2_rcp = 2900, age = 30, sex = "male", height = 180) |>
  cpet_header(name = "Example participant", date = "3 November 2026", lab = "Physiology lab") |>
  cpet_summary() |>
  cpet_zones(model = 3) |>
  cpet_text("Training", "Two sessions a week in zone 1, one in zone 2.")
report
#> A report of a ramp test with summary, zones, text.
cpet_save(report, tempfile(fileext = ".html"), open = FALSE)
```
