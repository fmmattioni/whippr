# Other indices, reports and reference values

An incremental test says more than its V̇O_(2max). It shows how much air
is breathed for the CO₂ produced, how the heart responds, how close
breathing came to its limit, how much of the energy reaches the pedals,
and where a V̇O_(2max) lies among adults of the same age. This article
shows the functions that give these numbers and where each one comes
from, how to read the nine-panel plot of Wasserman, and how to put a
test into a report. Whether two tests of the same athlete really differ
has its own article: [comparing two
tests](https://fmmattioni.github.io/whippr/dev/articles/comparing-tests.md).

``` r

library(whippr)
library(dplyr)
library(purrr)
library(readr)
library(ggplot2)
library(gt)
```

## The indices of a test

[`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md)
takes a test described with
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md),
leaves out the baseline, the recovery and the outliers, and returns one
row per index. An index is given when its data and inputs are there.
Some need values the file does not hold: the thresholds (which you find
yourself, see [from thresholds to training
zones](https://fmmattioni.github.io/whippr/dev/articles/thresholds-zones.md)),
the age, sex and height for the predicted values, the resting heart
rate, and the maximal voluntary ventilation (MVV, the most air that can
be breathed in a minute, measured at rest). For the example ramp below,
the thresholds are at 2000 and 2900 mL/min, and the rest is assumed: a
man of 30 years and 180 cm, a resting heart rate of 60 beats/min and an
MVV of 180 L/min.

``` r

ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr")) |>
  incremental_normalize(
    incremental_type = "ramp",
    baseline_length = 240,
    work_rate_magic = TRUE,
    baseline_intensity = 20,
    ramp_increase = 25
  ) |>
  detect_outliers(test_type = "incremental", verbose = FALSE)

indices <- incremental_indices(
  ramp,
  heart_rate_column = "HR",
  rf_column = "Rf", # breathing frequency
  vo2_get = 2000,
  vo2_rcp = 2900,
  age = 30,
  sex = "male",
  height = 180,
  heart_rate_rest = 60,
  mvv = 180
)

## the result is a tibble; gt() and gt_whippr() turn it into a table for a page
indices |>
  gt() |>
  fmt_number(columns = c(value, predicted), decimals = 1) |>
  sub_missing(missing_text = "") |>
  cols_label(index = "Index", value = "Value", unit = "Unit", predicted = "Predicted") |>
  gt_whippr()
```

[TABLE]

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the data behind each index, with its predicted value, its upper
limit of normal or its usual value where there is one. The sections
below explain each panel.

``` r

autoplot(indices)
```

![](test-indices_files/figure-html/indices-plot-1.png)![](test-indices_files/figure-html/night-indices-plot-1.png)

### Ventilatory efficiency

Ventilatory efficiency is how much air is breathed to clear the CO₂
produced. The less air needed, the more efficient. Three indices
describe it:

- **The V̇_(E)/V̇CO₂ slope**: how much ventilation (V̇_(E)) rises for each
  unit of CO₂ output (V̇CO₂). In patients it is taken over the whole test
  ([Guazzi et al. 2016](https://doi.org/10.1161/CIR.0000000000000406));
  in healthy adults up to the respiratory compensation point (RCP),
  after which ventilation rises faster ([Sun et
  al. 2002](https://doi.org/10.1164/rccm.2202033)). whippr gives both.
  It uses 10-s averages: in 153 patients with heart failure, the breaths
  themselves gave a lower slope (31.8) than averages of 10 to 60 s (32.5
  to 32.7) ([Arena et
  al. 2003](https://doi.org/10.1378/chest.124.2.720)).
- **The V̇_(E)/V̇CO₂ nadir** (the lowest mean of three consecutive 30-s
  averages) and **the V̇_(E)/V̇CO₂ at the gas exchange threshold**. In 474
  healthy adults aged 17 to 78, the nadir did not differ from the value
  at the threshold, and both ratios were less variable than the slope.
  Sun et al. ([2002](https://doi.org/10.1164/rccm.2202033)) prefer the
  nadir, because it needs no threshold.
- **The oxygen uptake efficiency slope (OUES)**: the slope of V̇O₂
  (mL/min) against the logarithm of V̇_(E) (L/min). It needs no threshold
  and no maximal effort: in its first study, the OUES from the first 90%
  of the test did not differ from the whole test ([Baba et
  al. 1996](https://doi.org/10.1016/S0735-1097(96)00412-3)). whippr
  gives both.

The predicted values come from the equations of Sun et al., which use
age, sex and height. Their upper limit of normal is the predicted value
plus 1.66 standard deviations. For the example, the slope up to the RCP
is 31.3, against a predicted 23.8 and an upper limit of 28.9. That says
nothing about this participant, whose age and height are assumed. Sun et
al. also took the ventilation of the equipment dead space off V̇_(E):
check whether your cart does the same, because if it does not, the
measured values are higher than the predictions for that reason alone.
No equation for the OUES was printed in the papers read for whippr, so
it has no predicted value.

### The heart

- **The rise of V̇O₂ per watt** (`dVO2/dWR`), over the ramp. In healthy
  sedentary adults it is about 10 mL/min per W, whatever their age, sex
  or height ([Balady et
  al. 2010](https://doi.org/10.1161/CIR.0b013e3181e52e69)). Here it is
  10.6. It is not given for step tests.
- **O₂ pulse**: V̇O₂ divided by heart rate, in the 30 s of the highest
  V̇O₂. It is the oxygen taken up per heartbeat.
- **Heart rate reserve used**: the rise of heart rate from rest to peak,
  as a percentage of the rise to 220 − age ([Brubaker and Kitzman
  2011](https://doi.org/10.1161/CIRCULATIONAHA.110.940577)). An estimate
  of the maximal heart rate is in the denominator, so values above 100%
  are possible: here 102%.
- **Heart rate recovery**: the fall of heart rate in the first minute
  after the test. It needs the recovery in the file, marked with
  `test_end` in
  [`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md).
  The example file ends with the test, so it is missing.

### Breathing

- **Peak breathing frequency**: the highest 10-s average. Breathing
  frequency should be averaged over no less than 10 s ([Nicolò et
  al. 2017](https://doi.org/10.3389/fphys.2017.00922)).
- **Breathing reserve**: 1 − peak V̇_(E) / MVV, how much breathing
  capacity was left at the end of the test. It is usually 20% or more in
  non-athletes; 15% is about the lower 95% limit of normal. Athletes,
  with their high ventilation, may have a low or no breathing reserve
  ([Balady et al. 2010](https://doi.org/10.1161/CIR.0b013e3181e52e69)).
  The example, with its assumed MVV, has 14%.

### Clinical cut-offs

Some of these indices have cut-offs. They were set in patients, to judge
disease and prognosis. They are listed here so that they can be
recognised, not to judge healthy adults or athletes:

| Index | Cut-off | In whom | Source |
|----|----|----|----|
| V̇_(E)/V̇CO₂ slope | above 34: a worse prognosis | heart failure | [Balady et al. 2010](https://doi.org/10.1161/CIR.0b013e3181e52e69) |
| Heart rate reserve used | below 80%: chronotropic incompetence (the heart rate does not rise enough with exercise) | patients | [Brubaker and Kitzman 2011](https://doi.org/10.1161/CIRCULATIONAHA.110.940577) |
| Heart rate recovery | 12 beats or less at 1 minute: abnormal | patients | [Guazzi et al. 2016](https://doi.org/10.1161/CIR.0000000000000406) |
| Breathing reserve | below 15%: ventilatory limitation | all; athletes may be lower without disease | [Balady et al. 2010](https://doi.org/10.1161/CIR.0b013e3181e52e69) |

Trained athletes can drop their heart rate by 30 to 50 beats in the
first minute of recovery ([Brubaker and Kitzman
2011](https://doi.org/10.1161/CIRCULATIONAHA.110.940577)), far from any
clinical cut-off.

The example lies beyond two of these cut-offs: its V̇_(E)/V̇CO₂ slope over
the whole test is 38, against 34, and its breathing reserve is 14%,
against 15%. That does not make it the test of a patient. The cut-offs
were set in patients; over the whole test, the slope of a healthy adult
includes the extra breathing above the RCP (up to the RCP it is 31.3);
and the MVV of this example is assumed.

## The nine-panel plot of Wasserman

The nine-panel plot of Wasserman shows the whole test on one page: how
the heart, the lungs and the gas exchange respond, from rest through
exercise to recovery.
[`plot_wasserman()`](https://fmmattioni.github.io/whippr/dev/reference/plot_wasserman.md)
draws it in the arrangement of 2012, as described by Glaab and Taube
([2022](https://doi.org/10.1186/s12931-021-01895-6)), from 10-s averages
of the whole file without the outliers. The grey vertical lines mark the
start and the end of the test. A panel whose columns are missing is left
out.

``` r

plot_wasserman(ramp, mvv = 180, age = 30)
```

![](test-indices_files/figure-html/wasserman-1.png)![](test-indices_files/figure-html/night-wasserman-1.png)

### What to look for

Nine panels are a lot to take in at once. Glaab and Taube read them in
three groups of three, each group answering one question, and each panel
from left (rest) to right (the end of the test, and the recovery when
the file holds it). The table gives, for each panel, the response of a
healthy adult on a cycle ergometer and what to look for. The number in
brackets is the place of the panel in the older arrangement, which many
metabolic carts still print.

The dashed lines and the grey bands on the plot are the values of the
table, so that each panel can be read against them. Two panels scale the
work rate so that its line is the expected response: in panel 1, at 10
mL/min of V̇O₂ per watt, so that a V̇O₂ rising parallel to it rises by 10
mL/min per watt, and the rise measured over the ramp (`dVO2/dWR`) is
written in the top left; in panel 5, at 9 L/min per 25 W, so that the
line is the V̇_(E) of the rule of thumb. The predicted maximal heart rate
of panel 2, 202 − 0.72 × age as in the report below, needs `age`, and
the MVV of panel 5 needs `mvv`. The values that need a predicted
V̇O_(2max) are not drawn: see
[V̇O_(2max)](https://fmmattioni.github.io/whippr/dev/articles/vo2max.md)
for where a peak V̇O₂ lies.

| Panel | A healthy adult | Look for |
|----|----|----|
| Panels 1, 2 and 3. Does enough oxygen reach the muscles? The heart and the transport of oxygen |  |  |
| **1** \[3\]. V̇O₂ and V̇CO₂ against time, with the work rate | V̇O₂ rises with the work rate, by 9 to 10 mL/min per watt or more, to its peak at the end of the test, and falls back quickly in the recovery. | A low peak V̇O₂ (below 85% of the predicted value). A rise of 8 mL/min per watt or less, or one that flattens early: the delivery of oxygen is impaired. A slow return of V̇O₂ to baseline after the test. |
| **2** \[2\]. Heart rate and O₂ pulse against time. The O₂ pulse is V̇O₂ divided by heart rate: the oxygen taken up per heartbeat, which follows the stroke volume (the blood pumped per beat) | Heart rate rises steadily to within 15 beats/min of its predicted maximum, and the O₂ pulse rises through the test. | An O₂ pulse that is low or levels off early. A heart rate that rises steeply for the V̇O₂, or stays low (chronotropic incompetence). A heart rate that jumps (arrhythmia). |
| **3** \[5\]. V̇CO₂ and heart rate against V̇O₂: the V-slope plot | One bend, where V̇CO₂ starts to rise more steeply than V̇O₂: the gas exchange threshold (the anaerobic threshold of the paper), usually at 50 to 65% of the peak V̇O₂. Heart rate rises in a straight line with V̇O₂. | A low threshold (below 40% of the predicted V̇O_(2max)). Check the threshold against panels 4 and 7. |
| Panels 4, 6 and 7. Is the air breathed well used? Gas exchange in the lungs, and the match of ventilation to blood flow (perfusion) |  |  |
| **4** \[6\]. The ventilatory equivalents V̇_(E)/V̇O₂ and V̇_(E)/V̇CO₂ against time: the litres of air breathed to take up one litre of O₂, or to give off one litre of CO₂. The lower, the more efficient | Both fall from rest to the threshold, where V̇_(E)/V̇O₂ is 20 to 30 and V̇_(E)/V̇CO₂ 25 to 30. The threshold is the lowest point of V̇_(E)/V̇O₂ before it rises for good, while V̇_(E)/V̇CO₂ does not rise yet. | High values at rest or during exercise (35 or more at the threshold): too much ventilation for the gas exchanged, from hyperventilation or from a mismatch of ventilation and perfusion. |
| **6** \[4\]. V̇_(E) against V̇CO₂: the same information as a line, whose slope is the V̇_(E)/V̇CO₂ slope | A slope of 25 to 30. | A steep line (35 or more): a mismatch, or hyperventilation. A steep start that levels off suggests hyperventilation from anxiety. A slope below 20 suggests too little ventilation. |
| **7** \[9\]. The end-tidal pressures of O₂ and CO₂ (P_(ET)O₂, P_(ET)CO₂) against time: the pressure of each gas at the end of a breath out. The more is breathed, the lower P_(ET)CO₂ and the higher P_(ET)O₂ | P_(ET)CO₂ above 35 mmHg at rest and above 40 mmHg during exercise. P_(ET)O₂ of 90 mmHg or more at rest, rising by 20 to 30 mmHg during exercise. The threshold is the lowest point of P_(ET)O₂ before it rises for good, while P_(ET)CO₂ stays constant. | A P_(ET)CO₂ that is low at rest (below 33 mmHg), or that rises by less than 3 mmHg or falls during exercise: a mismatch, or hyperventilation. A P_(ET)CO₂ above 50 mmHg at the peak: too little ventilation. A P_(ET)O₂ that does not rise. |
| Panels 5, 8 and 9. Does breathing set the limit? The limits of ventilation |  |  |
| **5** \[1\]. V̇_(E) against time, with the work rate and the MVV | V̇_(E) follows the work rate: as a rule of thumb, 9 L/min at rest plus 9 L/min for each 25 W. It ends 15 to 20% or more below the MVV (the breathing reserve): exercise is usually not limited by breathing. | A V̇_(E) that reaches the MVV. A V̇_(E) that is high for the work rate from the start. A V̇_(E) that does not follow the work rate (a leaking mask, or a poor effort). |
| **8** \[8\]. The respiratory exchange ratio (RER, V̇CO₂ divided by V̇O₂) against time | Between 0.7 and 1.0 at rest, above 1.0 late in the test, 1.1 or more at the end with a good effort, and higher still (1.1 to 1.5) early in the recovery. | A value above 1 at rest or early in the test (hyperventilation before the test). A value below 1 at the end (a poor effort, or a limitation that ends the test early). |
| **9** \[7\]. Tidal volume (the volume of one breath) against V̇_(E), with the lines of breathing frequencies of 20 and 50 per minute | V̇_(E) rises first by deeper breaths, until the tidal volume is about 60% of the vital capacity (the most air that can be breathed out after a full breath in), and then by faster breaths, up to 50 per minute. | A tidal volume that stays low and flat, toward the 50 per minute line: fast, shallow breathing (a restrictive pattern). A tidal volume that is used up early and falls off, while the frequency cannot rise: slow, deep breathing (an obstructive pattern). |

This is the reading of Glaab and Taube
([2022](https://doi.org/10.1186/s12931-021-01895-6), their Figures 2 to
4 and Table 1). It comes from the clinic, where the plot is used to find
what limits a patient: the heart, the lungs, or neither. Their target
values are for orientation only: the authors note that no generally
accepted ones exist. Use the table to learn to read the plot, not to
diagnose.

Three things to read in the example, one from each group:

- **Panels 1 to 3.** V̇O₂ follows the work rate up to the end of the
  test, by 10.6 mL/min per watt, and the O₂ pulse rises through the
  test. In panel 3, look for the bend of the V̇CO₂ points: the threshold
  given for this test, 2000 mL/min, is 56% of the peak V̇O₂, within the
  usual 50 to 65%.
- **Panels 4, 6 and 7.** The ventilatory equivalents fall in the first
  minutes of the ramp and V̇_(E)/V̇O₂ rises first, as the table describes;
  at the threshold V̇_(E)/V̇CO₂ is 27.5. In the last minutes V̇_(E)/V̇CO₂
  rises too, P_(ET)CO₂ falls and the line of panel 6 bends upward:
  breathing now rises faster than the CO₂ output, which is the
  respiratory compensation point (see [from thresholds to training
  zones](https://fmmattioni.github.io/whippr/dev/articles/thresholds-zones.md)).
- **Panels 5, 8 and 9.** V̇_(E) ends close to the dashed MVV line (a
  breathing reserve of 14%, with an MVV that is assumed), the RER
  reaches 1.13, and the tidal volume levels off early, so that the last
  rise of V̇_(E) comes from faster breaths, up to 64 per minute.

To find the thresholds, the nine panels are too small. Use the panels
against V̇O₂ of
[`plot_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/plot_thresholds.md)
instead (see [from thresholds to training
zones](https://fmmattioni.github.io/whippr/dev/articles/thresholds-zones.md)).

## The test as a report

[`incremental_report()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_report.md)
writes the report of a ramp test in one call, as one HTML file. It holds
what statements on exercise testing ask of a report: who was tested and
how, the highest values with their predicted values, the values at the
thresholds, the slopes, and graphs of the whole test next to the numbers
([ATS/ACCP 2003](https://doi.org/10.1164/rccm.167.2.211); [Radtke et
al. 2019](https://doi.org/10.1183/16000617.0101-2018); [Glaab and Taube
2022](https://doi.org/10.1186/s12931-021-01895-6)). Give the thresholds
you found, the age, sex and height for the predicted values, and the
details of the participant for the header:

``` r

report_file <- incremental_report(
  ramp,
  file = tempfile(fileext = ".html"), # in your own work, a file you keep: "ramp-test-report.html"
  vo2_get = 2000,
  vo2_rcp = 2900,
  age = 30,
  sex = "male",
  height = 180,
  participant = list(name = "Example participant", date = "3 November 2026"),
  open = FALSE # TRUE opens the report in the browser
)
```

The file carries its figures, so it can be sent as it is and opened in
any browser. Printed, it is four pages of ISO B4 (250 × 353 mm), the
shape of A4 with more room for the figures, so they print on A4 at 84%.
Print it to PDF from the browser, or set `pdf = TRUE` (which needs the
pagedown package and Chrome). The first page holds the numbers, and the
others the figures behind them:

![](figures/report-page-1.png)![](figures/report-page-2.png)

How to read it, from the top:

- **The header and the sentence under it**: who was tested, the protocol
  (read from the data), how long the test lasted, and the peak work
  rate, heart rate and RER. The peak heart rate comes with its
  percentage of the predicted maximum, 202 − 0.72 × age, here 180
  beats/min, the line in panel 2 of the nine-panel plot. The heart rate
  reserve of
  [`incremental_indices()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_indices.md)
  uses 220 − age instead, here 190 beats/min, because it follows the
  definition used to diagnose chronotropic incompetence ([Brubaker and
  Kitzman 2011](https://doi.org/10.1161/CIRCULATIONAHA.110.940577)). The
  report uses the equation of the same study as its predicted V̇O_(2max)
  ([Jones et al. 1985](https://pubmed.ncbi.nlm.nih.gov/3923878/),
  below), which the ATS/ACCP statement lists with that study’s reference
  values. No age equation fits everyone: Brubaker and Kitzman themselves
  prefer newer equations to 220 − age.
- **The three large numbers**: the highest V̇O₂ (the highest 30-s rolling
  average), with its percentage of the predicted value and its z-score
  (explained below), and the V̇O₂ of each threshold with its percentage
  of the highest V̇O₂, its constant work rate and its heart rate. The
  report writes V̇O_(2peak) when V̇O₂ did not reach a plateau, as here,
  and V̇O_(2max) when it did (see [V̇O_(2max), averaging, plateau and
  verification](https://fmmattioni.github.io/whippr/dev/articles/vo2max.md)).
- **The zones and the indices**: the training zones as a chart and a
  table (see [from thresholds to training
  zones](https://fmmattioni.github.io/whippr/dev/articles/thresholds-zones.md)),
  and the indices of this article with their predicted values.
- **The thresholds**, on the second page: the mean response time of the
  ramp, and the constant work rates that it gives for the two thresholds
  (see [ramp response time and constant work
  rates](https://fmmattioni.github.io/whippr/dev/articles/ramp-mrt.md)),
  above the threshold panels with the thresholds you gave. Without
  thresholds, the report shows the panels in which to look for them and
  leaves the zones out.
- **The last two pages**: the indices drawn on the data, the nine-panel
  plot, and how each value was computed, with its reference.

### A report of your own, section by section

The lab’s name and logo, a note for the athlete, three zones instead of
five, no nine-panel plot: for a report of your own, build it section by
section, as in the sister package lactater.
[`cpet_start()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
analyses the test once. Each `cpet_*()` function then adds one section,
in the order you write them, and
[`cpet_save()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
writes the file.

``` r

custom_file <- cpet_start(ramp, vo2_get = 2000, vo2_rcp = 2900, age = 30, sex = "male", height = 180) |>
  cpet_header(
    name = "Example participant",
    date = "3 November 2026",
    sport = "cycling", # any detail you name is listed in the header
    tester = "AB",
    lab = "Exercise physiology lab",
    logo = "../../man/figures/logo.png" # the path to your logo, a PNG or JPEG file (here, the logo of whippr)
  ) |>
  cpet_summary() |>
  cpet_vo2max() |>
  cpet_zones(model = 3) |>
  cpet_text(
    "Notes",
    c(
      "First test of the season, after four weeks without structured training.",
      "Next test in eight weeks, with the same protocol and at the same time of day."
    )
  ) |>
  cpet_save(file = tempfile(fileext = ".html"), open = FALSE)
```

This report for the athlete leaves out the threshold panels, the
indices, the nine-panel plot and the methods, and fits on one page:

![](figures/custom-report-page-1.png)

The sections, and what each one holds:

| Section | What it holds |
|----|----|
| [`cpet_header()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md) | Who was tested and where: the name, the date, any other detail you name (`sport`, `ergometer`, `tester` …), your lab and its logo. The protocol, and the age, sex, height and body mass given to [`cpet_start()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md), are listed by themselves. |
| [`cpet_summary()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md) | The main results: the highest V̇O₂ with its predicted value, the peak work rate, heart rate and RER, and each threshold with its constant work rate and heart rate. |
| [`cpet_vo2max()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md) | The plot of the highest V̇O₂ and of the plateau. |
| [`cpet_thresholds()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md) | The thresholds with their constant work rates, and the threshold panels. `table = TRUE` lists the values in a table as well. |
| [`cpet_zones()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md) | The zones chart and table, with three or five zones (`model`). Needs both thresholds. |
| [`cpet_indices()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md) | The indices of the test with their predicted values in a table, and each index drawn on its data on the full width. `table = FALSE` or `plot = FALSE` leaves one out. |
| [`cpet_wasserman()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md) | The nine-panel plot. |
| [`cpet_methods()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md) | How each value was computed, with its reference. |
| [`cpet_text()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md) | A section of your own, such as notes or a training plan: a title, and one string per paragraph. |
| [`cpet_page_break()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md) | Starts a new page when the report is printed. |

Printing the report object (everything before
[`cpet_save()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md))
previews it in the viewer. The report is a white page whatever the style
of your plots. The help page of
[`cpet_start()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md)
has the details.

### Predicted V̇O_(2max) and the z-score

The predicted V̇O_(2max) of the report comes from Jones et al.
([1985](https://pubmed.ncbi.nlm.nih.gov/3923878/)), who tested 100
healthy adults (50 men and 50 women, aged 15 to 71) on a cycle
ergometer:

\dot{V}O\_{2max} = 0.046 \cdot \text{height} - 0.021 \cdot \text{age} -
0.62 \cdot \text{sex} - 4.31

in L/min, with the height in cm, the age in years, and sex 0 for men and
1 for women. The ATS/ACCP statement counts it among the two most widely
used sets of reference values, and the ERS statement lists it ([ATS/ACCP
2003](https://doi.org/10.1164/rccm.167.2.211); [Radtke et
al. 2019](https://doi.org/10.1183/16000617.0101-2018)).

For the assumed man of 30 years and 180 cm, the prediction is 3.34
L/min. The test reached 3.54 L/min, 106% of the prediction.

A percentage hides how far from normal a value is, because adults of the
same age and height differ. The **z-score** says it in a fairer unit:
the distance from the prediction divided by the scatter of healthy
adults around it. The scatter of the equation of Jones et al. (its
standard error of the estimate) is 0.458 L/min, so here

z = \frac{3.54 - 3.34}{0.458} = 0.4

A z-score of 0 is exactly the prediction; −1 is one standard error below
it. About 95% of healthy adults lie between −1.96 and +1.96. Takken et
al. ([2019](https://doi.org/10.1080/14779072.2019.1627874)) advise to
abandon the common lower limit of 80% of the predicted value, and to use
z-scores with limits of −1.96 and +1.96 instead.

The prediction describes healthy adults from one Canadian university and
its town, tested in the early 1980s. A trained athlete will lie far
above it, and that says nothing about health. For athletes, compare with
athletes, or with the same athlete over time: see [comparing two
tests](https://fmmattioni.github.io/whippr/dev/articles/comparing-tests.md).

## Cycling efficiency

How much of the energy a cyclist spends ends up as work on the pedals?
[`cycling_efficiency()`](https://fmmattioni.github.io/whippr/dev/reference/cycling_efficiency.md)
averages the last minute of each step of a step test, takes the energy
expenditure from the gas exchange
([`substrate_oxidation()`](https://fmmattioni.github.io/whippr/dev/reference/substrate_oxidation.md)),
and gives:

- **gross efficiency**: the work rate divided by the energy expenditure,
  for each step. Ettema and Lorås
  ([2009](https://doi.org/10.1007/s00421-009-1008-7)) consider it the
  most relevant expression of efficiency;
- **delta efficiency**: the inverse of the slope of the energy
  expenditure against the work rate, across the steps ([Moseley and
  Jeukendrup 2001](https://doi.org/10.1097/00005768-200104000-00017)).

Steps with an RER above 1 are marked as not valid, and left out of the
delta efficiency: from there, energy that the gas exchange does not
measure takes part ([Moseley and Jeukendrup
2001](https://doi.org/10.1097/00005768-200104000-00017)).

``` r

step <- read_data(system.file("step_cortex.xlsx", package = "whippr")) |>
  incremental_normalize(
    incremental_type = "step",
    baseline_length = 120,
    work_rate_magic = TRUE,
    baseline_intensity = 0,
    step_start = 50,
    step_increase = 25,
    step_length = 180
  )

efficiency <- cycling_efficiency(step, vo2_column = "V'O2 (STPD)", vco2_column = "V'CO2", verbose = FALSE)

efficiency |>
  gt() |>
  fmt_number(columns = vo2, decimals = 2) |>
  fmt_number(columns = rer, decimals = 3) |>
  fmt_number(columns = energy_expenditure, decimals = 0) |>
  fmt_number(columns = gross_efficiency, decimals = 1) |>
  cols_label(
    step = "Step", work_rate = "Work rate (W)", vo2 = "VO2 (L/min)", rer = "RER",
    energy_expenditure = "Energy expenditure (W)", gross_efficiency = "Gross efficiency (%)",
    valid = "Valid"
  ) |>
  gt_whippr()
```

| Step | Work rate (W) | VO2 (L/min) | RER | Energy expenditure (W) | Gross efficiency (%) | Valid |
|----|----|----|----|----|----|----|
| 1 | 50 | 1.13 | 0.997 | 396 | 12.6 | TRUE |
| 2 | 75 | 1.30 | 0.997 | 455 | 16.5 | TRUE |
| 3 | 100 | 1.56 | 0.869 | 539 | 18.6 | TRUE |
| 4 | 125 | 1.78 | 0.989 | 621 | 20.1 | TRUE |
| 5 | 150 | 2.03 | 1.004 | 712 | 21.1 | FALSE |
| 6 | 175 | 2.26 | 1.032 | 791 | 22.1 | FALSE |
| 7 | 200 | 2.50 | 1.073 | 873 | 22.9 | FALSE |
| 8 | 225 | 2.61 | 1.111 | 912 | 24.7 | FALSE |
| 9 | 250 | 2.87 | 1.170 | 1,005 | 24.9 | FALSE |

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the result:

``` r

autoplot(efficiency)
```

![](test-indices_files/figure-html/efficiency-plot-1.png)![](test-indices_files/figure-html/night-efficiency-plot-1.png)

How to read it:

- **Each circle is one step**: the energy spent each second (W) against
  the work done on the pedals each second (W). If all the energy became
  work, both would be equal. They are far from it: at 125 W, only 20.1%
  of the energy spent becomes work on the pedals.
- **The number beside a circle is the gross efficiency of that step.**
  It rises from 12.6% at 50 W to 20.1% at 125 W. Gross efficiency
  depends strongly on the work rate, mainly because the energy spent at
  a work rate of zero weighs less and less as the work rate rises
  ([Ettema and Lorås 2009](https://doi.org/10.1007/s00421-009-1008-7)).
  Compare it at the same work rate.
- **The green line is fitted to the valid steps, and its slope gives the
  delta efficiency**: one more watt on the pedals costs 1 / 0.330 = 3.0
  more watts of energy, a delta efficiency of 33.0%.
- **The red circles are the steps with an RER above 1.** They are left
  out of the line, and their gross efficiency is not to be trusted:
  above an RER of 1, the gas exchange no longer measures the energy
  spent. Their energy expenditure can even be impossible: step 9 shows
  1,005 W at a V̇O₂ of 2.87 L/min, about 21 kJ per litre of oxygen, where
  a litre gives about 21 kJ at most. The reason is in the calculation:
  fat oxidation is set to zero, and carbohydrate is computed from a V̇CO₂
  that also holds the CO₂ released when bicarbonate buffers hydrogen
  ions.

In 17 men tested three times, gross efficiency was 19.8% (SD 0.6) and
delta efficiency 25.8% (SD 1.5), and they varied from test to test by
4.2% and 6.7% ([Moseley and Jeukendrup
2001](https://doi.org/10.1097/00005768-200104000-00017)). In the example
only 4 steps are valid, because the RER is close to 1 from the first
step, and the delta efficiency rests on them alone; with so few steps it
can land far from the values above. Look at the RER of each step before
you report either number.

## Running economy

[`running_economy()`](https://fmmattioni.github.io/whippr/dev/reference/running_economy.md)
does the same for a treadmill step test. Give the speeds in km/h as the
work rates of
[`incremental_normalize()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_normalize.md),
and the body mass. It gives:

- **oxygen cost**: V̇O₂ per kilogram and per kilometre, in mL/kg/km;
- **energy cost**: the energy expenditure per kilogram and per
  kilometre, in kcal/kg/km ([Fletcher et
  al. 2009](https://doi.org/10.1152/japplphysiol.00307.2009)).

The energy cost is the one to use. As running gets faster, more
carbohydrate and less fat is burnt, and a litre of oxygen yields more
energy. In 172 endurance-trained athletes the energy cost rose by 3.7%
across four speeds, while the oxygen cost did not change; the typical
error of either (how much a value varies from one test to the next when
nothing changed) was about 3% ([Shaw et
al. 2014](https://doi.org/10.1249/MSS.0000000000000311)).

The example files hold no running test, so here is a simulated one: a
runner of 65 kg with an oxygen cost of 200 mL/kg/km at every speed,
3-minute steps from 9 km/h, 1 km/h faster each time, and an RER that
rises with speed.
([`simulate_vo2()`](https://fmmattioni.github.io/whippr/dev/reference/simulate_vo2.md)
simulates cycling, so this test is built by hand.)

``` r

set.seed(4)
breaths <- tibble(t = cumsum(c(0, pmax(rnorm(1200, 2, 0.3), 0.8)))) |>
  filter(t <= 120 + 6 * 180) |>
  mutate(
    speed = if_else(t < 120, 0, 9 + floor((t - 120) / 180)), # km/h
    level = if_else(speed == 0, 0.35, 200 * 65 * speed / 60 / 1000), # the steady VO2, in L/min
    rer = if_else(speed == 0, 0.82, 0.84 + 0.025 * (speed - 9))
  )

## VO2 moves towards the level of each step with a time constant of 25 s: from one breath to the next, it covers
## the share 1 - exp(-time between the breaths / 25) of the distance left
approach <- function(previous, level, gap) level + (previous - level) * exp(-gap / 25)
jitter <- function(x) x * (1 + rnorm(length(x), 0, 0.02)) # 2% breath-to-breath noise

## read_data() reads files, so the breaths are written to a temporary file first
path <- tempfile(fileext = ".csv")
breaths |>
  mutate(vo2 = unlist(accumulate2(level[-1], diff(t), approach, .init = first(level)))) |>
  mutate(t = round(t, 1), VO2 = round(jitter(vo2), 3), VCO2 = round(jitter(vo2 * rer), 3)) |>
  select(t, VO2, VCO2) |>
  write_csv(path)

run <- read_data(path) |>
  incremental_normalize(
    incremental_type = "step",
    baseline_length = 120,
    work_rate_magic = TRUE,
    baseline_intensity = 0,
    step_start = 9,
    step_increase = 1,
    step_length = 180
  )

economy <- running_economy(run, body_mass = 65)

economy |>
  gt() |>
  fmt_number(columns = c(vo2, rer), decimals = 2) |>
  fmt_number(columns = oxygen_cost, decimals = 0) |>
  fmt_number(columns = energy_cost, decimals = 3) |>
  cols_label(
    step = "Step", speed = "Speed (km/h)", vo2 = "VO2 (L/min)", rer = "RER",
    oxygen_cost = "O2 cost (mL/kg/km)", energy_cost = "Energy cost (kcal/kg/km)", valid = "Valid"
  ) |>
  gt_whippr()
```

| Step | Speed (km/h) | VO2 (L/min) | RER | O2 cost (mL/kg/km) | Energy cost (kcal/kg/km) | Valid |
|----|----|----|----|----|----|----|
| 1 | 9 | 1.95 | 0.84 | 200 | 0.987 | TRUE |
| 2 | 10 | 2.15 | 0.87 | 199 | 0.983 | TRUE |
| 3 | 11 | 2.39 | 0.89 | 200 | 0.993 | TRUE |
| 4 | 12 | 2.60 | 0.92 | 200 | 0.996 | TRUE |
| 5 | 13 | 2.83 | 0.94 | 201 | 1.001 | TRUE |
| 6 | 14 | 3.03 | 0.97 | 200 | 1.000 | TRUE |

``` r

autoplot(economy)
```

![](test-indices_files/figure-html/economy-plot-1.png)![](test-indices_files/figure-html/night-economy-plot-1.png)

How to read it: each circle is one step, with its value above it. The
upper panel is the energy cost, the measure to use; the lower panel is
the oxygen cost. A flat line means that each kilometre costs the same at
every speed. Here the oxygen cost stays between 199 and 201 mL/kg/km, as
it was simulated, and the energy cost rises by 1.4% from the slowest to
the fastest step, because the RER rises. Mind the axes: each panel is
zoomed in on its own values, so a small difference looks large.
Differences below the typical error of about 3% ([Shaw et
al. 2014](https://doi.org/10.1249/MSS.0000000000000311)) are not worth
reading into. A step with an RER above 1 would be drawn in red, as in
the plot of cycling efficiency.

## Reference values for V̇O_(2max)

Is a V̇O_(2max) high or low?
[`vo2max_percentile()`](https://fmmattioni.github.io/whippr/dev/reference/vo2max_percentile.md)
places it among adults of the same sex and age group in the FRIEND
registry: 22,379 tests of apparently healthy adults in 34 laboratories
in the United States, on a treadmill or a cycle ergometer, with an RER
of at least 1.0 ([Kaminsky et
al. 2022](https://doi.org/10.1016/j.mayocp.2021.08.020)). The tables are
in `friend_reference`.

``` r

max_test <- vo2_max(
  read_data(system.file("ramp_cosmed.xlsx", package = "whippr")),
  vo2_relative_column = "VO2/Kg",
  incremental_type = "ramp",
  baseline_length = 240,
  work_rate_magic = TRUE,
  baseline_intensity = 20,
  ramp_increase = 25,
  verbose = FALSE
)

placed <- vo2max_percentile(max_test, age = 30, sex = "male", mode = "cycle")

placed |>
  gt() |>
  fmt_number(columns = c(vo2max, percentile), decimals = 1) |>
  cols_label(
    vo2max = "VO2max (mL/kg/min)", age_group = "Age group", n = "Tests in the group",
    percentile = "Percentile", position = "In words"
  ) |>
  gt_whippr()
```

| VO2max (mL/kg/min) | Age group | Tests in the group | Percentile | In words |
|----|----|----|----|----|
| 46.2 | 30-39 | 251 | 86.2 | higher than 86% of the group |

The percentile says what share of the reference group had a lower
V̇O_(2max): here 86 of every 100 men aged 30 to 39 tested on a cycle
ergometer.
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the value on the distribution of that group:

``` r

autoplot(placed)
```

![](test-indices_files/figure-html/percentile-plot-1.png)![](test-indices_files/figure-html/night-percentile-plot-1.png)

How to read it: the curve is the reference group, and the white lines
are its nine percentiles, from the 10th to the 90th, so each slice
between two lines holds a tenth of the group. The green area is the
share of the group below the test. The percentile is read between the
tabulated percentiles; below the 10th or above the 90th it is missing,
because the registry does not say how far the tails reach, and
`position` says “lower than 90% of the group” or “higher than 90% of the
group”. The curve is not a normal curve from the mean and the standard
deviation of the registry: that one would misplace the percentile by up
to 14 points, as the values of some groups are skewed. It is a normal
curve given a smooth skew ([Johnson
1949](https://doi.org/10.1093/biomet/36.1-2.149)), fitted to the nine
percentiles, within 0.4 mL/kg/min of each on the treadmill and 1.8 on
the cycle ergometer. Cycle values are lower than treadmill values, so
give the mode of the test.

These are values of the general population of one country, tested with
each laboratory’s own protocol. There is no single set of ideal
reference values: each laboratory should choose the one that best fits
the population it tests ([Takken et
al. 2019](https://doi.org/10.1080/14779072.2019.1627874)). They are not
norms for athletes.

## In short

|  | What to do | What the studies found | Evidence |
|----|----|----|----|
| V̇_(E)/V̇CO₂ slope | Whole test in patients; up to the RCP in healthy adults; from averages, not breaths. | Breaths gave a lower slope than 10 to 60-s averages. | Guideline ([Guazzi et al. 2016](https://doi.org/10.1161/CIR.0000000000000406)); single studies, n = 474 ([Sun et al. 2002](https://doi.org/10.1164/rccm.2202033)) and n = 153 ([Arena et al. 2003](https://doi.org/10.1378/chest.124.2.720)) |
| V̇_(E)/V̇CO₂ nadir | Prefer it when you need one ratio. | It equals the ratio at the threshold, needs no threshold, and varies less than the slope. | Single study, n = 474 ([Sun et al. 2002](https://doi.org/10.1164/rccm.2202033)) |
| OUES | Use it when the test was not maximal. | The first 90% of the test gave the same slope as the whole. | Single study ([Baba et al. 1996](https://doi.org/10.1016/S0735-1097(96)00412-3)) |
| Clinical cut-offs | Use them in patients only. | They were set in patients; athletes differ. | Guidelines ([Balady et al. 2010](https://doi.org/10.1161/CIR.0b013e3181e52e69); [Guazzi et al. 2016](https://doi.org/10.1161/CIR.0000000000000406)); review ([Brubaker and Kitzman 2011](https://doi.org/10.1161/CIRCULATIONAHA.110.940577)) |
| Breathing frequency | Average over 10 s or more. |  | Review ([Nicolò et al. 2017](https://doi.org/10.3389/fphys.2017.00922)) |
| Nine-panel plot | Read it in three groups: panels 1 to 3 (heart), 4, 6 and 7 (gas exchange), 5, 8 and 9 (breathing). | The target values are for orientation: no generally accepted ones exist. | Review, expert opinion ([Glaab and Taube 2022](https://doi.org/10.1186/s12931-021-01895-6)) |
| Report | Name who was tested and how; give the highest values with predicted values, the thresholds, the slopes, and graphs of the whole test. |  | Statements ([ATS/ACCP 2003](https://doi.org/10.1164/rccm.167.2.211); [Radtke et al. 2019](https://doi.org/10.1183/16000617.0101-2018)) |
| Predicted V̇O_(2max) | Report the z-score with the percentage; do not use 80% as the lower limit. | The equation rests on 100 healthy adults; z-scores beyond ±1.96 lie outside 95% of them. | Single study, n = 100 ([Jones et al. 1985](https://pubmed.ncbi.nlm.nih.gov/3923878/)); review ([Takken et al. 2019](https://doi.org/10.1080/14779072.2019.1627874)) |
| Cycling efficiency | Report gross efficiency at a stated work rate; leave out steps with an RER above 1. | Gross 19.8%, delta 25.8%; from test to test they varied by 4.2% and 6.7%. Gross efficiency rises with the work rate. | Single study, n = 17 ([Moseley and Jeukendrup 2001](https://doi.org/10.1097/00005768-200104000-00017)); review ([Ettema and Lorås 2009](https://doi.org/10.1007/s00421-009-1008-7)) |
| Running economy | Report the energy cost, not only the oxygen cost. | Energy cost rose 3.7% with speed; oxygen cost did not. | Single study, n = 172 ([Shaw et al. 2014](https://doi.org/10.1249/MSS.0000000000000311)) |
| Reference values | Choose the set that fits the population you test; FRIEND for the general population. | No single set of reference values fits every population. | Review ([Takken et al. 2019](https://doi.org/10.1080/14779072.2019.1627874)); registry, 22,379 tests ([Kaminsky et al. 2022](https://doi.org/10.1016/j.mayocp.2021.08.020)) |

## References

American Thoracic Society, American College of Chest Physicians.
ATS/ACCP statement on cardiopulmonary exercise testing. Am J Respir Crit
Care Med. 2003;167(2):211-277.
[doi:10.1164/rccm.167.2.211](https://doi.org/10.1164/rccm.167.2.211)

Arena R, Myers J, Aslam SS, Varughese EB, Peberdy MA. Technical
considerations related to the minute ventilation/carbon dioxide output
slope in patients with heart failure. Chest. 2003;124(2):720-727.
[doi:10.1378/chest.124.2.720](https://doi.org/10.1378/chest.124.2.720)

Baba R, Nagashima M, Goto M, Nagano Y, Yokota M, Tauchi N, et al. Oxygen
uptake efficiency slope: a new index of cardiorespiratory functional
reserve derived from the relation between oxygen uptake and minute
ventilation during incremental exercise. J Am Coll Cardiol.
1996;28(6):1567-1572.
[doi:10.1016/S0735-1097(96)00412-3](https://doi.org/10.1016/S0735-1097(96)00412-3)

Balady GJ, Arena R, Sietsema K, Myers J, Coke L, Fletcher GF, et
al. Clinician’s guide to cardiopulmonary exercise testing in adults: a
scientific statement from the American Heart Association. Circulation.
2010;122(2):191-225.
[doi:10.1161/CIR.0b013e3181e52e69](https://doi.org/10.1161/CIR.0b013e3181e52e69)

Brubaker PH, Kitzman DW. Chronotropic incompetence: causes,
consequences, and management. Circulation. 2011;123(9):1010-1020.
[doi:10.1161/CIRCULATIONAHA.110.940577](https://doi.org/10.1161/CIRCULATIONAHA.110.940577)

Ettema G, Lorås HW. Efficiency in cycling: a review. Eur J Appl Physiol.
2009;106(1):1-14.
[doi:10.1007/s00421-009-1008-7](https://doi.org/10.1007/s00421-009-1008-7)

Fletcher JR, Esau SP, MacIntosh BR. Economy of running: beyond the
measurement of oxygen uptake. J Appl Physiol. 2009;107(6):1918-1922.
[doi:10.1152/japplphysiol.00307.2009](https://doi.org/10.1152/japplphysiol.00307.2009)

Glaab T, Taube C. Practical guide to cardiopulmonary exercise testing in
adults. Respir Res. 2022;23(1):9.
[doi:10.1186/s12931-021-01895-6](https://doi.org/10.1186/s12931-021-01895-6)

Guazzi M, Arena R, Halle M, Piepoli MF, Myers J, Lavie CJ. 2016 focused
update: clinical recommendations for cardiopulmonary exercise testing
data assessment in specific patient populations. Circulation.
2016;133(24):e694-e711.
[doi:10.1161/CIR.0000000000000406](https://doi.org/10.1161/CIR.0000000000000406)

Jones NL, Makrides L, Hitchcock C, Chypchar T, McCartney N. Normal
standards for an incremental progressive cycle ergometer test. Am Rev
Respir Dis. 1985;131(5):700-708. [PMID
3923878](https://pubmed.ncbi.nlm.nih.gov/3923878/)

Kaminsky LA, Arena R, Myers J, Peterman JE, Bonikowske AR, Harber MP, et
al. Updated reference standards for cardiorespiratory fitness measured
with cardiopulmonary exercise testing: data from the Fitness Registry
and the Importance of Exercise National Database (FRIEND). Mayo Clin
Proc. 2022;97(2):285-293.
[doi:10.1016/j.mayocp.2021.08.020](https://doi.org/10.1016/j.mayocp.2021.08.020)

Moseley L, Jeukendrup AE. The reliability of cycling efficiency. Med Sci
Sports Exerc. 2001;33(4):621-627.
[doi:10.1097/00005768-200104000-00017](https://doi.org/10.1097/00005768-200104000-00017)

Nicolò A, Massaroni C, Passfield L. Respiratory frequency during
exercise: the neglected physiological measure. Front Physiol.
2017;8:922.
[doi:10.3389/fphys.2017.00922](https://doi.org/10.3389/fphys.2017.00922)

Radtke T, Crook S, Kaltsakas G, Louvaris Z, Berton D, Urquhart DS, et
al. ERS statement on standardisation of cardiopulmonary exercise testing
in chronic lung diseases. Eur Respir Rev. 2019;28(154):180101.
[doi:10.1183/16000617.0101-2018](https://doi.org/10.1183/16000617.0101-2018)

Shaw AJ, Ingham SA, Folland JP. The valid measurement of running economy
in runners. Med Sci Sports Exerc. 2014;46(10):1968-1973.
[doi:10.1249/MSS.0000000000000311](https://doi.org/10.1249/MSS.0000000000000311)

Sun XG, Hansen JE, Garatachea N, Storer TW, Wasserman K. Ventilatory
efficiency during exercise in healthy subjects. Am J Respir Crit Care
Med. 2002;166(11):1443-1448.
[doi:10.1164/rccm.2202033](https://doi.org/10.1164/rccm.2202033)

Takken T, Mylius CF, Paap D, Broeders W, Hulzebos HJ, Van Brussel M, et
al. Reference values for cardiopulmonary exercise testing in healthy
subjects - an updated systematic review. Expert Rev Cardiovasc Ther.
2019;17(6):413-426.
[doi:10.1080/14779072.2019.1627874](https://doi.org/10.1080/14779072.2019.1627874)
