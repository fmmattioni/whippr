# Reading any metabolic cart file

Every metabolic cart exports its data in its own way. Some write Excel
files, others text files. Some put the details of the participant above
the table, others do not. Some write the time as a clock (`01:35`),
others in seconds or in minutes. Some put the units in a row of their
own, others inside the column names.
[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
reads them all with one function, and you do not have to say which
device wrote the file.

This article explains how
[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
finds the data and the time in a file, what it keeps besides the data,
and how to check that a file was read well. It ends with the first step
of most analyses: putting the breaths on a time base of one value per
second.

``` r

library(whippr)
library(dplyr)
library(tidyr)
library(ggplot2)

## the colours of the whippr plots, for the figures of this article
colours <- whippr_colours()
```

## Read a file

Give
[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
the path to the file:

``` r

path_example <- system.file("example_cosmed.xlsx", package = "whippr")
df <- read_data(path_example)
df
#> # Data status: raw data
#> # Time column: t
#> # Metadata: temperature 21 °C, pressure 666 mmHg
#> # A tibble: 754 × 118
#>        t    Rf    VT    VE   VO2  VCO2 O2exp CO2exp `VE/VO2` `VE/VCO2` `VO2/Kg`
#>    <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>  <dbl>    <dbl>     <dbl>    <dbl>
#>  1     2  8.08 1.19   9.60  380.  301.  185.   52.9     25.3      31.9     4.58
#>  2     4 23.2  0.915 21.2   864.  665.  141.   40.8     24.5      31.9    10.4 
#>  3     8 15.6  2.11  32.9  1317. 1075.  325.   97.2     25.0      30.6    15.9 
#>  4    11 20.6  1.18  24.4   894.  714.  188.   49.2     27.3      34.1    10.8 
#>  5    14 23.3  0.947 22.1   822.  647.  150.   39.4     26.9      34.1     9.90
#>  6    18 14.7  2.28  33.6  1347. 1126.  351.  108.      24.9      29.8    16.2 
#>  7    23 11.2  2.32  26.1   980.  848.  364.  107.      26.6      30.7    11.8 
#>  8    28 13.2  2.18  28.8  1147.  981.  336.  105.      25.2      29.4    13.8 
#>  9    31 17.7  1.51  26.7  1048.  860.  234.   68.8     25.5      31.0    12.6 
#> 10    35 14.2  1.68  23.8   973.  794.  257.   79.3     24.5      30.0    11.7 
#> # ℹ 744 more rows
#> # ℹ 107 more variables: R <dbl>, FeO2 <dbl>, FeCO2 <dbl>, HR <dbl>,
#> #   `VO2/HR` <dbl>, Load1 <dbl>, Load2 <dbl>, Load3 <dbl>, Phase <dbl>,
#> #   FetO2 <dbl>, FetCO2 <dbl>, FiO2 <dbl>, FiCO2 <dbl>, Ti <dbl>, Te <dbl>,
#> #   Ttot <dbl>, `Ti/Ttot` <dbl>, IV <dbl>, PetO2 <dbl>, PetCO2 <dbl>,
#> #   `P(a-et)CO2` <dbl>, SpO2 <dbl>, `VD(phys)` <dbl>, `VD/VT` <dbl>,
#> #   `Env. Temp.` <dbl>, `Analyz. Temp.` <dbl>, `Analyz. Press.` <dbl>, …
```

The result is a table with one row per breath. The lines at the top say
that the data are raw (as they came out of the file), which column holds
the time, and what the file says about the room: here the temperature
and the barometric pressure. The time always comes first, in seconds.
The other columns keep the names they have in the file.

## How the table is found

[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
has no separate reader for each device. Instead, it reads the file as a
grid of cells, like a spreadsheet, and applies the same rules to every
file:

1.  **The format** is taken from the first bytes of the file, not from
    its extension: a `.txt` file that is really an Excel file is read as
    Excel. In a text file, the delimiter is the first of tab, semicolon,
    comma, `!` and `|` that splits at least half of the lines into the
    same number of fields. A delimiter inside quotes is part of the
    text.
2.  **Each cell** is a number (with a decimal point or a decimal comma),
    a clock time such as `01:35`, text, or empty. Commas between
    thousands (`1,234`) are read as such when the column also has
    numbers of 100 or more written without one, and a note in the read
    report says so.
3.  **The table** is the largest block of rows that hold mostly numbers
    and that has a time column.
4.  **The header** is the rows of text right above the table: the column
    names, and the units when there is a row of them.
5.  **Pages** of the same test (tables with the same rows and the same
    first column) are put side by side.

These rules were checked against exports from COSMED (Omnia and K5),
CORTEX MetaSoft, Parvo Medics, Vyntus, Geratherm, nSpire, CardioCoach,
PNOE, Medisoft and Minato, in Excel and in text files.

To see the rules at work, we write a made-up export in the style of some
devices. It has the details of the participant at the top, a row of
units under the names, the time as a clock, decimal commas, a missing
heart rate written as `-`, a marker row in the middle of the table, and
a list of events under the table.

``` r

set.seed(11)

## 40 breaths, 2 to 4 s apart
breaths <- tibble(seconds = round(cumsum(runif(40, 2, 4)))) |>
  mutate(
    Time = sprintf("%02d:%02d", seconds %/% 60, seconds %% 60), # a clock, mm:ss
    VO2 = round(rnorm(n(), 1200, 80)),
    VCO2 = round(VO2 * 0.85 + rnorm(n(), 0, 30)),
    `VO2/kg` = format(round(VO2 / 75, 1), decimal.mark = ","), # a decimal comma
    HR = if_else(row_number() == 7, "-", as.character(round(rnorm(n(), 110, 2)))), # one heart rate missing
    Load = rep(c(20, 100), each = 20)
  )

## one line of text per breath, with the cells separated by semicolons
table_lines <- breaths |>
  unite("line", Time, VO2, VCO2, `VO2/kg`, HR, Load, sep = ";") |>
  pull(line)

export <- c(
  "Test export",
  "Age:;34;years",
  "Weight:;75,0;kg",
  "Height:;181;cm",
  "Barometric pressure:;1013;hPa",
  "",
  "Time;VO2;VCO2;VO2/kg;HR;Load",
  "mm:ss;ml/min;ml/min;ml/min/kg;bpm;W",
  table_lines[1:20],
  paste(breaths$Time[20], "Start of exercise", sep = ";"), # a marker: a time and a label, no data
  table_lines[21:40],
  "",
  "Events",
  paste(breaths$Time[30], "Ramp started", sep = ";")
)

path_export <- tempfile(fileext = ".txt")
writeLines(export, path_export)
```

The first lines of the file look like this:

``` r

writeLines(head(export, 12))
#> Test export
#> Age:;34;years
#> Weight:;75,0;kg
#> Height:;181;cm
#> Barometric pressure:;1013;hPa
#> 
#> Time;VO2;VCO2;VO2/kg;HR;Load
#> mm:ss;ml/min;ml/min;ml/min/kg;bpm;W
#> 00:03;1145;948;15,3;109;20
#> 00:05;1199;1089;16,0;110;20
#> 00:08;1165;987;15,5;111;20
#> 00:10;1228;985;16,4;110;20
```

Here is the whole file, cell by cell, as
[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
sees it. Each rectangle is a cell, coloured by what it holds. The table
is the long block of rows full of numbers; what lies around it is the
header, the metadata and the events.

![](reading-files_files/figure-html/grid-1.png)![](reading-files_files/figure-html/night-grid-1.png)

Now read it:

``` r

test <- read_data(path_export)
test
#> # Data status: raw data
#> # Time column: Time
#> # Metadata: age 34 years, weight 75,0 kg, height 181 cm, pressure 1013 hPa
#> # A tibble: 40 × 6
#>     Time   VO2  VCO2 `VO2/kg`    HR  Load
#>    <dbl> <dbl> <dbl>    <dbl> <dbl> <dbl>
#>  1     3  1145   948     15.3   109    20
#>  2     5  1199  1089     16     110    20
#>  3     8  1165   987     15.5   111    20
#>  4    10  1228   985     16.4   110    20
#>  5    12  1206  1041     16.1   106    20
#>  6    16  1201  1072     16     111    20
#>  7    18  1185   984     15.8    NA    20
#>  8    20  1139   936     15.2   108    20
#>  9    24  1182   986     15.8   113    20
#> 10    26  1121   975     14.9   112    20
#> # ℹ 30 more rows
```

The table was found below the details of the participant. The clock
became seconds, the decimal commas became numbers, and the `-` became
`NA` (a missing value). The marker row is not a breath: a row that holds
a time and a label but no data is an event.

## How the time is found

Every analysis needs the time, so
[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
finds it first. It takes the column that passes two tests.

**It looks like a time.** Its name is a word for time, in one of several
languages: `t`, `Time`, `Zeit` (German), `Temps` (French), `Tempo`
(Italian and Portuguese), `Tiempo` (Spanish), `Tijd` (Dutch) or `Tid`
(Danish, Norwegian and Swedish). Names such as `t (s)`, `Time (min)` or
`Exercise time` count too. Or most of its values (more than 6 in 10) are
written as a clock, such as `01:35` or `00:01:35`.

**Its values rise through the test.** Time only goes forward. So from
one row to the next, the value must go up (in at least 9 rows in 10) and
almost never go down (in fewer than 2 rows in 100). Some devices restart
the time at each phase of the test (rest, warm-up, exercise). Such a
time still passes the test: each restart (a drop to less than half of
the time before it, by more than 20 s) is added to the time before it,
so that the time of the breaths and of the events runs through the whole
test, and a note in the read report says so.

When a file has several columns that pass both tests, the one that
restarts the fewest times (ideally never) is taken. The others are also
given in seconds.

When no column passes both tests,
[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
takes the first column whose values rise through the test, and says so
in the read report. When no column is named as a time and none rises,
the first column is taken only if its values never go down; otherwise
[`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md)
stops and asks for `time_column`. Here is a file whose time column has a
name that is not on the list:

``` r

set.seed(3)
lab_file <- tibble(
  Elapsed = round(cumsum(runif(30, 2, 4)), 1), # the time, in seconds
  VO2 = round(rnorm(30, 1200, 80)),
  VCO2 = round(rnorm(30, 1000, 70))
)
path_lab <- tempfile(fileext = ".csv")
write.csv(lab_file, path_lab, row.names = FALSE)

lab <- read_data(path_lab)
attr(lab, "time_column")
#> [1] "Elapsed"
attr(lab, "read_report")$notes
#> [1] "No column named as a time column rises through the test: `Elapsed` was taken as the time because its values do. Give `time_column` if it is not the time."
```

`Elapsed` was taken because its values rise, and `VO2` and `VCO2` do
not. If the guess is wrong, or to make it explicit, give the name of the
time column:

``` r

lab <- read_data(path_lab, time_column = "Elapsed")
```

### From the time in the file to seconds

Once the time column is found, it is turned into seconds:

- A time written as a **clock** (`mm:ss` or `hh:mm:ss`) is read as a
  clock, whatever the unit row says.
- A number is read from its **unit and its size**:
  - Excel stores a time as a fraction of a day, so a column whose values
    all stay below 0.5 (half a day) is read as such.
  - A unit of minutes (`min`, `mins`, `minutes`, or `(min` in the column
    name) gives minutes, and a unit of milliseconds (`ms`) gives
    milliseconds.
  - Some files label the time `min:sec` but store it in Excel as hours
    and minutes: 1 min 30 s is stored as 1 h 30 min. So a `min:sec`
    column whose values are small numbers with decimals (below 5) is
    read back as minutes and seconds.
  - A column with no unit, whose values have decimals, step by 0.5 or
    less and stay below 180, is taken as minutes.
  - Anything else is taken as seconds.

`read_report$time` says which reading was used. For the made-up export:

``` r

attr(test, "read_report")$time
#> [1] "clock"
```

## What is kept besides the data

What the file says outside the table is kept as **attributes** of the
result: extra information that travels with the table.
[`attr()`](https://rdrr.io/r/base/attr.html) gets each one.

`units` holds the unit of each column, as written in the file, without
the parentheses or brackets around it:

``` r

attr(test, "units")
#>        Time         VO2        VCO2      VO2/kg          HR        Load 
#>         "s"    "ml/min"    "ml/min" "ml/min/kg"       "bpm"         "W"
```

`metadata` holds the details of the participant, the room and the test
that were found next to a known label, in several languages. The values
are kept as they are written, with their unit: nothing is converted. The
line `Metadata` at the top of the printed table shows up to six of them.

``` r

attr(test, "metadata")
#>      field value  unit                label
#> 1      age    34 years                 Age:
#> 2   weight  75,0    kg              Weight:
#> 3   height   181    cm              Height:
#> 4 pressure  1013   hPa Barometric pressure:
```

When the file gives the room temperature, pressure or humidity only as a
column of the table, the median of the column is taken. The COSMED
example has no details of the participant, but its table has those
columns:

``` r

attr(df, "metadata")
#>         field value unit       label
#> 1 temperature    21   °C  Env. Temp.
#> 2    pressure   666 mmHg Env. Press.
```

`events` holds the events of the test, with their time in seconds: the
marker rows of the table, and the list of events under it.

``` r

attr(test, "events")
#>   time             label
#> 1   57 Start of exercise
#> 2   83      Ramp started
```

`read_report` says how the file was read: the sheet, the rows of the
header, the first row of data, how the time was written, and notes on
anything that was changed (rows left out, values that could not be read
as numbers, a time that restarted and was made cumulative).

``` r

attr(test, "read_report")
#> $sheet
#> [1] "text"
#> 
#> $header_rows
#> [1] 7 8
#> 
#> $first_row
#> [1] 9
#> 
#> $time
#> [1] "clock"
#> 
#> $notes
#> character(0)
```

## Arguments for the files that need them

Most files need only the path. Three arguments cover the rest:

- `sheet`: an Excel file with several sheets is read from the sheet with
  the largest table. Give the name or number of another sheet to read it
  instead. A note in `read_report` says when other sheets also hold
  tables.
- `time_column`: the name of the time column, when the file has several
  and you want another one, or when the guess is wrong.
- `work_rate_column`: the name of the work rate column, to rename it to
  `work_rate`.

``` r

read_data(path_export, work_rate_column = "Load") |>
  names()
#> [1] "Time"      "VO2"       "VCO2"      "VO2/kg"    "HR"        "work_rate"
```

## Check what was read

The reader cannot know what you expect, so look at the result before you
analyse it. Four quick checks:

- **The first and last time, and the time between breaths.** The last
  time should match the length of the test, and a breath should come
  every few seconds.
- **The units of V̇O₂.** Devices export V̇O₂ in mL/min or in L/min, and
  the analyses keep the unit of the file.
- **The notes of `read_report`.** An empty result (`character(0)`) means
  that nothing was changed.
- **A plot of V̇O₂ against time.** It shows at a glance whether the test
  looks like the protocol.

``` r

df |>
  summarise(first = min(t), last = max(t), between_breaths = median(diff(t)))
#> # A tibble: 1 × 3
#>   first  last between_breaths
#>   <dbl> <dbl>           <dbl>
#> 1     2  2160               3

attr(df, "units")["VO2"]
#>      VO2 
#> "ml/min"
attr(df, "read_report")$notes
#> character(0)
```

``` r

ggplot(df, aes(t, VO2)) +
  geom_point(colour = colours[["curve"]], size = 0.9) +
  labs(
    title = "The example file, breath by breath",
    subtitle = "Three transitions from 20 W to a moderate work rate",
    x = "Time (s)", y = gas_label("VO2 (mL/min)")
  ) +
  theme_whippr()
```

![](reading-files_files/figure-html/read-plot-1.png)![](reading-files_files/figure-html/night-read-plot-1.png)

The three bouts of exercise are there, 6 minutes each, as the protocol
says. The CORTEX example of the package gives V̇O₂ in L/min, under
another name:

``` r

step <- read_data(system.file("step_cortex.xlsx", package = "whippr"))
attr(step, "units")[c("V'O2 (STPD)", "V'CO2")]
#> V'O2 (STPD)       V'CO2 
#>     "l/min"     "l/min"
```

## When a file is not read well

If a file is not read, or not read well, please [open an
issue](https://github.com/fmmattioni/whippr/issues) and attach an
example file. Remove the participant’s details first: the name, the
birth date and any ID. Replace them with made-up values rather than
deleting the rows, so that the layout of the file stays the same.

## From breaths to seconds

Breaths come at uneven times: one after 2.5 s, the next after 3.8 s.
Many analyses need the data on a regular time base instead, for example
to average several repeats of the same test second by second.
[`interpolate()`](https://fmmattioni.github.io/whippr/dev/reference/interpolate.md)
gives a value at every whole second, on the straight line between the
breath before and the breath after it. The breaths flagged as outliers
by
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
or
[`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md)
are left out first, here and in
[`perform_average()`](https://fmmattioni.github.io/whippr/dev/reference/perform_average.md):

``` r

seconds_data <- interpolate(df)
seconds_data |>
  select(t, VO2)
#> # Data status: interpolated data
#> # Time column: t
#> # Metadata: temperature 21 °C, pressure 666 mmHg
#> # A tibble: 2,159 × 2
#>        t   VO2
#>    <dbl> <dbl>
#>  1     2  380.
#>  2     3  622.
#>  3     4  864.
#>  4     5  978.
#>  5     6 1091.
#>  6     7 1204.
#>  7     8 1317.
#>  8     9 1176.
#>  9    10 1035.
#> 10    11  894.
#> # ℹ 2,149 more rows
```

The figure shows half a minute of the example file. The interpolated
values (small dots) lie on the straight lines that join the breaths
(large dots).

![](reading-files_files/figure-html/interpolation-1.png)![](reading-files_files/figure-html/night-interpolation-1.png)

[`perform_average()`](https://fmmattioni.github.io/whippr/dev/reference/perform_average.md)
then averages the data in one of three ways:

- `type = "bin"`: the mean of each block of `bins` seconds. Each bin is
  placed at the mean time of its data.
- `type = "rolling"`: the mean of every run of `rolling_window` rows,
  moved one row at a time. On interpolated data a row is a second; on
  breaths the window counts breaths, and a warning says so.
- `type = "ensemble"`: the mean of the rows that have the same time. It
  is meant for transitions that were aligned to their onsets, as
  [`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
  does.

``` r

bins <- perform_average(seconds_data, type = "bin", bins = 30)
rolling <- perform_average(seconds_data, type = "rolling", rolling_window = 30)
```

The 30-s bins give one value every 30 s. The 30-s rolling average gives
one value every second, each the mean of the 30 s around it, so it draws
a smooth line.

``` r

first_transition <- function(data) filter(data, between(t, 240, 720))

ggplot(first_transition(df), aes(t, VO2)) +
  geom_point(colour = colours[["muted"]], size = 0.9) +
  geom_line(data = first_transition(rolling), colour = colours[["second"]], linewidth = 0.7) +
  geom_point(data = first_transition(bins), colour = colours[["curve"]], size = 2.6) +
  annotate("text", x = 710, y = 2650, label = "30-s rolling", colour = colours[["second"]], hjust = 1, size = 3.4) +
  annotate("text", x = 710, y = 3500, label = "30-s bins", colour = colours[["curve"]], hjust = 1, size = 3.4) +
  labs(
    title = "Breaths, 30-s bins and a 30-s rolling average",
    subtitle = "The first transition of the example file; the breaths in grey",
    x = "Time (s)", y = gas_label("VO2 (mL/min)")
  ) +
  theme_whippr()
```

![](reading-files_files/figure-html/averages-1.png)![](reading-files_files/figure-html/night-averages-1.png)

Which average to use depends on the analysis. For V̇O₂ kinetics, the
breaths of the repeated transitions are interpolated, aligned to their
onset and averaged together, as in Lamarra et al.
([1987](https://doi.org/10.1152/jappl.1987.62.5.2003)). Interpolation is
needed to put breaths that came at different times in each transition on
the same time base (Benson et al.
[2017](https://doi.org/10.1152/japplphysiol.00988.2016)).
[`vo2_kinetics()`](https://fmmattioni.github.io/whippr/dev/reference/vo2_kinetics.md)
does this for you: see [moderate
exercise](https://fmmattioni.github.io/whippr/dev/articles/kinetics-moderate.md).
For V̇O_(2max) the choice of the average changes the result: see
[V̇O_(2max)](https://fmmattioni.github.io/whippr/dev/articles/vo2max.md).

## In short

| Question | What [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md) does | What you can do |
|----|----|----|
| Which device wrote the file? | It does not need to know: it finds the table from the cells of the file. | Nothing. |
| Which column is the time? | A column named as a time or written as a clock, whose values rise through the test; failing that, the first column whose values rise. | Give `time_column` if the guess is wrong. |
| In which unit is the time? | A clock is read as a clock; a number from its unit and its size. All times are given in seconds. | Check `read_report$time`. |
| What else does the file say? | The units, the metadata, the events and how the file was read are kept as attributes. | Read them with [`attr()`](https://rdrr.io/r/base/attr.html). |
| Was the file read well? | Every change is written in the notes of `read_report`. | Check the times, the units, the notes and a plot. |

## References

Benson AP, Bowen TS, Ferguson C, Murgatroyd SR, Rossiter HB. Data
collection, handling, and fitting strategies to optimize accuracy and
precision of oxygen uptake kinetics estimation from breath-by-breath
measurements. J Appl Physiol. 2017;123(1):227-242.
[doi:10.1152/japplphysiol.00988.2016](https://doi.org/10.1152/japplphysiol.00988.2016)

Lamarra N, Whipp BJ, Ward SA, Wasserman K. Effect of interbreath
fluctuations on characterizing exercise gas exchange kinetics. J Appl
Physiol. 1987;62(5):2003-2012.
[doi:10.1152/jappl.1987.62.5.2003](https://doi.org/10.1152/jappl.1987.62.5.2003)
