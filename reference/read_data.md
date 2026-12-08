# Read data from a metabolic cart

It reads the file exported from a metabolic cart, whatever the device.
The data table is found from the contents of the file, so there is no
need to say which metabolic cart was used.

## Usage

``` r
read_data(path, sheet = NULL, time_column = NULL, work_rate_column = NULL)
```

## Arguments

- path:

  Path to the file. Excel files (`.xlsx`, `.xls`) and text files (comma,
  semicolon, tab or other delimiter) are supported, whatever the file
  extension.

- sheet:

  For Excel files with more than one sheet, the name or number of the
  sheet to read. Default (`NULL`) uses the sheet that holds the largest
  data table.

- time_column:

  The name (quoted) of the time column. Default (`NULL`) finds it: a
  column named as a time column (in English, German, French, Italian,
  Portuguese, Spanish, Dutch or Scandinavian languages) or written as a
  clock (`mm:ss`, `hh:mm:ss`), whose values rise through the test. When
  no column is named or written as a time, the first column whose values
  rise through the test is taken, and the read report says so.

- work_rate_column:

  The name (quoted) of the work rate column, if you would like it to be
  renamed to `work_rate`. Default (`NULL`) keeps the name as it is in
  the file.

## Value

a [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)

## Details

The time column comes first and is given in seconds. The other columns
keep the names they have in the file. Columns with numbers are numeric:
text that stands for a missing value (such as `-` or `n/a`) becomes
`NA`, and a number written with a sign in front (such as `>.39`) is read
as the number.

What was found in the file besides the data is kept as attributes:

- `metadata`: participant, environment and test information (for example
  age, height, weight, temperature, pressure, humidity), as written in
  the file. When the temperature, pressure or humidity of the room are
  only given as a column of the table, the median of the column is used.

- `units`: the unit of each column, when the file has them.

- `events`: the events of the test, with their time in seconds. These
  are rows of the table that only hold a time and a label (a marker),
  and events listed below the table.

- `read_report`: what was done to read the file (sheet, time format,
  rows left out, values that could not be read as numbers).

## Examples

``` r
path_example <- system.file("example_cosmed.xlsx", package = "whippr")

df <- read_data(path = path_example)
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

attr(df, "metadata")
#>         field value unit       label
#> 1 temperature    21   °C  Env. Temp.
#> 2    pressure   666 mmHg Env. Press.
```
