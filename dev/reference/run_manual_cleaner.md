# Manual data cleaner

It opens a window with the data, where breaths can be marked as outliers
by hand: drag over the breaths and press **Exclude**. Breaths already
flagged by
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
are shown as excluded, and can be brought back with **Include**.

## Usage

``` r
run_manual_cleaner(.data, y_column = NULL, width = 1200, height = 900)
```

## Arguments

- .data:

  Data retrieved from
  [`read_data()`](https://fmmattioni.github.io/whippr/dev/reference/read_data.md),
  or from
  [`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
  to review the outliers it found.

- y_column:

  The name (quoted) of the column to show when the window opens. Default
  (`NULL`) is the VO2 column of the data, or its first column after the
  time. Any numeric column can be chosen in the window.

- width:

  The width, in pixels, of the window.

- height:

  The height, in pixels, of the window.

## Value

`.data` with the column `outlier`, as from
[`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md).
With **Cancel**, `.data` as it was given.

## Details

Cleaning by hand should be the exception:
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
applies the same rule to every breath, and a breath removed by eye
cannot be justified later. When it is needed, it must be possible to
repeat it. For that reason the window prints, when it is closed with
**Done**, the call to
[`set_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/set_outliers.md)
that gives the same result without the window. Keep that line in your
script.

Run
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
before this function, not after:
[`detect_outliers()`](https://fmmattioni.github.io/whippr/dev/reference/detect_outliers.md)
starts from data without outliers.

## Examples

``` r
if (FALSE) { # \dontrun{
path_example <- system.file("example_cosmed.xlsx", package = "whippr")
df <- read_data(path = path_example)

df_cleaned <- run_manual_cleaner(df)
} # }
```
