# Plot labels with the symbols of gas exchange

Turns the plain names in a label (`VO2`, `VO2max`, `VO2peak`, `VCO2`,
`VE`, `PETO2`, `PETCO2`, `O2`, `CO2`) into the symbols that papers use,
with the dot above the V and the subscripts, for your own plots to match
the whippr plots. The symbols are drawn with R's plotmath, which every
graphics device supports.

## Usage

``` r
gas_code(text, bold = FALSE)

gas_label(text, bold = FALSE)
```

## Arguments

- text:

  One label, on one line, such as `"VO2 (mL/min)"`.

- bold:

  Whether the label is drawn in bold, as a plot title is. Default to
  `FALSE`.

## Value

`gas_label()` returns an expression for
[`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html),
or `text` itself when it holds no symbol or more than one line.
`gas_code()` returns the plotmath code as a string, for the labels of
`ggplot2::annotate("text", parse = TRUE)` and
`ggplot2::geom_text(parse = TRUE)`.

## Examples

``` r
library(ggplot2)
df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
ggplot(df, aes(t, VO2)) +
  geom_point() +
  annotate("text", x = 300, y = 3000, label = gas_code("VO2 rises in each bout"), parse = TRUE) +
  labs(x = "Time (s)", y = gas_label("VO2 (mL/min)")) +
  theme_whippr()
```
