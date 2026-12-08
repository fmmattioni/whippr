# Whippr ggplot2 theme

The theme used by every whippr plot: axis lines, no grid, and quiet
text, so that the data carry the color. Use it to make your own plots
match.

## Usage

``` r
theme_whippr(
  base_size = 11,
  base_family = getOption("whippr.font", ""),
  style = getOption("whippr.style", "light")
)
```

## Arguments

- base_size:

  Base font size, in points. Default to `11`.

- base_family:

  Base font family.

- style:

  `"light"`, `"classic"` or `"night"`.

## Value

a ggplot2 theme.

## Details

Two options change every whippr plot:

- `options(whippr.style = "night")` switches to a dark version, and
  `"classic"` to the cream background of the first versions of whippr.
  `"light"`, on white, is the default.

- `options(whippr.font = "IBM Plex Sans")` sets the font of the text and
  the annotations. The font must be installed.

Plots are `ggplot2` objects, so anything else can be changed by adding
layers, scales or a
[`theme()`](https://ggplot2.tidyverse.org/reference/theme.html).

## Examples

``` r
library(ggplot2)
ggplot(mtcars, aes(wt, mpg)) +
  geom_point() +
  theme_whippr()
```
