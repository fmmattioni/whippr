# Colors of the whippr plots

The colors that every whippr plot is drawn with, for your own plots to
match: `paper` (the background), `ink` (text and axes), `muted` and
`faint` (quiet text and lines), `curve` (the data and their fit, blue),
`second` (a second series, amber), `accent` (the answer, green) and
`outlier` (what is left out, red).

## Usage

``` r
whippr_colours(style = getOption("whippr.style", "light"))
```

## Arguments

- style:

  `"light"` (white, the default), `"classic"` (the cream of the first
  versions of whippr) or `"night"` (dark). Default to the option
  `whippr.style`.

## Value

a named character vector of colors.

## Examples

``` r
colours <- whippr_colours()
colours[["curve"]]
#> [1] "#1f5fa8"
whippr_colours("night")
#>     paper       ink     muted     faint     curve    second    accent   outlier 
#> "#0f1720" "#e8edf2" "#93a1ae" "#3a4a5a" "#5aa9e6" "#d99a2b" "#3fcf8e" "#e5564e" 
```
