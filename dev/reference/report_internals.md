# Report internals

`check_report()` stops when `report` is not one; `add_section()` adds a
section that is drawn when the report is saved, so the header can come
in any order; `light_style()` runs code with the light style of the
plots; `gas_html()` writes the symbols of gas exchange in HTML, and
`[[label|doi]]` as a link; `html_*()` draw the parts. For internal use
only.

## Usage

``` r
check_report(report)

add_section(report, part, draw)

light_style(code)

gas_html(text)

html_page(report)

html_header(report)

html_lede(r)

html_stats(r)

html_vo2max(r)

html_thresholds(r, with_table = TRUE)

html_thresholds_table(r)

html_zones(r, zones, chart)

html_indices(r, with_table = TRUE, with_plot = TRUE)

html_wasserman(r)

html_methods(r)

html_plot(plot, caption, height = 3.5, width = 7)

html_table(table, size = 13, compact = FALSE)
```

## Arguments

- report, r:

  A report from
  [`cpet_start()`](https://fmmattioni.github.io/whippr/dev/reference/cpet_start.md).

- part:

  The name of the section, for printing.

- draw:

  A function of the report that returns the section's HTML.

- code:

  Code that draws plots.

- text:

  Text with the plain names of the symbols (`VO2`, `VO2max`, `VCO2`,
  `VE`, `PETCO2`...).

- zones:

  The result of
  [`incremental_zones()`](https://fmmattioni.github.io/whippr/dev/reference/incremental_zones.md).

- chart, with_table, with_plot:

  Whether the zones chart, the table of the thresholds or of the
  indices, or the plot of the indices, is drawn.

- plot:

  A ggplot or a patchwork, drawn without its title and subtitle.

- caption:

  The text under it, or `NULL` for none.

- height, width:

  Its size, in inches: about the width it takes on the printed page, so
  that its text keeps its size.

- table:

  A gt table.

- size:

  The font size, in pixels.

- compact:

  Whether to set the rows closer.
