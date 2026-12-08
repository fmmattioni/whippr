# A value with its label, joined by a curved arrow

A dot on the answer, and a two-line label: the value in bold, and a
muted line of detail under it. For internal use only.

## Usage

``` r
label_layers(
  x,
  y,
  label_x,
  label_y,
  value,
  detail,
  colours,
  hjust = 0,
  bend = -0.2,
  dot = TRUE,
  gap = 2.4
)
```

## Arguments

- x, y:

  Where the answer sits.

- label_x, label_y:

  Where the label starts, in data units: the value goes above `label_y`,
  the detail below.

- value, detail:

  The two lines of the label.

- colours:

  The plot colours.

- hjust:

  0 for a label that starts at `label_x`, 1 for one that ends there.

- bend:

  How far the arrow bows out; the sign sets the side.

- dot:

  Whether a green dot marks the value; `FALSE` when the arrow points at
  an area.

- gap:

  Where the arrow stops, in mm from `x` and `y`: clear of the dot by
  default, smaller to touch a line.
