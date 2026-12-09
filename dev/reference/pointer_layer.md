# A curved arrow that ends on the edge of a dot

The arrow is laid out in inches when the plot is drawn, so it stops at
the edge of the dot and points at its center whatever the size of the
plot. For internal use only.

## Usage

``` r
pointer_layer(from, to, bend, colour, gap = 2.4, value = "", detail = "")
```

## Arguments

- from, to:

  The label end and the dot center, in data units.

- bend:

  How far the middle of the arrow bows out, as a share of its length;
  the sign sets the side.

- colour:

  The arrow color.

- gap:

  Where the arrow stops, in mm from the dot center.

- value, detail:

  The two lines of the label at `from`, as
  [`label_layers()`](https://fmmattioni.github.io/whippr/dev/reference/label_layers.md)
  writes them: the arrow leaves from above the value when it points up,
  and from below the detail when it points down, so that it never
  crosses them.
