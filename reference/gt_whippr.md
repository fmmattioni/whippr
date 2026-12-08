# The look of whippr's tables

Gives a gt table the look of the tables in whippr's report and articles,
so your own tables can match them: IBM Plex Sans, the full width of the
page, bold column labels over one rule, light rules between rows, bold
row groups, and no fills. The text takes the color of the page it sits
on, and the rules are drawn in a transparent gray, so the table reads on
a white page and on a dark one. Needs the gt package.
`options(whippr.web_font = FALSE)` leaves out the link to the web font
(IBM Plex Sans is then used when installed), which keeps a
self-contained page small.

## Usage

``` r
gt_whippr(table, size = 14)
```

## Arguments

- table:

  A gt table.

- size:

  The font size, in pixels. Default to `14`.

## Value

the gt table.

## Examples

``` r
gt::gt(head(friend_reference)) |>
  gt_whippr()


  

mode
```
