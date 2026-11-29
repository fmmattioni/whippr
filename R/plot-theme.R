## two styles: white (the default) and "classic", the cream of the first versions of whippr. The data carry the
## color: blue for the measured response and its fit, amber for a second series, green for the answer, red for the
## breaths left out. The four stay apart under color-vision deficiency (worst pair green/amber, deltaE 9.3 protan;
## red/amber 17.4 in normal vision; dataviz palette validator).
whippr_palettes <- list(
  light = c(
    paper = "#ffffff", ink = "#11181f", muted = "#66707a", faint = "#b7c3cf",
    curve = "#1f5fa8", second = "#c47f17", accent = "#0f9d74", outlier = "#b8322a"
  ),
  classic = c(
    paper = "#fefeda", ink = "#11181f", muted = "#5f6670", faint = "#c4c3a6",
    curve = "#1f5fa8", second = "#c47f17", accent = "#0f9d74", outlier = "#b8322a"
  )
)

#' Colors of the current plot style
#'
#' @param style `"light"` or `"classic"`.
#' @return a named vector of colors.
#' @keywords internal
whippr_colours <- function(style = getOption("whippr.style", "light")) {
  whippr_palettes[[match.arg(style, names(whippr_palettes))]]
}

#' Whippr ggplot2 theme
#'
#' The theme used by every whippr plot: axis lines, no grid, and quiet text, so that the data carry the color.
#' Use it to make your own plots match.
#'
#' Two options change every whippr plot:
#'
#' * `options(whippr.style = "classic")` switches to the cream background of the first versions of whippr.
#'   `"light"`, on white, is the default.
#' * `options(whippr.font = "IBM Plex Sans")` sets the font of the text and the annotations. The font must be
#'   installed.
#'
#' Plots are `ggplot2` objects, so anything else can be changed by adding layers, scales or a `theme()`.
#'
#' @param base_size Base font size, in points. Default to `11`.
#' @param base_family Base font family.
#' @param style `"light"` or `"classic"`.
#'
#' @return a ggplot2 theme.
#' @export
#'
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   theme_whippr()
theme_whippr <- function(
  base_size = 11,
  base_family = getOption("whippr.font", ""),
  style = getOption("whippr.style", "light")
) {
  colours <- whippr_colours(style)
  ggplot2::theme_minimal(
    base_size = base_size, base_family = base_family, ink = colours[["ink"]], paper = colours[["paper"]]
  ) +
    ggplot2::theme(
      geom = ggplot2::element_geom(family = base_family),
      panel.grid = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(colour = colours[["ink"]], linewidth = 0.4),
      axis.ticks = ggplot2::element_line(colour = colours[["ink"]], linewidth = 0.4),
      axis.ticks.length = ggplot2::unit(4, "pt"),
      axis.text = ggplot2::element_text(colour = colours[["muted"]], size = ggplot2::rel(0.85)),
      axis.title = ggplot2::element_text(colour = colours[["muted"]], size = ggplot2::rel(0.85)),
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.3), margin = ggplot2::margin(b = 4)),
      plot.subtitle = ggplot2::element_text(
        colour = colours[["muted"]], size = ggplot2::rel(0.9), lineheight = 1.1, margin = ggplot2::margin(b = 12)
      ),
      plot.caption = ggplot2::element_text(
        colour = colours[["muted"]], size = ggplot2::rel(0.7), hjust = 0, lineheight = 1.1,
        margin = ggplot2::margin(t = 10)
      ),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.background = ggplot2::element_rect(fill = colours[["paper"]], colour = NA),
      legend.position = "none",
      strip.text = ggplot2::element_text(face = "bold", hjust = 0),
      plot.margin = ggplot2::margin_auto(12)
    )
}

#' A value with its label, joined by a curved arrow
#'
#' A dot on the answer, and a two-line label: the value in bold, and a muted line of detail under it. For internal
#' use only.
#'
#' @param x,y Where the answer sits.
#' @param label_x,label_y Where the label starts, in data units: the value goes above `label_y`, the detail below.
#' @param value,detail The two lines of the label.
#' @param colours The plot colours.
#' @param hjust 0 for a label that starts at `label_x`, 1 for one that ends there.
#' @param bend How far the arrow bows out; the sign sets the side.
#' @keywords internal
label_layers <- function(x, y, label_x, label_y, value, detail, colours, hjust = 0, bend = -0.2) {
  list(
    pointer_layer(c(label_x, label_y), c(x, y), bend, colours[["muted"]]),
    ggplot2::annotate(
      "point", x = x, y = y, shape = 21, size = 3.6, stroke = 1.1, fill = colours[["accent"]],
      colour = colours[["paper"]]
    ),
    ggplot2::annotate(
      "text", x = label_x, y = label_y, label = value, hjust = hjust, vjust = -0.25, fontface = "bold", size = 5,
      colour = colours[["ink"]]
    ),
    ggplot2::annotate(
      "text", x = label_x, y = label_y, label = detail, hjust = hjust, vjust = 1.25, size = 3,
      colour = colours[["muted"]], lineheight = 1
    )
  )
}

#' A curved arrow that ends on the edge of a dot
#'
#' The arrow is laid out in inches when the plot is drawn, so it stops at the edge of the dot and points at its
#' center whatever the size of the plot. For internal use only.
#'
#' @param from,to The label end and the dot center, in data units.
#' @param bend How far the middle of the arrow bows out, as a share of its length; the sign sets the side.
#' @param colour The arrow color.
#' @param gap Where the arrow stops, in mm from the dot center.
#' @keywords internal
pointer_layer <- function(from, to, bend, colour, gap = 2.4) {
  ## annotation_custom draws in the box between the two points, where 0 and 1 are its edges
  grob <- grid::gTree(
    from = as.numeric(from > to), to = as.numeric(to > from), bend = bend, colour = colour, gap = gap,
    cl = "whippr_pointer"
  )
  ggplot2::annotation_custom(
    grob, xmin = min(from[1], to[1]), xmax = max(from[1], to[1]), ymin = min(from[2], to[2]), ymax = max(from[2], to[2])
  )
}

#' @exportS3Method grid::makeContent
makeContent.whippr_pointer <- function(x) {
  inches <- function(at) {
    c(grid::convertX(grid::unit(at[1], "npc"), "in", TRUE), grid::convertY(grid::unit(at[2], "npc"), "in", TRUE))
  }
  start <- inches(x$from)
  center <- inches(x$to)
  chord <- center - start
  span <- sqrt(sum(chord^2))
  ## a quadratic Bezier whose control point is off the middle of the chord; it ends where the line from the control
  ## point to the center meets the edge of the dot, so it arrives pointing at the center
  control <- start + chord / 2 + x$bend * c(-chord[2], chord[1])
  towards <- (center - control) / sqrt(sum((center - control)^2))
  end <- center - x$gap / 25.4 * towards
  t <- seq(0, 1, length.out = 40)
  path <- outer((1 - t)^2, start) + outer(2 * (1 - t) * t, control) + outer(t^2, end)
  grid::setChildren(x, grid::gList(if (span > x$gap / 25.4) {
    grid::linesGrob(
      path[, 1], path[, 2], default.units = "in",
      gp = grid::gpar(col = x$colour, fill = x$colour, lwd = 0.4 * ggplot2::.pt),
      arrow = grid::arrow(length = grid::unit(0.065, "inch"), type = "closed")
    )
  }))
}

#' The label of an axis, with the unit of the column in the file
#'
#' @param name The name of the quantity.
#' @param unit The unit, or an empty string.
#' @keywords internal
axis_label <- function(name, unit) {
  if (is.null(unit) || is.na(unit) || unit == "" || unit == "---") name else paste0(name, " (", unit, ")")
}
