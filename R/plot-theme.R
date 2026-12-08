## three styles: white (the default), "classic", the cream of the first versions of whippr, and "night", on a dark
## background, with the colors of the night style of lactater. The data carry the color: blue for the measured
## response and its fit, amber for a second series, green for the answer, red for the breaths left out. The four stay
## apart under color-vision deficiency (light: worst pair green/amber, deltaE 9.3 protan; red/amber 17.4 in normal
## vision. night: worst pair red/amber, deltaE 9.6 deutan, 16.5 in normal vision; dataviz palette validator).
whippr_palettes <- list(
  light = c(
    paper = "#ffffff", ink = "#11181f", muted = "#66707a", faint = "#b7c3cf",
    curve = "#1f5fa8", second = "#c47f17", accent = "#0f9d74", outlier = "#b8322a"
  ),
  classic = c(
    paper = "#fefeda", ink = "#11181f", muted = "#5f6670", faint = "#c4c3a6",
    curve = "#1f5fa8", second = "#c47f17", accent = "#0f9d74", outlier = "#b8322a"
  ),
  night = c(
    paper = "#0f1720", ink = "#e8edf2", muted = "#93a1ae", faint = "#3a4a5a",
    curve = "#5aa9e6", second = "#d99a2b", accent = "#3fcf8e", outlier = "#e5564e"
  )
)

#' Colors of the whippr plots
#'
#' The colors that every whippr plot is drawn with, for your own plots to match: `paper` (the background), `ink`
#' (text and axes), `muted` and `faint` (quiet text and lines), `curve` (the data and their fit, blue), `second` (a
#' second series, amber), `accent` (the answer, green) and `outlier` (what is left out, red).
#'
#' @param style `"light"` (white, the default), `"classic"` (the cream of the first versions of whippr) or `"night"`
#'   (dark). Default to the option `whippr.style`.
#'
#' @return a named character vector of colors.
#' @export
#'
#' @examples
#' colours <- whippr_colours()
#' colours[["curve"]]
#' whippr_colours("night")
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
#' * `options(whippr.style = "night")` switches to a dark version, and `"classic"` to the cream background of the
#'   first versions of whippr. `"light"`, on white, is the default.
#' * `options(whippr.font = "IBM Plex Sans")` sets the font of the text and the annotations. The font must be
#'   installed.
#'
#' Plots are `ggplot2` objects, so anything else can be changed by adding layers, scales or a `theme()`.
#'
#' @param base_size Base font size, in points. Default to `11`.
#' @param base_family Base font family.
#' @param style `"light"`, `"classic"` or `"night"`.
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
#' @param dot Whether a green dot marks the value; `FALSE` when the arrow points at an area.
#' @param bend How far the arrow bows out; the sign sets the side.
#' @param gap Where the arrow stops, in mm from `x` and `y`: clear of the dot by default, smaller to touch a line.
#' @keywords internal
label_layers <- function(x, y, label_x, label_y, value, detail, colours, hjust = 0, bend = -0.2, dot = TRUE,
                         gap = 2.4) {
  list(
    pointer_layer(c(label_x, label_y), c(x, y), bend, colours[["muted"]], gap, value, detail),
    ## no dot when the arrow points at an area rather than at a value
    if (dot) {
      ggplot2::annotate(
        "point", x = x, y = y, shape = 21, size = 3.6, stroke = 1.1, fill = colours[["accent"]],
        colour = colours[["paper"]]
      )
    },
    label_text(
      label_x, label_y, value, hjust = hjust, vjust = -0.25, fontface = "bold", size = 5, colour = colours[["ink"]]
    ),
    label_text(
      label_x, label_y, detail, hjust = hjust, vjust = 1.25, size = 3, colour = colours[["muted"]], lineheight = 1
    )
  )
}

## The text of a label. One with a tau is written in plotmath, line by line, because the fonts of the pdf() device
## have no tau and plotmath draws it on every device. Each line is as tall as brackets, 0.94 of the font size in
## Helvetica and Arial, and the lines are 1.2 font sizes apart, as those of a text are.
label_text <- function(x, y, label, vjust, ...) {
  if (!grepl("\u03c4", label)) return(ggplot2::annotate("text", x = x, y = y, label = label, vjust = vjust, ...))
  lines <- strsplit(label, "\n", fixed = TRUE)[[1]]
  code <- vapply(lines, function(line) {
    pieces <- regmatches(line, gregexpr("\u03c4", line), invert = TRUE)[[1]]
    paste0('vphantom("()")*', paste(encodeString(pieces, quote = "\""), collapse = "*tau*"))
  }, "", USE.NAMES = FALSE)
  step <- 1.2 / 0.94
  ggplot2::annotate(
    "text", x = x, y = y, label = code, parse = TRUE,
    vjust = 1 + (vjust - 1) * length(lines) + (seq_along(lines) - 1) * step, ...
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
#' @param value,detail The two lines of the label at `from`, as [label_layers()] writes them: the arrow leaves from
#'   above the value when it points up, and from below the detail when it points down, so that it never crosses them.
#' @keywords internal
pointer_layer <- function(from, to, bend, colour, gap = 2.4, value = "", detail = "") {
  ## annotation_custom draws in the box between the two points, where 0 and 1 are its edges
  grob <- grid::gTree(
    from = as.numeric(from > to), to = as.numeric(to > from), bend = bend, colour = colour, gap = gap,
    value = value, detail = detail, cl = "whippr_pointer"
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
  ## the label sits on its start: the value above it (vjust -0.25), the detail below it (vjust 1.25)
  height <- function(label, size, face) {
    ## a tau, which the pdf() device cannot measure, counts as a t
    text <- grid::textGrob(
      gsub("\u03c4", "t", label), gp = grid::gpar(fontsize = size * ggplot2::.pt, fontface = face, lineheight = 1)
    )
    grid::convertHeight(grid::grobHeight(text), "in", TRUE)
  }
  above <- 1.25 * height(x$value, 5, "bold") + 0.03
  below <- 1.25 * height(x$detail, 3, "plain") + 0.03
  if (center[2] > start[2] + above) {
    start[2] <- start[2] + above
  } else if (center[2] < start[2] - below) {
    start[2] <- start[2] - below
  }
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

#' The axis of a residual plot
#'
#' Symmetric around zero, with a tick at a round value on each side, so that the ticks never crowd a short panel.
#'
#' @param residuals The residuals shown.
#' @param zero Whether zero gets a tick too.
#' @keywords internal
residual_scale <- function(residuals, zero = TRUE) {
  largest <- max(abs(residuals), na.rm = TRUE)
  if (!is.finite(largest) || largest == 0) return(ggplot2::scale_y_continuous(n.breaks = 3))
  step <- 10^floor(log10(largest))
  tick <- floor(largest / step) * step
  ggplot2::scale_y_continuous(limits = c(-largest, largest), breaks = c(-tick, if (zero) 0, tick))
}

## Panels put together on the paper of the style: without it the space around and between them stays white
wrap_on_paper <- function(...) {
  patchwork::wrap_plots(...) + patchwork::plot_annotation(
    theme = ggplot2::theme(plot.background = ggplot2::element_rect(fill = whippr_colours()[["paper"]], colour = NA))
  )
}

## Panels in two columns; an odd panel at the end takes the whole width
wrap_in_pairs <- function(panels) {
  n <- length(panels)
  rows <- vapply(seq(1, n, by = 2), function(i) paste0(LETTERS[i], LETTERS[min(i + 1, n)]), "")
  wrap_on_paper(panels, design = paste(rows, collapse = "\n"))
}

## The symbols of gas exchange as the papers write them: a dot above the V of VO2, VCO2 and VE, and subscripts
gas_symbols <- c(
  VO2max = 'dot("V")*"O"["2max"]', VO2peak = 'dot("V")*"O"["2peak"]', VCO2 = 'dot("V")*"CO"["2"]',
  VO2 = 'dot("V")*"O"["2"]', PETCO2 = '"P"["ET"]*"CO"["2"]', PETO2 = '"P"["ET"]*"O"["2"]', VE = 'dot("V")["E"]',
  CO2 = '"CO"["2"]', O2 = '"O"["2"]'
)

#' Plot labels with the symbols of gas exchange
#'
#' Turns the plain names in a label (`VO2`, `VO2max`, `VO2peak`, `VCO2`, `VE`, `PETO2`, `PETCO2`, `O2`, `CO2`) into
#' the symbols that papers use, with the dot above the V and the subscripts, for your own plots to match the whippr
#' plots. The symbols are drawn with R's plotmath, which every graphics device supports.
#'
#' @param text One label, on one line, such as `"VO2 (mL/min)"`.
#' @param bold Whether the label is drawn in bold, as a plot title is. Default to `FALSE`.
#'
#' @return `gas_label()` returns an expression for `ggplot2::labs()`, or `text` itself when it holds no symbol or
#'   more than one line. `gas_code()` returns the plotmath code as a string, for the labels of
#'   `ggplot2::annotate("text", parse = TRUE)` and `ggplot2::geom_text(parse = TRUE)`.
#' @export
#'
#' @examples
#' library(ggplot2)
#' df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
#' ggplot(df, aes(t, VO2)) +
#'   geom_point() +
#'   annotate("text", x = 300, y = 3000, label = gas_code("VO2 rises in each bout"), parse = TRUE) +
#'   labs(x = "Time (s)", y = gas_label("VO2 (mL/min)")) +
#'   theme_whippr()
gas_code <- function(text, bold = FALSE) {
  pattern <- paste0("\\b(", paste(names(gas_symbols), collapse = "|"), ")\\b")
  found <- regmatches(text, gregexpr(pattern, text))[[1]]
  plain <- regmatches(text, gregexpr(pattern, text), invert = TRUE)[[1]]
  quote_text <- function(x) {
    code <- encodeString(x, quote = "\"")
    if (bold) paste0("bold(", code, ")") else code
  }
  ## in bold, each piece of text of the symbol is made bold
  symbol <- function(x) if (bold) gsub('("[^"]*")', "bold(\\1)", gas_symbols[[x]]) else gas_symbols[[x]]
  ## plain text and symbols alternate, starting with plain text
  parts <- character()
  for (i in seq_along(plain)) {
    if (nzchar(plain[i])) parts <- c(parts, quote_text(plain[i]))
    if (i <= length(found)) parts <- c(parts, symbol(found[i]))
  }
  paste(parts, collapse = "*")
}

#' @rdname gas_code
#' @export
gas_label <- function(text, bold = FALSE) {
  pattern <- paste0("\\b(", paste(names(gas_symbols), collapse = "|"), ")\\b")
  if (is.null(text) || length(text) != 1 || is.na(text) || grepl("\n", text) || !grepl(pattern, text)) return(text)
  str2expression(gas_code(text, bold))
}
