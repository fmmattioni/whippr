# the texts that a plot writes on itself with annotate()
plot_text <- function(plot) {
  unlist(lapply(plot$layers, function(layer) {
    in_data <- is.data.frame(layer$data) && "label" %in% names(layer$data)
    label <- if (in_data) layer$data$label else layer$aes_params$label
    as.character(label)
  }))
}

# the texts of every panel of a patchwork: patchwork keeps the last panel apart from the others
panels_text <- function(plot) unlist(lapply(c(plot$patches$plots, list(plot)), plot_text))
