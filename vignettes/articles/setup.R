## Shared setup of the articles of the site: chunk options, the font, and a night twin of every figure.
## Each article starts with a hidden chunk that runs `source("setup.R")`.

knitr::opts_chunk$set(
  collapse = TRUE, comment = "#>", fig.width = 7, fig.height = 4.5, dpi = 110, out.width = "100%", message = FALSE
)
library(whippr)
plex <- requireNamespace("systemfonts", quietly = TRUE) &&
  isTRUE(tryCatch(
    suppressMessages(systemfonts::require_font("IBM Plex Sans", fallback = "sans")),
    error = function(e) FALSE
  ))
if (plex) options(whippr.font = "IBM Plex Sans")

## The site has a light and a dark mode, and the figures follow it. Every article is knitted a second time, in a
## separate R process, with `options(whippr.style = "night")`: that pass only leaves its figures, named `night-...`,
## beside the light ones. The light pass then writes both images for each figure, and `pkgdown/extra.css` shows the
## one that matches the mode. A figure follows the mode when it takes its colors from `whippr_colours()` and
## `theme_whippr()`, as every whippr plot does.
local({
  night_pass <- nzchar(Sys.getenv("WHIPPR_NIGHT_PASS"))
  if (night_pass) {
    options(whippr.style = "night")
    saved <- readRDS(Sys.getenv("WHIPPR_NIGHT_OPTIONS"))
    knitr::opts_chunk$set(saved$chunk)
    knitr::opts_knit$set(rmarkdown.pandoc.to = saved$to)
    knitr::opts_chunk$set(fig.path = Sys.getenv("WHIPPR_NIGHT_PATH"))
    return(invisible())
  }
  ## only where the figures are files that a web page shows
  if (!knitr::is_html_output() || !requireNamespace("ragg", quietly = TRUE)) return(invisible())

  knitr::knit_hooks$set(document = function(x) {
    input <- knitr::current_input(dir = TRUE)
    fig_path <- knitr::opts_chunk$get("fig.path")
    night_path <- file.path(dirname(paste0(fig_path, "x")), paste0("night-", basename(paste0(fig_path, "x"))))
    night_path <- sub("x$", "", night_path)
    options_file <- tempfile(fileext = ".rds")
    saveRDS(list(chunk = knitr::opts_chunk$get(), to = knitr::opts_knit$get("rmarkdown.pandoc.to")), options_file)
    code <- sprintf(
      "setwd(%s); knitr::knit(%s, output = tempfile(fileext = '.md'), quiet = TRUE, envir = new.env())",
      deparse(dirname(input)), deparse(input)
    )
    status <- system2(
      file.path(R.home("bin"), "Rscript"), c("-e", shQuote(code)), stdout = FALSE, stderr = FALSE,
      env = c(
        "WHIPPR_NIGHT_PASS=1", paste0("WHIPPR_NIGHT_OPTIONS=", options_file),
        paste0("WHIPPR_NIGHT_PATH=", normalizePath(dirname(night_path), mustWork = FALSE), "/night-"),
        paste0("R_LIBS=", paste(.libPaths(), collapse = .Platform$path.sep))
      )
    )
    if (status != 0) {
      warning("The night pass of ", basename(input), " failed: its figures stay light in dark mode.", call. = FALSE)
      return(x)
    }
    ## each image whose night twin exists becomes a pair: one for the light mode, one for the dark mode
    pair <- function(tag) {
      src <- sub('.*src="([^"]+)".*', "\\1", tag)
      twin <- file.path(dirname(src), paste0("night-", basename(src)))
      if (!file.exists(twin)) return(tag)
      classed <- function(tag, class) sub("<img ", paste0('<img class="', class, '" '), tag, fixed = TRUE)
      paste0(classed(tag, "only-light"), classed(sub(src, twin, tag, fixed = TRUE), "only-dark"))
    }
    vapply(x, function(chunk) {
      tags <- regmatches(chunk, gregexpr("<img [^>]*>", chunk))[[1]]
      for (tag in unique(tags)) chunk <- gsub(tag, pair(tag), chunk, fixed = TRUE)
      chunk
    }, character(1), USE.NAMES = FALSE)
  })
})
