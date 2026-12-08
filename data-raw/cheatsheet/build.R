## Builds the two-page cheatsheet: renders its plots from the example files, then prints cheatsheet.html to PDF and
## writes its web version (pkgdown/assets/cheatsheet.html, the Cheatsheet of the site menu).
## Run from the package root (needs Chrome and the pagedown package):
##
##   Rscript data-raw/cheatsheet/build.R
##
## Build it online and in a UTF-8 locale: the fonts come from Google Fonts, and the labels hold symbols such as tau.
## The pages have a fixed height, so look at the PDF after a change: what does not fit is cut off.

pkgload::load_all(quiet = TRUE)
if (isTRUE(suppressMessages(systemfonts::require_font("IBM Plex Sans", fallback = "sans")))) {
  options(whippr.font = "IBM Plex Sans")
}
dir <- "data-raw/cheatsheet"
save <- function(plot, name, width, height) {
  ggplot2::ggsave(file.path(dir, name), plot, width = width, height = height, dpi = 300, bg = "white")
}
no_titles <- ggplot2::labs(title = NULL, subtitle = NULL)

df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
kinetics <- vo2_kinetics(
  df,
  intensity_domain = "moderate",
  protocol_onsets = c(360, 1080, 1800),
  protocol_baseline_length = 360,
  protocol_transition_length = 360,
  verbose = FALSE
)
## the fit over its residuals: the titles sit on the panels
save(autoplot(kinetics) & no_titles, "kinetics.png", 6, 3.1)
save(autoplot(kinetics, type = "derived"), "derived.png", 7, 4.4)

ramp <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
max_test <- vo2_max(
  ramp,
  vo2_relative_column = "VO2/Kg",
  incremental_type = "ramp",
  baseline_length = 240,
  baseline_intensity = 20,
  ramp_increase = 25,
  work_rate_magic = TRUE,
  verbose = FALSE
)
save(autoplot(max_test) + no_titles, "max.png", 6, 2.8)

ramp <- ramp |>
  incremental_normalize(
    incremental_type = "ramp", baseline_length = 240, work_rate_magic = TRUE, baseline_intensity = 20,
    ramp_increase = 25, verbose = FALSE
  ) |>
  detect_outliers(test_type = "incremental", verbose = FALSE)
mrt <- incremental_mrt(ramp, vo2_get = 2000)
zones <- incremental_zones(ramp, vo2_get = 2000, vo2_rcp = 2900, mrt = mrt, model = 5, verbose = FALSE)
save(autoplot(zones) + no_titles, "zones.png", 6, 2.6)

## the first page of the default report
report <- incremental_report(
  ramp,
  file = tempfile(fileext = ".html"),
  vo2_get = 2000,
  vo2_rcp = 2900,
  age = 30,
  sex = "male",
  height = 180,
  participant = list(name = "Example participant", date = "3 November 2026"),
  open = FALSE
)
report_pdf <- pagedown::chrome_print(report, output = tempfile(fileext = ".pdf"), verbose = 0)
png::writePNG(pdftools::pdf_render_page(report_pdf, page = 1, dpi = 110), file.path(dir, "report.png"))

pagedown::chrome_print(
  file.path(dir, "cheatsheet.html"), output = "pkgdown/assets/whippr-cheatsheet.pdf", verbose = 0
)

## the web version beside it: the same page with the plots inside it
page <- readLines(file.path(dir, "cheatsheet.html"), encoding = "UTF-8")
for (image in list.files(dir, pattern = "\\.png$")) {
  page <- gsub(sprintf('src="%s"', image), sprintf('src="%s"', xfun::base64_uri(file.path(dir, image))), page,
               fixed = TRUE)
}
## with the analytics of the rest of the site (the PDF has none)
analytics <- yaml::read_yaml("_pkgdown.yml")$template$includes$in_header
page <- sub("</head>", paste0(analytics, "</head>"), page, fixed = TRUE)
writeLines(page, "pkgdown/assets/cheatsheet.html", useBytes = TRUE)
