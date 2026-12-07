#' The look of whippr's tables
#'
#' Gives a gt table the look of the tables in whippr's report and articles, so your own tables can match them: IBM
#' Plex Sans, the full width of the page, bold column labels over one rule, light rules between rows, bold row
#' groups, and no fills. The text takes the color of the page it sits on, and the rules are drawn in a transparent
#' gray, so the table reads on a white page and on a dark one. Needs the gt package.
#' `options(whippr.web_font = FALSE)` leaves out the link to the web font (IBM Plex Sans is then used when
#' installed), which keeps a self-contained page small.
#'
#' @param table A gt table.
#' @param size The font size, in pixels. Default to `14`.
#'
#' @return the gt table.
#' @export
#'
#' @examplesIf requireNamespace("gt", quietly = TRUE)
#' gt::gt(head(friend_reference)) |>
#'   gt_whippr()
gt_whippr <- function(table, size = 14) {
  need_package("gt", "to style the table")
  ## a transparent gray, which is a light rule on white and a dark one on a dark page
  rule <- function(alpha) sprintf("rgba(103, 119, 143, %s)", alpha)
  ## gt writes a fixed text color under the id of the table. A selector of the same weight that comes later (`:is()`
  ## weighs as much as its heaviest argument, here an id that no element has) hands the color back to the page
  under <- ":is(#whippr, *)"
  parts <- c(
    "table", "title", "subtitle", "col_heading", "column_spanner_outer", "group_heading", "empty_group_heading",
    "stub", "stub_row_group", "summary_row", "grand_summary_row", "footnotes", "sourcenotes"
  )
  table |>
    gt::opt_table_font(font = c(
      ## the web font is downloaded and embedded by a self-contained page: an article can turn it off
      if (getOption("whippr.web_font", TRUE)) list(gt::google_font("IBM Plex Sans")),
      list("IBM Plex Sans", gt::default_fonts())
    )) |>
    gt::tab_options(
      table.width = gt::pct(100), table.font.size = gt::px(size), table.background.color = "transparent",
      table.border.top.style = "hidden", table.border.bottom.color = rule(0.3), heading.align = "left",
      heading.border.bottom.style = "hidden", column_labels.font.weight = "bold",
      column_labels.border.top.style = "hidden", column_labels.border.bottom.width = gt::px(1.5),
      column_labels.vlines.style = "hidden", row_group.font.weight = "bold",
      row_group.background.color = "transparent", row_group.border.top.color = rule(0.3),
      row_group.border.top.width = gt::px(1), row_group.border.bottom.color = rule(0.3),
      row_group.border.bottom.width = gt::px(1), table_body.hlines.color = rule(0.18),
      ## no rule of the body above its first row: the wider of two rules that meet is drawn, and it would hide the
      ## rule under the column labels
      table_body.border.top.style = "none", table_body.border.bottom.color = rule(0.3), data_row.padding = gt::px(6),
      source_notes.font.size = gt::px(size - 2), footnotes.font.size = gt::px(size - 2)
    ) |>
    gt::opt_css(paste(
      sprintf("%s :is(%s) { color: inherit; }", under, paste0(".gt_", parts, collapse = ", ")),
      sprintf("%s .gt_col_headings { border-bottom-color: currentColor; }", under),
      ## gt sets the weight of the title with a class that comes after its option
      sprintf("%s .gt_title { font-weight: 600; }", under)
    ))
}

## Stops, saying what to install, when an optional package is missing
need_package <- function(package, reason) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop(
      sprintf("The %s package is needed %s: install.packages(\"%s\")", package, reason, package), call. = FALSE
    )
  }
}
