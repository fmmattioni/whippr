#' Set the outliers of the data by hand
#'
#' It marks the breaths in the given rows as outliers, and every other breath
#' as not an outlier. This is what `run_manual_cleaner()` does when its window
#' is closed, so that a cleaning made by hand can be repeated from code.
#'
#' @param .data Data retrieved from `read_data()`, or from `detect_outliers()`
#'   to change the outliers it found.
#' @param rows The numbers of the rows that hold an outlier. `integer()` for
#'   no outliers.
#'
#' @return `.data` with the column `outlier`. Data from `detect_outliers()` of
#'   a kinetics test then go to `process_data()`, and the data of an
#'   incremental test to `perform_max()` and the other analyses.
#' @export
#'
#' @examples
#' path_example <- system.file("example_cosmed.xlsx", package = "whippr")
#' df <- read_data(path = path_example)
#'
#' ## the breaths in rows 3 and 250 are outliers
#' df_cleaned <- set_outliers(df, rows = c(3, 250))
#' df_cleaned[c(3, 250), c("t", "VO2", "outlier")]
set_outliers <- function(.data, rows) {
  if (!is.data.frame(.data)) {
    stop("`.data` must be a data frame.", call. = FALSE)
  }
  if (!is.numeric(rows) || anyNA(rows) || any(rows < 1 | rows > nrow(.data) | rows %% 1 != 0)) {
    stop("`rows` must hold row numbers between 1 and ", nrow(.data), ".", call. = FALSE)
  }

  .data$outlier <- seq_len(nrow(.data)) %in% rows
  attr(.data, "outliers_detected") <- TRUE
  .data
}

#' Manual data cleaner
#'
#' It opens a window with the data, where breaths can be marked as outliers by
#' hand: drag over the breaths and press **Exclude**. Breaths already flagged
#' by `detect_outliers()` are shown as excluded, and can be brought back with
#' **Include**.
#'
#' @param .data Data retrieved from `read_data()`, or from `detect_outliers()`
#'   to review the outliers it found.
#' @param y_column The name (quoted) of the column to show when the window
#'   opens. Default (`NULL`) is the VO2 column of the data, or its first
#'   column after the time. Any numeric column can be chosen in the window.
#' @param width The width, in pixels, of the window.
#' @param height The height, in pixels, of the window.
#'
#' @details
#' Cleaning by hand should be the exception: `detect_outliers()` applies the
#' same rule to every breath, and a breath removed by eye cannot be justified
#' later. When it is needed, it must be possible to repeat it. For that reason
#' the window prints, when it is closed with **Done**, the call to
#' `set_outliers()` that gives the same result without the window. Keep that
#' line in your script.
#'
#' Run `detect_outliers()` before this function, not after: `detect_outliers()`
#' starts from data without outliers.
#'
#' @return `.data` with the column `outlier`, as from `set_outliers()`. With
#'   **Cancel**, `.data` as it was given.
#' @export
#'
#' @examples
#' \dontrun{
#' path_example <- system.file("example_cosmed.xlsx", package = "whippr")
#' df <- read_data(path = path_example)
#'
#' df_cleaned <- run_manual_cleaner(df)
#' }
run_manual_cleaner <- function(.data, y_column = NULL, width = 1200, height = 900) {
  need_package("shiny", "for the manual cleaner")

  if (missing(.data) || !is.data.frame(.data)) {
    stop("`.data` must be a data frame.", call. = FALSE)
  }
  data_name <- paste(deparse(substitute(.data)), collapse = "")

  app <- manual_cleaner_app(.data, y_column)
  viewer <- shiny::dialogViewer("Manual cleaner", width = width, height = height)
  rows <- shiny::runGadget(app, viewer = viewer, stopOnCancel = FALSE)

  if (is.null(rows)) {
    message("Cancelled: the data are returned as they were given.")
    return(invisible(.data))
  }

  message("To repeat this cleaning without the window:\n", cleaning_call(data_name, rows))
  invisible(set_outliers(.data, rows))
}

## The call to `set_outliers()` that repeats a cleaning by hand; what it assigns to is a valid name
cleaning_call <- function(data_name, rows) {
  rows <- if (length(rows) == 0) "integer()" else paste0("c(", paste(rows, collapse = ", "), ")")
  paste0(make.names(data_name), "_cleaned <- set_outliers(", data_name, ", rows = ", rows, ")")
}

#' The window of the manual cleaner
#'
#' @param data The data to clean.
#' @param y_column The column shown when the window opens, or `NULL`.
#'
#' @return a Shiny app that returns the rows of the outliers, or `NULL` when cancelled
#' @keywords internal
manual_cleaner_app <- function(data, y_column = NULL) {
  numeric <- names(numeric_columns(data))
  time_column <- numeric[1]
  choices <- numeric[-1]

  if (is.null(y_column)) {
    y_column <- intersect(c(attr(data, "vo2_column"), "VO2", choices), choices)[1]
  }
  if (!isTRUE(y_column %in% choices)) {
    stop("`y_column` must be the name of a numeric column of the data.", call. = FALSE)
  }

  ui <- shiny::fluidPage(
    shiny::titlePanel("Manual data cleaning"),
    shiny::selectInput("cleaner-y", "Shown on the vertical axis", choices = choices, selected = y_column),
    shiny::plotOutput(
      "cleaner-plot",
      height = 450,
      ## the dragged area goes away when the plot is drawn again
      brush = shiny::brushOpts(id = "cleaner-brush", resetOnNew = TRUE)
    ),
    shiny::p(shiny::textOutput("cleaner-count", inline = TRUE)),
    shiny::actionButton("cleaner-exclude", "Exclude"),
    shiny::actionButton("cleaner-include", "Include"),
    shiny::actionButton("cleaner-undo", "Undo"),
    shiny::actionButton("cleaner-reset", "Reset"),
    shiny::actionButton("done", "Done", class = "btn-primary"),
    shiny::actionButton("cancel", "Cancel")
  )

  server <- function(input, output, session) {
    rows <- manual_cleaner_server("cleaner", data, time_column)
    shiny::observeEvent(input$done, shiny::stopApp(rows()))
    shiny::observeEvent(input$cancel, shiny::stopApp(NULL))
  }

  shiny::shinyApp(ui, server)
}

#' The logic of the manual cleaner
#'
#' Keeps which breaths are excluded, changes it with the buttons of the
#' window, and draws the plot.
#'
#' @param id The id of the module.
#' @param data The data to clean.
#' @param time_column The name of the time column.
#'
#' @return a reactive with the rows of the excluded breaths
#' @keywords internal
manual_cleaner_server <- function(id, data, time_column) {
  shiny::moduleServer(id, function(input, output, session) {
    start <- !kept_rows(data)
    excluded <- shiny::reactiveVal(start)
    ## every state before the current one, to step back
    history <- shiny::reactiveVal(list())

    change <- function(new) {
      if (identical(new, excluded())) return(invisible())
      history(c(history(), list(excluded())))
      excluded(new)
    }
    set_selected <- function(value) {
      new <- excluded()
      new[rows_in_brush(data, input$brush, time_column, input$y)] <- value
      change(new)
    }

    shiny::observeEvent(input$exclude, set_selected(TRUE))
    shiny::observeEvent(input$include, set_selected(FALSE))
    shiny::observeEvent(input$reset, change(start))
    shiny::observeEvent(input$undo, {
      before <- history()
      if (length(before) == 0) return()
      excluded(before[[length(before)]])
      history(before[-length(before)])
    })

    output$count <- shiny::renderText({
      paste(sum(excluded()), "of", nrow(data), "breaths excluded. Drag over breaths, then press Exclude or Include.")
    })

    output$plot <- shiny::renderPlot({
      shiny::req(input$y)
      shown <- data.frame(x = data[[time_column]], y = data[[input$y]], outlier = excluded())
      ## each transition has its own time, so each gets its own panel
      has_transitions <- "transition" %in% names(data)
      if (has_transitions) shown$transition <- data$transition

      colours <- whippr_colours()
      plot <- ggplot2::ggplot(shown, ggplot2::aes(x, y)) +
        ## the excluded breaths are the same dot, filled in red
        ggplot2::geom_point(ggplot2::aes(colour = outlier, fill = outlier), shape = 21, size = 2.4, stroke = 0.8) +
        ggplot2::scale_colour_manual(
          values = c(`FALSE` = colours[["muted"]], `TRUE` = colours[["outlier"]]),
          labels = c(`FALSE` = "kept", `TRUE` = "excluded"), name = NULL
        ) +
        ggplot2::scale_fill_manual(
          values = c(`FALSE` = colours[["paper"]], `TRUE` = colours[["outlier"]]),
          labels = c(`FALSE` = "kept", `TRUE` = "excluded"), name = NULL
        ) +
        ggplot2::labs(x = time_column, y = gas_label(input$y)) +
        theme_whippr() +
        ggplot2::theme(legend.position = "top", legend.justification = "left")
      if (has_transitions) plot <- plot + ggplot2::facet_wrap(~ transition)
      plot
    }, res = 96)

    shiny::reactive(which(excluded()))
  })
}

#' The rows of the breaths inside the area dragged on the plot
#'
#' @param data The data shown in the plot.
#' @param brush The area dragged on the plot, as Shiny gives it: its limits
#'   (`xmin`, `xmax`, `ymin`, `ymax`) and, when the plot has panels, the panel.
#' @param x,y The names of the columns on the horizontal and vertical axes.
#'
#' @return the numbers of the rows
#' @keywords internal
rows_in_brush <- function(data, brush, x, y) {
  if (is.null(brush)) return(integer())

  inside <- data[[x]] >= brush$xmin & data[[x]] <= brush$xmax &
    data[[y]] >= brush$ymin & data[[y]] <= brush$ymax
  if (!is.null(brush$panelvar1)) {
    inside <- inside & data[[brush$mapping$panelvar1]] == brush$panelvar1
  }

  which(inside)
}
