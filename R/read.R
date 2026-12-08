#' Read data from a metabolic cart
#'
#' It reads the file exported from a metabolic cart, whatever the device. The
#' data table is found from the contents of the file, so there is no need to
#' say which metabolic cart was used.
#'
#' @param path Path to the file. Excel files (`.xlsx`, `.xls`) and text files
#'   (comma, semicolon, tab or other delimiter) are supported, whatever the
#'   file extension.
#' @param sheet For Excel files with more than one sheet, the name or number
#'   of the sheet to read. Default (`NULL`) uses the sheet that holds the
#'   largest data table.
#' @param time_column The name (quoted) of the time column. Default (`NULL`)
#'   finds it: a column named as a time column (in English, German, French,
#'   Italian, Portuguese, Spanish, Dutch or Scandinavian languages) or written
#'   as a clock (`mm:ss`, `hh:mm:ss`), whose values rise through the test.
#'   When no column is named or written as a time, the first column whose
#'   values rise through the test is taken, and the read report says so.
#' @param work_rate_column The name (quoted) of the work rate column, if you
#'   would like it to be renamed to `work_rate`. Default (`NULL`) keeps the
#'   name as it is in the file.
#'
#' @details
#' The time column comes first and is given in seconds. The other columns keep
#' the names they have in the file. Columns with numbers are numeric: text that
#' stands for a missing value (such as `-` or `n/a`) becomes `NA`, and a number
#' written with a sign in front (such as `>.39`) is read as the number.
#'
#' What was found in the file besides the data is kept as attributes:
#'
#' * `metadata`: participant, environment and test information (for example
#'   age, height, weight, temperature, pressure, humidity), as written in the
#'   file. When the temperature, pressure or humidity of the room are only
#'   given as a column of the table, the median of the column is used.
#' * `units`: the unit of each column, when the file has them.
#' * `events`: the events of the test, with their time in seconds. These are
#'   rows of the table that only hold a time and a label (a marker), and
#'   events listed below the table.
#' * `read_report`: what was done to read the file (sheet, time format, rows
#'   left out, values that could not be read as numbers).
#'
#' @return a [tibble][tibble::tibble-package]
#' @export
#'
#' @examples
#' path_example <- system.file("example_cosmed.xlsx", package = "whippr")
#'
#' df <- read_data(path = path_example)
#' df
#'
#' attr(df, "metadata")
read_data <- function(path, sheet = NULL, time_column = NULL, work_rate_column = NULL) {
  if (!file.exists(path)) {
    stop("The file `", path, "` does not exist.", call. = FALSE)
  }

  grids <- read_grids(path, sheet)

  ## rows of a table hold at least three numbers, or two in a file with only the time and one signal
  for (min_numbers in 3:2) {
    tables <- list()
    for (s in names(grids)) {
      for (block in find_blocks(grids[[s]], min_numbers)) {
        tables[[length(tables) + 1]] <- c(block, list(sheet = s))
      }
    }
    if (length(tables) > 0) break
  }
  if (length(tables) == 0) {
    stop("No data table was found in `", basename(path), "`.", call. = FALSE)
  }

  ## the data are in the largest table that has a time column
  size <- vapply(tables, function(b) nrow(b$body) * ncol(b$body) * if (b$has_time) 1 else 0.01, numeric(1))
  table <- tables[[which.max(size)]]
  notes <- character()

  ## some devices split one test over pages: tables with the same rows and the same first column
  for (other in tables) {
    same_rows <- identical(other$sheet, table$sheet) && other$first_row != table$first_row &&
      nrow(other$body) == nrow(table$body) && identical(other$body[, 1], table$body[, 1])
    if (same_rows) {
      table$body <- cbind(table$body, other$body[, -1, drop = FALSE])
      table$names <- c(table$names, other$names[-1])
      table$units <- c(table$units, other$units[-1])
      notes <- c(notes, "Pages of the same test were joined.")
    }
  }
  if (length(unique(vapply(tables, function(b) b$sheet, character(1)))) > 1) {
    notes <- c(notes, paste0("Sheet `", table$sheet, "` was read; other sheets also hold tables (see `sheet`)."))
  }

  body <- table$body
  kinds <- cell_kinds(body)

  # time ---------------------------------------------------------------------
  if (is.null(time_column)) {
    ## a time column is named as one or written as a clock, and its values rise through the test
    named <- which(is_time_name(table$names) | colMeans(kinds == "clock") > 0.6)
    is_rising <- function(j) rises(body[, j], table$units[j], table$names[j])
    candidates <- named[vapply(named, is_rising, NA)]
    ## a column named as a time whose values do not rise (a temperature called `T`) gives way to the first that rises
    first_rising <- if (length(candidates) == 0) {
      strictly_rising <- function(j) rises(body[, j], table$units[j], table$names[j], strict = TRUE)
      Find(strictly_rising, setdiff(seq_len(ncol(body)), named))
    }
    if (!is.null(first_rising)) {
      candidates <- first_rising
      notes <- c(notes, paste0(
        "No column named as a time column rises through the test: `", table$names[candidates], "` was taken as ",
        "the time because its values do. Give `time_column` if it is not the time."
      ))
    }
    if (length(candidates) == 0) candidates <- named
    ## failing that, the first column when its values never go down (a short table without names)
    if (length(candidates) == 0 && !is.unsorted(as_number(body[, 1]), na.rm = TRUE)) candidates <- 1
  } else {
    candidates <- which(table$names == time_column)
    if (length(candidates) == 0) {
      stop("The time column `", time_column, "` was not found. Columns found: ",
           paste(table$names, collapse = ", "), ".", call. = FALSE)
    }
  }
  no_time <- paste0("No time column was found in `", basename(path), "`. Give its name in `time_column`.")
  if (length(candidates) == 0) stop(no_time, call. = FALSE)
  times <- lapply(candidates, function(j) time_to_seconds(body[, j], table$units[j], table$names[j]))
  resets <- vapply(times, function(x) sum(restarts(x$seconds[!is.na(x$seconds)])), numeric(1))
  ## with several time columns, take the one that runs through the whole test
  pick <- which.min(resets)
  time_index <- candidates[pick]
  seconds <- times[[pick]]$seconds
  if (all(is.na(seconds))) {
    stop(if (is.null(time_column)) no_time else paste0("The column `", time_column, "` holds no times."), call. = FALSE)
  }
  ## the time of the breaths and of the events
  if (resets[pick] > 0) {
    seconds[!is.na(seconds)] <- cumulative_time(seconds[!is.na(seconds)])
    notes <- c(notes, "The time restarted during the test and was made cumulative.")
  }

  # rows ---------------------------------------------------------------------
  ## a row with a time and a label but no data is an event, not a breath
  has_data <- rowSums(kinds[, -time_index, drop = FALSE] == "number") > 0
  is_label <- kinds == "text" & !is_missing_token(body)
  is_event <- !is.na(seconds) & !has_data & rowSums(is_label) > 0
  keep <- !is.na(seconds) & has_data

  events <- data.frame(
    time = seconds[is_event],
    label = vapply(which(is_event), function(i) body[i, is_label[i, ]][1], character(1))
  )

  ## events may also be listed below the table, in the unit of the time column
  below <- events_below(grids[[table$sheet]], max(table$rows))
  if (nrow(below) > 0) {
    below$time <- time_to_seconds(below$time, table$units[time_index], table$names[time_index])$seconds
    events <- rbind(events, below)
    events <- events[order(events$time), ]
    rownames(events) <- NULL
  }

  if (any(!keep & !is_event)) {
    notes <- c(notes, paste(sum(!keep & !is_event), "rows without time or without data were left out."))
  }

  # columns ------------------------------------------------------------------
  body <- body[keep, , drop = FALSE]
  kinds <- kinds[keep, , drop = FALSE]
  not_read <- thousands <- character()
  other_times <- integer()
  columns <- vector("list", ncol(body))

  for (j in seq_len(ncol(body))) {
    filled <- kinds[, j] != "empty" & !is_missing_token(body[, j])

    if (j == time_index) {
      columns[[j]] <- round(seconds[keep], 3)
    } else if (!any(filled)) {
      ## an empty column is left out
      next
    } else if (mean(kinds[filled, j] == "text") > 0.5) {
      columns[[j]] <- body[, j]
    } else if (mean(kinds[filled, j] == "clock") > 0.6 ||
                 (is_time_name(table$names[j]) && rises(body[, j], table$units[j], table$names[j]))) {
      ## other time columns (time within a phase, for example) are also given in seconds; a column named as a time
      ## whose values do not rise (a temperature called `T`) keeps its values
      other_times <- c(other_times, j)
      columns[[j]] <- round(time_to_seconds(body[, j], table$units[j], table$names[j])$seconds, 3)
    } else {
      values <- body[, j]
      ## commas between thousands (1,234) when the column also has values of 100 or more written without one
      with_comma <- filled & grepl(",", values, fixed = TRUE)
      if (any(with_comma) && all(grepl("^\\d{1,3}(,\\d{3})+$", values[with_comma])) &&
            any(as_number(values[filled & !with_comma]) >= 100, na.rm = TRUE)) {
        values <- gsub(",", "", values, fixed = TRUE)
        thousands <- c(thousands, table$names[j])
      }
      columns[[j]] <- as_number(values)
      not_read <- c(not_read, body[filled & is.na(columns[[j]]), j])
    }
  }

  names(columns) <- unique_names(table$names, table$units)
  units <- stats::setNames(table$units, names(columns))
  time_name <- names(columns)[time_index]
  units[c(time_index, other_times)] <- "s"
  is_empty <- vapply(columns, is.null, logical(1))
  columns <- columns[!is_empty]
  ## time comes first
  columns <- columns[c(time_name, setdiff(names(columns), time_name))]

  if (length(thousands) > 0) {
    notes <- c(notes, paste0("Commas read as separators of thousands: ", paste(thousands, collapse = ", "), "."))
  }
  if (length(not_read) > 0) {
    notes <- c(notes, paste0("Not read as numbers and set to NA: ", paste(unique(not_read), collapse = ", "), "."))
  }

  out <- tibble::as_tibble(columns, .name_repair = "minimal")

  if (!is.null(work_rate_column)) {
    check_columns(out, work_rate_column)
    names(out)[names(out) == work_rate_column] <- "work_rate"
    names(units)[names(units) == work_rate_column] <- "work_rate"
  }

  metadata <- list(
    read_data = TRUE,
    data_status = "raw data",
    time_column = time_name,
    metadata = environment_from_columns(harvest_metadata(grids, tables), out, units),
    units = units[names(out)],
    events = events,
    read_report = list(
      sheet = table$sheet,
      header_rows = table$header_rows,
      first_row = table$first_row,
      time = times[[pick]]$kind,
      notes = notes
    )
  )

  new_whippr_tibble(out, metadata)
}

# file to character grids ---------------------------------------------------

#' Read a file into one character matrix per sheet
#'
#' The format is taken from the first bytes of the file, not from its extension.
#'
#' @param path Path to the file.
#' @param sheet Sheet name or number, or `NULL` for all sheets.
#'
#' @return a named list of character matrices
#' @keywords internal
read_grids <- function(path, sheet = NULL) {
  first_bytes <- readBin(path, "raw", 4)
  is_xlsx <- identical(first_bytes, as.raw(c(0x50, 0x4b, 0x03, 0x04)))
  is_xls <- identical(first_bytes, as.raw(c(0xd0, 0xcf, 0x11, 0xe0)))

  if (!is_xlsx && !is_xls) {
    return(list(text = read_text_grid(path)))
  }

  sheets <- readxl::excel_sheets(path)
  if (!is.null(sheet)) {
    sheets <- if (is.numeric(sheet)) sheets[sheet] else intersect(sheets, sheet)
    if (length(sheets) == 0 || anyNA(sheets)) {
      stop("The sheet `", sheet, "` was not found in `", basename(path), "`.", call. = FALSE)
    }
  }

  grids <- lapply(sheets, function(s) {
    grid <- suppressMessages(
      readxl::read_excel(path, sheet = s, col_names = FALSE, col_types = "text", .name_repair = "minimal")
    )
    clean_cells(as.matrix(grid))
  })
  names(grids) <- sheets
  grids
}

read_text_grid <- function(path) {
  bytes <- readBin(path, "raw", file.size(path))
  is_utf16 <- length(bytes) >= 2 &&
    (identical(bytes[1:2], as.raw(c(0xff, 0xfe))) || identical(bytes[1:2], as.raw(c(0xfe, 0xff))))

  has_bom <- length(bytes) >= 3 && identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))
  if (has_bom) bytes <- bytes[-(1:3)]

  if (is_utf16) {
    text <- iconv(list(bytes), "UTF-16", "UTF-8")
  } else {
    text <- rawToChar(bytes[bytes != as.raw(0)])
    if (validUTF8(text)) Encoding(text) <- "UTF-8" else text <- iconv(text, "latin1", "UTF-8")
  }
  lines <- strsplit(text, "\r\n|\n|\r")[[1]]

  ## the delimiter is the first, in this order, that splits half of the lines or more into the same number of fields:
  ## a file split by tabs or semicolons may write its decimals with a comma; what is inside quotes is not counted
  delimiters <- c("\t", ";", ",", "!", "|")
  unquoted <- gsub('"[^"]*"', "", lines)
  filled <- sum(nzchar(trimws(unquoted)))
  share <- vapply(delimiters, function(d) {
    n <- lengths(regmatches(unquoted, gregexpr(d, unquoted, fixed = TRUE)))
    n <- n[n > 0]
    if (length(n) == 0) 0 else max(table(n)) / filled
  }, numeric(1))
  delimiter <- Find(function(d) share[[d]] >= 0.5, delimiters)
  if (is.null(delimiter) && max(share) > 0) delimiter <- delimiters[which.max(share)]

  fields <- if (is.null(delimiter)) {
    strsplit(lines, " +")
  } else {
    ## a delimiter inside quotes is part of the field
    split <- strsplit(lines, delimiter, fixed = TRUE)
    quoted <- grepl('"', lines, fixed = TRUE)
    split[quoted] <- strsplit(lines[quoted], paste0("\\Q", delimiter, '\\E(?=(?:[^"]*"[^"]*")*[^"]*$)'), perl = TRUE)
    split
  }
  n_columns <- max(lengths(fields), 1)
  grid <- t(vapply(fields, function(x) c(x, rep(NA_character_, n_columns - length(x))), character(n_columns)))
  if (n_columns == 1) grid <- matrix(grid, ncol = 1)
  ## quotes around a field, as written by write.csv()
  grid[] <- sub('^\\s*"(.*)"\\s*$', "\\1", grid)

  clean_cells(grid)
}

clean_cells <- function(grid) {
  dimensions <- dim(grid)
  ## replacement characters and non-breaking spaces left by the export, matched as bytes; the pattern is built
  ## from raw bytes so that it does not depend on the locale the package was installed in
  junk <- paste(rawToChar(as.raw(c(0xef, 0xbf, 0xbd))), rawToChar(as.raw(c(0xc2, 0xa0))), sep = "|")
  Encoding(junk) <- "bytes"
  grid <- gsub(junk, "", grid, useBytes = TRUE)
  Encoding(grid) <- "UTF-8"
  grid <- trimws(grid)
  grid[!is.na(grid) & grid == ""] <- NA
  dim(grid) <- dimensions
  grid
}

# cells -----------------------------------------------------------------------

number_pattern <- "^[+-]?(\\d+([.,]\\d*)?|[.,]\\d+)([eE][+-]?\\d+)?$"
clock_pattern <- "^\\d{1,3}:\\d{2}(:\\d{2})?([.,]\\d+)?( ?(min|s|h))?$"

cell_kinds <- function(grid) {
  kinds <- matrix("text", nrow(grid), ncol(grid))
  kinds[is.na(grid)] <- "empty"
  kinds[!is.na(grid) & grepl(number_pattern, grid)] <- "number"
  kinds[!is.na(grid) & grepl(clock_pattern, grid)] <- "clock"
  kinds
}

is_missing_token <- function(x) {
  !is.na(x) & grepl("^(-+|\\.+|na|n/a|nan|null|none|#n/a|\\*+)$", tolower(x))
}

as_number <- function(x) {
  ## a sign of "more than" or "less than", quotes or a stray symbol around a number
  x <- gsub("^['\"<>=~ ]+|['\" ]+$", "", x)
  x[!is.na(x) & !grepl(number_pattern, x)] <- NA
  as.numeric(sub(",", ".", x, fixed = TRUE))
}

# table -----------------------------------------------------------------------

#' Find the data tables of a grid
#'
#' A table is a run of rows that hold mostly numbers. The rows of text right
#' above it are its header: column names, and units when there are any.
#'
#' @param grid A character matrix, as returned by `read_grids()`.
#' @param min_numbers How many numbers a row needs to be a row of data.
#'
#' @return a list with one element per table found
#' @keywords internal
find_blocks <- function(grid, min_numbers = 3) {
  if (length(grid) == 0 || nrow(grid) == 0) return(list())

  kinds <- cell_kinds(grid)
  ## dashes and other rules that separate the header from the data count as empty
  kinds[!is.na(grid) & grepl("^[-=._*~ ]+$", grid)] <- "empty"
  n_numbers <- rowSums(kinds == "number" | kinds == "clock")
  n_filled <- rowSums(kinds != "empty")
  data_rows <- which(n_numbers >= min_numbers & n_numbers / pmax(n_filled, 1) >= 0.5)
  if (length(data_rows) == 0) return(list())

  ## rows of data that are no more than 4 rows apart belong to the same table,
  ## unless a row of names sits between them: that row starts a new table
  names_before <- cumsum(rowSums(kinds == "text") >= 3 & n_numbers == 0)[data_rows]
  run <- cumsum(c(1, diff(data_rows) > 4 | diff(names_before) > 0))
  blocks <- list()

  for (rows in split(data_rows, run)) {
    if (length(rows) < 5) next

    ## columns: the widest group of neighbouring columns that hold data
    used <- colMeans(kinds[rows, , drop = FALSE] != "empty") >= 0.2
    group <- cumsum(c(1, diff(used) != 0)) * used
    widest <- as.numeric(names(which.max(table(group[group > 0]))))
    cols <- which(group == widest)

    starts_with_number <- function(row) {
      filled <- kinds[row, cols][kinds[row, cols] != "empty"]
      length(filled) > 0 && filled[1] %in% c("number", "clock") && sum(kinds[row, cols] == "text") <= 1
    }
    first <- min(rows)
    last <- max(rows)
    while (first > 1 && starts_with_number(first - 1)) first <- first - 1
    while (last < nrow(grid) && starts_with_number(last + 1)) last <- last + 1

    header_rows <- find_header_rows(grid, kinds, cols, first)

    ## a column with a name and no data is still part of the table
    if (length(header_rows) > 0) {
      named <- which(colSums(kinds[header_rows, , drop = FALSE] != "empty") > 0)
      while ((min(cols) - 1) %in% named) cols <- c(min(cols) - 1, cols)
      while ((max(cols) + 1) %in% named) cols <- c(cols, max(cols) + 1)
    }

    header <- read_header(grid[header_rows, cols, drop = FALSE], length(cols))
    body <- grid[first:last, cols, drop = FALSE]

    blocks[[length(blocks) + 1]] <- list(
      body = body,
      names = header$names,
      units = header$units,
      first_row = first,
      rows = first:last,
      cols = cols,
      header_rows = header_rows,
      has_time = any(is_time_name(header$names)) || any(colMeans(cell_kinds(body) == "clock") > 0.6)
    )
  }

  blocks
}

find_header_rows <- function(grid, kinds, cols, first) {
  ## up to 2 empty rows may sit between the header and the data
  above <- first - 1
  skipped <- 0
  while (above >= 1 && skipped < 2 && all(kinds[above, cols] == "empty")) {
    above <- above - 1
    skipped <- skipped + 1
  }
  if (above < 1) return(integer())

  ## header rows hold text, and more text than numbers;
  ## a cell that ends with a colon is a label of participant data, not a column name
  window <- max(1, above - 4):above
  is_text_row <- vapply(window, function(row) {
    k <- kinds[row, cols]
    any(k == "text") && sum(k %in% c("number", "clock")) <= sum(k == "text") && !any(grepl(":$", grid[row, cols]))
  }, logical(1))
  window <- window[rev(cumprod(rev(is_text_row))) == 1]
  if (length(window) == 0) return(integer())

  n_text <- vapply(window, function(row) sum(kinds[row, cols] == "text"), numeric(1))
  if (max(n_text) < 2) return(integer())

  ## the row with the most names, and the rows above it that are about as full
  top <- window[which.max(n_text)]
  while ((top - 1) %in% window && sum(kinds[top - 1, cols] == "text") >= 0.4 * max(n_text)) top <- top - 1

  rows <- top:above
  rows[rowSums(kinds[rows, cols, drop = FALSE] != "empty") > 0]
}

unit_word <- paste0(
  "(---|-|%|#|s|sec|min|h|hh:mm:ss(\\.z|[.,]ms)?|h:mm:ss[.,]ms|min:sec|m?l|mg|g|kg|w|watt|bpm|lpm|kmh|km/h|m/s|m|",
  "mmhg|kpa|mbar|hpa|c|kcal|kj|vol ?%|mmol|deg|ms|mv|db|beat|bt/st|1|b|kp|rpm|d|day|m2|lean|cm|mm|in|lbs?|yrs?|years?)"
)
## a unit may be written in parentheses or brackets: (ml/min), [s]
unit_pattern <- paste0("^#?[([]?", unit_word, "[])]?([ /*.^(]+[([]?", unit_word, "[])]?[])]?)*$")

is_unit <- function(x) {
  ## characters outside ASCII (the degree sign) are left out, so that it works the same in any locale
  ascii <- gsub("[^ -~]", "", x, useBytes = TRUE)
  ## two digits in a row are a value or an ID (S01), not a unit
  !is.na(x) & !grepl("[0-9]{2}", ascii) & grepl(unit_pattern, tolower(gsub("\\(btps\\)|\\(stpd\\)|[0-9^]", "", ascii)))
}

read_header <- function(header, n_columns) {
  if (nrow(header) == 0) {
    return(list(names = paste0("V", seq_len(n_columns)), units = rep(NA_character_, n_columns)))
  }

  ## the row of units is the last row made mostly of units
  mostly_units <- apply(header, 1, function(row) {
    row <- row[!is.na(row)]
    length(row) > 0 && mean(is_unit(row)) >= 0.6
  })
  unit_row <- if (any(mostly_units)) max(which(mostly_units)) else NA
  name_rows <- setdiff(seq_len(nrow(header)), unit_row)
  if (!is.na(unit_row)) name_rows <- name_rows[name_rows < unit_row]
  if (length(name_rows) == 0) name_rows <- 1

  ## the unit without the parentheses or brackets around it
  units <- if (is.na(unit_row)) rep(NA_character_, n_columns) else unname(header[unit_row, ])
  units <- sub("^[([](.*)[])]$", "\\1", units)

  ## STPD and BTPS say how a volume is expressed: they go with the unit, not with the name
  parts <- header[name_rows, , drop = FALSE]
  is_condition <- !is.na(parts) & grepl("^(stpd|btps|atps)$", tolower(parts))
  for (j in which(colSums(is_condition) > 0)) {
    units[j] <- trimws(paste(c(stats::na.omit(units[j]), parts[is_condition[, j], j]), collapse = " "))
  }
  parts[is_condition] <- NA

  ## names split over rows are put back together: "VE/" and "VO2" make "VE/VO2"
  names <- apply(parts, 2, function(x) gsub("([/-]) ", "\\1", paste(x[!is.na(x)], collapse = " ")))
  names[names == ""] <- paste0("V", which(names == ""))

  list(names = unname(names), units = units)
}

unique_names <- function(names, units) {
  ## two columns with the same name are told apart by their unit, then by their position
  repeated <- names %in% names[duplicated(names)]
  with_unit <- repeated & !is.na(units)
  names[with_unit] <- paste0(names[with_unit], " (", units[with_unit], ")")
  make.unique(names, sep = "_")
}

# time ------------------------------------------------------------------------

is_time_name <- function(names) {
  grepl(
    "^(t|time|tempo|zeit|temps|tiempo|tijd|tid|sec|t-ph|hh:mm:ss|t ?[([].*[])]|time ?[([].*[])]|.* time)$",
    tolower(trimws(names))
  )
}

#' Convert a time column to seconds
#'
#' Times written as a clock (`mm:ss`, `hh:mm:ss`) are read as such, whatever
#' the unit says. Numbers are read from their unit and their size: fractions
#' of a day (how Excel stores time), minutes, milliseconds or seconds.
#'
#' @param x The time column, as character.
#' @param unit The unit written in the file for this column, or `NA`.
#' @param name The name of the column.
#'
#' @return a list with `seconds` and `kind`, the format that was recognised
#' @keywords internal
time_to_seconds <- function(x, unit, name) {
  is_clock <- !is.na(x) & grepl(clock_pattern, x)
  unit <- tolower(ifelse(is.na(unit), "", unit))

  if (mean(is_clock[!is.na(x)]) > 0.6) {
    parts <- strsplit(sub(",", ".", sub(" ?(min|s|h)$", "", x), fixed = TRUE), ":")
    seconds <- vapply(parts, function(p) {
      p <- suppressWarnings(as.numeric(p))
      if (anyNA(p) || length(p) < 2) return(NA_real_)
      if (length(p) == 2) p[1] * 60 + p[2] else p[1] * 3600 + p[2] * 60 + p[3]
    }, numeric(1))
    seconds[!is_clock] <- NA
    return(list(seconds = seconds, kind = "clock"))
  }

  value <- as_number(x)
  if (all(is.na(value))) return(list(seconds = value, kind = "not a time"))
  largest <- max(value, na.rm = TRUE)
  has_decimals <- any(value %% 1 != 0, na.rm = TRUE)

  if (grepl("min:sec", unit) && largest < 5 && has_decimals) {
    ## minutes and seconds typed into Excel as hours and minutes
    list(seconds = value * 1440, kind = "fraction of a day, read as mm:ss")
  } else if (largest < 0.5) {
    list(seconds = value * 86400, kind = "fraction of a day")
  } else if (grepl("^#?(min|mins|minutes?)\\.?$", unit) || grepl("[([] ?min", tolower(name))) {
    list(seconds = value * 60, kind = "minutes")
  } else if (unit == "ms" || grepl("[([] ?ms[])]", tolower(name))) {
    list(seconds = value / 1000, kind = "milliseconds")
  } else if (unit == "" && has_decimals && stats::median(diff(value[!is.na(value)])) <= 0.5 && largest < 180) {
    ## breaths half a unit apart or closer are not breaths in seconds
    list(seconds = value * 60, kind = "minutes (guessed from the values)")
  } else {
    list(seconds = value, kind = "seconds")
  }
}

## Whether the values of a column rise through the test, as a time does: once restarts are taken out, they almost
## never go down and they end higher than they start. A clock in whole seconds repeats a second when two breaths fall
## in it, so a column named as a time may stay level from one row to the next; any other column (`strict`) must go up
## from nearly every row to the next, so that a level counter such as a cumulative energy is not taken for the time
rises <- function(x, unit, name, strict = FALSE) {
  if (mean(is.na(as_number(x)) & !grepl(clock_pattern, x)) > 0.5) return(FALSE)
  seconds <- suppressWarnings(time_to_seconds(x, unit, name)$seconds)
  steps <- diff(cumulative_time(seconds[!is.na(seconds)]))
  length(steps) >= 10 && mean(steps >= 0) >= 0.98 && sum(steps) > 0 && (!strict || mean(steps > 0) >= 0.9)
}

## The time restarts when it drops by more than half and by more than 20 s
restarts <- function(seconds) {
  previous <- c(NA, seconds[-length(seconds)])
  !is.na(previous) & seconds < previous * 0.5 & previous - seconds > 20
}

cumulative_time <- function(seconds) {
  previous <- c(NA, seconds[-length(seconds)])
  seconds + cumsum(ifelse(restarts(seconds), previous, 0))
}

# events ----------------------------------------------------------------------

#' Events listed below the data table
#'
#' Some devices list the events of the test (a change of work rate, a rating
#' of perceived exertion) under the heading "Events" below the table, as a
#' time followed by a label.
#'
#' @param grid The grid of the sheet that holds the table.
#' @param last_row The last row of the table.
#'
#' @return a data frame with the columns `time` (as written in the file) and `label`
#' @keywords internal
events_below <- function(grid, last_row) {
  none <- data.frame(time = character(), label = character())
  if (last_row >= nrow(grid)) return(none)

  rows <- (last_row + 1):nrow(grid)
  heading <- rows[rowSums(!is.na(grid[rows, , drop = FALSE]) & grepl(
    "^events?:?$", tolower(grid[rows, , drop = FALSE])
  )) > 0]
  if (length(heading) == 0 || heading[1] == nrow(grid)) return(none)

  ## the list goes on while a row starts with a time followed by a label
  kinds <- cell_kinds(grid)
  time <- character()
  label <- character()
  for (row in (heading[1] + 1):nrow(grid)) {
    filled <- which(kinds[row, ] != "empty")
    is_event <- length(filled) >= 2 && kinds[row, filled[1]] %in% c("number", "clock") &&
      kinds[row, filled[2]] == "text"
    if (!is_event) break
    time <- c(time, grid[row, filled[1]])
    label <- c(label, paste(grid[row, filled[-1]], collapse = " "))
  }

  data.frame(time = time, label = label)
}

# metadata --------------------------------------------------------------------

## labels are matched as bytes, so that it works the same in any locale:
## `.{2}` stands for a letter with an accent or an umlaut
metadata_labels <- c(
  id = "^(id ?(code|nr|1)?|id-nr\\.?|identification|identifikation|file number)$",
  last_name = "^(last ?name|name|nachname|nom|cognome|surname)$",
  first_name = "^(first ?name|vorname|pr(e|.{2})nom|nome)$",
  sex = "^(sex|gender|geschlecht|sexe|sesso)$",
  age = "^(age|alter|(a|.{2})ge|et(a|.{2}))$",
  birth_date = "^(d\\.?o\\.?b\\.?|date of birth|birth ?date|geburtsdatum|date de naissance)",
  height = "^(height|gr(o|.{2})(ss|.{2})e|taille|altezza|statura)$",
  weight = "^(weight|body mass|gewicht|poids|peso)$",
  test_date = "^(test date|date|datum|measurement date)$",
  test_time = "^(test time|time|messzeit|measurement time|startzeit|start time)$",
  duration = "^(duration|dauer|test duration)$",
  pressure = "^(barometric press(\\.|ure)?|baro\\. pressure|pressure|luftdruck|ambient air pressure|pb)$",
  temperature = "^(ambient temp(erature)?|temperature|temperatur|insp\\. temp\\.?|ambient air temperature)$",
  humidity = "^(ambient relative humidity|humidity|rh|luftfeuchtigkeit|insp\\. humidity|ambient air humidity)$",
  device = "^(cpet device|ger(a|.{2})tetyp|spiroergometrieger(a|.{2})t|measurement device)$",
  protocol = "^(protocol|test type|test degree|exercise device|ergometer)$"
)

metadata_field <- function(label) {
  ## the label without its unit and without the colon at the end
  label <- gsub("\\([^)]*\\)", "", tolower(label))
  label <- trimws(sub("[;:].*$", "", label))
  match <- which(vapply(metadata_labels, function(pattern) grepl(pattern, label, useBytes = TRUE), logical(1)))
  if (length(match) == 0) NA_character_ else names(metadata_labels)[match[1]]
}

excel_date_time <- function(field, value) {
  ## Excel stores a date as days since 1899-12-30 and a time as a fraction of a day
  number <- suppressWarnings(as.numeric(value))
  if (is.na(number)) return(value)
  ## Excel gives 70.1 as 70.099999999999994
  value <- format(number, digits = 7)
  if (field %in% c("test_date", "birth_date") && number > 10000 && number < 80000) {
    return(format(as.Date(floor(number), origin = "1899-12-30")))
  }
  if (field %in% c("test_time", "duration") && number > 0 && number < 1) {
    seconds <- round(number * 86400)
    return(sprintf("%02d:%02d:%02d", seconds %/% 3600, seconds %% 3600 %/% 60, seconds %% 60))
  }
  value
}

#' Collect participant, environment and test information
#'
#' Looks at the cells outside the data tables for a known label followed by
#' its value, either in the next cells of the row or after a colon in the same
#' cell. Values are returned as they are written in the file.
#'
#' @param grids The grids returned by `read_grids()`.
#' @param tables The tables returned by `find_blocks()`, with their sheet.
#'
#' @return a data frame with the columns `field`, `value`, `unit` and `label`
#' @keywords internal
harvest_metadata <- function(grids, tables) {
  found <- list()

  for (s in names(grids)) {
    grid <- grids[[s]]
    if (length(grid) == 0) next

    in_table <- matrix(FALSE, nrow(grid), ncol(grid))
    for (table in tables) {
      if (table$sheet == s) in_table[c(table$header_rows, table$rows), table$cols] <- TRUE
    }

    kinds <- cell_kinds(grid)
    is_text <- kinds == "text" & !in_table
    labels <- which(is_text & nchar(grid) < 60, arr.ind = TRUE)

    ## a cell is a label when it ends with a colon, is a known label,
    ## or sits in a column of labels (a column of text that holds a known label)
    is_known <- matrix(FALSE, nrow(grid), ncol(grid))
    is_known[is_text] <- !is.na(vapply(grid[is_text], metadata_field, character(1)))
    filled <- colSums(kinds != "empty" & !in_table)
    label_column <- filled >= 3 & colSums(is_text) >= 0.9 * filled & colSums(is_known) > 0
    is_label <- is_text & (is_known | grepl(":$", grid) | matrix(label_column, nrow(grid), ncol(grid), byrow = TRUE))

    for (i in seq_len(nrow(labels))) {
      row <- labels[i, 1]
      col <- labels[i, 2]
      cell <- grid[row, col]
      value <- NA_character_

      ## "label: value" in one cell
      if (grepl("^[^:]{2,40}:\\s*\\S", cell)) {
        value <- sub("^[^:]*:\\s*", "", cell)
        cell <- sub(":.*$", "", cell)
      }
      field <- metadata_field(cell)
      if (is.na(field) || field %in% names(found)) next

      ## the value is the next filled cell of the row, no more than 3 columns away,
      ## unless that cell is a label: then the value was left empty in the file
      after <- which(!is.na(grid[row, ]) & seq_len(ncol(grid)) > col & !in_table[row, ])
      if (is.na(value) && length(after) > 0 && after[1] - col <= 3 && !is_label[row, after[1]]) {
        value <- grid[row, after[1]]
      }
      ## a unit on its own means that the value was left empty in the file ("M" can be a sex)
      if (is.na(value) || (field != "sex" && is_unit(value))) next

      ## the unit is written after the number, in the cell that follows, or in the label
      unit <- NA_character_
      number_and_unit <- regmatches(value, regexec("^([+-]?[0-9]+[.,]?[0-9]*) ?([^0-9 ].*)$", value))[[1]]
      unit_in_label <- regmatches(cell, regexec("[(;] ?([^();]+)\\)?:?$", cell))[[1]]
      if (length(number_and_unit) == 3 && is_unit(number_and_unit[3])) {
        value <- number_and_unit[2]
        unit <- number_and_unit[3]
      } else if (length(after) > 1 && is_unit(grid[row, after[2]]) && kinds[row, after[1]] == "number") {
        unit <- grid[row, after[2]]
      } else if (length(unit_in_label) == 2) {
        unit <- unit_in_label[2]
      }

      found[[field]] <- data.frame(field = field, value = excel_date_time(field, value), unit = unit, label = cell)
    }
  }

  if (length(found) == 0) {
    return(data.frame(field = character(), value = character(), unit = character(), label = character()))
  }
  metadata <- do.call(rbind, found)
  rownames(metadata) <- NULL
  metadata
}

## names of the columns that hold the conditions of the room, without their unit
environment_columns <- c(
  temperature = "^((amb|env)[a-z. ]*temp[a-z. ]*|ambtemp[a-z0-9]*|temp(erature)?)$",
  pressure = "^(pb|bp|barometric|baro[a-z.]* ?press[a-z. ]*|(amb|env)[a-z. ]*press[a-z. ]*)$",
  humidity = "^(rh|humidity|(amb|env|rel)[a-z. ]*hum[a-z. ]*)$"
)

#' Environment data given for every row
#'
#' Some devices write the temperature, pressure and humidity of the room in a
#' column of the table, not beside it. When the file has no such information
#' elsewhere, the median of the column is added to the metadata.
#'
#' @param metadata The metadata found by `harvest_metadata()`.
#' @param data The data read from the file.
#' @param units The units of the columns of `data`.
#'
#' @return `metadata`, with one more row per field found
#' @keywords internal
environment_from_columns <- function(metadata, data, units) {
  name <- gsub("_", " ", trimws(gsub("\\(.*\\)", "", tolower(names(data)))))

  for (field in setdiff(names(environment_columns), metadata$field)) {
    for (j in which(grepl(environment_columns[[field]], name))) {
      values <- data[[j]]
      if (!is.numeric(values) || all(is.na(values))) next

      ## the conditions of the room hardly change during a test:
      ## a column that varies is something else (blood pressure, for example)
      middle <- stats::median(values, na.rm = TRUE)
      if (diff(range(values, na.rm = TRUE)) > max(1, 0.05 * abs(middle))) next

      unit <- units[[names(data)[j]]]
      unit_in_name <- regmatches(names(data)[j], regexec("\\(([^()]+)\\)$", names(data)[j]))[[1]]
      if (is.na(unit) && length(unit_in_name) == 2) unit <- unit_in_name[2]

      metadata <- rbind(
        metadata,
        data.frame(field = field, value = format(middle, digits = 6), unit = unit, label = names(data)[j])
      )
      break
    }
  }

  metadata
}
