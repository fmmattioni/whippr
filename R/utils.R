## Checks and small helpers shared by the analyses

## The data must come from read_data()
check_read_data <- function(.data) {
  if (is.null(attr(.data, "read_data"))) {
    stop("You need to read your data with `read_data()` first.", call. = FALSE)
  }
}

## An incremental test must be normalized first
check_normalized <- function(.data) {
  if (is.null(attr(.data, "normalized"))) {
    stop(
      "It looks like you did not normalize your incremental data. Did you forget to use `incremental_normalize()`?",
      call. = FALSE
    )
  }
}

## Every column named (NULL is skipped) must be in the data
check_columns <- function(.data, columns) {
  unknown <- setdiff(unlist(columns), names(.data))
  if (length(unknown) > 0) {
    stop("It looks like the column ", paste(unknown, collapse = ", "), " does not exist.", call. = FALSE)
  }
}

## The breaths that were kept: those not flagged as outliers by `detect_outliers()` or by hand
kept_rows <- function(.data) {
  if ("outlier" %in% names(.data)) !(.data$outlier %in% TRUE) else rep(TRUE, nrow(.data))
}

## A column with the breaths flagged as outliers set to missing
without_outliers <- function(.data, column) {
  values <- .data[[column]]
  values[!kept_rows(.data)] <- NA
  values
}

## A heart rate column with 0 as missing (some carts write zeros when no chest strap was worn); NULL when the
## column is not given, not in the data, or has no heart rate at all
heart_rate_values <- function(.data, column) {
  if (is.null(column) || !column %in% names(.data)) return(NULL)
  values <- .data[[column]]
  values[values <= 0] <- NA
  if (all(is.na(values))) NULL else values
}

## A gas column must exist and be absolute: a value per kg would give the volumes in L/kg
check_vo2_column <- function(.data, vo2_column) {
  check_columns(.data, vo2_column)
  if (grepl("kg", tolower(unit_of(.data, vo2_column)))) {
    stop("`", vo2_column, "` is per kg: give the column of absolute values.", call. = FALSE)
  }
}

## The kept breaths of the steps of a step test: the time, the columns asked for (named as in `columns`) and the work
## rate of each step
step_breaths <- function(.data, columns) {
  values <- as.data.frame(.data)[columns]
  names(values) <- names(columns)
  breaths <- data.frame(time = .data[[attr(.data, "time_column")]], values, check.names = FALSE)
  if ("step_work_rate" %in% names(.data)) breaths$work_rate <- .data$step_work_rate
  breaths[.data$protocol_phase %in% "step" & kept_rows(.data), , drop = FALSE]
}

## A VO2 typed by hand must be in the unit of the VO2 column: below 20 it is L/min, above it is mL/min
check_vo2_unit <- function(value, .data, vo2_column, name) {
  value <- value[!is.na(value)]
  litres <- in_litres(.data, vo2_column)
  if (length(value) > 0 && any((abs(value) < 20) != litres)) {
    stop(
      "`", name, "` must be in the unit of `", vo2_column, "` (", if (litres) "L/min" else "mL/min", ").",
      call. = FALSE
    )
  }
}

## A value of VO2 for a label, without decimals in mL/min
vo2_with_unit <- function(x, unit) {
  trimws(paste(formatC(x, format = "f", digits = if (abs(x) < 20) 2 else 0, big.mark = ","), unit))
}

## A number for a label, with three significant digits
number <- function(x) trimws(formatC(x, digits = 3, format = "fg", big.mark = ","))
