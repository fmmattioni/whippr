#' Fat and carbohydrate oxidation
#'
#' Calculates the rates of fat and carbohydrate oxidation and the energy expenditure from VO2 and VCO2 (indirect
#' calorimetry).
#'
#' @param .data A data frame with the VO2 and the VCO2, for example the data retrieved from `read_data()`, or
#' averages of them.
#' @param vo2_column,vco2_column The names (quoted) of the columns containing the oxygen uptake and the carbon
#' dioxide output, both in L/min or both in mL/min (not per kg). Default to `"VO2"` and `"VCO2"`.
#' @param equation The equations: `"jeukendrup"` (the default), `"frayn"` or `"peronnet"`. See `Details`.
#' @param intensity For `equation = "jeukendrup"`: `"moderate"` (the default) for exercise at 50 to 75% of VO2max,
#' or `"low"` for 40 to 50%.
#' @param urinary_nitrogen The urinary nitrogen excretion, in g/day, from which protein oxidation is taken into
#' account. Default to `NULL`: protein oxidation is taken as negligible, as is usual during exercise (Jeukendrup and
#' Wallis, 2005). The equations of `"peronnet"` have no protein term.
#'
#' @details
#' With VO2 and VCO2 in L/min and `n` the urinary nitrogen excretion in g/min (`urinary_nitrogen` / 1440), the rates
#' in g/min are:
#'
#' | `equation` | Carbohydrate | Fat |
#' |---|---|---|
#' | `"jeukendrup"`, moderate | 4.210 VCO2 - 2.962 VO2 - 2.37 n | 1.695 VO2 - 1.701 VCO2 - 1.77 n |
#' | `"jeukendrup"`, low | 4.344 VCO2 - 3.061 VO2 - 2.37 n | 1.695 VO2 - 1.701 VCO2 - 1.77 n |
#' | `"frayn"` | 4.55 VCO2 - 3.21 VO2 - 2.87 n | 1.67 VO2 - 1.67 VCO2 - 1.92 n |
#' | `"peronnet"` | 4.585 VCO2 - 3.226 VO2 | 1.695 VO2 - 1.701 VCO2 |
#'
#' The equations differ in the carbohydrate they assume to be oxidised. Frayn (1983) and Peronnet and Massicotte (1991)
#' count all of it as glucose, as most equations made for rest do (Jeukendrup and Wallis, 2005). Jeukendrup and Wallis
#' (2005) derived theirs for exercise: 20% glucose and 80% muscle glycogen at moderate to high intensity, and half of
#' each at low intensity. The equations of Peronnet and Massicotte are taken from the table of Jeukendrup and Wallis
#' (2005). The nitrogen term of carbohydrate of Jeukendrup and Wallis (2005) is 2.37 n in their Table 3; their Table 5
#' and equation 11 print 0.40 n, the term of their equation 10 before it is divided by the factor of carbohydrate
#' (0.40 / 0.168 = 2.38), as the other terms are. whippr uses 2.37.
#'
#' The energy expenditure is the energy of the two: 9.75 kcal per gram of fat, and per gram of carbohydrate 4.07
#' kcal (moderate), 3.95 kcal (low) or 3.74 kcal (glucose, `"frayn"`) (Jeukendrup and Wallis, 2005). With
#' `"peronnet"` a gram of glucose gives 3.868 kcal (Peronnet and Massicotte, 1991, Table 1), so that a litre of oxygen
#' gives the energy of their table: from 4.851 kcal at an RER of 0.704 (fat alone) to 5.189 kcal at 0.996 (glucose
#' alone).
#'
#' **When the numbers stop being valid.** The calculation takes all the CO2 that is breathed out to come from
#' oxidation. During hard exercise CO2 also comes from the buffering of acid by bicarbonate, which makes fat
#' oxidation look lower and carbohydrate oxidation higher than they are: from about 75% of VO2max the calculation
#' may not be accurate (Jeukendrup and Wallis, 2005). The equations hold from fat alone, at a respiratory exchange
#' ratio of about 0.705, to carbohydrate alone, at about 1 (0.9965 with `"jeukendrup"` and `"peronnet"`, 1 with
#' `"frayn"`). Outside that range VCO2 is taken as the nearest end of it. Above it, fat oxidation is zero, as is
#' commonly done (Robles-Gonzalez et al., 2021), and carbohydrate oxidation is what the VO2 can burn: the extra CO2
#' is not counted as carbohydrate. Below it, carbohydrate oxidation is zero and fat oxidation is what the VO2 can
#' burn. The `rer` column keeps the measured ratio: look at it.
#'
#' @return `.data` with the columns `rer` (VCO2 over VO2), `fat_oxidation` and `carbohydrate_oxidation` (g/min),
#' `energy_expenditure` (kcal/min) and `fat_energy` (the percentage of the energy that comes from fat).
#'
#' @references
#' Frayn, K. N. (1983). Calculation of substrate oxidation rates in vivo from gaseous exchange. Journal of Applied
#' Physiology, 55(2), 628-634. \doi{10.1152/jappl.1983.55.2.628}
#'
#' Jeukendrup, A. E., & Wallis, G. A. (2005). Measurement of substrate oxidation during exercise by means of gas
#' exchange measurements. International Journal of Sports Medicine, 26(Suppl 1), S28-S37. \doi{10.1055/s-2004-830512}
#'
#' Peronnet, F., & Massicotte, D. (1991). Table of nonprotein respiratory quotient: an update. Canadian Journal of
#' Sport Sciences, 16(1), 23-29.
#'
#' Robles-Gonzalez, L., Gutierrez-Hellin, J., Aguilar-Navarro, M., Ruiz-Moreno, C., Munoz, A., Del-Coso, J., Ruiz, J.
#' R., & Amaro-Gahete, F. J. (2021). Inter-day reliability of resting metabolic rate and maximal fat oxidation during
#' exercise in healthy men using the Ergostik gas analyzer. Nutrients, 13(12), 4308. \doi{10.3390/nu13124308}
#'
#' @export
#'
#' @examples
#' df <- read_data(system.file("ramp_cosmed.xlsx", package = "whippr"))
#' oxidation <- substrate_oxidation(df)
#' oxidation[c("t", "rer", "fat_oxidation", "carbohydrate_oxidation", "energy_expenditure")]
#'
#' ## the worked example of Jeukendrup and Wallis (2005):
#' ## 2.07 g/min of carbohydrate and 0.41 g/min of fat
#' substrate_oxidation(data.frame(VO2 = 2.5, VCO2 = 2.25))
substrate_oxidation <- function(
  .data,
  vo2_column = "VO2",
  vco2_column = "VCO2",
  equation = c("jeukendrup", "frayn", "peronnet"),
  intensity = c("moderate", "low"),
  urinary_nitrogen = NULL
) {
  equation <- match.arg(equation)
  intensity <- match.arg(intensity)
  if (!is.data.frame(.data)) {
    stop("`.data` must be a data frame with the VO2 and the VCO2.", call. = FALSE)
  }
  check_vo2_column(.data, vo2_column)
  check_vo2_column(.data, vco2_column)
  check_urinary_nitrogen(urinary_nitrogen)
  if (!is.null(urinary_nitrogen) && equation == "peronnet") {
    warning(
      "The equations of Peronnet and Massicotte (1991) have no protein term: `urinary_nitrogen` is not used.",
      call. = FALSE
    )
  }
  ## the equations are for L/min, and the nitrogen for g/min
  per_litre <- if (in_litres(.data, vo2_column)) 1 else 1000
  vo2 <- .data[[vo2_column]] / per_litre
  vco2 <- .data[[vco2_column]] / per_litre
  nitrogen <- if (is.null(urinary_nitrogen)) 0 else urinary_nitrogen / 1440

  set <- if (equation == "jeukendrup" && intensity == "low") "jeukendrup_low" else equation
  coefficient <- substrate_equations[[set]]
  ## VCO2 is held between fat alone and carbohydrate alone, the ratios at which each equation reaches zero
  oxidised <- pmin(
    pmax(vco2, coefficient[["cho_vo2"]] / coefficient[["cho_vco2"]] * vo2),
    coefficient[["fat_vo2"]] / coefficient[["fat_vco2"]] * vo2
  )
  carbohydrate <- coefficient[["cho_vco2"]] * oxidised - coefficient[["cho_vo2"]] * vo2 -
    coefficient[["cho_n"]] * nitrogen
  fat <- coefficient[["fat_vo2"]] * vo2 - coefficient[["fat_vco2"]] * oxidised - coefficient[["fat_n"]] * nitrogen
  ## the protein terms can take a rate below zero, which is not an oxidation rate
  fat <- pmax(fat, 0)
  carbohydrate <- pmax(carbohydrate, 0)
  fat_energy <- fat_kcal * fat
  energy <- fat_energy + coefficient[["cho_kcal"]] * carbohydrate

  .data$rer <- vco2 / vo2
  .data$fat_oxidation <- fat
  .data$carbohydrate_oxidation <- carbohydrate
  .data$energy_expenditure <- energy
  .data$fat_energy <- 100 * fat_energy / energy
  .data
}

#' Fat and carbohydrate used in a bout
#'
#' Adds up the fat and the carbohydrate oxidised, and the energy spent, over a bout of exercise or a period of rest,
#' from the rates of [substrate_oxidation()].
#'
#' @param .data The result of [substrate_oxidation()] on data read by [read_data()], so that it has a time column.
#' @param from,to The start and the end of the bout, in seconds. Default to `NULL`: from the first to the last row.
#'
#' @details
#' Each rate is integrated over time: the area under it, made of a trapezoid between every two rows that follow each
#' other. A gap in the data, such as the breaths left out by [detect_outliers()], is bridged by a straight line. The
#' bout runs from the first to the last row between `from` and `to`.
#'
#' **When the numbers are valid.** The totals are only as good as the rates. The rates take all the CO2 that is
#' breathed out to come from oxidation, which holds in a steady state, when the bicarbonate pool is stable, and not
#' when acid is buffered during hard exercise: from about 75% of VO2max the calculation may not be accurate
#' (Jeukendrup and Wallis, 2005). When VCO2 is above VO2 (a respiratory exchange ratio above 1) fat oxidation is
#' zero and the extra CO2 is not counted (see [substrate_oxidation()]). Look at the `rer` of the result.
#'
#' @return a [tibble][tibble::tibble-package] with one row: `duration` (min), `fat` and `carbohydrate` (g),
#' `energy` (kcal), `fat_energy` (the percentage of the energy that came from fat) and `rer` (the mean respiratory
#' exchange ratio, weighted by time).
#'
#' @references
#' Jeukendrup, A. E., & Wallis, G. A. (2005). Measurement of substrate oxidation during exercise by means of gas
#' exchange measurements. International Journal of Sports Medicine, 26(Suppl 1), S28-S37. \doi{10.1055/s-2004-830512}
#'
#' @export
#'
#' @examples
#' df <- read_data(system.file("example_cosmed.xlsx", package = "whippr"))
#' ## the last three minutes of the first moderate bout, which starts at 360 s
#' df |>
#'   substrate_oxidation() |>
#'   substrate_totals(from = 540, to = 720)
substrate_totals <- function(.data, from = NULL, to = NULL) {
  rates <- c("rer", "fat_oxidation", "carbohydrate_oxidation", "energy_expenditure")
  time_column <- attr(.data, "time_column")
  if (!all(rates %in% names(.data)) || is.null(time_column)) {
    stop("`.data` must be the result of `substrate_oxidation()` on data read by `read_data()`.", call. = FALSE)
  }
  time <- .data[[time_column]]
  usable <- !is.na(time) & stats::complete.cases(as.data.frame(.data)[rates]) & kept_rows(.data)
  from <- max(if (is.null(from)) -Inf else from, min(time[usable]))
  to <- min(if (is.null(to)) Inf else to, max(time[usable]))
  if (sum(usable & time >= from & time <= to) < 2) {
    stop("There are fewer than two rows between `from` and `to`.", call. = FALSE)
  }
  ## the area under each rate per minute, in time order, from `from` to `to`
  totals <- lapply(.data[rates], function(rate) area_under(time[usable], rate[usable], from, to))
  duration <- (to - from) / 60
  tibble::tibble(
    duration = duration,
    fat = totals$fat_oxidation,
    carbohydrate = totals$carbohydrate_oxidation,
    energy = totals$energy_expenditure,
    fat_energy = 100 * fat_kcal * totals$fat_oxidation / totals$energy_expenditure,
    rer = totals$rer / duration
  )
}

## The energy of a gram of fat, in kcal (Jeukendrup and Wallis, 2005, table 5)
fat_kcal <- 9.75

## Per L/min of VCO2 and VO2 and per g/min of urinary nitrogen, and the energy of a gram of the carbohydrate
## that each set assumes (Jeukendrup and Wallis, 2005, tables 1, 3 and 5, with the nitrogen term of carbohydrate of
## table 3; Frayn, 1983, equations 5 and 6; Peronnet and Massicotte, 1991, table 1)
substrate_equations <- list(
  jeukendrup = c(
    cho_vco2 = 4.210, cho_vo2 = 2.962, cho_n = 2.37, fat_vo2 = 1.695, fat_vco2 = 1.701, fat_n = 1.77, cho_kcal = 4.07
  ),
  jeukendrup_low = c(
    cho_vco2 = 4.344, cho_vo2 = 3.061, cho_n = 2.37, fat_vo2 = 1.695, fat_vco2 = 1.701, fat_n = 1.77, cho_kcal = 3.95
  ),
  frayn = c(
    cho_vco2 = 4.55, cho_vo2 = 3.21, cho_n = 2.87, fat_vo2 = 1.67, fat_vco2 = 1.67, fat_n = 1.92, cho_kcal = 3.74
  ),
  peronnet = c(
    cho_vco2 = 4.585, cho_vo2 = 3.226, cho_n = 0, fat_vo2 = 1.695, fat_vco2 = 1.701, fat_n = 0, cho_kcal = 3.868
  )
)

## The urinary nitrogen excretion, in g/day: NULL, 0, or a number from 1 to 50 (50 g is the nitrogen of about 300 g
## of protein; a number below 1 is likely in g/min)
check_urinary_nitrogen <- function(urinary_nitrogen) {
  if (is.null(urinary_nitrogen)) return(invisible())
  if (!is.numeric(urinary_nitrogen) || length(urinary_nitrogen) != 1 || is.na(urinary_nitrogen) ||
        !(urinary_nitrogen == 0 || (urinary_nitrogen >= 1 && urinary_nitrogen <= 50))) {
    stop("`urinary_nitrogen` must be one number of g/day, from 1 to 50: check its unit.", call. = FALSE)
  }
}
