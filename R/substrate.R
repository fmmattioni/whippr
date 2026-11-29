#' Fat and carbohydrate oxidation
#'
#' Calculates the rates of fat and carbohydrate oxidation and the energy expenditure from VO2 and VCO2 (indirect
#' calorimetry).
#'
#' @param .data A data frame with the VO2 and the VCO2, for example the data retrieved from `read_data()`, or
#' averages of them.
#' @param vo2_column,vco2_column The names (quoted) of the columns containing the oxygen uptake and the carbon
#' dioxide output, both in L/min or both in mL/min. Default to `"VO2"` and `"VCO2"`.
#' @param equation The equations: `"jeukendrup"` (the default), `"frayn"` or `"peronnet"`. See `Details`.
#' @param intensity For `equation = "jeukendrup"`: `"moderate"` (the default) for exercise at 50 to 75% of VO2max,
#' or `"low"` for 40 to 50%.
#' @param nitrogen The urinary nitrogen excretion, in g/min, from which protein oxidation is taken into account.
#' Default to `0`: protein oxidation is taken as negligible, as is usual during exercise (Jeukendrup and Wallis,
#' 2005).
#'
#' @details
#' With VO2 and VCO2 in L/min and `n` the urinary nitrogen excretion in g/min, the rates in g/min are:
#'
#' | `equation` | Carbohydrate | Fat |
#' |---|---|---|
#' | `"jeukendrup"`, moderate | 4.210 VCO2 - 2.962 VO2 - 0.40 n | 1.695 VO2 - 1.701 VCO2 - 1.77 n |
#' | `"jeukendrup"`, low | 4.344 VCO2 - 3.061 VO2 - 0.40 n | 1.695 VO2 - 1.701 VCO2 - 1.77 n |
#' | `"frayn"` | 4.55 VCO2 - 3.21 VO2 - 2.87 n | 1.67 VO2 - 1.67 VCO2 - 1.92 n |
#' | `"peronnet"` | 4.585 VCO2 - 3.226 VO2 | 1.695 VO2 - 1.701 VCO2 |
#'
#' The equations differ in the carbohydrate they assume to be oxidised. Frayn (1983) and Peronnet and Massicotte
#' (1991) assume glucose, as at rest. Jeukendrup and Wallis (2005) derived theirs for exercise: 20% glucose and 80%
#' muscle glycogen at moderate to high intensity, and half of each at low intensity. The equations of Peronnet and
#' Massicotte are taken from the table of Jeukendrup and Wallis (2005).
#'
#' The energy expenditure is the energy of the two: 9.75 kcal per gram of fat, and per gram of carbohydrate 4.07
#' kcal (moderate), 3.95 kcal (low) or 3.74 kcal (glucose) (Jeukendrup and Wallis, 2005).
#'
#' **When the numbers stop being valid.** The calculation takes all the CO2 that is breathed out to come from
#' oxidation. During hard exercise CO2 also comes from the buffering of acid by bicarbonate, which makes fat
#' oxidation look lower and carbohydrate oxidation higher than they are: from about 75% of VO2max the calculation
#' may not be accurate (Jeukendrup and Wallis, 2005). When VCO2 is above VO2 (a respiratory exchange ratio above
#' 1) the fat equation gives a negative rate, which is set to zero, as is commonly done (Robles-Gonzalez et al.,
#' 2021). Look at the `rer` column.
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
#' Sport Sciences, 16, 23-29.
#'
#' Robles-Gonzalez, L., Gutierrez-Hellin, J., Aguilar-Navarro, M., Ruiz-Moreno, C., Munoz, A., Del-Coso, J., Ruiz, J.
#' R., & Amaro-Gahete, F. J. (2021). Inter-day reliability of resting metabolic rate and maximal fat oxidation during
#' exercise in healthy men using the Ergostik gas analyzer. Nutrients, 13, 4308. \doi{10.3390/nu13124308}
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
  nitrogen = 0
) {
  equation <- match.arg(equation)
  intensity <- match.arg(intensity)
  if (!is.data.frame(.data)) {
    stop("`.data` must be a data frame with the VO2 and the VCO2.", call. = FALSE)
  }
  unknown <- setdiff(c(vo2_column, vco2_column), names(.data))
  if (length(unknown) > 0) {
    stop("It looks like the column ", paste(unknown, collapse = ", "), " does not exist.", call. = FALSE)
  }
  ## the equations are for L/min
  per_litre <- if (in_litres(.data, vo2_column)) 1 else 1000
  vo2 <- .data[[vo2_column]] / per_litre
  vco2 <- .data[[vco2_column]] / per_litre

  set <- if (equation == "jeukendrup" && intensity == "low") "jeukendrup_low" else equation
  coefficient <- substrate_equations[[set]]
  carbohydrate <- coefficient[["cho_vco2"]] * vco2 - coefficient[["cho_vo2"]] * vo2 - coefficient[["cho_n"]] * nitrogen
  fat <- coefficient[["fat_vo2"]] * vo2 - coefficient[["fat_vco2"]] * vco2 - coefficient[["fat_n"]] * nitrogen
  ## a negative rate is not an oxidation rate: fat when VCO2 is above VO2, carbohydrate at a ratio below 0.7
  fat <- pmax(fat, 0)
  carbohydrate <- pmax(carbohydrate, 0)
  fat_energy <- 9.75 * fat
  energy <- fat_energy + coefficient[["cho_kcal"]] * carbohydrate

  .data$rer <- vco2 / vo2
  .data$fat_oxidation <- fat
  .data$carbohydrate_oxidation <- carbohydrate
  .data$energy_expenditure <- energy
  .data$fat_energy <- 100 * fat_energy / energy
  .data
}

## Per L/min of VCO2 and VO2 and per g/min of urinary nitrogen, and the energy of a gram of the carbohydrate
## that each set assumes (Jeukendrup and Wallis, 2005, tables 1, 3 and 5; Frayn, 1983, equations 5 and 6)
substrate_equations <- list(
  jeukendrup = c(
    cho_vco2 = 4.210, cho_vo2 = 2.962, cho_n = 0.40, fat_vo2 = 1.695, fat_vco2 = 1.701, fat_n = 1.77, cho_kcal = 4.07
  ),
  jeukendrup_low = c(
    cho_vco2 = 4.344, cho_vo2 = 3.061, cho_n = 0.40, fat_vo2 = 1.695, fat_vco2 = 1.701, fat_n = 1.77, cho_kcal = 3.95
  ),
  frayn = c(
    cho_vco2 = 4.55, cho_vo2 = 3.21, cho_n = 2.87, fat_vo2 = 1.67, fat_vco2 = 1.67, fat_n = 1.92, cho_kcal = 3.74
  ),
  peronnet = c(
    cho_vco2 = 4.585, cho_vo2 = 3.226, cho_n = 0, fat_vo2 = 1.695, fat_vco2 = 1.701, fat_n = 0, cho_kcal = 3.74
  )
)
