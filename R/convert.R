#' Convert VO2 to energy
#'
#' The energy that an oxygen uptake stands for, in kcal/min, kJ/min or watts, from the respiratory exchange ratio
#' (RER) at which it was measured.
#'
#' @param vo2 The VO2, one value or a vector, in the unit given by `from`.
#' @param rer The respiratory exchange ratio (VCO2 over VO2) at that VO2: one value for all, or one for each VO2. It
#'   has no default: see `Details` for the values to use when it was not measured.
#' @param from The unit of `vo2`: `"mL/min"` (the default) or `"L/min"`.
#' @param to The unit of the energy: `"kcal/min"` (the default), `"kJ/min"` or `"W"`.
#' @param equation `"weir"` (the default), the equation of [resting_metabolic_rate()], or `"jeukendrup"`, `"frayn"`
#'   or `"peronnet"`, the equations of [substrate_oxidation()].
#' @param intensity For `equation = "jeukendrup"`: `"moderate"` (the default) or `"low"`. See [substrate_oxidation()].
#'
#' @details
#' **Energy per litre of oxygen.** A litre of oxygen releases more energy when it burns carbohydrate than when it
#' burns fat, and the RER says how much of each is burned. With `"weir"` the energy is `3.9 + 1.1 * rer` kcal per
#' litre (Weir, 1949, equation 9), as in [resting_metabolic_rate()]: it is within 1% of the classic table of Zuntz
#' and Schumburg (Lusk, 1917) from an RER of 0.70 to 1.00. With `"jeukendrup"`, `"frayn"` or `"peronnet"` the energy
#' is the one [substrate_oxidation()] gives for the same VO2 and RER: the fat and the carbohydrate oxidised, with
#' their energy per gram. Per litre of oxygen:
#'
#' | RER | `"weir"` | `"jeukendrup"` | Lusk (1917) |
#' |---|---|---|---|
#' | 0.70 | 4.67 kcal | 4.92 kcal | 4.69 kcal (at 0.707) |
#' | 0.82 | 4.80 kcal | 4.92 kcal | 4.83 kcal |
#' | 0.90 | 4.89 kcal | 4.97 kcal | 4.92 kcal |
#' | 1.00 | 5.00 kcal | 5.08 kcal | 5.05 kcal |
#'
#' The Jeukendrup and Wallis (2005) equations give 2 to 5% more than Weir below an RER of 0.85, because they count
#' 9.75 kcal per gram of fat and were derived for exercise, and about 1 to 2% more from 0.85 up.
#'
#' **The valid range.** An RER from 0.70 (fat alone) to 1.00 (carbohydrate alone) says which fuel is burned. Above
#' 1.00 the extra CO2 comes from the buffering of acid by bicarbonate or from breathing harder (Jeukendrup and Wallis,
#' 2005), or at rest from making fat (Frayn, 1983), not from a fuel burned. An RER outside the range is taken as 0.70
#' or 1.00, with a warning.
#'
#' **Without a measured RER.** Give one that fits the conditions. At rest, after a mixed diet, an RER of 0.82 is the
#' classic value: 4.825 kcal per litre in the table of Zuntz and Schumburg (Lusk, 1917). The round "5 kcal per
#' litre" often used for exercise matches an RER of about 0.96. Against the table, 4.825 kcal is 3% too high at an RER
#' of 0.70 and 4% too low at 1.00; 5 kcal is 7% too high at 0.70 and 1% too low at 1.00.
#'
#' **Units.** 1 kcal = 4.184 kJ (FAO, 2003), the thermochemical calorie, which is exactly 4.184 J per calorie, and
#' 1 W = 1 J/s (Thompson and Taylor, 2008).
#'
#' @return The energy, in the unit given by `to`: one value for each VO2, or for each RER when one VO2 is given.
#'
#' @references
#' FAO (2003). Food energy: methods of analysis and conversion factors. Food and Nutrition Paper 77. Food and
#' Agriculture Organization of the United Nations, Rome.
#'
#' Frayn, K. N. (1983). Calculation of substrate oxidation rates in vivo from gaseous exchange. Journal of Applied
#' Physiology, 55(2), 628-634. \doi{10.1152/jappl.1983.55.2.628}
#'
#' Jeukendrup, A. E., & Wallis, G. A. (2005). Measurement of substrate oxidation during exercise by means of gas
#' exchange measurements. International Journal of Sports Medicine, 26(Suppl 1), S28-S37. \doi{10.1055/s-2004-830512}
#'
#' Lusk, G. (1917). The elements of the science of nutrition (3rd ed.). W. B. Saunders, Philadelphia.
#'
#' Thompson, A., & Taylor, B. N. (2008). Guide for the use of the International System of Units (SI). NIST Special
#' Publication 811. National Institute of Standards and Technology. \doi{10.6028/NIST.SP.811e2008}
#'
#' Weir, J. B. de V. (1949). New methods for calculating metabolic rate with special reference to protein metabolism.
#' The Journal of Physiology, 109(1-2), 1-9. \doi{10.1113/jphysiol.1949.sp004363}
#'
#' @seealso [convert_vo2()] to change the unit of VO2, [substrate_oxidation()] for the fat and the carbohydrate.
#' @export
#'
#' @examples
#' ## 2.5 L/min at an RER of 0.90
#' vo2_to_energy(2500, rer = 0.90)
#' vo2_to_energy(2500, rer = 0.90, to = "W")
#'
#' ## the same with the equations of substrate_oxidation(), its worked example
#' ## (Jeukendrup and Wallis, 2005)
#' vo2_to_energy(2500, rer = 0.90, equation = "jeukendrup")
#'
#' ## a resting VO2 of 250 mL/min, over a day
#' vo2_to_energy(250, rer = 0.82) * 1440
vo2_to_energy <- function(
  vo2,
  rer,
  from = c("mL/min", "L/min"),
  to = c("kcal/min", "kJ/min", "W"),
  equation = c("weir", "jeukendrup", "frayn", "peronnet"),
  intensity = c("moderate", "low")
) {
  from <- match.arg(from)
  to <- match.arg(to)
  equation <- match.arg(equation)
  intensity <- match.arg(intensity)
  if (!is.numeric(vo2)) stop("`vo2` must be numeric.", call. = FALSE)
  if (missing(rer) || !is.numeric(rer) || !(length(rer) == 1 || length(vo2) == 1 || length(rer) == length(vo2))) {
    stop("`rer` must be one number, or one for each VO2. See `?vo2_to_energy` when it was not measured.", call. = FALSE)
  }
  outside <- !is.na(rer) & (rer < 0.7 | rer > 1)
  if (any(outside)) {
    warning(
      sum(outside), " RER value(s) outside 0.70 to 1.00 were taken as 0.70 or 1.00: outside that range the RER does ",
      "not say which fuel is burned.", call. = FALSE
    )
  }
  rer <- pmin(pmax(rer, 0.7), 1)

  litres <- if (from == "L/min") vo2 else vo2 / 1000
  kcal_per_litre <- if (equation == "weir") {
    weir_kcal[["vo2"]] + weir_kcal[["vco2"]] * rer
  } else {
    ## the energy that substrate_oxidation() gives for 1 L/min of VO2 at this RER
    set <- if (equation == "jeukendrup" && intensity == "low") "jeukendrup_low" else equation
    coefficient <- substrate_equations[[set]]
    carbohydrate <- pmax(coefficient[["cho_vco2"]] * rer - coefficient[["cho_vo2"]], 0)
    fat <- pmax(coefficient[["fat_vo2"]] - coefficient[["fat_vco2"]] * rer, 0)
    fat_kcal * fat + coefficient[["cho_kcal"]] * carbohydrate
  }
  kcal <- litres * kcal_per_litre
  switch(to, "kcal/min" = kcal, "kJ/min" = kcal * kj_per_kcal, "W" = kcal * kj_per_kcal * 1000 / 60)
}

#' Convert VO2 between units
#'
#' Changes the unit of a VO2: litres or millilitres per minute, per kg of body mass, or METs.
#'
#' @param vo2 The VO2, one value or a vector.
#' @param from,to The units: `"mL/min"`, `"L/min"`, `"mL/kg/min"` or `"MET"`.
#' @param body_mass The body mass, in kg: one value, or one for each VO2. Needed to go from a VO2 per minute to one
#'   per kg or to METs, or back.
#'
#' @details
#' One MET is 3.5 mL/kg/min. Jette et al. (1990) define it as the VO2 of sitting quietly at rest, and call 3.5 an
#' approximate average: it is a convention, not a measurement. In 769 adults (83% women, mean BMI about 30), the VO2
#' measured lying at rest after a 12-hour fast was 2.6 ± 0.4 mL/kg/min, and 98% of them were below 3.5. The MET was
#' 35% higher than their measured VO2 on average (Byrne et al., 2005).
#'
#' @return The VO2, a vector as long as `vo2`, in the unit given by `to`.
#'
#' @references
#' Byrne, N. M., Hills, A. P., Hunter, G. R., Weinsier, R. L., & Schutz, Y. (2005). Metabolic equivalent: one size
#' does not fit all. Journal of Applied Physiology, 99(3), 1112-1119. \doi{10.1152/japplphysiol.00023.2004}
#'
#' Jette, M., Sidney, K., & Blumchen, G. (1990). Metabolic equivalents (METS) in exercise testing, exercise
#' prescription, and evaluation of functional capacity. Clinical Cardiology, 13(8), 555-565.
#' \doi{10.1002/clc.4960130809}
#'
#' @seealso [vo2_to_energy()] for the energy of a VO2.
#' @export
#'
#' @examples
#' convert_vo2(3.5, from = "L/min", to = "mL/kg/min", body_mass = 70)
#' convert_vo2(50, from = "mL/kg/min", to = "MET")
#' convert_vo2(c(10, 12), from = "MET", to = "L/min", body_mass = 70)
convert_vo2 <- function(vo2, from, to, body_mass = NULL) {
  units <- c("mL/min", "L/min", "mL/kg/min", "MET")
  if (missing(from) || missing(to)) stop("Give the units `from` and `to`.", call. = FALSE)
  from <- match.arg(from, units)
  to <- match.arg(to, units)
  if (!is.numeric(vo2)) stop("`vo2` must be numeric.", call. = FALSE)
  ## everything through mL/kg/min, so that the body mass is needed only to cross between per minute and per kg
  per_minute <- c("mL/min", "L/min")
  if (xor(from %in% per_minute, to %in% per_minute)) {
    if (is.null(body_mass) || !is.numeric(body_mass) || !length(body_mass) %in% c(1, length(vo2)) ||
          any(body_mass <= 0, na.rm = TRUE)) {
      stop("`body_mass` (kg) is needed to convert from ", from, " to ", to, ".", call. = FALSE)
    }
  }
  millilitres <- switch(from, "mL/min" = vo2, "L/min" = vo2 * 1000, "mL/kg/min" = vo2, "MET" = vo2 * ml_per_met)
  if (from %in% per_minute && !to %in% per_minute) millilitres <- millilitres / body_mass
  if (!from %in% per_minute && to %in% per_minute) millilitres <- millilitres * body_mass
  switch(
    to,
    "mL/min" = millilitres, "L/min" = millilitres / 1000, "mL/kg/min" = millilitres, "MET" = millilitres / ml_per_met
  )
}

## The kcal of a litre of oxygen and of a litre of CO2, with protein 1/8 of the energy (Weir, 1949, equation 12)
weir_kcal <- c(vo2 = 3.9, vco2 = 1.1)

## 1 kcal in kJ: the thermochemical calorie (Thompson and Taylor, 2008; FAO, 2003)
kj_per_kcal <- 4.184

## One MET in mL/kg/min (Jette et al., 1990)
ml_per_met <- 3.5
