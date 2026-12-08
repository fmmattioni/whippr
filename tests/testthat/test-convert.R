test_that("vo2_to_energy() follows Weir by default and substrate_oxidation() on request", {
  expect_equal(vo2_to_energy(1000, rer = 0.82), 3.9 + 1.1 * 0.82)
  expect_equal(vo2_to_energy(c(1, 2), rer = c(0.8, 0.9), from = "L/min"), c(1, 2) * (3.9 + 1.1 * c(0.8, 0.9)))
  ## the worked example of Jeukendrup and Wallis (2005)
  expect_equal(
    vo2_to_energy(2500, rer = 0.90, equation = "jeukendrup"),
    substrate_oxidation(data.frame(VO2 = 2.5, VCO2 = 2.25))$energy_expenditure
  )
  expect_equal(
    vo2_to_energy(2.5, rer = 0.85, from = "L/min", equation = "frayn"),
    substrate_oxidation(data.frame(VO2 = 2.5, VCO2 = 2.5 * 0.85), equation = "frayn")$energy_expenditure
  )
  expect_equal(
    vo2_to_energy(2500, rer = 0.90, equation = "jeukendrup", intensity = "low"),
    substrate_oxidation(data.frame(VO2 = 2.5, VCO2 = 2.25), intensity = "low")$energy_expenditure
  )
  ## near the ends of the range the energy is that of fat alone or carbohydrate alone, as in substrate_oxidation()
  expect_equal(
    vo2_to_energy(1, rer = c(0.7, 1), from = "L/min", equation = "jeukendrup"),
    substrate_oxidation(data.frame(VO2 = 1, VCO2 = c(0.6, 1.2)))$energy_expenditure
  )
  ## the kcal per litre of oxygen of Peronnet and Massicotte (1991), Table 2: fat alone, half of each, glucose alone
  expect_equal(
    vo2_to_energy(1000, rer = c(0.7036, 0.845, 0.996), equation = "peronnet"), c(4.851, 5.014, 5.189),
    tolerance = 0.002
  )
})

test_that("vo2_to_energy() converts to kJ/min and watts", {
  kcal <- vo2_to_energy(2000, rer = 0.9)
  expect_equal(vo2_to_energy(2000, rer = 0.9, to = "kJ/min"), kcal * 4.184)
  expect_equal(vo2_to_energy(2000, rer = 0.9, to = "W"), kcal * 4184 / 60)
})

test_that("vo2_to_energy() takes an RER outside 0.70 to 1.00 as the nearest end, with a warning", {
  expect_warning(high <- vo2_to_energy(1000, rer = 1.1), "outside 0.70 to 1.00")
  expect_equal(high, vo2_to_energy(1000, rer = 1))
  expect_warning(low <- vo2_to_energy(1000, rer = 0.65), "outside")
  expect_equal(low, vo2_to_energy(1000, rer = 0.7))
  expect_true(is.na(vo2_to_energy(NA_real_, rer = 0.9)))
})

test_that("vo2_to_energy() needs an RER", {
  expect_error(vo2_to_energy(1000), "`rer`")
  expect_error(vo2_to_energy(1:3, rer = c(0.8, 0.9)), "`rer`")
  expect_error(vo2_to_energy("1000", rer = 0.9), "numeric")
})

test_that("convert_vo2() converts between units", {
  expect_equal(convert_vo2(3.5, from = "L/min", to = "mL/kg/min", body_mass = 70), 50)
  expect_equal(convert_vo2(3500, from = "mL/min", to = "L/min"), 3.5)
  expect_equal(convert_vo2(35, from = "mL/kg/min", to = "MET"), 10)
  expect_equal(convert_vo2(c(10, 12), from = "MET", to = "L/min", body_mass = 70), c(2.45, 2.94))
  expect_equal(convert_vo2(c(2, 3), from = "L/min", to = "MET", body_mass = c(50, 100)), c(2000 / 50, 3000 / 100) / 3.5)
  expect_equal(convert_vo2(50, from = "mL/kg/min", to = "mL/kg/min"), 50)
})

test_that("convert_vo2() needs the body mass only between per minute and per kg", {
  expect_error(convert_vo2(3.5, from = "L/min", to = "MET"), "`body_mass`")
  expect_error(convert_vo2(3.5, from = "L/min", to = "MET", body_mass = 0), "`body_mass`")
  expect_error(convert_vo2(3.5, from = "L/min"), "`from` and `to`")
  expect_error(convert_vo2(3.5, from = "litres", to = "MET"), "should be one of")
})
