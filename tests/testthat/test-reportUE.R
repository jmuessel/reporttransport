feRows <- function(subsectorL1, subsectorL2, subsectorL3, univocalName, technology, value) {
  data.table(region = "IND", period = 2030, sector = "trn_pass", subsectorL1 = subsectorL1,
             subsectorL2 = subsectorL2, subsectorL3 = subsectorL3, vehicleType = "x",
             univocalName = univocalName, technology = technology, unit = "EJ/yr", variable = "FE",
             value = value)
}

test_that("useful energy uses the factor of the decision-tree node and carrier", {
  fe <- feRows(
    subsectorL1 = c("trn_pass_road", "trn_pass_road", "trn_freight_road", "International Ship", "Walk"),
    subsectorL2 = c("trn_pass_road_LDV", "Bus", "trn_freight_road_tmp_subsectorL2",
                    "International Ship_tmp_subsectorL2", "Walk_tmp_subsectorL2"),
    subsectorL3 = c("trn_pass_road_LDV_4W", "Bus_tmp_subsectorL3", "trn_freight_road_tmp_subsectorL3",
                    "International Ship_tmp_subsectorL3", "Walk_tmp_subsectorL3"),
    univocalName = c("Compact Car", "Bus", "Truck (40t)", "International Ship", "Walk"),
    technology = c("Liquids", "Electricity", "Hydrogen", "Liquids", "Walk_tmp_technology"),
    value = c(1, 2, 3, 4, 0)
  )
  ue <- reportUE(fe, helpers = NULL)

  # node found in subsectorL3 (cars), subsectorL2 (bus) and subsectorL1 (trucks, shipping)
  # sorted: Bus, Compact Car, International Ship, Truck (40t)
  expect_equal(ue[order(univocalName), value], c(2 * 0.89, 0.25, 4 * 0.35, 3 * 0.45))
  expect_setequal(ue$univocalName, c("Compact Car", "Bus", "Truck (40t)", "International Ship"))
  expect_true(all(ue$variable == "UE"))
  expect_setequal(names(ue), names(fe))
})

test_that("a node and carrier without a factor stops the reporting", {
  fe <- feRows("Domestic Ship", "Domestic Ship_tmp_subsectorL2", "Domestic Ship_tmp_subsectorL3",
               "Domestic Ship", "Electricity", 1)
  expect_error(reportUE(fe, helpers = NULL), "no useful-energy factor for Domestic Ship\\|Electricity")
})
