# nolint start: line_length_linter. Some reference URLs are longer than a line.
#' Report useful energy
#'
#' Useful energy is the part of FE that is transformed into motion energy ("work of the wheel", thrust/towing power for aircraft/ships). 
#' UE = FE * efficiency factor, with efficiency factors per mode and carrier
#'
#' @details The factors are central values from engineering literature (see references), one per
#' decision-tree node and carrier, for all regions. A node is looked up in subsectorL3, then subsectorL2,
#' then subsectorL1, so every vehicle type below a node gets the node's factor. The comment of each factor
#' gives its label and references: "literature" means the value is taken from the references,
#' "assumption" that it is transferred from another mode or placed within a published range.
#' Hybrid electric vehicles are split into liquids and electricity in \code{reportFinalEnergy()}; each
#' part gets the factor of its carrier. Walking and cycling convert no final energy (their factor would
#' be 1) and their final energy is zero, so they are not reported.
#'
#' @param FEdemand Final energy demand on fleet level, with the decision-tree columns
#' @param helpers List with helpers
#'
#' @returns Useful energy demand
#' @references
#' Akay, M.E., Ustaoglu, A. (2022): Energetic, exergetic, and environmental evaluation of railway
#' transportation by diesel and electric locomotives. Environmental Progress & Sustainable Energy.
#' \doi{10.1002/ep.13804}
#'
#' Aygün, H., Turan, Ö. (2019): Entropy, energy and exergy for measuring PW4000 turbofan sustainability.
#' International Journal of Turbo & Jet-Engines. \doi{10.1515/tjj-2018-0050}
#'
#' Basma, H., Beys, Y., Rodríguez, F. (2021): Battery electric tractor-trailers in the European Union:
#' A vehicle technology analysis. Working Paper 2021-29, International Council on Clean Transportation.
#' \url{https://theicct.org/publications/eu-tractor-trailers-analysis-aug21}
#'
#' Brockway, P.E., Kuperus Heun, M., Marshall, Z., Aramendia, E., Steenwyk, P., Relph, T.,
#' Widjanarko, M., Kim, J., Sainju, A., Irtube, J. (2024): A country-level primary-final-useful (CL-PFU)
#' energy and exergy database: overview of its construction and 1971-2020 world-level efficiency results.
#' Environmental Research: Energy 1, 025005. \doi{10.1088/2753-3751/ad4e39}
#'
#' Faber, J., Hanayama, S., Zhang, S., Pereda, P., Comer, B., Hauerhof, E., Schim van der Loeff, W.,
#' Smith, T., Zhang, Y., Kosaka, H., Adachi, M., Bonello, J.-M., Galbraith, C., Gong, Z., Hirata, K.,
#' Hummels, D., Kleijn, A., Lee, D.S., Liu, Y., Lucchesi, A., Mao, X., Muraoka, E., Osipova, L.,
#' Qian, H., Rutherford, D., Suárez de la Fuente, S., Yuan, H., Velandia Perico, C., Wu, L., Sun, D.,
#' Yoo, D.-H., Xing, H. (2020): Fourth IMO GHG Study 2020. Full report. International Maritime
#' Organization, London. Table 19 and Equation (10), p. 71.
#' \url{https://www.imo.org/en/ourwork/Environment/Pages/Fourth-IMO-Greenhouse-Gas-Study-2020.aspx}
#'
#' Hoffrichter, A., Miller, A.R., Hillmansen, S., Roberts, C. (2012): Well-to-wheel analysis for
#' electric, diesel and hydrogen traction for railways. Transportation Research Part D 17, 28-34.
#' \doi{10.1016/j.trd.2011.09.002}
#'
#' IEA (2026): Why 'useful energy' is key to understanding global energy trends. Commentary,
#' 30 November 2026. International Energy Agency, Paris.
#' \url{https://www.iea.org/commentaries/why-useful-energy-is-key-to-understanding-global-energy-trends}
#'
#' MAN Energy Solutions (2018): Basic principles of ship propulsion. Publication 5510-0004-04,
#' Copenhagen. Chapter 2.
#' \url{https://man-es.com/docs/default-source/document-sync-archive/basic-principles-of-ship-propulsion-eng.pdf}
#'
#' Marlok, H., Mertens, J., Bucher, M., Irmler, K., Brümmer, R. (2019): eWHR box approach: from component
#' development to system testing in the real world and synergies with future drive train. In:
#' Heavy-Duty-, On- und Off-Highway-Motoren 2018. Springer Vieweg, Wiesbaden.
#' \doi{10.1007/978-3-658-25889-4_23}
#'
#' Petit, O., Xisto, C., Zhao, X., Grönstedt, T. (2016): An outlook for radical aero engine intercooler
#' concepts. ASME Turbo Expo 2016, GT2016-57920. \doi{10.1115/GT2016-57920}
#'
#' Ragon, P.-L. (2025): Real-world use cases for zero-emission trucks: heavy tractor-trailers for goods
#' transport in the European Union. International Council on Clean Transportation.
#' \url{https://theicct.org/publication/rw-use-cases-for-zet-heavy-tractor-trailers-for-goods-transport-in-the-eu-aug25/}
#'
#' Rosenow, J., Eyre, N., Rissman, J., Mayfield, K.K., Goldstein, H.M., Ammar, Z., Bruce-Lockhart, C.
#' (2026): The primary energy fallacy in energy transitions. npj Clean Energy 2, 38.
#' \doi{10.1038/s44406-026-00055-3}
#'
#' US DOE, Vehicle Technologies Office (2024): FOTW #1360: A typical EV is 87\%-91\% efficient compared
#' to 30\% for a conventional gasoline vehicle.
#' \url{https://www.energy.gov/eere/vehicles/articles/fotw-1360-sept-16-2024-typical-ev-87-91-efficient-compared-30-conventional}
#'
#' US DOE and US EPA (n.d.): Where the energy goes: gasoline vehicles. fueleconomy.gov.
#' \url{https://www.fueleconomy.gov/feg/atv.shtml}
#'
#' US DOE and US EPA (n.d.): Where the energy goes: electric cars. fueleconomy.gov.
#' \url{https://www.fueleconomy.gov/feg/atv-ev.shtml}
#' @author Johanna Hoppe
#' @import data.table
#' @export
# nolint end

reportUE <- function(FEdemand, helpers) {                                                                               # nolint: object_name_linter

  value <- variable <- UEefficiency <- univocalName <- technology <- node <- NULL                                       # nolint: object_name_linter
  subsectorL1 <- subsectorL2 <- subsectorL3 <- NULL

  # Final-to-useful efficiency factors by decision-tree node and carrier (central values, all regions).
  # Basis: tank-, plug- or wire-to-wheel for road and rail; fuel-to-thrust power for aircraft;
  # fuel-to-effective (towing) power for ships. Comments: label; references (see @references).
  MappUE <- rbindlist(list(                                                                                             # nolint: object_name_linter
    # Cars (all classes)
    list("trn_pass_road_LDV_4W", "Liquids", 0.25),      # literature; IEA 2026, DOE and EPA n.d., Brockway 2024
    list("trn_pass_road_LDV_4W", "Gases", 0.25),        # literature; as liquids (spark ignition)
    list("trn_pass_road_LDV_4W", "Electricity", 0.89),  # literature; DOE 2024, DOE and EPA n.d. (with regeneration)
    list("trn_pass_road_LDV_4W", "Hydrogen", 0.45),     # assumption; fuel cell 49 % (Hoffrichter 2012) x drivetrain
    # Two-wheelers and three-wheelers
    list("trn_pass_road_LDV_2W", "Liquids", 0.15),      # assumption; lower end of DOE and EPA n.d. (small engines)
    list("trn_pass_road_LDV_2W", "Electricity", 0.85),  # assumption; DOE 2024 range, little regeneration
    list("trn_pass_road_LDV_3W", "Liquids", 0.15),      # assumption; as two-wheelers
    list("trn_pass_road_LDV_3W", "Electricity", 0.85),  # assumption; as two-wheelers
    # Buses
    list("Bus", "Liquids", 0.30),                       # assumption; above the 22 % fleet average (Rosenow 2026)
    list("Bus", "Gases", 0.28),                         # assumption; spark ignition below diesel
    list("Bus", "Electricity", 0.89),                   # assumption; as cars (DOE 2024), strong regeneration
    list("Bus", "Hydrogen", 0.45),                      # assumption; as cars
    # Passenger rail
    list("Passenger Rail", "Liquids", 0.30),            # literature; Akay 2022 (diesel trains 29.1 %)
    list("Passenger Rail", "Electricity", 0.85),        # assumption; transformer, converter and motor losses
    list("HSR", "Electricity", 0.85),                   # assumption; as passenger rail
    # Aviation
    list("Domestic Aviation", "Liquids", 0.35),         # literature; Aygun 2019 (33 % at cruise), Petit 2016 (40 %)
    list("Domestic Aviation", "Hydrogen", 0.35),        # assumption; as liquids (hydrogen combustion)
    list("International Aviation", "Liquids", 0.35),    # assumption; as domestic aviation
    # Trucks (all classes)
    list("trn_freight_road", "Liquids", 0.30),          # assumption; Ragon 2025, Basma 2021, Marlok 2019, Rosenow 2026
    list("trn_freight_road", "Gases", 0.27),            # assumption; spark ignition below diesel
    list("trn_freight_road", "Electricity", 0.85),      # literature; Ragon 2025, Basma 2021
    list("trn_freight_road", "Hydrogen", 0.45),         # assumption; as cars
    # Freight rail
    list("Freight Rail", "Liquids", 0.30),              # literature; as passenger rail
    list("Freight Rail", "Electricity", 0.85),          # assumption; as passenger rail
    # Shipping
    list("Domestic Ship", "Liquids", 0.30),             # assumption; MAN 2018 (propulsion), Faber 2020 (engines)
    list("International Ship", "Liquids", 0.35)         # literature; Faber 2020 (engine), MAN 2018 (propulsion)
  ))
  setnames(MappUE, c("node", "technology", "UEefficiency"))

  UEdemand <- copy(FEdemand)[!univocalName %in% c("Walk", "Cycle")]                                                     # nolint: object_name_linter
  UEdemand[, node := fifelse(subsectorL3 %in% MappUE$node, subsectorL3,
                             fifelse(subsectorL2 %in% MappUE$node, subsectorL2, subsectorL1))]
  UEdemand <- merge(UEdemand, MappUE, by = c("node", "technology"), all.x = TRUE)                                       # nolint: object_name_linter
  missing <- unique(UEdemand[is.na(UEefficiency), paste(node, technology, sep = "|")])
  if (length(missing) > 0) {
    stop("reportUE(): no useful-energy factor for ", paste(missing, collapse = ", "))
  }
  UEdemand[, value := value * UEefficiency][, c("node", "UEefficiency") := NULL]
  UEdemand[, variable := "UE"]

  return(UEdemand)
}
