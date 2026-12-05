#' @title calcSelectiveLogging
#' @description Selective logging in natural forest by country: log volume extracted per logged ha (`extract`, m3
#' per ha) and committed carbon loss per m3 extracted (`cfac`, tC per m3; extracted log, felling damage, skidding,
#' haul roads and log yards, above and below ground). Means over the field samples: Suriname, Peru, Mexico
#' (Yucatan), Republic of Congo, Gabon and DR Congo from the 61 sample blocks of Ellis et al. 2019 (Forest Ecology
#' and Management 438:255, supplementary data); Indonesia from the 25 concessions of Hermudananto et al. 2024
#' (Forests 15:2198, Table 1 and abstract). Brazil: 15 m3 per ha (log volume of the Imazon mill surveys of 1998 and
#' 2004, Lentini et al. 2005, over the logged area of Asner et al. 2005) and 1.36 tC per m3 (Pearson et al. 2017,
#' Carbon Balance and Management 12:3, Table 2). Countries without a value get 0 and carry no weight. Weight: FAOSTAT
#' industrial roundwood production, mean 2015 to 2019.
#' @return List of magpie objects with results on country level, weight, unit and description.
#' @author Florian Humpenoeder
#' @examples
#' \dontrun{
#' calcOutput("SelectiveLogging", round = 2)
#' }
calcSelectiveLogging <- function() {
  fao <- readSource("FAO_online", "ForestProdTrade2026")
  wood <- dimSums(collapseNames(fao[, 2015:2019, "production"][, , "1865|Industrial roundwood"]), dim = 2) / 5
  extract <- c(BRA = 15, SUR = 11.0, PER = 5.2, MEX = 2.8, COG = 17.4, GAB = 10.5, COD = 8.0, IDN = 25.3)
  cfac <- c(BRA = 1.36, SUR = 2.15, PER = 1.47, MEX = 1.38, COG = 1.54, GAB = 2.65, COD = 1.84, IDN = 1.30)
  x <- new.magpie(getItems(wood, 1), NULL, c("extract", "cfac"), fill = 0)
  x[names(extract), , "extract"] <- extract
  x[names(cfac), , "cfac"] <- cfac
  return(list(x = x, weight = wood * (x > 0) + 1e-10, min = 0, unit = "m3 per ha (extract), tC per m3 (cfac)",
              description = "Selective logging: extracted volume per logged ha and carbon lost per m3 extracted"))
}
