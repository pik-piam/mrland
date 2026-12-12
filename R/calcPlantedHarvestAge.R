#' @title calcPlantedHarvestAge
#' @description
#' Harvest age of planted forest by pool and Koeppen-Geiger climate class from national sources, in years
#' (0 = no value). Timber plantations (item "plantation"): the rotation of [calcPlantationNational()].
#' Other planted forest (item "other_planted", FRA planted forest that is not plantation forest): Germany, Finland
#' and Sweden get, in the cool temperate, boreal and polar classes, the harvest age of a uniform estate with the mean
#' stand age (twice the mean age) and with the share older than 100 years (100 / (1 - share)) of their inventories
#' pooled by area ([readForestInventoryAge()]; an open top class counts 20 years wide), the mean of the two on
#' 5-year steps; Japan is set to 80 years, also in the warm temperate classes, a lower bound from the forest
#' registers of 2007 to 2022 (Forestry Agency of Japan). Countries without a value carry no weight.
#' Weight: area of the pool (plantations 2020, other planted forest 1995; FRA 2025).
#' @return List of magpie objects with results on country level, weight on country level, unit and description.
#' @author Florian Humpenoeder
#' @seealso [calcPlantedAgeClass()]
#' @examples
#' \dontrun{
#' calcOutput("PlantedHarvestAge", aggregate = TRUE, round = 0)
#' }
calcPlantedHarvestAge <- function() {
  plantation <- calcOutput("PlantationNational", indicator = "rotation", aggregate = FALSE, supplementary = TRUE)
  clcl <- getItems(plantation$x, 3)
  warm <- c("Cfa", "Csa", "Cwa")
  cool <- setdiff(grep("^[CDE]", clcl, value = TRUE), warm)

  otherPlanted <- calcOutput("PlantedAreaFRA", pool = "other_planted", years = 1995, aggregate = FALSE)
  # harvest age of the uniform estate with the mean stand age and the share older than oldAge of the inventories
  uniformEstateAge <- function(subtypes, oldAge = 100, openWidth = 20) {
    bins <- do.call(rbind, lapply(subtypes, function(subtype) {
      area <- collapseNames(readSource("ForestInventoryAge", subtype, convert = FALSE)[, , "area"])
      binAge <- toolForestAgeBins(getNames(area))
      upper <- ifelse(is.finite(binAge$upper), binAge$upper, binAge$lower + openWidth)
      data.frame(lower = binAge$lower, mid = (binAge$lower + upper) / 2, area = as.vector(area))
    }))
    fromMeanAge <- 2 * sum(bins$area * bins$mid) / sum(bins$area)
    fromOldShare <- oldAge / (1 - sum(bins$area[bins$lower >= oldAge]) / sum(bins$area))
    return(round(mean(c(fromMeanAge, fromOldShare)) / 5) * 5)
  }
  inventories <- c("DEU", "FIN", "SWE")
  harvestAgeJapan <- 80
  x <- new.magpie(getItems(otherPlanted, 1), NULL, clcl, fill = 0)
  x[inventories, , cool] <- uniformEstateAge(inventories)
  x["JPN", , c(warm, cool)] <- harvestAgeJapan
  weight <- otherPlanted * (x > 0) + 1e-10

  bind <- function(plant, other) {
    return(mbind(add_dimension(plant, dim = 3.1, add = "pool", nm = "plantation"),
                 add_dimension(other, dim = 3.1, add = "pool", nm = "other_planted")))
  }
  return(list(x = bind(plantation$x, x),
              weight = bind(plantation$weight, weight),
              unit = "yr",
              min = 0,
              description = paste("Harvest age of timber plantations and of other planted forest by Koeppen-Geiger",
                                  "class from national sources (0 = no value)")))
}
