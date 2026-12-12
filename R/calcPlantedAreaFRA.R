#' @title calcPlantedAreaFRA
#' @description
#' Area of plantation forest or of other planted forest by country (FRA 2025, interpolated between the FRA years).
#' @param pool "plantation" or "other_planted" (FRA planted forest that is not plantation forest)
#' @param years Years of the output.
#' @return List of magpie objects with results on country level, weight, unit and description.
#' @author Florian Humpenoeder
#' @examples
#' \dontrun{
#' calcOutput("PlantedAreaFRA", pool = "plantation", years = seq(1995, 2025, 5), aggregate = TRUE)
#' }
calcPlantedAreaFRA <- function(pool = "plantation", years) {
  stopifnot(pool %in% c("plantation", "other_planted"))
  fraArea <- readSource("FRA2025", "forest_area")
  getNames(fraArea) <- magpiesets::FRAnames(getNames(fraArea))
  fraName <- unname(magpiesets::FRAnames(pool))
  return(list(x = time_interpolate(collapseNames(fraArea[, , fraName]), years),
              weight = NULL,
              unit = "Mha",
              description = paste(fraName, "area, FRA 2025, interpolated between the FRA years")))
}
