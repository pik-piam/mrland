#' @title convertFAOPlantedForests2006
#' @description Fills the categories a country did not report and the countries not covered by the questionnaire
#' with 0 (no data).
#' @param x magpie object from readFAOPlantedForests2006
#' @return magpie object, all countries
#' @author Florian Humpenoeder
convertFAOPlantedForests2006 <- function(x) {
  x[is.na(x)] <- 0
  return(toolCountryFill(x, fill = 0, verbosity = 2))
}
