#' @title convertSelectiveLogging
#' @description Assigns the regions of the publications to their countries. Countries without a sample get NA.
#' @param x magpie object from [readSelectiveLogging()]
#' @param subtype subtype of the source, not used
#' @return magpie object on the common country list, country x (variable . sample)
#' @author Florian Humpenoeder
convertSelectiveLogging <- function(x, subtype = "Ellis2019") {
  regionCodes <- c("YucP" = "MEX", "MdD" = "PER", "RoC" = "COG", "DRC" = "COD", "EKal" = "IDN")
  getItems(x, dim = 1) <- toolCountry2isocode(getItems(x, dim = 1), mapping = regionCodes)
  return(toolCountryFill(x, fill = NA, verbosity = 2))
}
