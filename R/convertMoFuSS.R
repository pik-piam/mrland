#' @title convertMoFuSS
#' @description Countries without MoFuSS simulation get NA.
#' @param x magpie object from readMoFuSS
#' @return magpie object with all countries
#' @author Florian Humpenoeder
#' @seealso [madrat::readSource()]
convertMoFuSS <- function(x) {
  return(toolCountryFill(x, fill = NA, verbosity = 2))
}
