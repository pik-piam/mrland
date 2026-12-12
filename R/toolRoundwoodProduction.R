#' @title toolRoundwoodProduction
#' @description Mean annual roundwood production by country over a period, from FAOSTAT forestry production and
#' trade.
#' @param years years of the period
#' @param items FAOSTAT items (code and name)
#' @return magpie object, country x item (no item dimension for a single item), in the unit of the source per yr
#' @author Florian Humpenoeder
toolRoundwoodProduction <- function(years, items = "1865|Industrial roundwood") {
  fao <- readSource("FAO_online", "ForestProdTrade2026")
  production <- collapseNames(fao[, years, "production"][, , items])
  return(dimSums(production, dim = 2) / length(years))
}
