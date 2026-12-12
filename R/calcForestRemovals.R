#' @title calcForestRemovals
#' @description Roundwood removals from forest stock by country: industrial roundwood ("wood") and the non-renewable
#' share of wood fuel ("woodfuel"), from FAOSTAT forestry production. The renewable share of wood fuel is the one of
#' [calcWoodfuelRenewableShare()]; countries without a MoFuSS simulation take all wood fuel from forest stock. A year
#' without FAOSTAT data takes the latest earlier year.
#' @param years Years of the output.
#' @return List of magpie objects with results on country level, unit and description.
#' @author Florian Humpenoeder
#' @seealso [calcWoodfuelRenewableShare()]
#' @examples
#' \dontrun{
#' calcOutput("ForestRemovals", years = seq(1995, 2025, 5))
#' }
calcForestRemovals <- function(years) {
  timber <- calcOutput("TimberDemand", aggregate = FALSE)
  production <- collapseNames(timber[, , "production"])[, , c("Industrial roundwood", "Wood fuel")]
  available <- getYears(production, as.integer = TRUE)[as.vector(dimSums(production, dim = c(1, 3))) > 0]
  sourceYears <- vapply(years, function(year) max(available[available <= year]), numeric(1))
  production <- setYears(production[, sourceYears, ], years)
  renewable <- calcOutput("WoodfuelRenewableShare", aggregate = FALSE)[getItems(production, 1), , ]
  x <- mbind(setNames(production[, , "Industrial roundwood"], "wood"),
             setNames(production[, , "Wood fuel"] * (1 - renewable), "woodfuel"))
  return(list(x = x,
              weight = NULL,
              unit = "mio. m3 per yr",
              description = paste("Roundwood removals from forest stock: industrial roundwood and the non-renewable",
                                  "share of wood fuel (FAOSTAT forestry, MoFuSS)")))
}
