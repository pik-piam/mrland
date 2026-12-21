#' @title calcWoodfuelRenewableShare
#' @description Renewable share of wood fuel (1 - NRB / harvest) of the decade 2020 to 2030 from the MoFuSS
#' simulations, weighted by FAO wood fuel supply of the latest FAO year. Countries without MoFuSS simulation get 0,
#' so a regional value is the renewable share of the covered countries times their share of the region's wood fuel.
#' @return List of magpie objects with results on country level, weight, unit and description.
#' @author Florian Humpenoeder
#' @seealso [readMoFuSS()]
#' @examples
#' \dontrun{
#' calcOutput("WoodfuelRenewableShare")
#' }
calcWoodfuelRenewableShare <- function() {
  mofuss <- setYears(readSource("MoFuSS")[, "y2030", ], NULL)
  share <- 1 - setNames(mofuss[, , "NRB"], NULL) / setNames(mofuss[, , "harvest"], NULL)
  share[is.na(share) | share < 0] <- 0
  timber <- calcOutput("TimberDemand", aggregate = FALSE)
  latestYear <- tail(getYears(timber), 1)
  woodfuel <- setYears(collapseNames(timber[getItems(share, 1), latestYear, "domestic_supply"][, , "Wood fuel"]), NULL)
  return(list(x = share,
              weight = setNames(woodfuel, NULL) + 1e-10,
              unit = "1",
              description = paste("Renewable share of wood fuel (1 - NRB / harvest, MoFuSS 2020 to 2030; 0 without",
                                  "MoFuSS), weighted by FAO wood fuel supply of the latest FAO year")))
}
