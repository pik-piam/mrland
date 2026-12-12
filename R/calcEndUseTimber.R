#' @title calcEndUseTimber
#' @description
#' Calculates the demand of timber from historical FAO data (including intermediate products).
#'
#' @return List of magpie objects with results on country level, weight on country level, unit and description.
#' @author Abhijeet Mishra
#' @seealso
#' \code{\link[mrfaocore]{calcFAOmassbalance_pre}}
#' @examples
#'
#' \dontrun{
#' calcOutput("EndUseTimber")
#' }
#' @export

calcEndUseTimber <- function() {

  faoTimber <- collapseNames(calcOutput("TimberDemand", aggregate = FALSE)[, , "domestic_supply"])

  years <- getYears(faoTimber, as.integer = TRUE)
  covered <- apply(as.array(dimSums(faoTimber, dim = 1))[1, , ] > 0, 1, all)    # all items reported
  stopifnot(any(covered))
  lastYear <- max(years[covered])
  faoTimber <- faoTimber[, seq(1965, lastYear - lastYear %% 5, 5), ]

  getNames(faoTimber) <- gsub(x = getNames(faoTimber), pattern = " ", replacement = "_")
  getNames(faoTimber) <- gsub(x = getNames(faoTimber), pattern = "-", replacement = "_")
  getNames(faoTimber) <- tolower(getNames(faoTimber))

  out <- faoTimber

  return(list(x = out, weight = NULL,
              unit = "mio m3/yr",
              description = "historical timber domestic demand"))
}
