#' @title toolForestAgeBins
#' @description Age range of the stand age bins of [readForestInventoryAge()]. A bin is named "a<from>_<to>" with
#' the ages as the inventory prints them (first and last year of age, e.g. "a1_20" or "a0_19", "a161_Inf" for an
#' open class). The edges are moved to the whole steps around them, so both forms give 0 to 20.
#' @param bins bin names
#' @param step width the edges are moved to (yr)
#' @return list with the lower and the upper age of each bin (yr; upper Inf for an open class)
#' @author Florian Humpenoeder
toolForestAgeBins <- function(bins, step = 10) {
  firstYear <- as.numeric(sub("^a([0-9]+)_.*$", "\\1", bins))
  lastYear <- as.numeric(sub("^a[0-9]+_", "", bins))
  stopifnot(!anyNA(firstYear), !anyNA(lastYear))
  return(list(lower = floor(firstYear / step) * step, upper = ceiling(lastYear / step) * step))
}
