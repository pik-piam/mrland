#' @title calcSelectiveLogging
#' @description Selective logging in natural forest by country: log volume extracted per logged ha (`extract`, m3
#' per ha) and committed carbon loss per m3 extracted (`cfac`, tC per m3; extracted log, felling damage, skidding,
#' haul roads and log yards, above and below ground). Means over the field samples of the source SelectiveLogging:
#' Suriname, Peru, Mexico (Yucatan), Republic of Congo, Gabon and DR Congo from the sample blocks of Ellis et al.
#' 2019; Indonesia from the concessions of Hermudananto et al. 2024. Brazil: 15 m3 per ha (log volume of the Imazon
#' mill surveys of 1998 and 2004, Lentini et al. 2005, over the logged area of Asner et al. 2005) and 1.36 tC per m3
#' (Pearson et al. 2017, Carbon Balance and Management 12:3, Table 2). Countries without a value get 0 and carry no
#' weight. Weight: FAOSTAT industrial roundwood production, mean 2015 to 2019.
#' @return List of magpie objects with results on country level, weight, unit and description.
#' @author Florian Humpenoeder
#' @seealso [readSelectiveLogging()]
#' @examples
#' \dontrun{
#' calcOutput("SelectiveLogging", round = 2)
#' }
calcSelectiveLogging <- function() {
  wood <- toolRoundwoodProduction(2015:2019)
  # mean over the samples of a country, 0 without a sample
  sampleMean <- function(samples) {
    count <- dimSums(!is.na(samples), dim = "sample")
    samples[is.na(samples)] <- 0
    average <- dimSums(samples, dim = "sample") / count
    average[count == 0] <- 0
    return(average)
  }
  ellis <- sampleMean(readSource("SelectiveLogging", "Ellis2019"))
  hermudananto <- sampleMean(readSource("SelectiveLogging", "Hermudananto2024"))
  x <- new.magpie(getItems(wood, 1), NULL, c("extract", "cfac"), fill = 0)
  fromEllis <- c("SUR", "PER", "MEX", "COG", "GAB", "COD")
  x[fromEllis, , ] <- ellis[fromEllis, , getNames(x)]
  x["IDN", , ] <- hermudananto["IDN", , getNames(x)]
  x["BRA", , "extract"] <- 15
  x["BRA", , "cfac"] <- 1.36
  stopifnot(x[c(fromEllis, "IDN", "BRA"), , ] > 0)
  return(list(x = x, weight = wood * (x > 0) + 1e-10, min = 0, unit = "m3 per ha (extract), tC per m3 (cfac)",
              description = "Selective logging: extracted volume per logged ha and carbon lost per m3 extracted"))
}
