#' @title readSelectiveLogging
#' @description Field samples of selective logging in tropical natural forest: log volume extracted per logged ha
#' (`extract`, m3 per ha) and committed carbon emissions per m3 extracted (`cfac`, MgC per m3; extracted log, felled
#' tree remainder, felling damage, skidding, haul roads and log yards). Subtype "Ellis2019": the 61 sample blocks of
#' Ellis et al. 2019 (Forest Ecology and Management 438:255, doi:10.1016/j.foreco.2019.02.004, supplementary data
#' file, columns `Harvest Intensity` and `Total_m3`) in Mexico (Yucatan), Peru (Madre de Dios), Suriname, Gabon,
#' Republic of Congo, DR Congo and Indonesia (East Kalimantan). Subtype "Hermudananto2024": the 25 concessions in
#' Indonesia of Hermudananto et al. 2024 (Forests 15:2198, Table 1), as transcribed. Both subtypes are placed in
#' the source folder by hand, the transcription with a NOTE.md.
#' @param subtype "Ellis2019" or "Hermudananto2024"
#' @return magpie object, region of the publication x (variable . sample); NA where a sample is of another region
#' or has no value
#' @author Florian Humpenoeder
#' @seealso [madrat::readSource()], [convertSelectiveLogging()]
readSelectiveLogging <- function(subtype = "Ellis2019") {
  if (subtype == "Ellis2019") {
    blocks <- as.data.frame(readxl::read_excel("1-s2.0-S0378112718322126-mmc2.xlsx", sheet = 1,
                                               .name_repair = "minimal"))
    stopifnot(nrow(blocks) == 61, !anyDuplicated(blocks[["Sample Block Code"]]))
    long <- data.frame(region = blocks[["Region"]],
                       variable = rep(c("extract", "cfac"), each = nrow(blocks)),
                       sample = blocks[["Sample Block Code"]],
                       value = c(blocks[["Harvest Intensity"]], blocks[["Total_m3"]]))
    stopifnot(!anyNA(long$value))
  } else if (subtype == "Hermudananto2024") {
    transcription <- utils::read.csv("hermudananto2024_table1.csv")
    stopifnot(transcription$variable %in% c("extract", "cfac"),
              length(unique(transcription$concession[transcription$variable == "extract"])) == 25)
    long <- data.frame(region = "Indonesia", variable = transcription$variable, sample = transcription$concession,
                       value = transcription$value)
  } else {
    stop("unknown subtype: ", subtype)
  }
  stopifnot(!anyDuplicated(long[, 1:3]))
  return(as.magpie(long, spatial = 1, temporal = NULL, datacol = 4))
}
