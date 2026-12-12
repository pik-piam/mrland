#' @title downloadSelectiveLogging
#' @description The field samples of selective logging have no file link that can be downloaded by script. Place
#' them in the source folder by hand, one folder per subtype, each with a DOWNLOAD.yml, and an empty file
#' `.fullhash` in the folder of the source. "Ellis2019": the supplementary data file
#' `1-s2.0-S0378112718322126-mmc2.xlsx` of Ellis et al. 2019 (doi:10.1016/j.foreco.2019.02.004). "Hermudananto2024":
#' `hermudananto2024_table1.csv`, the transcription of Table 1 of Hermudananto et al. 2024 (Forests 15:2198) with
#' the columns `concession`, `variable` (`extract` in m3 per ha, `cfac` in MgC per m3), `value`, `unit` and `source`,
#' and a NOTE.md.
#' @param subtype "Ellis2019" or "Hermudananto2024"
#' @author Florian Humpenoeder
#' @seealso [madrat::downloadSource()], [readSelectiveLogging()]
downloadSelectiveLogging <- function(subtype = "Ellis2019") {
  stop("subtype ", subtype, " has no file link: place its files in the source folder by hand, see ",
       "?downloadSelectiveLogging")
}
