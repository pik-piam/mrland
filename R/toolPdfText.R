#' @title toolPdfText
#' @description Text of a PDF file by page, in the layout of the page. The text comes from the file of the same
#' name with the extension txt (pages separated by form feeds). The download functions write that file
#' (`create = TRUE`, command line tool pdftotext of poppler), so that reading a source needs no PDF software.
#' @param pdf name of the PDF file
#' @param create write the txt file if it is missing (download functions only)
#' @return character vector, one element per page
#' @author Florian Humpenoeder
toolPdfText <- function(pdf, create = FALSE) {
  txt <- sub("\\.pdf$", ".txt", pdf)
  if (!file.exists(txt)) {
    if (!create) {
      stop("no file ", txt, ": run downloadSource or place the text of ", pdf, " (pdftotext -layout) next to it")
    }
    if (!nzchar(Sys.which("pdftotext"))) {
      stop("no file ", txt, " and no command line tool pdftotext to write it")
    }
    stopifnot(system2("pdftotext", c("-layout", shQuote(pdf), shQuote(txt))) == 0)
  }
  pages <- paste(readLines(txt, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  return(strsplit(pages, "\f", fixed = TRUE)[[1]])
}
