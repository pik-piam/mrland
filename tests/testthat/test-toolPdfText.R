test_that("the text file is split into pages", {
  folder <- withr::local_tempdir()
  writeLines("first page\nsecond line\fsecond page", file.path(folder, "report.txt"))
  pages <- toolPdfText(file.path(folder, "report.pdf"))
  expect_length(pages, 2)
  expect_identical(pages[1], "first page\nsecond line")
  expect_identical(pages[2], "second page")
})

test_that("a missing text file stops unless it is to be written", {
  folder <- withr::local_tempdir()
  expect_error(toolPdfText(file.path(folder, "report.pdf")), "no file")
})
