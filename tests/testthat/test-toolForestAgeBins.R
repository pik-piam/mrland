test_that("both ways of printing a class give the same range", {
  expect_identical(toolForestAgeBins(c("a1_20", "a0_19", "a21_40", "a161_Inf")),
                   list(lower = c(0, 0, 20, 160), upper = c(20, 20, 40, Inf)))
})

test_that("5-year classes keep their range with a step of 5", {
  expect_identical(toolForestAgeBins(c("a1_5", "a6_10", "a91_Inf"), step = 5),
                   list(lower = c(0, 5, 90), upper = c(5, 10, Inf)))
})
