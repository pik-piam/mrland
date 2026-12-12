# two forest types with the age groups 0-20, 20-40, 40-60, 60-80 and over-mature (mean age 120, range 80-160), 1 Mha;
# stock per ha of 2 m3 per year of mean age, so a stand gains 2 m3 per ha per yr at every age
meanAge <- c(10, 30, 50, 70, 120)
groups <- c("young", "middle_aged", "near_mature", "mature", "over_mature")
inventory <- rbind(
  data.frame(variable = "area", bin = groups, value = 1),
  data.frame(variable = "stock", bin = groups, value = 2 * meanAge / 1000),
  data.frame(variable = paste0("limit_", groups[1:4]), bin = "s1", value = c(20, 40, 60, 80)),
  data.frame(variable = paste0("limit_", groups[1:4]), bin = "s2", value = c(20, 40, 60, 80)),
  data.frame(variable = c("scheme_area", "scheme_area", "stock_per_ha", "gross_increment", "mortality"),
             bin = c("s1", "s2", "all", "all", "all"), value = c(2, 3, 112, 2, 0)),
  data.frame(variable = "standing_stock", bin = c("nfi7", "nfi8"), value = 100)
)
x <- as.magpie(cbind(iso = "CHN", year = 2016, inventory), spatial = 1, temporal = 2, datacol = 5)

test_that("age groups get the mean age and the range of the over-mature group", {
  ages <- toolChinaAgeGroups(x)
  expect_equal(ages$mean, meanAge)
  expect_equal(ages$lower, c(0, 20, 40, 60, 80))
  expect_equal(ages$upper, c(20, 40, 60, 80, 160))
})

test_that("class areas add up and a linear stock gives the increment 1 / age", {
  out <- toolChronosequenceIncrement(x, maxAge = 160)
  area <- as.vector(out[, , "area"])
  expect_equal(area, c(1, 1, 1, 1, 0.25, 0.25, 0.25, 0.25))
  expect_equal(sum(area), 5)
  expect_equal(as.vector(out[, , "increment_rel"]), 1 / seq(10, 150, 20))
  expect_identical(getItems(out, "bin"), c("a0_20", paste0("a", seq(21, 141, 20), "_", seq(40, 160, 20))))
})

test_that("the default covers 20-year classes up to 140 years", {
  expect_identical(length(getItems(toolChronosequenceIncrement(x), "bin")), 7L)
})
