context("Summary statistics for numerical variables")

test_that("test normal function", {
  expect_error(ExpNumStat(mtcars, by = "ABC", gp = "gear",
                          Qnt = c(0.1, 0.2), MesofShape = 2))
  expect_error(ExpNumStat(mtcars, by = "G", gp = NULL,
                          Qnt = c(0.1, 0.2), MesofShape = 2))
  expect_error(ExpNumStat(iris$Species))
})

test_that("test output object", {
  numstat <- ExpNumStat(mtcars, by = "A")
  expect_output(str(numstat), "data.frame")
})

test_that("data with a single numeric variable", {
  d <- iris[, c("Sepal.Length", "Species")]
  all <- ExpNumStat(d, by = "A")
  expect_equal(all$Vname, "Sepal.Length")
  expect_equal(all$TN, 150)
  expect_equal(all$mean, round(mean(iris$Sepal.Length), 3))
  group <- ExpNumStat(d, by = "G", gp = "Species")
  expect_equal(group$TN, c(50, 50, 50))
  expect_equal(nrow(ExpNumStat(d, by = "GA", gp = "Species")), 4)
  expect_equal(ExpSkew(d, type = "moment")$Sepal.Length[[1]], ExpSkew(iris$Sepal.Length, type = "moment"))
  expect_equal(ExpKurtosis(d, type = "excess")$Sepal.Length[[1]], ExpKurtosis(iris$Sepal.Length, type = "excess"))
})
