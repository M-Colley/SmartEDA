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

test_that("numeric target with fewer unique values than Nlim", {
  # carb has 6 unique values: continuous as a target, but below Nlim = 10
  expect_message(res <- ExpNumStat(mtcars, by = "A", gp = "carb"), "correlation")
  expect_false("carb" %in% res$Vname)
  expect_equal(as.numeric(res$cor[res$Vname == "hp"]),
               round(cor(mtcars$hp, mtcars$carb), 3))
})
