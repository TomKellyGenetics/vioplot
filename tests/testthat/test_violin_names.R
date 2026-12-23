library("vioplot")
context("names input")

test_that("list input", {
  data(iris)
  vioplot(iris$Sepal.Length[iris$Species=="setosa"], iris$Sepal.Length[iris$Species=="versicolor"], iris$Sepal.Length[iris$Species=="virginica"], names=c("a", "b", "c"))
})


test_that("naming formulae", {
  data(iris)
  vioplot(iris$Sepal.Length~iris$Species, names=c("a", "b", "c"))
  vioplot(Sepal.Length~Species, data=iris, names=c("a", "b", "c"))
})

test_that("numeric names starting with zero and false-like names", {
  set.seed(1)
  x <- sample(c(0, 1), 100, replace = TRUE)
  y <- rnorm(100)

  expect_no_error(vioplot(tapply(y, x, identity), names = c(0, 1), main = "test"))
  expect_no_error(vioplot(y[x == 0], y[x == 1], names = c(0, 1), horizontal = TRUE))
  expect_no_error(vioplot(tapply(y, x, identity), names = c(0, 1), srt.axis = c(45, 45)))
  expect_no_error(vioplot(y[1:50], y[51:100], names = c("FALSE", "TRUE")))
  flag <- rep(c(FALSE, TRUE), 50)
  expect_no_error(vioplot(y ~ flag))
})

