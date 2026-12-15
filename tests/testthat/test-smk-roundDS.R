test_that("roundDS applies each operation to a vector", {
  input <- c(-1.25, 2.567)

  expect_equal(roundDS("input", "round", 1, "FALSE", NULL), round(input, 1))
  expect_equal(roundDS("input", "ceiling", NULL, "FALSE", NULL), c(-1, 3))
  expect_equal(roundDS("input", "floor", NULL, "FALSE", NULL), c(-2, 2))
  expect_equal(roundDS("input", "trunc", NULL, "FALSE", NULL), c(-1, 2))
  expect_equal(roundDS("input", "signif", 2, "FALSE", NULL), signif(input, 2))
})

test_that("roundDS adds a column to a data frame", {
  D <- data.frame(x = c(1.25, 2.567))

  res <- roundDS("D$x", "floor", NULL, "TRUE", "low")

  expect_equal(res, data.frame(x = c(1.25, 2.567), low = c(1, 2)))
})

test_that("roundDS errors when the object does not exist", {
  expect_error(roundDS("absent", "floor", NULL, "FALSE", NULL), "does not exist")
})
