test_that("scaleDS scales a vector", {
  input <- c(1, 2, 3)

  expect_equal(scaleDS("input", NULL, "FALSE"), c(-1, 0, 1))
})

test_that("scaleDS adds a column to a data frame", {
  D <- data.frame(x = c(1, 2, 3))

  res <- scaleDS("D$x", "z", "TRUE")

  expect_equal(res, data.frame(x = c(1, 2, 3), z = c(-1, 0, 1)))
})

test_that("scaleDS errors when the object does not exist", {
  expect_error(scaleDS("absent", NULL, "FALSE"), "does not exist")
})
