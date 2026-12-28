test_that("dateDS extracts, makes and compares dates", {
  D <- data.frame(y = c(2020, 2021), m = c(1, 2), d = c(5, 10))
  start <- as.Date(c("2020-01-01", "2020-01-01"))
  end <- as.Date(c("2021-01-01", "2022-01-01"))

  expect_equal(dateDS("end", "extractdate", NULL, "years", "FALSE"), c(2021, 2022))
  expect_equal(dateDS(c("D$y", "D$m", "D$d"), "makedate", NULL, NULL, "FALSE"),
               as.Date(c("2020-01-05", "2021-02-10")))
  expect_equal(dateDS(c("start", "end"), "timebetween", NULL, "years", "FALSE"), c(1, 2))
})

test_that("dateDS adds a column to a data frame", {
  D <- data.frame(when = as.Date(c("2020-03-01", "2021-04-02")))

  res <- dateDS("D$when", "extractdate", "month", "months", "TRUE")

  expect_equal(res$month, c(3, 4))
})

test_that("dateDS errors when the object does not exist", {
  expect_error(dateDS("absent", "extractdate", NULL, "days", "FALSE"), "does not exist")
})
