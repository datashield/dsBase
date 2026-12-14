#
# Set up
#

set.standard.disclosure.settings()

#
# Tests
#

test_that("glmDS2 destroys the information matrix and score vector for a saturated model", {
    D <- data.frame(y = c(4.1, 4.2, 3.9, 2.9), x = c(41.0, 39.5, 39.0, 36.0))

    res <- suppressWarnings(glmDS2(formula = stats::as.formula("y ~ x"), family = "gaussian",
                                   beta.vect = "0,0", offset = NULL, weights = NULL, dataName = "D"))

    expect_equal(res$disclosure.risk, 1)
    expect_true(is.na(res$info.matrix))
    expect_true(is.na(res$score.vect))
})

#
# Done
#
