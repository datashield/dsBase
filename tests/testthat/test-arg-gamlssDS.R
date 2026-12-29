#-------------------------------------------------------------------------------
# This program and the accompanying materials
# are made available under the terms of the GNU Public License v3.0.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#-------------------------------------------------------------------------------

#
# Set up
#

# context("gamlssDS::arg::setup")

set.standard.disclosure.settings()

D <- data.frame(e3_bw = c(4100, 4158, 4110, 2900, 3580, 3780, 4220, 4210, 2460, 3510,
                          2800, 3730, 3300, 3310, 2390, 3480, 3040, 3050, 3500, 3420),
                e3_gac_None = c(41.00, 41.00, 39.00, 38.86, 40.57, 41.00, 40.71, 41.43, 36.00, 39.00,
                                37.57, 40.00, 40.29, 40.71, 37.00, 40.00, 41.57, 36.29, 39.29, 40.00))

# the encoding that ds.gamlss applies to the family and to the formulas
encode.gamlss <- function(x) {
    x <- gsub("(", "left_parenthesis", x, fixed = TRUE)
    x <- gsub(")", "right_parenthesis", x, fixed = TRUE)
    x <- gsub("~", "tilde_symbol", x, fixed = TRUE)
    x <- gsub("=", "equal_symbol", x, fixed = TRUE)
    x <- gsub(",", "comma_symbol", x, fixed = TRUE)
    gsub(" ", "", x, fixed = TRUE)
}

call.gamlssDS <- function(formula = "e3_bw~e3_gac_None", sigma.formula = "~1", nu.formula = "~1",
                          tau.formula = "~1", family = "NO()") {
    gamlssDS(formula = encode.gamlss(formula), sigma.formula = encode.gamlss(sigma.formula),
             nu.formula = encode.gamlss(nu.formula), tau.formula = encode.gamlss(tau.formula),
             family = encode.gamlss(family), data = "D", method = "RS", mu.fix = FALSE,
             sigma.fix = FALSE, nu.fix = FALSE, tau.fix = FALSE, control = "0.001,20,1,1,1,1,Inf",
             i.control = "0.001,50,30,0.001", centiles = FALSE, xvar = "D$e3_gac_None",
             newobj = "gamlss_residuals")
}

#
# Tests
#

# context("gamlssDS::arg::family not a gamlss family")
test_that("gamlssDS family not a gamlss family", {
    for (family in c("list()", "mean", "dNO", "NO()()", "gamlss.dist::NO()", "NO();NO()", "")) {
        expect_error(call.gamlssDS(family = family), "The 'family' argument must be a gamlss.dist family")
    }
})

# context("gamlssDS::arg::family arguments not links")
test_that("gamlssDS family arguments not links", {
    for (family in c("NO(x=1)", "NO(log)", "NO(mu.link=own)", "NO(mu.link=log(1))", "NO(mu.link=)",
                     "NO(mu.link=log,mu.link=log)")) {
        expect_error(call.gamlssDS(family = family), "The 'family' argument can only set mu.link")
    }
})

# context("gamlssDS::arg::family with links")
test_that("gamlssDS family with links", {
    res <- call.gamlssDS(family = "NO")

    expect_equal(res$results$family, c("NO", "Normal"))
    expect_equal(res$results$mu.link, "identity")

    res <- call.gamlssDS(family = "NO(mu.link=log, sigma.link=identity)")

    expect_equal(res$results$family, c("NO", "Normal"))
    expect_equal(res$results$mu.link, "log")
    expect_equal(res$results$sigma.link, "identity")

    family <- .gamlssFamily("IG(mu.link=1/mu^2)")

    expect_equal(family$family, c("IG", "Inverse Gaussian"))
    expect_equal(family$mu.link, "1/mu^2")
})

# context("gamlssDS::arg::formula function not permitted")
test_that("gamlssDS formula function not permitted", {
    expect_error(call.gamlssDS(formula = "e3_bw~nchar(e3_gac_None)"),
                 "The 'formula' argument calls a function that is not permitted: nchar")
    expect_error(call.gamlssDS(formula = "e3_bw~pb(nchar(e3_gac_None))"),
                 "The 'formula' argument calls a function that is not permitted: nchar")
    expect_error(call.gamlssDS(formula = "e3_bw~base::nchar(e3_gac_None)"),
                 "The 'formula' argument calls a function that is not permitted: base::nchar")
    expect_error(call.gamlssDS(formula = "(nchar(e3_gac_None))"),
                 "The 'formula' argument calls a function that is not permitted: nchar")
    expect_error(call.gamlssDS(sigma.formula = "~nchar(e3_gac_None)"),
                 "The 'sigma.formula' argument calls a function that is not permitted: nchar")
    expect_error(call.gamlssDS(nu.formula = "~nchar(e3_gac_None)"),
                 "The 'nu.formula' argument calls a function that is not permitted: nchar")
    expect_error(call.gamlssDS(tau.formula = "~nchar(e3_gac_None)"),
                 "The 'tau.formula' argument calls a function that is not permitted: nchar")
})

# context("gamlssDS::arg::formula not a single expression")
test_that("gamlssDS formula not a single expression", {
    expect_error(call.gamlssDS(formula = "e3_bw~e3_gac_None;e3_bw"),
                 "The 'formula' argument must be a single valid R expression")
    expect_error(call.gamlssDS(formula = "e3_bw~"),
                 "The 'formula' argument must be a single valid R expression")
})

# context("gamlssDS::arg::formula not a formula")
test_that("gamlssDS formula not a formula", {
    expect_error(call.gamlssDS(formula = "e3_bw"), "The 'formula' argument must be a formula")
    expect_error(call.gamlssDS(sigma.formula = "(e3_gac_None)"), "The 'sigma.formula' argument must be a formula")
})

# context("gamlssDS::arg::formula with smoothing terms")
test_that("gamlssDS formula with smoothing terms", {
    res <- call.gamlssDS(formula = "e3_bw~cs(e3_gac_None,df=2)", sigma.formula = "~pb(e3_gac_None)")

    expect_equal(class(res$results), c("gamlss", "gam", "glm", "lm"))

    res <- call.gamlssDS(formula = "e3_bw~log(e3_gac_None)+poly(e3_gac_None,2)")

    expect_equal(class(res$results), c("gamlss", "gam", "glm", "lm"))

    res <- call.gamlssDS(formula = "e3_bw~log10(e3_gac_None)+I(e3_gac_None>40)")

    expect_equal(class(res$results), c("gamlss", "gam", "glm", "lm"))

    res <- call.gamlssDS(formula = "e3_bw~scale(e3_gac_None)+bfp(e3_gac_None,c(1,2))")

    expect_equal(class(res$results), c("gamlss", "gam", "glm", "lm"))
})

#
# Done
#

# context("gamlssDS::arg::shutdown")

# context("gamlssDS::arg::done")
