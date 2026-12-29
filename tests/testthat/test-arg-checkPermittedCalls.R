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

# context("checkPermittedCalls::arg::setup")

check <- function(text, permitted.symbols = NULL) {
    .checkPermittedCalls(text, permitted.functions = c("~", "+", "log", "[", "$"),
                         permitted.symbols = permitted.symbols, arg.name = "formula")
}

#
# Tests
#

# context("checkPermittedCalls::arg::permitted")
test_that("checkPermittedCalls permitted", {
    expect_silent(check("y ~ log(x) + 1"))
    expect_silent(check("y ~ x[, 1]"))
    expect_silent(check("y ~ x", permitted.symbols = c("x", "y")))
    # the name after $ is the name of a component, not an object
    expect_silent(check("y ~ x$z", permitted.symbols = c("x", "y")))
})

# context("checkPermittedCalls::arg::function not permitted")
test_that("checkPermittedCalls function not permitted", {
    expect_error(check("y ~ rev(x)"), "The 'formula' argument calls a function that is not permitted: rev")
    expect_error(check("y ~ log(rev(x))"), "The 'formula' argument calls a function that is not permitted: rev")
    expect_error(check("y ~ base::log(x)"), "The 'formula' argument calls a function that is not permitted: base::log")
    expect_error(check("rev(x)"), "The 'formula' argument calls a function that is not permitted: rev")
})

# context("checkPermittedCalls::arg::object not permitted")
test_that("checkPermittedCalls object not permitted", {
    expect_error(check("y ~ z", permitted.symbols = c("x", "y")),
                 "The 'formula' argument refers to an object that is not permitted: z")
    # in "z" <- 1 the string is the name of an object
    expect_error(.checkPermittedCalls('"z" <- 1', "<-", permitted.symbols = "x", arg.name = "post"),
                 "The 'post' argument refers to an object that is not permitted: z")
    expect_silent(.checkPermittedCalls('"x" <- 1', "<-", permitted.symbols = "x", arg.name = "post"))
})

# context("checkPermittedCalls::arg::not a single expression")
test_that("checkPermittedCalls not a single expression", {
    expect_error(check("y ~ x; y ~ x"), "The 'formula' argument must be a single valid R expression")
    expect_error(check("y ~ log(x"), "The 'formula' argument must be a single valid R expression")
    expect_error(check(""), "The 'formula' argument must be a single valid R expression")
    expect_error(check(c("y ~ x", "y ~ x")), "The 'formula' argument must be a single character string")
    expect_error(check(1), "The 'formula' argument must be a single character string")
})

# context("checkPermittedCalls::arg::not a formula")
test_that("checkPermittedCalls not a formula", {
    expect_silent(.checkPermittedCalls("y ~ x", "~", arg.name = "formula", must.be.formula = TRUE))
    expect_silent(.checkPermittedCalls("~ x", "~", arg.name = "formula", must.be.formula = TRUE))
    expect_error(.checkPermittedCalls("x", "~", arg.name = "formula", must.be.formula = TRUE),
                 "The 'formula' argument must be a formula")
    expect_error(.checkPermittedCalls("(y ~ x)", c("~", "("), arg.name = "formula", must.be.formula = TRUE),
                 "The 'formula' argument must be a formula")
})

# context("checkPermittedCalls::arg::computing functions")
test_that("checkPermittedCalls computing functions", {
    # bs and ns are in the splines package, which is not attached here
    expect_true(all(vapply(setdiff(.computingFunctions, c("bs", "ns")), exists, logical(1), mode = "function")))
    expect_true(all(c("bs", "ns") %in% getNamespaceExports("splines")))
    expect_equal(anyDuplicated(.computingFunctions), 0)
    expect_silent(.checkPermittedCalls("ifelse(x > 1 & !is.na(x), round(log10(x), 2), mean(x))",
                                       .computingFunctions, arg.name = "post"))
    expect_silent(.checkPermittedCalls("relevel(cut(rev(x), quantile(x)), 2)",
                                       .computingFunctions, arg.name = "post"))
})

#
# Done
#

# context("checkPermittedCalls::arg::shutdown")

# context("checkPermittedCalls::arg::done")
