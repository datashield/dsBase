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

# context("glmDS1::arg::setup")

set.standard.disclosure.settings()

load(file = 'data_files/CNSIM/CNSIM1.rda')
D <- study1

call.glmDS1 <- function(family) {
    suppressWarnings(suppressMessages(glmDS1(LAB_TSC ~ LAB_HDL, family, NULL, NULL, "D")))
}

#
# Tests
#

# context("glmDS1::arg::family not permitted")
test_that("glmDS1 family not permitted", {
    expect_error(call.glmDS1("list"), "The 'family' argument must be 'gaussian', 'binomial' or 'poisson'")
    expect_error(call.glmDS1(c("gaussian", "poisson")), "The 'family' argument must be 'gaussian', 'binomial' or 'poisson'")
    expect_error(call.glmDS1(NULL), "The 'family' argument must be 'gaussian', 'binomial' or 'poisson'")
})

# context("glmDS1::arg::family permitted")
test_that("glmDS1 family permitted", {
    res <- call.glmDS1("gaussian")

    expect_equal(res$errorMessage, "No errors")
})

#
# Done
#

# context("glmDS1::arg::shutdown")

# context("glmDS1::arg::done")
