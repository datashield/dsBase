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

# context("glmDS2::arg::setup")

set.standard.disclosure.settings()

load(file = 'data_files/CNSIM/CNSIM1.rda')
D <- study1

call.glmDS2 <- function(family) {
    suppressWarnings(suppressMessages(glmDS2(LAB_TSC ~ LAB_HDL, family, "0,0", NULL, NULL, "D")))
}

#
# Tests
#

# context("glmDS2::arg::family not permitted")
test_that("glmDS2 family not permitted", {
    expect_error(call.glmDS2("list"), "The 'family' argument must be 'gaussian', 'binomial' or 'poisson'")
    expect_error(call.glmDS2(c("gaussian", "poisson")), "The 'family' argument must be 'gaussian', 'binomial' or 'poisson'")
    expect_error(call.glmDS2(NULL), "The 'family' argument must be 'gaussian', 'binomial' or 'poisson'")
})

# context("glmDS2::arg::family permitted")
test_that("glmDS2 family permitted", {
    res <- call.glmDS2("gaussian")

    expect_equal(res$errorMessage, "No errors")
})

#
# Done
#

# context("glmDS2::arg::shutdown")

# context("glmDS2::arg::done")
