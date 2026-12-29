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

# context("glmSLMADS1::arg::setup")

set.standard.disclosure.settings()

load(file = 'data_files/CNSIM/CNSIM1.rda')
D <- study1

call.glmSLMADS1 <- function(family) {
    suppressWarnings(suppressMessages(glmSLMADS1(LAB_TSC ~ LAB_HDL, family, NULL, NULL, "D")))
}

#
# Tests
#

# context("glmSLMADS1::arg::family not permitted")
test_that("glmSLMADS1 family not permitted", {
    expect_error(call.glmSLMADS1("list"), "The 'family' argument is not one of the families of ds.glmSLMA")
    expect_error(call.glmSLMADS1(c("gaussian", "poisson")), "The 'family' argument is not one of the families of ds.glmSLMA")
    expect_error(call.glmSLMADS1(NULL), "The 'family' argument is not one of the families of ds.glmSLMA")
})

# context("glmSLMADS1::arg::family permitted")
test_that("glmSLMADS1 family permitted", {
    for (family in c("gaussian", "Gamma", "inverse.gaussian", "quasi", "quasigamma.link_log")) {
        res <- call.glmSLMADS1(family)

        expect_equal(res$errorMessage, "No errors")
    }
})

#
# Done
#

# context("glmSLMADS1::arg::shutdown")

# context("glmSLMADS1::arg::done")
